// File: mumps/database/dgp_pipe.c
//
// Pipelined remote SET/KILL, enabled per job with ^$JOB($JOB,"dgp_pipeline")=1.
//
// Updates are sent on a raw NN_REQ socket per remote volume without waiting
// for the reply. Every message carries a stream number and a sequence number.
// The server applies them strictly in order and stops at the first failure or
// gap, so nothing is applied after a lost or failed update. Each reply is a
// cumulative acknowledgement: a reply which the server could not send does no
// harm, the next one covers it, and a DGP_SYNC probe asks again when the
// connection is quiet.
//
// DGP_Barrier() waits for all outstanding updates. It must be called before
// the job does anything others may react to.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <errno.h>
#include <signal.h>
#include <unistd.h>
#include <sys/types.h>
#include <sys/time.h>
#include <sys/param.h>
#include <arpa/inet.h>

#include "mumps.h"
#include "database.h"
#include "proto.h"
#include "error.h"
#include "dgp.h"

#ifdef MV1_DGP

#include <nanomsg/nn.h>
#include <nanomsg/reqrep.h>

extern systab_struct *systab;

#define PIPE_WINDOW     64                              // max unacknowledged

typedef struct __PIPE__ {
    int sock;                                           // raw NN_REQ socket
    int open;                                           // socket is open
    u_int stream;                                       // stream number
    u_int sent;                                         // last sequence sent
    u_int acked;                                        // last acknowledged
} dgppipe;

static dgppipe pipes[MAX_VOL];
static int pipe_on = 0;                                 // enabled for this JOB
static int pending = 0;                                 // VOLs with updates out
static u_int nstreams = 0;                              // to number streams

static
short NNError(void)
{ return -(DGP_ErrNo()+ERRMLAST+ERRZLAST);
}

static
void ClosePipe(int vol)
{ dgppipe *p = &pipes[vol];

  if (!p->open) return;
  if (p->sent != p->acked) pending--;
  nn_close(p->sock);
  bzero(p, sizeof(dgppipe));
}

static
short OpenPipe(int vol)
{ dgppipe *p = &pipes[vol];
  char url[VOL_FILENAME_MAX];
  int to = 1000;                                        // wake every second
  short s;

  if (p->open) return 0;
  if (-1 == partab.dgp_sock[vol])
  { s = DGP_Connect(vol);                               // mounts the VOL label
    if (s < 0) return s;
  }
  s = DGP_GetConnectionURL(shm_vols[vol]->file_name, url);
  if (s < 0) return s;
  p->sock = nn_socket(AF_SP_RAW, NN_REQ);
  if (p->sock < 0) return NNError();
  if ((nn_setsockopt(p->sock, NN_SOL_SOCKET, NN_SNDTIMEO, &to, sizeof(to)) < 0)
   || (nn_setsockopt(p->sock, NN_SOL_SOCKET, NN_RCVTIMEO, &to, sizeof(to)) < 0)
   || (nn_connect(p->sock, url) < 0))
  { s = NNError();
    nn_close(p->sock);
    return s;
  }
  p->open = 1;
  p->stream = ((u_int) getpid() << 12) ^ (u_int) monotonic_time() ^ ++nstreams;
  p->sent = p->acked = 0;
  return 0;
}

// Send one message: request id, the DGP request, stream and sequence numbers
static
short SendMsg(int vol, DGPRequest *req, u_int seq)
{ dgppipe *p = &pipes[vol];
  u_int reqid;
  u_int tail[2];
  u_short msglen = req->header.msglen;
  int bytes;
  time_t start = MTIME(0);
  struct nn_iovec iov[3];
  struct nn_msghdr hdr;
  DGPRequest net;                                       // network format copy

  bcopy(req, &net, msglen);
  if (systab->dgpDUMPMSG)
  { DGP_MsgDump("Pipeline  ", 1, &req->header, req->data.len, p->sock);
  }
  net.header.remjob = htonl(req->header.remjob);
  net.header.msglen = htons(msglen + sizeof(tail));
  net.data.len      = htons(req->data.len);
  reqid = htonl(0x80000000 | (seq & 0x7FFFFFFF));       // ends the backtrace
  tail[0] = htonl(p->stream);
  tail[1] = htonl(seq);

  iov[0].iov_base = &reqid;  iov[0].iov_len = sizeof(reqid);
  iov[1].iov_base = &net;    iov[1].iov_len = msglen;
  iov[2].iov_base = tail;    iov[2].iov_len = sizeof(tail);
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov    = iov;
  hdr.msg_iovlen = 3;
  for (;;)
  { bytes = nn_sendmsg(p->sock, &hdr, 0);
    if (bytes >= 0) return 0;
    if ((nn_errno() != ETIMEDOUT) && (nn_errno() != EAGAIN) &&
        (nn_errno() != EINTR))
      return NNError();
    if (partab.jobtab->trap & (SIG_CC | SIG_QUIT | SIG_TERM | SIG_STOP))
      return -(ERRZ96+ERRMLAST);
    if ((-1 != systab->dgpRCVTO) && (MTIME(0) - start > systab->dgpRCVTO))
      return -(ERRZ96+ERRMLAST);
  }
}

// Read one acknowledgement. Returns 1 if one was read, 0 if there is none
// (yet), <0 on failure of the stream.
static
short RecvAck(int vol, int flags)
{ dgppipe *p = &pipes[vol];
  DGPReply rep;
  u_int ack[3];                                         // stream, acked, errseq
  short err;
  int bytes;

  rep.data.len = 0;
  bytes = nn_recv(p->sock, &rep, sizeof(DGPReply), flags);
  if (bytes < 0)
  { if ((nn_errno() == EAGAIN) || (nn_errno() == ETIMEDOUT) ||
        (nn_errno() == EINTR))
      return 0;
    return NNError();
  }
  rep.header.msglen = ntohs(rep.header.msglen);
  rep.data.len      = ntohs(rep.data.len);
  if (systab->dgpDUMPMSG)
  { DGP_MsgDump("Pipeline  ", 0, &rep.header, rep.data.len, p->sock);
  }
  // eg. server restart, or a server which does not know pipelining
  if ((DGP_SRV != rep.header.code) ||
      (rep.data.len != sizeof(ack) + sizeof(err)))
    return -(ERRZ96+ERRMLAST);
  bcopy(&rep.data.buf[0], ack, sizeof(ack));
  bcopy(&rep.data.buf[sizeof(ack)], &err, sizeof(err));
  if (ntohl(ack[0]) != p->stream) return 1;             // of an old stream
  if (ntohl(ack[2])) return (short) ntohs(err);         // an update failed
  if ((ntohl(ack[1]) > p->acked) && (ntohl(ack[1]) <= p->sent))
  { p->acked = ntohl(ack[1]);
    if (p->acked == p->sent) pending--;
  }
  return 1;
}

// Wait until no more than max updates of vol are unacknowledged
static
short Drain(int vol, u_int max)
{ dgppipe *p = &pipes[vol];
  time_t progress = MTIME(0);
  u_int seen;
  DGPRequest probe;
  short s;

  while (p->open && (p->sent - p->acked > max))
  { seen = p->acked;
    s = RecvAck(vol, 0);                                // waits up to 1s
    if (s < 0) return s;
    if (p->acked != seen)
    { progress = MTIME(0);
      continue;
    }
    if (s) continue;
    if (partab.jobtab->trap & (SIG_CC | SIG_QUIT | SIG_TERM | SIG_STOP))
      return -(ERRZ96+ERRMLAST);
    if ((-1 != systab->dgpRCVTO) && (MTIME(0) - progress > systab->dgpRCVTO))
      return -(ERRZ96+ERRMLAST);
    DGP_MkRequestStr(&probe, DGP_SYNC, DGP_F_PIPE, NULL, 0, NULL);
    probe.header.msglen += sizeof(short);               // the (empty) data.len
    s = SendMsg(vol, &probe, p->sent);                  // where are you?
    if (s < 0) return s;
  }
  return 0;
}

short DGP_Barrier(void)
{ int i;
  short s;

  if (!pending) return 0;
  for (i = 0; i < MAX_VOL; i++)
  { if (pipes[i].open && (pipes[i].sent != pipes[i].acked))
    { s = Drain(i, 0);
      if (s < 0)
      { ClosePipe(i);                                   // reported once
        return s;
      }
    }
  }
  return 0;
}

// Send a SET or KILL without waiting for the reply
short DGP_PipeUpdate(int vol, DGPRequest *req)
{ dgppipe *p = &pipes[vol];
  short s;
  int i;

  // keep the order of updates across servers
  for (i = 0; pending && (i < MAX_VOL); i++)
  { if ((i != vol) && pipes[i].open && (pipes[i].sent != pipes[i].acked))
    { s = Drain(i, 0);
      if (s < 0)
      { ClosePipe(i);
        return s;
      }
    }
  }
  s = OpenPipe(vol);
  if (s < 0) return s;
  while ((s = RecvAck(vol, NN_DONTWAIT)) > 0);          // collect what is there
  if (s >= 0) s = Drain(vol, PIPE_WINDOW - 1);          // make room
  if (s >= 0)
  { req->header.msgflag |= DGP_F_PIPE;
    s = SendMsg(vol, req, p->sent + 1);
  }
  if (s < 0)
  { ClosePipe(vol);
    return s;
  }
  if (p->sent == p->acked) pending++;
  p->sent++;
  return 0;
}

int DGP_PipeOn(void)
{ return pipe_on;
}

short DGP_PipeSet(int on)
{ short s = 0;

  if (!on) s = DGP_Barrier();
  if (s >= 0) pipe_on = on;
  return s;
}

// Close the pipes; unacknowledged updates are not waited for
void DGP_PipeClose(int vol)
{ ClosePipe(vol);
}

// A new JOB starts with pipelining off
void DGP_PipeNewJob(void)
{ int i;

  for (i = 0; i < MAX_VOL; i++) ClosePipe(i);
  pipe_on = 0;
}

#else                                                   // no DGP

short DGP_Barrier(void) { return 0; }
int DGP_PipeOn(void) { return 0; }
short DGP_PipeSet(int on) { return on ? -ERRM28 : 0; }
void DGP_PipeNewJob(void) { }
void DGP_PipeClose(int vol) { }
short DGP_PipeUpdate(int vol, DGPRequest *req) { return -ERRM28; }

#endif
