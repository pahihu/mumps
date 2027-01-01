// File: mumps/database/dgp_tp.c
//
// Transport of the commit of a transaction on a remote volume (DGP_TXCM).
//
// The message must not be delivered twice: a server which has restarted would
// apply it again. So it is sent on a raw NN_REQ socket, which never re-sends.
// A socket is closed after a failure, so a late reply cannot be taken for the
// reply of a later commit.

#include <stdio.h>
#include <string.h>
#include <strings.h>
#include <errno.h>
#include <signal.h>
#include <unistd.h>
#include <sys/types.h>
#include <sys/uio.h>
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

static int txsock[MAX_VOL];                             // socket + 1, 0: none
static u_int txseq = 0;

static
short NNError(void)
{ return -(DGP_ErrNo()+ERRMLAST+ERRZLAST);
}

void DGP_TxClose(int vol)
{ if (!txsock[vol]) return;
  nn_close(txsock[vol] - 1);
  txsock[vol] = 0;
}

static
int Expired(time_t start)
{ if (partab.jobtab->trap & (SIG_QUIT | SIG_TERM | SIG_STOP)) return 1;
  return (-1 != systab->dgpRCVTO) && (MTIME(0) - start > systab->dgpRCVTO);
}

static
int Again(void)
{ return (nn_errno() == ETIMEDOUT) || (nn_errno() == EAGAIN) ||
         (nn_errno() == EINTR);
}

static
short OpenSocket(int vol)
{ char url[VOL_FILENAME_MAX];
  int to = 1000;                                        // wake every second
  int sock;
  short s;

  if (txsock[vol]) return 0;
  s = DGP_GetConnectionURL(shm_vols[vol]->file_name, url);
  if (s < 0) return s;
  sock = nn_socket(AF_SP_RAW, NN_REQ);
  if (sock < 0) return NNError();
  if ((nn_setsockopt(sock, NN_SOL_SOCKET, NN_SNDTIMEO, &to, sizeof(to)) < 0)
   || (nn_setsockopt(sock, NN_SOL_SOCKET, NN_RCVTIMEO, &to, sizeof(to)) < 0)
   || (nn_connect(sock, url) < 0))
  { s = NNError();
    nn_close(sock);
    return s;
  }
  txsock[vol] = sock + 1;
  return 0;
}

short DGP_TxDialog(int vol, u_char *msg, int len, DGPReply *rep)
{ u_int reqid;
  struct nn_iovec iov[2];
  struct nn_msghdr hdr;
  time_t start;
  int bytes;
  short s;

  s = OpenSocket(vol);
  if (s < 0) return s;
  reqid = htonl(0x80000000 | (++txseq & 0x7FFFFFFF));   // ends the backtrace
  iov[0].iov_base = &reqid;  iov[0].iov_len = sizeof(reqid);
  iov[1].iov_base = msg;     iov[1].iov_len = len;
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov    = iov;
  hdr.msg_iovlen = 2;
  start = MTIME(0);
  while (nn_sendmsg(txsock[vol] - 1, &hdr, 0) < 0)
  { if (!Again() || Expired(start))
    { s = Again() ? -(ERRZ87+ERRMLAST) : NNError();
      DGP_TxClose(vol);
      return s;                                         // not sent
    }
  }
  start = MTIME(0);
  for (;;)
  { rep->data.len = 0;
    bytes = nn_recv(txsock[vol] - 1, rep, sizeof(DGPReply), 0);
    if (bytes >= (int) (sizeof(DGPHeader) + sizeof(short))) break;
    if ((bytes >= 0) || !Again() || Expired(start))
    { DGP_TxClose(vol);
      return 1;                                         // unknown
    }
  }
  rep->header.msglen = ntohs(rep->header.msglen);
  rep->data.len      = ntohs(rep->data.len);
  return 0;
}

#else                                                   // no DGP

void DGP_TxClose(int vol) { }
short DGP_TxDialog(int vol, u_char *msg, int len, DGPReply *rep)
{ return -ERRM28;
}

#endif
