// File: mumps/database/db_daemon.c
//
// module database - Database Daemon Functions

/*      Copyright (c) 1999 - 2014
 *      Raymond Douglas Newman.  All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 * 3. Neither the name of Raymond Douglas Newman nor the names of the
 *    contributors may be used to endorse or promote products derived from
 *    this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDER AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF
 * THE POSSIBILITY OF SUCH DAMAGE.
 *
 */


#include <stdio.h>					// always include
#include <stdlib.h>					// these two
#include <string.h>					// for bcopy
#include <strings.h>
#include <unistd.h>					// for file reading
#include <time.h>					// for gbd stuff
#include <ctype.h>					// for gbd stuff
#include <errno.h>					// for errors
#include <fcntl.h>					// for file stuff
#include <signal.h>					// for kill()
#include <stdarg.h>                                     // for va_ macros
#include <sys/time.h>                                   // for gettimeofday()
#include <sys/shm.h>
#include <sys/types.h>					// for semaphores
#include <sys/ipc.h>					// for semaphores
#include <sys/sem.h>					// for semaphores
#include <sys/stat.h>                                   // for stat()
#include <arpa/inet.h>					// for ntoh() stuff
#include "mumps.h"					// standard includes
#include "database.h"					// database protos
#include "proto.h"
#include "rbuf.h"					// standard prototypes
#include "error.h"					// error strings
#include "seqio.h"                                      // for setSignal()

#ifdef MV1_DGP
#include <stddef.h>
#include <nanomsg/nn.h>					// nanomsg lib
#include <nanomsg/reqrep.h>				// REQREP
#include <nanomsg/tcp.h>
#include "dgp.h"
#include "dgp_sender.h"					// DGP protos
#endif

#if !defined(min)
#define min(a,b) ((a) < (b) ? (a) : (b))
#endif

static int dbfds[MAX_VOL];				// global db file desc
static int myslot;					// my slot in WD table
static int myslot_net;					// my slot in network
static int SLOT_JRN;                                    // JRN daemon
static int SLOT_VOLSYNC;                                // VOLSYNC daemon

void do_daemon();					// do something
void do_dismount();					// dismount volnum
void do_write();					// write GBDs
void do_garb();						// garbage collect
int do_zot(int vol, u_int gb);				// zot block and lower
void do_free(int vol, u_int gb);			// free from map et al
void do_mount(int vol);                                 // mount db file
int do_mount2(int vol,int dopanic);                     // mount db file, panic
void ic_map(int flag, int vol, int dbfd);		// check the map
void daemon_check();					// ensure all running
static time_t last_daemon_check;                        // last daemon_check()
static time_t last_map_write[MAX_VOL];                  // last map write
static int jnl_fds[MAX_VOL];                            // jrn file desc.
static u_char jnl_seq[MAX_VOL];				// jrn file sequence
static time_t last_sync[MAX_VOL];                       // last database sync
void do_jrnflush(int vol);                              // flush jrn to disk
void do_volsync(int vol);                               // flush vol to disk
void do_map_write(int vol);				// write label/map

int do_log(const char *fmt,...)
{ int i;
  va_list ap;
  char tstamp[64];
  struct timeval tv_result;
  struct tm *tm_result;
  int tstamp_filled;

  tstamp_filled = 0;
  if (0 == gettimeofday(&tv_result, 0))
  { tm_result = gmtime(&tv_result.tv_sec);
    if (tm_result != NULL)
    { if (0 != strftime(tstamp, 64, "%Y-%m-%dT%H:%M:%S", tm_result))
      { sprintf(tstamp + 19, ".%03d", (int) (tv_result.tv_usec / 1000));
        tstamp_filled = 1;
      }
    }
  }
  if (0 == tstamp_filled)
    strcpy(tstamp,"YYYY-MM-DDTHH:MM:SS.MMM");

  fprintf(stderr,"%s [%5d] ", tstamp, getpid());
  va_start(ap, fmt);
  i = vfprintf(stderr,fmt,ap);
  va_end(ap);

  fflush(stderr);
  return i;
}

//------------------------------------------------------------------------------
// Function: MSLEEP
// Descript: sleep given milliseconds
// Input(s): milliseconds to wait
// Return:   return value of usleep() system call
//

static
u_int MSLEEP(u_int mseconds)
{
  systab->Mtime = time(0);
  return usleep(1000 * mseconds);                       // sleep
}

/*
 * The existing ZRestTime remains the batching budget. Only daemon 0
 * checks the dirty-chain backlog during its sleep. Other daemons retain
 * their original adaptive sleep, avoiding a polling/wakeup herd.
 *
 * The queue is shared by all volumes. Use a conservative high-water
 * mark based on the smallest mounted local cache and queue capacity.
 * A queue entry may contain several blocks; this is only an advisory
 * indication of pressure, not a GBD availability guarantee.
 */
#define WB_QUEUE_PERCENT 75
#define WB_QUEUE_POLL_US 25000

static int QueueDepthHint(void)
{
#ifdef MV1_CKIT
  return DirtyQ_Len();
#else
  // A concurrent producer and consumer can otherwise make an old tail
  // and a newer head look like an almost full, wrapped ring.
  vol_def *v = shm_vols[0];
  int r, w, attempt;
  for (attempt = 0; attempt < 2; attempt++)
  { r = __atomic_load_n(&v->dirtyQr, __ATOMIC_ACQUIRE);
    w = __atomic_load_n(&v->dirtyQw, __ATOMIC_ACQUIRE);
    if (r == __atomic_load_n(&v->dirtyQr, __ATOMIC_ACQUIRE))
      return (w - r + NUM_DIRTY) & (NUM_DIRTY - 1);
  }
  return 0;                                             // try next poll
#endif
}

static u_int64 RestClock(void)
{ struct timespec ts;
  if (clock_gettime(CLOCK_MONOTONIC, &ts)) return 0;
  return (u_int64)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

static void RestUntilPressure(void)
{ int i, capacity, high, left;
  u_int64 now, deadline, usecs;
  left = min(systab->ZRestTime, 1000);
  if (left <= 0) return;
  if (myslot)
  { MSLEEP(left);
    return;
  }
  capacity = NUM_DIRTY;
  for (i = 0; i < MAX_VOL; i++)
  { vol_def *v = shm_vols[i];
    if (!SHM_GET(v->vollab_ref)) break;
    if (!v->local_name[0] && v->num_gbd > 0 && v->num_gbd < capacity)
      capacity = v->num_gbd;
  }
  high = capacity * WB_QUEUE_PERCENT / 100;
  if (high < 2 * MAXTREEDEPTH) high = 2 * MAXTREEDEPTH;

  // Update the shared wall clock as the original MSLEEP did. Use a
  // monotonic deadline for the split sleep, so scheduling slippage does
  // not cumulatively extend the requested rest interval.
  systab->Mtime = time(0);
  now = RestClock();
  if (!now)
  { MSLEEP(left);
    return;
  }
  deadline = now + (u_int64)left * 1000000;
  while (now < deadline)
  { if (QueueDepthHint() >= high) return;
    usecs = (deadline - now + 999) / 1000;
    if (usleep((useconds_t)min(usecs, WB_QUEUE_POLL_US))) return;
    now = RestClock();
    if (!now) return;
  }
}

#ifdef MV1_MAXDBOPS

static int old_stalls;
static u_int old_dbops[MAX_VOL];
static u_int old_sum_dbops;
static time_t last_do_rest;

static
void stat_dbops(u_int *writes)
{ int i;

  for (i = 0; i < MAX_VOL; i++)
  { if (shm_vols[i]->local_name[0] ||                // remote VOL ?
        (NULL == SHM_GET(shm_vols[i]->vollab_ref)))		// stop at first
    { writes[i] = 0;
    }
    else
    { writes[i] = shm_vols[i]->stats.dbget
                + shm_vols[i]->stats.dbset
                + shm_vols[i]->stats.dbkil
                + shm_vols[i]->stats.dbdat
                + shm_vols[i]->stats.dbord
                + shm_vols[i]->stats.dbqry;
    }
  }
}

static
void do_rest(void)
{ int i, rest;
  u_int sum_dbops;
  u_int new_dbops[MAX_VOL];

  if (myslot)                                           // return if not
    return;                                             //   daemon 0

  if (MTIME(0) == last_do_rest)                         // just recalculated ?
    return;                                             //  return

  MEM_BARRIER;
  rest = systab->ZRestTime;

  sum_dbops = 0;
  stat_dbops(new_dbops);
  for (i = 0; i < MAX_VOL; i++)
  { u_int num_dbops = new_dbops[i] - old_dbops[i];
    sum_dbops += num_dbops;
    old_dbops[i] = new_dbops[i];
  }
  if (sum_dbops)
  { if (sum_dbops < old_sum_dbops)
      rest /= 1.5;
    else
      rest *= 1.5;
  } else
  { rest = systab->ZMaxRestTime;
  }

  if (rest < MINRESTTIME)                               // clip rest time to
    rest = MINRESTTIME;                                 // MIN/MAXRESTTIME
  else if (rest > systab->ZMaxRestTime)
     rest = systab->ZMaxRestTime;

  systab->ZRestTime = rest;                             // set in systab
  MEM_BARRIER;

  old_sum_dbops = sum_dbops;
  last_do_rest = MTIME(0);
}

#else

static int old_stalls;
static time_t last_do_rest;

static
void do_rest(void)
{ int stalls, i;
  int rest;

  if (myslot)                                           // return if not
    return;                                             //   daemon 0

  if (MTIME(0) == last_do_rest)                         // just recalculated ?
    return;                                             //  return

  stalls = 0; 					        //   rest time
  for (i = 0; i < MAX_VOL; i++)
  { if (shm_vols[i]->local_name[0])		        // remote VOL ?
      continue;					        //   skip it
    if (NULL == SHM_GET(shm_vols[i]->vollab_ref))		        // stop at first
      break;					        //   unallocated vol.
    stalls += shm_vols[i]->stats.dqstall +	        // check dirtyQ stalls
              shm_vols[i]->stats.gbswait;	        //   and GBDs waits
  }

  MEM_BARRIER;
  rest = systab->ZRestTime;
  if (stalls <= old_stalls)                             // same or less stalls ?
    rest *= 1.1;                                        //   wait more
  else
    rest /= 2;                                          // more stalls,rest less
  if (rest < MINRESTTIME)                               // clip rest time to
    rest = MINRESTTIME;                                 // MIN/MAXRESTTIME
  else if (rest > systab->ZMaxRestTime)
     rest = systab->ZMaxRestTime;
  systab->ZRestTime = rest;                             // set in systab
  MEM_BARRIER;

  old_stalls = stalls;                                  // save current stalls
  last_do_rest = MTIME(0);
}

#endif

extern int   curr_sem_init;
extern pid_t mypid;

#ifdef MV1_DGP
//------------------------------------------------------------------------------
// Pipelined SET/KILL (see dgp_pipe.c): updates of a stream are applied in
// sequence, and nothing after the first failed or lost one.
//
typedef struct __PIPESTREAM__ {
    int remjob;                                         // remote JOB no.
    u_int stream;                                       // its current stream
    u_int next;                                         // expected sequence
    u_int errseq;                                       // failed one, or 0
    short err;                                          // and why
} pipestream;

static pipestream *streams = NULL;                      // one per remote JOB
static int nstreams = 0;

static
pipestream *PipeStream(int remjob, u_int stream)
{ pipestream *p;
  int i;

  for (i = 0; (i < nstreams) && (streams[i].remjob != remjob); i++);
  if (i == nstreams)
  { p = (pipestream *) realloc(streams, (nstreams + 1) * sizeof(pipestream));
    if (NULL == p) return NULL;
    streams = p;
    nstreams++;
    streams[i].remjob = remjob;
    streams[i].stream = ~stream;
  }
  p = &streams[i];
  if (p->stream != stream)                              // a new stream
  { p->stream = stream;
    p->next = 1;
    p->errseq = 0;
    p->err = 0;
  }
  return p;
}

// Cumulative acknowledgement: stream, last sequence, failed sequence, error
static
void PipeReply(DGPReply *rep, const pipestream *p)
{ u_char buf[3 * sizeof(u_int) + sizeof(short)];
  u_int ack[3];
  short err;

  ack[0] = htonl(p->stream);
  ack[1] = htonl(p->next - 1);
  ack[2] = htonl(p->errseq);
  err = htons(p->err);
  bcopy(ack, buf, sizeof(ack));
  bcopy(&err, buf + sizeof(ack), sizeof(err));
  DGP_MkValue(rep, sizeof(buf), buf);
}

//------------------------------------------------------------------------------
// Remote LOCKs which cannot be granted at once are parked here and retried
// from the main loop, so that waiting never holds up other requests (notably
// the ULOCK which would end the wait).
//
#define MAX_LOCKWAIT     1024

typedef struct __LOCKWAIT__ {
    void *ctrl;                                         // reply routing header
    int remjob;                                         // remote JOB no.
    u_char code;                                        // DGP_LOKV or DGP_ZALL
    int count;                                          // no. of LOCKs
    time_t start;                                       // when the wait began
    cstring *list;                                      // LOCK list
    int wrapped;                                        // came in a batch
    u_int bid;                                          //   under this id
    DGPTag tag;                                         // .link 0: none
} lockwait;

// The reply to the last DGP_ONCE() request of each remote JOB, by the link
typedef struct __DONE__ {
    u_int link, seq;                                    // of its DGPTag
    u_short len;
    u_char rep[256];                                    // host byte order
} donereq;

#define MAX_REMJOB      0x100000
static donereq **done = NULL;                           // indexed by remjob

static
donereq *Done(int remjob)
{ if (done && (remjob > 0) && (remjob < MAX_REMJOB)) return done[remjob];
  return NULL;
}

static
void Remember(int remjob, const DGPTag *tag, const DGPReply *rep)
{ donereq *d;

  if ((!tag->link) || (rep->header.msglen > sizeof(d->rep))) return;
  if ((remjob <= 0) || (remjob >= MAX_REMJOB)) return;
  if (!done) done = (donereq **) calloc(MAX_REMJOB, sizeof(donereq *));
  if (!done) return;
  d = done[remjob];
  if (!d) d = done[remjob] = (donereq *) malloc(sizeof(donereq));
  if (!d) return;
  d->link = tag->link;
  d->seq  = tag->seq;
  d->len  = rep->header.msglen;
  memcpy(d->rep, rep, d->len);
}

static lockwait waits[MAX_LOCKWAIT];                    // in arrival order
static int nwaits = 0;                                  // no. of entries used

static
void SendReply(int sock, DGPReply *rep, void *ctrl)
{ struct nn_iovec iov;
  struct nn_msghdr hdr;
  u_short msg_len;

  if (systab->dgpDUMPMSG)
  { DGP_MsgDump("NetDaemon ", 1, &rep->header, rep->data.len, sock);
  }
  msg_len = rep->header.msglen;
  rep->header.remjob = htonl(rep->header.remjob);       // cvt to network fmt
  rep->header.msglen = htons(rep->header.msglen);
  rep->data.len      = htons(rep->data.len);

  iov.iov_base = rep;
  iov.iov_len  = msg_len;
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov        = &iov;
  hdr.msg_iovlen     = 1;
  hdr.msg_control    = &ctrl;                           // consumed by nanomsg
  hdr.msg_controllen = NN_MSG;
  if (nn_sendmsg(sock, &hdr, 0) < 0)
  { do_log("nn_sendmsg: %s\n", nn_strerror(nn_errno()));
    nn_freemsg(ctrl);
  }
}

static
void SendBatchReply(int sock, u_char *buf, int len, void *ctrl)
{ DGPHeader *header = (DGPHeader *) buf;
  struct nn_iovec iov;
  struct nn_msghdr hdr;

  bzero(header, sizeof(DGPHeader));
  header->code    = DGP_BATCH;
  header->version = DGP_VERSION;
  header->hdrlen  = sizeof(DGPHeader);
  iov.iov_base = buf;
  iov.iov_len  = len;
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov        = &iov;
  hdr.msg_iovlen     = 1;
  hdr.msg_control    = &ctrl;                           // consumed by nanomsg
  hdr.msg_controllen = NN_MSG;
  if (nn_sendmsg(sock, &hdr, 0) < 0)
  { do_log("nn_sendmsg: %s\n", nn_strerror(nn_errno()));
    nn_freemsg(ctrl);
  }
}

// Number of entries of a DGP_BATCH message, 0 if it is not well formed
static
int BatchEntries(const u_char *buf, int bytes)
{ int pos = sizeof(DGPHeader);
  int n = 0;
  u_int len;

  while (pos < bytes)
  { if (bytes - pos < (int) (2 * sizeof(u_int))) return 0;
    bcopy(buf + pos + sizeof(u_int), &len, sizeof(len));
    len = ntohl(len);
    pos += 2 * sizeof(u_int);
    if ((len < sizeof(DGPHeader)) || (len > sizeof(DGPRequest) + sizeof(DGPTag)) ||
        (len > (u_int) (bytes - pos)) || !DGP_BATCHABLE(buf[pos]) ||
        (++n > DGP_BATCH_MAX))
      return 0;
    pos += len;
  }
  return n;
}

// Bytes used by a converted LOCK list, see LCK_StringToLock()
static
size_t LockListSize(int count, cstring *list)
{ size_t pos = 0;
  size_t size;

  while (count-- > 0)
  { size = sizeof(short) + ((cstring *) ((u_char *) list + pos))->len
                         + sizeof(char);
    if (size & 1) size++;
    pos += size;
  }
  return pos;
}

static
void DropLockWait(int i)
{ free(waits[i].list);
  nwaits--;
  memmove(&waits[i], &waits[i+1], (nwaits - i) * sizeof(lockwait));
}

// Append rep as the entry bid of the batch reply in buf, returns the new length
static
int PackReply(u_char *buf, int pos, u_int bid, DGPReply *rep)
{ u_int head[2];
  u_short len = rep->header.msglen;

  head[0] = bid;
  head[1] = htonl(len);
  rep->header.remjob = htonl(rep->header.remjob);       // cvt to network fmt
  rep->header.msglen = htons(len);
  rep->data.len      = htons(rep->data.len);
  memcpy(buf + pos, head, sizeof(head));
  memcpy(buf + pos + sizeof(head), rep, len);
  return pos + sizeof(head) + len;
}

// The reply routing of a batch is used once per message, so a parked entry
// needs its own copy
static
void *CopyCtrl(void *ctrl)
{ size_t len = ((struct nn_cmsghdr *) ctrl)->cmsg_len;
  void *copy = nn_allocmsg(len, 0);

  if (copy) memcpy(copy, ctrl, len);
  return copy;
}

// Retry the parked LOCKs; answer those which succeed, fail or time out
static
void CheckLockWaits(int sock, int giveup)
{ DGPReply rep;
  short s;
  int i;

  for (i = 0; i < nwaits; )
  { s = LCK_Add(waits[i].count, waits[i].list, 0, waits[i].remjob);
    if ((s >= 0) && (0 == partab.jobtab->test) && !giveup &&
        (waits[i].start + systab->dgpLOCKTO >= MTIME(0)))
    { i++;                                              // keep waiting
      continue;
    }
    if (s < 0) DGP_MkError(&rep, s);
    else DGP_MkStatus(&rep, partab.jobtab->test);
    Remember(waits[i].remjob, &waits[i].tag, &rep);
    if (waits[i].wrapped)                               // as a batch of one
    { u_char buf[sizeof(DGPHeader) + 2 * sizeof(u_int) + sizeof(DGPReply)];
      int len = PackReply(buf, sizeof(DGPHeader), waits[i].bid, &rep);

      SendBatchReply(sock, buf, len, waits[i].ctrl);
    }
    else
      SendReply(sock, &rep, waits[i].ctrl);
    DropLockWait(i);
  }
}

// A JOB has sent a new request. Returns 1 if it is nanomsg re-sending the
// LOCK we are already working on, else forgets whatever the JOB waited for.
static
int SameLockWait(int remjob, u_char code, int count, cstring *list, void *ctrl,
                 int wrapped, u_int bid, const DGPTag *tag)
{ int i;

  for (i = 0; i < nwaits; i++)
  { if (waits[i].remjob != remjob) continue;
    if (list && (waits[i].code == code) && (waits[i].count == count) &&
        (0 == memcmp(waits[i].list, list, LockListSize(count, list))))
    { void *c = wrapped ? CopyCtrl(ctrl) : ctrl;

      if (NULL == c) return 1;                          // keep the old one
      nn_freemsg(waits[i].ctrl);
      waits[i].ctrl = c;                                // answer the new one
      waits[i].wrapped = wrapped;
      waits[i].bid = bid;
      waits[i].tag = *tag;
      return 1;
    }
    nn_freemsg(waits[i].ctrl);
    DropLockWait(i);
    break;                                              // at most one per JOB
  }
  return 0;
}

// Park a LOCK request; returns 0 when there is no room for it
static
int AddLockWait(int remjob, u_char code, int count, cstring *list, void *ctrl,
                int wrapped, u_int bid, const DGPTag *tag)
{ cstring *copy;

  if (nwaits == MAX_LOCKWAIT) return 0;
  copy = (cstring *) malloc(LockListSize(count, list));
  if (NULL == copy) return 0;
  memcpy(copy, list, LockListSize(count, list));
  if (wrapped && (NULL == (ctrl = CopyCtrl(ctrl))))
  { free(copy);
    return 0;
  }
  waits[nwaits].wrapped = wrapped;
  waits[nwaits].bid = bid;
  waits[nwaits].tag = *tag;
  waits[nwaits].ctrl = ctrl;
  waits[nwaits].remjob = remjob;
  waits[nwaits].code = code;
  waits[nwaits].count = count;
  waits[nwaits].start = MTIME(0);
  waits[nwaits].list = copy;
  nwaits++;
  return 1;
}

#endif

//-----------------------------------------------------------------------------
// Function: do_netdaemon
// Descript: do network daemon type things
// Input(s): none
// Return:   none
//

extern short getvol(cstring *);


#ifdef MV1_DGP
#define MAX_NETFD        (MAX_REPLICAS+1)

typedef struct __NETFD__ {
    int fd;                                             // FD to check
    int repl;                                           // 0 - sock
                                                        //   OR ith ReplPingRecv
    time_t to;                                          // timeout
} netfd;

int infds[MAX_NETFD];                                   // repl in FDs

void AddNetFD(netfd *fds, int fd, int repl, int to)
{ int i, j;

  if (infds[repl])                                      // already in FDs?
    return;                                             //   done

  j = -1;
  for (i = 0; i < MAX_NETFD; i++)
  { if (-1 == fds[i].fd)                                // empty slot?
    { j = i;                                            // remember
    }
    else if (fds[i].fd == fd)                           // duplicate?
    { do_log("AddNetFD: duplicate entry for fd=%d %ld/%ld @ %ld\n",fd,to,fds[i].to, MTIME(0));
      ASSERT(0);
    }
  }

  ASSERT(j >= 0);                                       // ensure empty slot
  fds[j].fd   = fd;                                     // save fd, repl, to
  fds[j].repl = repl;
  fds[j].to   = to;

  infds[repl] = 1;
}


void MarkReplBroken(netfd *fds, const char *msg, int i, int j, int client)
                                                   // i - fds[], j - dgp_repl[]
{ ASSERT(0 <= i && i < MAX_NETFD);
  ASSERT(0 <= j && j < MAX_REPLICAS);

  partab.dgp_repl[j] = DGP_REPL_BROKEN;                 // mark broken
  do_log("Replication: connection to client system %d is broken (%s)\n",
                       client, msg);
  systab->dgp_repl_lastclnchk[j] = MTIME(0);            // mark checked
  if (fds) fds[i].fd = -1;                              // clear slot

  infds[j+1] = 0;                                       // remove from FDs
}
#endif


void do_netdaemon(void)
{ 
#ifdef MV1_DGP
  int rv;						// return value
  int sock;						// NN socket
  char msg[256];					// message buffer
  char url[128];					// server URL
  int bytes;						// bytes sent
  DGPRequest req;					// DGP request
  DGPReply rep;						// DGP reply
  cstring cstr, *ptr1;					// a cstring
  mvar var, *varptr;					// M variable and ptr
  short s;						// status
  time_t t;						// current time
  u_char old;						// handy u_char
  int remjob;						// remote JOB no.
  int lck_count;					// no. of LOCKs
  cstring *lck_list;					// LOCK list
  DGPData *data;
  label_block *remote_label;				// remote VOL label
  int i, j;						// handy ints
  void *ctrl = NULL;                                    // reply routing header
  static u_char netbuf[DGP_BATCH_BYTES];                // received message
  static u_char outbuf[DGP_BATCH_BYTES];                // replies of a batch
  int inbatch = 0;                                      // doing a DGP_BATCH
  int bleft = 0;                                        // entries to do
  int bpos = 0;                                         // position in netbuf
  int outlen = 0;                                       // used of outbuf
  u_int bid = 0;                                        // id of the entry
  u_char *src = netbuf;                                 // message to do
  DGPTag tag;                                           // .link 0: none
  time_t started = MTIME(0);
  pipestream *ps;                                       // pipelined request
  u_int pseq = 0;                                       // and its sequence
  struct nn_iovec iov;                                  // for nn_recvmsg()
  struct nn_msghdr hdr;
  int client;						// client system ID
  int restart_phase = 1;
  int flags;                                            // $Query() flags
  int to;                                               // timeout
  int dir;                                              // direction
  struct nn_pollfd pfd[MAX_NETFD];                      // for nn_poll()
  int npfd;                                             // no. of nn_pollfd
  netfd fds[MAX_NETFD];                                 // FDs to check
  int pfd2fds[MAX_NETFD];                               // pfd[] to fds[] index
  int epid;                                             // endpoint ID

  for (i = 0; i < MAX_NETFD; i++)                       // clear FDs
  { fds[i].fd = -1;
    infds[i] = 0;
  }

  sock = nn_socket(AF_SP_RAW, NN_REP);                  // replies may be deferred
  if (sock < 0)
  { sprintf(msg, "nn_socket(): %s", nn_strerror(nn_errno()));
    mv1_panic(msg);
  }

  strcpy(url, DGP_GetServerURL((char *) systab->dgpURL,// construct server URL
			systab->dgpPORT + myslot_net));

  rv = nn_bind(sock, url);
  if (rv < 0)
  { nn_close(sock);
    sprintf(msg, "nn_bind(%s): %s", url, nn_strerror(nn_errno()));
    mv1_panic(msg);
  }
  epid = rv;
  // fprintf(stderr,"NetDaemon: bound %d to %s\r\n",sock,url);

  i = 1;                                                // no Nagle delays
  (void) nn_setsockopt(sock, NN_TCP, NN_TCP_NODELAY, &i, sizeof(i));

  to = systab->dgpSNDTO;                                // set send timeout
  if (-1 != to) to *= 1000;                             //   in milliseconds
  rv = nn_setsockopt(sock, NN_SOL_SOCKET, NN_SNDTIMEO, &to, sizeof(to));
  if (rv < 0)
  { nn_close(sock);
    sprintf(msg, "nn_setsockopt(%s): %s\n", url, nn_strerror(nn_errno()));
    mv1_panic(msg);
  }

  do_log("accepting connections on %s\n", url);
  do_log("(RE)START phase...\n");

  AddNetFD(fds, sock, 0, 0);                    // sock, not replica, no timeout

  for (;;)
  { if (bleft) goto Batched;                            // more of a batch

    npfd = 0; t = MTIME(0);
    for (i = 0; i < MAX_NETFD; i++)
    { if (-1 != fds[i].fd)                              // not empty?
      { if (fds[i].to && fds[i].to < t)                 // handle timeout
        { j = fds[i].repl - 1;                          // get replica index
          MarkReplBroken(fds, "timeout", i, j,          // mark broken
                         systab->dgp_repl_clients[j]);
          continue;
        }
        pfd[npfd].fd = fds[i].fd;
        pfd[npfd].events = NN_POLLIN;
        pfd2fds[npfd] = i;                              // save index
        npfd++;
      }
    }
    bytes = -1;                                         // no message
    rv = nn_poll(pfd, npfd, 10);                        // chk for receive/10ms
    if (rv > 0)                                         // any socket ready?
    { for (i = 0; i < npfd; i++)                        // for each pfd[]
      { if (pfd[i].revents & NN_POLLIN)                 // readable?
        { j = pfd2fds[i];                               // get FDs index
          ASSERT(-1 != fds[j].fd);
          if (0 == fds[j].repl)                         // socket?
          { req.data.len = 0;
            iov.iov_base = netbuf;
            iov.iov_len  = sizeof(netbuf);
            memset(&hdr, 0, sizeof(hdr));
            hdr.msg_iov        = &iov;
            hdr.msg_iovlen     = 1;
            hdr.msg_control    = &ctrl;                 // where to reply
            hdr.msg_controllen = NN_MSG;
            bytes = nn_recvmsg(sock, &hdr, 0);          // receive request
            if (bytes < 0)
            { do_log("nn_recvmsg(): %s\n", nn_strerror(nn_errno()));
            }
            else if ((bytes >= (int) sizeof(DGPHeader)) &&
                     (DGP_BATCH == netbuf[0]))
            { bleft = BatchEntries(netbuf, bytes);
              if (!bleft)
              { do_log("malformed batch of %d bytes\n", bytes);
                nn_freemsg(ctrl);
                bytes = -1;
              }
              else
              { bpos = outlen = sizeof(DGPHeader);
                inbatch = 1;
              }
            }

          }
          else
          { s = DGP_ReplPingRecv(fds[j].repl-1);        // get PING reply
            if (s < 0)                                  // failed?
            { int client = systab->dgp_repl_clients[fds[j].repl-1];
              DGP_ReplDisconnect(fds[j].repl-1);        // disconnect
              MarkReplBroken(fds, "DGP_ReplPingRecv", i, fds[j].repl-1, client);
                                                        // mark broken
            }
            infds[fds[j].repl] = 0;                     // remove from FDs
            fds[j].fd = -1;
          }
        }
      }
    }
    if (shm_vols[0]->dismount_flag)		        // dismounting?
    { t = time(0);					// for ctime()
      do_log("Network Daemon %d shutting down\n", myslot);// log success
      CheckLockWaits(sock, 1);                          // answer the waiters
      nn_shutdown(sock, epid);
      nn_close(sock);
      SemStats();                                     	// print sem stats
      shm_vols[0]->wd_tab[myslot].pid = 0;	        // say gone
      exit (0);						// and exit
    }
    if (-1 != systab->dgpREPSRVTO)                      // timeout specified?
    { t = MTIME(0);
      for (i = 0; i < DGP_MAX_SYSTEMS; i++)             // chk replication srvs
      { if (systab->dgp_repl_servers[i])                // connected?
        { if (t - systab->dgp_repl_lastsrvchk[i] > systab->dgpREPSRVTO)
          { do_log("Replication: server system %d timed out\n", i);
            systab->dgp_repl_lastsrvchk[i] = t;
          }
        }
      }
    }
    if (-1 != systab->dgpREPCLNTO)                      // timeout specified?
    { for (i = 0; i < MAX_REPLICAS; i++)                // check clients
      { if (systab->replicas[i].enabled &&              // enabled
            (0 == infds[i+1]) &&                        // AND not in FDs
            (0 != systab->dgp_repl_clients[i]))         // AND has client SYSID?
        { t = MTIME(0);
          if (t - systab->dgp_repl_lastclnchk[i] > systab->dgpREPCLNTO / 2)
          { if (partab.dgp_repl[i] < 0)                 // not connected/broken?
            { s = DGP_ReplConnect(i, 0);                // connect!
              if (s < 0)                                // failed?
              { MarkReplBroken(NULL, "DGP_ReplConnect", 0, i, // mark broken
                               systab->dgp_repl_clients[i]);
              }
              continue;
            }
            s = DGP_ReplPingSend(i);                    // ping it!
            if (s < 0)                                  // failed?
            { int client = systab->dgp_repl_clients[i];
              DGP_ReplDisconnect(i);                    // disconnect
              MarkReplBroken(NULL, "DGP_ReplPingSend", 0, i, client);// mark broken
              continue;
            }
            AddNetFD(fds, partab.dgp_repl[i], i+1, t + systab->dgpREPCLNTO);
          }
        }
      }
    }
    if (nwaits) CheckLockWaits(sock, 0);                // parked LOCKs
    if (bytes < 0)                                      // no message?
    { continue;
    }

    if (!inbatch && (DGP_TXCM == netbuf[0]))            // commit of a TX
    { DGPHeader *h = (DGPHeader *) netbuf;

      partab.dgpREPL_SYSID = 0;                         // a client's updates
      if (DGP_VERSION != h->version)
        DGP_MkError(&rep, -(ERRZ82+ERRMLAST));
      else if (systab->dgpRESTART)
        DGP_MkError(&rep, -(ERRZ85+ERRMLAST));
      else if (bytes > (int) sizeof(netbuf))
        DGP_MkError(&rep, -(ERRZ81+ERRMLAST));
      else
        TPG_ServerCommit(netbuf, bytes, &rep);
      SendReply(sock, &rep, ctrl);
      continue;
    }

Batched:
    src = netbuf;
    if (inbatch)                                        // take the next one
    { u_int head[2];                                    // id, length

      bcopy(netbuf + bpos, head, sizeof(head));
      bid = head[0];
      bytes = ntohl(head[1]);
      src = netbuf + bpos + sizeof(head);
      bpos += sizeof(head) + bytes;
    }
    tag.link = 0;
    if (bytes >= (int) sizeof(DGPHeader))
    { u_short msglen;

      memcpy(&msglen, src + offsetof(DGPHeader, msglen), sizeof(msglen));
      msglen = ntohs(msglen);
      if (bytes == (int) (msglen + sizeof(tag)))
      { memcpy(&tag, src + msglen, sizeof(tag));
        bytes = msglen;
      }
    }
    memcpy(&req, src,
           (bytes < (int) sizeof(req)) ? bytes : (int) sizeof(req));

    ps = NULL;
    req.header.remjob = ntohl(req.header.remjob);	// cvt to host fmt
    req.header.msglen = ntohs(req.header.msglen);
    req.data.len      = ntohs(req.data.len);

    if (bytes != req.header.msglen)			// check request
    { do_log("message size mismatch: received %d, msglen is %d\n",
		bytes, req.header.msglen);
      DGP_MkError(&rep, -(ERRZ81+ERRMLAST));
    }

    rep.header.code = DGP_ERR;
    s = 0;
    varptr = 0;
    remjob = req.header.remjob + 1;			// remote JOB no.

    if (DGP_VERSION != req.header.version)              // another DGP version
    { // NB. the stable branch has no message for ERRZ97
      do_log("DGP version mismatch: received %d, this is %d\n",
             req.header.version, DGP_VERSION);
      DGP_MkError(&rep, -(ERRZ82+ERRMLAST));
      goto Send;
    }

    if (tag.link)                                       // may be a re-send
    { donereq *d = Done(remjob);

      if (d && (d->link == tag.link) && (d->seq == tag.seq))
      { memcpy(&rep, d->rep, d->len);                   // applied already
        goto Send;
      }
      // sent before we started: the daemon before us may have applied it
      if (tag.resent && (ntohs(tag.resent) >= MTIME(0) - started))
      { DGP_MkError(&rep, -(ERRZ96+ERRMLAST));
        goto Send;
      }
    }

    partab.dgpREPL_SYSID = (DGP_F_CASD & req.header.msgflag)
                                ? (0xFF & remjob)
                                : 0;

    if ((DGP_F_PIPE & req.header.msgflag) && (bytes == req.header.msglen))
    { u_int tail[2];                                    // stream, sequence

      req.header.msgflag &= ~DGP_F_PIPE;
      bcopy((u_char *) &req + bytes - sizeof(tail), tail, sizeof(tail));
      ps = PipeStream(remjob, ntohl(tail[0]));
      pseq = ntohl(tail[1]);
      if (NULL == ps) goto Send;                        // no memory: plain ERR
      if (DGP_SYNC == req.header.code)                  // just asking
      { // the probe follows the updates on the same connection, so one
        // which is still missing now has been lost (eg. server restart)
        if ((pseq >= ps->next) && !ps->errseq)
        { ps->errseq = ps->next;
          ps->err = -(ERRZ96+ERRMLAST);
        }
        goto Send;
      }
      if ((pseq != ps->next) || ps->errseq)             // not to be applied
      { if ((pseq > ps->next) && !ps->errseq)           // something got lost
        { ps->errseq = ps->next;
          ps->err = -(ERRZ96+ERRMLAST);
        }
        else if (pseq == ps->next)
          ps->next++;
        goto Send;
      }
    }

    // do_log("REPL_SYSID = $%X\n", partab.dgpREPL_SYSID);
    // do_log("received request %d(len=%d)\n", req.header.code, req.header.msglen);
    if (systab->dgpDUMPMSG)
    { DGP_MsgDump("NetDaemon ", 0, &req.header, req.data.len, sock);
    }

    // NB. when ULOK' system ID is 255, the LO(remjob) contains
    //     the DGP SYSID of the remote system
    // NB. replication messages contains DGP SYSJOB numbers
    if ((req.header.code != DGP_ULOK)
                && (0 == (DGP_F_CASD & req.header.msgflag)))
    { ASSERT((MAX_JOB-1 < remjob) && (remjob < 0xFF001)); // validate
    }

    client = DGP_SYSID(remjob);
    lck_count = 0;
    MEM_BARRIER;
    if (/*(255 != client) &&*/				// not a system msg
        (systab->dgpRESTART))				//   AND restart phase?
    { // fprintf(stderr,"sending restart to %d (code=%d)\n",client,req.header.code); fflush(stderr);
      DGP_MkError(&rep, -(ERRZ85+ERRMLAST));		//   make reply
      goto Send;					//   and send
    } else if (restart_phase)
    { do_log("Normal message processing...\n");
      restart_phase = 0;
    }

    if ((req.header.code > DGP_ZDAL) && (DGP_MNTV != req.header.code) &&
        (DGP_RPOS != req.header.code) && (DGP_RAPPLY != req.header.code) &&
        (DGP_TXRD != req.header.code))
    { old = req.data.buf[req.data.len];			// patch GLB name
      req.data.buf[req.data.len] = '\0';
      // fprintf(stderr,"got GLB=[%s] (len=%d)\n", (char *) &req.data.buf[0], req.data.len);
      s = UTIL_MvarFromCStr((cstring *) &req.data, &var);
      // fprintf(stderr,"GLB=[%s]\n", &db_var.name.var_cu[0]); fflush(stderr);
      if (s < 0) goto Error;
      req.data.buf[req.data.len] = old;
      if ((var.uci != UCI_IS_LOCALVAR) &&               // a global without
          ((0 == var.volset) || (0 == var.uci)))        //   VOL or UCI ?
      { s = -ERRM26;                                    // reject, don't die
        goto Error;
      }
      varptr = &var;
    }
    if (req.header.code <= DGP_ZDAL)
    { data = (DGPData *) &(req.data.buf[req.data.len]);
      lck_count = ntohs(data->len);			// #LOCK entries
      ptr1 = (cstring *) &req.data.buf[0];		// convert LOCK entries
      s = LCK_StringToLock(lck_count, ptr1, &cstr);
      if (s < 0) goto Error;
      lck_list = &cstr;
    }

    if (nwaits &&                                       // JOB was waiting?
        SameLockWait(remjob, req.header.code, lck_count,
                     ((DGP_LOKV == req.header.code) ||
                      (DGP_ZALL == req.header.code)) ? lck_list : NULL, ctrl,
                     inbatch, bid, &tag))
    { goto Parked;
    }

    // $ORDER, $QUERY and $DATA set the value only if there is one, and cstr
    // still holds what an earlier request left there
    if ((DGP_ORDV == req.header.code) || (DGP_QRYV == req.header.code) ||
        (DGP_DATV == req.header.code))
      cstr.len = VAR_UNDEFINED;

    switch (req.header.code)
    { case DGP_MNTV:
        req.data.buf[req.data.len] = '\0';		// terminate VOL name
        s = getvol((cstring *) &req.data);		// get volume by name
        if (s < 0) goto Error;				// not found ?
	if (shm_vols[s-1]->local_name[0])		// remote volume ?
	{ s = -(ERRZ84+ERRMLAST);			//   report error
	  goto Error;
	}
	while (SemOp( SEM_SYS, -systab->maxjob))
                ;
        DGP_MkValue(&rep, SIZEOF_LABEL_BLOCK,		// copy VOL label
		    (u_char *) SHM_GET(shm_vols[s-1]->vollab_ref));
	SemOp( SEM_SYS, systab->maxjob);
        remote_label = (label_block *) &rep.data.buf[0];
							// cvt to network fmt
	remote_label->magic        = htonl(remote_label->magic);
	remote_label->max_block    = htonl(remote_label->max_block);
	remote_label->header_bytes = htonl(remote_label->header_bytes);
	remote_label->block_size   = htonl(remote_label->block_size);
        remote_label->db_ver	   = htons(remote_label->db_ver);
        for (i = 0; i < UCIS; i++)
          remote_label->uci[i].global = htonl(remote_label->uci[i].global);
	remote_label->txid         = htonll(remote_label->txid);
        break;
      case DGP_LOKV: 
        s = LCK_Old(lck_count, lck_list, 0, remjob);    // try once
        if (s < 0) goto Error;
        if (lck_count && !partab.jobtab->test && systab->dgpLOCKTO &&
            AddLockWait(remjob, DGP_LOKV, lck_count, lck_list, ctrl,
                        inbatch, bid, &tag))
          goto Parked;                                  // answer later
        DGP_MkStatus(&rep, partab.jobtab->test);
        break;
      case DGP_ULOK: 
        LCK_Remove(remjob);
        DGP_MkStatus(&rep, 0);
        break;
      case DGP_ZALL: 
        s = LCK_Add(lck_count, lck_list, 0, remjob);    // try once
        if (s < 0) goto Error;
        if (!partab.jobtab->test && systab->dgpLOCKTO &&
            AddLockWait(remjob, DGP_ZALL, lck_count, lck_list, ctrl,
                        inbatch, bid, &tag))
          goto Parked;                                  // answer later
        DGP_MkStatus(&rep, partab.jobtab->test);
        break;
      case DGP_ZDAL: 
        s = LCK_Sub(lck_count, lck_list, remjob);
        if (s < 0) goto Error;
        DGP_MkStatus(&rep, s);
        break;
      case DGP_BLKV:
        ptr1 = (cstring *) (&req.data.buf[req.data.len]);
        ptr1->len = ntohs(ptr1->len);
        s = RB_ServerLeaf(varptr, ptr1, &rep.data.buf[0]);
        if (s < 0) goto Error;
        DGP_MkValue(&rep, s, &rep.data.buf[0]);
        break;
      case DGP_GETV:
	s = DB_Get(varptr, &rep.data.buf[0]);
	if (s < 0) goto Error;
	DGP_MkValue(&rep, s, &rep.data.buf[0]);
        break;
      case DGP_RPOS:                                    // optional replica
        s = DGP_ReplPosition(&req, &rep);
        if (s < 0) goto Error;
        break;
      case DGP_RAPPLY:
        s = DGP_ReplApply(&req, &rep);
        if (s < 0) goto Error;
        break;
      case DGP_SETV:
        ptr1 = (cstring *) (&req.data.buf[req.data.len]);
	ptr1->len = ntohs(ptr1->len);			// cvt to host fmt
	s = DB_Set(varptr, ptr1);
	if (s < 0) goto Error;
	DGP_MkStatus(&rep, s);
        break;
      case DGP_ZINC:
        ptr1 = (cstring *) (&req.data.buf[req.data.len]);
	ptr1->len = ntohs(ptr1->len);			// cvt to host fmt
        ptr1->buf[ptr1->len] = '\0';
	// fprintf(stderr,"ptr1->len=%d ptr1->buf=%s\n",ptr1->len,&ptr1->buf[0]); fflush(stderr);
        s = Dzincrement2((cstring *) &rep.data, varptr, ptr1);
        if (s < 0) goto Error;
        DGP_MkValue(&rep, s, &rep.data.buf[0]);
        break;
      case DGP_KILV:
        s = DB_KillEx(varptr, req.header.msgflag);
	if (s < 0) goto Error;
	DGP_MkStatus(&rep, s);
	break;
      case DGP_ORDV: 
        dir = (DGP_F_PREV & req.header.msgflag) ? -1 : 1;
        if (-1 == dir)
        { if (varptr->slen &&
              varptr->key[varptr->slen - 2] == 0 &&
              varptr->key[varptr->slen - 1] == 0)
          { varptr->key[varptr->slen - 2] = 255;
          }
        }
        s = DB_OrderEx(varptr, 
                       &rep.data.buf[0],
                       dir,
                       DGP_F_RDAT & req.header.msgflag ? &cstr : NULL);
        // fprintf(stderr,"DB_OrderEx: %d\n",s);
        if (s < 0) goto Error;
        DGP_MkValue(&rep, s, &rep.data.buf[0]);
        if (DGP_F_RDAT & req.header.msgflag)
        { DGP_AppendValue(&rep, cstr.len, &cstr.buf[0]);
        }
        break;
      case DGP_QRYV:
        flags = GLO_DOCVT;
        if (DGP_F_NOUCI & req.header.msgflag) flags += GLO_NOUCI;
        if (DGP_F_NOVOL & req.header.msgflag) flags += GLO_NOVOL;
        dir = (DGP_F_PREV & req.header.msgflag) ? -1 : 1;
        if (-1 == dir)
        { if (varptr->slen &&
              varptr->key[varptr->slen - 2] == 0 &&
              varptr->key[varptr->slen - 1] == 0)
          { varptr->key[varptr->slen - 2] = 255;
          }
        }
        s = DB_QueryEx(varptr, 
                       &rep.data.buf[0],
                       dir,
                       flags,
		       DGP_F_RDAT & req.header.msgflag ? &cstr : NULL);
        if (s < 0) goto Error;
        DGP_MkValue(&rep, s, &rep.data.buf[0]);
        if (DGP_F_RDAT & req.header.msgflag)
        { DGP_AppendValue(&rep, cstr.len, &cstr.buf[0]);
        }
        break;
      case DGP_DATV: 
        s = DB_DataEx(varptr, 
                      &rep.data.buf[0],
		      DGP_F_RDAT & req.header.msgflag ? &cstr : NULL);
        if (s < 0) goto Error;
        DGP_MkValue(&rep, s, &rep.data.buf[0]);
        if (DGP_F_RDAT & req.header.msgflag)
        { DGP_AppendValue(&rep, cstr.len, &cstr.buf[0]);
        }
	break;
      case DGP_TXRD:
        s = TPG_ServerRead(&req, &rep);
        if (s < 0) goto Error;
        break;
      case DGP_PING:
        if (systab->dgp_repl_servers[client])
          systab->dgp_repl_lastsrvchk[client] = MTIME(0);
        s = htons(systab->dgpID);
	DGP_MkValue(&rep, sizeof(s), (u_char *) &s);
        break;
      case DGP_RSTA:
        systab->dgp_repl_servers[client] = 1;
        systab->dgp_repl_lastsrvchk[client] = MTIME(0);
        DGP_MkStatus(&rep, 0);
        break;
      case DGP_REND:
        systab->dgp_repl_servers[client] = 0;
        systab->dgp_repl_lastsrvchk[client] = 0;
        DGP_MkStatus(&rep, 0);
        break;
      default:
        do_log("unknown message code: %d\n", req.header.code);
        s = -(ERRZ82+ERRMLAST);
Error:  DGP_MkError(&rep, s);
    }

Send:
    if (ps)                                             // pipelined?
    { if ((DGP_SYNC != req.header.code) && (pseq == ps->next) && !ps->errseq)
      { if (DGP_SER == rep.header.code)                 // it failed
        { ps->errseq = pseq;
          ps->err = rep.data.len;
        }
        ps->next++;
      }
      PipeReply(&rep, ps);
    }
    if (DGP_ERR == rep.header.code)
      DGP_MkError(&rep, -(ERRZ82+ERRMLAST));

    if (tag.link) Remember(remjob, &tag, &rep);

    if (inbatch)                                        // collect the replies
    { outlen = PackReply(outbuf, outlen, bid, &rep);
      if (--bleft) continue;
      inbatch = 0;
      SendBatchReply(sock, outbuf, outlen, ctrl);
      continue;
    }
    SendReply(sock, &rep, ctrl);
    continue;

Parked:                                                 // no reply for now
    if (inbatch)
    { if (--bleft) continue;
      inbatch = 0;                                      // answer the batch,
      SendBatchReply(sock, outbuf, outlen, ctrl);       //   maybe empty
    }
  }
#else
  for (;;)
    MSLEEP(1000);
#endif
}


//-----------------------------------------------------------------------------
// Function: Net_Daemon
// Descript: Start network daemon for passed in slot and vol#
// Input(s): slot# and Vol#
// Return:   0 -> Ok, any non-zero = error
//

int Net_Daemon(int slot, int vol)			// start a daemon
{ int i;						// a handy int 
  int k;						// and another
  int fit;						// for fork ret
  char logfile[100];					// daemon log file name
  FILE *a;						// file pointer
  time_t t;						// for ctime()

  volnum = vol;						// save vol# here

  fit = ForkIt(-1);					// start a daemon
  if (fit > 0)						// check for ok (parent)
  { shm_vols[volnum-1]->wd_tab[slot].pid = fit;	// put in childs pid
    shm_vols[volnum-1]->wd_tab[slot].type = WD_NET;	// network daemon
    return (0);						// return (am parent)
  }							// end parent code
  if (fit < 0)
  { return (errno);					// die on error
  }

  setSignal( SIGINT, CATCH );                           // catch Control-C

  curr_lock = 0;					// clear lock flag
  bzero(semtab, sizeof(semtab));
  curr_sem_init = 1;
  for (i = 0; i < MAX_VOL; i++)
  { last_map_write[i] = (time_t) 0;                     // clear last map write
    dbfds[i] = 0;                                       // db file desc.
    jnl_fds[i] = 0;					// jrn file desc.
  }
  mypid = 0;

  // -- Create log file name --
  k = strlen(shm_vols[0]->file_name);		// get len of filename
  for (i=(k-1); (shm_vols[0]->file_name[i] != '/') && (i > -1); i--);
  							// find last '/'
  strncpy( logfile, shm_vols[0]->file_name, (i+1) );	// copy to log filename
  logfile[(i+1)] = (char) '\0';				// terminate JIC

  sprintf(&logfile[strlen(logfile)],"netdaemon_%d.log",slot); // add slot to nm
  myslot = slot;					// remember my slot
  myslot_net = myslot - shm_vols[0]->num_of_daemons; // remember network slot

  partab.jobtab = &shm_jobs[systab->maxjob + myslot_net];// dummy jobtab
  partab.jobtab->pid = getpid();
  partab.daemon = 1;                                    // mark as daemon

  // setup jobtab entries
  partab.jobtab->precision = systab->precision;		// decimal precision
  partab.jobtab->start_len = 				// store start date/time
    Vhorolog(partab.jobtab->start_dh);
  partab.jobtab->zjuDATA_len = 0;                       // init ZJU
  partab.jobtab->zjuDATA[0] = '\0';
  partab.jobtab->dostk[0].type = TYPE_JOB;		// ensure slot 0 has val
  SHM_GET(shm_vols[0]->last_blk_used_ref)[MV1_PID] = 0;		// clear last glb block
  SHM_GET(shm_vols[0]->last_blk_written_ref)[MV1_PID] = 0;	// clear last written

  partab.debug = 0;					// clear debug flag
  partab.sstk_start = &sstk[0];				// address of sstk
  partab.sstk_last = &sstk[MAX_SSTK];			// and the last char
  partab.varlst = NULL;

  for (i = 0; i < MAX_VOL; i++)                         // clear partab entries
  { partab.dgp_sock[i] = -1;
    partab.vol_fds[i] = 0;
    partab.jnl_fds[i] = 0;
  }
#ifdef MV1_DGP
  for (i = 0; i < MAX_REPLICAS; i++)
  { partab.dgp_repl[i] = DGP_REPL_DISCONNECTED;         // clear repl. socket
  }
#endif

  partab.jobtab->attention = 0;
  partab.jobtab->trap = 0;
  partab.jobtab->async_error = 0;

  // --- Reopen stdin, stdout, and stderr ( logfile ) ---
  a = freopen("/dev/null","r",stdin);			// stdin to bitbucket
  a = freopen("/dev/null","w",stdout);			// stdout to bitbucket
  a = freopen(logfile,"a",stderr);			// stderr to logfile
  if (!a) return (errno);			        // check for error

  dbfds[0] = open(shm_vols[0]->file_name, O_RDONLY);	// open database rdonly
  if (dbfds[0] < 0)
  { do_log("Cannot open database file %s\n",
                  shm_vols[0]->file_name);
    return(errno);					// check for error
  }
  partab.vol_fds[0] = dbfds[0];				// make sure fd is right

  t = time(0);						// for ctime()
  do_log("Network Daemon %d started successfully\n", myslot);   // log success

  i = MSLEEP(1000);					// wait a bit

  do_netdaemon();					// do something

  return 0;						// never gets here
}

//-----------------------------------------------------------------------------
// Function: DB_Daemon
// Descript: Start daemon for passed in slot and vol#
// Input(s): slot# and Vol#
// Return:   0 -> Ok, any non-zero = error
//

u_char *wrbuf = 0;

int DB_Daemon(int slot, int vol)			// start a daemon
{ int i;						// a handy int 
  int k;						// and another
  int fit;						// for fork ret
  char logfile[100];					// daemon log file name
  FILE *a;						// file pointer
  time_t t;						// for ctime()

  volnum = vol;						// save vol# here

  fit = ForkIt(-1);					// start a daemon
  if (fit > 0)						// check for ok (parent)
  { shm_vols[volnum-1]->wd_tab[slot].pid = fit;	// put in childs pid
    shm_vols[volnum-1]->wd_tab[slot].type = WD_WRITE;// write daemon
    return (0);						// return (am parent)
  }							// end parent code
  if (fit < 0)
  { return (errno);					// die on error
  }

  setSignal( SIGINT, CATCH );                           // catch Control-C

  curr_lock = 0;					// clear lock flag
  bzero(semtab, sizeof(semtab));
  curr_sem_init = 1;
  last_daemon_check = (time_t) 0;                       // last daemon check
  for (i = 0; i < MAX_VOL; i++)
  { last_map_write[i] = (time_t) 0;                     // clear last map write
    dbfds[i] = 0;                                       // db file desc.
    jnl_fds[i] = 0;                                     // clear jrn file desc.
    jnl_seq[i] = 0;					// clear jrn file seq.
    last_sync[i] = time(0) + DEFAULT_GBSYNC;            // global buffer sync
  }
  mypid = 0;

  // -- Create log file name --
  k = strlen(shm_vols[0]->file_name);		// get len of filename
  for (i=(k-1); (shm_vols[0]->file_name[i] != '/') && (i > -1); i--);
  							// find last '/'
  strncpy( logfile, shm_vols[0]->file_name, (i+1) );	// copy to log filename
  logfile[(i+1)] = (char) '\0';				// terminate JIC

  sprintf(&logfile[strlen(logfile)],"daemon_%d.log",slot); // add slot to name
  myslot = slot;					// remember my slot

  if (!myslot)                                          // clear #stalls
  { old_stalls = 0;
    last_do_rest = (time_t) 0;
#ifdef MV1_MAXDBOPS
    stat_dbops(old_dbops);
    old_sum_dbops = 0;
    for (i = 0; i < MAX_VOL; i++)
      old_sum_dbops += old_dbops[i];
#endif
  }

  // --- Reopen stdin, stdout, and stderr ( logfile ) ---
  a = freopen("/dev/null","r",stdin);			// stdin to bitbucket
  a = freopen("/dev/null","w",stdout);			// stdout to bitbucket
  a = freopen(logfile,"a",stderr);			// stderr to logfile
  if (!a) return (errno);			        // check for error

  dbfds[0] = OpenFile(shm_vols[0]->file_name, O_RDWR);// open database r/wr
  if (dbfds[0] < 0)
  { do_log("Cannot open database file %s\n",
                  shm_vols[0]->file_name);
    return(errno);					// check for error
  }

  t = time(0);						// for ctime()
  do_log("Daemon %d started successfully\n", myslot);   // log success

  SLOT_JRN       =  0;                                  // default Daemon 0
  SLOT_VOLSYNC   = -1;                                  // default none
  if (shm_vols[0]->num_of_daemons > 1)               // more than 1 daemons ?
    SLOT_JRN     =  1;                                  //   be Daemon 1
  if (shm_vols[0]->num_of_daemons > 2)               // more than 2 daemons ?
    SLOT_VOLSYNC =  2;                                  //   be Daemon 2

  if ((shm_vols[0]->upto) && (!myslot))		// if map needs check
  { ic_map(-3, 0, dbfds[0]);				// doit
  }

  i = MSLEEP(1000);					// wait a bit

  while (TRUE)						// forever
  { MEM_BARRIER;
    if ((systab->dgpRESTART) &&				// DGP RESTART phase ?
        (MTIME(0) > systab->dgpRESTART))		//   and time passed
    { systab->dgpRESTART = 0;				//   leave RESTART phase
      MEM_BARRIER;
    }

    RestUntilPressure();                                // adaptive, queue-aware rest
    do_daemon();					// do something
  }
  return 0;						// never gets here
}

//-----------------------------------------------------------------------------
// Function: do_daemon
// Descript: do daemon type things
// Input(s): none
// Return:   none
//

void do_daemon()					// do something
{ time_t t;						// for ctime()
#ifdef MV1_CKIT
  void *qentry;                                         // queue entry
#endif
  int vol;                                              // vol[] index
  int dirtyQr, garbQr;                                  // queue read indices
start:
  systab->Mtime = time(0);
  if (!myslot)                                          // update RESTTIME
  { do_rest();
  }

  daemon_check();					// ensure all running
  if (shm_vols[0]->wd_tab[myslot].doing == DOING_NOTHING)
  { for (vol = 0; vol < MAX_VOL; vol++)
    { if (shm_vols[vol]->local_name[0])		// remote VOL ?
	continue;					//   skip it
      if (NULL == SHM_GET(shm_vols[vol]->vollab_ref))             // stop at first
        break;                                          //   not mounted
      if ((!myslot) &&                                  // first daemon ?
          (shm_vols[vol]->map_dirty_flag) &&         //   vol map dirty ?
          (MTIME(0) != last_map_write[vol]))            //     not updated ?
      { do_map_write(vol);				// write map
      }							// end map write
      if ((SLOT_JRN == myslot) &&
          (SHM_GET(shm_vols[vol]->vollab_ref)->journal_available) && // jrn available ?
          (shm_vols[vol]->lastdojrn < MTIME(0)) &&   // DoJrn is old ?
          (shm_vols[vol]->jrnbufsize))               // has records ?
      { do_jrnflush(vol);                               // do jrn flush
      }
      if ((SLOT_VOLSYNC == myslot) &&
          (shm_vols[vol]->gbsync) &&                 // need sync ?
          (0 == shm_vols[vol]->writelock) &&         //   not locked ?
          (last_sync[vol] < MTIME(0)))                  //     sync is over ?
      { do_volsync(vol);                                // do volume sync
      }
    }                                                   // end foreach vol
    // DB_Daemon already waited the adaptive ZRestTime before entering here.
    // Once awake, check the queues even if the previous batch finished
    // within the same wall-clock second. The old MILLITIME gate used
    // second-resolution Mtime and could suppress work for nearly a second.
    {
    while (SemOp(SEM_WD, WRITE));
#ifdef MV1_CKIT
    if (ck_ring_dequeue_spmc(                           // any writes?
                &shm_vols[0]->dirtyQ,
                &shm_vols[0]->dirtyQBuffer[0],
                &qentry))
    { SHM_SET(shm_vols[0]->wd_tab[myslot].currmsg.gbddata_ref
        , (gbd *)ShmDecode((uintptr_t)qentry));          // get
      shm_vols[0]->wd_tab[myslot].doing = DOING_WRITE;
    } else if (ck_ring_dequeue_spmc(                    // any garbage?
                &shm_vols[0]->garbQ,
                &shm_vols[0]->garbQBuffer[0],
                &qentry))
    { shm_vols[0]->wd_tab[myslot].currmsg.intdata
        = (u_int) qentry;                               // get
      shm_vols[0]->wd_tab[myslot].doing = DOING_GARB;
    }
#else
    dirtyQr = shm_vols[0]->dirtyQr;
    garbQr  = shm_vols[0]->garbQr;
    if (SHM_GET(shm_vols[0]->dirtyQ_ref[dirtyQr]) != NULL)	// any writes?
    { SHM_SET(shm_vols[0]->wd_tab[myslot].currmsg.gbddata_ref
        , SHM_GET(shm_vols[0]->dirtyQ_ref[dirtyQr]));              // get
      shm_vols[0]->wd_tab[myslot].doing = DOING_WRITE;
      SHM_SET(shm_vols[0]->dirtyQ_ref[dirtyQr], NULL);
      shm_vols[0]->dirtyQr = (dirtyQr+1) & (NUM_DIRTY-1); // increment ptr
    }
    else if (shm_vols[0]->garbQ[garbQr]) 	        // any garbage?
    { shm_vols[0]->wd_tab[myslot].currmsg.intdata
        = shm_vols[0]->garbQ[garbQr];                // get
      shm_vols[0]->wd_tab[myslot].doing = DOING_GARB;
      shm_vols[0]->garbQ[garbQr] = 0;
      shm_vols[0]->garbQr = (garbQr+1) & (NUM_GARB-1); // increment ptr
    }

#endif
    SemOp(SEM_WD, -WRITE);
    }
  }							// end looking for work

  // XXX most ne lehessen kulon/kulon dismount-olni, csak egyben
  if (shm_vols[0]->wd_tab[myslot].doing == DOING_NOTHING)
  { if (shm_vols[0]->dismount_flag)		        // dismounting?
    { if (myslot)					// first?
      { shm_vols[0]->wd_tab[myslot].pid = 0;	        // say gone
        t = time(0);					// for ctime()
	do_log("Daemon %d shutting down\n", myslot);	// log success
        SemStats();                                     // print sem stats
        exit (0);					// and exit
      }
      do_dismount();				        // dismount it
      exit (0);					        // and exit
    }							// end dismount code
    else
    { return;						// nothing to do
    }
  }
  if (shm_vols[0]->wd_tab[myslot].doing == DOING_WRITE)
  { ASSERT(SHM_GET(shm_vols[0]->wd_tab[myslot].currmsg.gbddata_ref) != NULL);
    do_write();						// do it 
    goto start;						// try again
  }
  if (shm_vols[0]->wd_tab[myslot].doing == DOING_GARB)
  { do_garb();						// or this 
    goto start;						// try again
  }
  return;						// can't get here
}

//-----------------------------------------------------------------------------
// Function: do_dismount
// Descript: Dismount current volnum
// Input(s): none
// Return:   none
//

void do_dismount()					// dismount volnum
{ int i;						// handy int
  int j;						// and another
  int pid;						// for jobs
  struct shmid_ds sbuf;					// for shmctl
  off_t off;                                            // for lseek
  int vol;                                              // vol[] index
  char msg[128];                                        // msg buffer
  int jfd;                                              // jrn file desc.
  int num_daemons;					// num of all daemons

  i = shmctl(shm_vols[0]->shm_id, (IPC_RMID), &sbuf); //remove share
  // NB. network daemons have jobtab entries, they are stopped here
							// for each job
  for (i = 0; i < systab->maxjob + shm_vols[0]->num_of_net_daemons; i++)
  { pid = shm_jobs[i].pid;			// get pid
    if (pid)						// if pid != 0
    if (kill( pid, SIGTERM))				// kill this one
    { shm_jobs[i].trap = 1 << SIGTERM;		// say go away
      shm_jobs[i].attention = 1;			// look at it
    }
  }

  for (vol = 0; vol < MAX_VOL; vol++)                   // flush journal
  { if (shm_vols[vol]->local_name[0])		// remote VOL ?
      continue;						//   skip it
    if (NULL == SHM_GET(shm_vols[vol]->vollab_ref))               // stop if not mounted
      break;
    jfd = attach_jrn(vol, &jnl_fds[0], &jnl_seq[0]);    // attach jrn file
    if (jfd > 0)
    { j = FlushJournal(vol, jfd, 1);
      if (j < 0)
      { do_log("Failed to flush journal file %s: Last failed - %d\n",
	          SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, errno);
      }
      close(jfd);
    }
  }                                                     // end journal stuff 

  for (vol = 0; vol < MAX_VOL; vol++)                   // check vol maps
  { if (shm_vols[vol]->local_name[0])		// remote VOL ?
      continue;						//   skip it
    if (NULL == SHM_GET(shm_vols[vol]->vollab_ref))               // stop at first
      break;                                            //   not mounted
    if (shm_vols[vol]->map_dirty_flag)               // vol map dirty ?
    { do_mount2(vol, 0);                                // mount db file
                                                        //   don't panic
      if (dbfds[vol] < 0)                               // failed, cont.
        continue;

      off = lseek( dbfds[vol], 0, SEEK_SET);	        // move to start of file
      if (off < 0)
      { sprintf(msg, "do_daemon: lseek() to start of vol %d failed", vol);
        mv1_panic(msg);
      }
      i = DB_WriteFull( dbfds[vol], SHM_GET(shm_vols[vol]->vollab_ref),
              SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes);  // map/label
      if (i < 0)
      { sprintf(msg, "do_daemon: write() map block of vol %d failed", vol);
        mv1_panic(msg);
      }
      shm_vols[vol]->map_dirty_flag = 0;	        // unset dirty flag
    }
  }

  for (vol = 0; vol < MAX_VOL; vol++)
  { if (shm_vols[vol]->local_name[0])		// remote VOL ?
      continue;						//   skip it
    if (NULL == SHM_GET(shm_vols[vol]->vollab_ref))               // stop if not mounted
      break;
    for (i=0; i<shm_vols[vol]->num_gbd; i++)	        // look for unwritten
    { if (dbfds[vol] < 0)                               // failed, cont.
        continue;
      if ((SHM_GET(shm_vols[vol]->gbd_head_ref)[i].block) && 	// if there is a blk
          (0 < SHM_GET(shm_vols[vol]->gbd_head_ref)[i].last_accessed) &&
	  (SHM_GET(SHM_GET(shm_vols[vol]->gbd_head_ref)[i].dirty_ref)))
      { SHM_SET(SHM_GET(shm_vols[vol]->gbd_head_ref)[i].dirty_ref
          , &SHM_GET(shm_vols[vol]->gbd_head_ref)[i]); 	        // point at self

        SHM_SET(shm_vols[0]->wd_tab[0].currmsg.gbddata_ref     // add to our struct
	  , &SHM_GET(shm_vols[vol]->gbd_head_ref)[i]);
        do_write();					// write it
      }							// end gbd has blk
    }							// end blk search
  }

  i = 1;
  while (i)						// while theres pids
  { i = 0;						// reset pid counter
    while (SemOp( SEM_WD, WRITE ));			// lock daemon table
    num_daemons = shm_vols[0]->num_of_daemons +	// write daemons
		  shm_vols[0]->num_of_net_daemons;	// network daemons
    for (j=1; j<num_daemons; j++)    			// search
    { if (shm_vols[0]->wd_tab[j].pid)
      { if (kill(shm_vols[0]->wd_tab[j].pid, 0))
        { if (errno == ESRCH)				// if no such
          { shm_vols[0]->wd_tab[j].pid = 0;	        // clear it
          }
          else
          { i = 1;					// remember still there
	  }
        }
	else
	{ i = 1;
	}
      }
    }
    SemOp( SEM_WD, -WRITE );				// unlock daemon table
    if (i)						// if pids still around
    { MSLEEP(1000);					// wait a second...
    }
  }							// end wait for daemons
  SemStats();                                           // print sem stats
  do_log("Writing out clean flag as clean\n");          // operation
  for (vol = 0; vol < MAX_VOL; vol++)
  { if (shm_vols[vol]->local_name[0])		// remote VOL ?
      continue;						//   skip it
    if (NULL == SHM_GET(shm_vols[vol]->vollab_ref))               // stop if not mounted
      break;
    do_mount2(vol, 0);                                  // mount db file
                                                        //   don't panic
    if (dbfds[vol] < 0)                                 // failed, cont.
      continue;

    SHM_GET(shm_vols[vol]->vollab_ref)->clean = 1;		// set database as clean
    off =lseek( dbfds[vol], 0, SEEK_SET);		// seek to start of file
    if (off < 0)
    { do_log("do_dismount: lseek() to start of file failed");
    }
    i = DB_WriteFull( dbfds[vol], 				// write to database
	 SHM_GET(shm_vols[vol]->vollab_ref), 		        // the map/label block
	 SHM_GET(shm_vols[vol]->vollab_ref)->		        // with the clean
	 header_bytes );				// flag set.
    if (i != SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes )
    { do_log("do_dismount: write() map block failed");
    }   
    close(dbfds[vol]);                                  // close db file
  }
  i = semctl(systab->sem_id, 0, (IPC_RMID), NULL);	// remove the semaphores
  if (i)
  { do_log("do_dismount: semctl() failed to remove semaphores");
  }
  return;						// done
}

//-----------------------------------------------------------------------------
// Function: do_write
// Descript: Write out dirty GBDs
// Input(s): none
// Return:   none
//

#define ZOTTED  ((time_t)-1)

void do_write()						// write GBDs
{ off_t file_off;                               	// for lseek() et al
  int i;						// a handy int
  gbd *gbdptr;						// for the gbd
  gbd *lastptr = NULL;					// for the gbd
  u_int blkno;                                          // block#
  DB_Block *wrbuf;                                      // write buffer
  int vol;                                              // vol[] index
  char msg[128];                                        // msg buffer

  gbdptr = SHM_GET(shm_vols[0]->			        // get the gbdptr
                wd_tab[myslot].currmsg.gbddata_ref);		// from daemon table

  if (!gbdptr)
  { shm_vols[0]->wd_tab[myslot].doing = DOING_NOTHING;
    mv1_panic("Daemon: write msg gbd is NULL");		// check for null
  }

  // NB. same volnums in a chain
  volnum = gbdptr->vol + 1;                             // set volnum

  if (!curr_lock)					// if we need a lock
  { while (SemOp( SEM_GLOBAL, READ));			// take a read lock
  }
  while (TRUE)						// until we break
  { if (GBD_ACCESSED(gbdptr) == ZOTTED)		// if garbaged
    { gbdptr->block = 0;				// just zot the block
      // shm_vols[vol]->stats.eventcnt++;
    }
    else						// do a write
    { blkno = gbdptr->block;                            // get blkno
      vol   = gbdptr->vol;                              //   and volume
      do_mount(vol);                                    // mount db file
      Check_BlockNo(vol, blkno,				// because of ^IC
		    CBN_INRANGE,			// check only range
                    "Write_Chain", 0, 0, 1);     	// validity
      wrbuf = SHM_GET(gbdptr->mem_ref);
      file_off = (off_t) blkno - 1;	                // block#
      file_off = (file_off * (off_t)
                        SHM_GET(shm_vols[vol]->vollab_ref)->block_size)
		 + (off_t) SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes;
      file_off = lseek( dbfds[vol], file_off, SEEK_SET);// Seek to block
      if (file_off < 1)
      { shm_vols[vol]->stats.diskerrors++;	        // count an error
        sprintf(msg, "lseek of vol %d failed in Write_Chain()!!", vol);
        mv1_panic(msg);                                 // die on error
      }
      wrbuf->bkprevno = SHM_GET(shm_vols[vol]->vollab_ref)->bkprevno;
      i = DB_WriteFull( dbfds[vol], wrbuf,
		 SHM_GET(shm_vols[vol]->vollab_ref)->block_size); // write it
      if (i < 0)
      { shm_vols[vol]->stats.diskerrors++;	        // count an error
        sprintf(msg, "write of vol %d failed in Write_Chain()!!", vol);   
        mv1_panic(msg);                                 // die on error
      }
      ATOMIC_INCREMENT(shm_vols[vol]->stats.phywt);  // count a write
    }							// end write code

    if (!SHM_GET(gbdptr->dirty_ref))
    { SHM_SET(shm_vols[0]->wd_tab[myslot].		        // update the daemon
		currmsg.gbddata_ref, NULL);			// table JIC I vanish
      shm_vols[0]->wd_tab[myslot].
      		doing = DOING_NOTHING;			// and here
      MEM_BARRIER;
      break;						// break from while
    }
    lastptr = gbdptr;					// remember this ptr
    gbdptr = SHM_GET(gbdptr->dirty_ref);  				// get next in list

    if (lastptr != gbdptr)  				// if not at end
    { SHM_SET(shm_vols[0]->wd_tab[myslot].		        // update the daemon
		currmsg.gbddata_ref, gbdptr);		// table JIC I vanish
    }
    else
    { SHM_SET(shm_vols[0]->wd_tab[myslot].		        // update the daemon
		currmsg.gbddata_ref, NULL);			// table JIC I vanish
      shm_vols[0]->wd_tab[myslot].
      		doing = DOING_NOTHING;			// and here
    }
    SHM_SET(lastptr->dirty_ref, NULL);				// clear old dirtyptr
    MEM_BARRIER;
    if (lastptr == gbdptr)  				// if reached end
      break;  						// break from while
    systab->Mtime = time(0);
  }							// end dirty write
  SemOp( SEM_GLOBAL, -curr_lock);			// release lock
  return;						// done

}

//-----------------------------------------------------------------------------
// Function: do_garb
// Descript: Garbage collect some block(s)
//	     At this stage:	there is NO recovery.
//				there is no integrity check.
// Input(s): none
// Return:   none
//

void do_garb()						// garbage collect
{ u_int gb;						// block being garbed
  int vol;                                              // vol[] being garbed

  if (shm_vols[0]->wd_tab[myslot].currmsg.intdata == 0) // done?
  { shm_vols[0]->wd_tab[myslot].doing = DOING_NOTHING;// yes
    return;						// and exit
  }

  gb = shm_vols[0]->wd_tab[myslot].currmsg.intdata;  // get block
  shm_vols[0]->wd_tab[myslot].currmsg.intdata = 0;   // clear slot

  ASSERT(VOLNORAW(gb));                                 // VOLNO valid
  vol = VOLNO(gb);
  gb  = BLKNO(gb);
  do_mount(vol);                                        // mount db file
  gb = do_zot(vol, gb);			                // do it

  shm_vols[0]->wd_tab[myslot].doing = DOING_NOTHING; // flag done
  return;						// and exit
}

//-----------------------------------------------------------------------------
// Function: do_zot
// Descript: Zot block(s)
//	     At this stage:	there is NO recovery.
//				there is no integrity check.
// Input(s): vol[] index and block number to zot
// Return:   negative error number or type byte of block zotted.
//

int do_zot(int vol,u_int gb)				// zot block
{ u_int i;						// a handy int
  int ret;						// for returns
  int Idx;						// the index
  DB_Block *bptr;					// block pointer
  off_t file_off;                               	// for lseek() et al
  off_t file_ret;                               	// for lseek() et al
  int typ;						// block type
  int zot_data = 0;					// bottom level flag
  gbd *ptr;						// a handy pointer
  int fromdisk;

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);		// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  fromdisk = 0;

  bptr = mv1malloc(SHM_GET(shm_vols[vol]->vollab_ref)->block_size);// get some memory
  if (bptr == NULL)					// if failed
  { do_log("do_zot: malloc for block %d failed\n", gb);
    return -1;						// return fail
  }

  file_off = (off_t) gb - 1;				// the block#
  file_off = (file_off * (off_t) SHM_GET(shm_vols[vol]->vollab_ref)->block_size)
		+ (off_t) SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes;

  volnum = vol + 1;                                     // set volnum
  while (SemOp( SEM_GLOBAL, READ));			// take a global lock
  ptr = SHM_GET(shm_vols[vol]->gbd_hash_ref[GBD_BUCKET(gb)]);     // get head
  while (ptr != NULL)					// for entire list
  { if (ptr->block == gb)				// found it?
    { bcopy(SHM_GET(ptr->mem_ref), bptr, SHM_GET(shm_vols[vol]->vollab_ref)->block_size);
      // NB. Setting last_accessed to zero could cause
      //     indefinite waiting in Get_buffer(), when a READER
      //     wants to read a block which is not cached, and
      //     the global is modified by another job without a
      //     LOCK.
      //     WRITE lock does NOT help here either.
      ptr->last_accessed = ZOTTED;			// mark as zotted
      /* NB. ptr->block will be cleared in do_write() or in do_free() */
      MEM_BARRIER;
      break;						// exit
    }
    ptr = SHM_GET(ptr->next_ref);					// point at next
  }							// end memory search
  SemOp( SEM_GLOBAL, -curr_lock);			// release the lock

  if (ptr == NULL)					// if not found
  { fromdisk = 1;
    file_ret = lseek( dbfds[vol], file_off, SEEK_SET);	// seek to block
    if (file_ret < 1)
    { do_log("do_zot: seek to block %d:%d failed\n", vol, gb);
      mv1free(bptr);					// free memory
      return -1;					// return error
    }
    ret = DB_ReadFull( dbfds[vol], bptr,
	       SHM_GET(shm_vols[vol]->vollab_ref)->block_size);   // read it
    if (ret < 0)					// if it failed
    { do_log("do_zot: read of block %d:%d failed\n", vol, gb);
      mv1free(bptr);					// free memory
      return -1;					// return error
    }
  }							// end read from disk

  DBG(do_log(" do_zot: begin %d fromdisk=%d type=%d\n",gb,fromdisk,bptr->type));

  typ = bptr->type;					// save type
  if (typ > 64)						// data type?
  { goto zotit;						// yes, just zot
  }

  for (Idx = LOW_INDEX; Idx <= bptr->last_idx; Idx++)	// for each entry
  { idx = (u_short *) bptr;				// point at the block
    iidx = (int *) bptr;				// point at the block
    chunk = (cstring *) &iidx[idx[Idx]];		// point at the chunk
    record = (cstring *) &chunk->buf[chunk->buf[1]+2];	// point at the dbc
    Allign_record();					// ensure alligned
    i = *(int *) record;				// get block#
    if (zot_data)			                // if we are zotting
    { ret = 0;
      if (systab->ZotData)
      { file_ret = (off_t) i - 1;			// block#
        file_ret = (file_ret *(off_t) SHM_GET(shm_vols[vol]->vollab_ref)->block_size)
		 + (off_t) SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes;
        file_ret = lseek( dbfds[vol], file_ret, SEEK_SET);// Seek to block
        if (file_ret < 1)	        		// check for fail
        { do_log("do_zot: seek to block %d:%d failed\n", vol, i);
          ret = -1;                                     // flag an error
        }
        else						// looks ok
        { ret = DB_WriteFull( dbfds[vol], SHM_GET(shm_vols[vol]->zero_block_ref),
	     SHM_GET(shm_vols[vol]->vollab_ref)->block_size);     // write zeroes
          if (ret < 0)					// fail ?
          { do_log("do_zot: zero of block %d:%d failed\n", vol, i);
          }
        }
      }
      if (!(ret < 0))
      { if (systab->ZotData)                            // count a write
          ATOMIC_INCREMENT(shm_vols[vol]->stats.phywt);
        ATOMIC_INCREMENT(shm_vols[vol]->stats.logwt);// and a logical
        do_free(vol, i);				// free the block
      }
    }							// end zotting
    else						// give to lower level
    { ret = do_zot(vol, i);				// re-call
      if (ret > 64)					// data block?
      { zot_data = TRUE;				// do the rest here
      }
    }
    systab->Mtime = time(0);
  }							// end of indexes

zotit:
  if (systab->ZotData)                                  // if zero data
  { file_ret = lseek( dbfds[vol], file_off, SEEK_SET);	// seek to block
    if (file_ret < 1)
    { do_log("do_zot: zeroing seek to block %d:%d failed\n", vol, gb);
      mv1free(bptr);					// free memory
      return -1;					// return error
    }
    ret = DB_WriteFull( dbfds[vol], SHM_GET(shm_vols[vol]->zero_block_ref),
	       SHM_GET(shm_vols[vol]->vollab_ref)->block_size); // write zeroes
    if (ret < 0)					// if it failed
    { do_log("do_zot: zero of block %d:%d failed\n", vol, gb);
      typ = -1;						// flag fail
    }
  }
  if (systab->ZotData)                                  // count a write
    ATOMIC_INCREMENT(shm_vols[vol]->stats.phywt);
  ATOMIC_INCREMENT(shm_vols[vol]->stats.logwt);	// and a logical
  mv1free(bptr);					// free memory
  do_free(vol, gb);					// and the block
  return typ;						// return the type
}

//-----------------------------------------------------------------------------
// Function: do_free
// Descript: Free a block block in the map and GBDs (if reqd)
// Input(s): block number to free
// Return:   none
//

void do_free(int vol, u_int gb)				// free from map et al
{ gbd *ptr;						// GBD ptr

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);		// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  DBG(do_log("do_free: blk = %d\n",gb));

  volnum = vol + 1;                                     // set volnum
  while (TRUE)						// a few times
  { daemon_check();					// ensure all running
    if (!SemOp( SEM_GLOBAL, WRITE))			// gain write lock
    { break;						// it worked
    }
    MSLEEP(1000);					// wait a bit
  }
  
  Free_block(vol, gb);					// free the block

  ptr = SHM_GET(shm_vols[vol]->gbd_hash_ref[GBD_BUCKET(gb)]);     // get listhead
  while (ptr != NULL)					// for each in list
  { if (ptr->block == gb)				// found it
    { if (RESERVED(ptr))			        // not in use
      { Free_GBD(vol, ptr);				// free it
      }
      else						// in use or not locked
      { ptr->last_accessed = ZOTTED;		        // mark as zotted
        /* NB. ptr->block will be cleared in do_write() */
      }
      break;						// and exit the loop
    }
    ptr = SHM_GET(ptr->next_ref);					// get next
  }							// end gbd stuff
  SemOp( SEM_GLOBAL, -curr_lock);			// release lock
  return;						// exit
}

//-----------------------------------------------------------------------------
// Function: daemon_check
// Descript: Ensure all daemons are currently running
// Input(s): none
// Return:   none
//

void daemon_check()					// ensure all running
{ int i;						// a handy int
  int fit;
  int dtyp;						// daemon type
  static char *dtypes[] = { "Daemon", "Network Daemon" };
  int num_daemons;					// no of all daemons

  if (last_daemon_check == MTIME(0))
    return;

  if (shm_vols[0]->dismount_flag)			// do NOT restart if
    return;						//   dismounting

  while (SemOp( SEM_WD, WRITE));			// lock WD
  num_daemons = shm_vols[0]->num_of_daemons +	// write daemons
                shm_vols[0]->num_of_net_daemons;	// network daemons
  for (i = 0; i < num_daemons; i++)
  { if (i != myslot)					// don't check self
    { fit = kill(shm_vols[0]->wd_tab[i].pid, 0);
      if (shm_vols[0]->dismount_flag)		// leave if
        break;						//   dismounting
      if ((fit < 0) && (errno == ESRCH))                // if gone
      { dtyp = shm_vols[0]->wd_tab[i].type;		// daemon type
        fit = dtyp ?  Net_Daemon(i, 1) : DB_Daemon(i, 1);
        if (fit != 0)
        { do_log("daemon_check: failed to start %s %d\n", dtypes[dtyp], i);
        } else
        { do_log("daemon_check: restarted %s %d\n", dtypes[dtyp], i);
        }
      }
    }
  }							// end daemon check
  SemOp( SEM_WD, -WRITE);				// release lock

  last_daemon_check = MTIME(0);
  return;
}


//-----------------------------------------------------------------------------
// Function: do_mount
// Descript: Mount a volume, ie. open the corresponding file desc.
// Input(s): vol to mount
// Return:   none
//

int do_mount2(int vol,int dopanic)                      // mount volume
{ char msg[VOL_FILENAME_MAX + 128];                     // msg buffer

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);		// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  if (dbfds[vol])
    return 0;

  dbfds[vol] = OpenFile(shm_vols[vol]->file_name, O_RDWR);// open database r/wr
  if (dbfds[vol] < 0)
  { do_log("Cannot open database file %s - %s\n",
                  shm_vols[vol]->file_name,
                  strerror(errno));
    if (dopanic)
    { sprintf(msg, "do_mount: open() of database file %s failed",
                    shm_vols[vol]->file_name);
      mv1_panic(msg);                                   // die on error
    }
    return -1;
  }

  if ((shm_vols[vol]->upto) && (!myslot))		// if map needs check
  { ic_map(-3, vol, dbfds[vol]);			// doit
  }

  return 0;
}

void do_mount(int vol)
{
  do_mount2(vol, 1);                                    // panic if failed
}


#if 0
//-----------------------------------------------------------------------------
// Function: attach_jrn
// Descript: Attach to the jrn file of the given volume.
//	     The file must be initialized.
// Input(s): vol - the volume
// Return:   jrn file desc.
//

int attach_jrn(int vol)
{ int j;                                                // handy int

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);		// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  if (jnl_fds[vol] && 					// already open ?
      (jnl_seq[vol] == shm_vols[vol]->jnl_seq))      //   AND same seq ?
    return jnl_fds[vol];                                //   return file desc.

  if (jnl_fds[vol])					// jrn file changed
  { close(jnl_fds[vol]);				//   close old fd
    jnl_fds[vol] = 0;					// clear jrn fds
    jnl_seq[vol] = 0;					//   AND jrn file seq
  }

  if ((SHM_GET(shm_vols[vol]->vollab_ref)->journal_available) &&
      (SHM_GET(shm_vols[vol]->vollab_ref)->journal_requested) &&
         (SHM_GET(shm_vols[vol]->vollab_ref)->journal_file[0]))
  { struct stat   sb;				        // File attributes
    int jfd;					        // file descriptor
    u_char tmp[sizeof(u_int) + sizeof(off_t)];

    j = stat(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, &sb ); // check for file
    if (j < 0)		                                // if that's junk
    { do_log("Failed to access journal file %s\n",
                  SHM_GET(shm_vols[vol]->vollab_ref)->journal_file);
      return 0;
    }
    jfd = OpenFile(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, O_RDWR);
    if (jfd < 0)				        // on fail
    { do_log("Failed to open journal file %s\nerrno = %d\n",
		  SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, errno);
      return 0;
    }

    lseek(jfd, 0, SEEK_SET);
    errno = 0;
    j = read(jfd, tmp, sizeof(u_int));	        	// read the magic
    if ((j != sizeof(u_int)) || (*(u_int *) tmp != (MUMPS_MAGIC - 1)))
    { do_log("Failed to open journal file %s: WRONG MAGIC\n",
		    SHM_GET(shm_vols[vol]->vollab_ref)->journal_file);
      close(jfd);
      return 0;
    }
    jnl_fds[vol] = jfd;					// save jrn fd
    jnl_seq[vol] = shm_vols[vol]->jnl_seq;		//   AND jrn seq
  }
  return jnl_fds[vol];
}
#endif


//-----------------------------------------------------------------------------
// Function: do_queueflush
// Descript: Flush the dirty and garbage queues. When finished both queues
//	     are empty.
// Input(s): None
// Return:   None
//

void do_queueflush(int dodelay)
{ int i, j;                                     // handy ints

  if (dodelay)
  { inter_add(&systab->delaywt, 1);		// delay WRITEs
  }
  MEM_BARRIER;

  ASSERT(0 != systab->delaywt);                 // only with delay WRITEs
  ASSERT(0 == curr_lock);			// no DB locks

  // cannot empty dirty queue if have a WRITE lock (needs READ lock)
  // cannot empty garbage queue, if have a READ lock (needs WRITE lock)

  while (TRUE)					// loop
  {
    while (SemOp(SEM_WD, WRITE));
#ifdef MV1_CKIT
    i = (0 < ck_ring_size(&shm_vols[0]->dirtyQ));
    i = (i) ||
        (0 < ck_ring_size(&shm_vols[0]->garbQ));
#else
    i = (SHM_GET(shm_vols[0]->dirtyQ_ref[shm_vols[0]->dirtyQr])
	       != NULL);			// check dirty que
    i = ((i) ||
	 (shm_vols[0]->garbQ[shm_vols[0]->garbQr]
	 != 0));				// and garbQ
#endif
    for (j = partab.jobtab ? 0 : 1; j < shm_vols[0]->num_of_daemons; j++)
    { i = ((i) || (shm_vols[0]->wd_tab[j].doing != 0));
    }
    SemOp(SEM_WD, -WRITE);
    if (!i)					// if all clear
    { break;					// leave loop
    }
    daemon_check();				// ensure all running
    i = MSLEEP(1000);				// wait a bit
  }						// end while (TRUE)
  i = MSLEEP(1000);				// just a bit more
}


//-----------------------------------------------------------------------------
// Function: do_jrnflush
// Descript: Flush the jrn file of vol to disk, sync the data.
// Input(s): vol - the volume
// Return:   None
//

void do_jrnflush(int vol)
{ int old_volnum;                               // old volnum
  int jfd;                                      // jrn file desc.

  ASSERT(0 <= vol);                             // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);	// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));     // mounted

  old_volnum = volnum;                          // save current vol
  jfd = attach_jrn(vol, &jnl_fds[0], &jnl_seq[0]);// open jrn file
  if (jfd > 0) 
  { volnum = vol + 1;                           // set volnum
    while (SemOp( SEM_GLOBAL, WRITE));          // lock GLOBALs
    FlushJournal(vol, jfd, 0);                  // flush journal
    SemOp( SEM_GLOBAL, -curr_lock);             // release GLOBALs
    SyncFD(jfd);                         // sync to disk
  }
  volnum = old_volnum;                          // restore volnum
}


//-----------------------------------------------------------------------------
// Function: do_volsync
// Descript: Flush the changes of a volume to disk, sync data.
// Input(s): vol - the volume
// Return:   None
//

void do_volsync(int vol)
{ int old_volnum;                               // old volnum
  int jfd;                                      // jrn file desc.
  vol_def *pvol;                                // ptr to VOL

  ASSERT(0 <= vol);                             // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);	// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));     // mounted

  do_log("Start volume sync on VOL%d\n",vol);

  old_volnum = volnum;
  do_mount(vol);                                // mount vol. 
  do_queueflush(1);                             // flush queues
  if (SHM_GET(shm_vols[vol]->vollab_ref)->journal_available) // journal available ?
  { jfd = attach_jrn(vol, &jnl_fds[0], &jnl_seq[0]);// open journal
    if (jfd > 0)
    { volnum = vol + 1;
      while (SemOp( SEM_GLOBAL, WRITE));        // lock GLOBALs
      FlushJournal(vol, jfd, 0);                // flush journal
      SemOp( SEM_GLOBAL, -curr_lock);           // release GLOBALs
      SyncFD(jfd);                       // sync JRN to disk
    }
  }
  SyncFD(dbfds[vol]);                           // sync volume to disk
  if (SHM_GET(shm_vols[vol]->vollab_ref)->journal_available) // journal available ?
  { jfd = attach_jrn(vol, &jnl_fds[0], &jnl_seq[0]);// open journal
    if (jfd > 0)
    { jrnrec jj;                                // write SYNC record
      jj.action = JRN_SYNC;
      jj.time = MTIME(0);
      jj.uci = 0;
      volnum = vol + 1;
      while (SemOp( SEM_GLOBAL, WRITE));
      DoJournal(&jj, 0);                        // do journal
      FlushJournal(vol, jfd, 0);                // flush journal
      SemOp( SEM_GLOBAL, -curr_lock);           // release GLOBALs
      SyncFD(jfd);                       // sync to disk
    }
  }
  inter_add(&systab->delaywt, -1);              // release WRITEs
  MEM_BARRIER;
  last_sync[vol] = time(0) + shm_vols[vol]->gbsync; // next sync time
  volnum = old_volnum;

  do_log("Done  volume sync on VOL%d\n",vol);
}


//-----------------------------------------------------------------------------
// Function: do_map_write
// Descript: Write the dirty map portions to disk
// Input(s): vol - the volume
// Return:   None
//

void do_map_write(int vol)
{ int i, j;
  int saved_volnum = volnum;
  off_t offset;
  size_t len;
  u_int chunk;
  char msg[128];
  vol_def *v = shm_vols[vol];

  do_mount(vol);
  volnum = vol + 1;                 // SEM_GLOBAL is per volume on Linux.
  while (SemOp(SEM_GLOBAL, READ));

  // No allocator/free operation can change the map while it is written.
  // Never clear a bit based on a snapshot taken before acquiring the lock.
  if (v->map_dirty_flag & VOLLAB_DIRTY)
  { if (lseek(dbfds[vol], 0, SEEK_SET) < 0 ||
        DB_WriteFull(dbfds[vol], SHM_GET(v->vollab_ref), SIZEOF_LABEL_BLOCK) < 0)
      goto disk_error;
  }

  for (i = 0; i < MAX_MAP_CHUNKS; i++)
  { chunk = v->map_chunks[i];
    for (j = 0; chunk && j < 32; j++, chunk >>= 1)
    { if (!(chunk & 1)) continue;
      offset = SIZEOF_LABEL_BLOCK + (off_t)(32 * i + j) * MAP_CHUNK;
      if (offset >= SHM_GET(v->vollab_ref)->header_bytes)
        goto disk_error;
      len = SHM_GET(v->vollab_ref)->header_bytes - offset;
      if (len > MAP_CHUNK) len = MAP_CHUNK;
      // The final map chunk may be smaller than MAP_CHUNK. Never write
      // beyond header_bytes into the global directory/data blocks.
      if (lseek(dbfds[vol], offset, SEEK_SET) != offset ||
          DB_WriteFull(dbfds[vol], (char *)SHM_GET(v->vollab_ref) + offset, len) < 0)
        goto disk_error;
    }
  }
  bzero(v->map_chunks, sizeof(v->map_chunks));
  v->map_dirty_flag = 0;
  ATOMIC_INCREMENT(v->stats.phywt);
  last_map_write[vol] = MTIME(0);
  SemOp(SEM_GLOBAL, -curr_lock);
  volnum = saved_volnum;
  return;

disk_error:
  v->stats.diskerrors++;
  snprintf(msg, sizeof(msg), "do_map_write: map write failed for vol %d", vol + 1);
  mv1_panic(msg);
}

// vim:ts=8:sw=8:et
