// File: mumps/database/dgp_link.c
//
// One DGP link process per system carries the synchronous remote requests of
// its jobs. It is started when the first remote volume is mounted, using
// DGP_LINK_DEF server daemons; S ^$SYSTEM("DGP_LINK")=n changes that number
// and 0 stops it. A job which finds the link dead starts another, using the
// same number of daemons, at most once in LK_RETRY seconds. Mounting, daemons,
// the RESTART phase and a link which is not running use the job's own
// connection (DGP_Dialog2() in dgp.c).
//
// A job puts its request into its own slot of a shared memory segment and
// sleeps. The link process sends it on a raw NN_REQ socket (one per server
// URL), and a receiver thread puts the reply back into the slot. The job does
// not use nanomsg for these requests.
//
// The workers on the server are its network daemons, base being the port in
// the VOL's URL. A volume has many readers but one writer, so SET, KILL,
// $ZINCREMENT and LOCKs all go to the daemon at base, and with n > 1 the reads
// of job J go to base+1+(J mod n-1). A job waits for each reply, so its
// requests are applied in order whichever daemon takes them.
//
// nanomsg does not re-send on a raw socket, so a request which has no reply
// after a while is sent again. Writes carry a DGPTag, by which the server
// knows that it has applied one already and only repeats the reply.
//
// Batching: a connection has at most DGP_LINK_WINDOW data messages under way. What
// arrives for it meanwhile goes together in the next one (DGP_BATCH), so a
// single job is not delayed, and under load messages grow by themselves.
// A LOCK the server cannot grant at once is left out of the reply, and
// answered later as a batch of its own.
//
// A slot's state word is (sequence << 3 | phase), so one compare-and-swap
// checks both, and late replies for abandoned requests are dropped.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <errno.h>
#include <signal.h>
#include <unistd.h>
#include <time.h>
#include <stdint.h>
#include <sys/types.h>
#include <sys/ipc.h>
#include <sys/shm.h>
#include <arpa/inet.h>

#include "mumps.h"
#include "database.h"
#include "proto.h"
#include "error.h"
#include "dgp.h"

#ifdef MV1_DGP

#include <pthread.h>
#include <nanomsg/nn.h>
#include <nanomsg/reqrep.h>
#include <nanomsg/tcp.h>
#ifdef __linux__
#include <sys/syscall.h>
#include <linux/futex.h>
#endif
#ifdef __APPLE__
// not in a public header; the _SHARED form works across processes
extern int __ulock_wait(uint32_t op, void *addr, uint64_t value, uint32_t usec);
extern int __ulock_wake(uint32_t op, void *addr, uint64_t wake_value);
#define UL_COMPARE_AND_WAIT_SHARED 3
#endif

extern systab_struct *systab;

#define LK_IDLE         0
#define LK_REQ          1                               // for the sender
#define LK_SENT         2                               // on the wire
#define LK_FILL         3                               // reply being copied
#define LK_REPLY        4                               // for the job
#define PHASE(x)        ((x) & 7)
#define STATE(seq, ph)  (((uint32_t) (seq) << 3) | (ph))
#define SEQBITS         19                              // of the request id
#define LK_CONNS        64                              // max server URLs
#define LK_EXPIRE       2                               // [s] forget one
#define LK_RETRY        5                               // [s] between restarts
#define ENTRY           (2 * sizeof(u_int))             // batch entry header

typedef struct {
    volatile uint32_t state;
    int reqlen;
    char url[VOL_FILENAME_MAX];
    DGPRequest req;                                     // network format
    DGPReply rep;                                       // network format
} linkslot;

typedef struct {
    volatile uint32_t doorbell;                         // bumped per request
    volatile int pid;                                   // link process
    volatile int stop;
    volatile int workers;                               // server daemons used
    u_int instance;                                     // tag of this link
    int nslots;
    linkslot slot[];
} linkseg;

static linkseg *seg = NULL;                             // attached segment
static int segid = -1;

static
int IsRead(u_char code)
{ return (DGP_GETV == code) || (DGP_ORDV == code) ||
         (DGP_QRYV == code) || (DGP_DATV == code);
}

// Seconds without a reply before sending again
static
int ResendAfter(void)
{ int to = systab->dgpRCVTO;

  if ((-1 == to) || (to >= 60)) return 10;
  return (to < 12) ? 2 : to / 6;
}

// --- sleep and wake on a word in shared memory
static
void Wait(volatile uint32_t *word, uint32_t val, int msec)
{
#ifdef __linux__
  struct timespec ts = { msec / 1000, (msec % 1000) * 1000000L };
  syscall(SYS_futex, word, FUTEX_WAIT, val, &ts, NULL, 0);
#elif defined(__APPLE__)
  if ((__ulock_wait(UL_COMPARE_AND_WAIT_SHARED, (void *) word, val,
                    msec * 1000) < 0) &&
      (errno != ETIMEDOUT) && (errno != EINTR) && (*word == val))
    usleep(50);                                         // no ulock: poll
#else                                                   // poll
  if (*word == val) usleep(50);
#endif
}

static
void Wake(volatile uint32_t *word)
{
#ifdef __linux__
  syscall(SYS_futex, word, FUTEX_WAKE, 1, NULL, NULL, 0);
#elif defined(__APPLE__)
  (void) __ulock_wake(UL_COMPARE_AND_WAIT_SHARED, (void *) word, 0);
#endif
}

static
int Swap(volatile uint32_t *word, uint32_t old, uint32_t new)
{ return __atomic_compare_exchange_n(word, &old, new, 0,
                                     __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
}

static
int Alive(int pid)
{ return (pid > 0) && ((0 == kill(pid, 0)) || (errno == EPERM));
}

static
linkseg *Attach(void)
{ int id = systab->dgpLINKID;
  void *p;

  if (id == segid) return seg;
  if (seg) shmdt(seg);
  seg = NULL;
  segid = -1;
  if (id < 0) return NULL;
  p = shmat(id, NULL, 0);
  if (p == (void *) -1) return NULL;
  seg = (linkseg *) p;
  segid = id;
  return seg;
}

//-----------------------------------------------------------------------------
// The link process

typedef struct {
    char url[VOL_FILENAME_MAX];
    int sock;
    volatile u_int flight[DGP_WINDOW_MAX];                   // ids under way, or 0
    time_t since[DGP_WINDOW_MAX];
} linkconn;

static linkconn conns[LK_CONNS];
static int nconns = 0;

// Hand a reply (or a local error) to the waiting job
static
void Deliver(u_int slot, u_int seq, const void *msg, int len, short err)
{ linkslot *s;
  uint32_t v;

  if (slot >= (u_int) seg->nslots) return;
  s = &seg->slot[slot];
  v = s->state;
  if ((PHASE(v) != LK_SENT) || (((v >> 3) & ((1 << SEQBITS) - 1)) != seq))
    return;                                             // nobody waits
  if (!Swap(&s->state, v, STATE(v >> 3, LK_FILL))) return;
  if (msg && (len >= (int) (sizeof(DGPHeader) + sizeof(short))) &&
      (len <= (int) sizeof(DGPReply)))
  { bcopy(msg, &s->rep, len);
  }
  else
  { s->rep.header.code = DGP_SER;
    s->rep.header.version = DGP_VERSION;
    s->rep.header.msglen = htons(sizeof(DGPHeader) + sizeof(short));
    s->rep.data.len = htons(err);
  }
  __atomic_store_n(&s->state, STATE(v >> 3, LK_REPLY), __ATOMIC_RELEASE);
  Wake(&s->state);
}

static
void *Receiver(void *arg)
{ linkconn *conn = (linkconn *) arg;
  int sock = conn->sock;
  u_char *buf = (u_char *) malloc(DGP_BATCH_BYTES);
  int w;

  if (NULL == buf) return NULL;

  for (;;)
  { struct nn_iovec iov = { buf, DGP_BATCH_BYTES };
    struct nn_msghdr hdr;
    struct nn_cmsghdr *c;
    void *ctrl = NULL;
    u_int id = 0;
    int bytes;

    memset(&hdr, 0, sizeof(hdr));
    hdr.msg_iov = &iov;
    hdr.msg_iovlen = 1;
    hdr.msg_control = &ctrl;
    hdr.msg_controllen = NN_MSG;
    bytes = nn_recvmsg(sock, &hdr, 0);
    if (bytes < 0) continue;
    for (c = NN_CMSG_FIRSTHDR(&hdr); c; c = NN_CMSG_NXTHDR(&hdr, c))
    { if ((c->cmsg_level == PROTO_SP) && (c->cmsg_type == SP_HDR))
      { bcopy(NN_CMSG_DATA(c) + sizeof(size_t), &id, sizeof(id));
        id = ntohl(id);
        break;
      }
    }
    nn_freemsg(ctrl);
    if (!(id & 0x80000000) || (bytes < (int) sizeof(DGPHeader))) continue;
    for (w = 0; w < DGP_WINDOW_MAX; w++)
    { if (Swap(&conn->flight[w], id, 0))                // room for the next
      { __atomic_add_fetch(&seg->doorbell, 1, __ATOMIC_ACQ_REL);
        Wake(&seg->doorbell);
      }
    }
    if (DGP_BATCH != buf[0])
    { Deliver((id & 0x7FFFFFFF) >> SEQBITS, id & ((1 << SEQBITS) - 1),
              buf, bytes, 0);
    }
    else
    { int pos = sizeof(DGPHeader);
      u_int head[2];                                    // id, length

      while (pos + (int) ENTRY <= bytes)
      { bcopy(buf + pos, head, ENTRY);
        id = ntohl(head[0]);
        pos += ENTRY;
        if (ntohl(head[1]) > (u_int) (bytes - pos)) break;
        Deliver((id & 0x7FFFFFFF) >> SEQBITS, id & ((1 << SEQBITS) - 1),
                buf + pos, ntohl(head[1]), 0);
        pos += ntohl(head[1]);
      }
    }
  }
  return NULL;
}

static
linkconn *Connection(const char *url)
{ pthread_t t;
  linkconn *c;
  int i;

  for (i = 0; i < nconns; i++)
    if (0 == strcmp(conns[i].url, url)) return &conns[i];
  if (nconns == LK_CONNS) return NULL;
  c = &conns[nconns];
  c->sock = nn_socket(AF_SP_RAW, NN_REQ);
  if (c->sock < 0) return NULL;
  i = 1;                                                // no Nagle delays
  (void) nn_setsockopt(c->sock, NN_TCP, NN_TCP_NODELAY, &i, sizeof(i));
  strcpy(c->url, url);
  if ((nn_connect(c->sock, url) < 0) || pthread_create(&t, NULL, Receiver, c))
  { nn_close(c->sock);
    return NULL;
  }
  nconns++;
  return c;
}

static u_long nmsgs = 0, nreqs = 0;                     // for the log
static u_long nresent = 0, nexpired = 0;
static uint32_t sentv[MAX_JOB];                         // state when sent
static time_t sentt[MAX_JOB];                           // and when
static time_t sent0[MAX_JOB];                           // first time

// The tag of the request in slot i; returns its size, 0 if it needs none
static
int Tag(DGPTag *tag, u_int i, uint32_t v, u_char code, int again)
{ time_t age;

  if (!DGP_ONCE(code)) return 0;
  age = again ? time(NULL) - sent0[i] + 1 : 0;
  tag->link   = htonl(seg->instance);
  tag->seq    = htonl(v >> 3);
  tag->resent = htons((age > 0xFFFF) ? 0xFFFF : age);
  return sizeof(DGPTag);
}

// Send (again) the request of one slot. Returns 1 if the connection cannot
// take it yet; the sender never blocks, so one dead server does not delay the
// others.
static
int Forward(u_int i, uint32_t v, int again)
{ linkslot *s = &seg->slot[i];
  static DGPRequest req;
  char url[VOL_FILENAME_MAX];
  u_int seq = (v >> 3) & ((1 << SEQBITS) - 1);
  int len = s->reqlen;
  linkconn *c;
  u_int reqid;
  struct nn_iovec iov[3];
  struct nn_msghdr hdr;
  DGPTag tag;

  if ((len < 0) || (len > (int) sizeof(req))) return 0;
  bcopy(&s->req, &req, len);
  bcopy(s->url, url, sizeof(url));
  // fails if the job gave up, so a torn copy is never sent
  if (!Swap(&s->state, v, STATE(v >> 3, LK_SENT))) return 0;
  c = Connection(url);
  if (NULL == c)
  { Deliver(i, seq, NULL, 0, -(ERRZ96+ERRMLAST));
    return 0;
  }
  reqid = htonl(0x80000000 | (i << SEQBITS) | seq);
  iov[0].iov_base = &reqid;  iov[0].iov_len = sizeof(reqid);
  iov[1].iov_base = &req;    iov[1].iov_len = len;
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov = iov;
  hdr.msg_iovlen = 2;
  iov[2].iov_base = &tag;
  iov[2].iov_len = Tag(&tag, i, v, req.header.code, again);
  if (iov[2].iov_len) hdr.msg_iovlen = 3;
  if (!again) sent0[i] = time(NULL);
  sentv[i] = STATE(v >> 3, LK_SENT);
  sentt[i] = time(NULL);
  if (nn_sendmsg(c->sock, &hdr, NN_DONTWAIT) >= 0)
  { nmsgs++; nreqs++;
    if (again) nresent++;
    return 0;
  }
  if (nn_errno() == EAGAIN)                             // try again later
    return again ? 0 : Swap(&s->state, STATE(v >> 3, LK_SENT), v);
  Deliver(i, seq, NULL, 0, -(DGP_ErrNo()+ERRMLAST+ERRZLAST));
  return 0;
}

typedef struct {
    linkconn *conn;                                     // NULL: taken
    u_int slot;
    uint32_t state;
} waiting;

// Send one message with up to max of the waiting requests of connection c.
// Returns 1 if the connection cannot take it yet.
static
int SendBatch(linkconn *c, int w, waiting *list, int n, int max)
{ static u_char buf[DGP_BATCH_BYTES];
  static waiting in[DGP_BATCH_MAX];
  DGPHeader *header = (DGPHeader *) buf;
  struct nn_iovec iov[2];
  struct nn_msghdr hdr;
  int pos = sizeof(DGPHeader);
  int count = 0;
  u_int reqid = 0;
  int lock = 0;                                         // holds a LOCK
  time_t now = time(NULL);
  int i, err;

  for (i = 0; (i < n) && (count < max); i++)
  { linkslot *s;
    uint32_t v = list[i].state;
    u_int head[2];
    int len, tlen;
    u_char code;
    DGPTag tag;

    if (list[i].conn != c) continue;
    list[i].conn = NULL;
    s = &seg->slot[list[i].slot];
    len = s->reqlen;
    if ((len < 0) || (len > (int) sizeof(DGPRequest))) continue;
    bcopy(&s->req, buf + pos + ENTRY, len);
    // fails if the job gave up, so a torn copy is never sent
    if (!Swap(&s->state, v, STATE(v >> 3, LK_SENT))) continue;
    code = buf[pos + ENTRY];
    if (DGP_ISLOCK(code)) lock = 1;
    tlen = Tag(&tag, list[i].slot, v, code, 0);
    bcopy(&tag, buf + pos + ENTRY + len, tlen);
    len += tlen;
    sent0[list[i].slot] = now;
    head[0] = htonl(0x80000000 | (list[i].slot << SEQBITS) |
                    ((v >> 3) & ((1 << SEQBITS) - 1)));
    head[1] = htonl(len);
    bcopy(head, buf + pos, ENTRY);
    if (!count) reqid = head[0];                        // names the message
    pos += ENTRY + len;
    in[count++] = list[i];
    sentv[list[i].slot] = STATE(v >> 3, LK_SENT);
    sentt[list[i].slot] = now;
  }
  if (!count) return 0;

  iov[0].iov_base = &reqid;  iov[0].iov_len = sizeof(reqid);
  // a LOCK always goes in a batch: the server answers that at once
  if ((1 == count) && !lock)                            // a plain message
  { iov[1].iov_base = buf + sizeof(DGPHeader) + ENTRY;
    iov[1].iov_len  = pos - sizeof(DGPHeader) - ENTRY;
  }
  else
  { bzero(header, sizeof(DGPHeader));
    header->code    = DGP_BATCH;
    header->version = DGP_VERSION;
    header->hdrlen  = sizeof(DGPHeader);
    iov[1].iov_base = buf;
    iov[1].iov_len  = pos;
  }
  memset(&hdr, 0, sizeof(hdr));
  hdr.msg_iov = iov;
  hdr.msg_iovlen = 2;
  c->since[w] = now;
  __atomic_store_n(&c->flight[w], ntohl(reqid), __ATOMIC_RELEASE);
  if (nn_sendmsg(c->sock, &hdr, NN_DONTWAIT) >= 0)
  { nmsgs++; nreqs += count;
    return 0;
  }
  err = nn_errno();
  c->flight[w] = 0;
  for (i = 0; i < count; i++)
  { uint32_t v = in[i].state;

    if (EAGAIN == err)                                  // try again later
      (void) Swap(&seg->slot[in[i].slot].state, STATE(v >> 3, LK_SENT), v);
    else
      Deliver(in[i].slot, (v >> 3) & ((1 << SEQBITS) - 1), NULL, 0,
              -(DGP_ErrNo()+ERRMLAST+ERRZLAST));
  }
  return EAGAIN == err;
}

// Send the waiting requests, as far as the windows of the connections allow
static
int SendWaiting(waiting *list, int n, int max)
{ int i, w, again = 0;
  time_t now = time(NULL);

  for (i = 0; i < nconns; i++)
  { linkconn *c = &conns[i];

    for (w = 0; w < systab->dgpWINDOW; w++)
    { if (c->flight[w])
      { if (now - c->since[w] < LK_EXPIRE) continue;
        c->flight[w] = 0;                               // no reply: forget it
        nexpired++;
      }
      again |= SendBatch(c, w, list, n, max);
    }
  }
  return again;
}

static
void LinkMain(void)
{ uint32_t bell;
  static waiting list[MAX_JOB];
  int i, j, n, max, again, first = 0;

  while (!seg->stop && !shm_vols[0]->dismount_flag)
  { bell = __atomic_load_n(&seg->doorbell, __ATOMIC_ACQUIRE);
    again = 0;
    n = 0;
    max = systab->dgpBATCH;                             // 1: no batching
    first = (first + 1) % seg->nslots;                  // take turns
    for (j = 0; j < seg->nslots; j++)
    { uint32_t v;

      i = (first + j) % seg->nslots;
      v = __atomic_load_n(&seg->slot[i].state, __ATOMIC_ACQUIRE);
      if (PHASE(v) == LK_REQ)
      { u_char code = seg->slot[i].req.header.code;
        char url[VOL_FILENAME_MAX];

        bcopy(seg->slot[i].url, url, sizeof(url));
        url[sizeof(url) - 1] = '\0';
        if ((max > 1) && DGP_BATCHABLE(code) &&
            (NULL != (list[n].conn = Connection(url))))
        { list[n].slot = i;
          list[n++].state = v;
        }
        else
          again |= Forward(i, v, 0);
      }
      else if ((v == sentv[i]) && (time(NULL) - sentt[i] >= ResendAfter()))
        (void) Forward(i, v, 1);                        // lost on the way?
    }
    if (n) again |= SendWaiting(list, n, max);
    // sleeps only if nothing arrived since the scan began
    Wait(&seg->doorbell, bell, again ? 1 : 500);
  }
  fprintf(stderr, "link ends: %lu requests in %lu messages, %lu re-sent, "
                  "%lu expired\n", nreqs, nmsgs, nresent, nexpired);
  fflush(stderr);
  seg->pid = 0;
  shmctl(segid, IPC_RMID, NULL);
  _exit(0);                                             // ends the threads
}

//-----------------------------------------------------------------------------
// Job side

// Change the URL's port by add
static
void AddPort(char *url, int add)
{ char *p = url + strlen(url);

  while ((p > url) && (p[-1] >= '0') && (p[-1] <= '9')) p--;
  if (*p) sprintf(p, "%d", atoi(p) + add);
}

// Send req over the link. Returns 0 if the link was not used (the caller then
// takes the direct path), else 1 with the result in *status.
int DGP_LinkDialog(int vol, DGPRequest *req, DGPReply *rep, short *status)
{ linkseg *l;
  linkslot *s;
  uint32_t v, seq;
  time_t start;
  u_char code = req->header.code;
  u_short msglen;
  int w, limit;

  if ((systab->dgpLINKID < 0) || partab.daemon || (NULL == partab.jobtab) ||
      (NULL == SHM_GET(shm_vols[vol]->vollab_ref)))     // not mounted yet
    return 0;
  MEM_BARRIER;
  if (systab->dgpRESTART || systab->dgpSTART[MV1_PID])  // direct path handles
    return 0;
  l = Attach();
  if (l && !l->stop && l->pid && !Alive(l->pid))        // died: start another
  { static time_t tried = 0;                            // (a stop clears the ID,
    time_t now = time(NULL);                            //  an exit zeroes pid)

    if (now - tried >= LK_RETRY)
    { tried = now;
      if (DGP_LinkStart(l->workers) >= 0) l = Attach();
    }
  }
  if ((NULL == l) || l->stop || !l->pid || (MV1_PID >= l->nslots)) return 0;
  w = l->workers;
  if (w < 1) return 0;
  s = &l->slot[MV1_PID];

  v = s->state;
  while (PHASE(v) == LK_FILL)                           // of a dead request
  { if (!Alive(l->pid)) return 0;
    usleep(10);
    v = s->state;
  }
  seq = ((v >> 3) + 1) & 0x1FFFFFFF;
  if (DGP_GetConnectionURL(shm_vols[vol]->file_name, s->url) < 0) return 0;
  if (IsRead(code) && (w > 1))                          // writes and LOCKs: base
    AddPort(s->url, 1 + MV1_PID % (w - 1));
  if (systab->dgpDUMPMSG)
  { DGP_MsgDump("Link      ", 1, &req->header, req->data.len, 0);
  }
  s->reqlen = req->header.msglen;
  bcopy(req, &s->req, req->header.msglen);
  s->req.header.remjob = htonl(req->header.remjob);
  s->req.header.msglen = htons(req->header.msglen);
  s->req.data.len      = htons(req->data.len);
  __atomic_store_n(&s->state, STATE(seq, LK_REQ), __ATOMIC_RELEASE);
  __atomic_add_fetch(&l->doorbell, 1, __ATOMIC_ACQ_REL);
  Wake(&l->doorbell);

  limit = systab->dgpRCVTO;                             // LOCK: longer wait
  if ((-1 != limit) && ((DGP_LOKV == code) || (DGP_ZALL == code)))
    limit += DGP_MAX_LOCKTO;
  start = MTIME(0);
  for (;;)
  { v = __atomic_load_n(&s->state, __ATOMIC_ACQUIRE);
    if (v == STATE(seq, LK_REPLY)) break;
    Wait(&s->state, v, 500);
    if (s->state != v) continue;
    if (!Alive(l->pid))
    { if (Swap(&s->state, STATE(seq, LK_REQ), STATE(seq, LK_IDLE)))
        return 0;                                       // was never sent
    }
    else if (!(partab.jobtab->trap & (SIG_CC | SIG_QUIT | SIG_TERM | SIG_STOP))
             && ((-1 == limit) || (MTIME(0) - start <= limit)))
      continue;
    // give up, unless the reply is just arriving
    if (Swap(&s->state, STATE(seq, LK_REQ),  STATE(seq, LK_IDLE)) ||
        Swap(&s->state, STATE(seq, LK_SENT), STATE(seq, LK_IDLE)))
    { *status = -(ERRZ96+ERRMLAST);
      return 1;
    }
    if (!Alive(l->pid))                                 // died while filling
    { *status = -(ERRZ96+ERRMLAST);
      return 1;
    }
  }

  // the whole message: $ORDER and $QUERY append a value after the data
  msglen = ntohs(s->rep.header.msglen);
  if ((msglen < sizeof(DGPHeader) + sizeof(short)) || (msglen > sizeof(DGPReply)))
    msglen = sizeof(DGPHeader) + sizeof(short);
  bcopy(&s->rep, rep, msglen);
  rep->header.remjob = ntohl(rep->header.remjob);
  rep->header.msglen = ntohs(rep->header.msglen);
  rep->data.len      = ntohs(rep->data.len);
  if (DGP_VERSION != rep->header.version)
  { *status = -(ERRZ97+ERRMLAST);
    return 1;
  }
  if (systab->dgpDUMPMSG)
  { DGP_MsgDump("Link      ", 0, &rep->header, rep->data.len, 0);
  }
  if (DGP_SER == rep->header.code)
  { if (rep->data.len == -(ERRZ85+ERRMLAST)) return 0;  // server restart: it
    *status = rep->data.len;                            //   applied nothing
    return 1;
  }
  *status = 0;
  return 1;
}

int DGP_LinkWorkers(void)
{ linkseg *l = Attach();

  return (l && !l->stop && Alive(l->pid)) ? l->workers : 0;
}

static
void LinkStart(void)                                    // in the child
{ char logfile[VOL_FILENAME_MAX + 32];
  char *slash;
  int i;

  setsid();
  signal(SIGINT, SIG_IGN);
  signal(SIGALRM, SIG_IGN);
  signal(SIGHUP, SIG_DFL);
  signal(SIGTERM, SIG_DFL);
  partab.daemon = 1;
  partab.jobtab = NULL;
  strcpy(logfile, shm_vols[0]->file_name);
  slash = strrchr(logfile, '/');
  strcpy(slash ? slash + 1 : logfile, "dgplink.log");
  if (!freopen("/dev/null", "r", stdin) || !freopen("/dev/null", "w", stdout) ||
      !freopen(logfile, "a", stderr))
    _exit(1);
  for (i = 3; i < 1024; i++) close(i);
  seg->pid = getpid();
  LinkMain();
}

// Start, retune (n > 0) or stop (n == 0) the link. With keep, a link which
// runs is left as it is (start-up after a mount).
static
short LinkSet(int n, int keep)
{ size_t size;
  linkseg *l;
  int id, fit, i;
  void *p;

  if ((n < 0) || (n > MAX_REPLICAS * 4)) return -ERRM28;
  while (SemOp(SEM_SYS, -systab->maxjob));
  l = Attach();
  if (l && !l->stop && Alive(l->pid))
  { if (keep) ;
    else if (n) l->workers = n;
    else
    { l->stop = 1;                                      // it removes itself
      __atomic_add_fetch(&l->doorbell, 1, __ATOMIC_ACQ_REL);
      Wake(&l->doorbell);
      systab->dgpLINKID = -1;
    }
    SemOp(SEM_SYS, systab->maxjob);
    return 0;
  }
  if (l) shmctl(segid, IPC_RMID, NULL);                 // left by a dead one
  systab->dgpLINKID = -1;
  if (0 == n)
  { SemOp(SEM_SYS, systab->maxjob);
    return 0;
  }
  size = sizeof(linkseg) + (size_t) systab->maxjob * sizeof(linkslot);
  id = shmget(IPC_PRIVATE, size, 0660);
  if (id < 0) goto fail;
  p = shmat(id, NULL, 0);
  if (p == (void *) -1)
  { shmctl(id, IPC_RMID, NULL);
    goto fail;
  }
  if (seg) shmdt(seg);
  seg = (linkseg *) p;                                  // new pages are zero
  segid = id;
  seg->nslots = systab->maxjob;
  seg->workers = n;
  seg->instance = ((u_int) time(NULL) ^ ((u_int) getpid() << 16)) | 1;
  SemOp(SEM_SYS, systab->maxjob);                       // ForkIt() may need it

  fit = ForkIt(-1);
  if (0 == fit) LinkStart();                            // does not return
  if (fit < 0)
  { shmctl(id, IPC_RMID, NULL);
    return -(errno+ERRMLAST+ERRZLAST);
  }
  for (i = 0; (i < 2000) && !seg->pid; i++) usleep(1000);
  if (!seg->pid)
  { shmctl(id, IPC_RMID, NULL);
    return -(ERRZ96+ERRMLAST);
  }
  systab->dgpLINKID = id;                               // now jobs may use it
  return 0;

fail:
  SemOp(SEM_SYS, systab->maxjob);
  return -(errno+ERRMLAST+ERRZLAST);
}

short DGP_LinkSet(int n)
{ return LinkSet(n, 0);
}

// Start the link with n server daemons unless it runs
short DGP_LinkStart(int n)
{ return LinkSet(n, 1);
}

#else                                                   // no DGP

int DGP_LinkDialog(int vol, DGPRequest *req, DGPReply *rep, short *status)
{ return 0;
}
int DGP_LinkWorkers(void) { return 0; }
short DGP_LinkSet(int n) { return n ? -ERRM28 : 0; }
short DGP_LinkStart(int n) { return 0; }

#endif
