// File: mumps/database/db_rbuf.c
//
// Shared cache of leaf blocks of remote (DGP) volumes, used outside of
// transactions by $GET, $DATA and forward $ORDER. Inside a transaction it
// serves $GET and the forward search; TCOMMIT has the server read again, so a
// stale hit restarts the transaction (see db_tp.c).
//
// An entry is a copy of a leaf block with the range of keys [low, high) which
// it answers for, so that "not there" can be answered too. The server keeps no
// record of what clients hold. An entry is used while it is younger than the
// timeout and was fetched after the last synchronisation point of the job
// (LOCK, HANG, $ZINCREMENT, TSTART/TCOMMIT, own update). The volume TXID and
// the block version are kept with it, they do not limit its use.
//
// One lock guards the area, blocks are copied out before they are searched.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stddef.h>
#include <errno.h>
#include <signal.h>
#include <sched.h>
#include <time.h>
#include <unistd.h>
#include <sys/types.h>
#include "mumps.h"
#include "database.h"
#include "proto.h"
#include "error.h"
#include "tp.h"
#include "rbuf.h"

short Copy2local(mvar *var, char *rtn);

#define RB_BLK  MAX_LOCBLK
#define RB_END  1                       // no upper bound: last leaf
#define RB_MARK 0x01020304U             // same byte order on both systems?

typedef struct                          // DGP_BLKV reply, block follows
{ u_int   mark;                         // RB_MARK
  u_short hdrsize;                      // sizeof(DB_Block) of the server
  u_short size;                         // block size, 0: do not cache
  u_int   gflags;                       // global flags (GL_TOP_DEFINED)
  u_int   rflags;                       // RB_END
  u_int64 txid;                         // volume TXID
  u_char  low[256];                     // [length][key]
  u_char  high[256];
} rb_reply;

typedef struct
{ u_int64 fetched;                      // when the request was sent [ns]
  var_u   name;
  u_char  vol, uci;
  u_char  ref;                          // used since the clock hand passed
  rb_reply r;
  u_int64 block[RB_BLK / 8];
} rb_slot;

typedef struct
{ u_int   lock;                         // PID of the owner, 0 free
  u_int   timeout;                      // [ms], 0 disabled
  u_int   nslots, count, hand;
  u_int64 hits, misses;
  // followed by u_int index[nslots] and the slots. index[0..count) are the
  // used slots sorted by (vol, uci, name, low), the rest are the free ones
} rb_head;

static rb_head *RB_Head(void)
{ return systab->rbuf_off ? (rb_head *) ((char *) systab + systab->rbuf_off)
                          : NULL;
}

#define RB_INDEX(h)  ((u_int *) ((h) + 1))
#define RB_SLOT(h,n) ((rb_slot *) ((char *) (h) + RB_Offset((h)->nslots)) + (n))

static size_t RB_Offset(u_int nslots)
{ return (sizeof(rb_head) + nslots * sizeof(u_int) + 63) & ~(size_t) 63;
}

size_t RB_Size(void)
{
#ifndef MV1_DGP
  return 0;
#endif
  const char *e = getenv("MV1_REMOTE_CACHE_MB");
  long mb = e ? atol(e) : RB_DEF_MB;
  if (mb <= 0) return 0;
  if (mb > RB_MAX_MB) mb = RB_MAX_MB;
  return (size_t) mb * 1024 * 1024;
}

void RB_Create(void *area, size_t size)         // area is zero filled
{ rb_head *h = (rb_head *) area;
  u_int i;

  h->nslots = (size - sizeof(rb_head) - 64) / (sizeof(rb_slot) + sizeof(u_int));
  for (i = 0; i < h->nslots; i++)
    RB_INDEX(h)[i] = i;
}

static void RB_Lock(rb_head *h)
{ u_int me = getpid(), owner, spins = 0;

  for (;;)
  { owner = 0;
    if (__atomic_compare_exchange_n(&h->lock, &owner, me, 0,
                                    __ATOMIC_ACQUIRE, __ATOMIC_RELAXED))
      return;
    if (!(++spins % 100))
    { // the owner died: take over, and trust nothing it has left behind
      if (kill(owner, 0) < 0 && errno == ESRCH &&
          __atomic_compare_exchange_n(&h->lock, &owner, me, 0,
                                      __ATOMIC_ACQUIRE, __ATOMIC_RELAXED))
      { u_int i;
        h->count = 0;
        for (i = 0; i < h->nslots; i++)
          RB_INDEX(h)[i] = i;
        return;
      }
      sched_yield();
    }
  }
}

static void RB_Unlock(rb_head *h)
{ __atomic_store_n(&h->lock, 0, __ATOMIC_RELEASE);
}

static void RB_Remove(rb_head *h, u_int p)
{ u_int *ix = RB_INDEX(h), n = ix[p];

  memmove(&ix[p], &ix[p + 1], (h->count - p - 1) * sizeof(u_int));
  ix[--h->count] = n;
}

static int KeyOrder(const u_char *a, const u_char *b)   // [length][key]
{ int n = a[0] < b[0] ? a[0] : b[0];
  int d = memcmp(a + 1, b + 1, n);
  return d ? d : a[0] - b[0];
}

static int GlobalOrder(const rb_slot *e, int vol, int uci, const var_u *name)
{ if (e->vol != vol) return e->vol - vol;
  if (e->uci != uci) return e->uci - uci;
  return memcmp(&e->name, name, sizeof(var_u));
}

// number of used entries which sort at or before (vol, uci, name, key)
static u_int RB_Search(rb_head *h, int vol, int uci, const var_u *name,
                       const u_char *key)
{ u_int lo = 0, hi = h->count;

  while (lo < hi)
  { u_int mid = (lo + hi) / 2;
    rb_slot *e = RB_SLOT(h, RB_INDEX(h)[mid]);
    int d = GlobalOrder(e, vol, uci, name);
    if (!d) d = KeyOrder(e->r.low, key);
    if (d <= 0) lo = mid + 1;
    else hi = mid;
  }
  return lo;
}

static int Covers(const rb_slot *e, const u_char *key)  // key >= low is known
{ return (e->r.rflags & RB_END) || KeyOrder(key, e->r.high) < 0;
}

void RB_SetTimeout(u_int ms)
{ rb_head *h = RB_Head();

  if (!h) return;
  RB_Lock(h);
  h->timeout = ms;
  while (h->count) RB_Remove(h, h->count - 1);
  RB_Unlock(h);
}

u_int RB_Timeout(void)
{ rb_head *h = RB_Head();
  return h ? h->timeout : 0;
}

void RB_Stats(u_int64 *hits, u_int64 *misses)
{ rb_head *h = RB_Head();
  *hits = h ? h->hits : 0;
  *misses = h ? h->misses : 0;
}

static u_int64 RB_Now(void)
{ struct timespec ts;
  if (clock_gettime(CLOCK_MONOTONIC, &ts)) return 0;
  return (u_int64) ts.tv_sec * 1000000000ULL + ts.tv_nsec;
}

// job private
static u_int64 rb_floor;                // entries fetched before are too old
static int rb_pending;                  // own updates may be on their way

void RB_Floor(void)
{ if (RB_Timeout()) rb_floor = RB_Now();
}

void RB_Written(int vol, const mvar *var, int kill)
{ if (var)
    RB_Drop(vol, var->uci, &var->name, var->key, var->slen, kill);
  else
    RB_Drop(vol, 0, NULL, NULL, 0, 1);
}

// kill: all of the global (name NULL: of the volume), else the entry which
// answers for the key
void RB_Drop(int vol, int uci, const var_u *name, const u_char *sub, int slen,
             int kill)
{ rb_head *h = RB_Head();
  u_char key[256];
  u_int p;

  if (!h || !h->timeout) return;
  rb_pending = 1;
  RB_Lock(h);
  if (name && !kill)
  { key[0] = slen;
    memcpy(&key[1], sub, slen);
    p = RB_Search(h, vol, uci, name, key);
    if (p)
    { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p - 1]);
      if (!GlobalOrder(e, vol, uci, name) && Covers(e, key))
        RB_Remove(h, p - 1);
    }
  }
  else
  { for (p = h->count; p--; )
    { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p]);
      if (name ? !GlobalOrder(e, vol, uci, name) : e->vol == vol)
        RB_Remove(h, p);
    }
  }
  RB_Unlock(h);
}

// ---------------------------------------------------------------- server side
static u_char *BlockKey(DB_Block *b, int i)             // [length][key]
{ cstring *c = (cstring *) &((int *) b)[((u_short *) b)[i]];
  return &c->buf[1];
}

short RB_ServerLeaf(mvar *var, const cstring *search, u_char *out)
{ rb_reply r;
  DB_Block *b;
  u_char key[256];
  u_int right, size;
  short s;
  int tries = 0;

  memset(&r, 0, sizeof(r));
  r.mark = RB_MARK;
  r.hdrsize = sizeof(DB_Block);
  s = Copy2local(var, "GET");
  if (s < 0) return s;
  // translated globals are not cached: the client invalidates by its own name
  if (s > 0 || shm_vols[volnum - 1]->local_name[0] ||
      memcmp(&db_var.name, &var->name, sizeof(var_u)) ||
      (var->uci && db_var.uci != var->uci) ||
      (var->volset && db_var.volset != var->volset) ||
      !memcmp(&db_var.name.var_cu[0], "$GLOBAL\0", 8))
    goto Reply;
  size = SHM_GET(shm_vols[volnum - 1]->vollab_ref)->block_size;
  if (size > RB_BLK) goto Reply;
  if (search->len > 255) goto Reply;
  db_var.slen = search->len;
  memcpy(db_var.key, search->buf, search->len);
  key[0] = db_var.slen;
  memcpy(&key[1], db_var.key, db_var.slen);

Again:
  s = Get_data(0);
  if ((s < 0 && s != -ERRM7) || level == 0)
  { if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
    if (s < 0 && s != -ERRM7) return s;
    goto Reply;
  }
  b = (DB_Block *) SHM_GET(blk[level]->mem_ref);
  if (b->last_idx < LOW_INDEX) goto Unlock;
  memcpy(out + sizeof(r), b, size);
  r.gflags = partab.jobtab->last_block_flags[volnum - 1];
  r.txid = SHM_GET(shm_vols[volnum - 1]->vollab_ref)->txid;
  memcpy(r.low, KeyOrder(key, BlockKey(b, LOW_INDEX)) < 0
                  ? key : BlockKey(b, LOW_INDEX), 256);
  right = b->right_ptr;
  if (!right)
    r.rflags = RB_END;
  else
  { s = Get_block(right);
    if (s == DB_RESTART && !tries++)
    { s = DB_RestartRead();
      if (s < 0) return s;
      goto Again;
    }
    if (s < 0) goto Unlock;
    b = (DB_Block *) SHM_GET(blk[level]->mem_ref);
    if (b->last_idx < LOW_INDEX) goto Unlock;
    memcpy(r.high, BlockKey(b, LOW_INDEX), BlockKey(b, LOW_INDEX)[0] + 1);
  }
  r.size = size;
Unlock:
  if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
Reply:
  memcpy(out, &r, sizeof(r));
  return sizeof(r) + r.size;
}

// ---------------------------------------------------------------- client side
#ifdef MV1_DGP
#include "dgp.h"

static u_int64 rb_block[RB_BLK / 8];    // private copy of the block in use
static rb_reply rb_info;
static gbd rb_gbd;

// Get the leaf which answers for key into rb_block/rb_info: 0 done,
// RB_PASS the server has to be asked, else error
static short RB_Leaf(int vol, mvar *var, const u_char *key)
{ rb_head *h = RB_Head();
  DGPRequest req;
  DGPReply rep;
  rb_reply r;
  u_int64 now, limit;
  u_int p, n;
  short s;

  if (!h || !h->timeout ||
      !memcmp(&var->name.var_cu[0], "$GLOBAL\0", 8))
    return RB_PASS;
  if (rb_pending)                       // own updates first
  { s = DGP_Barrier();
    if (s < 0) return s;
    rb_floor = RB_Now();
    rb_pending = 0;
  }
  now = RB_Now();
  if (!now) return RB_PASS;
  limit = (u_int64) h->timeout * 1000000ULL;

  RB_Lock(h);
  p = RB_Search(h, vol, var->uci, &var->name, key);
  if (p)
  { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p - 1]);
    if (!GlobalOrder(e, vol, var->uci, &var->name) && Covers(e, key) &&
        e->fetched > rb_floor && now - e->fetched < limit)
    { e->ref = 1;
      h->hits++;
      rb_info = e->r;
      memcpy(rb_block, e->block, e->r.size);
      RB_Unlock(h);
      return 0;
    }
  }
  h->misses++;
  RB_Unlock(h);

  { mvar g;                             // the searched key goes raw: it need
    memcpy(&g, var, MVAR_SIZE);         //   not be a subscript list
    g.slen = 0;
    g.nsubs = 0;
    DGP_MkRequest(&req, DGP_BLKV, 0, &g, key[0], &key[1]);
  }
  s = DGP_Dialog(vol, &req, &rep);
  if (s < 0) return s;
  if (rep.data.len < (short) sizeof(r)) return RB_PASS;
  memcpy(&r, rep.data.buf, sizeof(r));
  if (r.mark != RB_MARK || r.hdrsize != sizeof(DB_Block) || !r.size ||
      r.size > RB_BLK || rep.data.len != (short) (sizeof(r) + r.size))
    return RB_PASS;
  rb_info = r;
  memcpy(rb_block, &rep.data.buf[sizeof(r)], r.size);

  RB_Lock(h);
  p = RB_Search(h, vol, var->uci, &var->name, r.low);
  while (p)                             // drop what overlaps [low, high)
  { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p - 1]);
    if (GlobalOrder(e, vol, var->uci, &var->name) || !Covers(e, r.low)) break;
    if (e->fetched > now)               // somebody was faster
    { RB_Unlock(h);
      return 0;
    }
    RB_Remove(h, --p);
  }
  while (p < h->count)
  { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p]);
    if (GlobalOrder(e, vol, var->uci, &var->name) ||
        (!(r.rflags & RB_END) && KeyOrder(e->r.low, r.high) >= 0))
      break;
    RB_Remove(h, p);
  }
  if (h->count == h->nslots)            // clock replacement
  { for (;;)
    { rb_slot *e;
      if (h->hand >= h->count) h->hand = 0;
      e = RB_SLOT(h, RB_INDEX(h)[h->hand]);
      if (!e->ref) break;
      e->ref = 0;
      h->hand++;
    }
    RB_Remove(h, h->hand);
    p = RB_Search(h, vol, var->uci, &var->name, r.low);
  }
  if (h->count < h->nslots)
  { u_int *ix = RB_INDEX(h);
    rb_slot *e;
    n = ix[h->count];
    memmove(&ix[p + 1], &ix[p], (h->count - p) * sizeof(u_int));
    ix[p] = n;
    h->count++;
    e = RB_SLOT(h, n);
    e->fetched = now;
    e->name = var->name;
    e->vol = vol;
    e->uci = var->uci;
    e->ref = 0;
    e->r = r;
    memcpy(e->block, rb_block, r.size);
  }
  RB_Unlock(h);
  return 0;
}

// Search the private copy. Sets Index, chunk and record as Locate() does
static short RB_Locate(u_char *key)
{ level = 0;
  blk[0] = &rb_gbd;
  SHM_SET(rb_gbd.mem_ref, (struct DB_BLOCK *) rb_block);
  return Locate(key);
}

static int Defined(int slen, short found)       // is the located node there?
{ if (found) return 0;
  return slen || record->len || (rb_info.gflags & GL_TOP_DEFINED);
}

static short Leaf_Get(int vol, mvar *var, u_char *buf)
{ u_char key[256];
  short s;

  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  s = RB_Leaf(vol, var, key);
  if (s) return s;
  s = RB_Locate(key);
  s = Defined(var->slen, s) ? 0 : -ERRM7;
  if (!s)
    s = buf ? mcopy(record->buf, buf, record->len) : record->len;
  blk[0] = NULL;
  return s;
}

short RB_Get(int vol, mvar *var, u_char *buf)
{ return tp_level ? RB_PASS : Leaf_Get(vol, var, buf);
}

// $GET and forward $QUERY of the transaction: as remote_read() in db_tp.c
short RB_TxRead(int vol, mvar *var, int next, mvar *out, u_char *val,
                int *found)
{ u_char key[256], at[256];
  short s, len;

  if (!next)
  { s = Leaf_Get(vol, var, val);
    if (s == RB_PASS) return s;
    *found = s >= 0;
    if (s == -ERRM7) s = 0;
    if (s >= 0) val[s] = '\0';
    return s;
  }
  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  s = RB_Leaf(vol, var, key);
  if (s) return s;
  s = RB_Locate(key);
  if (!s) Index++;                              // strictly after
  blk[0] = NULL;
  if (Index > ((DB_Block *) rb_block)->last_idx)
  { if (rb_info.rflags & RB_END)
    { *found = 0;
      val[0] = '\0';
      return 0;
    }
    memcpy(at, rb_info.high, rb_info.high[0] + 1); // first key of the next leaf
    s = RB_Leaf(vol, var, at);
    if (s) return s;
    s = RB_Locate(at);
    blk[0] = NULL;
    if (s) return RB_PASS;                      // it has moved
  }
  { u_char *k = BlockKey((DB_Block *) rb_block, Index);
    cstring *c = (cstring *) &((int *) rb_block)[((u_short *) rb_block)[Index]];
    cstring *rec = (cstring *) &c->buf[c->buf[1] + 2];
    memcpy(out, var, MVAR_SIZE);
    out->slen = k[0];
    memcpy(out->key, &k[1], k[0]);
    out->key[out->slen] = '\0';
    UTIL_Key_Subs((char *) out->key, out->slen, &out->nsubs, out->subspos);
    len = rec->len;
    memcpy(val, rec->buf, len);
    val[len] = '\0';
  }
  *found = 1;
  return len;
}

short RB_Data(int vol, mvar *var, u_char *buf, cstring *dat)
{ u_char key[256];
  const u_char *next = NULL;
  int d, i = 0;
  short s;

  if (tp_level) return RB_PASS;
  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  s = RB_Leaf(vol, var, key);
  if (s) return s;
  s = RB_Locate(key);
  d = Defined(var->slen, s);
  if (d && dat)
  { memcpy(dat->buf, record->buf, record->len);
    dat->len = record->len;
  }
  if (!s) Index++;                              // the key after this one
  if (Index <= ((DB_Block *) rb_block)->last_idx)
    next = BlockKey((DB_Block *) rb_block, Index);
  else if (!(rb_info.rflags & RB_END))
    next = rb_info.high;
  if (next && (!var->slen ||
               (next[0] > var->slen && !memcmp(next + 1, var->key, var->slen))))
    i = 10;
  blk[0] = NULL;
  return itocstring(buf, i + d);
}

short RB_Order(int vol, mvar *var, u_char *buf, int dir, cstring *dat)
{ u_char key[257], *next;
  int last, i = 0, inblock;
  short s;

  if (tp_level || dir < 0 || var->slen >= 255) return RB_PASS;
  last = UTIL_Key_Last(var);
  key[0] = var->slen + 1;                       // step over the descendants
  memcpy(&key[1], var->key, var->slen);
  key[var->slen + 1] = 255;
  s = RB_Leaf(vol, var, key);
  if (s) return s;
  s = RB_Locate(key);
  inblock = Index <= ((DB_Block *) rb_block)->last_idx;
  blk[0] = NULL;
  buf[0] = '\0';
  if (inblock)
    next = BlockKey((DB_Block *) rb_block, Index);
  else if (rb_info.rflags & RB_END)
    return 0;
  else
    next = rb_info.high;
  if (next[0] < last + 1 || memcmp(&next[1], var->key, last))
    return 0;
  s = UTIL_Key_Extract(&next[last + 1], buf, &i);
  if (s >= 0 && dat && next[0] == last + i)     // the node itself
  { if (!inblock) return RB_PASS;               // its value is not here
    chunk = (cstring *) &((int *) rb_block)[((u_short *) rb_block)[Index]];
    record = (cstring *) &chunk->buf[chunk->buf[1] + 2];
    memcpy(dat->buf, record->buf, record->len);
    dat->len = record->len;
  }
  return s;
}

#else

short RB_Get(int vol, mvar *var, u_char *buf) { return RB_PASS; }
short RB_Data(int vol, mvar *var, u_char *buf, cstring *dat) { return RB_PASS; }
short RB_TxRead(int vol, mvar *var, int next, mvar *out, u_char *val,
                int *found) { return RB_PASS; }
short RB_Order(int vol, mvar *var, u_char *buf, int dir, cstring *dat)
{ return RB_PASS; }

#endif
