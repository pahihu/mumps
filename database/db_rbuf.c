// File: mumps/database/db_rbuf.c
//
// Shared cache of leaf blocks of remote (DGP) volumes, used outside of
// transactions by $GET, $DATA, $ORDER and $QUERY. Inside a transaction it
// serves $GET and both searches; TCOMMIT has the server read again, so a
// stale hit restarts the transaction (see db_tp.c).
//
// An entry is a copy of a leaf block with the range of keys [low, high) which
// it answers for, so that "not there" can be answered too, and the key which
// precedes the block (blocks have no left link). The server keeps no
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

#define RB_END   1                      // no upper bound: last leaf
#define RB_BEGIN 2                      // no key before: first leaf
#define RB_MARK 0x01020304U             // same byte order on both systems?

typedef struct                          // DGP_BLKV reply, block follows
{ u_int   mark;                         // RB_MARK
  u_short hdrsize;                      // sizeof(DB_Block) of the server
  u_short size;                         // block size, 0: do not cache
  u_int   gflags;                       // global flags (GL_TOP_DEFINED)
  u_int   rflags;                       // RB_END, RB_BEGIN
  u_int64 txid;                         // volume TXID
  u_char  low[256];                     // [length][key]
  u_char  high[256];
  u_char  prev[256];                    // last key before the block
} rb_reply;

typedef struct
{ u_int64 fetched;                      // when the request was sent [ns]
  var_u   name;
  u_char  vol, uci;
  u_char  ref;                          // used since the clock hand passed
  rb_reply r;
  u_int64 block[];                      // h->blkmax bytes
} rb_slot;

typedef struct
{ u_int   lock;                         // PID of the owner, 0 free
  u_int   timeout;                      // [ms], 0 disabled
  u_int   nslots, count, hand;
  u_int   blkmax;                       // largest block kept [bytes]
  size_t  size;                         // of the area
  u_int64 hits, misses;
  // followed by u_int index[nslots] and the slots. index[0..count) are the
  // used slots sorted by (vol, uci, name, low), the rest are the free ones
} rb_head;

static rb_head *RB_Head(void)
{ return systab->rbuf_off ? (rb_head *) ((char *) systab + systab->rbuf_off)
                          : NULL;
}

#define RB_INDEX(h)  ((u_int *) ((h) + 1))
#define RB_SLOTSIZE(h) (sizeof(rb_slot) + (h)->blkmax)
#define RB_SLOT(h,n) ((rb_slot *) ((char *) (h) + RB_Offset((h)->nslots) + \
                                   (size_t) (n) * RB_SLOTSIZE(h)))

static size_t RB_Offset(u_int nslots)
{ return (sizeof(rb_head) + nslots * sizeof(u_int) + 63) & ~(size_t) 63;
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

static void RB_Format(rb_head *h, u_int blkmax)  // empty, for such blocks
{ u_int i;

  h->blkmax = blkmax;
  h->count = h->hand = 0;
  h->nslots = (h->size - sizeof(rb_head) - 64) /
              (RB_SLOTSIZE(h) + sizeof(u_int));
  for (i = 0; i < h->nslots; i++)
    RB_INDEX(h)[i] = i;
}

void RB_Create(void *area, size_t size)         // area is zero filled
{ rb_head *h = (rb_head *) area;

  h->size = size;
  RB_Format(h, RB_DEF_BLKKB * 1024);
}

void RB_SetMaxBlock(u_int kb)
{ rb_head *h = RB_Head();

  if (!h) return;
  RB_Lock(h);
  RB_Format(h, kb * 1024);
  RB_Unlock(h);
}

u_int RB_MaxBlock(void)
{ rb_head *h = RB_Head();
  return h ? h->blkmax / 1024 : RB_DEF_BLKKB;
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
        RB_Remove(h, --p);
    }
    if (p < h->count)                   // a new node just before the next
    { rb_slot *e = RB_SLOT(h, RB_INDEX(h)[p]); // entry changes its prev
      if (!GlobalOrder(e, vol, uci, name) && !(e->r.rflags & RB_BEGIN) &&
          KeyOrder(e->r.prev, key) < 0)
        RB_Remove(h, p);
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
{ u_int maxkb;
  rb_reply r;
  DB_Block *b;
  u_char key[256];
  u_int right, size;
  u_int64 seen;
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
  if (search->len < 1 || search->len > 256) goto Reply;
  maxkb = search->buf[0];
  if (maxkb > RB_MAX_BLKKB) maxkb = RB_MAX_BLKKB;
  if (size > maxkb * 1024) goto Reply;
  db_var.slen = search->len - 1;
  memcpy(db_var.key, &search->buf[1], db_var.slen);
  key[0] = db_var.slen;
  memcpy(&key[1], db_var.key, db_var.slen);

Again:
  r.size = r.rflags = 0;
  db_var.slen = key[0];
  memcpy(db_var.key, &key[1], key[0]);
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
  r.txid = seen = SHM_GET(shm_vols[volnum - 1]->vollab_ref)->txid;
  memcpy(r.low, KeyOrder(key, BlockKey(b, LOW_INDEX)) < 0
                  ? key : BlockKey(b, LOW_INDEX), 256);
  right = b->right_ptr;
  if (!right)
    r.rflags |= RB_END;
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
  // the key before the block: what a backward search for its first key finds
  { u_char *first = BlockKey((DB_Block *) (out + sizeof(r)), LOW_INDEX);
    if (!first[0])
      r.rflags |= RB_BEGIN;
    else
    { db_var.slen = first[0];
      memcpy(db_var.key, &first[1], first[0]);
      s = Get_data(-1);
      if ((s < 0 && s != -ERRM7) || level == 0 || Index - 1 < LOW_INDEX)
        goto Unlock;
      b = (DB_Block *) SHM_GET(blk[level]->mem_ref);
      memcpy(r.prev, BlockKey(b, Index - 1), BlockKey(b, Index - 1)[0] + 1);
    }
  }
  // a restart inside may have let a writer in: then all is to be read again
  if (SHM_GET(shm_vols[volnum - 1]->vollab_ref)->txid != seen)
  { if (tries++ > 2) goto Unlock;
    goto Again;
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

static u_int64 rb_block[RB_MAX_BLKKB * 1024 / 8]; // the block in use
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

  { u_char ask[256];
    mvar g;                             // the searched key goes raw: it need
    memcpy(&g, var, MVAR_SIZE);         //   not be a subscript list
    g.slen = 0;
    g.nsubs = 0;
    // data: [largest block in KB][searched key]. Not in msgflag, its bits
    // mean other things to the transport
    ask[0] = h->blkmax / 1024;
    memcpy(&ask[1], &key[1], key[0]);
    DGP_MkRequest(&req, DGP_BLKV, 0, &g, key[0] + 1, ask);
  }
  s = DGP_Dialog(vol, &req, &rep);
  if (s < 0) return s;
  if (rep.data.len < (short) sizeof(r)) return RB_PASS;
  memcpy(&r, rep.data.buf, sizeof(r));
  if (r.mark != RB_MARK || r.hdrsize != sizeof(DB_Block) || !r.size ||
      r.size > sizeof(rb_block) || rep.data.len != (short) (sizeof(r) + r.size))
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
  if (h->count < h->nslots && r.size <= h->blkmax)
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

static cstring *Record(int i)                   // of the private block
{ cstring *c = (cstring *) &((int *) rb_block)[((u_short *) rb_block)[i]];
  return (cstring *) &c->buf[c->buf[1] + 2];
}

// The node after (dir > 0) or before the search key: 1 found, key in
// found[] and its value in val, 0 there is none, RB_PASS or an error
static short Step(int vol, mvar *var, const u_char *key, int dir,
                  u_char *found, u_char *val, short *len)
{ u_char at[256];
  cstring *rec;
  int i, last;
  short s;

  s = RB_Leaf(vol, var, key);
  if (s) return s;
  s = RB_Locate((u_char *) key);
  blk[0] = NULL;
  last = ((DB_Block *) rb_block)->last_idx;
  i = dir > 0 ? Index + !s : Index - 1;
  if (i > last || i < LOW_INDEX)                // it is in another block
  { if (rb_info.rflags & (dir > 0 ? RB_END : RB_BEGIN))
      return 0;
    memcpy(at, dir > 0 ? rb_info.high : rb_info.prev, 256);
    s = RB_Leaf(vol, var, at);
    if (s) return s;
    s = RB_Locate(at);
    blk[0] = NULL;
    if (s) return RB_PASS;                      // it has moved
    i = Index;
  }
  memcpy(found, BlockKey((DB_Block *) rb_block, i),
         BlockKey((DB_Block *) rb_block, i)[0] + 1);
  if (!found[0] && !(rb_info.gflags & GL_TOP_DEFINED))
    return 0;                                   // the placeholder of the top
  // as DB_QueryEx(): from a leading "" subscript the top is not returned
  if (!found[0] && key[0] && (key[1] == 0 || key[1] == 255))
    return 0;
  rec = Record(i);
  *len = rec->len;
  if (val)
  { memcpy(val, rec->buf, rec->len);
    val[rec->len] = '\0';
  }
  return 1;
}

// $GET (dir 0) and $QUERY of the transaction: as remote_read() in db_tp.c
short RB_TxRead(int vol, mvar *var, int dir, mvar *out, u_char *val,
                int *found)
{ u_char key[256], k[256];
  short s, len = 0;

  if (!dir)
  { s = Leaf_Get(vol, var, val);
    if (s == RB_PASS) return s;
    *found = s >= 0;
    if (s == -ERRM7) s = 0;
    if (s >= 0) val[s] = '\0';
    return s;
  }
  *found = 0;
  val[0] = '\0';
  if (dir < 0 && !var->slen) return 0;
  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  s = Step(vol, var, key, dir, k, val, &len);
  if (s != 1) return s;
  memcpy(out, var, MVAR_SIZE);
  out->slen = k[0];
  memcpy(out->key, &k[1], k[0]);
  out->key[out->slen] = '\0';
  UTIL_Key_Subs((char *) out->key, out->slen, &out->nsubs, out->subspos);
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
{ u_char key[256], k[256], val[MAX_STR_LEN + 2];
  int last, i = 0;
  short s, r, len;
  mvar v;

  if (tp_level || var->slen >= 255) return RB_PASS;
  memcpy(&v, var, MVAR_SIZE + var->slen);
  last = UTIL_Key_Last(&v);
  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  if (dir >= 0) key[++key[0]] = 255;            // step over the descendants
  s = Step(vol, var, key, dir < 0 ? -1 : 1, k, val, &len);
  if (s < 0) return s;
  buf[0] = '\0';
  if (!s || k[0] < last + 1 || memcmp(&k[1], var->key, last))
    return 0;
  s = UTIL_Key_Extract(&k[last + 1], buf, &i);
  if (s < 0 || !dat) return s;
  if (k[0] == last + i)                         // the node itself
  { memcpy(dat->buf, val, len);
    dat->len = len;
  }
  else if (dir < 0)                             // a descendant: look up node
  { r = s;
    v.slen = last + i;
    memcpy(v.key, &k[1], v.slen);
    len = Leaf_Get(vol, &v, val);
    if (len == RB_PASS) return RB_PASS;
    if (len >= 0)
    { memcpy(dat->buf, val, len);
      dat->len = len;
    }
    else if (len != -ERRM7)
      return len;
    s = r;
  }
  return s;
}

// $QUERY: var is the resolved reference, ref the one which names the result
short RB_Query(int vol, mvar *var, const mvar *ref, u_char *buf, int dir,
               int flags, cstring *dat)
{ u_char key[256], k[256], val[MAX_STR_LEN + 2];
  short s, len;
  mvar out;

  if (tp_level || var->uci != ref->uci || var->volset != ref->volset ||
      memcmp(&var->name, &ref->name, sizeof(var_u)))
    return RB_PASS;
  buf[0] = '\0';
  if (dir < 0 && !var->slen) return 0;
  key[0] = var->slen;
  memcpy(&key[1], var->key, var->slen);
  s = Step(vol, var, key, dir < 0 ? -1 : 1, k, val, &len);
  if (s != 1) return s;
  if (dat)
  { memcpy(dat->buf, val, len);
    dat->len = len;
  }
  memset(&out, 0, sizeof(out));
  out.uci = flags & GLO_NOUCI ? 0 : ref->uci;
  out.volset = flags & GLO_NOVOL ? 0 : ref->volset;
  out.name = ref->name;
  out.slen = k[0];
  memcpy(out.key, &k[1], k[0]);
  return UTIL_String_Mvar(&out, buf, 9999);
}

#else

short RB_Get(int vol, mvar *var, u_char *buf) { return RB_PASS; }
short RB_Data(int vol, mvar *var, u_char *buf, cstring *dat) { return RB_PASS; }
short RB_TxRead(int vol, mvar *var, int next, mvar *out, u_char *val,
                int *found) { return RB_PASS; }
short RB_Order(int vol, mvar *var, u_char *buf, int dir, cstring *dat)
{ return RB_PASS; }
short RB_Query(int vol, mvar *var, const mvar *ref, u_char *buf, int dir,
               int flags, cstring *dat) { return RB_PASS; }

#endif
