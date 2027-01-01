// File: mumps/database/db_tp.c
//
// Transactions: the global part (the local variables are in runtime_tp.c).
//
// A transaction does not change the database. Its SETs and KILLs go into a
// private change-set, and the reads see the database through it. Meanwhile
// the version of every block which was read is remembered (a block has a new
// version whenever it is changed, see TXSET()). TCOMMIT checks that these
// are still the current ones. If they are, nothing was changed behind our
// back, and the change-set is played back through the normal DB_SetEx() and
// DB_KillEx(), so journaling, replication and block allocation work as for
// any other update. If not, the transaction restarts.
//
// The playback must not be mixed with the updates of other jobs. The normal
// locking cannot be held over many updates (a KILL gives up the lock, the
// buffers must be refilled), so a commit takes systab->tpgate first. A job
// which gets the exclusive global lock waits as long as the gate is held by
// somebody else (see SemOpEx()). A transaction which failed to commit three
// times holds the gate from its next start, so it cannot fail again.
//
// Change-set: SETs are in a sorted array, a KILL removes the SETs it covers
// and is itself kept as a "tombstone" (key and kind), also sorted. A SET after
// a KILL stays, as the KILL removed only the earlier ones.
// The kind says what is killed: the node (KILL_VAL), what is below it
// (KILL_SUBS) or both (KILL_ALL). There is at most one tombstone per key, and
// there are none below one which has KILL_SUBS.
// Remote (DGP) volumes: block versions do not travel, so a read is remembered
// with a hash of its result, and the server does it again at TCOMMIT. The
// reads and changes for one system go in one DGP_TXCM message, which the
// server validates and applies while it holds its gate. It does not wait for
// the gate (it answers "busy"), so systems committing to each other cannot
// deadlock. The systems are committed one by one in SYSID order, the local one
// among them. If there is more than one, all are validated first. Each system
// is atomic, but all of them together are not: after one has committed, the
// failure of another is reported (Z104) and nothing is taken back.
// Not supported inside a transaction: routine translations.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>
#include <errno.h>
#include <signal.h>
#include <sys/types.h>
#include "mumps.h"
#include "proto.h"
#include "error.h"
#include "database.h"
#include "tp.h"
#include "rbuf.h"
#ifdef MV1_DGP
#include "dgp.h"
#include <arpa/inet.h>
#endif

#define TP_MAXCHANGE    (64 << 20)              // bytes of changes
#define TP_GATESLEEP    2000                    // microseconds
#define TP_MAXBATCH     1024                    // blocks validated per lock

int tp_repl_held = 0;                           // commit has SEM_REPL

static int gate_mine = 0;                       // we hold systab->tpgate
static int gate_repl = 0;                       // and SEM_REPL (tp_repl_held)
static int tp_bypass = 0;                       // our own database calls
static int rs_on = 0;                           // reads are recorded
static int rs_conflict = 0;                     // a block changed under us

typedef struct { u_int block; u_int vol; u_int64 ver; } rs_ent;
static rs_ent *rs = NULL;                       // blocks read: open hashing
static size_t rs_cap = 0, rs_n = 0;

typedef struct TPW
{ var_u name;
  u_char vol, uci, slen, what;                   // what: tombstones only
  int vlen;
  u_char data[];                                // key, then value and 0
} tpw;

static tpw **cs = NULL;                         // SETs, sorted
static int ncs = 0, ccs = 0;
static tpw **tb = NULL;                         // KILLs (tombstones), sorted
static int ntb = 0, ctb = 0;
static size_t cbytes = 0;                       // memory of the above

typedef struct { u_short len; u_char buf[MAX_STR_LEN + 2]; } tpcs;

// While there are savepoints, what a SET or KILL changes in the two arrays is
// logged: the entry which was there, or only its key if there was none
typedef struct { tpw *w; u_char tomb, present; } tpu;
static tpu *ul = NULL;
static int nul = 0, cul = 0;
static int nsave = 0;                           // savepoints exist
static size_t ubytes = 0;                       // memory held by the log

#define is_remote(vol) (shm_vols[vol]->local_name[0] != 0)   // 0 based

#define TP_GET          0                       // kinds of reads
#define TP_NEXT         1
#define TP_PREV         2

typedef struct                                  // a read of a remote volume
{ u_int64 hash;                                 // of the result
  var_u name;
  u_char op, vol, uci, slen;                    // vol is 0 based
  u_char key[];
} rr_ent;

static rr_ent **rr = NULL;                      // in the order made
static int nrr = 0, crr = 0;
static int *rh = NULL;                          // hashing: index into rr + 1
static int rhcap = 0;
static size_t rrbytes = 0;
static int rem_used = 0;                        // transaction used remote VOLs

static void rr_free(void)
{ while (nrr) free(rr[--nrr]);
  free(rr);
  free(rh);
  rr = NULL;
  rh = NULL;
  crr = rhcap = 0;
  rrbytes = 0;
}

#ifdef MV1_DGP
static u_int64 hash_add(u_int64 h, const void *buf, int len)
{ const u_char *p = buf;

  while (len-- > 0) h = (h ^ *p++) * 1099511628211ULL;
  return h;
}

static int rr_slot(int *h, int cap, int op, int vol, int uci,
                   const var_u *name, const u_char *key, int slen)
{ u_char id[4] = { op, vol, uci, slen };
  u_int64 v = hash_add(1469598103934665603ULL, id, 4);
  int k;

  v = hash_add(hash_add(v, name, sizeof(var_u)), key, slen);
  for (k = v & (cap - 1); h[k]; k = (k + 1) & (cap - 1))
  { rr_ent *e = rr[h[k] - 1];
    if (e->op == op && e->vol == vol && e->uci == uci && e->slen == slen &&
        !memcmp(&e->name, name, sizeof(var_u)) && !memcmp(e->key, key, slen))
      break;
  }
  return k;
}

// Remember a read and its result
static short rr_add(const mvar *m, int op, u_int64 hash)
{ rr_ent *e;
  int k, i, vol = m->volset - 1;

  if (!rs_on || rs_conflict) return 0;
  if (2 * (nrr + 1) > rhcap)                    // grow
  { int ncap = rhcap ? 2 * rhcap : 256;
    int *nh = calloc(ncap, sizeof(int));
    if (!nh) return -(ERRZ56 + ERRMLAST);
    for (i = 0; i < nrr; i++)
      nh[rr_slot(nh, ncap, rr[i]->op, rr[i]->vol, rr[i]->uci, &rr[i]->name,
                 rr[i]->key, rr[i]->slen)] = i + 1;
    free(rh);
    rh = nh;
    rhcap = ncap;
  }
  k = rr_slot(rh, rhcap, op, vol, m->uci, &m->name, m->key, m->slen);
  if (rh[k])
  { if (rr[rh[k] - 1]->hash != hash)            // read again and it differs
    { rs_conflict = 1;
      partab.jobtab->attention = 1;             // restart soon (see run())
    }
    return 0;
  }
  if (rrbytes > TP_MAXCHANGE) return -(ERRZ100 + ERRMLAST);
  if (nrr == crr)
  { int nc = crr ? 2 * crr : 256;
    rr_ent **p = realloc(rr, nc * sizeof(*p));
    if (!p) return -(ERRZ56 + ERRMLAST);
    rr = p;
    crr = nc;
  }
  e = malloc(sizeof(rr_ent) + m->slen);
  if (!e) return -(ERRZ56 + ERRMLAST);
  e->hash = hash;
  e->name = m->name;
  e->op = op;
  e->vol = vol;
  e->uci = m->uci;
  e->slen = m->slen;
  memcpy(e->key, m->key, m->slen);
  rr[nrr++] = e;
  rh[k] = nrr;
  rrbytes += sizeof(rr_ent) + e->slen;
  return 0;
}

// The hash of a result: is there one, its key (NEXT, PREV) and data
static u_int64 hash_result(int found, const mvar *key, const u_char *val,
                           int len)
{ u_char c = found;
  u_int64 h = hash_add(1469598103934665603ULL, &c, 1);

  if (!found) return h;
  if (key) h = hash_add(hash_add(h, &key->slen, 1), key->key, key->slen);
  return hash_add(h, val, len);
}

static short remote_read(const mvar *m, int op, mvar *out, u_char *val,
                         int *found);
#endif

//-----------------------------------------------------------------------------
// Reads

void TPG_Begin(void)
{ rs_on = 1;
  rs_conflict = 0;
  rem_used = 0;
}

void TPG_ReadBlock(int vol, u_int block, u_int64 ver)
{ size_t k;

  if (!rs_on || rs_conflict) return;
  if (2 * (rs_n + 1) > rs_cap)                  // grow
  { size_t ncap = rs_cap ? 2 * rs_cap : 1024, i;
    rs_ent *nr;
    if (rs_n >= TP_MAXREAD) { rs_conflict = 2; goto flag; }
    nr = calloc(ncap, sizeof(rs_ent));
    if (!nr) { rs_conflict = 2; goto flag; }
    for (i = 0; i < rs_cap; i++)
      if (rs[i].block)
      { k = (rs[i].block * 2654435761U + rs[i].vol) & (ncap - 1);
        while (nr[k].block) k = (k + 1) & (ncap - 1);
        nr[k] = rs[i];
      }
    free(rs);
    rs = nr;
    rs_cap = ncap;
  }
  k = (block * 2654435761U + vol) & (rs_cap - 1);
  while (rs[k].block)
  { if (rs[k].block == block && rs[k].vol == (u_int) vol)
    { if (rs[k].ver != ver)                     // two versions of a block:
      { rs_conflict = 1;                        //   what we read is not
        goto flag;                              //   consistent
      }
      return;
    }
    k = (k + 1) & (rs_cap - 1);
  }
  rs[k].block = block;
  rs[k].vol = vol;
  rs[k].ver = ver;
  rs_n++;
  return;
flag:
  partab.jobtab->attention = 1;                 // restart soon (see run())
  partab.jobtab->async_error = (rs_conflict == 2) ? -(ERRZ100 + ERRMLAST)
                                                  : -(ERRZ103 + ERRMLAST);
}

int TPG_Conflicted(void)
{ return rs_conflict == 1;
}

//-----------------------------------------------------------------------------
// The change-set

static int tpw_cmp(const tpw *a, int vol, int uci, const var_u *name,
                   const u_char *key, int slen)
{ int d, n;

  if ((d = (int) a->vol - vol)) return d;
  if ((d = (int) a->uci - uci)) return d;
  if ((d = memcmp(&a->name, name, sizeof(var_u)))) return d;
  n = a->slen < slen ? a->slen : slen;
  if ((d = memcmp(a->data, key, n))) return d;
  return (int) a->slen - slen;
}

static int same_global(const tpw *a, int vol, int uci, const var_u *name)
{ return a->vol == vol && a->uci == uci && !memcmp(&a->name, name,
                                                   sizeof(var_u));
}

static int is_prefix(const tpw *a, const u_char *key, int slen)
{ return a->slen >= slen && !memcmp(a->data, key, slen);
}

static int lower_bound(tpw **arr, int n, int vol, int uci, const var_u *name,
                       const u_char *key, int slen)
{ int lo = 0, hi = n;

  while (lo < hi)
  { int mid = (lo + hi) / 2;
    if (tpw_cmp(arr[mid], vol, uci, name, key, slen) < 0) lo = mid + 1;
    else hi = mid;
  }
  return lo;
}

static short grow(tpw ***arr, int *cap, int n)
{ if (n < *cap) return 0;
  { int nc = *cap ? 2 * *cap : 256;
    tpw **p = realloc(*arr, nc * sizeof(tpw *));
    if (!p) return -(ERRZ56 + ERRMLAST);
    *arr = p;
    *cap = nc;
  }
  return 0;
}

static tpw *mk(const mvar *v, const u_char *val, int vlen)
{ tpw *w = malloc(sizeof(tpw) + v->slen + vlen + 1);

  if (!w) return NULL;
  w->name = v->name;
  w->vol = v->volset;
  w->uci = v->uci;
  w->slen = v->slen;
  w->what = 0;
  w->vlen = vlen;
  memcpy(w->data, v->key, v->slen);
  if (val)
  { memcpy(w->data + v->slen, val, vlen);
    w->data[v->slen + vlen] = '\0';
  }
  return w;
}

static size_t wsize(const tpw *w)
{ return sizeof(tpw) + w->slen + w->vlen + 1 + sizeof(tpw *);
}

static short ul_room(int need)                  // before changing anything
{ if (!nsave || nul + need <= cul) return 0;
  { int nc = cul ? cul : 256;
    tpu *p;
    while (nc < nul + need) nc *= 2;
    p = realloc(ul, nc * sizeof(tpu));
    if (!p) return -(ERRZ56 + ERRMLAST);
    ul = p;
    cul = nc;
  }
  return 0;
}

static void ul_add(tpw *w, int tomb, int present) // takes over w
{ ul[nul].w = w;
  ul[nul].tomb = tomb;
  ul[nul++].present = present;
  ubytes += wsize(w);
}

static void drop(tpw *w, int tomb)              // w left an array
{ cbytes -= wsize(w);
  if (nsave) ul_add(w, tomb, 1);
  else free(w);
}

// remember that there is no entry for the key of w
static short ul_absent(const tpw *w, int tomb)
{ tpw *k;

  if (!nsave) return 0;
  k = malloc(sizeof(tpw) + w->slen + 1);
  if (!k) return -(ERRZ56 + ERRMLAST);
  memcpy(k, w, sizeof(tpw) + w->slen);
  k->vlen = 0;
  k->data[k->slen] = '\0';
  ul_add(k, tomb, 0);
  return 0;
}

static void remove_range(tpw **arr, int *n, int from, int to)
{ int i;

  for (i = from; i < to; i++) drop(arr[i], arr == tb);
  memmove(&arr[from], &arr[to], (*n - to) * sizeof(tpw *));
  *n -= to - from;
}

// the tombstone which killed this node, or NULL
static tpw *covered(const mvar *v)
{ int i = lower_bound(tb, ntb, v->volset, v->uci, &v->name, v->key, v->slen);

  if (i < ntb && !tpw_cmp(tb[i], v->volset, v->uci, &v->name, v->key, v->slen))
  { if (tb[i]->what & KILL_VAL) return tb[i];
  }                                             // else look above it
  // if a KILL above covers the key, it is the one just before it
  if (i > 0 && same_global(tb[i - 1], v->volset, v->uci, &v->name) &&
      (tb[i - 1]->what & KILL_SUBS) && tb[i - 1]->slen < v->slen &&
      !memcmp(tb[i - 1]->data, v->key, tb[i - 1]->slen))
    return tb[i - 1];
  return NULL;
}

// 1: the change-set defines it (*rec), 0: it is killed, -1: ask the database
static int cs_lookup(const mvar *v, tpw **rec)
{ int i = lower_bound(cs, ncs, v->volset, v->uci, &v->name, v->key, v->slen);

  if (i < ncs && !tpw_cmp(cs[i], v->volset, v->uci, &v->name, v->key, v->slen))
  { *rec = cs[i];
    return 1;
  }
  return covered(v) ? 0 : -1;
}

static short too_big(const mvar *v, int len)
{ int i = 4 + v->slen + 2 + len;               // as in DB_SetEx()

  i = ((i + 3) >> 2) << 2;
  i += 4;
  if (i > (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size - BLK_HDR_SIZE))
    return -ERRM75;
  return 0;
}

short TPG_Set(cstring *data)                    // SET at db_var
{ mvar *v = &db_var;
  tpw *w, *old = NULL;
  int i;
  short s;

  s = too_big(v, data->len);
  if (s < 0) return s;
  if (shm_vols[volnum - 1]->flags & VOL_RDONLY) return -(ERRZ93 + ERRMLAST);
  if (cbytes + ubytes > TP_MAXCHANGE) return -(ERRZ100 + ERRMLAST);
  s = ul_room(1);
  if (s < 0) return s;
  i = lower_bound(cs, ncs, v->volset, v->uci, &v->name, v->key, v->slen);
  if (i < ncs && !tpw_cmp(cs[i], v->volset, v->uci, &v->name, v->key, v->slen))
    old = cs[i];
  w = mk(v, data->buf, data->len);
  if (!w) return -(ERRZ56 + ERRMLAST);
  if (old)
  { drop(old, 0);
    cs[i] = w;
  }
  else
  { s = grow(&cs, &ccs, ncs);
    if (s >= 0) s = ul_absent(w, 0);
    if (s < 0) { free(w); return s; }
    memmove(&cs[i + 1], &cs[i], (ncs - i) * sizeof(tpw *));
    cs[i] = w;
    ncs++;
  }
  cbytes += wsize(w);
  return data->len;
}

short TPG_Kill(int what)                        // KILL at db_var
{ mvar *v = &db_var;
  tpw *w;
  int i, j, k;
  short s;

  what &= KILL_ALL;
  if (shm_vols[volnum - 1]->flags & VOL_RDONLY) return -(ERRZ93 + ERRMLAST);

  // the SETs it covers are gone: the node is first, then what is below it
  i = lower_bound(cs, ncs, v->volset, v->uci, &v->name, v->key, v->slen);
  k = i < ncs && !tpw_cmp(cs[i], v->volset, v->uci, &v->name, v->key, v->slen);
  for (j = i + k; j < ncs && same_global(cs[j], v->volset, v->uci, &v->name) &&
                  is_prefix(cs[j], v->key, v->slen); j++);
  s = ul_room(j - i + 1);
  if (s < 0) return s;
  if (what & KILL_SUBS) remove_range(cs, &ncs, i + k, j);
  if (k && (what & KILL_VAL)) remove_range(cs, &ncs, i, i + 1);

  i = lower_bound(tb, ntb, v->volset, v->uci, &v->name, v->key, v->slen);
  if (i > 0 && same_global(tb[i - 1], v->volset, v->uci, &v->name) &&
      (tb[i - 1]->what & KILL_SUBS) && tb[i - 1]->slen < v->slen &&
      !memcmp(tb[i - 1]->data, v->key, tb[i - 1]->slen))
    return 0;                                   // a KILL above does it
  if (i < ntb && !tpw_cmp(tb[i], v->volset, v->uci, &v->name, v->key, v->slen))
  { if ((tb[i]->what | what) != tb[i]->what)    // same node: add to it
    { if (nsave)
      { w = mk(v, NULL, 0);                     // keep what it was
        if (!w) return -(ERRZ56 + ERRMLAST);
        w->what = tb[i]->what;
        ul_add(w, 1, 1);
      }
      tb[i]->what |= what;
    }
  }
  else
  { if (cbytes + ubytes > TP_MAXCHANGE) return -(ERRZ100 + ERRMLAST);
    w = mk(v, NULL, 0);
    if (!w) return -(ERRZ56 + ERRMLAST);
    w->what = what;
    s = grow(&tb, &ctb, ntb);
    if (s >= 0) s = ul_absent(w, 1);
    if (s < 0) { free(w); return s; }
    memmove(&tb[i + 1], &tb[i], (ntb - i) * sizeof(tpw *));
    tb[i] = w;
    ntb++;
    cbytes += wsize(w);
  }
  if (tb[i]->what & KILL_SUBS)                  // and so are the KILLs below
  { j = i + 1;
    while (j < ntb && same_global(tb[j], v->volset, v->uci, &v->name) &&
           is_prefix(tb[j], v->key, v->slen)) j++;
    s = ul_room(j - i - 1);
    if (s < 0) return s;
    remove_range(tb, &ntb, i + 1, j);
  }
  return 0;
}

//-----------------------------------------------------------------------------
// Savepoints

int TPG_Save(void)
{ nsave = 1;
  return nul;
}

// Back to the arrays as they were at the mark. They cannot need more room than
// they already had.
void TPG_Undo(int mark)
{ while (nul > mark)
  { tpu *u = &ul[--nul];
    tpw **arr = u->tomb ? tb : cs, *w = u->w;
    int *n = u->tomb ? &ntb : &ncs;
    int i = lower_bound(arr, *n, w->vol, w->uci, &w->name, w->data, w->slen);
    int found = i < *n && !tpw_cmp(arr[i], w->vol, w->uci, &w->name, w->data,
                                   w->slen);

    ubytes -= wsize(w);
    if (found)
    { cbytes -= wsize(arr[i]);
      free(arr[i]);
    }
    if (u->present)
    { if (!found)
      { memmove(&arr[i + 1], &arr[i], (*n - i) * sizeof(tpw *));
        (*n)++;
      }
      arr[i] = w;
      cbytes += wsize(w);
    }
    else
    { if (found)
      { memmove(&arr[i], &arr[i + 1], (*n - i - 1) * sizeof(tpw *));
        (*n)--;
      }
      free(w);
    }
  }
}

void TPG_Release(void)
{ while (nul) free(ul[--nul].w);
  free(ul);
  ul = NULL;
  cul = 0;
  nsave = 0;
  ubytes = 0;
}

void TPG_Reset(void)
{ int i;

  TPG_Release();
  rr_free();
  for (i = 0; i < ncs; i++) free(cs[i]);
  for (i = 0; i < ntb; i++) free(tb[i]);
  ncs = ntb = 0;
  cbytes = 0;
  free(rs);
  rs = NULL;
  rs_cap = rs_n = 0;
  rs_on = 0;
  rs_conflict = 0;
}

void TPG_Forget(void)                           // in a fork()ed child
{ gate_mine = 0;                                // the parent has them
  gate_repl = 0;
  tp_repl_held = 0;
  TPG_Reset();
}

//-----------------------------------------------------------------------------
// Reads through the change-set. All database calls are made with tp_bypass
// raised, so they are not intercepted again. Each one starts with a
// Copy2local(), so db_var is not valid after them.

short TPG_Intercept(void)                       // call after Copy2local()
{ if (!tp_level || !rs_on || tp_bypass) return 0;
  if (db_var.name.var_cu[0] == '$') return 0;   // ^$GLOBAL and the like
  if (is_remote(volnum - 1))
  {
#ifdef MV1_DGP
    rem_used = 1;
    TPG_Serial(0);              // others may wait for our gate: give it up
#else
    return -1;
#endif
  }
  return 1;
}

static void mv_copy(mvar *to, const mvar *from)
{ bcopy(from, to, MVAR_SIZE + from->slen);
}

static short db_get(mvar *key, u_char *buf)     // from the database
{ short s;

#ifdef MV1_DGP
  if (tp_level && key->volset && is_remote(key->volset - 1))
  { int found;
    s = remote_read(key, TP_GET, NULL, buf, &found);
    if (s < 0) return s;
    return found ? s : -ERRM7;
  }
#endif
  tp_bypass++;
  s = DB_GetEx(key, buf, 0, 0);
  tp_bypass--;
  return s;
}

// next key in the database, found: 0 none, 1 key in *out (and data in dat)
static short db_next(mvar *from, int dir, mvar *out, cstring *dat, int *found)
{ mvar q;
  u_char nb[4];
  short s;

#ifdef MV1_DGP
  if (tp_level && from->volset && is_remote(from->volset - 1))
  { s = remote_read(from, dir < 0 ? TP_PREV : TP_NEXT, out, dat->buf, found);
    if (s < 0) return s;
    dat->len = s;
    return 0;
  }
#endif
  mv_copy(&q, from);
  nb[0] = 1;                                    // cleared when there is none
  nb[1] = 0;
  tp_bypass++;
  s = DB_QueryEx(&q, nb, dir, 0, dat);
  tp_bypass--;
  if (s < 0) return s;
  *found = nb[0] != 0;
  if (*found) mv_copy(out, &db_var);
  return 0;
}

// next key in the merged view: 0 none, 1 key in *out, data in dat
static short merged_next(mvar *from, int dir, mvar *out, cstring *dat)
{ mvar cur, dbk, ovk;
  tpcs dd;
  int have_db = 0, have_ov = 0, found, i, c;
  tpw *t, *ov = NULL;
  short s;

  mv_copy(&cur, from);
  for (;;)                                      // the database side
  { s = db_next(&cur, dir, &dbk, (cstring *) &dd, &found);
    if (s < 0) return s;
    if (!found) break;
    t = covered(&dbk);
    if (!t) { have_db = 1; break; }
    mv_copy(&cur, &dbk);                        // killed: skip what it covers
    if (!(t->what & KILL_SUBS)) continue;       // only this node
    if (dir > 0)
    { if (t->slen < 255 - 1)
      { u_char k[256];
        memcpy(k, t->data, t->slen);
        k[t->slen] = 255;
        if (UTIL_Key_KeyCmp(k, dbk.key, t->slen + 1, dbk.slen) > 0)
        { memcpy(cur.key, k, t->slen + 1);
          cur.slen = t->slen + 1;
        }
      }
    }
    else
    { if (!(t->what & KILL_VAL))                // the node above is alive
      { mv_copy(&dbk, &cur);
        memcpy(dbk.key, t->data, t->slen);
        dbk.slen = t->slen;
        s = db_get(&dbk, ((cstring *) &dd)->buf);
        if (s >= 0)
        { ((cstring *) &dd)->len = s;
          have_db = 1;
          break;
        }
        if (s != -ERRM7) return s;
      }
      if (!t->slen) break;                      // all of it
      memcpy(cur.key, t->data, t->slen);
      cur.slen = t->slen;
    }
  }
  i = lower_bound(cs, ncs, from->volset, from->uci, &from->name, from->key,
                  from->slen);
  if (dir > 0)
  { if (i < ncs && !tpw_cmp(cs[i], from->volset, from->uci, &from->name,
                            from->key, from->slen))
      i++;                                      // strictly after
    if (i < ncs && same_global(cs[i], from->volset, from->uci, &from->name))
      ov = cs[i];
  }
  else if (i > 0 && same_global(cs[i - 1], from->volset, from->uci,
                                &from->name))
    ov = cs[i - 1];
  if (ov)
  { have_ov = 1;
    mv_copy(&ovk, from);
    ovk.slen = ov->slen;
    memcpy(ovk.key, ov->data, ov->slen);
  }
  if (!have_db && !have_ov) return 0;
  if (have_db && have_ov)
  { c = UTIL_Key_KeyCmp(dbk.key, ovk.key, dbk.slen, ovk.slen);
    if (dir < 0) c = -c;
    if (c < 0) have_ov = 0;                     // the database key is first
    else have_db = 0;                           // ours, or the same node
  }
  if (have_ov)
  { mv_copy(out, &ovk);
    if (dat)
    { dat->len = ov->vlen;
      bcopy(ov->data + ov->slen, dat->buf, ov->vlen + 1);
    }
  }
  else
  { mv_copy(out, &dbk);
    if (dat)
    { dat->len = ((cstring *) &dd)->len;
      bcopy(((cstring *) &dd)->buf, dat->buf, dat->len);
    }
  }
  return 1;
}

short TPG_Get(u_char *buf, int *handled)        // $GET() of db_var
{ tpw *w;
  int r = cs_lookup(&db_var, &w);

  *handled = 1;
  if (r == 1)
  { bcopy(w->data + w->slen, buf, w->vlen + 1);
    return w->vlen;
  }
  if (r == 0) return -ERRM7;
  if (db_var.volset && is_remote(db_var.volset - 1))
  { mvar m;
    mv_copy(&m, &db_var);
    return db_get(&m, buf);
  }
  *handled = 0;                                 // the database has it
  return 0;
}

// the node itself: -1 undefined, else its length
static short node_value(mvar *v, u_char *buf)
{ tpw *w;
  int r = cs_lookup(v, &w);

  if (r == 1)
  { if (buf) bcopy(w->data + w->slen, buf, w->vlen + 1);
    return w->vlen;
  }
  if (r == 0) return -1;
  { u_char tmp[MAX_STR_LEN + 2];
    short s = db_get(v, buf ? buf : tmp);
    if (s == -ERRM7) return -1;
    return s;
  }
}

short TPG_Data(u_char *buf, cstring *dat)       // $DATA() of db_var
{ mvar v, nk;
  tpcs val;
  short s, r;
  int i = 0;

  mv_copy(&v, &db_var);
  s = node_value(&v, dat ? val.buf : NULL);
  if (s >= 0)
  { i = 1;
    if (dat)
    { dat->len = s;
      bcopy(val.buf, dat->buf, s + 1);
    }
  }
  else if (s < -1) return s;
  r = merged_next(&v, 1, &nk, NULL);
  if (r < 0) return r;
  if (r == 1 && nk.slen > v.slen && !memcmp(nk.key, v.key, v.slen))
    i += 10;
  return itocstring(buf, i);
}

short TPG_Order(u_char *buf, int dir, cstring *dat)
{ mvar v, nk;
  int last_key, i = 0;
  tpcs val;
  short s, r, len;

  mv_copy(&v, &db_var);
  last_key = UTIL_Key_Last(&v);
  buf[0] = '\0';
  if (dir >= 0) v.key[v.slen++] = 255;          // after all the descendants
  r = merged_next(&v, dir >= 0 ? 1 : -1, &nk, (cstring *) &val);
  if (r <= 0) return r;
  if (nk.slen < last_key + 1 || memcmp(nk.key, v.key, last_key))
    return 0;                                   // out of this level
  s = UTIL_Key_Extract(&nk.key[last_key], buf, &i);
  if (s < 0) return s;
  len = s;
  if (dat)
  { if (nk.slen == last_key + i)                // the node itself
    { dat->len = ((cstring *) &val)->len;
      bcopy(((cstring *) &val)->buf, dat->buf, dat->len + 1);
    }
    else if (dir < 0)                           // a descendant: look up node
    { mvar n;
      mv_copy(&n, &nk);
      n.slen = last_key + i;
      s = node_value(&n, dat->buf);
      if (s >= 0) dat->len = s;
    }
  }
  return len;
}

short TPG_Query(mvar *var, u_char *buf, int dir, int flags, cstring *dat)
{ mvar from, nk;
  short r;

  mv_copy(&from, &db_var);
  buf[0] = '\0';
  if (dir < 0 && !from.slen) return 0;
  r = merged_next(&from, dir < 0 ? -1 : 1, &nk, dat);
  if (r <= 0) return r;
  db_var.uci = flags & GLO_NOUCI ? 0 : var->uci;
  db_var.volset = flags & GLO_NOVOL ? 0 : var->volset;
  db_var.name.var_xu = var->name.var_xu;
  db_var.slen = nk.slen;
  bcopy(nk.key, db_var.key, nk.slen);
  if (!(flags & GLO_DOCVT)) return db_var.slen;
  return UTIL_String_Mvar(&db_var, buf, 9999);
}

//-----------------------------------------------------------------------------
// Commit

// Is anybody to send our updates to? (see DB_ReplBegin())
static int repl_configured(void)
{ int i;

  if (partab.daemon && (0 == partab.dgpREPL_SYSID)) return 0;
  for (i = 0; i < MAX_REPLICAS; i++)
  { if (0 == systab->replicas[i].connection[0]) return 0;
    if (systab->replicas[i].enabled && !systab->replicas[i].optional)
      return 1;
  }
  return 0;
}

static short repl_lock(int on)                  // SEM_REPL, as volume 1
{ int saved = volnum;
  short s;

  volnum = 1;
  s = SemOp(SEM_REPL, on ? WRITE : -WRITE);
  volnum = saved;
  return s;
}

static short gate_take(void)                    // wait for the gate
{ u_int me = (u_int) getpid(), g;

  for (;;)
  { g = systab->tpgate;
    if (g == me) return 0;
    if (g == 0)
    { if (__sync_bool_compare_and_swap(&systab->tpgate, 0, me)) return 0;
      continue;
    }
    if (kill((pid_t) g, 0) == -1 && errno == ESRCH)   // its owner died
    { __sync_bool_compare_and_swap(&systab->tpgate, g, 0);
      continue;
    }
    if (partab.jobtab->trap) return -(ERRZ51 + ERRMLAST);
    usleep(TP_GATESLEEP);
  }
}

static void gate_drop(void)
{ if (systab->tpgate == (u_int) getpid()) systab->tpgate = 0;
}

short TPG_Serial(int on)                        // lock out other writers
{ short s;
  if (on && rem_used) return 0;                 // see TPG_Intercept()

  if (!on)
  { if (gate_mine)
    { gate_drop();
      gate_mine = 0;
    }
    if (gate_repl)
    { gate_repl = 0;
      tp_repl_held = 0;
      repl_lock(0);
    }
    return 0;
  }
  if (gate_mine) return 0;
  if (repl_configured())                        // SEM_REPL before the gate
  { s = repl_lock(1);
    if (s < 0) return s;
    gate_repl = 1;
    tp_repl_held = 1;
  }
  s = gate_take();
  if (s < 0)
  { TPG_Serial(0);
    return s;
  }
  gate_mine = 1;
  return 0;
}

// Are the blocks we read of a volume what they were? If there are many, we
// hold the commit gate, so no job can change a block before we are done: they
// can be looked at in batches which fit in the buffer cache, giving up the
// lock in between.
static size_t batch_size(int vol)
{ size_t batch = shm_vols[vol]->num_gbd / 4;    // leave room for others

  if (batch > TP_MAXBATCH) batch = TP_MAXBATCH; // and do not hold the lock long
  return batch ? batch : 1;
}

// Can the read set be checked while holding one lock once? If not, a commit
// which has nothing to write must take the gate too.
static int one_batch(void)
{ size_t k, n = 0;
  int vol = -1;

  for (k = 0; k < rs_cap; k++)
    if (rs[k].block)
    { if (vol >= 0 && rs[k].vol != (u_int) vol) return 0;
      vol = rs[k].vol;
      n++;
    }
  return !n || n <= batch_size(vol);
}

// 0 same, 1 changed, <0 error
static short validate_vol(int vol)
{ size_t i = 0, n = 0, batch, k;
  short s;
  int changed = 0;

  for (k = 0; k < rs_cap; k++)
    if (rs[k].block && rs[k].vol == (u_int) vol) n++;
  if (!n) return 0;
  volnum = vol + 1;
  batch = batch_size(vol);
  while (n && !changed)
  { size_t todo = n < batch ? n : batch;

    curr_lock = 0;
    writing = 0;
    Get_GBDsEx(todo + 2 * MAXTREEDEPTH, 0);     // returns with WRITE lock
    for (; todo && !changed; i++)
    { DB_Block *b;
      if (!rs[i].block || rs[i].vol != (u_int) vol) continue;
      todo--;
      n--;
      level = 0;
      s = Get_block_raw(rs[i].block);
      if (s < 0)
      { level = -1;
        SemOp(SEM_GLOBAL, -curr_lock);
        return s;
      }
      b = SHM_GET(blk[0]->mem_ref);
      if ((((u_int64) b->blkver_hi << 32) | b->blkver_lo) != rs[i].ver)
        changed = 1;
    }
    level = -1;
    SemOp(SEM_GLOBAL, -curr_lock);
  }
  return changed;
}

static short validate(void)
{ int vol;
  short s;

  if (rs_conflict == 2) return -(ERRZ100 + ERRMLAST);
  if (rs_conflict) return 1;
  for (vol = 0; vol < MAX_VOL; vol++)
  { if (!SHM_GET(shm_vols[vol]->vollab_ref)) continue;
    s = validate_vol(vol);
    if (s) return s;
  }
  return 0;
}

static short apply(void)
{ int i;
  short s = 0;
  mvar m;
  tpcs c;

  tp_bypass++;
  for (i = 0; i < ntb + ncs && s >= 0; i++)
  { tpw *w = i < ntb ? tb[i] : cs[i - ntb];
    if (is_remote(w->vol - 1)) continue;        // see commit_systems()
    bzero(&m, sizeof(m));
    m.name = w->name;
    m.volset = w->vol;
    m.uci = w->uci;
    m.slen = w->slen;
    memcpy(m.key, w->data, w->slen);
    UTIL_Key_Subs((char *) m.key, m.slen, &m.nsubs, m.subspos);
    if (i < ntb)
      s = DB_KillEx(&m, w->what);
    else
    { c.len = w->vlen;
      memcpy(c.buf, w->data + w->slen, w->vlen + 1);
      s = DB_SetEx(&m, (cstring *) &c, 0);
    }
  }
  tp_bypass--;
  return s < 0 ? s : 0;
}

// Validate the local reads and, if asked, apply the local changes.
// 0 done, 1 changed, <0 error
static short commit_local(int writes)
{ short s;
  int serial = gate_mine;

  if (!writes)                                  // nothing to write
  { int gate = !serial && !one_batch();
    if (gate)
    { s = gate_take();                          // no SEM_REPL: no updates
      if (s < 0) return s;
      gate_mine = 1;
    }
    s = validate();
    if (gate) TPG_Serial(0);
    return s;
  }
  if (!serial)
  { if (repl_configured())
    { s = repl_lock(1);
      if (s < 0) return s;
      gate_repl = 1;
      tp_repl_held = 1;
    }
    s = gate_take();
    if (s < 0) { TPG_Serial(0); return s; }
    gate_mine = 1;
  }
  s = validate();
  if (s == 0) s = apply();
  if (!serial) TPG_Serial(0);
  return s;
}

#ifdef MV1_DGP
//-----------------------------------------------------------------------------
// Commit of a transaction which used remote volumes

static void put32(u_char **p, u_int v)
{ v = htonl(v);
  memcpy(*p, &v, sizeof(v));
  *p += sizeof(v);
}

static void put(u_char **p, const void *buf, int len)
{ memcpy(*p, buf, len);
  *p += len;
}

static int local_writes(void)
{ int i;

  for (i = 0; i < ntb; i++) if (!is_remote(tb[i]->vol - 1)) return 1;
  for (i = 0; i < ncs; i++) if (!is_remote(cs[i]->vol - 1)) return 1;
  return 0;
}

typedef struct                                  // a system taking part
{ int sysid, local;
  int vol;                                      // one of its VOLs
  int writes;
  u_char *msg;                                  // DGP_TXCM
  int len;
} tp_sys;

// Read a node of a remote volume for the transaction
static short remote_read(const mvar *m, int op, mvar *out, u_char *val,
                         int *found)
{ int vol = m->volset - 1;
  u_char buf[2 + 2 * sizeof(var_u) + 1 + 256], *p = buf;
  DGPRequest req;
  DGPReply rep;
  label_block *lab = SHM_GET(shm_vols[vol]->vollab_ref);
  short s, len = 0;

  {                                     // the remote block cache
    s = RB_TxRead(vol, (mvar *) m, op == TP_GET ? 0 : op == TP_NEXT ? 1 : -1,
                  out, val, found);
    if (s != RB_PASS)
    { if (s < 0) return s;
      len = s;
      goto Record;
    }
  }
  *p++ = op;
  *p++ = m->uci;
  put(&p, &lab->volnam, sizeof(var_u));
  put(&p, &m->name, sizeof(var_u));
  *p++ = m->slen;
  put(&p, m->key, m->slen);
  DGP_MkRequest(&req, DGP_TXRD, 0, NULL, p - buf, buf);
  s = DGP_Dialog(vol, &req, &rep);
  if (s < 0) return s;
  *found = rep.data.buf[0];
  if (*found)
  { if (op != TP_GET)
    { mv_copy(out, (mvar *) m);
      out->slen = rep.data.buf[1];
      memcpy(out->key, &rep.data.buf[2], out->slen);
      out->key[out->slen] = '\0';
      UTIL_Key_Subs((char *) out->key, out->slen, &out->nsubs, out->subspos);
    }
    len = DGP_GetValue(&rep, val);
    val[len] = '\0';
  }
Record:
  s = rr_add(m, op, hash_result(*found, op == TP_GET ? NULL : out, val, len));
  return s < 0 ? s : len;
}

static int sys_of(int vol)                      // SYSID of a VOL
{ return is_remote(vol) ? shm_vols[vol]->remote_sysid : systab->dgpID;
}

// does the entry of a VOL belong to the system?
static int of_sys(const tp_sys *g, int vol)
{ return is_remote(vol) && sys_of(vol) == g->sysid;
}

// Put the reads and changes for a remote system in one message
static short build_msg(tp_sys *g)
{ u_char names[MAX_VOL], *p;
  int map[MAX_VOL];
  int i, nvol = 0, nr = 0, nw = 0;
  size_t size = sizeof(DGPHeader) + 3 * sizeof(u_int) + 1;

  for (i = 0; i < MAX_VOL; i++) map[i] = -1;
#define USE(v) if (map[v] < 0) { map[v] = nvol; names[nvol++] = v; \
                                 size += sizeof(var_u); }
  for (i = 0; i < nrr; i++)
    if (of_sys(g, rr[i]->vol))
    { USE(rr[i]->vol);
      nr++;
      size += 4 + sizeof(u_int64) + sizeof(var_u) + rr[i]->slen;
    }
  for (i = 0; i < ntb + ncs; i++)
  { tpw *w = i < ntb ? tb[i] : cs[i - ntb];
    if (!of_sys(g, w->vol - 1)) continue;
    USE(w->vol - 1);
    nw++;
    size += 4 + sizeof(var_u) + w->slen + 2 + w->vlen;
  }
#undef USE
  if (size > DGP_TXMAX) return -(ERRZ100 + ERRMLAST);
  g->msg = p = malloc(size);
  if (!p) return -(ERRZ56 + ERRMLAST);
  g->len = size;
  g->writes = nw;
  { DGPHeader h;
    bzero(&h, sizeof(h));
    h.code = DGP_TXCM;
    h.version = DGP_VERSION;
    h.remjob = htonl(systab->dgpID * MAX_JOB + MV1_PID);
    h.hdrlen = sizeof(DGPHeader);
    put(&p, &h, sizeof(h));
  }
  put32(&p, size);
  put32(&p, nr);
  put32(&p, nw);
  *p++ = nvol;
  for (i = 0; i < nvol; i++)
  { label_block *lab = SHM_GET(shm_vols[names[i]]->vollab_ref);
    put(&p, &lab->volnam, sizeof(var_u));
  }
  for (i = 0; i < nrr; i++)
  { rr_ent *e = rr[i];
    u_int64 h;
    if (!of_sys(g, e->vol)) continue;
    h = htonll(e->hash);
    *p++ = e->op;
    *p++ = map[e->vol];
    *p++ = e->uci;
    *p++ = e->slen;
    put(&p, &h, sizeof(h));
    put(&p, &e->name, sizeof(var_u));
    put(&p, e->key, e->slen);
  }
  for (i = 0; i < ntb + ncs; i++)               // the KILLs first, as apply()
  { tpw *w = i < ntb ? tb[i] : cs[i - ntb];
    u_short vlen;
    if (!of_sys(g, w->vol - 1)) continue;
    *p++ = i < ntb ? w->what : 0;               // 0: a SET
    *p++ = map[w->vol - 1];
    *p++ = w->uci;
    *p++ = w->slen;
    put(&p, &w->name, sizeof(var_u));
    put(&p, w->data, w->slen);
    vlen = htons(w->vlen);
    put(&p, &vlen, sizeof(vlen));
    put(&p, w->data + w->slen, w->vlen);
  }
  return 0;
}

// The shared remote cache: after a conflict forget what we have read from the
// system, after a commit (possible or certain) what we have changed there
static void forget(const tp_sys *g, int changed)
{ int i;

  if (changed)
  { for (i = 0; i < nrr; i++)
      if (of_sys(g, rr[i]->vol))
        RB_Drop(rr[i]->vol, rr[i]->uci, &rr[i]->name, rr[i]->key,
                rr[i]->slen, 0);
    return;
  }
  for (i = 0; i < ntb + ncs; i++)
  { tpw *w = i < ntb ? tb[i] : cs[i - ntb];
    if (of_sys(g, w->vol - 1))
      RB_Drop(w->vol - 1, w->uci, &w->name, w->data, w->slen, i < ntb);
  }
}

// Commit (or only validate) on one system. 0 done, 1 changed, <0 error. Z105:
// it is not known whether (all of) the changes were made.
static short commit_remote(tp_sys *g, int validate_only)
{ DGPReply rep;
  time_t start = MTIME(0);
  int limit = systab->dgpRCVTO > 0 ? systab->dgpRCVTO : DGP_DEF_RECVTO;
  short s;

  ((DGPHeader *) g->msg)->msgflag = validate_only ? DGP_F_VALIDATE : 0;
  for (;;)
  { s = DGP_TxDialog(g->vol, g->msg, g->len, &rep);
    if (s < 0) return s;
    if (s > 0)
      return validate_only || !g->writes ? -(ERRZ87 + ERRMLAST)
                                         : -(ERRZ105 + ERRMLAST);
    if (rep.header.version != DGP_VERSION) return -(ERRZ97 + ERRMLAST);
    if (rep.header.code == DGP_SER)             // nothing was done
    { if (rep.data.len == -(ERRZ85 + ERRMLAST)) return 1; // restarting
      return rep.data.len;
    }
    if (rep.data.len < 0) return -(ERRZ105 + ERRMLAST); // failed half way
    if (rep.data.len != DGP_TX_BUSY) return rep.data.len;
    if (MTIME(0) - start > limit) return 1;
    usleep(TP_GATESLEEP);
  }
}

static short commit_one(tp_sys *g, int validate_only)
{ short s;

  if (g->local) return commit_local(!validate_only && g->writes);
  s = commit_remote(g, validate_only);
  if (s == DGP_TX_CHANGED)
    forget(g, 1);
  else if (!validate_only && (s == 0 || s == -(ERRZ105 + ERRMLAST)))
    forget(g, 0);
  return s;
}

static short commit_systems(void)
{ tp_sys g[MAX_VOL + 1];
  int ng = 0, i, j, vol, done = 0, writes = 0;
  char list[256] = "";
  short s = 0;

  if (rs_conflict == 2) return -(ERRZ100 + ERRMLAST);
  if (rs_conflict) return 1;
  bzero(g, sizeof(g));
  if (rs_n || local_writes())                   // the local system
  { g[0].sysid = systab->dgpID;
    g[0].local = 1;
    g[0].writes = local_writes();
    ng = 1;
  }
  for (vol = 0; vol < MAX_VOL; vol++)
  { int used = 0;
    if (!SHM_GET(shm_vols[vol]->vollab_ref) || !is_remote(vol)) continue;
    for (i = 0; i < nrr && !used; i++) used = rr[i]->vol == vol;
    for (i = 0; i < ntb && !used; i++) used = tb[i]->vol == vol + 1;
    for (i = 0; i < ncs && !used; i++) used = cs[i]->vol == vol + 1;
    if (!used) continue;
    for (i = 0; i < ng; i++)                    // keep them in SYSID order
      if (!g[i].local && g[i].sysid == sys_of(vol)) break;
    if (i < ng) continue;
    for (i = 0; i < ng && g[i].sysid <= sys_of(vol); i++);
    memmove(&g[i + 1], &g[i], (ng - i) * sizeof(tp_sys));
    bzero(&g[i], sizeof(tp_sys));
    g[i].sysid = sys_of(vol);
    g[i].vol = vol;
    ng++;
  }
  for (i = 0; i < ng && s >= 0; i++)            // all messages before any is
    if (!g[i].local) s = build_msg(&g[i]);      //   sent: they may be too big
  for (i = 0; i < ng; i++) writes += g[i].writes != 0;
  if (ng > 1)                                   // are all of them still good?
    for (i = 0; i < ng && s == 0; i++) s = commit_one(&g[i], 1);
  for (i = 0; i < ng && s == 0; i++)
  { if (ng > 1 && !g[i].writes) continue;       // validated above
    s = commit_one(&g[i], 0);
    if (s == 0 && g[i].writes)
    { done++;
      j = strlen(list);
      snprintf(list + j, sizeof(list) - j, " %d", g[i].sysid);
    }
    else if (s != 0 && done)                    // no way back
    { fprintf(stderr, "TCOMMIT: system %d failed (%s), %d of %d committed,"
              " SYSID:%s\r\n", g[i].sysid,
              s > 0 ? "data changed" : s == -(ERRZ105 + ERRMLAST)
                    ? "outcome unknown" : "error", done, writes, list);
      s = -(ERRZ104 + ERRMLAST);
    }
  }
  for (i = 0; i < ng; i++) free(g[i].msg);
  return s;
}

//-----------------------------------------------------------------------------
// Server side, in the network daemon

static u_int get32(const u_char **p)
{ u_int v;

  memcpy(&v, *p, sizeof(v));
  *p += sizeof(v);
  return ntohl(v);
}

// VOL number (1 based) of a local volume given by name
static int server_vol(const u_char *name)
{ int i;

  for (i = 0; i < MAX_VOL; i++)
  { label_block *lab = SHM_GET(shm_vols[i]->vollab_ref);
    if (lab && !is_remote(i) && !memcmp(&lab->volnam, name, sizeof(var_u)))
      return i + 1;
  }
  return 0;
}

static void server_mvar(mvar *m, int vol, int uci, const u_char *name,
                        const u_char *key, int slen)
{ bzero(m, sizeof(mvar));
  memcpy(&m->name, name, sizeof(var_u));
  m->volset = vol;
  m->uci = uci;
  m->slen = slen;
  memcpy(m->key, key, slen);
  UTIL_Key_Subs((char *) m->key, m->slen, &m->nsubs, m->subspos);
}

// do a read: <0 error, else the length of val
static short server_read(mvar *m, int op, mvar *out, cstring *val, int *found)
{ short s;

  if (op == TP_GET)
  { s = db_get(m, val->buf);
    if (s == -ERRM7) { *found = 0; return 0; }
    if (s < 0) return s;
    *found = 1;
    val->len = s;
    return s;
  }
  s = db_next(m, op == TP_PREV ? -1 : 1, out, val, found);
  if (s < 0) return s;
  return *found ? val->len : 0;
}

short TPG_ServerRead(DGPRequest *req, DGPReply *rep)
{ const u_char *p = req->data.buf;
  u_char hdr[2 + 256];
  mvar m, out;
  tpcs val;
  int op, uci, vol, slen, found, n = 1;
  short s;

  op = *p++;
  uci = *p++;
  vol = server_vol(p);
  p += sizeof(var_u);
  slen = p[sizeof(var_u)];
  if (!vol || uci < 1 || uci > UCIS || op > TP_PREV) return -ERRM26;
  server_mvar(&m, vol, uci, p, p + sizeof(var_u) + 1, slen);
  s = server_read(&m, op, &out, (cstring *) &val, &found);
  if (s < 0) return s;
  hdr[0] = found;
  if (found && op != TP_GET)
  { hdr[1] = out.slen;
    memcpy(hdr + 2, out.key, out.slen);
    n = 2 + out.slen;
  }
  DGP_MkValue(rep, n, hdr);
  if (found) DGP_AppendValue(rep, val.len, val.buf);
  return 0;
}

typedef struct { int kind, vol, uci, slen, vlen; const u_char *name, *key, *val;
                 u_int64 hash; } tp_rec;

// Take one read or write record apart. Returns 0 if the message is too short.
static int next_rec(const u_char **p, const u_char *end, const int *vols,
                    int nvol, int is_read, tp_rec *r)
{ u_short vlen;

  if (end - *p < 4) return 0;
  r->kind = (*p)[0];
  if ((*p)[1] >= nvol) return 0;
  r->vol = vols[(*p)[1]];
  r->uci = (*p)[2];
  r->slen = (*p)[3];
  *p += 4;
  if (end - *p < (int) ((is_read ? sizeof(u_int64) : 0) + sizeof(var_u) +
                        r->slen)) return 0;
  if (is_read)
  { memcpy(&r->hash, *p, sizeof(u_int64));
    r->hash = ntohll(r->hash);
    *p += sizeof(u_int64);
  }
  r->name = *p;
  r->key = *p + sizeof(var_u);
  *p = r->key + r->slen;
  if (!is_read)
  { if (end - *p < 2) return 0;
    memcpy(&vlen, *p, sizeof(vlen));
    r->vlen = ntohs(vlen);
    r->val = *p + 2;
    if (r->vlen > MAX_STR_LEN || end - r->val < r->vlen) return 0;
    *p = r->val + r->vlen;
  }
  return r->uci >= 1 && r->uci <= UCIS;
}

// the commit gate, without waiting
static int gate_try(void)
{ u_int me = (u_int) getpid();
  u_int owner = systab->tpgate;

  if (owner && owner != me && kill(owner, 0) && errno == ESRCH)
    (void) __sync_bool_compare_and_swap(&systab->tpgate, owner, 0);
  if (!__sync_bool_compare_and_swap(&systab->tpgate, 0, me)) return 0;
  gate_mine = 1;
  return 1;
}

// returns DGP_TX_*, or <0 and *applied set if some changes may have been made
static short server_commit(const u_char *msg, int len, int validate_only,
                           int *applied)
{ const u_char *p = msg + sizeof(DGPHeader), *end = msg + len, *writes;
  int vols[MAX_VOL];
  u_int nr, nw, i;
  int nvol, found;
  mvar m, out;
  tpcs val;
  tp_rec r;
  short s = 0;

  if (end - p < (int) (3 * sizeof(u_int) + 1) || get32(&p) != (u_int) len)
    return -(ERRZ81 + ERRMLAST);
  nr = get32(&p);
  nw = get32(&p);
  nvol = *p++;
  if (nvol > MAX_VOL || end - p < nvol * (int) sizeof(var_u))
    return -(ERRZ81 + ERRMLAST);
  for (i = 0; i < (u_int) nvol; i++, p += sizeof(var_u))
  { vols[i] = server_vol(p);
    if (!vols[i]) return -ERRM26;
  }
  if (!gate_try()) return DGP_TX_BUSY;

  for (i = 0; i < nr && s == 0; i++)
  { if (!next_rec(&p, end, vols, nvol, 1, &r) || r.kind > TP_PREV)
    { s = -(ERRZ81 + ERRMLAST);
      break;
    }
    server_mvar(&m, r.vol, r.uci, r.name, r.key, r.slen);
    s = server_read(&m, r.kind, &out, (cstring *) &val, &found);
    if (s < 0) break;
    s = hash_result(found, r.kind == TP_GET ? NULL : &out, val.buf,
                    found ? val.len : 0) != r.hash ? DGP_TX_CHANGED : 0;
  }

  writes = p;                                   // check all before any change
  for (i = 0; i < nw && s == 0; i++)
  { if (!next_rec(&p, end, vols, nvol, 0, &r) || r.kind > KILL_ALL)
      s = -(ERRZ81 + ERRMLAST);
    else if (shm_vols[r.vol - 1]->flags & VOL_RDONLY)
      s = -(ERRZ93 + ERRMLAST);
  }

  p = writes;
  for (i = 0; i < nw && s == 0 && !validate_only; i++)
  { (void) next_rec(&p, end, vols, nvol, 0, &r);
    server_mvar(&m, r.vol, r.uci, r.name, r.key, r.slen);
    *applied = 1;
    if (r.kind)
      s = DB_KillEx(&m, r.kind);
    else
    { val.len = r.vlen;
      memcpy(val.buf, r.val, r.vlen);
      val.buf[r.vlen] = '\0';
      s = DB_SetEx(&m, (cstring *) &val, 0);
    }
    if (s > 0) s = 0;
  }
  TPG_Serial(0);                                // give up the gate
  return s;
}

void TPG_ServerCommit(u_char *msg, int len, DGPReply *rep)
{ int applied = 0;
  short s = server_commit(msg, len,
                          ((DGPHeader *) msg)->msgflag & DGP_F_VALIDATE,
                          &applied);

  if (s < 0 && !applied)
  { TPG_Serial(0);
    DGP_MkError(rep, s);                        // nothing was done
  }
  else
    DGP_MkStatus(rep, s);
}
#endif                                          // MV1_DGP

short TPG_Commit(void)                          // 0 done, 1 changed, <0 error
{ short s;
  int i, remote = nrr != 0;

  for (i = 0; i < ntb && !remote; i++) remote = is_remote(tb[i]->vol - 1);
  for (i = 0; i < ncs && !remote; i++) remote = is_remote(cs[i]->vol - 1);
  rs_on = 0;                                    // our own reads do not count
#ifdef MV1_DGP
  if (remote)
  { TPG_Serial(0);                              // never wait holding the gate
    s = commit_systems();
  }
  else
#endif
    s = commit_local(ncs || ntb);
  if (s == 0) TPG_Reset();
  else if (s > 0) rs_on = 1;                    // will be restarted
  return s;
}
