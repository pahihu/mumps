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
// Not supported inside a transaction: remote volumes, routine translations.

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
#ifdef MV1_DGP
#include "dgp.h"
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

//-----------------------------------------------------------------------------
// Reads

void TPG_Begin(void)
{ rs_on = 1;
  rs_conflict = 0;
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
  if (shm_vols[volnum - 1]->local_name[0]) return -1; // remote
  return 1;
}

static void mv_copy(mvar *to, const mvar *from)
{ bcopy(from, to, MVAR_SIZE + from->slen);
}

static short db_get(mvar *key, u_char *buf)     // from the database
{ short s;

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

short TPG_Commit(void)                          // 0 done, 1 changed, <0 error
{ short s, r;
  int serial = gate_mine;
  int writes = ncs || ntb;

  rs_on = 0;                                    // our own reads do not count
  if (!writes)                                  // nothing to write
  { int gate = !serial && !one_batch();
    if (gate)
    { s = gate_take();                          // no SEM_REPL: no updates
      if (s < 0) return s;
      gate_mine = 1;
    }
    s = validate();
    if (gate) TPG_Serial(0);
    if (s == 0) TPG_Reset();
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
  if (s == 0) TPG_Reset();
  else if (s > 0) rs_on = 1;                    // will be restarted
  r = s;
  return r;
}
