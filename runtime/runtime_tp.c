// File: mumps/runtime/runtime_tp.c
//
// Transaction processing, the job private part.
//
// TSTART takes a snapshot of the control state of the interpreter (frame,
// stacks, program counter). TRESTART, and a commit which failed validation,
// unwind the frames above the TSTART frame and load the snapshot again, so
// the code after TSTART runs from the start.
//
// Local variables are not copied. Every first change of a local after TSTART
// (SET, KILL, ZKILL ...) puts the old value (or "did not exist") into an undo
// log, which is played backwards on a restart or TROLLBACK. Data created after
// TSTART is not logged (it is dropped as a whole), nor are NEWs: these are
// unwound with the frames.
//
// The changes and the reads of globals are in database/db_tp.c.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>
#include <sys/types.h>
#include "mumps.h"
#include "proto.h"
#include "error.h"
#include "compile.h"
#include "symbol.h"
#include "database.h"
#include "tp.h"

int tp_level = 0;                               // $TLEVEL
int tp_restarts = 0;                            // $TRESTART
u_int tp_epoch = 1;                             // stamps new local data
int tp_nolog = 0;                               // undoing: do not log

static int tp_fails = 0;                        // failed commits
static int tp_serial = 0;                       // other writers locked out
static int tp_logbad = 0;                       // undo log lost an entry

static struct                                   // state at the outermost TSTART
{ int cur_do;                                   // the TSTART frame
  u_char *pc;                                   // after the TSTART command
  long asp, ssp, savasp, savssp, isp;
  int infor;
  u_char test;                                  // $TEST
  u_char *newtab;                               // NEW chain of the frame
  do_frame frame;                               // copy of the frame
} snap;

//-----------------------------------------------------------------------------
// NEW tables made after TSTART: variables NEWed since then are not logged

static short tp_newcnt[ST_MAX];                 // NEWs per symtab slot
static ST_newtab **tp_tabs = NULL;              // tables counted above
static int tp_ntabs = 0, tp_captabs = 0;

void TP_NoteNew(void *tab)
{ ST_newtab *t = (ST_newtab *) tab;
  int i;

  if (!tp_level) return;
  if (tp_ntabs == tp_captabs)
  { int n = tp_captabs ? 2 * tp_captabs : 16;
    ST_newtab **p = mv1realloc(tp_tabs, n * sizeof(*p));
    if (!p) return;                             // not counted, so logged
    tp_tabs = p;
    tp_captabs = n;
  }
  tp_tabs[tp_ntabs++] = t;
  for (i = 0; i < t->count_new; i++)
    tp_newcnt[t->locdata[i].stindex]++;
}

void TP_NoteRestore(void *tab)
{ ST_newtab *t = (ST_newtab *) tab;
  int i, j;

  for (j = 0; j < tp_ntabs; j++)
    if (tp_tabs[j] == t) break;
  if (j == tp_ntabs) return;                    // from before TSTART
  tp_tabs[j] = tp_tabs[--tp_ntabs];
  for (i = 0; i < t->count_new; i++)
    if (tp_newcnt[t->locdata[i].stindex] > 0)
      tp_newcnt[t->locdata[i].stindex]--;
}

int TP_NewCount(int stindex)
{ return tp_newcnt[stindex];
}

static void tp_forget_new(void)                 // end of a transaction
{ bzero(tp_newcnt, sizeof(tp_newcnt));
  tp_ntabs = 0;
}

//-----------------------------------------------------------------------------
// The undo log of local variables. Entries are in an arena, an index of
// offsets lets us walk backwards, a hash of (name, key) keeps the first entry
// only: that one has the value from before TSTART.

typedef struct
{ u_int size;                                   // entry size, rounded to 8
  int vlen;                                     // old value length
  u_char kind, hasold, klen, pad;
  var_u name;
  u_char data[];                                // key, then the value
} tp_ent;

static u_char *lg_buf = NULL;                   // the arena
static size_t lg_len = 0, lg_cap = 0;
static size_t *lg_idx = NULL;                   // entry offsets
static int lg_n = 0, lg_icap = 0;
static size_t *lg_hash = NULL;                  // offset + 1, open addressing
static size_t lg_hcap = 0, lg_hn = 0;

static u_int64 lg_hashkey(const var_u *name, const u_char *key, int klen)
{ u_int64 h = 1469598103934665603ULL;
  int i;

  for (i = 0; i < MAX_NAME_BYTES; i++)
  { if (!name->var_cu[i]) break;
    h = (h ^ name->var_cu[i]) * 1099511628211ULL;
  }
  h = (h ^ 0xff) * 1099511628211ULL;
  for (i = 0; i < klen; i++) h = (h ^ key[i]) * 1099511628211ULL;
  return h;
}

static int lg_same(const tp_ent *e, const var_u *name, const u_char *key,
                   int klen)
{ return e->klen == klen && !memcmp(&e->name, name, sizeof(var_u)) &&
         !memcmp(e->data, key, klen);
}

static int lg_grow_hash(void)
{ size_t ncap = lg_hcap ? 2 * lg_hcap : 1024, i;
  size_t *nh = calloc(ncap, sizeof(size_t));

  if (!nh) return -1;
  for (i = 0; i < lg_hcap; i++)
  { if (lg_hash[i])
    { tp_ent *e = (tp_ent *) (lg_buf + lg_hash[i] - 1);
      size_t k = lg_hashkey(&e->name, e->data, e->klen) & (ncap - 1);
      while (nh[k]) k = (k + 1) & (ncap - 1);
      nh[k] = lg_hash[i];
    }
  }
  free(lg_hash);
  lg_hash = nh;
  lg_hcap = ncap;
  return 0;
}

static void lg_free(void)
{ free(lg_buf); lg_buf = NULL; lg_len = lg_cap = 0;
  free(lg_idx); lg_idx = NULL; lg_n = lg_icap = 0;
  free(lg_hash); lg_hash = NULL; lg_hcap = lg_hn = 0;
  tp_logbad = 0;
}

short TP_LocLog(const var_u *name, const u_char *key, int klen, int kind,
                int hasold, const u_char *val, int vlen)
{ tp_ent *e;
  size_t size, k = 0;

  if (!tp_level || tp_nolog) return 0;
  if (kind == TP_LOC_VALUE)                     // keep the first one only
  { if (lg_hcap)
    { k = lg_hashkey(name, key, klen) & (lg_hcap - 1);
      while (lg_hash[k])
      { if (lg_same((tp_ent *) (lg_buf + lg_hash[k] - 1), name, key, klen))
          return 0;
        k = (k + 1) & (lg_hcap - 1);
      }
    }
  }
  size = (sizeof(tp_ent) + klen + (hasold ? vlen : 0) + 7) & ~(size_t) 7;
  if (lg_len + size > lg_cap)
  { size_t ncap = lg_cap ? 2 * lg_cap : 65536;
    u_char *nb;
    while (ncap < lg_len + size) ncap *= 2;
    nb = realloc(lg_buf, ncap);
    if (!nb) goto nomem;
    lg_buf = nb;
    lg_cap = ncap;
  }
  if (lg_n == lg_icap)
  { int ni = lg_icap ? 2 * lg_icap : 256;
    size_t *np = realloc(lg_idx, ni * sizeof(size_t));
    if (!np) goto nomem;
    lg_idx = np;
    lg_icap = ni;
  }
  if (kind == TP_LOC_VALUE && (2 * (lg_hn + 1) > lg_hcap))
  { if (lg_grow_hash() < 0) goto nomem;
    k = lg_hashkey(name, key, klen) & (lg_hcap - 1);
    while (lg_hash[k]) k = (k + 1) & (lg_hcap - 1);
  }
  e = (tp_ent *) (lg_buf + lg_len);
  e->size = size;
  e->vlen = hasold ? vlen : 0;
  e->kind = kind;
  e->hasold = hasold;
  e->klen = klen;
  e->pad = 0;
  e->name = *name;
  if (klen) memcpy(e->data, key, klen);
  if (hasold && vlen) memcpy(e->data + klen, val, vlen);
  lg_idx[lg_n++] = lg_len;
  if (kind == TP_LOC_VALUE)
  { lg_hash[k] = lg_len + 1;
    lg_hn++;
  }
  lg_len += size;
  return 0;
nomem:
  tp_logbad = 1;                                // cannot be undone any more
  return -(ERRZ56 + ERRMLAST);
}

static void lg_undo(void)                       // play the log backwards
{ int i;

  tp_nolog++;
  for (i = lg_n - 1; i >= 0; i--)
  { tp_ent *e = (tp_ent *) (lg_buf + lg_idx[i]);
    ST_TpApply(e->kind, &e->name, e->data, e->klen, e->hasold,
               e->data + e->klen, e->vlen);
  }
  tp_nolog--;
  lg_free();
}

//-----------------------------------------------------------------------------
// Control flow

static void tp_cut_new(do_frame *f, u_char *stop)       // undo NEWs of a frame
{ ST_newtab *t = (ST_newtab *) f->newtab, *p;

  if ((u_char *) t == stop) return;
  for (p = t; p && (u_char *) p->fwd_link != stop; p = p->fwd_link);
  if (!p) return;                               // cannot happen
  p->fwd_link = NULL;
  ST_Restore(t);                                // cur_do is this frame
  f->newtab = stop;
}

static void tp_pop_frames(void)                 // above the TSTART frame
{ jobtab_t *j = partab.jobtab;

  while (j->cur_do > snap.cur_do)
  { do_frame *f = &j->dostk[j->cur_do];
    if (f->newtab != NULL) ST_Restore((ST_newtab *) f->newtab);
    if (f->flags & DO_FLAG_ATT)
    { if (f->symbol != NULL)
        ST_SymDet(((rbd *) SHM_GET(f->routine_ref))->num_vars, f->symbol);
      Routine_Detach((rbd *) SHM_GET(f->routine_ref));
    }
    j->cur_do--;
  }
}

int TP_AtStartFrame(void)
{ return tp_level && partab.jobtab->cur_do == snap.cur_do;
}

short TP_Start(long asp, long ssp, long savasp, long savssp, int infor,
               u_char *pc)
{ jobtab_t *j = partab.jobtab;
  short s;

  if (tp_level)                                 // nested: only counted
  { tp_level++;
    return 0;
  }
  s = DGP_Barrier();                            // remote updates first
  if (s < 0) return s;
  snap.cur_do = j->cur_do;
  snap.pc = pc;
  snap.asp = asp; snap.ssp = ssp;
  snap.savasp = savasp; snap.savssp = savssp;
  snap.isp = isp;
  snap.infor = infor;
  snap.test = j->test;
  snap.frame = j->dostk[j->cur_do];
  snap.newtab = j->dostk[j->cur_do].newtab;
  tp_level = 1;
  tp_restarts = 0;
  tp_fails = 0;
  tp_epoch++;
  lg_free();
  tp_forget_new();
  TPG_Begin();
  return 0;
}

static void tp_finish(void)                     // end of the transaction
{ if (tp_serial)
  { TPG_Serial(0);
    tp_serial = 0;
  }
  TPG_Reset();
  lg_free();
  tp_forget_new();
  tp_level = 0;
  tp_restarts = 0;
  tp_fails = 0;
}

void TP_Rollback(void)
{ if (!tp_level) return;
  lg_undo();                                    // frames are all still there
  tp_finish();
}

void TP_Abort(void)                             // job exit
{ TPG_Serial(0);                                // releases the gate if ours
  TPG_Reset();
  lg_free();
  tp_forget_new();
  tp_serial = 0;
  tp_level = 0;
  tp_restarts = 0;
  tp_fails = 0;
}

void TP_Forget(void)                            // a JOB child: not ours
{ TPG_Forget();
  lg_free();
  tp_forget_new();
  tp_serial = 0;
  tp_level = 0;
  tp_restarts = 0;
  tp_fails = 0;
}

short TP_Commit(void)
{ short s;

  if (!tp_level) return -(ERRZ98 + ERRMLAST);
  if (tp_level > 1)                             // inner level: nothing to do
  { tp_level--;
    return 0;
  }
  if (tp_logbad)                                // cannot undo: not safe
  { TP_Rollback();
    return -(ERRZ100 + ERRMLAST);
  }
  s = TPG_Commit();
  if (s == 0)
  { tp_finish();
    return 0;
  }
  if (s > 0)                                    // somebody changed our data
  { tp_fails++;
    return 1;
  }
  TP_Rollback();
  return s;
}

short TP_Restart(int conflict, long *asp, long *ssp, long *savasp,
                 long *savssp, int *infor, u_char **pc)
{ jobtab_t *j = partab.jobtab;
  short s;

  if (!tp_level) return -(ERRZ98 + ERRMLAST);
  if (tp_restarts >= TP_MAXRESTARTS || tp_logbad)
  { TP_Rollback();
    return tp_logbad ? -(ERRZ100 + ERRMLAST) : -(ERRZ99 + ERRMLAST);
  }
  tp_pop_frames();                              // cur_do is the TSTART frame
  tp_cut_new(&j->dostk[snap.cur_do], snap.newtab);
  lg_undo();
  TPG_Reset();
  j->dostk[snap.cur_do] = snap.frame;
  j->cur_do = snap.cur_do;
  j->test = snap.test;
  j->error_frame = 0;                           // an error trap is gone
  j->etrap_at = 0;
  j->attention = 0;
  j->async_error = 0;
  *asp = snap.asp; *ssp = snap.ssp;
  *savasp = snap.savasp; *savssp = snap.savssp;
  isp = snap.isp;
  *infor = snap.infor;
  *pc = snap.pc;
  tp_level = 1;                                 // all levels are gone
  tp_restarts++;
  tp_epoch++;
  tp_forget_new();
  if (conflict && tp_fails >= TP_MAXFAILS && !tp_serial)
  { s = TPG_Serial(1);                          // lock out other writers
    if (s < 0)
    { tp_finish();
      return s;
    }
    tp_serial = 1;
  }
  else if (conflict)                            // a short random delay
    usleep(1000 * (1 + (rand() % (1 << (tp_fails < 5 ? tp_fails : 5)))));
  TPG_Begin();
  return 0;
}
