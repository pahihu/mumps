// File: mumps/symbol/symbol_util.c
//
// module symbol - Symbol Table Utilities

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


#include <stdio.h>                              // always include
#include <stdlib.h>                             // these two
#include <sys/types.h>                          // for u_char def
#include <string.h>				// for string ops
#include <strings.h>
#include "mumps.h"                              // standard includes
#include "symbol.h"				// our definitions
#include "error.h"                              // errors
#include "init.h"				// init prototypes
#include "proto.h"				// standard prototypes
#include "compile.h"				// for routine buffer stuff
#include "tp.h"				// transactions

short st_hash[ST_HASH+1];                       // allocate hashing table
symtab_struct symtab[ST_MAX+1];                 // and symbol table

//****************************************************************************
//**  Function: ST_Storage - Return the number of free slots in symtab[]   ***
short ST_Storage(void)
{ short count = 0;
  int   i;

  for (i = 0; i < ST_MAX; i++)
    if (symtab[i].varnam.var_cu[0] != 0)
      count++;

  return ST_MAX - count;
}

//****************************************************************************
//**  Function: ST_Hash - Create a hash from a variable name     ***
//**  returns hash number                                        ***
short ST_Hash(var_u *var)                       // var name in a quad
{ int i;                                        // for the loop
#if 0
  int ret = 0;                                  // return value
  int p[MAX_NAME_BYTES] = {                     // primes
      3,  5,  7, 11, 13, 17, 19, 23,
     29, 31, 37, 41, 43, 47, 53, 59,
     61, 67, 71, 73, 79, 83, 89, 97,
    101,103,107,109,113,127,131,137 };
  for (i = 0; var->var_cu[i] && (i < MAX_NAME_BYTES); i++) // for each character
  { ret = ((var->var_cu[i] * p[i]) + ret);
  }
  return (short)(ret & (ST_HASH - 1));          // return mod hash value
#else
  uint32_t h = 2166136261UL;                    // FNV-1a hash
  for (i = 0; var->var_cu[i] && (i < MAX_NAME_BYTES); i++)
  { h ^= (unsigned char) var->var_cu[i];
    h *= 16777619UL;
  }
  return h & (ST_HASH - 1);
#endif
}						// end of ST_Hash
//****************************************************************************
//**  Function: ST_Init - initialize an empty symbol table       ***
//**  returns nothing                                            ***
void ST_Init()                                  // no arguments
{ int i;                                        // for loops
  for (i = 0; i < (ST_HASH); i++ )              // clear hash table
  { st_hash[i] = -1;                            // -1 means empty
  }
  st_hash[ST_FREE] = 0;                         // head of free list
  for (i = 0; i < ST_MAX; i++)                  // for each symbol entry
  { symtab[i].fwd_link = (i + 1 < ST_MAX) ? i + 1 : -1;               // point to next entry
    symtab[i].usage = 0;                        // clear usage count
    symtab[i].data = ST_DATA_NULL;              // clear data pointer
    //symtab[i].var_x = 0;                      // clear variable name
    X_Clear(symtab[i].var_x);                   // clear variable name
  }                                             // end symtab clear loop
  symtab[ST_MAX].fwd_link = -1;                 // indicate end of list
  return;                                       // done
}                                               // end of ST_Init()
//****************************************************************************
//**  Function: ST_Locate - locate varname in symbol table       ***
//**  returns short pointer or -1 on fail                        ***
//short ST_Locate(chr_q var)                      // var name in a quad
short ST_Locate(chr_x *var)                     // var name in a quad
{ int hash;					// hash value
  short fwd;                                    // fwd link pointer

  hash = ST_Hash((var_u*)var);                  // get hash value
  fwd = st_hash[hash];                          // get pointer (if any)
  while (fwd != -1)                             // while there are links
  //{ if (symtab[fwd].var_q == var)		// if var names match
  { if (_X_EQ(&symtab[fwd].var_x, var))		// if var names match
    { return (fwd);  				// return if we found it
    }
    fwd = symtab[fwd].fwd_link;                 // get next pointer (if any)
  }                                             // end search loop
  return (-1);                                  // failed to find it
}                                               // end of ST_Locate()
//****************************************************************************
//**  Function: ST_LocateIdx - locate in symbol table by index   ***
//**  returns short pointer or -1 on fail                        ***
short ST_LocateIdx(int idx)                     // var index
{ short fwd;                                    // fwd link pointer
  //chr_q var;					// var name (if reqd)
  chr_x var;					// var name (if reqd)
  rbd *p;					// for looking at routines
  //chr_q *vt;					// for the var table
  chr_x *vt;					// for the var table

  fwd = partab.jobtab->dostk[partab.jobtab->cur_do].symbol[idx];
  if (fwd > -1) return fwd;			// got it
  p = (rbd *) (SHM_GET(partab.jobtab->dostk[partab.jobtab->cur_do].routine_ref));
  //vt = (chr_q *) (((u_char *) p) + p->var_tbl); // point at var table
  vt = (chr_x *) (((u_char *) p) + p->var_tbl); // point at var table
  var = vt[idx];                 		// get the var name
  fwd = ST_SymAtt(&var);			// attach and get  index
  partab.jobtab->dostk[partab.jobtab->cur_do].symbol[idx] = fwd; // save idx
  return fwd;					// return index
}                                               // end of ST_LocateIdx()
//****************************************************************************
//**  Function: ST_Free - free varname entry in symbol table     ***
//**  returns nothing - only called when var exists              ***
//void ST_Free(chr_q var)                         // var name in a quad
void ST_Free(chr_x *var)                        // var name in a quad
{ short hash;                                   // hash value
  short fwd;                                    // fwd link pointer
  short last;                                   // last entry encountered

  hash = ST_Hash((var_u*)var);                  // get hash value
  last = -(hash);                               // save last value
  fwd = st_hash[hash];                          // get pointer (if any)
  while (fwd != -1)                             // while there are links
  //{ if (symtab[fwd].var_q == var) break;      // quit if we found it
  { if (_X_EQ(&symtab[fwd].var_x, var)) break;  // quit if we found it
    last = fwd;                                 // save last address
    fwd = symtab[fwd].fwd_link;                 // get next pointer (if any)
  }                                             // end search loop
  if (last == -(hash))                          // if it was top
    st_hash[hash] = symtab[fwd].fwd_link;       // remove this way
  else                                          // if it's a symtab entry
    symtab[last].fwd_link = symtab[fwd].fwd_link; // do it this way
  symtab[fwd].data = ST_DATA_NULL;		// in case it hasn't been rmvd
  //symtab[fwd].var_q = 0;                      // clear var name
  X_Clear(symtab[fwd].var_x);                   // clear var name
  symtab[fwd].fwd_link = st_hash[ST_FREE];      // point at next free
  st_hash[ST_FREE] = fwd;                       // point free list at this
  return;                                       // all done
}                                               // end of ST_Free()
//****************************************************************************
//**  Function: ST_Create - create/locate varname in symtab      ***
//**  returns short pointer or -1 on error                       ***
//short ST_Create(chr_q var)                      // var name in a quad
short ST_Create(chr_x *var)                     // var name in a quad
{ int hash;                                     // hash value
  short fwd;                                    // fwd link pointer

  hash = ST_Hash((var_u*)var);                  // get hash value
  fwd = st_hash[hash];                          // get pointer (if any)  
  while (fwd != -1)                             // while there are links
  //{ if (symtab[fwd].var_q == var)		// return if we found it
  { if (_X_EQ(&symtab[fwd].var_x, var))		// return if we found it
    { return (fwd);
    }
    fwd = symtab[fwd].fwd_link;                 // get next pointer (if any)
  }                                             // end search loop
  fwd = st_hash[ST_FREE];                       // get next free
  if (fwd == -1) return -(ERRZ56+ERRMLAST);     // error if none free
  st_hash[ST_FREE] = symtab[fwd].fwd_link;      // unlink from free list
  symtab[fwd].fwd_link = st_hash[hash];         // link previous after this
  st_hash[hash] = fwd;                          // link this first
  symtab[fwd].usage = 0;                        // no NEWs or routine att*
  //symtab[fwd].var_q = var;                    // copy in variable name
  symtab[fwd].var_x = *var;                     // copy in variable name
  symtab[fwd].data = NULL;			// no data just yet
  return (fwd);                                 // return the pointer
}                                               // end of ST_Create()
//****************************************************************************
// Dependent trees contain only defined subscripted values. Encoded keys
// have the same ordering as UTIL_Key_KeyCmp (including numeric collation).
static int dep_cmp(ST_depend *node, u_char *key, int len)
{
  return UTIL_Key_KeyCmp(node->bytes, key, node->keylen, len);
}

static int dep_prefix(const ST_depend *node, const u_char *key, int len)
{
  return node && node->keylen >= len && !memcmp(node->bytes, key, len);
}

// Lower bound, or first key strictly beyond the entire prefix range.
// Optionally return the greatest key below the bound.
static ST_depend *dep_bound(ST_depend *node, u_char *key, int len,
                            int after_prefix, ST_depend **prev)
{
  ST_depend *result = NULL;
  if (prev) *prev = NULL;
  while (node)
  {
    if (dep_cmp(node, key, len) < 0 ||
        (after_prefix && dep_prefix(node, key, len)))
    {
      if (prev) *prev = node;
      node = node->child[1];
    }
    else
    {
      result = node;
      node = node->child[0];
    }
  }
  return result;
}

static ST_depend *dep_first(ST_depend *node)
{
  if (node)
    while (node->child[0]) node = node->child[0];
  return node;
}

static ST_depend *dep_next(ST_depend *node)
{
  ST_depend *parent;
  if (node->child[1]) return dep_first(node->child[1]);
  while ((parent = node->parent) && node == parent->child[1])
    node = parent;
  return parent;
}

static int dep_red(ST_depend *node)
{
  return node && node->red;
}

static void dep_transplant(ST_data *data, ST_depend *old, ST_depend *node)
{
  if (old->parent)
    old->parent->child[old == old->parent->child[1]] = node;
  else
    data->dep_root = node;
  if (node) node->parent = old->parent;
}

// Rotate toward side (0 = left, 1 = right).
static void dep_rotate(ST_data *data, ST_depend *node, int side)
{
  ST_depend *pivot = node->child[!side];
  node->child[!side] = pivot->child[side];
  if (node->child[!side]) node->child[!side]->parent = node;
  dep_transplant(data, node, pivot);
  pivot->child[side] = node;
  node->parent = pivot;
}

// A cached node is usable only for the identical encoded key. Rotations
// preserve node addresses; replacement and deletion maintain dep_last.
static int dep_exact_match(ST_depend *node, const u_char *key, int len)
{
  return node && node->keylen == len && !memcmp(node->bytes, key, len);
}

static ST_depend *dep_exact(ST_data *data, u_char *key, int len)
{
  ST_depend *node = data->dep_last;
  if (dep_exact_match(node, key, len)) return node;
  node = dep_bound(data->dep_root, key, len, 0, NULL);
  if (!dep_exact_match(node, key, len)) return NULL;
  return data->dep_last = node;
}

static void dep_replace(ST_data *data, ST_depend *old, ST_depend *node)
{
  int side;
  node->child[0] = old->child[0];
  node->child[1] = old->child[1];
  node->red = old->red;
  dep_transplant(data, old, node);
  for (side = 0; side < 2; side++)
    if (node->child[side]) node->child[side]->parent = node;
  data->dep_last = node;
  mv1free(old);
}

// Replace an existing node without changing tree shape or colors; otherwise
// insert a red leaf and restore red-black invariants.
static void dep_set(ST_data *data, ST_depend *node)
{
  ST_depend *p = NULL, *cur = data->dep_root;
  int side = 0;
  if (dep_exact_match(data->dep_last, node->bytes, node->keylen))
  {
    dep_replace(data, data->dep_last, node);
    return;
  }
  while (cur)
  {
    int cmp = dep_cmp(cur, node->bytes, node->keylen);
    if (!cmp)
    {
      dep_replace(data, cur, node);
      return;
    }
    p = cur;
    side = cmp < 0;
    cur = cur->child[side];
  }
  data->dep_last = node;
  node->parent = p;
  node->child[0] = node->child[1] = NULL;
  node->red = 1;
  if (p) p->child[side] = node;
  else data->dep_root = node;

  while (dep_red(p = node->parent))
  {
    ST_depend *g = p->parent;
    side = p == g->child[1];
    ST_depend *uncle = g->child[!side];
    if (dep_red(uncle))
    {
      uncle->red = p->red = 0;
      g->red = 1;
      node = g;
    }
    else
    {
      if (node == p->child[!side])
      {
        dep_rotate(data, p, side);
        node = p;
        p = node->parent;
      }
      p->red = 0;
      g->red = 1;
      dep_rotate(data, g, !side);
    }
  }
  data->dep_root->red = 0;
}

// Erase by moving the successor node, not its payload. Other node pointers
// remain valid, including the saved successor during prefix KILL.
static void dep_erase(ST_data *data, ST_depend *node)
{
  ST_depend *y = node, *x, *parent;
  int red = y->red;
  if (data->dep_last == node) data->dep_last = NULL;
  if (!node->child[0] || !node->child[1])
  {
    x = node->child[node->child[0] == NULL];
    parent = node->parent;
    dep_transplant(data, node, x);
  }
  else
  {
    y = dep_first(node->child[1]);
    red = y->red;
    x = y->child[1];
    if (y->parent == node)
      parent = y;
    else
    {
      parent = y->parent;
      dep_transplant(data, y, x);
      y->child[1] = node->child[1];
      y->child[1]->parent = y;
    }
    dep_transplant(data, node, y);
    y->child[0] = node->child[0];
    y->child[0]->parent = y;
    y->red = node->red;
  }

  // x may be NULL; carry its parent separately in that case.
  if (!red)
  {
    while (x != data->dep_root && !dep_red(x))
    {
      int side = x == parent->child[1];
      ST_depend *w = parent->child[!side];
      if (dep_red(w))
      {
        w->red = 0;
        parent->red = 1;
        dep_rotate(data, parent, side);
        w = parent->child[!side];
      }
      // A black-height deficit implies a non-NULL sibling.
      if (!dep_red(w->child[0]) && !dep_red(w->child[1]))
      {
        w->red = 1;
        x = parent;
        parent = x->parent;
      }
      else
      {
        if (!dep_red(w->child[!side]))
        {
          w->child[side]->red = 0;
          w->red = 1;
          dep_rotate(data, w, !side);
          w = parent->child[!side];
        }
        w->red = parent->red;
        parent->red = 0;
        w->child[!side]->red = 0;
        dep_rotate(data, parent, side);
        x = data->dep_root;
      }
    }
    if (x) x->red = 0;
  }
  mv1free(node);
}

// Postorder destruction is O(n), with O(log n) stack depth.
static void dep_destroy(ST_depend *node)
{
  if (!node) return;
  dep_destroy(node->child[0]);
  dep_destroy(node->child[1]);
  mv1free(node);
}

void ST_ClearDeps(ST_data *data)
{
  data->dep_last = NULL;
  dep_destroy(data->dep_root);
  data->dep_root = NULL;
}

static cstring *dep_value(ST_depend *node)
{
  return (cstring *)&node->bytes[(node->keylen + 1) & ~1];
}


//****************************************************************************
// Transactions: the undo log of locals (runtime/runtime_tp.c). The first
// change of a value after TSTART logs the old one. Data created after TSTART
// is dropped as a whole and not logged, nor are NEWed variables (their data
// goes away with their frame). A name is logged for each slot sharing the
// data (aliases), as the slot of a formal parameter is gone at a restart.

#define TP_MAXNAMES 16                          // bindings sharing data

static int tp_names(int fwd, ST_data *d, short *out, u_int *bind)
{ int n = 0, t;

  if (d->attach <= 1)
  { if (!TP_Newer(fwd) && symtab[fwd].varnam.var_cu[0] != '$')
    { out[n] = fwd;
      bind[n++] = TP_Binding(fwd);
    }
    return n;
  }
  for (t = 0; t < ST_MAX && n < TP_MAXNAMES; t++)
  { if (symtab[t].data == d && !TP_Newer(t) &&
        symtab[t].varnam.var_cu[0] != '$' && symtab[t].varnam.var_cu[0])
    { out[n] = t;
      bind[n++] = TP_Binding(t);
    }
  }
  return n + TP_HiddenShare(d, out + n, bind + n, TP_MAXNAMES - n);
}

static short tp_log_value(int fwd, ST_data *d, const u_char *key, int klen,
                          int whole_tree)       // log value, or all below
{ short names[TP_MAXNAMES];
  u_int bind[TP_MAXNAMES];
  int n, i;
  short s;

  n = tp_names(fwd, d, names, bind);
  for (i = 0; i < n; i++)
  { var_u *name = &symtab[names[i]].varnam;
    if (!whole_tree)
    { if (klen)
      { ST_depend *node = dep_exact(d, (u_char *) key, klen);
        s = TP_LocLog(name, bind[i], key, klen, TP_LOC_VALUE, node != NULL,
                      node ? dep_value(node)->buf : NULL,
                      node ? dep_value(node)->len : 0);
      }
      else
        s = TP_LocLog(name, bind[i], key, 0, TP_LOC_VALUE, d->dbc != VAR_UNDEFINED,
                      d->data, d->dbc);
      if (s < 0) return s;
    }
    else                                        // every node below the key
    { ST_depend *node = dep_bound(d->dep_root, (u_char *) key, klen, 0, NULL);
      while (dep_prefix(node, key, klen))
      { s = TP_LocLog(name, bind[i], node->bytes, node->keylen, TP_LOC_VALUE, 1,
                      dep_value(node)->buf, dep_value(node)->len);
        if (s < 0) return s;
        node = dep_next(node);
      }
    }
  }
  return 0;
}

// the slot is about to get (more) data by SET
static short tp_before_set(int fwd, mvar *var)
{ ST_data *d = symtab[fwd].data;

  if (symtab[fwd].varnam.var_cu[0] == '$') return 0;
  if (!d)                                       // the variable is created
  { if (TP_Newer(fwd)) return 0;
    return TP_LocLog(&symtab[fwd].varnam, TP_Binding(fwd), NULL, 0,
                     TP_LOC_CREATE, 0, NULL, 0);
  }
  if (d->born >= tp_epoch) return 0;            // created after TSTART
  return tp_log_value(fwd, d, var->key, var->slen, 0);
}

static short tp_before_kill(int fwd, ST_data *d, mvar *var, int what)
{ short s;

  if (symtab[fwd].varnam.var_cu[0] == '$') return 0;
  if (d->born >= tp_epoch) return 0;
  if (var->slen == 0)
  { if (KILL_VAL & what)
    { s = tp_log_value(fwd, d, var->key, 0, 0);
      if (s < 0) return s;
    }
    if (KILL_SUBS & what)
      return tp_log_value(fwd, d, var->key, 0, 1);
    return 0;
  }
  if (KILL_VAL & what)
  { s = tp_log_value(fwd, d, var->key, var->slen, 0);
    if (s < 0) return s;
  }
  if (KILL_SUBS & what)                         // everything below the key
  { ST_depend *node = dep_bound(d->dep_root, var->key, var->slen, 0, NULL);
    short names[TP_MAXNAMES];
    u_int bind[TP_MAXNAMES];
    int n = tp_names(fwd, d, names, bind), i;
    while (dep_prefix(node, var->key, var->slen))
    { if (node->keylen > var->slen)
        for (i = 0; i < n; i++)
        { s = TP_LocLog(&symtab[names[i]].varnam, bind[i],
                        node->bytes, node->keylen,
                        TP_LOC_VALUE, 1, dep_value(node)->buf,
                        dep_value(node)->len);
          if (s < 0) return s;
        }
      node = dep_next(node);
    }
  }
  return 0;
}

void ST_TpCreated(int fwd)                      // data block made for a slot
{ if (symtab[fwd].data) symtab[fwd].data->born = tp_epoch;
  if (tp_level && !tp_nolog && symtab[fwd].varnam.var_cu[0] != '$' &&
      !TP_Newer(fwd))
    (void) TP_LocLog(&symtab[fwd].varnam, TP_Binding(fwd), NULL, 0,
                     TP_LOC_CREATE, 0, NULL, 0);
}

// Undo one log entry on whatever is current for the name
static void tp_apply(int kind, const var_u *name, const u_char *key, int klen,
                     int hasold, const u_char *val, int vlen)
{ mvar v;
  cstring *cs;
  int fwd;

  bzero(&v, sizeof(v));
  v.name = *name;
  v.volset = 0;
  v.uci = UCI_IS_LOCALVAR;
  v.slen = klen;
  if (klen) memcpy(v.key, key, klen);
  if (kind == TP_LOC_CREATE)
  { v.slen = 0;
    (void) ST_KillEx(&v, KILL_ALL);
    return;
  }
  if (!hasold)
  { (void) ST_KillEx(&v, KILL_VAL);
    return;
  }
  cs = mv1malloc(sizeof(short) + vlen + 2);
  if (!cs) return;
  cs->len = vlen;
  memcpy(cs->buf, val, vlen);
  cs->buf[vlen] = '\0';
  fwd = ST_Create((chr_x *) &name->var_xu);
  if (fwd >= 0) (void) ST_SetEx(fwd, &v, cs);
  mv1free(cs);
}

// Undo one log entry, by name (the frames of the aliases may be gone). It
// belongs to the binding of the name which was current when it was logged: a
// NEW may hide that one now, or it may be gone.
void ST_TpApply(int kind, const var_u *name, u_int bind, const u_char *key,
                int klen, int hasold, const u_char *val, int vlen)
{ int fwd = ST_Locate((chr_x *) &name->var_xu);
  ST_data *cur;
  ST_locdata *saved;
  void *loc = NULL;

  switch (fwd < 0 ? (bind ? -1 : 0) : TP_Hidden(fwd, bind, &loc))
  { case 0:                                     // it is the current one
      tp_apply(kind, name, key, klen, hasold, val, vlen);
      break;
    case 1:                                     // hidden by a NEW
      saved = (ST_locdata *) loc;               // bring it back for a moment
      cur = symtab[fwd].data;
      symtab[fwd].data = saved->data;
      saved->data = cur;                        // (FixData() sees it there)
      tp_apply(kind, name, key, klen, hasold, val, vlen);
      cur = saved->data;
      saved->data = symtab[fwd].data;
      symtab[fwd].data = cur;
      break;
  }                                             // else: it is gone
}

//****************************************************************************
//**  Function: ST_Kill - KILL a variable                        ***
//**  returns nothing                                            ***
short ST_Kill(mvar *var)                        // var name in a quad
{ return ST_KillEx(var, KILL_ALL);
}

short ST_KillEx(mvar *var, int what)            // var name in a quad
{ short ptr;                                    // for the pointer
  ST_data *data;                                // and ptr to data block
  ST_depend *check;				// working dependent pointer

  if (var->volset)				// if by index
  { ptr = ST_LocateIdx(var->volset - 1);	// get it this way
  }
  else						// else locate by name
  //{ ptr = ST_Locate(var->name.var_qu);        // locate the variable
  { ptr = ST_Locate(&var->name.var_xu);         // locate the variable
  }
  if (ptr < 0) return 0;			// just return if no such
  data = symtab[ptr].data;                      // get pointer to the data
  if (data != ST_DATA_NULL && tp_level && !tp_nolog)
  { short ts = tp_before_kill(ptr, data, var, what); // transaction: undo log
    if (ts < 0) return ts;
  }
  if (data != ST_DATA_NULL)			// data block exists
  { if (var->slen == 0)                         // killing a data block
    { if (KILL_SUBS & what)                     //   kill subscripts ?
        ST_ClearDeps(data);
      if (KILL_VAL & what) data->dbc = VAR_UNDEFINED;
    }
    else
    {
      check = dep_bound(data->dep_root, var->key, var->slen, 0, NULL);
      while (dep_prefix(check, var->key, var->slen))
      {
        ST_depend *next = dep_next(check);
        if (check->keylen == var->slen)
        {
          if (KILL_VAL & what) dep_erase(data, check);
        }
        else
        {
          if (!(KILL_SUBS & what)) break;
          dep_erase(data, check);
        }
        check = next;
      }
    }
    if ((data->dep_root == ST_DEPEND_NULL) && (data->attach < 2) &&
        (data->dbc == VAR_UNDEFINED))		// none attached
    { mv1free(data);				// free data block space
      symtab[ptr].data = ST_DATA_NULL;		// and clear the pointer
    }						// end freeing data block
  }						// end if data block exists
  if ((symtab[ptr].data == ST_DATA_NULL) &&     // if no data block
      (symtab[ptr].usage == 0))                 // and no attaches or NEWs
  //{ ST_Free(symtab[ptr].varnam.var_qu);       // free this entry in symtab
  { ST_Free(&symtab[ptr].varnam.var_xu);        // free this entry in symtab
  }
  return 0;					// all done
}                                               // end of ST_Kill()
//****************************************************************************
//**  Function: ST_Get - Retrieve data				 ***
//**  returns short ptr to length of data			 ***
short ST_Get(mvar *var, u_char *buf)		// get data at var/subscript
{
  short s;					// for return value
  cstring *data;				// ptr for ST_GetAdd()

  s = ST_GetAdd(var, &data);		        // get address of data
  if (s < 0) return s;				// if error, quit
  s = mcopy(&data->buf[0], buf, s);		// copy data (if any)
  return s;					// return the size (or error)
}						// end function ST_Get

//****************************************************************************
//**  Function: ST_GetEx - Retrieve data	                 ***
//**  returns short ptr to length of data and symtab pos	 ***
short ST_GetEx(mvar *var, u_char *buf, int *p_fwd)// get data at var/subscript
{
  short s;					// for return value
  cstring *data;				// ptr for ST_GetAdd()

  s = ST_GetAddEx(var, &data, p_fwd);	        // get address of data
  if (s < 0) return s;				// if error, quit
  s = mcopy(&data->buf[0], buf, s);		// copy data (if any)
  return s;					// return the size (or error)
}						// end function ST_Get

//****************************************************************************
//** Function: FixData(ST_data *old, ST_data *new, int count)
//** When the data pointer changes, this fixes count pointers to it
//** Only called internally from this file
void FixData(ST_data *old, ST_data *new, int count)
{ int i;					// for loops
  int c;					// a counter
  ST_newtab *newtab;				// for NEW tables

  for (i = 0; i < ST_MAX; i++)			// scan symtab[]
    if (symtab[i].data == old)			// same as our old one
    { symtab[i].data = new;			// change to new one
      count--;					// decrement the count
      if (count == 0) return;			// quit when done
    }
  i = partab.jobtab->cur_do;			// get current do level
  while (i)					// for each one
  { newtab = (ST_newtab *) partab.jobtab->dostk[i--].newtab; // get newtab
    while (newtab != NULL)			// for each table
    { for (c = 0; c < newtab->count_new; c++)	// for each variable
	if (newtab->locdata[c].data == old)	// if this is one
	{ newtab->locdata[c].data = new;	// copy in new value
	  count--;				// count that
	  if (count == 0) return;		// quit when done
	}
      newtab = newtab->fwd_link;		// get next
    }
  }
}

//****************************************************************************
//** Function: ST_Set - Set a variable in memory, create or replace	***
//** returns 0 on success, negative otherwise				***
short ST_SetEx(int fwd,mvar *var,cstring *data) // set var to be data
{
  ST_data *dt;
  ST_depend *node = NULL;
  int n = (var->slen + 1) & ~1;
  int size = DTBLKSIZE + data->len;

  if (fwd < 0) return fwd;
  if (tp_level && !tp_nolog)			// transaction: undo log
  { short ts = tp_before_set(fwd, var);
    if (ts < 0) return ts;
  }
  if (var->slen)
  {
    node = mv1malloc(DPBLKSIZE + n + data->len);
    if (!node) return -(ERRZ56+ERRMLAST);
    node->keylen = var->slen;
    memcpy(node->bytes, var->key, var->slen);
    dep_value(node)->len = data->len;
    memcpy(dep_value(node)->buf, data->buf, data->len + 1);
  }

  dt = symtab[fwd].data;
  if (!dt)
  {
    if (var->slen || size < DTMINSIZ) size = DTMINSIZ;
    dt = mv1malloc(size);
    if (!dt)
    {
      mv1free(node);
      return -(ERRZ56+ERRMLAST);
    }
    dt->dep_root = NULL;
    dt->dep_last = NULL;
    dt->attach = 1;
    dt->dbc = VAR_UNDEFINED;
    dt->born = tp_epoch;
    symtab[fwd].data = dt;
  }
  else if (!var->slen && dt->dbc < data->len)
  {
    if (dt->attach > 1)
    {
      ST_data *old = dt;
      // Relink aliases while the old allocation is still live.
      dt = mv1malloc(size);
      if (!dt) return -(ERRZ56+ERRMLAST);
      dt->dep_root = old->dep_root;
      dt->dep_last = old->dep_last;
      dt->attach = old->attach;
      dt->born = old->born;
      dt->dbc = data->len;
      memcpy(dt->data, data->buf, data->len + 1);
      FixData(old, dt, dt->attach);
      mv1free(old);
      return dt->dbc;
    }
    dt = mv1realloc(dt, size);
    if (!dt) return -(ERRZ56+ERRMLAST);
    symtab[fwd].data = dt;
  }

  if (node)
    dep_set(dt, node);
  else
  {
    dt->dbc = data->len;
    memcpy(dt->data, data->buf, data->len + 1);
  }
  return data->len;				// return length of data
}						// end ST_Set

short ST_Set(mvar *var, cstring *data)		// set var to be data
{
  int fwd;					// position in symtab
  if (var->volset)				// if volset defined
    fwd = ST_LocateIdx(var->volset - 1);	// locate var by volset
  else						// if no volset or volset zero
    //fwd = ST_Create(var->name.var_qu);	// attempt to create new ST ent
    fwd = ST_Create(&var->name.var_xu);		// attempt to create new ST ent
  return ST_SetEx(fwd,var,data);
}

//****************************************************************************
//** Function: ST_Data - examine type of variable
//** returns pointer to length of type of data
short ST_Data(mvar *var, u_char *buf)		// put var type in buf
{ return ST_DataEx(var, buf, 0);
}

short ST_DataEx(mvar *var, u_char *buf, cstring *dat)// put var type in buf
// *buf is set to 0, 1, 10, 11 depending on the type of data *var is
// if dat is not zero and var has a value, value is loaded into dat
//returned is the length of *buf, not including the /0 terminator
//                0 = The variable has no data and no descendants (ie. undef).
//                1 = The variable has data but no descendants.
//               10 = The variable has no data but has descendants.
//               11 = The variable has data and has descendants.
{
  int ptr1;					// position in symtab
  ST_depend *depPtr;
  cstring *addr;

  if (var->volset)				// if by index
  { ptr1 = ST_LocateIdx(var->volset - 1);	// get it this way
  }
  else						// if no volset, use name
  //{ ptr1 = ST_Locate(var->name.var_qu);       // locate the variable by name
  { ptr1 = ST_Locate(&var->name.var_xu);        // locate the variable by name
  }
  if (ptr1 < 0)				// not found
  { bcopy("0\0", buf, 2);
    return 1;  					// end if-no data&no descendants
  }						// end if not found
  if (symtab[ptr1].data == ST_DATA_NULL)	// not found
  { bcopy("0\0", buf, 2);
    return 1;					// return length of buf
  }						// end if not found
  if (var->slen > 0)				// going into dependents
  {
    int has_value, has_children;
    depPtr = dep_bound(symtab[ptr1].data->dep_root, var->key, var->slen, 0, NULL);
    has_value = depPtr && depPtr->keylen == var->slen &&
                dep_prefix(depPtr, var->key, var->slen);
    if (has_value)
    {
      if (dat)
      {
        addr = dep_value(depPtr);
        memcpy(dat->buf, addr->buf, addr->len);
        dat->len = addr->len;
      }
      depPtr = dep_next(depPtr);
    }
    has_children = dep_prefix(depPtr, var->key, var->slen);
    if (has_children)
    {
      memcpy(buf, has_value ? "11" : "10", 3);
      return 2;
    }
    memcpy(buf, has_value ? "1" : "0", 2);
    return 1;
  }
  else						// operate on data block
  { if (dat && (symtab[ptr1].data->dbc != VAR_UNDEFINED))// dat given and has
    { addr = (cstring *) &symtab[ptr1].data->dbc;     // a value, copy it
      bcopy(&addr->buf[0], &dat->buf[0], addr->len);
      dat->len = addr->len;
    }
    if ((symtab[ptr1].data->dbc != VAR_UNDEFINED) &&	// dbc defined
        (symtab[ptr1].data->dep_root == ST_DEPEND_NULL))	// data&no descendants
    { bcopy("1\0", buf, 2);
      return 1;
    }  						// end if-data&no descendants
    if ((symtab[ptr1].data->dbc == VAR_UNDEFINED) &&	// dbc not defined
        (symtab[ptr1].data->dep_root != ST_DEPEND_NULL))	// no data&descendants
    { bcopy("10\0", buf, 3);
      return 2; }  				// end if-no data&descendants
    if ((symtab[ptr1].data->dbc != VAR_UNDEFINED) &&	// dbc not defined
        (symtab[ptr1].data->dep_root != ST_DEPEND_NULL))	// data&descendants
    { bcopy("11\0", buf, 3);
      return 2; }  				// end if-data&descendants
  }						// end else-ops on data block
  bcopy("0\0", buf, 2);
  return 1;					// return
}  						// end ST_Data

//****************************************************************************
//** Function: ST_Order - get next subscript in sequence, forward or reverse
//** returns pointer to length of next subscript
short ST_Order(mvar *var, u_char *buf, int dir)
{ return ST_OrderEx(var, buf, dir, 0);
}

short ST_OrderEx(mvar *var, u_char *buf, int dir, cstring *dat)
{
  int ptr1;                                     // position in symtab
  ST_depend *current;                           // active pointer
  ST_depend *prev = ST_DEPEND_NULL;             // pointer to previous element
#ifdef MV1_SUBSPOS
  u_char pieces = 0;                            // subscripts in key
#else
  int pieces = 0;
#endif
  int subs;
  int i = 0;                                    // generic counter
  char keysub[256];                             // current key subscript
  u_char upOneLev[256];
  int index = 0;                                // where up to in key extract
  int upto = 0;                                 // max number of subs
  short ret = 0;                                // current position in key
  cstring *addr;                                // points to data

  if (var->volset)                              // if by index
  { ptr1 = ST_LocateIdx(var->volset - 1);       // get it this way
  }
  else                                          // no volset, so use var name
  //{ ptr1 = ST_Locate(var->name.var_qu);       // locate the variable by name
  { ptr1 = ST_Locate(&var->name.var_xu);        // locate the variable by name
  }
  buf[0] = '\0';                                // JIC
  if (ptr1 < 0)
  { return 0;
  }                                             // not found
  if (var->slen <= 0)                           // if trying to $O a data block
  { return 0;                                   // cant $Order a data block
  }                                             // return null

#ifdef MV1_SUBSPOS
  if (var->nsubs == 255)
  { UTIL_Key_Subs((char *)var->key, (int)var->slen,
                                    &var->nsubs, &var->subspos[0]);
  }
  pieces = var->nsubs;
  upOneLev[0] = UTIL_Key_Chars_In_SubsEx(
                  (char *)var->key, (int)var->slen,
                  &var->nsubs, &var->subspos[0],
                  pieces-1, &subs, (char *)&upOneLev[1]);
#else
  UTIL_Key_Chars_In_Subs((char *)var->key, (int)var->slen, 255, &pieces, (char *)NULL);
                                                // Return number of subscripts in pieces
  upOneLev[0]=(u_char) UTIL_Key_Chars_In_Subs((char *)var->key, (int)var->slen,
                                              pieces-1, &subs, (char *)&upOneLev[1]);
#endif
        // Return characters in all but last subscript, number of subscripts in subs
        // and key string (less last subscript) at upOneLev[1] on for upOneLev[0] bytes

  if (symtab[ptr1].data == ST_DATA_NULL)        // no data
  { return 0;
  }
  current = dep_bound(symtab[ptr1].data->dep_root, var->key, var->slen,
                      dir != -1, &prev);
  if (dir == -1) current = prev;
  if (!current || !dep_prefix(current, &upOneLev[1], upOneLev[0]) ||
      current->keylen <= upOneLev[0])
    return 0;
  ret = 0;
  for (i=1; i<=pieces; i++)                     // number of keys
  { upto = 0;                                   // clear flag
                                                // nxt key
    ret = UTIL_Key_Extract(&current->bytes[index], (u_char *)keysub, &upto);
    index = index + upto;                       // increment index
    if ((index >= current->keylen) &&
          (i < pieces))                         // hit end of key & !found
    { return 0;                                 // return null
    }                                           // end if hit end
  }                                             // end for-pieces to level reqd
                                                // now have ascii key in
                                                // desired position number
  // fprintf(stderr, "keylen=%d index=%d upto=%d\r\n",
  //                  current->keylen, index, upto);
  // fflush(stderr);
  if (dat && (current->keylen == index))        // dat given and has value
  { i = (int) current->keylen;			// get key length
    if (i&1) i++;				// ensure even
    addr = (cstring *) &(current->bytes[i]);	// data addr as cstring
    bcopy(&addr->buf[0], &dat->buf[0], addr->len);
    dat->len = addr->len;
  }
  return mcopy((u_char *)keysub, buf, ret);	// put the ascii value of
                                                // that key in *buf
                                                // return the length of it
}                                               // end function - ST_Order

//****************************************************************************
//** Function: ST_Query - return next whole key in sequence, forward or reverse
//** returns pointer to length of next key
short ST_Query(mvar *var, u_char *buf, int dir)
{ return ST_QueryEx(var, buf, dir, 0);
}

short ST_QueryEx(mvar *var, u_char *buf, int dir, cstring *dat)
{
  int ptr1;					// position in symtab
  ST_depend *current = ST_DEPEND_NULL;		// active pointer
  ST_depend *prev = ST_DEPEND_NULL;		// pointer to previous element
  short askeylen = 0;				// length of *askey
  mvar outputVar = *var;			// copy of supplied mvar
  cstring *addr;                                // data addr as cstring
  int i, isdbc = 0;                             // flag as DBC

  if (!var->slen && (dir == -1))                // not subscripted and backwards
  { buf[0] = '\0';                              // null terminate ret
    return 0;                                   // and return
  }

  if (var->volset)				// if by index
  { ptr1 = ST_LocateIdx(var->volset - 1);	// get it this way
  }
  else						// no volset, use var name
  //{ ptr1 = ST_Locate(var->name.var_qu);       // locate the variable by name
  { ptr1 = ST_Locate(&var->name.var_xu);        // locate the variable by name
  }
  buf[0] = '\0';				// JIC
  if (ptr1 < 0)
  { return 0;
  }						// not found
  if (symtab[ptr1].data == ST_DATA_NULL)	// no data block, err
  { return 0;
  }						// output same, return length
  if (!symtab[ptr1].data->dep_root) return 0;
  current = dep_bound(symtab[ptr1].data->dep_root, var->key, var->slen,
                      0, &prev);
  if (dir == -1)
  {
    current = prev;
    if (!current)
    {
      if (symtab[ptr1].data->dbc == VAR_UNDEFINED) return 0;
      outputVar.slen = 0;
      isdbc = 1;
    }
  }
  else if (current && current->keylen == var->slen &&
           dep_prefix(current, var->key, var->slen))
    current = dep_next(current);
  if (!isdbc)
  {
    if (!current) return 0;
    outputVar.slen = current->keylen;
    memcpy(outputVar.key, current->bytes, current->keylen);
  }
  if (dat)                                      // dat given
  { if (isdbc)
    { addr = (cstring *) &symtab[ptr1].data->dbc;
    }
    else
    { i = (int) current->keylen;		// get key length
      if (i&1) i++;				// ensure even
      addr = (cstring *) &(current->bytes[i]);	// data addr as cstring
    }
    bcopy(&addr->buf[0], &dat->buf[0], addr->len);
    dat->len = addr->len;
  }
  askeylen = UTIL_String_Mvar(&outputVar, buf, 255); // convert mvar
  return askeylen;				// return length of key
}						// end ST_Query

//****************************************************************************
short ST_GetAddEx(mvar *var,cstring **add,int *p_fwd)// get local data address
{ int ptr1;					// position in symtab
  ST_depend *depPtr = ST_DEPEND_NULL;		// active pointer
  int i;					// generic counter

  if (var->volset)				// if by index
  { ptr1 = ST_LocateIdx(var->volset - 1);	// get it this way
  }
  else						// no volset, use var name
  //{ ptr1 = ST_Locate(var->name.var_qu);       // locate the variable by name
  { ptr1 = ST_Locate(&var->name.var_xu);        // locate the variable by name
  }
  if ((ptr1 >= ST_MAX) || (ptr1 < -1))
  { mv1_panic("ST_GetAdd: Junk pointer returned from ST_LocateIdx");
  }
  *p_fwd = ptr1;                                // save symtab pos
  if (ptr1 >= 0)				// think we found it
  { if (symtab[ptr1].data == ST_DATA_NULL)
    { return -(ERRM6); 				// not found
    }
    if (var->slen > 0)				// go to dependents
    {
      depPtr = dep_exact(symtab[ptr1].data, var->key, var->slen);
      if (!depPtr) return -ERRM6;
      *add = dep_value(depPtr);
      return (*add)->len;			// and return the length
    }						// end if-had to go dependent
    else					// data block
    { *add = (cstring *) &symtab[ptr1].data->dbc; // setup the address
      i = symtab[ptr1].data->dbc;		// get dbc
      if (i == VAR_UNDEFINED)			// dbc not defined and no int
      { return -(ERRM6);			// return same
      }
      return i;					// and return the count
    }						// finished with data block
  }						// end if - symtab posi valid
  return -(ERRM6);				// return if failed
}						// end ST_GetAdd

short ST_GetAdd(mvar *var, cstring **add)	// get local data address
{ int ptr1;					// position in symtab
  return ST_GetAddEx(var, add, &ptr1);
}

//****************************************************************************
short ST_Dump()                                 // dump entire ST to $I
// 1 to ST_MAX-1 (ie. 3071).
{
  int i;					// generic counter
  int j;					// generic counter
  short s;					// for functions
  cstring *cdata;				// variable data gets dumped
  u_char dump[512];				// variable name gets dumped
  ST_depend *depPtr = ST_DEPEND_NULL;		// active dependent ptr
  for (i = 0; i<= ST_MAX-1; i++)		// for each entry in ST
  { if (symtab[i].data == ST_DATA_NULL) continue; // get out if nothing to dump
    if (symtab[i].varnam.var_cu[0] == '$') continue; // dont spit out $ vars
    //partab.src_var.name.var_qu = symtab[i].varnam.var_qu; // init var name
    partab.src_var.name.var_xu = symtab[i].varnam.var_xu; // init var name
    partab.src_var.uci = UCI_IS_LOCALVAR;	// init uci as LOCAL
    partab.src_var.slen = 0;			// init subscript length
    partab.src_var.volset = 0;			// init volume set
    cdata = (cstring *) &dump[0];		// make it a cstring
    if (symtab[i].data->dbc != VAR_UNDEFINED)	// valid dbc
    { cdata->len = UTIL_String_Mvar(&partab.src_var, // get var name
    	cdata->buf, 255); 			// dump data block
      cdata->buf[cdata->len++] = '=';		// tack on equal sign
      s = SQ_Write(cdata);			// dump var name =
      if (s < 0) return s;			// die on error
      s = SQ_Write((cstring *) &(symtab[i].data->dbc));	// dump data block
      if (s < 0) return s;			// die on error
      s = SQ_WriteFormat(SQ_LF);		// line feed
      if (s < 0) return s;			// die on error
    }						// end if valid dbc
    cdata = NULL;				// nullify the cstring
    depPtr = dep_first(symtab[i].data->dep_root);		// get first dependent
    while (depPtr != ST_DEPEND_NULL)		// while dependents exist
    //{ partab.src_var.name.var_qu = symtab[i].varnam.var_qu; // init var name
    { partab.src_var.name.var_xu = symtab[i].varnam.var_xu; // init var name
      partab.src_var.uci = UCI_IS_LOCALVAR;	// init uci as LOCAL
      partab.src_var.slen = depPtr->keylen;	// init subscript length
      partab.src_var.volset = 0;		// init volume set      
      bcopy(depPtr->bytes, partab.src_var.key, depPtr->keylen); // init key
      cdata = (cstring *) &dump[0];		// get into a cstring
      cdata->len = UTIL_String_Mvar(&partab.src_var, // get var name
        cdata->buf, 255);			// dump dependent block
      cdata->buf[cdata->len++] = '=';		// tack on an equal sign
      s = SQ_Write(cdata);			// dump var name =
      if (s < 0) return s;			// die on error
      j = (int) depPtr->keylen;			// find key length
      if ((j&1)!=0) j++;			// up it to next even boudary
      s = SQ_Write((cstring *) &depPtr->bytes[j]); // write out the data
      if (s < 0) return s;			// return if error occured
      s = SQ_WriteFormat(SQ_LF);		// write a line feed
      if (s < 0) return s;			// die on error
      depPtr = dep_next(depPtr);			// get next if any
    }						// end while dependents exist
  }						// end for all symtab entries
  return 0;					// finished successfully
}						// end function ST_Dump

//****************************************************************************
short ST_QueryD(mvar *var, u_char *buf)		// get next key and data
// Return next key in supplied mvar and data at buf
{
  int ptr1;					// position in symtab
  cstring *cdata;				// temporary data access
  ST_depend *current = ST_DEPEND_NULL;		// active pointer
  int i;					// generic counter
 
  if (var->volset)				// if by index
  { ptr1 = ST_LocateIdx(var->volset - 1);	// get it this way
  }
  else						// no volset, use name
  //{ ptr1 = ST_Locate(var->name.var_qu);       // locate the variable by name
  { ptr1 = ST_Locate(&var->name.var_xu);        // locate the variable by name
  }
  buf[0] = '\0';				// JIC
  if (ptr1 < 0)
  { return -(ERRM6);				// not found
  }
  if (symtab[ptr1].data == ST_DATA_NULL)
  { return -(ERRM6); 				// no data, err
  }
  current = dep_bound(symtab[ptr1].data->dep_root, var->key, var->slen,
                      0, NULL);
  if (current && current->keylen == var->slen &&
      dep_prefix(current, var->key, var->slen))
    current = dep_next(current);
  if (current == ST_DEPEND_NULL)		// if no more deps
  { return -(ERRZ55+ERRMLAST);			// out of data, err
  }						// end if no more deps

  bcopy(current->bytes, var->key, current->keylen); // set up mvar
  var->slen = current->keylen;			// key and len
  i = (int) current->keylen;			// get key length
  if ((i&1)!=0) i++;				// up it to next even boundary
  cdata = (cstring *) &(current->bytes[i]);	// convert to cstring
  return mcopy(cdata->buf, buf, cdata->len);	// get data into buf
}						// end ST_QueryD

//****************************************************************************
short ST_DumpV(mvar *global)
// copy all variables in as subscripts to specified global.
{
  int i;					// generic counter
  int j;					// generic counter
  short s;					// for functions
  short gslen, gnsubs;				// global slen save value
  u_char gks[255];
  cstring *cdata;				// variable data gets dumped
  u_char dump[1024];				// variable name gets dumped
  ST_depend *depPtr = ST_DEPEND_NULL;		// active dependent ptr

  cdata = (cstring *) dump;			// make it a cstring
  partab.src_var.uci = UCI_IS_LOCALVAR;		// init uci as LOCAL
  partab.src_var.volset = 0;			// init volume set
  gslen  = global->slen;			// save original sub length
  gnsubs = global->nsubs;
  bcopy(global->key, gks, global->slen);	// save original key
  for (i = 0; i<= ST_MAX-1; i++)		// for each entry in ST
  { if (symtab[i].data == ST_DATA_NULL) continue; // get out if nothing to dump
    if (symtab[i].varnam.var_cu[0] == '$') continue; // no $ vars
    //if (symtab[i].varnam.var_qu == 0) continue;// ensure something there
    //partab.src_var.name.var_qu = symtab[i].varnam.var_qu; // init var name
    if (X_Empty(symtab[i].varnam.var_xu)) continue;// ensure something there
    partab.src_var.name.var_xu = symtab[i].varnam.var_xu; // init var name
    partab.src_var.slen = 0;			// init subscript length
    if (symtab[i].data->dbc != -1)		// if data exists
    { s = UTIL_String_Mvar(&partab.src_var, cdata->buf, 255);
      cdata->len = s;
      bcopy(gks, global->key, gslen);		// restore initial key
      global->slen  = gslen;			// restore initial length
      global->nsubs = gnsubs;
      s = UTIL_Key_BuildEx(global, cdata, &global->key[gslen]);
      if (s < 0) return s;                      // got an error
      global->slen = global->slen + s;          // set rest of global key&len
      s = DB_Set(global, (cstring *) &(symtab[i].data->dbc)); // try to set it
      if (s == -ERRM75)				// if string too long
      { j = symtab[i].data->dbc;		// save this
        symtab[i].data->dbc = 900;		// that's enuf
	s = DB_Set(global, (cstring *) &(symtab[i].data->dbc)); // try again
	symtab[i].data->dbc = j;		// restore this
      }
    }						// end if data exists
    depPtr = dep_first(symtab[i].data->dep_root);		// get first dependent
    while (depPtr != ST_DEPEND_NULL)		// while dependents exist
    { partab.src_var.slen = depPtr->keylen;	// init subscript length
      bcopy(depPtr->bytes, partab.src_var.key, depPtr->keylen); // init key
      cdata = (cstring *) &dump[0];		// get it into a cstring
      s = UTIL_String_Mvar(&partab.src_var, cdata->buf, 255);
      cdata->len = s;
      j = (int) depPtr->keylen;			// find key length
      if ((j&1)!=0) j++;			// up it to next even boudary
      bcopy(gks, global->key, gslen);		// restore initial key
      global->slen  = gslen;			// restore initial length
      global->nsubs = gnsubs;
      s = UTIL_Key_BuildEx(global, cdata, &global->key[gslen]);
      if (s < 0) return s;                      // got an error
      global->slen = global->slen + s;          // set up global key
      s = DB_Set(global, (cstring *) &depPtr->bytes[j]); // try to set it
      if (s < 0) return s;

      depPtr = dep_next(depPtr);			// get next if any
    }						// end while dependents exist
  }						// end for all symtab entries
  return 0;					// finished successfully
}						// end function DumpV

//****************************************************************************
short ST_KillAll(int count, var_u *keep)
{ return ST_KillAllEx(count, keep, KILL_ALL);
}

short ST_KillAllEx(int count, var_u *keep, int what)
// kill all local variables except those whose names appear in var_u *keep
{ 
  int i;					// generic counter
  int j;					// generic counter

  partab.src_var.uci = UCI_IS_LOCALVAR; 	// init uci as LOCAL
  partab.src_var.slen = 0;			// init subscript length
  partab.src_var.volset = 0;			// init volume set
  for (i = 0; i <= ST_MAX-1; i++)		// for each entry in ST
  { if ((symtab[i].varnam.var_cu[0] == '$') ||
        (symtab[i].varnam.var_cu[0] == '\0'))
      continue;					// dont touch $ vars
    if (symtab[i].data == ST_DATA_NULL) continue; // ditto if it's undefined
    for (j = 0; j < count; j++)			// scan the keep list
      //if (symtab[i].varnam.var_qu == keep[j].var_qu) // if we want it
      if (X_EQ(symtab[i].varnam.var_xu, keep[j].var_xu)) // if we want it
	break;					// quit the loop
    if (j < count) continue;			// continue if we want it
    //partab.src_var.name.var_qu = symtab[i].varnam.var_qu; // init varnam
    partab.src_var.name.var_xu = symtab[i].varnam.var_xu; // init varnam
    ST_KillEx(&partab.src_var, what);		// kill what is needed
  }						// end for all in symtab
  return 0;					// finished OK
}						// end ST_KillAll

//***************************************************************************
//short ST_SymAtt(chr_q var)
short ST_SymAtt(chr_x *var)
// Locate variable 'var' - create the symtab entry if it doesn't exist.
// Increment usage.
// If ST_data block does not exits, create it.
// Return the symtab entry number or negative error number
{ short pos;					// position in symtab
  pos = ST_Create(var);				// locate/create variable
  if (pos >= 0) symtab[pos].usage++;		// if ok, increment usage
  return pos;					// return whatever we found
}

//***************************************************************************
void ST_SymDet(int count, short *list)
// For each symtab entry in list (ignoring those that are -1),
// decrement usage.  Remove the entry if it is undefined.
{ int i;					// a handy int
  for (i = 0; i < count; i++)			// for all supplied vars
  { if (list[i] >= 0)				// if this got attached
    { symtab[list[i]].usage--; 			// decrement usage
      if (symtab[list[i]].usage > 0)
      { continue;				// still NEWed or whatever
      }
      if (symtab[list[i]].data != NULL)		// data?
      { if (symtab[list[i]].data->dbc != VAR_UNDEFINED)
	{ continue;
	}
	if (symtab[list[i]].data->dep_root != NULL)
	{ continue;
	}
	mv1free(symtab[list[i]].data);		// free the data block
	symtab[list[i]].data = NULL;		// and remember this
      }
      if (symtab[list[i]].data == NULL)		// no data?
      //{ ST_Free(symtab[list[i]].var_q);	// not in use - free it
      { ST_Free(&symtab[list[i]].var_x);	// not in use - free it
      }
    }
  }
  mv1free(list);				// dump the memory
  return;
}						// end function ST_SymDet

//***************************************************************************
short ST_SymGet(short syment, u_char *buf)
// get local data - symtab entry number provided
{ if (symtab[syment].data == ST_DATA_NULL)	// if no data (undefined)
  { return -ERRM6;				// complain
  }
  if (symtab[syment].data->dbc == VAR_UNDEFINED)
  { return -ERRM6;				// complain
  }
  return mcopy(symtab[syment].data->data, buf, 	// go to the data and
               symtab[syment].data->dbc);	// copy data (if any)
}						// end function ST_SymGet

//***************************************************************************
short ST_SymSet(short pos, cstring *data)
// set local scalar by symbol-table slot (including indexed FOR variables)
{
  mvar var;
  short ret;
  var.slen = 0;
  ret = ST_SetEx(pos, &var, data);
  return ret < 0 ? ret : 0;
}

//***************************************************************************
short ST_SymKill(short pos)
// kill a local var - symtab entry number provided
{
  if (symtab[pos].data != ST_DATA_NULL)
  {
    ST_ClearDeps(symtab[pos].data);
    if (symtab[pos].data->attach < 2)		// if no more attached
    { mv1free(symtab[pos].data);		// free data block
      symtab[pos].data = ST_DATA_NULL;		// clear the pointer
    }
  }
  if (symtab[pos].usage < 1)			// any NEWs etc?
  //{ ST_Free(symtab[pos].var_q);		// no - dong it
  { ST_Free(&symtab[pos].var_x);		// no - dong it
  }
  return 0;					// and exit
}
