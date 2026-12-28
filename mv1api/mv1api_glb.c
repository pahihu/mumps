// File: mumps/mv1api/mv1api_glb.c
//
// MV1 Connection API library

/*      Copyright (c) 2016
 *      Andras Pahi.  All rights reserved.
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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <errno.h>
#include "mumps.h"
#include "proto.h"
#include "mv1api.h"

extern mvar db_var;


static
short Resolve_UCI_VOLSET(MV1DB *hnd, MV1VAR* var)
{
  int i;

  if (var->resolved_uci_volset)
    return 0;

  var->var_m.volset = 0;
  var->var_m.uci = 0;

  if (!X_Empty(var->volset))
  { for (i = 0; i < MAX_VOL; i++)
    { if (SHM_GET(shm_vols[i]->vollab_ref) == NULL)
        return -ERRM26;
      if (X_EQ(SHM_GET(shm_vols[i]->vollab_ref)->volnam.var_xu, var->volset))
        break;
    }
    if (i == MAX_VOL)
      return -ERRM26;
    var->var_m.volset = i + 1;
  }
  if (0 == var->var_m.volset)
    var->var_m.volset = partab.jobtab->vol;

  if (!X_Empty(var->env))
  { for (i = 0; i < UCIS; i++)
      if (X_EQ(SHM_GET(shm_vols[var->var_m.volset-1]->vollab_ref)->uci[i].name.var_xu,
               var->env))
        break;
    if (i == UCIS)
      return -ERRM26;
    var->var_m.uci = i + 1;
  }
  if (0 == var->var_m.uci)
    var->var_m.uci = hnd->env_num;

  var->resolved_uci_volset = 1;

  return 0;
}


#define MV1_INVALID_UCI         -1
#define MV1_INVALID_VOLSET      -2

static
int Resolve_Subs(MV1DB *hnd, MV1VAR *var)
{
  short s;
  int i, cnt;
  label_block *vollab;
  mvar *var_m;
  u_char tmp[256];

  if (var->var_m.uci-1 >= UCIS)
    return MV1_INVALID_UCI;

  if (var->var_m.volset-1 >= MAX_VOL)
    return MV1_INVALID_VOLSET;

  var_m = &var->var_m;
  vollab = SHM_GET(shm_vols[var_m->volset-1]->vollab_ref);
  bcopy(&vollab->volnam.var_xu, &var->volset, MAX_NAME_BYTES);
  bcopy(&vollab->uci[var_m->uci-1].name.var_xu, &var->env, MAX_NAME_BYTES);
  var->resolved_uci_volset = 1;
  
  // extract subscript pos/len
  var->var_m.nsubs = 0;
  for (i = 0; i < var_m->slen; )
  { cnt = 0;
    s = UTIL_Key_Extract(&var_m->key[i], &tmp[0], &cnt);
    if (s < 0)
      return s;
    var->var_m.subspos[var->var_m.nsubs] = i;
    var->var_m.nsubs++;
    i += cnt;
    var->var_m.subspos[var->var_m.nsubs] = i;
  }

  return 0;
}


int mv1_global_get(MV1DB *hnd, MV1VAR *var, u_char *val, int *len)
{
  short s;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  s = DB_Get(&var->var_m, val);
  if (s < 0)
    return s;

  *len = s;

  return 0;
}


int mv1_global_get_long(MV1DB *hnd, MV1VAR *var, long *val)
{
  short s;
  cstring cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  s = DB_Get(&var->var_m, &cstr.buf[0]);
  if (s < 0)
    return s;

  cstr.buf[s] = '\0';
  *val = atol((char *) &cstr.buf[0]);

  return 0;
}


int mv1_global_set(MV1DB *hnd, MV1VAR *var, u_char *val, int len)
{
  short s;
  cstring cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  if (0 == len)
    len = strlen((char*) val);

  bcopy(val, &cstr.buf[0], len);
  cstr.len = len;
  s = DB_Set(&var->var_m, &cstr);
  if (s < 0)
    return s;

  return 0;
}


int mv1_global_set_cstr(MV1DB *hnd, MV1VAR *var, cstring *cstr)
{
  short s;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  s = DB_Set(&var->var_m, cstr);
  if (s < 0)
    return s;

  return 0;
}


int mv1_global_set_long(MV1DB *hnd, MV1VAR *var, long val)
{
  u_char tmpstr[32];
  cstring *cstr;

  cstr = (cstring *) &tmpstr[0];
  cstr->len = sprintf((char *) &cstr->buf[0], "%ld", val);
  return mv1_global_set_cstr(hnd, var, cstr);
}


int mv1_global_set_null(MV1DB *hnd, MV1VAR *var)
{
  short s;
  short len;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  len = 0;
  s = DB_Set(&var->var_m, (cstring *) &len);
  if (s < 0)
    return s;

  return 0;
}


int mv1_global_kill(MV1DB *hnd, MV1VAR *var)
{
  short s;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  return DB_Kill(&var->var_m);
}


int mv1_global_data(MV1DB *hnd, MV1VAR *var, int *dval)
{
  short s;
  u_char tmpstr[16];
  cstring *cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  cstr = (cstring *) &tmpstr[0];
  s = DB_Data(&var->var_m, &cstr->buf[0]);
  if (s < 0)
    return s;

  cstr->buf[s] = '\0';
  *dval = atol((char*) &cstr->buf[0]);

  return 0;
}


static
int Key_Backwards_Fix(MV1VAR *var, int dir)
{
  int i;

  i = -1;                                               // fix for backwards
  if (-1 == dir)
  { i = var->var_m.slen;
    if ((var->var_m.key[i-1] == '\0') &&
        (var->var_m.key[i-2] == '\0'))
    { i -= 2;
      var->var_m.key[i] = '\377';
    }
  }

  return i;
}


int mv1_global_order(MV1DB *hnd, MV1VAR *var, int dir,
                u_char *sibling, int *len)
{
  short s;
  int i;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

#if 0
  fprintf(stderr,"var_m.name   = %s\r\n", &var->var_m.name.var_xu);
  fprintf(stderr,"var_m.uci    = %d\r\n", var->var_m.uci);
  fprintf(stderr,"var_m.volset = %d\r\n", var->var_m.volset);
  fprintf(stderr,"var_m.slen   = %d\r\n", var->var_m.slen);
  fprintf(stderr,"var_m.key    = [");
  for (i = 0; i < var->var_m.slen; i++)
    fprintf(stderr," %02x", var->var_m.key[i]);
  fprintf(stderr, "]\r\n");
#endif

  i = Key_Backwards_Fix(var, dir);
  s = DB_Order(&var->var_m, sibling, dir);
  if (s < 0)
    goto exit;

  *len = s;
  s = 0;

exit:
  if (-1 != i)                                          // unfix
    var->var_m.key[i] = '\0';

  return s;
}


int mv1_global_query(MV1DB *hnd, MV1VAR *var, int dir, MV1VAR *next)
{
  short s;
  int i;
  u_char tmpstr[1024];
  cstring *cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  i = Key_Backwards_Fix(var, dir);
  cstr = (cstring *) &tmpstr[0];
  s = DB_Query(&var->var_m, &cstr->buf[0], dir, 0);
  if (s < 0)
    goto exit;

  bcopy(&db_var, next, sizeof(mvar));
  s = Resolve_Subs(hnd, next);

exit:
  if (-1 != i)                                          // unfix
    var->var_m.key[i] = '\0';

  return s;
}


int mv1_global_lock(MV1DB *hnd, MV1VAR *var, int incr, int timeout)
{
  short s;
  u_char tmpstr[1024];
  cstring *cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  cstr = (cstring *) &tmpstr[0];
  s = UTIL_mvartolock(&var->var_m, &cstr->buf[0]);
  if (s < 0)
    return s;

  cstr->len = s;
  return incr ? LCK_Add(1, cstr, timeout, 0) : LCK_Old(1, cstr, timeout, 0);
}


int mv1_global_unlock(MV1DB *hnd, MV1VAR *var)
{
  short s;
  u_char tmpstr[1024];
  cstring *cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  cstr = (cstring *) &tmpstr[0];
  s = UTIL_mvartolock(&var->var_m, &cstr->buf[0]);
  if (s < 0)
    return s;

  cstr->len = s;
  return LCK_Sub(1, cstr, 0);
}


int mv1_global_zincrement_cstr(MV1DB *hnd, MV1VAR *var, cstring *incr, u_char *res, int *reslen)
{
  short s;
  u_char tmpstr[128];
  cstring *cstr;

  s = Resolve_UCI_VOLSET(hnd, var);
  if (s < 0)
    return s;

  cstr = (cstring *) &tmpstr[0];
  s = Dzincrement2(cstr, &var->var_m, incr);
  if (s < 0)
    return s;

  if (res)
  { bcopy(&cstr->buf[0], res, s);
    *reslen = s;
  }

  return 0;
}


int mv1_global_zincrement(MV1DB *hnd, MV1VAR *var, u_char *incr, int incrlen, u_char *res, int *reslen)
{
  u_char tmpstr[128];
  cstring *cstr;

  if (0 == incrlen)
    incrlen = strlen((char *) incr);

  if (incrlen > 63)
    return EINVAL;

  cstr = (cstring *) &tmpstr[0];
  bcopy(incr, &cstr->buf[0], incrlen);
  return mv1_global_zincrement_cstr(hnd, var, cstr, res, reslen);
}


int mv1_global_zincrement_long(MV1DB *hnd, MV1VAR *var, long incr, long *res)
{
  short s;
  u_char tmpstr[32];
  cstring *cstr;
  u_char tmpres[128];
  int reslen;

  cstr = (cstring *) &tmpstr[0];
  cstr->len = sprintf((char *) &cstr->buf[0], "%ld", incr);
  reslen = 0;
  s = mv1_global_zincrement_cstr(hnd, var, cstr, &tmpres[0], &reslen);

  if (s < 0)
    return s;

  if (res)
  { tmpres[reslen] = '\0';
    *res = atol((char *) &tmpres[0]);
  }

  return s;
}



