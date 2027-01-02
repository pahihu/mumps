// File: mumps/database/db_main.c
//
// module database - Main Database Functions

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
#include <fcntl.h>					// for file stuff
#include <time.h>					// for gbd stuff
#include <ctype.h>					// for gbd stuff
#include <errno.h>					// errno
#include <sys/types.h>                                  // for semaphores
#include <sys/ipc.h>				        // for semaphores
#include <sys/sem.h>				        // for semaphores
#include "mumps.h"					// standard includes
#include "database.h"
#include "tp.h"				        // database protos
#include "proto.h"
#include "rbuf.h"					// standard prototypes
#include "error.h"					// error strings
#include "dgp_database.h"				// DGP database


int curr_locks[MAX_VOL + 1];				// GLOBAL locks
mvar db_var;						// local copy of var
int volnum;                                             // current volume

gbd *blk[MAXTREEDEPTH];				        // current tree
int level;                                              // level in above
                                                        // 0 = global dir
u_int rekey_blk[MAXREKEY];			        // to be re-keyed
int   rekey_lvl[MAXREKEY];			        // from level

int Index;                                              // Index # into above
cstring *chunk;						// chunk at Index
cstring *record;					// record at Index
                                                        // points at dbc
u_char keybuf[260];					// for storing keys
u_short *idx;						// for Indexes
int *iidx;                                              // int ver of Index

int writing;						// set when writing
int wanna_writing;                                      // 
int gbd_local_state;					// local buffering

//-----------------------------------------------------------------------------
// Function: ROU_Process
// Descript: Call entry in systab->tt[tti].to_global.var_cu routine
//           with var passed as string, and buf/buflen passed as
//           reference.
// Input(s): Pointer to entry, trantab index, var, buf/buflen.
//              buf/buflen - buflen is -1, when output only
// Return:   0 -> Ok, negative MUMPS error
//
short ROU_Process(char *entry,
                  short tti,
                  mvar *var,
                  u_char *buf,
                  short buflen)
{ short s;
  char tmp[1024];

  s = UTIL_String_Mvar(var, (u_char *) &tmp[0], 9999);
  if (s < 0)
    return s;
  return -(ERRMLAST+ERRZ52);                            // not implemented yet
}

//-----------------------------------------------------------------------------
// Function: Copy2local
// Descript: Copy passed in mvar to db_var, adjusting volset and uci
//	     The local copy of the mvar, db_var, is then used by all
//	     other database code.  Only DB_QueryD uses the original.
//	     DB_Compress also updates the original so that it can be watched.
// Input(s): Pointer to mvar to copy from
// Return:   0 -> Ok, negative MUMPS error, 0< ROU proc
//
// Note:     No locks are held at this stage.
//

void BAD_MVAR()
{
  int flag = 1;
  return;
}


// NB. ha rtn eleje ":", akkor nem kell meghivni, mint rutint
short Copy2local(mvar *var, char *rtn)
{ int i;						// a handy int
  char msg[128];

#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"=== %s\r\n", rtn);
#endif
  partab.jobtab->grefs++;				// count global ref
  for (i = 0; i < MAXTREEDEPTH; blk[i++] = NULL);	// clear blk[]
  if (curr_lock)
  { sprintf(msg,"Copy2local: curr_lock != 0 [%s]", rtn);
    mv1_panic(msg);
  }
  curr_lock = 0;					// ensure this is clear
  writing = 0;						// assume reading
  wanna_writing = 0;
  level = -1;						// no claimed gbds yet
  bcopy(var, &db_var, MVAR_SIZE+var->slen);	        // copy the data
  if (db_var.volset == 0)				// if volset is zero
  { db_var.volset = partab.jobtab->vol;			// get current volset
  }
  ASSERT(0 < db_var.volset);
  if (db_var.volset > MAX_VOL)				// within limits?
  { return (-ERRM26);					// no - error
  }
  if (SHM_GET(shm_vols[db_var.volset-1]->vollab_ref) == NULL)	// is it mounted?
  { return (-ERRM26);					// no - error
  }
  if (db_var.uci == 0)					// uci specified?
  { if (db_var.name.var_cu[0] == '%')
    { db_var.uci    = 1;					// MGR
      db_var.volset = 1;
    }
    else
    { db_var.uci = partab.jobtab->uci;			// or current
    }
  }
  if (db_var.uci > UCIS)
  { return (-ERRM26);					// too big
  }

  if ((var->volset == 0) &&                             // no vol or uci
      (var->uci == 0) &&		
      (systab->tt.ntab))                                //   and has translation
  { // look up the qualified ^[UCI,VOL]VAR, so translation can be per UCI
    i = UTIL_TTFind(&systab->tt, &db_var, &db_var);
    if (i > 0)                                          // routine spec?
      return i;
  }							// end trantab lookup

  if (SHM_GET(shm_vols[db_var.volset-1]->vollab_ref)->
      uci[db_var.uci-1].name.var_cu[0] == '\0')		// does uci exits?
  { return (-ERRM26);					// no - error
  }
  if ((db_var.name.var_cu[0] == '%') &&			// if a %global
      (db_var.uci != 1) && (db_var.volset != 1))	// and uci,vol is not 1
  { return (-ERRM26);					// error
  }
  volnum = db_var.volset;				// save this for ron
  ASSERT(0 < volnum);
  ASSERT(volnum <= MAX_VOL);

  if (shm_vols[volnum - 1]->flags & VOL_PROTECT)	// protected ?
  { return -(ERRZ92 + ERRMLAST);			//   exit on error
  }

#ifdef MV1_CHKSUBS
  if (db_var.nsubs != 255)
  { int actsubs;
    UTIL_Key_Chars_In_Subs((char *)db_var.key, (int)db_var.slen,
                           255, &actsubs, NULL);
    if (db_var.nsubs != actsubs)
      BAD_MVAR();
    ASSERT(db_var.nsubs == actsubs);
  }
#endif
  return 0;						// else return ok
}

//-----------------------------------------------------------------------------
// Function: DB_Get
// Descript: Locate and return data described in passed in mvar
// Input(s): Pointer to mvar to get
//	     Pointer to buffer for data
// Return:   String length -> Ok, negative MUMPS error
//

short DB_Get(mvar *var, u_char *buf)	                // get global data
{ return DB_GetEx(var, buf, 0, 0);
}

short DB_GetEx(mvar *var, 				// get global data
	       u_char *buf, int wrlock, 
	       int old_stat)
{ short s;						// for returns
  int i;                                                // handy int

  // NB. $ZINCR requests wrlock, Copy2local() is done in Dzincrement2()
  s = wrlock ? old_stat : Copy2local(var,"GET");
  if (s < 0)
  { return s;						// exit on error
  }
  if (s > 0 && tp_level)				// translated global
    return -(ERRZ101+ERRMLAST);				//   not in a transaction
  if (tp_level && (i = TPG_Intercept()) != 0)		// in a transaction
  { int handled;
    if (i < 0) return -(ERRZ101+ERRMLAST);		// remote volume
    s = TPG_Get(buf, &handled);				// private changes first
    if (handled) return s;
    wrlock = 0;						// no lock for $ZINCREMENT
    s = 0;
  }
  if (s > 0)						// ROU process
  { s--;						// point at trantab ent
    // This code needs to invoke XXX^ systab->tt[s].to_global.var_cu
    // as a routine where XXX is GET (this example), SET, KILL etc
    // with mvar *var converted to cstring as arg1 and buf as
    // argument 2 passed by reference.
    //
    // This code must then be copied to all 10 other calls to Copy2local
    //
    return ROU_Process("GET", s, var, buf, -1);
  }
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbget); // update stats
  if (shm_vols[volnum - 1]->local_name[0])		// remote VOL ?
  { s = wrlock ? RB_PASS : RB_Get(volnum - 1, &db_var, buf);
    return s != RB_PASS ? s : DGP_Get(volnum - 1, &db_var, buf);
  }

  if (wrlock)
  { LB_Clear();
    writing = 1;
    while (!curr_lock && systab->delaywt)                             //   or delay WRITEs
    { i = Sleep(5);					// wait a bit
      if (partab.jobtab->attention)
      { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
        return -(ERRMLAST+ERRZ51);			// for <Control><C>
      }
    }							// end writelock check
    Ensure_GBDs(0);
    s = DB_WriteGuard();
    if (s < 0) { SemOp(SEM_GLOBAL, -curr_lock); return s; }
  }

  s = Get_data(0);			                // attempt to get it
  if (s >= 0)						// if worked
  { if (bcmp("$GLOBAL\0", &db_var.name.var_cu[0], 8) == 0) // if ^$G
    { s = itocstring(buf, *(u_int *) record);		// block number
    }
    else
    {                                                   // copy the data
      s = buf ? mcopy(record->buf, buf, record->len) : record->len;
    }
  }
  if (curr_lock)		                        // if locked
  { if ((0 == wrlock) ||
        (wrlock && (s < 0) && (s != -(ERRM7))))
    SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return s;						// return the count
}

//-----------------------------------------------------------------------------
// Function: DB_SetLong
// Descript: Set long data (>32K) in mvar
// Input(s): Pointer to mvar to set
//           Length of data
//	     Pointer to buffer for data
// Return:   String length -> Ok, negative MUMPS error
//
// Data is stored as
//    ^G=N (number of chunks)
//    ^G(0)=length of data
//    ^G(1)=data chunk 1
//    ...
//    ^G(N)=data chunk N

int DB_SetLong(mvar *var, int len, u_char *data)
{ u_char var_nsubs, var_slen;                           // var #subs, subs len
  int chunk_size;                                       // chunk size
  cstring cptr;                                         // temporary storage
  int i, n, nchunks;                                    // handy ints
  short s;                                              // status

  var_nsubs = var->nsubs;                               // save nsubs, slen
  var_slen  = var->slen;
  chunk_size = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size * 9) / 10;
                                                        // 90% of block size

  if (len < chunk_size)                                 // if data fits
  { bcopy(data, &cptr.buf[0], len);                     // copy to local
    cptr.len = len;                                     //   buffer
    return DB_Set(var, &cptr);                          // set as short
  }

  cptr.len = itocstring(&cptr.buf[0], 0);               // store length at 0
  s = UTIL_Key_BuildEx(var, &cptr, &var->key[var_slen]);// append "0" to key
  if (s < 0)                                            // check error
  { goto ErrOut;
  }
  var->slen = var_slen + s;                             // adjust key length
  cptr.len = itocstring(&cptr.buf[0], len);             // cvt len to string
  s = DB_Set(var, &cptr);                               // set in DB
  if (s < 0)                                            // check error
  { goto ErrOut;
  }

  i = len; nchunks = 0;
  while (0 < i)
  { var->nsubs = var_nsubs;                             // reset var
    var->slen  = var_slen;
    cptr.len = itocstring(&cptr.buf[0], ++nchunks);     // add chunk to key
    s = UTIL_Key_BuildEx(var, &cptr, &var->key[var_slen]);
    if (s < 0)                                          // check error
    { goto ErrOut;
    }
    var->slen = var_slen + s;                           // adjust key length
    n = chunk_size;                                     // cpy chunk_size bytes
    if (i < n)                                          //   OR i
    { n = i;                                            //   whatever is less
    }
    bcopy(data, &cptr.buf[0], n);                       // copy n bytes
    cptr.len = n;
    s = DB_Set(var, &cptr);                             // set chunk
    if (s < 0)                                          // check error
    { goto ErrOut;
    }
    i -= n; data += n;                                  // advance input ptr
  }
  var->nsubs = var_nsubs;                               // reset var
  var->slen  = var_slen;
  cptr.len = itocstring(&cptr.buf[0], nchunks);         // cvt #chunks to string
  s = DB_Set(var, &cptr);                               // store #chunks at var
  if (s < 0)                                            // check error
  { goto ErrOut;
  }
  return len;
ErrOut:
  var->nsubs = var_nsubs;                               // reset var
  var->slen  = var_slen;
  DB_Kill(var);                                         // clean-up data
  return s;
}

//-----------------------------------------------------------------------------
// Function: DB_GetLong
// Descript: Get long data (>32K) in mvar (see DB_SetLong)
// Input(s): Pointer to mvar to get
//	     Pointer to buffer for data
// Return:   String length -> Ok, negative MUMPS error

int DB_GetLong(mvar *var, u_char *buf)
{ u_char var_nsubs, var_slen;                           // var #subs,subs len
  int i, nchunks, len;                                  // handy ints
  cstring cptr;                                         // temporary storage
  short s;                                              // status

  var_nsubs = var->nsubs;                               // save nsubs, slen
  var_slen  = var->slen;

  s = Ddata(&cptr.buf[0], var);                         // any subscripts?
  if (s < 0)                                            // check error
  { goto ErrOut;
  }
  cptr.buf[s] = '\0'; cptr.len = s;                     // null terminate
  i = atoi((char *)&cptr.buf[0]);
  if (i < 10)                                           // no subscripts
  { // fprintf(stderr,"DB_GetLong: no subscripts\r\n");
    return DB_Get(var, buf);                            // get short
  }

  cptr.len = itocstring(&cptr.buf[0], 0);               // get length at 0
  s = UTIL_Key_BuildEx(var, &cptr, &var->key[var_slen]);// append "0" to key
  if (s < 0)                                            // check error
  { goto ErrOut;
  }
  var->slen = var_slen + s;                             // adjust key length
  s = DB_Get(var, &cptr.buf[0]);                        // get length
  if (s < 0)
  { goto ErrOut;
  }
  cptr.buf[s] = '\0'; cptr.len = s;                     // null terminate
  len = atoi((char *)&cptr.buf[0]);                     // cvt length
  // fprintf(stderr,"DB_GetLong: len = %d\r\n",len);
  if (NULL == buf)                                      // no buf?
  { var->nsubs = var_nsubs;                             // reset var
    var->slen  = var_slen;
    return len;                                         //   just return len
  }

  var->nsubs = var_nsubs;                               // reset var
  var->slen  = var_slen;
  s = DB_Get(var, &cptr.buf[0]);                        // get #chunks
  if (s < 0)                                            // check error
  { goto ErrOut;
  }
  cptr.buf[s] = '\0'; cptr.len = s;                     // null terminate
  nchunks = atoi((char *)&cptr.buf[0]);                 // cvt nchunks
  // fprintf(stderr,"DB_GetLong: nchunks = %d\r\n",nchunks);

  i = 1; len = 0;
  while (i <= nchunks)                                  // read all chunks
  { var->nsubs = var_nsubs;                             // reset var
    var->slen  = var_slen;
    cptr.len = itocstring(&cptr.buf[0], i);             // add chunk to key
    s = UTIL_Key_BuildEx(var, &cptr, &var->key[var_slen]);
    if (s < 0)                                          // check error
    { goto ErrOut;
    }
    var->slen = var_slen + s;                           // adjust key length
    s = DB_Get(var, buf);                               // get chunk data
    if (s < 0)                                          // check error
    { goto ErrOut;
    }
    buf += s; len += s;                                 // advance out buffer
    i++;
  }
  // fprintf(stderr,"DB_GetLong: returned %d\r\n",len);
  var->nsubs = var_nsubs;                               // reset var
  var->slen  = var_slen;
  return len;
ErrOut:
  var->nsubs = var_nsubs;                               // reset var
  var->slen  = var_slen;
  return s;                                             // return status
}

//-----------------------------------------------------------------------------
// Updates are sent to the replicas BEFORE taking the global write lock, so
// that a slow replica does not block readers. SEM_REPL, held from the send
// until the local update, keeps the replicas in the same order as the primary.
// Daemons forward only cascaded messages, the same way, so they answer the
// sender after their own replicas did.

// Return: 0 - not journaled, 1 - journaled but no such global yet,
//         2 - journaled global, <0 error
short DB_ReplJournaled(void)
{ short s;
  short res = 2;
  u_int flags;

  if ((0 == SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_available) ||
      (0 == SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_requested))
    return 0;
  SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0;  // read the directory
  s = Get_data(0);
  if ((s < 0) && (s != -ERRM7))
  { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
    return s;
  }
  flags = partab.jobtab->last_block_flags[volnum - 1];
  if ((s == -ERRM7) && (!level))                        // a new global ?
  { chunk = (cstring *) &iidx[idx[LOW_INDEX]];          // default flags
    record = (cstring *) &chunk->buf[chunk->buf[1] + 2];
    Allign_record();
    flags = ((u_int *) record)[1];
    res = 1;
  }
  if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
  return (flags & GL_JOURNAL) ? res : 0;
}

static short Set_locked(cstring *data, int has_wrlock)  // update db_var
{ short s;
  int i;

  writing = 1;						// say we are writing
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbset); // update stats
  if (!has_wrlock)                                      // has no WRITE lock ?
  { while (!curr_lock && systab->delaywt)                               //   or delay WRITEs
    { i = Sleep(5);					// wait a bit
      if (partab.jobtab->attention)
      { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
        return -(ERRMLAST+ERRZ51);			// for <Control><C>
      }
    }							
  }                                                     // end writelock check

  i = SHM_GET(shm_vols[volnum-1]->vollab_ref)->max_block >> 3;	// last map byte
  while (i)						// check from the end
  { if ((((u_char *) SHM_GET(shm_vols[volnum - 1]->map_ref))[i--]) == 0)
    { break;						// OK if byte is free
    }
  }

  if (!i)
  { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
    return -(ERRMLAST+ERRZ11);				// complain if failed
  }

  if (has_wrlock)					// has WRITE lock?
  { TX_NEXT;
  }
  s = Set_data(data, has_wrlock);		        // do the set

  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return s;						// return the result
}

// Return: 1 - SEM_REPL is held, *kind is DB_ReplJournaled()'s result
//         0 - nothing to replicate, <0 error
short DB_ReplBegin(short *kind)
{ int i;
  short s;

  *kind = 0;
  if (partab.daemon && (0 == partab.dgpREPL_SYSID))     // not cascaded
    return 0;
  for (i = 0; i < MAX_REPLICAS; i++)            // anyone to send to ?
  { if (0 == systab->replicas[i].connection[0])
      return 0;
    if (systab->replicas[i].enabled &&          // NB. never back to the sender
        !systab->replicas[i].optional &&        //   optional ones don't wait
        ((0 == partab.dgpREPL_SYSID) ||
         (systab->dgp_repl_clients[i] != partab.dgpREPL_SYSID)))
      break;
  }
  if (i == MAX_REPLICAS)
    return 0;
  *kind = DB_ReplJournaled();                   // unjournaled updates must
  if (*kind <= 0)                               //   not wait for the lock
    return *kind;
  if (tp_repl_held)                             // TCOMMIT has taken it
    return 1;
  s = SemOp(SEM_REPL, WRITE);
  if (s < 0) return s;
  *kind = DB_ReplJournaled();                   // may have changed meanwhile
  if (*kind < 0)
  { SemOp(SEM_REPL, -WRITE);
    return *kind;
  }
  return 1;
}


void DB_ReplEnd(short held)
{ if (held > 0 && !tp_repl_held)
    SemOp(SEM_REPL, -WRITE);
}


//-----------------------------------------------------------------------------
// Function: DB_Set
// Descript: Set data passed to location described in mvar passed
// Input(s): Pointer to mvar to set
//	     Pointer to cstring containing data
// Return:   String length -> Ok, negative MUMPS error
//

short DB_Set(mvar *var, cstring *data)    	        // set global data
{ return DB_SetEx(var, data, 0);
}

short DB_SetEx(mvar *var, cstring *data, int has_wrlock)// set global data
{ short s;						// for returns
  int i;						// a handy int
  short held = 0;                                       // replication order
  short kind = 0;

  LB_Clear();
  if (has_wrlock && tp_level && (TPG_Intercept() > 0)) // $ZINCREMENT in a TX
    return TPG_Set(data);
  if (!has_wrlock)                                      // no wrlock ?
  { s = Copy2local(var,"SET");			        //   get local copy
    if (s < 0)
    { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
      return s;						// exit on error
    }

    if (shm_vols[volnum - 1]->flags & VOL_RDONLY)	// read-only ?
    { return -(ERRZ93 + ERRMLAST);			//   exit on error
    }

    if (s > 0)
    { if (tp_level) return -(ERRZ101 + ERRMLAST);	// not in a transaction
      s--;                                              // point at trantab ent
      return ROU_Process("SET", s, var, &data->buf[0], data->len);
    }
    if (tp_level)					// in a transaction
    { s = TPG_Intercept();
      if (s < 0) return -(ERRZ101 + ERRMLAST);		// remote volume
      if (s > 0) return TPG_Set(data);			// private change
    }
    if (shm_vols[volnum - 1]->local_name[0])		// remote VOL ?
    { ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbset); // update stats
      return DGP_Set(volnum - 1, &db_var, data);
    }
    s = DGP_Barrier();                          // remote updates first
    if (s < 0)
    { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
      return s;
    }
  }
  i = 4 + db_var.slen + 2 + data->len;			// space reqd
  i = ((i + 3) >> 2) << 2;				// round it up
  i += 4;						// add Index
  if (i > (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size - BLK_HDR_SIZE)) // if too big
  { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
    return -ERRM75;					// return an error
  }
  if (!has_wrlock)                                      // $ZINC does it itself
  { held = DB_ReplBegin(&kind);
    if (held < 0) return held;
  }
  if (held)
  { s = 0;
    if (kind > 0)
      s = DGP_ReplSet(&db_var, data);                   // replicate SET
    if (s < 0)
    { DB_ReplEnd(held);
      return s;
    }
  }
  s = Set_locked(data, has_wrlock);
  DB_ReplEnd(held);
  return s;
}

//-----------------------------------------------------------------------------
// Function: DB_Data
// Descript: Return $DATA() for the passed in mvar
// Input(s): Pointer to mvar to check
//	     Pointer to buffer for return result (0, 1, 10 or 11)
//           Pointer to buffer for return value of mvar if defined
// Return:   String length -> Ok, negative MUMPS error
//

short DB_Data(mvar *var, u_char *buf)	          	// get $DATA()
{ return DB_DataEx(var, buf, 0);
}

short DB_DataEx(mvar *var, u_char *buf, cstring *dat)   // get $DATA()
{ short s;						// for returns
  cstring *original;                                  // record before Locate_next
  int i;						// a handy int

  s = Copy2local(var,"DATA");			        // get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  if (s > 0)
  { if (tp_level) return -(ERRZ101 + ERRMLAST);		// not in a transaction
    s--;                                                // point at trantab ent
    return ROU_Process("DATA", s, var, buf, -1);
  }
  if (tp_level)						// in a transaction
  { s = TPG_Intercept();
    if (s < 0) return -(ERRZ101 + ERRMLAST);		// remote volume
    if (s > 0) return TPG_Data(buf, dat);
  }
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbdat); // update stats
  if (shm_vols[volnum-1]->local_name[0])		// remote VOL ?
  { s = RB_Data(volnum-1, &db_var, buf, dat);
    return s != RB_PASS ? s : DGP_Data(volnum-1, &db_var, buf, dat);
  }
  // fprintf(stderr,"--- S:Get_data\r\n"); fflush(stderr);
restart:
  original = NULL;
  s = Get_data(0);					// attempt to get it
  // fprintf(stderr,"--- E:Get_data\r\n"); fflush(stderr);
  i = 1;						// assume data found
  if (s == -ERRM7)					// undefined global?
  { i = 0;						// yes - no data
    if (level == 0)					// check for global
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      buf[0] = '0';					// zero to return
      buf[1] = '\0';					// null terminated
      return 1;						// and exit
    }
  }
  else if (s < 0)					// if it failed
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return s;						// and exit
  }
  if ((i) && (dat))                                     // save value if dat
    original = record;                                // protected until unlock
  if ((!db_var.slen) && (!i))				// pointing at 1st
  { Index++;
  }
  if ((i) || (Index > SHM_GET(blk[level]->mem_ref)->last_idx))	// found or passed end
  { s = Locate_next(keybuf);				// get next record
    if (s == DB_RESTART)
    { s = DB_RestartRead();
      if (s < 0) return s;
      goto restart;
    }
    if (s == -ERRM7)					// any more?
    { if (original)
      { bcopy(original->buf, dat->buf, original->len);
        dat->len = original->len;
      }
      if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
      return itocstring(buf, i);			// return result
    }
    else if (s < 0)					// error?
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return s;						// and exit
    }
  }							// got next record
  if (((db_var.slen < keybuf[0]) &&			// if smaller key and
       (bcmp(&keybuf[1], db_var.key, db_var.slen) == 0)) || // a descendant?
       (!db_var.slen))
  { i += 10;						// add 10 to result
  }
  if (original)
  { bcopy(original->buf, dat->buf, original->len);
    dat->len = original->len;
  }
  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return itocstring(buf, i);				// return result
}

static short Kill_locked(int what)                      // remove db_var
{ short s;

  while (!curr_lock && systab->delaywt)                 //   or delay WRITEs
  { (void)Sleep(5);					// wait a bit
    if (partab.jobtab->attention)
    { return -(ERRMLAST+ERRZ51);			// for <Control><C>
    }
  }							// end writelock check
  wanna_writing = 1;
#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"--- S:Get_data KILL\r\n");
#endif
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbkil); // update stats
  s = Get_data(0);					// attempt to get it
#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"--- E:Get_data = %d KILL\r\n", s);
#endif
  if (((s == -ERRM7) && (level == 0)) ||		// if nosuch
      ((s < 0) && (s != -ERRM7)))			// or an error
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    if (s == -ERRM7)					// if undefined
    { s = 0;						// that is OK
    }
    return s;						// nothing to do
  }

  if ((s == -ERRM7) && (db_var.slen))			// if undefined
  { if (Index <= SHM_GET(blk[level]->mem_ref)->last_idx)		// and still in block

    { if ((db_var.slen > keybuf[0]) ||			// found smaller key
          (bcmp(&keybuf[1], db_var.key, db_var.slen)))	// not a descendant?
      { if (curr_lock)					// if locked
        { SemOp( SEM_GLOBAL, -curr_lock);		// release global lock
        }
        return 0;					// nothing to do
      }
    }							// end still in block
    else
    { s = Locate_next(keybuf);				// point at next block
      if (!s)						// found one
      { if ((db_var.slen > keybuf[0]) ||		// found smaller key
            (bcmp(&keybuf[1], db_var.key, db_var.slen))) // not a descendant?
        { s = -ERRM7;					// flag for later
        }
      }
      if (s < 0)					// no such or error
      { if (curr_lock)					// if locked
        { SemOp( SEM_GLOBAL, -curr_lock);		// release global lock
        }
	if (s == -ERRM7)
	{ s = 0;
	}
        return s;					// nothing to do
      }
    }
  }

  s = Kill_data_ex(what);				// do the kill

  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return s;						// return the result
}

//-----------------------------------------------------------------------------
// Function: DB_Kill
// Descript: Remove the sub-tree described by the passed in mvar
// Input(s): Pointer to mvar to remove
// Return:   0 -> Ok, negative MUMPS error
//

short DB_Kill(mvar *var)	                       	// remove sub-tree
{ return DB_KillEx(var, KILL_ALL);
}

//-----------------------------------------------------------------------------
// Function: DB_KillEx
// Descript: Remove the sub-tree/value described by the passed in mvar
// Input(s): Pointer to mvar to remove, what - what to remove
// Return:   0 -> Ok, negative MUMPS error
//

short DB_KillEx(mvar *var, int what)                   	// remove sub-tree
{ short s;						// for returns
  u_char buf[16];
  short held;                                           // replication order
  short kind;

  LB_Clear();
  s = Copy2local(var,"KILL");			        // get local copy
  if (s < 0)
  { return s;						// exit on error
  }

  if (shm_vols[volnum - 1]->flags & VOL_RDONLY)	// read-only ?
  { return -(ERRZ93 + ERRMLAST);			//   exit on error
  }

  if (s > 0)
  { if (tp_level) return -(ERRZ101 + ERRMLAST);		// not in a transaction
    s--;                                                // point at trantab ent
    sprintf((char *) &buf[0], "%d", what);
    return ROU_Process("KILL", s, var, &buf[0], strlen((char *) buf));
  }
  if (tp_level)						// in a transaction
  { s = TPG_Intercept();
    if (s < 0) return -(ERRZ101 + ERRMLAST);		// remote volume
    if (s > 0) return TPG_Kill(what);
  }
  if (shm_vols[volnum - 1]->local_name[0])		// remote VOL ?
  { ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbkil); // update stats
    return DGP_Kill(volnum - 1, &db_var, what);
  }
   
  held = DB_ReplBegin(&kind);
  if (held < 0) return held;
  if (held)
  { s = 0;
    if (kind == 2)                                      // something to kill
      s = DGP_ReplKill(&db_var, what);                  // replicate KILL
    if (s < 0)
    { DB_ReplEnd(held);
      return s;
    }
    s = DGP_Barrier();                          // remote updates first
    if (s < 0)
    { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);
      return s;
    }
  }
  s = Kill_locked(what);
  DB_ReplEnd(held);
  return s;
}

//-----------------------------------------------------------------------------
// Function: DB_Order
// Descript: Return the next/prev subscript at the supplied level
// Input(s): Pointer to mvar to search from
//	     Pointer to buffer to hold result
//           Pointer to dat to hold value if present
//	     Direction, 1 = fwd, -1 = bck
// Return:   String length -> Ok, negative MUMPS error
//

short DB_Order(mvar *var, u_char *buf, int dir) 	// get next subscript
{ return DB_OrderEx(var, buf, dir, 0);
}

short DB_OrderEx(mvar *var, u_char *buf, int dir,       // get next subscript
                 cstring *dat)                          //   and value
{ short s;						// for returns
  int i;						// a handy int
  int last_key;						// start of last key
  u_char *keyptr;					// ptr to key[]

  s = Copy2local(var,"ORDER");			        // get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  if (s > 0)
  { if (tp_level) return -(ERRZ101 + ERRMLAST);		// not in a transaction
    s--;                                                // point at trantab ent
    sprintf((char *) buf, "%d", dir);
    return ROU_Process("ORDER", s, var, buf, strlen((char *) buf));
  }
  if (tp_level)						// in a transaction
  { s = TPG_Intercept();
    if (s < 0) return -(ERRZ101 + ERRMLAST);		// remote volume
    if (s > 0) return TPG_Order(buf, dir, dat);
  }
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbord); // update stats
  if (shm_vols[volnum-1]->local_name[0])		// remote VOL ?
  { s = RB_Order(volnum-1, &db_var, buf, dir, dat);
    return s != RB_PASS ? s : DGP_Order(volnum-1, &db_var, buf, dir, dat);
  }
  last_key = UTIL_Key_Last(&db_var);			// get start of last
  buf[0] = '\0';					// null terminate ret
  if (dir >= 0) db_var.key[db_var.slen++] = 255;     // force next key once
restart:
  if (dir < 0)						// if it's backward
  { s = Get_data(-1);			                // get the previous
    if ((s < 0) && (s != -ERRM7))			// check for errors
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return s;						// and return the error
    }
    if ((level == 0) && (s == -ERRM7) &&		// if no such global
	(bcmp(&db_var.name.var_cu[0], "$GLOBAL\0", 8)))	// and not ^$G()
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return 0;						// and return
    }
    Index--;                                          	// backup the Index
    if (Index < LOW_INDEX)                            	// can't happen?
    { mv1_panic("DB_Order: Problem with negative direction");
    }
    chunk = (cstring *) &iidx[idx[Index]];             	// point at the chunk
    record = (cstring *) &chunk->buf[chunk->buf[1]+4];	// point at the dbc
  }							// end backwards
  else							// it's forward
  { s = Get_data(0);			                // try to find that
    if (s != -ERRM7)					// MUST be undefined
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return (s < 0) ? s : -(ERRMLAST+ERRZ61);		// and return the error
    }
    if ((level == 0) &&					// if no such global
	(bcmp(&db_var.name.var_cu[0], "$GLOBAL\0", 8)))	// and not ^$G()
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return 0;						// and return
    }
    if (Index > SHM_GET(blk[level]->mem_ref)->last_idx)		// no more avbl
    { s = Locate_next(0);				// get next (if there)
      if (s == DB_RESTART)
      { s = DB_RestartRead();
        if (s < 0) return s;
        goto restart;
      }
      if (s < 0)					// failed?
      { if (curr_lock)					// if locked
        { SemOp( SEM_GLOBAL, -curr_lock);		// release global lock
        }
        return (s == -ERRM7) ? 0 : s;			// done
      }
    }
  }							// end forwards
#ifdef MV1_CCC
  keyptr = Build_KeyBuf(Index, &keybuf[0], KEY_COPY);	// rebuild key
#else
  keyptr = Build_KeyBuf(Index, &keybuf[0], dat ? KEY_COPY : KEY_NOCOPY);
                                                        // point at the chunk
#endif

  if ((keyptr[0] < (last_key + 1)) ||
      (bcmp(&keyptr[1], db_var.key, last_key)))		// check for past it
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return 0;						// done
  }
  i = 0;						// clear flag
  s = UTIL_Key_Extract(&keyptr[last_key+1], buf, &i);	// extract the key
  // fprintf(stderr, "DB_Order(): i=%d last_key=%d len=%d\r\n",
  //                  i, last_key, keybuf[0]);
  // fflush(stderr);
  if (dat &&                                            // dat given
      (s >= 0) &&                                       //   extract was succ.
      (keybuf[0] == last_key + i))                      // extracted the last
  { record = (cstring *) &chunk->buf[chunk->buf[1]+2];	// point at the dbc
    bcopy(&record->buf[0], &dat->buf[0], record->len);  //   copy it
    dat->len = record->len;
  }
  else if (dat && (dir < 0) && (s >= 0) &&              // backwards we are at
           (keybuf[0] > last_key + i))                  //   a descendant
  { bcopy(&keyptr[last_key+1], &db_var.key[last_key], i);// build the node key
    db_var.slen = last_key + i;
    if (Get_data(0) >= 0)                               // node has data ?
    { bcopy(&record->buf[0], &dat->buf[0], record->len);
      dat->len = record->len;
    }
  }
  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return s;						// return result
}

//-----------------------------------------------------------------------------
// Function: DB_Query
// Descript: Return the next/prev full key to the supplied one
// Input(s): Pointer to mvar to search from
//	     Pointer to buffer to hold result
//	     Direction, 1 = fwd, -1 = bck
//           Convert to string, 1 - yes
// Return:   String length -> Ok, negative MUMPS error
// A reference to a remote volume is made with the name in its label, which is
// the server's: give it the name the volume has here. For $QUERY, $NAME and
// $REFERENCE; requests to the server must keep its name.
// buf holds the reference, len its length (or an error), vol its volume set
short UTIL_LocalVolName(u_char *buf, short len, int vol)
{ char *from, *to, name[MAX_NAME_BYTES + 1];
  int n;

  if (len < 2 || buf[0] != '^' || buf[1] != '[' ||  // not a ^["uci",... one
      vol < 1 || vol > MAX_VOL || !shm_vols[vol - 1] ||
      !shm_vols[vol - 1]->local_name[0])
    return len;
  from = strstr((char *) buf, "\",\"");             // end of the UCI name
  to = from ? strchr(from + 3, '"') : NULL;         // end of the volume name
  if (!to || to > strchr((char *) buf, ']'))
    return len;
  from += 3;
  n = UTIL_Cat_VarU((u_char *) name, (var_u *) shm_vols[vol - 1]->local_name);
  memmove(from + n, to, (char *) buf + len - to + 1);
  memcpy(from, name, n);
  return len + n - (to - from);
}

//

short DB_Query(mvar *var, u_char *buf, int dir, int flags) // get next key
{ return DB_QueryEx(var, buf, dir, flags, 0);
}

short DB_QueryEx(mvar *var, u_char *buf, int dir, int flags, cstring *dat)
{ short s;						// for returns
  int i;						// a handy int
  u_char *keyptr;					// ptr to key[]

  s = Copy2local(var,"QUERY");			        // get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  if (s > 0)
  { if (tp_level) return -(ERRZ101 + ERRMLAST);		// not in a transaction
    s--;                                                // point at trantab ent
    sprintf((char *) buf, "%d", dir);
    return ROU_Process("QUERY", s, var, buf, strlen((char *) buf));
  }
  if (tp_level)						// in a transaction
  { s = TPG_Intercept();
    if (s < 0) return -(ERRZ101 + ERRMLAST);		// remote volume
    if (s > 0)
    { s = TPG_Query(var, buf, dir, flags, dat);
      return (flags & GLO_DOCVT) ? UTIL_LocalVolName(buf, s, var->volset) : s;
    }
  }
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbqry); // update stats
  if (shm_vols[volnum-1]->local_name[0])		// remote VOL ?
  { if (!(flags & GLO_DOCVT))		                // dont' convert ?
      return -(ERRM7);					//   not supported
    if (var->volset == 0)                               // default vol
    { var->volset = partab.jobtab->vol;                 //   is current vol
      flags += GLO_NOVOL;                               // no VOL specified
    }
    if (var->uci == 0)                                  // default uci
    { if (var->name.var_cu[0] == '%')                   //   if percent var
      { var->volset = 1;                                //     MGR on VOL1
        var->uci = 1;
      }
      else
      { var->uci = partab.jobtab->uci;                  //   else current uci
      }
      flags += GLO_NOUCI;                               // no UCI specified
    }
    s = RB_Query(volnum-1, &db_var, var, buf, dir, flags, dat);
    if (s == RB_PASS)
    { db_var.volset = var->volset;                      // update db_var
      db_var.uci    = var->uci;
      db_var.name.var_xu = var->name.var_xu;
      if (dir < 0) flags += GLO_PREV;
      s = DGP_Query(volnum-1, var, buf, flags, dat);
    }
    return UTIL_LocalVolName(buf, s, var->volset);
  }
restart:
  if (dir < 0)				                // if it's backward
  { if (!db_var.slen)                                   // if not subscripted
    { buf[0] = '\0';                                    // null terminate ret
      if (curr_lock)                                    // if locked
      { SemOp( SEM_GLOBAL, -curr_lock);                 // release global lock
      }
      return 0;                                         // and return
    }
    s = Get_data(-1);			                // get the previous
    // fprintf(stderr, "DB_Query: Get_data(-1)=%d\r\n", s);
    // fflush(stderr);
    if ((s < 0) && (s != -ERRM7))			// check for errors
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return s;						// and return the error
    }
    if ((level == 0) && (s == -ERRM7))			// if no such global
    { buf[0] = '\0';					// null terminate ret
      if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return 0;						// and return
    }
    Index--;                                          	// backup the Index
#if 0
    if ((s == -ERRM7) && (Index < LOW_INDEX))           // glvn not subscripted
    { buf[0] = '\0';					// null terminate ret
      if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);		        // release global lock
      }
      return 0;					        // and return
    }
#endif
    if (Index < LOW_INDEX)                             	// can't happen?
    { mv1_panic("DB_Query: Problem with negative direction");
    }
    chunk = (cstring *) &iidx[idx[Index]];             	// point at the chunk
    record = (cstring *) &chunk->buf[chunk->buf[1]+4];	// point at the dbc
    if ((!chunk->buf[0]) && (!chunk->buf[1]) &&		// if first node
        ((partab.jobtab->last_block_flags[volnum - 1] &
                                        GL_TOP_DEFINED) == 0))
    { buf[0] = '\0';					// null terminate ret
      if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return 0;						// and return
    }
    // fprintf(stderr, "DB_Query: Index=%d\r\n", Index);
    // fflush(stderr);
  }							// end backwards
  else							// it's forward
  { s = Get_data(0);			                // try to find that
    if ((s < 0) && (s != -ERRM7))			// check for errors
    { if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return s;						// and return the error
    }
    if ((level == 0) && (s == -ERRM7))			// if no such global
    { buf[0] = '\0';					// null terminate ret
      if (curr_lock)					// if locked
      { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      }
      return 0;						// and return
    }
    if ((s < 0) && (!db_var.slen))
    { Index++;
    }
    if ((Index > SHM_GET(blk[level]->mem_ref)->last_idx) || (s >= 0)) // want next one
    { s = Locate_next(0);				// point at next
      if (s == DB_RESTART)
      { s = DB_RestartRead();
        if (s < 0) return s;
        goto restart;
      }
      if (s < 0)					// not found or error
      { if (curr_lock)					// if locked
        { SemOp( SEM_GLOBAL, -curr_lock);		// release global lock
        }
        buf[0] = '\0';					// null terminate ret
	if (s == -ERRM7)				// undefined?
	{ s = 0;					// yes - clear it
	}
        return s;					// done
      }
    }
  }

#ifdef MV1_CCC
  keyptr = Build_KeyBuf(Index, &keybuf[0], KEY_COPY);	// rebuild key
#else
  keyptr = Build_KeyBuf(Index, &keybuf[0], dat ? KEY_COPY : KEY_NOCOPY);
                                                        // point at the chunk
#endif
  if ((s == -ERRM7) &&                                  // not found
      (keyptr[0] == 0) &&                               // key has no subscript
       db_var.slen &&                                   // original subscript is
      (db_var.key[0] == 0 || db_var.key[0] == 255))     //   empty
  { buf[0] = '\0';
    if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
    return 0;
  }
  if (dat)                                              // dat given
  { record = (cstring *) &chunk->buf[chunk->buf[1]+2];  //   point to data
    bcopy(&record->buf[0], &dat->buf[0], record->len);  //     copy it
    dat->len = record->len;
  }
  db_var.uci = flags & GLO_NOUCI ? 0 : var->uci;	// copy
  db_var.volset = flags & GLO_NOVOL ? 0 : var->volset;	//   original & new
  db_var.name.var_xu = var->name.var_xu;		//      data
  db_var.slen = keyptr[0];				//         to
  bcopy(&keyptr[1], &db_var.key[0], keyptr[0]);		//           db_var
  if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
  if (!(flags & GLO_DOCVT))                             // if no conversion
    return db_var.slen;                                 //   return slen
  return UTIL_String_Mvar(&db_var, buf, 9999);		// convert and return
}

//-----------------------------------------------------------------------------
// Function: DB_QueryD
// Descript: Return the next full key to the supplied one
// Input(s): Pointer to mvar to search from
//	     Pointer to buffer to hold result
// Return:   Length of returned string or negative error number
//	     Updated MVAR if not error
//	     Data from updated mvar (if no error)
//

short DB_QueryD(mvar *var, u_char *buf) 		// get next key
{ short s;						// for returns
//  int i;						// a handy int
  cstring dat;                                          // to hold GDP result
  cstring nextvar;

  s = Copy2local(var,"QUERYD");			        // get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  if (s > 0)
  { s--;                                                // point at trantab ent
    sprintf((char *) buf, "%d", 1);
    s = ROU_Process("QUERY", s, var, buf, strlen((char *) buf));
    // XXX kezeljuk le a fentieket, update MVAR stb.
    return s;
  }
  if (shm_vols[volnum-1]->local_name[0])		// remote VOL ?
  { buf[0] = '\0';                                      // clear buf
    s = DB_QueryEx(var, &nextvar.buf[0], 1, GLO_DOCVT, &dat);// get next w/ data
    if (s < 0)                                          // check error
    { return s;
    }
    // NB. DB_QueryEx() returns the buf length!
    nextvar.buf[s] = '\0';                              // zero terminate
    if (0 == s)
      return -(ERRMLAST+ERRZ55);
    s = UTIL_MvarFromCStr(&nextvar, var);               // convert nextvar str
    if (s < 0)                                          //   to mvar
    { return s;                                         // return if error
    }
    // NB. DB_QueryD() returns the length of the data!
    return mcopy(&dat.buf[0], buf, dat.len);            // copy data, return len
  }
restart:
  s = Get_data(0);					// try to find that
  if ((s < 0) && (s != -ERRM7))				// check for errors
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return s;						// and return the error
  }
  if ((level == 0) && (s == -ERRM7))			// if no such global
  { buf[0] = '\0';					// null terminate ret
    if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return -(ERRMLAST+ERRZ55);				// and return
  }

  if ((s < 0) && (db_var.slen))				// If we had a "real"
  { Index--;						// <UNDEF> last time
  }							// back up Index

#ifdef MV1_CCC
  s = Locate_next(keybuf);				// point at next
#else
  s = Locate_next(0);				        // point at next
#endif
  if (s == DB_RESTART)
  { s = DB_RestartRead();
    if (s < 0) return s;
    goto restart;
  }
  if (s < 0)						// not found or error
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    if (s == -ERRM7)					// if no more
    { s = -(ERRMLAST+ERRZ55);				// say 'at end'
    }
    return s;						// done
  }

#ifdef MV1_CCC
  bcopy(&keybuf[1], var->key, (int) keybuf[0]);		// copy in the key
#else
  // chunk = (cstring *) &iidx[idx[Index]];            	// point at the chunk
  bcopy(&chunk->buf[2], var->key, chunk->buf[1]);	// update the key
  keybuf[0] = chunk->buf[0] + chunk->buf[1];
#endif
  var->slen = keybuf[0];				// update the length
  s = mcopy(record->buf, buf, record->len);		// copy the data
  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return s;						// return the count
}

short Lock_GBD(void)                                    // read lock SEM_GLOBAL
{ return SemOp(SEM_GLOBAL, READ);
}

void Unlock_GBD(void)                                   // unlock SEM_GLOBAL
{ if (curr_lock)
    SemOp(SEM_GLOBAL, -curr_lock);
}

//-----------------------------------------------------------------------------
// Function: DB_GetLen
// Descript: Locate and return length of data described in passed in mvar
//	     If buf is not NULL, return the data there.
//	     The global module is always unlocked on an error.
// Input(s): Pointer to mvar to get length of
//	     State to leave SEM_GLOBAL lock (1 -> leave locked, -1 -> unlock)
//	     A state of -1, JUST does an unlock and returns 0.
//	     Buffer for routine (if not NULL)
// Return:   String length -> Ok, negative MUMPS error
// Note:     There may be NO intervening calls to other DB modules
//	     when the GDB has been left locked.
//

short DB_GetLen( mvar *var, int lock, u_char *buf)	// length of node
{ short s;						// for returns
  int sav;						// save curr_lock
  int remvol;                                           // flag remote volume

  if ((lock == -1) && (buf == NULL))			// just unlock?
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// unlock it
    }
    return 0;						// exit
  }
  sav = curr_lock;					// save this
  curr_lock = 0;
  s = Copy2local(var,":DB_GetLen");			// get local copy
  curr_lock = sav;					// restore current lock
  if (s < 0)						// check for error
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return s;						// and return
  }

  remvol = 0;                                           // assume not remote
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbget); // update stats
  if (shm_vols[volnum - 1]->local_name[0])		// remote VOL ?
  { remvol = 1;                                         // set remote
    s = DGP_Get(volnum - 1, &db_var, buf);              // get data
  }
  else
  { // A retained lock spans calls and cannot be dropped for a restart.
    if (lock == 1 && !curr_lock) wanna_writing = 1;
    s = Get_data(0);					// attempt to get it
  }
  // fprintf(stderr, "Get_data(): s=%d\r\n", s);

  if (s < 0)						// check for error
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return s;						// and return
  }
  if (!remvol && (buf != NULL))				// want data?
  { s = mcopy(record->buf, buf, record->len);		// copy the data
  }
  if ((lock != 1) && (curr_lock))			// preserve lock?
  { SemOp( SEM_GLOBAL, -curr_lock);			// no - release it
  }
  return s;						// and exit
}

//-----------------------------------------------------------------------------
// Function: DB_Free
// Descript: Return number of free blocks in volume set
// Input(s): Volume set number to examine
// Return:   Number of free blocks
//

int DB_Free(int vol)	                           	// total free blocks
{ short s;						// for funcs
  u_int i;						// loop cnt
  int saved_volnum = volnum;
  int count = 0;					// blk count

  if (shm_vols[vol-1]->local_name[0])                // remote VOL?
    return 0;

  volnum = vol;
  s = SemOp( SEM_GLOBAL, READ);				// lock the globals
  if (s < 0)
  { volnum = saved_volnum;
    return s;						// return any errors
  }
  for (i = 1;						// start at block 1
	i <= SHM_GET(shm_vols[vol-1]->vollab_ref)->max_block;  	// while still in map
        i++)						// going up by one
  { count +=		 				// add up blocks
	(((((u_char *)SHM_GET(shm_vols[vol-1]->map_ref))[i>>3]) &(1<<(i&7))) == 0);
  }
  SemOp( SEM_GLOBAL, -curr_lock);			// unlock the globals
  volnum = saved_volnum;
  return count;						// return the count
}							// end DB_Free

//-----------------------------------------------------------------------------
// Function: DB_Expand
// Descript: Expand volume set
// Input(s): Internal volume set number to dismount
//	     New size in blocks (checks have been done)
// Return:   0 or error
//

short DB_Expand(int vol, u_int vsiz)
{ off_t fptr;
  u_int vexp;
  u_char *p = NULL;
  int dbfd = -1;
  int saved_volnum = volnum;
  short s;
  label_block *label;

  if (vol < 0 || vol >= MAX_VOL || !SHM_GET(shm_vols[vol]->vollab_ref))
    return -ERRM26;

  volnum = vol + 1;
  s = SemOp(SEM_GLOBAL, WRITE);
  if (s < 0)
  { volnum = saved_volnum;
    return s;
  }
  s = DB_WriteGuard();
  if (s < 0) goto done;
  if (shm_vols[vol]->bkprunning) { s = -ERRM38; goto done; }
  label = SHM_GET(shm_vols[vol]->vollab_ref);
  // Block zero occupies a bitmap bit too. Never grow beyond the
  // existing allocation bitmap, including the final partial byte.
  if (vsiz <= label->max_block ||
      vsiz > MAX_DATABASE_BLKS ||
      (off_t)vsiz >= (off_t)(label->header_bytes - SIZEOF_LABEL_BLOCK) * 8)
  { s = -ERRM38;
    goto done;
  }

  p = mv1malloc(label->block_size);
  if (p == NULL) goto io_error;
  bzero(p, label->block_size);
  dbfd = open(shm_vols[vol]->file_name, O_RDWR);
  if (dbfd < 0) goto io_error;
  fptr = (off_t)label->max_block * label->block_size + label->header_bytes;
  if (lseek(dbfd, fptr, SEEK_SET) != fptr) goto io_error;
  vexp = vsiz - label->max_block;
  while (vexp--)
    if (DB_WriteFull(dbfd, p, label->block_size) < 0) goto io_error;
  if (close(dbfd) < 0)
  { dbfd = -1;
    goto io_error;
  }
  dbfd = -1;
  label->max_block = vsiz;
  shm_vols[vol]->map_dirty_flag |= VOLLAB_DIRTY;
  s = 0;
  goto done;

io_error:
  s = -(ERRMLAST+ERRZLAST+errno);
done:
  if (dbfd >= 0) close(dbfd);
  if (p) mv1free(p);
  SemOp(SEM_GLOBAL, -curr_lock);
  volnum = saved_volnum;
  return s;
}

//-----------------------------------------------------------------------------
// Function: DB_Dismount
// Descript: Dismount volume set
// Input(s): Volume set number to dismount
// Return:   0
//

int DB_Dismount(int volume)	                       	// dismount a volume
{ // if (volume > 1)
  { int old_volnum = volnum;
    volnum = volume;                                    // set volnum
    while (SemOp( SEM_GLOBAL, WRITE))
      ;
    if (shm_vols[volume-1]->bkprunning)
    { SemOp(SEM_GLOBAL, -curr_lock);
      volnum = old_volnum;
      return -ERRM38;
    }
    DB_StopJournal(volume, JRN_ESTOP);
    shm_vols[volume-1]->dismount_flag = 1;
    SemOp( SEM_GLOBAL, -curr_lock);
    volnum = old_volnum;
  }
  return 0;						// that's all for now
}

//-----------------------------------------------------------------------------
// Function: DB_StopJournal
// Descript: Stop journaling on a volume
// Input(s): Volume set number to stop
//	     Reason (currently JRN_STOP and JRN_ESTOP)
// Return:   none
//

void DB_StopJournal(int volume, u_char action)		// Stop journal
{ jrnrec jj;

  ASSERT(curr_lock == WRITE);

  volnum = volume;					// set common var
  if (!SHM_GET(shm_vols[volnum-1]->vollab_ref)->journal_available)// if no journal
  { return;						// just exit
  }
  jj.action = action;
  jj.uci = 0;
  //jj.name.var_qu = 0;
  X_Clear(jj.name.var_xu);
  jj.slen = 0;
  DoJournal(&jj, NULL);
  FlushJournal(volnum-1, 0, 1);                         // flush jrn file
  SHM_GET(shm_vols[volnum-1]->vollab_ref)->journal_available = 0;
  return;
}

//-----------------------------------------------------------------------------
// Function: DB_GetFlags
// Descript: Get global flags
// Input(s): Pointer to mvar -> ^$GLOBAL("name")
// Return:   flags or negative MUMPS error
//

int DB_GetFlags(mvar *var)	                       	// Get flags
{ short s;						// for returns
  int i;						// a handy int

  s = Copy2local(var,":DB_GetFlags");			// get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  s = Get_data(0);					// try to find that
  if (s < 0)				// check for errors
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return s;						// and return the error
  }
  i = ((int *) record)[1];				// get the value
  if (curr_lock)					// if locked
  { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  }
  return i;						// return the flags
}

//-----------------------------------------------------------------------------
// Function: DB_SetFlags
// Descript: Set global flags
// Input(s): Pointer to mvar -> ^$GLOBAL("name")
//	     Positive flags to set or negative flags to clear
// Return:   new flags or negative MUMPS error
//

int DB_SetFlags(mvar *var, int flags)                  	// Set flags
{ int clearit = 0;
  int i;
  short s;

  if (flags < 0)
  { clearit = 1;					// setup to clear
    flags = -flags;					// get flags correct
  }
  s = Copy2local(var,":DB_SetFlags");			// get local copy
  if (s < 0)
  { return s;						// exit on error
  }
  writing = 1;						// say we are writing
  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.dbset); // update stats
  while (!curr_lock && systab->delaywt)                               //   or delay WRITEs
  { i = Sleep(5);					// wait a bit
    if (partab.jobtab->attention)
    { return -(ERRMLAST+ERRZ51);			// for <Control><C>
    }
  }							// end writelock check
  Ensure_GBDs(0);						// ensure this many
  s = DB_WriteGuard();
  if (s < 0) { SemOp(SEM_GLOBAL, -curr_lock); return s; }
  s = Get_data(0);                                      // try to find that
  if (s < 0)                         // check for errors
  { if (curr_lock)					// if locked
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
    }
    return (int) s;					// return error
  }
  i = ((int *)record)[1];				// get current flags
  if (clearit)
  { i = i & ~flags;					// clear flags
  }
  else
  { i = i | flags;					// set flags
  }
  ((int *)record)[1] = i;				// set back to GD
  TXSET(blk[level]);						// block changed: new version
  if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if reserved
  { SHM_SET(blk[level]->dirty_ref, blk[level]);			// terminate list
    Queit();						// que for write
  }
  SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
  return i;						// return current flags
}

//-----------------------------------------------------------------------------
// Function: DB_Compress
// Descript: Compress a global on-line
// Input(s): Where to start in global (mvar) Must ---> partab.jobtab->last_ref
//	     Level to process 0 -> 15 (data level or more means data level)
// Return:   actual level number processed or error number
//

short DB_Compress(mvar *var, int flags)			// Compress global
{ int i;
  short s;
  int retlevel;						// the ACTUAL level

  flags &= 15;						// clear high bits
  s = Copy2local(var,":DB_Compress");			// get local copy
  if (s < 0)
  { return s;						// exit on error
  }

  bzero(rekey_blk, MAXREKEY * sizeof(u_int));           // clear that table
  bzero(rekey_lvl, MAXREKEY * sizeof(int));             // and that table

  bcopy(&db_var, var, sizeof(mvar));			// copy the data back
  wanna_writing = 1;
  s = Get_data(flags);					// get to level 'flags'
  if (s < 0 && s != -ERRM7)
  { if (curr_lock) SemOp(SEM_GLOBAL, -curr_lock);
    return s;
  }
  retlevel = level;					// save real level
  if (!level)
  { if (curr_lock) SemOp( SEM_GLOBAL, -curr_lock);	// release curr. lock
    return -ERRM7;					// give up if nosuch
  }
  chunk = (cstring *) &iidx[idx[LOW_INDEX]];		// point at the first
  bcopy(&chunk->buf[1], &var->slen, chunk->buf[1]+1);	// save the real key

  while (TRUE)
  { bcopy(var, &db_var, sizeof(mvar));			// get next key
    writing = 0;					// flag we are reading

    if (partab.jobtab->attention)
    { return -(ERRMLAST+ERRZ51);			// for <Control><C>
    }

    s = Get_data(retlevel);				// get the block
    if ((s == -ERRM7) && (!db_var.slen))		// if first node
    { s = 0;						// it exists
    }
    if (s == -ERRM7)					// if key changed
    { if (SHM_GET(blk[level]->mem_ref)->right_ptr)			// if more
      { chunk = (cstring *) &iidx[idx[LOW_INDEX]];	// point at the first
	bcopy(&chunk->buf[1], &db_var.slen, chunk->buf[1]+1); // save real key
	SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
	continue;					// go again
      }
      SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      return retlevel;					// all done, exit
    }
    if (s < 0)
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      return s;						// exit on error
    }
    if (!SHM_GET(blk[level]->mem_ref)->right_ptr)			// if no more
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      if ((retlevel == 2) && (!db_var.slen))		// if only block lvl 2
      { s = Compress1();				// do that
	SemOp( SEM_GLOBAL, -curr_lock);			// release write lock
	if (s < 0)
	{ return s;					// exit on error
	}
      }
      return retlevel;					// all done, exit
    }
    if (level + 1 >= MAXTREEDEPTH)
    { SemOp(SEM_GLOBAL, -curr_lock);
      return -(ERRMLAST+ERRZ61);
    }
    level++;
    s = Get_block(SHM_GET(blk[level - 1]->mem_ref)->right_ptr);
    if (s < 0)						// if error
    { SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      return s;						// exit on error
    }
    i = ((SHM_GET(blk[level-1]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level-1]->mem_ref)->last_idx)*2)
      + ((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2);
    if (i < systab->ZMinSpace /*1024*/)	         // if REALLY not enough space
    { chunk = (cstring *) &iidx[idx[LOW_INDEX]];	// point at first in RL
      bcopy(&chunk->buf[1], &var->slen, chunk->buf[1]+1); // save the real key
      SemOp( SEM_GLOBAL, -curr_lock);			// release global lock
      continue;						// go again
    }
    level = retlevel;
    SemOp( SEM_GLOBAL, -curr_lock);			// release read lock
    s = Compress1();					// do that
    SemOp( SEM_GLOBAL, -curr_lock);			// release write lock
    if (s < 0)
    { return s;						// exit on error
    }
    if (!var->volset)					// if done
    { return retlevel;
    }
  }
}

// vim:set ts=8 sw=8 et:
