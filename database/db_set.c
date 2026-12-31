// File: mumps/database/db_set.c
//
// module database - Set Database Functions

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
#include <sys/types.h>					// for semaphores
#include <sys/ipc.h>					// for semaphores
#include <sys/sem.h>					// for semaphores
#include "mumps.h"					// standard includes
#include "database.h"					// database protos
#include "proto.h"					// standard prototypes
#include "error.h"					// error strings
#include "dgp_database.h"				// DGP stuff

//                 DATABASE INSERT DIAGRAM
// 
//         Insert point for G2 (a single node)
//         v
// +-------+-------+       +---------------+
// |  G1   |   G3  +--->---+  G4           |
// +-------+-------+       +---------------+
// 
// 
// Option **0** - A simple insert
// 
// +----+-----+----+       +---------------+
// | G1 | G2  | G3 +--->---+      G4       |
// +----+-----+----+       +---------------+
// 
// 
// Option **1** - New record and trailings from original in right link
// 
// +---------------+       +-----+----+----+
// |      G1       +--->---+  G2 | G3 | G4 |
// +---------------+       +-----+----+----+
// 
// 
// Option **2** - New record in original, trailings in right link
// 
// +-------+-------+       +-------+-------+
// |  G1   |   G2  +--->---+  G3   |   G4  |
// +-------+-------+       +-------+-------+
// 
// 
// Option **3** - New record in new block, trailings in right link
// 
// +---------------+       +---------------+       +-------+-------+
// |      G1       +--->---+      G2       +--->---+  G3   |  G4   |
// +---------------+       +---------------+       +-------+-------+
// 
// 
// Option **4** - New record in original, trailings in new block
// 
// +-------+-------+       +---------------+       +---------------+
// |  G1   |   G2  +--->---+      G3       +--->---+      G4       |
// +-------+-------+       +---------------+       +---------------+
// 
// 
// Option **5** - New record and trailings in one new block
// 
// +---------------+       +-------+-------+       +---------------+
// |      G1       +--->---+  G2   |  G3   +--->---+      G4       |
// +---------------+       +-------+-------+       +---------------+
// 
// 
// Option **6** - New record and trailings in a new block each
// NOTE: Data only - not applicable to pointer blocks
// 
// +---------------+       +---------------+       +---------------+       +---
// |      G1       +--->---+      G2       +--->---+      G3       +--->---+ G4
// +---------------+       +---------------+       +---------------+       +---

//-----------------------------------------------------------------------------
// Function: Set_data
// Descript: Set the supplied data to location pointed to by db_var
// Input(s): Pointer to the data to set
// Return:   String length -> Ok, negative MUMPS error
//

short TrySimpleSet(short s, cstring *data)
{ int i;

  if (s < 0)                                            // it's a new node
  { s = Insert(&db_var.slen, data);			// try it
    if (s != -(ERRMLAST+ERRZ62))		        // if it did fit
    { if (s < 0)
      { return s;				        // exit on error
      }
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)	        // if reserved
      { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
        Queit();			        	// que for write
      }
      return data->len;		                        // and return length
    }
  }
  else							// it's a replacement
  { i = chunk->len - chunk->buf[1] - 6;			// available size
    if (data->len <= i)					// if it will fit
    { if (data->len < record->len)			// if new record smaller
      { SHM_GET(blk[level]->mem_ref)->flags |= BLOCK_DIRTY;		// block needs tidy
      }
      record->len = data->len;				// copy length
      bcopy(data->buf, record->buf, data->len);		// and the data
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
        Queit();					// que for write
      }
      return data->len;					// and return length
    }
    s = -(ERRMLAST+ERRZ62);		                // did not fit
  }

  return s;
}

short Set_data(cstring *data, int has_wrlock)		// set a record
{ short s;						// for returns
  int i, j;						// a handy int
  u_int *ui;						// an int ptr
  u_char tmp[2*MAX_NAME_BYTES];				// spare string
  u_char cstr[MAX_NAME_BYTES];				// and another
  u_char fk[260];					// for keys
  cstring *ptr;						// spare ptr
  gbd *cblk[4];						// current level blks
  int rs;						// reqd space
  int ts;						// trailing size
  int rls;						// RL space
  int trailings;					// ptr to orig trail
  int this_level;					// to save level
  DB_Block *btmp;					// ditto
  gbd *gptr;
  int trysimple;                                        // flag a simple set

  if (!curr_lock)
  { while (SemOp(SEM_GLOBAL, WRITE)) { }
    s = DB_WriteGuard();
    if (s < 0) return s;
    TX_NEXT;
  }

  trysimple = 0;
  if (bcmp("$GLOBAL\0", &db_var.name.var_cu[0], 8) == 0)// if ^$G
  { SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[MV1_PID] = 0; // zot this
  }
  else
  { i = SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[MV1_PID];
                                                        // get last written
    if ((0) &&                                          // used ?
        ((((u_char *)SHM_GET(shm_vols[volnum-1]->map_ref))[i>>3]) &(1<<(i&7))))
							// still allocated ?
    { ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.lastwttry); // count a try
      gptr = SHM_GET(shm_vols[volnum-1]->gbd_hash_ref[GBD_BUCKET(i)]);// get listhead
      while (gptr != NULL)				// for each in list
      { if (gptr->block != i)                           // not found
        { gptr = SHM_GET(gptr->next_ref);                            // get next
          continue;                                     //   and continue
        }
        if ((gptr->last_accessed <= (time_t) 0) ||  	// not available
	    (SHM_GET(gptr->mem_ref)->type != (db_var.uci + 64)) ||	// wrong uci/type or
            (X_NE(SHM_GET(gptr->mem_ref)->global,
                              db_var.name.var_xu)))     // wrong global
        { break;					// exit the loop
	}
        if (has_wrlock)                                 // release GBDs
        { Release_GBDs(0);
        }
	level = LAST_USED_LEVEL;			// use this level
	blk[level] = gptr;				// point at it
	s = Locate(&db_var.slen);	                // check for the key
	if (((s == 0) &&                                // found it
             (Index == LOW_INDEX) &&                    //   at the beginning
             (partab.jobtab->last_written_flags[volnum - 1]//   and top defined
                                     & GL_TOP_DEFINED)) || // --- OR ---
            ((Index > LOW_INDEX) &&                     // not at beginning
             ((s == 0) ||                               //   and found it
                                                        // --- OR ---
              ((s == -ERRM7) &&				// not found
               ((Index <= SHM_GET(gptr->mem_ref)->last_idx) ||       //   insert
                ((Index > SHM_GET(gptr->mem_ref)->last_idx) &&       //   and append
                 (SHM_GET(gptr->mem_ref)->right_ptr == 0)))))))      //   has no right_ptr
	{ trysimple = 1;
          if ((SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_available) &&
              (SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_requested) &&
              (partab.jobtab->last_written_flags[volnum - 1] & GL_JOURNAL))
                                                        // if journaling
          { jrnrec jj;				        // jrn structure
             jj.action = JRN_SET;			// doing set
             jj.uci = db_var.uci;			// copy UCI
             //jj.name.var_qu = db_var.name.var_qu;	// global name
             jj.name.var_xu = db_var.name.var_xu;	// global name
             jj.slen = db_var.slen;			// subs length
             bcopy(db_var.key, jj.key, jj.slen);	// copy key
             DoJournal(&jj, data);			// and do it
          }
          if (SHM_GET(blk[level]->dirty_ref) == NULL)                // not dirty?
          { Reserve_GBD(blk[level]);                    //   reserve it
          }
          s = TrySimpleSet(s, data);                    // try a simple set
          if (s > 0)                                    // success ?
          { ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.lastwtok); // count it
            blk[level]->last_accessed = MTIME(0);       // accessed
            REFD_MARK(blk[level]);
            return s;                                   //   done
          }
          if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)           // release it
          { SHM_SET(blk[level]->dirty_ref, NULL);
          }
          if ((s != -(ERRMLAST+ERRZ62)) && (s < 0))	// complain on error
          { return s;					//   except did not fit
          }
	}
	blk[level] = NULL;				// clear this
	level = 0;					// and this
	break;					        // and exit loop
      }							// end while gptr
    }							// end last used stuff
    SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[MV1_PID] = 0; // zot it
  }

  Ensure_GBDs(1);                                       // reserve GBDs w/ lock
  s = DB_WriteGuard();
  if (s < 0) return s;

  s = Get_data(0);					// try to find that
  if ((s < 0) && (s != -ERRM7))				// check for errors
  { Release_GBDs(0);
    return s;						// return the error
  }
  if (0 == trysimple)                                   // when not tried a
  { u_int gflags = partab.jobtab->last_block_flags[volnum - 1];
    if ((s == -ERRM7) && (!level))                      // a new global ?
    { // NB. its flags are not set yet, take the default ones from $GLOBAL
      chunk = (cstring *) &iidx[idx[LOW_INDEX]];
      record = (cstring *) &chunk->buf[chunk->buf[1] + 2];
      Allign_record();
      gflags = ((u_int *) record)[1];
    }
    if ((SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_available) && // simple set
        (SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_requested) && // not jrned yet
        (gflags & GL_JOURNAL))                          // journaled
    { jrnrec jj;					// jrn structure
      jj.action = JRN_SET;				// doing set
      jj.uci = db_var.uci;				// copy UCI
      //jj.name.var_qu = db_var.name.var_qu;		// global name
      jj.name.var_xu = db_var.name.var_xu;		// global name
      jj.slen = db_var.slen;				// subs length
      bcopy(db_var.key, jj.key, jj.slen);		// copy key
      DoJournal(&jj, data);				// and do it
    }
  }
  if ((s == -ERRM7) && (!level))			// is global there
  { level++;						// no - where it goes
    s = New_block();					// get a new block
    if (s < 0)						// if that failed
    { return s;						// return error
    }
    Index = LOW_INDEX;					// first one
    SHM_GET(blk[level]->mem_ref)->type = db_var.uci + 64;		// data block
    SHM_GET(blk[level]->mem_ref)->last_idx = Index;			// first Index
    SHM_GET(blk[level]->mem_ref)->last_free
      = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 3; // use 2 words
    bcopy(&db_var.name.var_cu[0],                       // name
      &SHM_GET(blk[level]->mem_ref)->global, MAX_NAME_BYTES);
    idx[Index] = SHM_GET(blk[level]->mem_ref)->last_free + 1;	// the data
    chunk = (cstring *) &iidx[idx[Index]];		// point at it
    chunk->len = 8;					// used two words
    chunk->buf[0] = 0;					// ccc
    chunk->buf[1] = 0;					// ucc
    record = (cstring *) &chunk->buf[chunk->buf[1]+2];	// setup record ptr
    record->len = 0;					// no data

    level = 0;						// clear level
    s = Get_data(0);					// try the get again
    if ((s != -ERRM7) || (level))			// must be this
    { mv1_panic("Set_data: Get_data() on non-ex global wrong!");
    }
    tmp[1] = 128;					// start string key
    for (i=0; i<MAX_NAME_BYTES; i++)			// for each char
    { if (db_var.name.var_cu[i] == '\0')		// check for null
      { break;						// break if found
      }
      tmp[i+2] = db_var.name.var_cu[i];			// copy char
    }
    i +=2;						// correct count
    tmp[i] = '\0';					// null terminate
    tmp[0] = (u_char) i;				// add the count
    ptr = (cstring *) cstr;				// point at spare
    ptr->len = 4;					// one int
    ui = (u_int *) ptr->buf;				// point the int here
    *ui = blk[level + 1]->block;			// get the block#
    s = Insert(tmp, ptr);				// insert a node
    if (s < 0)						// if that failed
    { level++;						// point at new blk
      Free_block(volnum-1, blk[level]->block);		// give block back
      Free_GBD(volnum-1, blk[level]);			// free gbd
      level--;						// back at the dir
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, NULL);			// clear it
      }
      return s;						// return the error
    }

    TXSET(blk[level]);						// block changed: new version
    if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if reserved
    { SHM_SET(blk[level]->dirty_ref, blk[level]);			// terminate list
      SHM_SET(blk[level + 1]->dirty_ref, blk[level]);		// point new here
      TXSET(blk[level + 1]);
    }
    else
    { SHM_SET(blk[level + 1]->dirty_ref, blk[level + 1]);		// point new at self
      TXSET(blk[level + 1]);
    }
    level++;						// back to new block
    idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at the block
    iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at the block
    Index = LOW_INDEX;					// start at the start
    Queit();						// que for write
    s = -ERRM7;						// new node undefined
  }				// end of create global code

  if (db_var.slen == 0)					// changing top node?
  { if ((partab.jobtab->last_block_flags[volnum - 1] & GL_TOP_DEFINED) == 0)
    { if (blk[0] == NULL)				// was it a trylast?
      { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if we reserved it
        { SHM_SET(blk[level]->dirty_ref, NULL);			// clear that
        }
        blk[level] = NULL;				// clear that
        level = 0;					// reset level
        SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0; // clear last
        s = Get_data(0);				// try to find that
      }
      this_level = level;				// save level
      level = 0;					// point at GD
      tmp[1] = 128;					// start string key
      for (i=0; i<MAX_NAME_BYTES; i++)			// for each char
      { if (db_var.name.var_cu[i] == '\0')		// check for null
        { break;					// break if found
        }
        tmp[i+2] = db_var.name.var_cu[i];		// copy char
      }
      i +=2;						// correct count
      tmp[i] = '\0';					// null terminate
      tmp[0] = (u_char) i;				// add the count
      i = Locate(tmp);					// locate GD entry
      if (i < 0)
      { mv1_panic("Set_data: lost the global directory entry");
      }
      Allign_record();					// allign to 4 byte
      ((u_int *) record)[1] |= GL_TOP_DEFINED;		// mark defined
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
	Queit();					// que for write
      }
      partab.jobtab->last_block_flags[volnum - 1] |=
                                        GL_TOP_DEFINED; // mark top defined
      level = this_level;				// restore level
    }
    s = 0;						// actually a modify
    idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at the block
    iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at the block
    Index = LOW_INDEX;
    chunk = (cstring *) &iidx[idx[Index]];		// point at the chunk
    record = (cstring *) &chunk->buf[chunk->buf[1]+2];	// point at the dbc
  }

  if (s < 0)			                        // a new node
  { 
    // if (trysimple)                                      // was a simple set ?
    //   s = -(ERRMLAST+ERRZ62);                           //   return error
    // else
      s = Insert(&db_var.slen, data);			// try it
    if (s != -(ERRMLAST+ERRZ62))			// if it did fit
    { if (s < 0)
      { return s;				        // exit on error
      }
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
	Queit();					// que for write
      }

      partab.jobtab->last_written_flags[volnum - 1] =   // remember flags
              partab.jobtab->last_block_flags[volnum - 1];
      SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[MV1_PID] =
              blk[level]->block;                        //   and block

      level--;						// point up a level
      Release_GBDs(0);
      return data->len;					// and return length
    }
  }			// end new node code

  else							// it's a replacement
  { i = chunk->len - chunk->buf[1] - 6;			// available size
    if (data->len <= i)		                        // if it will fit
    { if (data->len < record->len)			// if new record smaller
      { SHM_GET(blk[level]->mem_ref)->flags |= BLOCK_DIRTY;		// block needs tidy
      }
      record->len = data->len;				// copy length
      bcopy(data->buf, record->buf, data->len);		// and the data
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
        Queit();					// que for write
      }

      partab.jobtab->last_written_flags[volnum - 1] =   // remember flags
              partab.jobtab->last_block_flags[volnum - 1];
      SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[MV1_PID] =
              blk[level]->block;                        //   and block

      level--;						// point up a level
      Release_GBDs(0);
      return data->len;					// and return length
    }

    if (Index == LOW_INDEX)				// if it's 1st node
    { if (blk[0] == NULL)				// was it a trylast?
      { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if we reserved it
        { SHM_SET(blk[level]->dirty_ref, NULL);			// clear that
        }
        blk[level] = NULL;				// clear that
        level = 0;					// reset level
        SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0; // clear last
        s = Get_data(0);				// try to find that
        if (s < 0)					// if error
        { return -(ERRMLAST+ERRZ61);			// database stuffed
        }
      }
    }

    record->len = NODE_UNDEFINED;			// zot current data
    Tidy_block();					// tidy it
    s = Insert(&db_var.slen, data);			// try it
    TXSET(blk[level]);						// block changed: new version
    if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if reserved
    { SHM_SET(blk[level]->dirty_ref, blk[level]);			// point at self
      Queit();						// que for write
    }
    if (s >= 0)						// if that worked
    { level--;						// point up a level
      Release_GBDs(0);
      return data->len;					// return length
    }
  }			// end simple replace (original node missing)

  if (blk[0] == NULL)					// was it a trylast?
  { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if we reserved it
    { SHM_SET(blk[level]->dirty_ref, NULL);				// clear that
    }
    blk[level] = NULL;					// clear that
    level = 0;						// reset level
    SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0;// clear last
    s = Get_data(0);					// try to find that
    if (s != -ERRM7)					// must be undefined
    { return -(ERRMLAST+ERRZ61);			// database stuffed
    }
  }

// We get here with everything setup to do a split
// The block at blk[level] has been tidied, Index etc is setup
// If this is a replace, the original node has been deleted
// BUT is possibly still in the pointer blocks above.

  bzero(rekey_blk, MAXREKEY * sizeof(u_int));		// clear that table
  bzero(rekey_lvl, MAXREKEY * sizeof(int));		// and that table

  rs = 4 + db_var.slen + 2 + data->len;			// max required space
  rs = ((rs + 3) >> 2) << 2;				// align
  rs += 4;						// allow for index

  s = Locate(&db_var.slen);				// locate it again

  fk[0] = 0;						// clear for now
  ts = 0;						// trail size zot
  trailings = Index;					// for ron
  if (trailings <= SHM_GET(blk[level]->mem_ref)->last_idx)		// if any point
  { 
#if 0
#ifdef MV1_CCC
    Build_KeyBuf(trailings - 1, &fk[0], KEY_COPY);	// build keybuf[]
#else
    Build_KeyBuf(trailings - 1, &fk[0], KEY_NOCOPY);	// fk[] IS NOT USED
#endif
#endif
    i = Index;						// start here
    chunk = (cstring *) &iidx[idx[i]];			// point at first chunk
    ts = chunk->buf[0] + 2;				// get ccc plus a bit
    while (i <= SHM_GET(blk[level]->mem_ref)->last_idx)		// loop thru trailings
    { chunk = (cstring *) &iidx[idx[i]];		// point at chunk
      ts += (chunk->len + 2);				// add the chunk + idx
      i++;						// increment idx
    }
  }							// end ts calc
  for (i = 0; i < 4; cblk[i++] = NULL);			// clear curr lev blks
  cblk[0] = blk[level];					// save this here
  blk[level] = NULL;					// and zot it
  rls = 0;						// no rl yet

  i = SHM_GET(cblk[0]->mem_ref)->right_ptr;				// get RL
  if (i)						// if there is one
  { s = Get_block(i);					// get it
    if (s < 0)
    { return s;
    }
    cblk[3] = blk[level];				// remember RL here
    if (SHM_GET(blk[level]->mem_ref)->flags & BLOCK_DIRTY)		// check state
    { Tidy_block();					// ensure tidy
    }
    rls = (SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2;
  }

  this_level = level;					// save level
  if ((ts < rls) && (ts))				// if trailings -> RL
  { Un_key();						// un key RL
    Get_GBD();						// get another
    bzero(SHM_GET(blk[level]->mem_ref), SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size); // zot
    SHM_GET(blk[level]->mem_ref)->type = SHM_GET(cblk[3]->mem_ref)->type;		// copy type
    SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(cblk[3]->mem_ref)->right_ptr; // copy RL
    SHM_GET(blk[level]->mem_ref)->global = SHM_GET(cblk[3]->mem_ref)->global;	// copy global name
    SHM_GET(blk[level]->mem_ref)->last_idx = LOW_INDEX-1;		// unused block
    SHM_GET(blk[level]->mem_ref)->last_free
      = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 1; // set this up
    keybuf[0] = 0;					// clear this

    if (((ts + rs) < rls) && (trailings != LOW_INDEX))	// if new record fits
    { s = Insert(&db_var.slen, data);			// insert it
      if (s < 0)					// failed ?
      { mv1_panic("Set_data: Insert in new block (RL) failed");
      }
      bcopy(&chunk->buf[1], keybuf, chunk->buf[1] + 1);	// save key
    }

    Copy_data(cblk[0], trailings);			// copy trailings
    Copy_data(cblk[3], LOW_INDEX);			// and old RL

    btmp = SHM_GET(blk[level]->mem_ref);				// save this
    SHM_SET(blk[level]->mem_ref, SHM_GET(cblk[3]->mem_ref));			// copy in this
    SHM_SET(cblk[3]->mem_ref, btmp);				// end swap 'mem'
    Free_GBD(volnum-1, blk[level]);			// give it back

    blk[level] = cblk[0];				// orig blk again
    idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at it
    iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at it
    if (ts)
    { for (i = trailings; i <= SHM_GET(blk[level]->mem_ref)->last_idx; i++)
      { chunk = (cstring *) &iidx[idx[i]];		// point at the chunk
        record = (cstring *) &chunk->buf[chunk->buf[1]+2]; // point at the dbc
        record->len = NODE_UNDEFINED;			// junk it
      }
      Tidy_block();					// tidy it
    }
    if (((ts + rs) < rls) && (trailings != LOW_INDEX))	// if new record done
    { goto fix_keys;					// exit **1**
    }

    s = Insert(&db_var.slen, data);			// attempt to insert
    if (s >= 0)						// if OK
    { goto fix_keys;					// exit **2**
    }
    else if (s != -(ERRMLAST+ERRZ62))
    { return s;						// error
    }
    if (trailings == LOW_INDEX)				// if was first node
    { return -(ERRMLAST+ERRZ61);			// stuffed
    }

    s = New_block();					// new blk for insert
    if (s < 0)						// if failed
    { mv1_panic("Set_data: Failed to get new block for insert");
    }
    
    SHM_GET(blk[level]->mem_ref)->type = SHM_GET(cblk[0]->mem_ref)->type;		// copy type
    SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(cblk[0]->mem_ref)->right_ptr; // copy RL
    SHM_GET(blk[level]->mem_ref)->global = SHM_GET(cblk[0]->mem_ref)->global;	// copy global name
    SHM_GET(blk[level]->mem_ref)->last_idx = LOW_INDEX - 1;		// unused block
    SHM_GET(blk[level]->mem_ref)->last_free
    = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 1; // set this up
    keybuf[0] = 0;					// clear this

    SHM_GET(cblk[0]->mem_ref)->right_ptr = blk[level]->block;	// point at it
    s = Insert(&db_var.slen, data);			// insert it
    if (s < 0)						// failed ?
    { mv1_panic("Set_data: Insert in new block (insert) failed");
    }
    cblk[1] = blk[level];				// remember this
    goto fix_keys;					// exit **3**
  }							// end trailings in RL

  if ((!ts) && (rs < rls))				// no trail, will fit
  { Un_key();
    s = Insert(&db_var.slen, data);			// attempt to insert
    if (s >= 0)						// if OK
    { goto fix_keys;					// exit **2**
    }
  }
  else if (cblk[3] != NULL)				// if RL allocated
  { if (SHM_GET(cblk[3]->dirty_ref) == (gbd *) 1)			// if reserved
    { SHM_SET(cblk[3]->dirty_ref, NULL);				// clear it
    }
    cblk[3] = NULL;					// flag not used
  }

  s = New_block();					// new blk for trail
  if (s < 0)						// if failed
  { mv1_panic("Set_data: Failed to get new block for trailings");
  }
    
  SHM_GET(blk[level]->mem_ref)->type = SHM_GET(cblk[0]->mem_ref)->type;		// copy type
  SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(cblk[0]->mem_ref)->right_ptr; // copy RL
  SHM_GET(blk[level]->mem_ref)->global = SHM_GET(cblk[0]->mem_ref)->global;	// copy global name
  SHM_GET(blk[level]->mem_ref)->last_idx = LOW_INDEX - 1;		// unused block
  SHM_GET(blk[level]->mem_ref)->last_free
    = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 1; // set this up
  keybuf[0] = 0;					// clear this

  SHM_GET(cblk[0]->mem_ref)->right_ptr = blk[level]->block;		// point at it
  Copy_data(cblk[0], trailings);			// copy trailings
  cblk[2] = blk[level];					// save this one
  blk[level] = cblk[0];					// orig blk again
  idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at it
  iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at it
  for (i = trailings; i <= SHM_GET(blk[level]->mem_ref)->last_idx; i++)
  { chunk = (cstring *) &iidx[idx[i]];			// point at the chunk
    record = (cstring *) &chunk->buf[chunk->buf[1]+2]; // point at the dbc
    record->len = NODE_UNDEFINED;			// junk it
  }
  Tidy_block();						// tidy it

  s = Insert(&db_var.slen, data);			// attempt to insert
  if (s >= 0)						// if OK
  { goto fix_keys;					// exit **4**
  }
  else if (s != -(ERRMLAST+ERRZ62))
  { return s;						// error!
  }
  if (trailings == LOW_INDEX)				// if was first node
  { return -(ERRMLAST+ERRZ61);				// stuffed
  }

  blk[level] = cblk[2];					// new blk again
  s = Insert(&db_var.slen, data);			// attempt to insert
  if (s >= 0)						// if OK
  { goto fix_keys;					// exit **5**
  }
  else if (s != -(ERRMLAST+ERRZ62))
  { return s;						// error!
  }

  s = New_block();					// new blk for insert
  if (s < 0)						// if failed
  { mv1_panic("Set_data: Failed to get new block for insert");
  }
  SHM_GET(blk[level]->mem_ref)->type = SHM_GET(cblk[0]->mem_ref)->type;		// copy type
  SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(cblk[0]->mem_ref)->right_ptr; // copy RL
  SHM_GET(blk[level]->mem_ref)->global = SHM_GET(cblk[0]->mem_ref)->global;	// copy global name
  SHM_GET(blk[level]->mem_ref)->last_idx = LOW_INDEX - 1;		// unused block
  SHM_GET(blk[level]->mem_ref)->last_free
    = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 1; // set this up
  keybuf[0] = 0;					// clear this

  SHM_GET(cblk[0]->mem_ref)->right_ptr = blk[level]->block;		// point at it
  cblk[1] = blk[level];					// remember it
  s = Insert(&db_var.slen, data);			// insert it
  if (s < 0)						// failed?
  { mv1_panic("Set_data: Insert of new in new failed (opt=6)");
  }							// exit **6**

fix_keys:

  blk[level] = NULL;					// clear this
  for (i = level - 1; i >= 0; i--)			// scan ptr blks
  { 
    if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 2)			// if changed
    { if (blk[level] == NULL)				// list empty
      { SHM_SET(blk[i]->dirty_ref, blk[i]);				// point at self
	TXSET(blk[i]);
      }
      else
      { SHM_SET(blk[i]->dirty_ref, blk[level]);			// else point at prev
	TXSET(blk[i]);
      }
      blk[level] = blk[i];				// remember this one
    }
    else if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 1)		// if reserved
    { SHM_SET(blk[i]->dirty_ref, NULL);				// clear it
    }
  }
  for (i = 0; i < 4; i++)				// scan cblk[]
  { if (cblk[i] == NULL)				// if empty
    { continue;						// ignore it
    }
    TXSET(cblk[i]);					// block changed: new version
    if (SHM_GET(cblk[i]->dirty_ref) == (gbd *) 1)			// not queued
    { if (blk[level] == NULL)				// list empty
      { SHM_SET(cblk[i]->dirty_ref, cblk[i]);			// point at self
	TXSET(cblk[i]);
      }
      else
      { SHM_SET(cblk[i]->dirty_ref, blk[level]);			// else point at prev
	TXSET(cblk[i]);
      }
      blk[level] = cblk[i];				// remember this one
    }
  }
  if (blk[level] != NULL)				// if something there
  { Queit();						// que that lot
  }
  for (i = 1; i < 4; i++)				// scan cblk[] again
  { if (cblk[i] != NULL)				// if there
    { s = Add_rekey(cblk[i]->block, this_level);	// que a fix
    }
  }							// end fix key loop
  return Re_key();					// re-key and return
}

// vim:ts=8:sw=8:et
