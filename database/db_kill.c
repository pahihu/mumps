// File: mumps/database/db_kill.c
//
// module database - Database Functions, Kill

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
#include <sys/types.h>               			// lepard seems to want this
#include "mumps.h"					// standard includes
#include "database.h"					// database protos
#include "proto.h"					// standard prototypes
#include "error.h"					// error strings
#include "dgp_database.h"				// for replication

//-----------------------------------------------------------------------------
// Function: Kill_data
// Descript: Remove the sub-tree described by db_var
// Input(s): none
// Return:   0 -> Ok, negative MUMPS error
//

short Kill_data()				        // remove tree
{ return Kill_data_ex(KILL_ALL);
}

//-----------------------------------------------------------------------------
// Function: Kill_data_ex
// Descript: Remove the sub-tree described by db_var
// Input(s): what - KILL_VAL/KILL_SUBS/KILL_ALL
// Return:   0 -> Ok, negative MUMPS error
//

short Kill_data_ex(int what)				// remove tree
{ short s;						// for functs
  int i;						// a handy int
  int j;						// and another
  gbd *rblk[MAXTREEDEPTH];				// right side tree
  gbd *leftblk;						// save left side tree
  gbd *ptr;						// spare ptr
  int rlevel;						// level in rblk[]
  u_int blknum;						// for block numbers
  u_char tmp[2*MAX_NAME_BYTES];				// spare string
  int top;						// top in complex kill
  u_char *p;						// a handy ptr
  cstring *c;						// and another
  u_int *ui;						// and another
  int save_level;                                       // save level 

  bzero(rekey_blk, MAXREKEY * sizeof(u_int));		// clear that table
  bzero(rekey_lvl, MAXREKEY * sizeof(int));		// and that table

  SemOp( SEM_GLOBAL, -curr_lock);			// release read lock

  SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0;  // clear last

  writing = 1;						// say we are killing
  Ensure_GarbQ();                                       // ensure this many
  s = DB_WriteGuard();
  if (s < 0) return s;

  TX_NEXT;
  level = 0;						// reset level
  s = Get_data(0);					// attempt to get it
  if ((s < 0) && (s != -ERRM7))				// error, not undef
  { Release_GBDs(1);
    return s;						// return it
  }
  if ((SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_available) &&
      (SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_requested) &&
      (partab.jobtab->last_block_flags[volnum - 1] & 
                                        GL_JOURNAL))    // if journaling
  { jrnrec jj;						// jrn structure
    jj.action = JRN_KILL;				// doing kill
    jrn_kill_what = (u_char) what;                      // KILL, KVALUE, ...
    jj.uci = db_var.uci;				// copy UCI
    //jj.name.var_qu = db_var.name.var_qu;		// global name
    jj.name.var_xu = db_var.name.var_xu;		// global name
    jj.slen = db_var.slen;				// subs length
    bcopy(db_var.key, jj.key, jj.slen);			// copy key
    DoJournal(&jj, NULL);				// and do it
  }

  ptr = 0;						// init ptr
  if ((db_var.slen == 0) && (KILL_VAL & what))	        // full global kill?
  { 
FullGlobalKill:
    Release_GBDs(1);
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
    s = Locate(tmp);					// search for it
    if (s == -ERRM7)
    { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// if reserved
      { SHM_SET(blk[level]->dirty_ref, NULL);			// clear it
      }
      return 0;						// nothing to do
    }
    Allign_record();					// align
    blknum = *(u_int *) record;				// remember the block
    if (KILL_ALL == what)
    { *(u_int *) record = PTR_UNDEFINED;		// mark as junk
      Tidy_block();					// and tidy it
    }
    else
      ((u_int *) record)[1] &= ~GL_TOP_DEFINED;         // clear top node

    TXSET(blk[level]);						// block changed: new version
    if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if reserved
    { SHM_SET(blk[level]->dirty_ref, blk[level]);			// set it
      Queit();						// and que for write
    }
    if (KILL_ALL == what)
      Garbit(blknum);					// garbage the block
    else
    { save_level = level;
      level = 0;
      s = Get_data(0);
      if ((s < 0) && (s != -ERRM7))
        return s;
      chunk = (cstring *) &iidx[idx[LOW_INDEX]];	// point at the chunk
      record = (cstring *) &chunk->buf[chunk->buf[1] + 2]; // point at record
      record->len = 0;			                // mark empty
      TXSET(blk[level]);						// block changed: new version
      if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)
      { SHM_SET(blk[level]->dirty_ref, blk[level]);
        Queit();
      }
      level = save_level;
    }
    ClearLastBlk();                                     // zot last_blk[]
    level--;						// backup a level

    return 0;						// and exit
  }							// end full kill

  SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0;  // clear last
  Release_GBDs(0);

  db_var.key[db_var.slen++] = 255;			// modify key
  s = Get_data(0);					// attempt to get it
  if (s != -ERRM7)					// must be undefined
  { return -(ERRMLAST+ERRZ61);				// database stuffed
  }
  db_var.slen--;					// put count back

  rlevel = level;					// number in right side
  for (i = 0; i <= level; i++)				// for each level
  { rblk[i] = blk[i];					// copy gbd
  }
  level = 0;						// reset level
  SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[MV1_PID] = 0;  // clear last
  s = Get_data(-1);					// get left side
  if ((s < 0) && (s != -ERRM7))				// error, not undef
  { return s;						// return it
  }				// WARNING: This leaves blocks reserved
  if (rlevel != level)					// check this
  { mv1_panic("Kill_data: left level not equal right level");// die
  }
  for (level = 0; level < rlevel; level++)		// scan the levels
  { if (blk[level + 1] != rblk[level + 1])		// check following lvl
    { break;						// end loop
    }
  }
  if (level == rlevel)					// all in 1 data block
							// NEVER first one
  { i = Index;						// start here
    while (i <= SHM_GET(blk[level]->mem_ref)->last_idx)		// while in block
    { chunk = (cstring *) &iidx[idx[i]];		// point at the chunk
      bcopy(&chunk->buf[2], &keybuf[chunk->buf[0]+1],
            chunk->buf[1]);				// fix the key
      keybuf[0] = chunk->buf[0] + chunk->buf[1];	// and the size
      if ((keybuf[0] < db_var.slen) ||			// new key too small
	  (bcmp(&keybuf[1], &db_var.key, db_var.slen)))	// or different
      { break;						// quit loop
      }
      if (0 == (KILL_VAL & what))                       // don't kill value
      { if ((keybuf[0] == db_var.slen) &&               // if value, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
        { i++;                                          //   skip
          continue;
        }
      }
      else if (0 == (KILL_SUBS & what))                 // don't kill subs
      { if ((keybuf[0] > db_var.slen) &&                // if subs, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
        { i++;                                          // skip
          continue;
        }
      }
      record = (cstring *) &chunk->buf[chunk->buf[1] + 2]; // point at record
      record->len = NODE_UNDEFINED;			// mark not reqd
      i++;						// point at next
    }							// end removing recs

    Tidy_block();					// tidy the block
    if ((!db_var.slen) &&                               // KVALUE on global
        (KILL_VAL & what))
    { s = Locate_next(0);                               // subscripted nodes ?
      if ((0 > s) && (s != -ERRM7))                     // got an error
        return s;                                       //   return
      if (-ERRM7 == s)                                  // no more nodes
      { what = KILL_ALL;                                //   do a full kill
        goto FullGlobalKill;                          
      }
    }
    TXSET(blk[level]);						// block changed: new version
    if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)			// if reserved
    { SHM_SET(blk[level]->dirty_ref, blk[level]);			// set it
      Queit();						// and que for write
    }

    for (level = 0; level < rlevel; level++)		// scan the levels
    { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)		// reserved?
      { SHM_SET(blk[level]->dirty_ref, NULL);			// yes, clear it
      }
    }
    return 0;					        // and exit
  }							// end all in 1

// We need to do a multi block kill - we now have:
// top common block at [level] in both trees
// left edge -> blk[]           rblk[] <- right edge
// the bottom level is [rlevel] in both trees
// Note: it is possible that no killable nodes live in the left edge,
//	 and we will never point at Index LOW_INDEX in the left edge
//       BUT, the RL may have to be changed.

  top = level;						// save for ron
  for (i = 0; i < top; i++)				// scan upper bit
  { if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 1)			// reserved?
    { SHM_SET(blk[i]->dirty_ref, NULL);				// yes, clear it
    }
  }
  for (level = top; level <= rlevel; level++)		// scan left edge
  { s = Locate(&db_var.slen);				// locate the record
    if ((s < 0) && (s != -ERRM7))			// error?
    { return s;						// give up
    }				// WARNING: This leaves blocks reserved
    for (i = Index; i <= SHM_GET(blk[level]->mem_ref)->last_idx; i++) // scan block
    { chunk = (cstring *) &iidx[idx[i]];		// point at the chunk
      bcopy(&chunk->buf[2], &keybuf[chunk->buf[0]+1],
	    chunk->buf[1]);				// update the key
      keybuf[0] = chunk->buf[0] + chunk->buf[1];	// and the size
      if ((keybuf[0] < db_var.slen) ||			// new key too small
	  (bcmp(&keybuf[1], &db_var.key, db_var.slen)))	// or different
      { break;						// quit loop
      }
      if (0 == (KILL_VAL & what))                       // don't kill value
      { if ((keybuf[0] == db_var.slen) &&               // if value, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
          continue;                                     //   skip
      }
      else if (0 == (KILL_SUBS & what))                 // don't kill subs
      { if ((keybuf[0] > db_var.slen) &&                // if subs, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
          continue;                                     // skip
      }
      record = (cstring *) &chunk->buf[chunk->buf[1]+2]; // point at the dbc

      if (level != rlevel)				// if a pointer blk
      { Allign_record();				// allign the pointer
	j = *(int *) record;				// get blk#
	if (j != rblk[level + 1]->block)		// if not right edge
	{ Garbit(j);					// garbage it
	}
        *(int *) record = PTR_UNDEFINED;		// mark as junk
      }
      else						// its a data blk
      { record->len = NODE_UNDEFINED;			// mark as junk
      }
      SHM_GET(blk[level]->mem_ref)->flags |= BLOCK_DIRTY;		// mark it so
    }							// end block scan
    if (SHM_GET(blk[level]->mem_ref)->flags & BLOCK_DIRTY)		// if we changed it
    { Tidy_block();					// tidy it
    }
    if (level > top)					// not at top
    { SHM_GET(blk[level]->mem_ref)->right_ptr = rblk[level]->block;	// hook to right edge
    }
  }							// end left edge scan

  for (level = rlevel; level > top; level--)		// scan right edge (up)
  { leftblk = blk[level];				// save left here
    blk[level] = rblk[level];				// get right one
    idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at the block
    iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at the block
    Index = LOW_INDEX;					// start at the start
    while (Index <= SHM_GET(blk[level]->mem_ref)->last_idx)		// scan the block
    { chunk = (cstring *) &iidx[idx[Index]];		// point at the chunk
      bcopy(&chunk->buf[2], &keybuf[chunk->buf[0]+1],
	    chunk->buf[1]);				// update the key
      keybuf[0] = chunk->buf[0] + chunk->buf[1];	// and the size
      if ((keybuf[0] < db_var.slen) ||			// new key too small
	  (bcmp(&keybuf[1], &db_var.key, db_var.slen)))	// or different
      { break;						// quit loop
      }
      if (0 == (KILL_VAL & what))                       // don't kill value
      { if ((keybuf[0] == db_var.slen) &&               // if value, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
        { Index++;                                      // skip
          continue;
        }
      }
      else if (0 == (KILL_SUBS & what))                 // don't kill subs
      { if ((keybuf[0] > db_var.slen) &&                // if subs, then
            (0 == bcmp(&keybuf[1], &db_var.key, db_var.slen)))
        { Index++;                                      // skip
          continue;
        }
      }
      record = (cstring *) &chunk->buf[chunk->buf[1]+2]; // point at the dbc
      if (level != rlevel)				// if a pointer blk
      { Allign_record();				// allign the pointer
	j = *(int *) record;				// get blk#
	if (rblk[level + 1] != NULL)			// if there is level up
	{ if (j != rblk[level + 1]->block)		// if not right edge
	  { Garbit(j);					// garbage it
	  }
        }
	else						// no level up
	{ Garbit(j);					// garbage it anyway
	}
        *(int *) record = PTR_UNDEFINED;		// mark as junk
      }
      else						// it's data
      { record->len = NODE_UNDEFINED;			// mark as junk
      }
      SHM_GET(blk[level]->mem_ref)->flags |= BLOCK_DIRTY;		// mark it so
      Index++;						// next
    }							// end block scan
    if (SHM_GET(blk[level]->mem_ref)->flags & BLOCK_DIRTY)		// if we changed it
    { Tidy_block();					// tidy it
    }

    if ((level < rlevel) &&				// if in a ptr blk
	(rblk[level + 1] != NULL))			// and is lower level
    { idx = (u_short *) SHM_GET(rblk[level + 1]->mem_ref);		// point at the block
      iidx = (int *) SHM_GET(rblk[level + 1]->mem_ref);		// point at the block
      chunk = (cstring *) &iidx[idx[LOW_INDEX]];	// point at first chunk
      p = &chunk->buf[1];				// point at the key
      s = Locate(p);					// see if it's there
      if (s == -ERRM7)					// if it isn't
      { c = (cstring *) tmp;				// point at this
	c->len = 4;					// the size
        ui = (u_int *) c->buf;				// point the int here
        *ui = rblk[level + 1]->block;			// get the block#
        s = Insert(p, c);				// insert the node
	DBG(mv1log(0,"Kill_data: rekey1 blk=%d at %d into %d",rblk[level+1]->block,level+1,blk[level]->block));
	if (s == -(ERRMLAST+ERRZ62))
	{ s = Add_rekey(rblk[level + 1]->block, level + 1); // do it later
	}
	else if (s < 0)
	{ return s;					// error!
	}
      }							//
    }							// end of insert ptr

    if (((((SHM_GET(leftblk->mem_ref)->last_free*2 + 1 - SHM_GET(leftblk->mem_ref)->last_idx)*2)
        +((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2))
	> (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size - BLK_HDR_SIZE))
                                                        // if will fit in 1
	|| (SHM_GET(blk[level]->mem_ref)->last_idx < LOW_INDEX))	// or empty blk
    { ptr = blk[level];					// right edge
      blk[level] = leftblk;				// left edge
      idx = (u_short *) SHM_GET(blk[level]->mem_ref);		// point at the block
      iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at the block
      if (SHM_GET(ptr->mem_ref)->last_idx > LOW_INDEX-1)		// if any data
      { DBG(mv1log(0,"Kill_data: will fit in 1, blk=%d\n",blk[level]->block));
        Copy_data(ptr, LOW_INDEX);			// copy to left edge
      }
      else
        DBG(mv1log(0,"Kill_data: ptr was empty\n"));
      SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(ptr->mem_ref)->right_ptr;	// copy right ptr
      SHM_GET(ptr->mem_ref)->type = 65;				// say type = data!!
      TXSET(ptr);					// block changed: new version
      ptr->last_accessed = MTIME(0) + 86400;	        // clear last access
      REFD_MARK(ptr);
      Garbit(ptr->block);				// dump the block
      rblk[level] = NULL;				// mark gone
    }							// end move to one
    blk[level] = leftblk;				// restore left edge
  }							// end right edge scan

// Now ensure that the right edge has a pointer in [top] - (level == top)
  if (rblk[top + 1] != NULL)				// and there is level+1
  { idx = (u_short *) SHM_GET(rblk[top + 1]->mem_ref);		// point at the block
    iidx = (int *) SHM_GET(rblk[top + 1]->mem_ref);			// point at the block
    chunk = (cstring *) &iidx[idx[LOW_INDEX]];		// point at the chunk
    p = &chunk->buf[1];					// point at the key
    s = Locate(p);					// see if it's there
    if (s == -ERRM7)					// if it isn't
    { c = (cstring *) tmp;				// point at this
      c->len = 4;					// the size
      ui = (u_int *) c->buf;				// point the int here
      *ui = rblk[level + 1]->block;			// get the block#
      s = Insert(p, c);					// insert the node
      DBG(mv1log(0,"Kill_data: rekey2 blk=%d at %d into %d",rblk[level+1]->block,level+1,blk[level]->block));
      if (s == -(ERRMLAST+ERRZ62))
      { s = Add_rekey(rblk[level + 1]->block, level + 1); // do it later
      }
      else if (s < 0)
      { return s;					// error!
      }
    }							// end of insert ptr
  }							// end ptr level
  level = MAXTREEDEPTH - 1;				// a usefull level
  blk[level] = NULL;					// clear this
  for (i = top; i <= rlevel; i++)			// scan left list
  { TXSET(blk[i]);					// block changed: new version
    if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 1)			// reserved?
    { if (blk[level] == NULL)				// if list not started
      { SHM_SET(blk[i]->dirty_ref, blk[i]);				// point at self
	TXSET(blk[i]);
      }							// end start of list
      else						// just add it in
      { SHM_SET(blk[i]->dirty_ref, blk[level]);			// point at previous
	TXSET(blk[i]);
      }
      blk[level] = blk[i];				// remember this one
    }
  }							// end scan
  for (i = top + 1; i <= rlevel; i++)			// scan right list
  { if (rblk[i] != NULL)				// if anything there
    { TXSET(rblk[i]);					// block changed: new version
      if (SHM_GET(rblk[i]->dirty_ref) == (gbd *) 1)			// reserved?
      { if (blk[level] == NULL)				// if list not started
        { SHM_SET(rblk[i]->dirty_ref, rblk[i]);			// point at self
	  TXSET(rblk[i]);
        }						// end start of list
        else						// just add it in
        { SHM_SET(rblk[i]->dirty_ref, blk[level]);			// point at previous
	  TXSET(rblk[i]);
        }
        blk[level] = rblk[i];				// remember this one
      }
    }							// end not NULL
  }							// end scan

  if (blk[level] != NULL)				// anything to que
  { Queit();						// yes - do so
  }							// end right edge stuff

  ClearLastBlk();                                       // zot last_blk[]

  return Re_key();					// re-key and return
}
