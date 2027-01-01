// File: mumps/database/db_util.c
//
// module database - Database Functions - Utilities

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


#include <stdio.h>                                      // always include
#include <stdlib.h>                                     // these two
#include <string.h>                                     // for bcopy
#include <strings.h>
#include <unistd.h>                                     // for file reading
#include <time.h>                                       // for gbd stuff
#include <errno.h>                                      // for errno
#include <fcntl.h>                                      // for expand
#include <ctype.h>                                      // for gbd stuff
#include <sys/types.h>                                  // for semaphores
#include <sys/ipc.h>                                    // for semaphores
#include <sys/shm.h>
#include <sys/sem.h>                                    // for semaphores
#include <sys/stat.h>                                   // for fchmod
#include "mumps.h"                                      // standard includes
#include "database.h"                                   // database protos
#include "proto.h"                                      // standard prototypes
#include "error.h"                                      // error strings

//-----------------------------------------------------------------------------
// Function: Insert
// Descript: Insert the supplied key and data in blk[level]
// Input(s): Pointer the the key and data to insert
// Return:   String length -> Ok, negative MUMPS error -(ERRMLAST+ERRZ62)
//

short Insert(u_char *key, cstring *data)		// insert a node
{ int i;                                                // a handy int
  int isdata;                                           // data/ptr flag
  int rs;                                               // required size
  short s;                                              // for funcs
  u_char ccc;                                           // common char count
  u_char ucc;                                           // uncommon char count
  u_int flags = 0;                                      // for $GLOBAL

  isdata = ((SHM_GET(blk[level]->mem_ref)->type > 64) &&             // data block and
            (level));                                   // not the directory

  if (SHM_GET(blk[level]->mem_ref)->last_idx > LOW_INDEX - 1)        // if some data
  { s = Locate(key);                                  	// search for it
    if (s >= 0)                                       	// if found
    { return -(ERRMLAST+ERRZ61);                      	// database stuffed
    }
    else if (s != -ERRM7)                             	// for any other error
    { return s;                                       	// exit
    }
  }
  else                                                  // empty block
  { Index = LOW_INDEX;                                  // start
    idx = (u_short *) SHM_GET(blk[level]->mem_ref);                  // point at the block
    iidx = (int *) SHM_GET(blk[level]->mem_ref);                     // point at the block
  }
  if (!level)                                           // insert in GD
  { chunk = (cstring *) &iidx[idx[LOW_INDEX]];          // point at $G chunk
    record = (cstring *) &chunk->buf[chunk->buf[1] + 2];
    Allign_record();                                    // allign it
    flags = ((u_int *) record)[1];                      // get default flags
    partab.jobtab->last_block_flags[volnum - 1] = flags;
  }

  keybuf[0] = 0;                                      	// clear keybuf
#ifdef MV1_CCC
  Build_KeyBuf(Index - 1, &keybuf[0], KEY_COPY);        // rebuild keybuf[]
#else
  Build_KeyBuf(Index - 1, &keybuf[0], KEY_COPY);
#endif

  ccc = 0;            // start here
#ifdef MV1_CCC_DOCOMP
  if ((key[0]) && (keybuf[0]))                          //   and any there
  { 
    u_char keylen = key[0] < keybuf[0] ? key[0] : keybuf[0];
    for (ccc = 1; ccc <= keylen; ccc++)
      if (key[ccc] != keybuf[ccc])
        break;
    ccc--;
    /*
    while (key[ccc + 1] == keybuf[ccc + 1])             // while the same
    { if ((ccc == key[0]) || (ccc == keybuf[0]))        // at end of either
      { break;                                          // done
      }
      ccc++;                                            // increment ptr
    }
    */
  }
#endif
  ucc = key[0] - ccc;                                   // and this
  rs = sizeof(short) + 2                                // chunksiz + ccc + ucc
         + ucc + data->len;                             // + key + data
  if (isdata)                                           // if it's a data blk
  { rs += sizeof(short);                                // add the dbc size
  }
  else if (!level)                                      // if GD
  { rs += 4;                                            // allow for flags
  }
  rs = ((rs + 3) >> 2) << 2;				// round it up
  rs += 4;                                              // allow for the Index

  if (rs > ((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2))
  { if (!(SHM_GET(blk[level]->mem_ref)->flags & BLOCK_DIRTY))        // if block is clean
    { return -(ERRMLAST+ERRZ62);                        // say no room
    }
    Tidy_block();                                       // tidy it
    if (rs > ((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2))
    { return -(ERRMLAST+ERRZ62);                        // say no room
    }
  }                                                     // it will now fit
  rs -= 4;                                              // rs now chunksize

  for (i = SHM_GET(blk[level]->mem_ref)->last_idx; i>=Index; i--)    // the trailing ones
  { idx[i + 1] = idx[i];                                // get copied down
  }
  idx[Index] = SHM_GET(blk[level]->mem_ref)->last_free - (rs / 4) + 1; // where it goes
  chunk = (cstring *) &iidx[idx[Index]];                // as an address
  record = (cstring *) &chunk->buf[ucc + 2];            // where the data goes
  chunk->len = rs;                                      // store chunk size
  chunk->buf[0] = ccc;                                  // this bit
  chunk->buf[1] = ucc;                                  // then this
  bcopy(&key[ccc + 1], &chunk->buf[2], ucc);            // then the key bit
  if (isdata)                                           // for data blk
  { record->len = data->len;                            // copy the length
    bcopy(data->buf, record->buf, data->len);           // then the data
  }
  else                                                  // it's a pointer
  { Allign_record();                                    // allign it
    bcopy(data->buf, record, sizeof(int));              // the block number
    if (!level)                                         // if GD
    { ((u_int *) record)[1] = flags;                    // set/clear the flags
    }
  }
  SHM_GET(blk[level]->mem_ref)->last_free -= (rs / 4);               // redo last_free
  SHM_GET(blk[level]->mem_ref)->last_idx++;                          // add to the index
  SHM_GET(blk[level]->mem_ref)->flags |= BLOCK_DIRTY;                // mark dirty

#ifdef MV1_LOCATE_DEBUG
  LocateCountP(blk[level],key,__FILE__,__LINE__);
#endif

  return 0;                                             // done
}

//-----------------------------------------------------------------------------
// Function: Mark_changes
// Descript: Mark the specified block as changed
// Input(s): vol - volume index, block number
// Return:   none
// Note:     Must hold a write lock before calling this function
//

void Mark_changes(int vol, int blknum)                	// mark changes
{ u_int off;                                            // chunk offset
  u_int msk;						// bit mask

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted
  ASSERT(0 < blknum && blknum <= SHM_GET(shm_vols[vol]->vollab_ref)->max_block);

  off = blknum / (8*sizeof(u_char));			// offset
  msk = 1 << (blknum & (8*sizeof(u_char) - 1));		// bit mask

  ASSERT(0 <= off);
  ASSERT(off < 
	(SHM_GET(shm_vols[vol]->vollab_ref)->header_bytes - SIZEOF_LABEL_BLOCK) /
 	 sizeof(u_char));

  if (0 == (SHM_GET(shm_vols[vol]->chgmap_ref)[off] & msk))	// was off ?
  { shm_vols[vol]->blkchanged++;			//   count as changed
  }
  SHM_GET(shm_vols[vol]->chgmap_ref)[off] |=msk;

  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Queit2
// Descript: Que the gbd p_gbd - links already setup
// Input(s): the gbd to queue
// Return:   0 - on success, 1 - on failed (queue empty)
// Note:     Must hold a write lock before calling this function
//

void Queit2(gbd *p_gbd,
            const char *caller_path, int caller_line)   // que a gbd for write
{ gbd *ptr;                                       	// a handy ptr
#ifdef MV1_CKIT
  bool result;
#else
  int i;                                                // a handy int
#endif

  ASSERT(0 < volnum);                                   // valid volnum
  ASSERT(volnum <= MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[volnum-1]->vollab_ref));        // mounted

  // LastBlock = 0;                                     // zot Locate() cache
  ptr = p_gbd;                                          // point at the block
  // fprintf(stderr,"Queit: %d",ptr->block);
  shm_vols[volnum-1]->stats.logwt++;                 // incr logical
  if (shm_vols[volnum-1]->track_changes)		// track changes ?
  { Mark_changes(volnum-1, ptr->block);			//   mark blk as changed
  }
#ifdef MV1_LOCATE_DEBUG
  LocateAllP(ptr,level,__FILE__,__LINE__);
#endif
  ASSERT2(0 <= ptr->hash);                              // ensure chained
  while (SHM_GET(ptr->dirty_ref) != ptr)                             // check it
  { ptr = SHM_GET(ptr->dirty_ref);                                   // point at next
    ASSERT2(0 <= ptr->hash);                            // ensure chained
    // fprintf(stderr," %d",ptr->block);
    shm_vols[volnum-1]->stats.logwt++;               // incr logical
    if (shm_vols[volnum-1]->track_changes)		// track changes ?
    { Mark_changes(volnum-1, ptr->block);		//   mark blk as changed
    }
#ifdef MV1_LOCATE_DEBUG
    LocateAllP(ptr,-1,__FILE__,__LINE__);
#endif
  }
  // fprintf(stderr,"\r\n");

  if (curr_lock != WRITE)
  { char msg[32];
    sprintf(msg, "Queit(): curr_lock = %d", curr_lock);
    mv1_panic(msg);
  }

#ifdef MV1_CKIT
  result = ck_ring_enqueue_spmc(
                &shm_vols[0]->dirtyQ,
    &shm_vols[0]->dirtyQBuffer[0],
    (void *)ShmEncode((uintptr_t)p_gbd));
  if (false == result)
  { mv1_panic("Queit(): dirtyQ overflow");
  }
#else
  // we have the WRITE lock, at least NUM_DIRTY/2 is free
  i = shm_vols[0]->dirtyQw;                          // where to put it
  if (SHM_GET(shm_vols[0]->dirtyQ_ref[i]) != NULL)
  { mv1_panic("Queit(): dirtyQ overflow");
  }
  SHM_SET(shm_vols[0]->dirtyQ_ref[i], p_gbd);                    // stuff it in
  shm_vols[0]->dirtyQw = (i + 1) & (NUM_DIRTY - 1);  // reset ptr
#endif

  return;                                               // and exit
}

#define MAX_GARB  (2*NUM_GARB)
u_int garbedBlocks[MAX_GARB];
int initGarbed = 1;

int CheckGarbed(int blknum, int *pos)
{ int i, x;

  if (initGarbed)
  { bzero(garbedBlocks, sizeof(garbedBlocks));
    initGarbed = 0;
    *pos = blknum & (MAX_GARB - 1);
    return 0;
  }

  x = blknum & (MAX_GARB - 1);
  for (i = 0; i < MAX_GARB; i++)
  { if (!garbedBlocks[x])
    { *pos = x;
      return 0;
    }
    if (blknum == garbedBlocks[x])
      return 1;
    x = (x + 1) & (MAX_GARB - 1);
  }
  *pos = 0;
  return 0;
}

void AddGarbed(int pos, int blknum)
{ int i, x;

  x = pos;
  for (i = 0; i < MAX_GARB; i++)
  { if (!garbedBlocks[x])
    { garbedBlocks[x] = blknum;
      return;
    }
    x = (x + 1) & (MAX_GARB - 1);
  }
}

//-----------------------------------------------------------------------------
// Function: Garbit
// Descript: Que the block passed in for garbage collection
// Input(s): block number
// Return:   none
// Note:     Must hold a write lock before calling this function
//

void GarbitEx(int blknum,char *path,int lno)            // que a blk for garb
{ 
#ifdef MV1_CKIT
  void *qentry;                                         // queue entry
  bool result;                                          // ck result
#else
  int i;                                                // a handy int
#endif
  int garbPos;                                          // garbedBlocks[] pos

  ASSERT(0 < volnum);                                   // valid vol[] index
  ASSERT(volnum <= MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[volnum-1]->vollab_ref));        // mounted

  if (CheckGarbed(blknum, &garbPos))
    return;
  AddGarbed(garbPos, blknum);

  blknum = VOLBLK(volnum-1,blknum);                     // reformat (vol,blkno)

  if (curr_lock != WRITE)
  { char msg[32];
    sprintf(msg, "Garbit(): curr_lock = %d", curr_lock);
    mv1_panic(msg);
  }

  DBG(mv1log(0,"Garbit: blk=%d (%s:%d)",blknum,path,lno));

#ifdef MV1_CKIT
  qentry = (void*) blknum;
  result = ck_ring_enqueue_spmc(
                &shm_vols[0]->garbQ,
    &shm_vols[0]->garbQBuffer[0],
    qentry);
  if (result == false)
  { mv1_panic("Garbit(): garbQ overflow");
  }
#else
  // we have the WRITE lock
  i = shm_vols[0]->garbQw;                           // where to put it
  if (shm_vols[0]->garbQ[i] != 0)
  { mv1_panic("Garbit(): garbQ overflow");
  }
  shm_vols[0]->garbQ[i] = blknum;                    // stuff it in
  shm_vols[0]->garbQw = (i + 1) & (NUM_GARB - 1);    // reset ptr
#endif
  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Free_block
// Descript: Remove the specified block from the map
// Input(s): block number
// Return:   none
// Note:     Must hold a write lock before calling this function
//

void Free_block(int vol, int blknum)                    // free blk in map
{ int i;                                                // a handy int
  int off;                                              // and another
  u_char *map;                                          // map pointer

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  map = ((u_char *) SHM_GET(shm_vols[vol]->map_ref));             // point at it
  i = blknum >> 3;                                      // map byte
  off = blknum & 7;                                     // bit number
  off = 1 << off;                                       // convert to mask
  if ((map[i] & off) == 0)                              // if it's already free
  { return;                                             // just exit
  }
  ATOMIC_INCREMENT(shm_vols[vol]->stats.blkdeall);   // update stats
  map[i] &= ~off;                                       // clear the bit
  if (SHM_GET(shm_vols[vol]->first_free_ref) > (void *) &map[i])  // if earlier
  { SHM_SET(shm_vols[vol]->first_free_ref, &map[i]);             // reset first free
  }
  Mark_map_dirty(vol, blknum);
  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Used_block
// Descript: Add the specified block to the map
// Input(s): block number
// Return:   none
// Note:     Must hold a write lock before calling this function
//           The caller must have ensured that, if there is a map
//           scan in progress, this block is less than "upto".
//           This is only called from database/db_view.c
//

void Used_block(int vol, int blknum)                    // set blk in map
{ int i;                                                // a handy int
  int off;                                              // and another
  u_char *map;                                          // map pointer

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             //  mounted

  map = ((u_char *) SHM_GET(shm_vols[vol]->map_ref));             // point at it
  i = blknum >> 3;                                      // map byte
  off = blknum & 7;                                     // bit number
  off = 1 << off;                                       // convert to mask
  if ((map[i] & off))                                   // if it's already used
  { return;                                             // just exit
  }
  ATOMIC_INCREMENT(shm_vols[vol]->stats.blkalloc);   // update stats
  map[i] |= off;                                        // set the bit
  Mark_map_dirty(vol, blknum);
  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Tidy_block
// Descript: Tidy the current block
// Input(s): none
// Return:   none
// Note:     Must hold a write lock before calling this function
//       This function ommits records with dbc = NODE_UNDEFINED
//       This function ommits pointers with record = PTR_UNDEFINED
//

void Tidy_block(void)					// tidy current blk
{ gbd *ptr;                                             // a handy pointer
  DB_Block *btmp;                                       // ditto

  ptr = blk[level];                                     // remember current
  Get_GBD();                                            // get another
  ASSERT(blk[level] != ptr);
  bzero(SHM_GET(blk[level]->mem_ref), SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size); // zot
  SHM_GET(blk[level]->mem_ref)->type = SHM_GET(ptr->mem_ref)->type;               // copy type

  if (!level)                                           // if it's a GD
  { SHM_GET(blk[level]->mem_ref)->type |= 64;                        // ensure it's data
  }

  SHM_GET(blk[level]->mem_ref)->right_ptr = SHM_GET(ptr->mem_ref)->right_ptr;     // copy RL
  SHM_GET(blk[level]->mem_ref)->global = SHM_GET(ptr->mem_ref)->global;           // copy global name
  SHM_GET(blk[level]->mem_ref)->last_idx = LOW_INDEX - 1;            // unused block
  SHM_GET(blk[level]->mem_ref)->last_free
        = (SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size >> 2) - 1; // set this up
  Copy_data(ptr, LOW_INDEX);                            // copy entire block
  btmp = SHM_GET(blk[level]->mem_ref);                               // save this
  SHM_SET(blk[level]->mem_ref, SHM_GET(ptr->mem_ref));                           // copy in this
  SHM_SET(ptr->mem_ref, btmp);                                      // end swap 'mem'

  Free_GBD(volnum-1, blk[level]);                       // release it
  blk[level] = ptr;                                     // restore the ptr
  idx = (u_short *) SHM_GET(blk[level]->mem_ref);                    // set this up
  iidx = (int *) SHM_GET(blk[level]->mem_ref);                       // and this

#ifdef MV1_LOCATE_DEBUG
  LocateAllP(blk[level],level,__FILE__,__LINE__);
#endif

  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Mark_map_dirty
// Descript: Mark the specified 4K chunk of map as dirty
// Input(s): vol - volume index, block number
// Return:   none
// Note:     Must hold a write lock before calling this function
//

void Mark_map_dirty(int vol, int blknum)                // mark map dirty
{ int off;                                              // chunk offset

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  // NB. map is written in 4K chunks, each chunk holds
  //     data for 4K*8 blocks, each dirty_map_blocks[]
  //     entry contains a bitmap for 32 chunks.
  off = blknum >> 15;

  ASSERT((off >> 5) < MAX_MAP_CHUNKS);                  // offset should fit
  shm_vols[vol]->map_chunks[off >> 5] |= (1U << (off & 31)); // mark chunk
  shm_vols[vol]->map_dirty_flag++;                   // mark map dirty
  if (blknum && shm_vols[vol]->track_changes) Mark_changes(vol, blknum);
  return;                                               // and exit
}

//-----------------------------------------------------------------------------
// Function: Copy_data
// Descript: Copy data from "from" to blk[level]
// Input(s): from GBD and index (or flag)
// Return:   none
// Note:     Must hold a write lock before calling this function
//           All external variables describing blk[level] must be setup
//           This function ommits records with dbc = NODE_UNDEFINED
//           This function ommits pointers with record = PTR_UNDEFINED
//

void Copy_data(gbd *fptr, int fidx)			// copy records
{ int i;                                                // a handy int
  u_short *sfidx;                                       // for Indexes
  int *fiidx;                                           // int ver of Index
#ifdef MV1_CCC
  u_char fk[260];                                       // for keys
#else
  u_char *fk, *sav_fk;                               	// for keys
#endif
  int isdata;                                           // a flag
  cstring *c;                                           // reading from old
  u_char ccc;                                           // common char count
  u_char ucc;                                           // uncommon char count
  short cs;                                             // new chunk size

  isdata = ((SHM_GET(blk[level]->mem_ref)->type > 64) && (level));   // block type
  sfidx = (u_short *) SHM_GET(fptr->mem_ref);                        // point at it
  fiidx = (int *) SHM_GET(fptr->mem_ref);                            // point at it

  keybuf[0] = 0;                                        // clear this
#ifdef MV1_CCC
  Build_KeyBuf(SHM_GET(blk[level]->mem_ref)->last_idx, 		// update keybuf[]
	       &keybuf[0], KEY_COPY);
#else
  Build_KeyBuf(SHM_GET(blk[level]->mem_ref)->last_idx,
	       &keybuf[0], KEY_COPY);
  sav_fk = 0;						// full key to save
#endif

  for (i = LOW_INDEX; i <= SHM_GET(fptr->mem_ref)->last_idx; i++)    // for each Index
  { c = (cstring *) &fiidx[sfidx[i]];                   // point at chunk
#ifdef MV1_CCC
    bcopy(&c->buf[2], &fk[c->buf[0] + 1], c->buf[1]);   // copy key
    fk[0] = c->buf[0] + c->buf[1];                      // and the length
#else
    fk = &c->buf[1];					// point at the key
#endif
    if (i < fidx)                                       // copy this one
    { continue;                                         // no - just continue
    }
    c = (cstring *) &(c->buf[c->buf[1] + 2]);           // point at dbc/ptr
    if (isdata)                                         // if data
    { if (c->len == NODE_UNDEFINED)                     // junk record?
      { continue;                                       // ignore it
      }
    }
    else                                                // if a pointer
    { if ((long) c & 3)                                 // if not alligned
      { c = (cstring *) &c->buf[2 - ((long) c & 3)];    // allign
      }
      if ((*(int *) c) == PTR_UNDEFINED)                // see if that's junk
      { continue;                                       // ignore it
      }
    }
    ccc = 0;                                            // start here
#ifdef MV1_CCC_DOCOMP
    if ((fk[0]) && (keybuf[0]))                         // and if any there
    { 
      u_char keylen = fk[0] < keybuf[0] ? fk[0] : keybuf[0];
      for (ccc = 1; ccc <= keylen; ccc++)
        if (fk[ccc] != keybuf[ccc])
          break;
      ccc--;
/*
      while (fk[ccc + 1] == keybuf[ccc + 1])            // while the same
      { if ((ccc == fk[0]) || (ccc == keybuf[0]))       // at end of either
        { break;                                        // done
        }
        ccc++;                                          // increment ptr
      }
*/
    }
#endif
    ucc = fk[0] - ccc;                                  // get the ucc
    cs = 4 + ucc + (isdata ? (c->len + 2) : 4);         // chunk size = this
    if (!level)                                         // if GD
    { cs += 4;                                          // allow for flags
    }
    cs = ((cs + 3) >> 2) << 2;				// round it up

    if (cs >=
        ((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2))
    { if (fidx == -1)
      { goto Lreturn;
      }
      mv1_panic("Copy_data: about to overflow block");
    }

    SHM_GET(blk[level]->mem_ref)->last_free -= (cs / 4);             // reset free
    idx[++SHM_GET(blk[level]->mem_ref)->last_idx]
      = SHM_GET(blk[level]->mem_ref)->last_free + 1;                 // point at next chunk
    chunk = (cstring *) &iidx[SHM_GET(blk[level]->mem_ref)->last_free + 1];
    chunk->len = cs;                                    // set the size
    chunk->buf[0] = ccc;                                // ccc
    chunk->buf[1] = ucc;                                // ucc
    bcopy(&fk[ccc + 1], &chunk->buf[2], ucc);           // the key
    record = (cstring *) &chunk->buf[ucc + 2];          // point at dbc/ptr
    if (isdata)                                         // for a data block
    { record->len = c->len;                             // copy dbc
      bcopy(c->buf, record->buf, c->len);               // copy the data
      if (fidx == -1)
      { c->len = NODE_UNDEFINED;
      }
    }
    else                                                // for a pointer
    { Allign_record();                                  // ensure alligned
      *(u_int *) record = *(u_int *) c;                 // copy ptr
      if (fidx == -1)
      { *(int *) c = PTR_UNDEFINED;
      }
      if (!level)                                       // if GD
      { ((u_int *) record)[1] = ((u_int *) c)[1] & GL_FLAGS; // copy flags
      }
    }
#ifdef MV1_CCC
    bcopy(fk, keybuf, fk[0] + 1);                     	// save full key
#else
    sav_fk = fk;					// save full key ptr
#endif
  }                                                     // end copy loop
Lreturn:
#ifndef MV1_CCC
  if (sav_fk)
    bcopy(sav_fk, keybuf, sav_fk[0] + 1);         	// save full key
#endif

#ifdef MV1_LOCATE_DEBUG
  LocateAllP(blk[level],level,__PATH__,__LINE__);
#endif

  return;                                               // and exit
}


//-----------------------------------------------------------------------------
// Function: Allign_record
// Descript: Ensure that record is on a four byte boundary
// Input(s): none
// Return:   none
// Note:     Must only be called for pointer/directory blocks
//

void Allign_record()                                  	// allign record (int)
{ if ((long) record & 3)                                // if not alligned
  { record = (cstring *) &record->buf[2 - ((long) record & 3)]; // allign
  }
  return;                                               // exit
}

//-----------------------------------------------------------------------------
// Function: Compress1
// Descript: Compress one block union
// Input(s): mvar * to the key to find
//       the level to operate at
// Return:   zero or error
//

short Compress1()
{ int i;
  int curlevel;
  short s;
  u_char gtmp[2*MAX_NAME_BYTES];                        // to find glob

  writing = 1;                                          // flag writing
  Ensure_GarbQ();                                       // ensure this many
  s = DB_WriteGuard();
  if (s < 0) return s;

  curlevel = level;
  s = Get_data(curlevel);                               // get the data
  if ((s == -ERRM7) && (!db_var.slen))                  // if top
  { s = 0;                                              // it does exist
  }
  if (s == -ERRM7)                                      // if gone missing
  { Release_GBDs(0); 
    return 0;                                           // just exit
  }
  if (s < 0)                                            // any other error
  { return s;                                           // return it
  }
  if (!SHM_GET(blk[level]->mem_ref)->right_ptr)                      // if no more blocks
  { if ((level == 2) && (!db_var.slen))                 // and blk 1 on level 2
    { level = 0;                                        // look at the GD
      gtmp[1] = 128;                                    // start string key
      for (i=0; i<MAX_NAME_BYTES; i++)                  // for each char
      { if (db_var.name.var_cu[i] == '\0')              // check for null
        { break;                                        // break if found
        }
        gtmp[i+2] = db_var.name.var_cu[i];              // copy char
      }
      i +=2;                                            // correct count
      gtmp[i] = '\0';                                   // null terminate
      gtmp[0] = (u_char) i;                             // add the count
      s = Locate(gtmp);                                 // search for it
      if (s < 0)                                        // failed?
      { return s;                                       // return error
      }
      Allign_record();                                  // if not alligned
      *( (u_int *) record) = blk[2]->block;             // new top level blk
      TXSET(blk[level]);				// block changed: new version
      if (RESERVED(blk[level]))                         // if it needs queing
      { SHM_SET(blk[level]->dirty_ref, blk[level]);                 // terminate list
        Queit();                                       	// and queue it
      }
      // Now, we totally release the block at level 1 for this global
      SHM_GET(blk[1]->mem_ref)->type = 65;                           // pretend it's data
      TXSET(blk[1]);					// block changed: new version
      blk[1]->last_accessed = MTIME(0) + 86400;         // clear last access
      REFD_MARK(blk[1]);
      Garbit(blk[1]->block);                            // que for freeing

      bzero(&partab.jobtab->last_ref, sizeof(mvar));    // clear last ref
      ClearLastBlk();                                   // zot last_blk[]
      return 0;                                         // and exit
    }
    Release_GBDs(0);
    return 0;                                           // just exit
  }
  blk[level + 1] = blk[level];                          // save that
  s = Get_block(SHM_GET(blk[level]->mem_ref)->right_ptr);
  if (s < 0)                                            // if error
  { Release_GBDs(0);
    return s;                                           // just exit
  }
  i = ((SHM_GET(blk[level+1]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level+1]->mem_ref)->last_idx)*2)
    + ((SHM_GET(blk[level]->mem_ref)->last_free*2 + 1 - SHM_GET(blk[level]->mem_ref)->last_idx)*2);
  if (i < systab->ZMinSpace /*1024*/)           // if REALLY not enough space
  { level++;
    Release_GBDs(0);
    return s;                                           // just exit
  }
  Un_key();                                             // unkey RL block
  level++;                                              // point at left blk
  Tidy_block();                                         // ensure it's tidy
  Copy_data(blk[level - 1], -1);                        // combine them
  TXSET(blk[level]);					// block changed: new version
  if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)                   // if not queued
  { SHM_SET(blk[level]->dirty_ref, (gbd *) 2);                      // mark for queuing
  }
  level--;                                              // point at rl
  Tidy_block();                                         // ensure it's tidy
  if (SHM_GET(blk[level]->mem_ref)->last_idx < LOW_INDEX)            // if it's empty
  { SHM_GET(blk[level]->mem_ref)->type = 65;                         // pretend it's data
    TXSET(blk[level]);					// block changed: new version
    TXSET(blk[level + 1]);				//   and its left neighbour: right_ptr
    blk[level]->last_accessed = MTIME(0) + 86400;       // clear last access
    REFD_MARK(blk[level]);
    SHM_GET(blk[level + 1]->mem_ref)->right_ptr = SHM_GET(blk[level]->mem_ref)->right_ptr; // copy RL
    Garbit(blk[level]->block);                          // que for freeing
    blk[level] = NULL;                                  // ignore
    ClearLastBlk();                                     // zot last_blk[]

    if (SHM_GET(blk[level + 1]->mem_ref)->right_ptr)                 // if we have a RL
    { s = Get_block(SHM_GET(blk[level + 1]->mem_ref)->right_ptr);    // get it
    }                                                   // and hope it worked

  }
  else
  { TXSET(blk[level]);					// block changed: new version
    if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)                 // if not queued
    { SHM_SET(blk[level]->dirty_ref, (gbd *) 2);                    // mark to que
      s = Add_rekey(blk[level]->block, level);          // que to re-key later
    }
  }

  if (blk[level] != NULL)                               // if more to go
  { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 2)                 // if some left
    { chunk = (cstring *) &iidx[idx[LOW_INDEX]];        // point at the first
      bcopy(&chunk->buf[1], &partab.jobtab->last_ref.slen,
          chunk->buf[1]+1);                             // save the real key
    }
  }
  else
  { bzero(&partab.jobtab->last_ref, sizeof(mvar));      // or clear it
  }

  level += 2;                                           // spare level
  blk[level] = NULL;                                    // clear it
  for (i = level - 1; i >= 0; i--)                      // scan ptr blks
  { if (blk[i] != NULL)
    {
      if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 2)                   // if changed
      { if (blk[level] == NULL)                         // list empty
        { SHM_SET(blk[i]->dirty_ref, blk[i]);                       // point at self
	  TXSET(blk[i]);
        }
        else
        { SHM_SET(blk[i]->dirty_ref, blk[level]);                   // else point at prev
	  TXSET(blk[i]);
        }
        blk[level] = blk[i];                            // remember this one
      }
      else if (SHM_GET(blk[i]->dirty_ref) == (gbd *) 1)              // if reserved
      { SHM_SET(blk[i]->dirty_ref, NULL);                           // clear it
      }
    } 
  }
  if (blk[level] != NULL)                               // if something there
  { Queit();                                           	// que that lot
  }

  return Re_key();                                      // re-key and return

}


//------------------------------------------------------------------------------
// Function: attach_jrn
// Descript: Attach to the jrn file of the given volume.
//           The jrn file must be initialized.
// Input(s): vol - the volume index
// Return:   jrn file descriptor, or 0 > MUMPS error code
//

int attach_jrn(int vol, int *jnl_fds, u_char *jnl_seq)
{ int j;                                                // handy int

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(0 == shm_vols[vol]->local_name[0]);		// not remote VOL
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  if (jnl_fds[vol] && 					// already open ?
      (jnl_seq[vol] == shm_vols[vol]->jnl_seq))      //   AND same seq ?
    return jnl_fds[vol];                                //   return file desc.

  if (jnl_fds[vol])					// jrn file changed
  { close(jnl_fds[vol]);				//   close old fd
    jnl_fds[vol] = 0;					// clear jrn fds
    jnl_seq[vol] = 0;					//   AND jrn file seq
  }

  if ((SHM_GET(shm_vols[vol]->vollab_ref)->journal_available) &&
      (SHM_GET(shm_vols[vol]->vollab_ref)->journal_requested) &&
         (SHM_GET(shm_vols[vol]->vollab_ref)->journal_file[0]))
  { struct stat   sb;				        // File attributes
    int jfd;					        // file descriptor
    u_char tmp[sizeof(u_int) + sizeof(off_t)];

    j = stat(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, &sb ); // check for file
    if (j < 0)		                                // if that's junk
    { return -(errno+ERRMLAST+ERRZLAST);
    }
    jfd = OpenFile(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, O_RDWR);
    if (jfd < 0)				        // on fail
    { return (-errno+ERRMLAST+ERRZLAST);
    }

    lseek(jfd, 0, SEEK_SET);
    errno = 0;
    j = read(jfd, tmp, sizeof(u_int));	        	// read the magic
    if ((j != sizeof(u_int)) || (*(u_int *) tmp != (MUMPS_MAGIC - 1)))
    { return -(EINVAL+ERRMLAST+ERRZLAST);
    }
    jnl_fds[vol] = jfd;					// save jrn fd
    jnl_seq[vol] = shm_vols[vol]->jnl_seq;		//   AND jrn seq
  }
  return jnl_fds[vol];
}

//-----------------------------------------------------------------------------
// Function: AttachJournal
// Descript: Updates the journal file descriptor in partab
// Input(s): volume index
// Return:   none
// Note:     Must be called with a write lock
//
int AttachJournal(int vol)
{ int j;						// a handy int

  if (vol + 1 > MAX_VOL) return -(ERRZ72+ERRMLAST);     // must be in range
                                                        // chek still there
  if ((NULL == SHM_GET(shm_vols[vol]->vollab_ref)) ||             // volume gone
      (SHM_GET(shm_vols[vol]->vollab_ref)->journal_file[0] == 0)) // or no jrn file
  { j = close( partab.jnl_fds[vol] );                   // close the file
    partab.jnl_fds[vol] = 0;                            // flag not there
    partab.jnl_seq[vol] = 0;                            // clear jrn seq
    return -(ERRZ72+ERRMLAST);                          // exit complaining
  }
  if ((partab.jnl_fds[vol]) &&                          // open ?
      (partab.jnl_seq[vol] != shm_vols[vol]->jnl_seq))//  AND changed ?
  { j = close( partab.jnl_fds[vol] );                   // close the file
    partab.jnl_fds[vol] = 0;                            // flag not there
    partab.jnl_seq[vol] = 0;                            // clear jrn seq
  }
  if (partab.jnl_fds[vol] == 0)                         // if not open
  { if (SHM_GET(shm_vols[vol]->vollab_ref) &&                     // mounted
       (SHM_GET(shm_vols[vol]->vollab_ref)->journal_requested) && // journal req.
       (SHM_GET(shm_vols[vol]->vollab_ref)->journal_file[0]))
    { j = attach_jrn(vol, &partab.jnl_fds[0], &partab.jnl_seq[0]);
      if (j < 0) return j;				// return error
    } 
    else
    { return -(ERRZ72+ERRMLAST);                        // give up on error
    }
  }
  return partab.jnl_fds[vol];
}

//-----------------------------------------------------------------------------
// Function: FlushJournal
// Descript: Flush journal buffer contents
// Input(s): volume index, journal file descriptor or 0, flag a sync
// Return:   none
// Note:     Must be called with a write lock
//
short FlushJournal(int vol, int jfd, int dosync)
{ off_t jptr;                                           // offset
  int j;
  u_int currsize;                                       // curr. JNL buffer size
  int ggg = 0;

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);

  if (0 == jfd)
  { jfd = AttachJournal(vol);                           // attach jrn file
    if (jfd < 0) return jfd;                            // failed ? return error
  }

  currsize = shm_vols[vol]->jrnbufsize;
  ASSERT(0 <= currsize);
  ASSERT(currsize <= shm_vols[vol]->jrnbufcap);
  if (currsize)
  { jptr = lseek(jfd, shm_vols[vol]->jrn_next,       // address to locn
                 SEEK_SET);
    if (jptr != shm_vols[vol]->jrn_next)             // if failed
    { ggg = 1; goto fail;
    }
    j = write(jfd, SHM_GET(shm_vols[vol]->jrnbuf_ref), currsize);
    if (j != currsize)                                  // flush buffer
    { ggg = 2; goto fail;
    }
    shm_vols[vol]->jrn_next += currsize;             // update next
    jptr = lseek(jfd, sizeof(u_int), SEEK_SET);
    if (jptr != sizeof(u_int))
    { ggg = 3; goto fail;
    }
    j = write(jfd, &shm_vols[vol]->jrn_next,
            sizeof(off_t));                             // write next
    if (j < 0)
    { ggg = 4; goto fail;
    }
  }
  shm_vols[vol]->jrnbufsize = 0;                     // clear buffer
  if (dosync)                                           // if requested
    SyncFD(jfd);                                        //   do a sync.
  return 0;

fail:
  // fprintf(stderr,"FlushJournal: ggg = %d\n",ggg);
  shm_vols[vol]->jrnbufsize = 0;                     // clear buffer
  SHM_GET(shm_vols[vol]->vollab_ref)->journal_available = 0;      // turn it off
  close(partab.jnl_fds[vol]);                           // close the file
  partab.jnl_fds[vol] = 0;                              // clear fd
  partab.jnl_seq[vol] = 0;                              // clear seq
  return -1;
}


//-----------------------------------------------------------------------------
// Function: ClearJournal
// Descript: Create/clear the journal file
// Input(s): jrn file descriptor to flush, internal volume number
// Return:   none
// Note:     Must be called with a write lock
//
void ClearJournal(int jfd, int vol)                     // clear journal
{ unsigned long long id;                                // unique journal ID
  jrnrec jj;                                            // to write with
  int fd;                                               // file descriptor
  u_char tmp[sizeof(u_int) + sizeof(off_t)];            // was 12bytes

  if (jfd)                                              // sync prev. contents
  { FlushJournal(vol, jfd, 1);                        
  }

  fd = open(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file,
        O_TRUNC | O_RDWR | O_CREAT, 0770);              // open it
  if (fd > 0)                                           // if OK
  { (*(u_int *) tmp) = (MUMPS_MAGIC - 1);
    (*(off_t *) &tmp[sizeof(u_int)]) = sizeof(tmp) +    // was 20bytes
                                        JRN_CREATE_SIZE;// next free byte
    (void)write(fd, tmp, sizeof(tmp));
    jj.action = JRN_CREATE;
    jj.time = MTIME(0);
    jj.uci = 0;
    jj.size = JRN_CREATE_SIZE;
    (void)write(fd, &jj, MIN_JRNREC_SIZE);              // write the create rec
    id = ((unsigned long long) MTIME(0) << 32) ^
         ((unsigned long long) getpid() << 20) ^ (unsigned long long) monotonic_time();
    (void)write(fd, &id, sizeof(id));
    (void)fchmod(fd, S_IRUSR | S_IWUSR | S_IRGRP | S_IWGRP); // make grp wrt
    (void)close(fd);                                    // and close it
    shm_vols[vol]->jrn_next = (off_t) sizeof(tmp) +
                                        JRN_CREATE_SIZE;// where it's upto
  }
  return;                                               // done
}

//-----------------------------------------------------------------------------
// Function: OpenJournal
// Descript: Open/Create journal file
// Input(s): internal volume number
// Return:   none, but sets vollab->journal_available = 1, when succeeds
// Note:     Must be called with a write lock
//
void OpenJournal(int vol, int printlog)
{ int i;                                                // handy int
  int jfd = -1;                                         // file descriptor
  struct stat sb;
  off_t jptr;
  jrnrec jj;

  SHM_GET(shm_vols[vol]->vollab_ref)->journal_available = 0;      // assume fail
  i = stat(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, &sb );// check for file
  if ((i < 0) && (errno != ENOENT))                     // if that's junk
  { if (printlog)
      fprintf(stderr, "Failed to access journal file %s\n",
        SHM_GET(shm_vols[vol]->vollab_ref)->journal_file);
  }
  else                                                  // do something
  { if (i < 0)                                          // if doesn't exist
    { ClearJournal(0, vol);                             // create it
    }                                                   // end create code
    jfd = OpenFile(SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, O_RDWR);
    if (jfd < 0)                                        // on fail
    { if (printlog)
        fprintf(stderr, "Failed to open journal file %s\nerrno = %d\n",
                  SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, errno);
    }
    else                                                // if open OK
    { u_char tmp[sizeof(u_int) + sizeof(off_t)];

      lseek(jfd, 0, SEEK_SET);
      errno = 0;
      i = read(jfd, tmp, sizeof(u_int));                // read the magic
      if ((i != sizeof(u_int)) || (*(u_int *) tmp != (MUMPS_MAGIC - 1)))
      { if (printlog)
          fprintf(stderr, "Failed to open journal file %s\nWRONG MAGIC\n",
                    SHM_GET(shm_vols[vol]->vollab_ref)->journal_file);
        close(jfd);
      }
      else
      { i = read(jfd, &shm_vols[vol]->jrn_next, sizeof(off_t));
        if (i != sizeof(off_t))
        { if (printlog)
            fprintf(stderr, "Failed to use journal file %s\nRead failed - %d\n",
                        SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, errno);
          close(jfd);
        }
        else
        { jptr = lseek(jfd, shm_vols[vol]->jrn_next, SEEK_SET);
          if (jptr != shm_vols[vol]->jrn_next)
          { if (printlog)
              fprintf(stderr, "Failed journal file %s\nlseek failed - %d\n",
            SHM_GET(shm_vols[vol]->vollab_ref)->journal_file, errno);
            close(jfd);
          }
          else
          { jj.action = JRN_START;
            jj.time = MTIME(0);
            jj.uci = 0;
            jj.size = MIN_JRNREC_SIZE;
            i = write(jfd, &jj, MIN_JRNREC_SIZE);       // write the create rec.
            shm_vols[vol]->jrn_next += MIN_JRNREC_SIZE;// adjust pointer
            lseek(jfd, sizeof(u_int), SEEK_SET);
            i = write(jfd, &shm_vols[vol]->jrn_next, sizeof(off_t));
            i = close(jfd);                             // and close it
            SHM_GET(shm_vols[vol]->vollab_ref)->journal_available = 1;
            if (printlog)                               // say it worked
              fprintf(stderr, "Journaling started to %s.\n",
                        SHM_GET(shm_vols[vol]->vollab_ref)->journal_file);
          }
        }
      }
    }
  }
}

u_char jrn_kill_what;                            // KILL type, for DoJournal

//-----------------------------------------------------------------------------
// Function: JournalLink
// Descript: Append a JRN_NEXT record to the previous journal file, pointing
//           at the place where the current one continues.
// Note:     Must be called with a write lock, both files flushed
//
void JournalLink(int vol, const char *oldfile)
{ u_char buf[MIN_JRNREC_SIZE + 2 * sizeof(unsigned long long) +
             JNL_FILENAME_MAX + 8];
  jrnrec *jj = (jrnrec *) buf;
  u_char *p = buf + MIN_JRNREC_SIZE;
  unsigned long long id = 0;
  off_t off = shm_vols[vol]->jrn_next;       // continue here
  off_t end;
  const char *newfile = SHM_GET(shm_vols[vol]->vollab_ref)->journal_file;
  int fd, len;

  fd = open(newfile, O_RDONLY);                 // fetch the ID of the new file
  if (fd < 0) return;
  if (pread(fd, &id, sizeof(id), sizeof(u_int) + sizeof(off_t) +
                                        MIN_JRNREC_SIZE) != sizeof(id)) id = 0;
  close(fd);

  fd = open(oldfile, O_RDWR);
  if (fd < 0) return;
#ifdef MV1_JRN_NOCACHE
  end = lseek(fd, 0, SEEK_END);
#else
  if (pread(fd, &end, sizeof(end), sizeof(u_int)) != sizeof(end)) end = -1;
#endif
  if (end > 0)
  { memset(buf, 0, sizeof(buf));
    len = strlen(newfile) + 1;
    jj->action = JRN_NEXT;
    jj->time = MTIME(0);
    jj->size = MIN_JRNREC_SIZE + sizeof(id) + sizeof(off) + len;
    bcopy(&id, p, sizeof(id));
    bcopy(&off, p + sizeof(id), sizeof(off));
    bcopy(newfile, p + sizeof(id) + sizeof(off), len);
    len = (jj->size + 3) & ~3;
    if (pwrite(fd, buf, len, end) == len)
    { end += len;
      if (pwrite(fd, &end, sizeof(end), sizeof(u_int)) != sizeof(end))
        fprintf(stderr, "JournalLink: cannot update %s\r\n", oldfile);
    }
  }
  close(fd);
}


//-----------------------------------------------------------------------------
// Function: DoJournal
// Descript: Write a journal record
// Input(s): jrnrec structure
//           data pointer (set only)
// Return:   none
// Note:     Must be called with a write lock
//           the date/time and size are filled in here
//
void DoJournal(jrnrec *jj, cstring *data)              	// Write journal
{ int i;                                                // handy int
  int jj_alignment;                                     // align. to 4byte bound
  u_int currsize;                                       // curr. JNL buffer size
  short s;
  u_char zjuDATA_len;
  u_char *p;

  zjuDATA_len = 0;
  if ((JRN_SET == jj->action) || (JRN_KILL == jj->action))
  { zjuDATA_len = partab.jobtab->zjuDATA_len;
  }
  currsize = shm_vols[volnum - 1]->jrnbufsize;       // get current size
  jj->time = MTIME(0);                                  // store the time
  jj->size = sizeof(u_short) + 2 * sizeof(u_char) + sizeof(time_t) + sizeof(var_u) + sizeof(u_char) + jj->slen;
  if ((jj->action != JRN_SET) && (jj->action != JRN_KILL)) // not SET of KILL
  { jj->size = MIN_JRNREC_SIZE;                         // size is min.
  }
  i = jj->size;
  if (jj->action == JRN_SET)                            // add data length
  { jj->size += (sizeof(short) + data->len);
  }
  if (zjuDATA_len)                                      // extra user data
  { jj->size += (sizeof(u_char) + zjuDATA_len);
  }
  if ((jj->action == JRN_SET) || (jj->action == JRN_KILL))
  { jj->size += JRN_TRAILER;                            // always comes last
  }
  jj_alignment = 0;                                     // calc. aligment
  if (jj->size & 3)
  { jj_alignment = (4 - (jj->size & 3));                // round it
  }
  if (currsize + jj->size + jj_alignment >              // does not fit
                            shm_vols[volnum - 1]->jrnbufcap)
  { s = FlushJournal(volnum - 1, 0,                     // flush buffer
                            shm_vols[volnum - 1]->syncjrn);
    if (s < 0)
      goto fail;
    currsize = shm_vols[volnum - 1]->jrnbufsize;     // init currsize again
  }
  bcopy(jj, SHM_GET(shm_vols[volnum - 1]->jrnbuf_ref) + currsize, i); // copy buffer
  currsize += i;
  if (jj->action == JRN_SET)                            // copy data
  { i = sizeof(short) + data->len;
    bcopy(data, SHM_GET(shm_vols[volnum - 1]->jrnbuf_ref) + currsize, i);
    currsize += i;
  }
  if (zjuDATA_len)
  { i = sizeof(u_char) + zjuDATA_len;
    p = SHM_GET(shm_vols[volnum - 1]->jrnbuf_ref) + currsize;
    *p++ = zjuDATA_len;
    bcopy(partab.jobtab->zjuDATA, p, zjuDATA_len);
    currsize += i;
  }
  if ((jj->action == JRN_SET) || (jj->action == JRN_KILL))
  { u_char *t = (u_char *) SHM_GET(shm_vols[volnum - 1]->jrnbuf_ref) + currsize;

    t[0] = (jj->action == JRN_KILL) ? jrn_kill_what : 0;
    t[1] = JRN_LOCAL;
    if (partab.daemon)                  // only cascaded messages go further
      t[1] = partab.dgpREPL_SYSID ? (u_char) partab.dgpREPL_SYSID : JRN_NOFWD;
    currsize += JRN_TRAILER;
  }
  if (jj_alignment)                                     // alignment?
  { p = SHM_GET(shm_vols[volnum - 1]->jrnbuf_ref) + currsize;
    for (i = 0; i < jj_alignment; i++) *p++ = 0;        // fill w/ zeros
    currsize += jj_alignment;
  }
  shm_vols[volnum - 1]->jrnbufsize = currsize;       // update systab
  shm_vols[volnum - 1]->lastdojrn  = MTIME(0);       // save time
  return;

fail:
  shm_vols[volnum - 1]->jrnbufsize = 0;              // clear buffer
  SHM_GET(shm_vols[volnum - 1]->vollab_ref)->journal_available = 0; // turn it off
  close(partab.jnl_fds[volnum - 1]);                    // close the file
  partab.jnl_fds[volnum - 1] = 0;                       // clear fd
  partab.jnl_seq[volnum - 1] = 0;                       // clear seq
  return;                                               // and exit
}

u_int SleepEx(u_int seconds, const char* file, int line)
{
#ifdef MV1_PROFILE
  fprintf(stderr,"%s:%d: curr_lock=%d sleep=%d #dQ=%d\r\n",
           file, line, curr_lock, seconds, NUM_DIRTY - DirtyQ_Len());
  fflush(stderr);
#endif
  return MSleep(1000 * seconds);
}

int MSleep(u_int mseconds)
{ int ret;

  while (mseconds > 500)                                // while more than 500ms
  { mseconds -= 500;                                    // reduce mseconds
    ret = usleep(1000 * 500);                           // sleep a bit
  }
  if (mseconds)                                         // any remains ?
  { ret = usleep(1000 * mseconds);                      // sleep a bit
  }
  return ret;
}

#define DQ_SLEEP        10

void Ensure_GBDs(int haslock)
{
  int j;
  int qfree;
  int MinSlots;
  int pass = 0;

start:
  Get_GBDsEx(MAXTREEDEPTH * 2, haslock);                // ensure this many
  haslock = 0;                                          // clear for next turns

  j = 0;                                                // clear counter
  MinSlots = 2 * MAXTREEDEPTH;
  qfree = NUM_DIRTY - DirtyQ_Len();
  if (qfree >= MinSlots)
    goto cont;

  SemOp( SEM_GLOBAL, -curr_lock);                       // release current lock

  // Sleep(1);
  if (pass & 3)
    SchedYield();
  else
  { ATOMIC_INCREMENT(shm_vols[volnum -1]->stats.dqstall);// count dirtQ stall
    MSleep(DQ_SLEEP);
  }
  pass++;
  goto start;

cont:
  return;
}

void Ensure_GarbQ(void)
{ int qpos, wpos, rpos, qlen, qfree;

  while (1)
  { Ensure_GBDs(0);                                     // get GBDs, has no lock
#ifdef MV1_CKIT
    qfree = NUM_GARB - ck_ring_size(&shm_vols[volnum-1]->garbQ);
                                                        // calc. free space
#else
    wpos = shm_vols[volnum - 1]->garbQw;
    rpos = shm_vols[volnum - 1]->garbQr;
    if (rpos <= wpos) qlen = wpos - rpos;
    else
      qlen = NUM_GARB + wpos - rpos;
    if (qlen == NUM_GARB - 1)
      qlen = NUM_GARB;
    qfree = NUM_GARB - qlen;
#endif
    if (qfree >= NUM_GARB/2)                            // more than half space
      return;                                           //   empty? done

    shm_vols[volnum - 1]->stats.gqstall++;           // count garbQ stall
    SemOp( SEM_GLOBAL, -curr_lock);			// release current lock
    Sleep(1);
  }
}


short Check_BlockNo(int vol, u_int blkno, int checks,
                        char *where, const char *file, int lno, int dopanic)
{
  char msg[256];
  u_char *bitmap = (u_char *) SHM_GET(shm_vols[vol]->map_ref);
  int failed, oorange, unallocd;
  char blkmsg[256];;
  int i;

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  oorange = unallocd = failed = 0;

  oorange = (blkno == 0 || blkno > SHM_GET(shm_vols[vol]->vollab_ref)->max_block);
  if (!oorange && (checks & CBN_ALLOCATED))                           // unallocated ?
    unallocd = (0 == (bitmap[blkno >> 3] & (1 << (blkno & 7))));

  failed = oorange || unallocd;
  if (!dopanic)                                         // just check ?
  { return failed ? -1 : 0;                             //   return condition
  }

  if (failed)                                           // panic when failed
  { snprintf(blkmsg, sizeof(blkmsg),"%s block (%d:%u) at level %d in file %s!! (writing = %d, TX=#%08llX)",
                                oorange? "out-of-range" : "unallocated",
                                vol, blkno, level,
                                shm_vols[vol]->file_name,
                                writing,
                                0xFFFFFFFF & SHM_GET(shm_vols[vol]->vollab_ref)->txid);
    if (file)
      snprintf(msg, sizeof(msg), "%s(%s:%d): %s", where, file, lno, blkmsg);
    else
      snprintf(msg, sizeof(msg), "%s(): %s", where, blkmsg);
    for (i = 0; i < level; i++) {
      if (!blk[i]) continue;
      DBG(mv1log(0,"blk[%02d] = %d",i,blk[i]->block));
    }
    mv1_panic((char *) msg);
  }
  return 0;
}

int DirtyQ_Len(void)
{ int qlen = 0;

#ifdef MV1_CKIT
  qlen = ck_ring_size(&shm_vols[0]->dirtyQ);
#else
  int qpos, wpos, rpos;

  wpos = shm_vols[0]->dirtyQw;
  rpos = shm_vols[0]->dirtyQr;
  if (rpos <= wpos)
    qlen = wpos - rpos;
  else
    qlen = NUM_DIRTY + wpos - rpos;
  if (qlen == NUM_DIRTY - 1)
    qlen = NUM_DIRTY;
#endif

  return qlen;
}

u_int DB_GetDirty(int vol)
{ int i, num_gbd;
  u_int cnt;
  vol_def *curr_vol;
  gbd *ptr;

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  curr_vol = shm_vols[vol];
  ASSERT(NULL != SHM_GET(curr_vol->vollab_ref));                     // mounted
  if (curr_vol->local_name[0])                          // remote VOL?
    return 0;

  num_gbd = curr_vol->num_gbd;
  cnt = 0;
  for (i = 0; i < num_gbd; i++)
  { ptr = &SHM_GET(curr_vol->gbd_head_ref)[i];
    if (ptr->block &&                                   // has a block
        (SHM_GET(ptr->dirty_ref) ||                                  //   AND dirty
        (ptr->last_accessed <= 0)))                     //    OR zotted
      cnt++;
  }

  return cnt;
}

// Called with the volume write lock, before touching any tree pointers.
// Return with the lock held, also on error.
short DB_WriteGuard(void)
{ vol_def *v = shm_vols[volnum - 1];
  ASSERT(curr_lock == WRITE);
  for (;;)
  { if (!SHM_GET(v->vollab_ref)) return -(ERRZ90 + ERRMLAST);
    if (v->flags & VOL_PROTECT) return -(ERRZ92 + ERRMLAST);
    if (v->flags & VOL_RDONLY) return -(ERRZ93 + ERRMLAST);
    if (!v->writelock) return 0;
    SemOp(SEM_GLOBAL, -curr_lock);
    Sleep(5);
    while (SemOp(SEM_GLOBAL, WRITE));
    if (partab.jobtab && partab.jobtab->attention) return -(ERRZ51 + ERRMLAST);
  }
}

// Legacy archives ended at EOF, making truncation at a record boundary
// undetectable. Require an explicit terminal record in new archives.
#define BKP_MAGIC_V2 ((u_int)~MUMPS_MAGIC ^ 1U)
#define BKP_MAGIC_V3 ((u_int)~MUMPS_MAGIC ^ 2U)
#define BKP_TAIL_BYTES (256 * 1024U)
#define BKP_SYNC_BYTES (16 * 1024 * 1024U)      // unflushed bytes tolerated
#define BKP_INVALID (-(ERRZ74 + ERRMLAST))
typedef struct __attribute__((__packed__)) __BKPHDR__
{ u_int magic;
  time_t time;
  int type;
  u_int nvols;
  var_u volnams[MAX_VOL];
} bkphdr_t;

static short bkp_error(void)
{ return -(errno + ERRMLAST + ERRZLAST); }

static int bkp_valid_label(const label_block *l)
{ return l->magic == MUMPS_MAGIC && l->db_ver == DB_VER &&
    l->block_size >= 4096 && l->block_size <= 256 * 1024 &&
    l->block_size % 1024 == 0 &&
    l->header_bytes > SIZEOF_LABEL_BLOCK &&
    l->header_bytes <= MAX_MAP_BYTES &&
    l->max_block > 0 && l->max_block <= BLKNO(~0U) &&
    l->max_block / 8 < (u_int)(l->header_bytes - SIZEOF_LABEL_BLOCK);
}

static off_t bkp_offset(const label_block *l, u_int block)
{ return (off_t)l->header_bytes + (off_t)(block - 1) * l->block_size; }

static int bkp_allocated(const label_block *l, u_int block)
{ const u_char *map = (const u_char *)l + SIZEOF_LABEL_BLOCK;
  return !!(map[block / 8] & (1U << (block % 8)));
}

static int bkp_same_file(const struct stat *a, const char *path)
{ struct stat b;
  return path[0] && stat(path, &b) == 0 &&
    a->st_dev == b.st_dev && a->st_ino == b.st_ino;
}

// Never replace a mounted database or journal, including hard links.
static int bkp_destination_ok(const char *path)
{ struct stat st;
  int i;
  key_t key;
  if (!path || !*path) { errno = EINVAL; return 0; }
  if (lstat(path, &st) < 0) return errno == ENOENT;
  if (!S_ISREG(st.st_mode)) { errno = EINVAL; return 0; }
  for (i = 0; i < MAX_VOL; i++)
  { vol_def *v = shm_vols[i];
    if (SHM_GET(v->vollab_ref) && !v->local_name[0] &&
        (bkp_same_file(&st, v->file_name) ||
         bkp_same_file(&st, SHM_GET(v->vollab_ref)->journal_file)))
    { errno = EBUSY; return 0; }
  }
  key = ftok(path, MUMPS_SYSTEM);
  if (key != (key_t)-1 && (shmget(key, 0, 0) >= 0 || errno == EACCES))
  { errno = EBUSY; return 0; }
  return 1;
}

// Stage in the destination directory: failures never truncate the destination.
static int bkp_temp(const char *path, char **tmp)
{ size_t len = strlen(path) + sizeof(".tmp.XXXXXX");
  int fd;
  *tmp = malloc(len);
  if (!*tmp) return -1;
  snprintf(*tmp, len, "%s.tmp.XXXXXX", path);
  fd = mkstemp(*tmp);
  if (fd < 0) { free(*tmp); *tmp = NULL; }
  return fd;
}

static int bkp_publish(int *fd, const char *tmp, const char *path)
{ int rc, saved_errno;
  if (SyncFD(*fd) < 0) return -1;
  rc = close(*fd);
  *fd = -1;
  if (rc < 0) return -1;
  while (SemOp(SEM_SYS, -systab->maxjob));
  rc = bkp_destination_ok(path) ? rename(tmp, path) : -1;
  saved_errno = errno;
  SemOp(SEM_SYS, systab->maxjob);
  errno = saved_errno;
  return rc;
}

// Copy the actual current block, not just the possibly stale disk image.
// The volume WRITE lock excludes both mutations and daemon writeback.
static int bkp_read_block(vol_def *v, int src, u_int block, u_char *buf,
                          int force)
{ gbd *ptr;
  u_char mask = 1U << (block % 8);
  int changed = !!(SHM_GET(v->chgmap_ref)[block / 8] & mask);
  if (changed)
  { SHM_GET(v->chgmap_ref)[block / 8] &= ~mask;
    v->blkchanged--;
  }
  if (!(((u_char *)SHM_GET(v->map_ref))[block / 8] & mask)) return 0;
  for (ptr = SHM_GET(v->gbd_hash_ref[GBD_BUCKET(block)]); ptr; ptr = SHM_GET(ptr->next_ref))
    if (ptr->block == block && GBD_ACCESSED(ptr) > 0) break;
  if (ptr)
  { memcpy(buf, SHM_GET(ptr->mem_ref), SHM_GET(v->vollab_ref)->block_size);
    if (SHM_GET(ptr->dirty_ref)) changed = 1;
  }
  else if (lseek(src, bkp_offset(SHM_GET(v->vollab_ref), block), SEEK_SET) < 0 ||
           DB_ReadFull(src, buf, SHM_GET(v->vollab_ref)->block_size) < 0) return -1;
  if (force || changed) ((DB_Block *)buf)->bkprevno = SHM_GET(v->vollab_ref)->bkprevno;
  return force || changed || ((DB_Block *)buf)->bkprevno == SHM_GET(v->vollab_ref)->bkprevno;
}

static int bkp_record(int fd, int j, u_int block, const u_char *buf, int size)
{ u_int rec = VOLBLK(j, block);
  return DB_WriteFull(fd, &rec, sizeof(rec)) < 0 ||
         DB_WriteFull(fd, buf, size) < 0 ? -1 : 0;
}

// A removed subtree can still have allocated blocks until garbage collection
// finishes. Never cut the allocation map in the middle of that operation.
static int bkp_garbage_pending(void)
{ int i, pending;
  vol_def *v = shm_vols[0];
  // Caller holds SEM_WD as part of the atomic lock group.
#ifdef MV1_CKIT
  pending = ck_ring_size(&v->garbQ) != 0;
#else
  pending = v->garbQ[v->garbQr] != 0;
#endif
  for (i = 0; i < v->num_of_daemons; i++)
    if (v->wd_tab[i].doing == DOING_GARB) pending = 1;
  return pending;
}

// Multipass backup. Each pass owns a private bitmap; new changes accumulate
// in the shared bitmap. No backup write gate or global queue drain is needed.
short DB_Backup(const char *path, u_int volmask, int typ)
{ bkphdr_t h;
  int vols[MAX_VOL], src[MAX_VOL], n = 0, owned = 0, locked = 0;
  int j, k, fd = -1, oldvol = volnum, first = 1, syslocked = 0;
  char *tmp = NULL;
  label_block *labels[MAX_VOL] = {NULL};
  u_char *pending[MAX_VOL] = {NULL}, *buf = NULL;
  u_int block, rec = 0;
  size_t tail, mapsize;
  unsigned pass = 0;
  size_t unsynced = 0;                          // bytes not yet flushed
  short s = BKP_INVALID;

  for (j = 0; j < MAX_VOL; j++) src[j] = -1;
  if (!volmask || (volmask >> MAX_VOL) || typ < BKP_FULL || typ > BKPLAST)
    return s;
  if (!bkp_destination_ok(path)) return bkp_error();
  memset(&h, 0, sizeof(h));
  h.magic = BKP_MAGIC_V3;
  h.type = typ;
  for (j = 0; j < MAX_VOL; j++)
    if (volmask & (1U << j)) vols[n++] = j;
  h.nvols = n;
  fd = bkp_temp(path, &tmp);
  if (fd < 0) { s = bkp_error(); goto done; }
  buf = malloc(256 * 1024);
  if (!buf) { s = bkp_error(); goto done; }

  for (j = 0; j < n; j++)
  { vol_def *v = shm_vols[vols[j]];
    volnum = vols[j] + 1;
    if (!SHM_GET(v->vollab_ref)) { s = -(ERRZ90 + ERRMLAST); goto done; }
    if (v->local_name[0]) { s = -(ERRZ91 + ERRMLAST); goto done; }
    while (SemOp(SEM_GLOBAL, WRITE));
    if (!SHM_GET(v->vollab_ref) || v->dismount_flag || v->bkprunning || v->upto ||
        v->track_changes || systab->start_user == -1 || !bkp_valid_label(SHM_GET(v->vollab_ref)))
    { SemOp(SEM_GLOBAL, -curr_lock); goto done; }
    for (k = 0; k < systab->maxjob + shm_vols[0]->num_of_net_daemons; k++)
      if (SHM_GET(shm_jobs[k].view_ref[vols[j]])) break;
    if (k != systab->maxjob + shm_vols[0]->num_of_net_daemons)
    { SemOp(SEM_GLOBAL, -curr_lock); goto done; }
    mapsize = SHM_GET(v->vollab_ref)->header_bytes - SIZEOF_LABEL_BLOCK;
    labels[j] = malloc(SHM_GET(v->vollab_ref)->header_bytes);
    pending[j] = malloc(mapsize);
    if (!labels[j] || !pending[j])
    { s = bkp_error(); SemOp(SEM_GLOBAL, -curr_lock); goto done; }
    memcpy(labels[j], SHM_GET(v->vollab_ref), SHM_GET(v->vollab_ref)->header_bytes);
    memcpy(pending[j], SHM_GET(v->map_ref), mapsize);
    memset(SHM_GET(v->chgmap_ref), 0, mapsize);
    v->blkchanged = 0;
    v->track_changes = 1;
    v->bkprunning = getpid();
    owned++;
    SemOp(SEM_GLOBAL, -curr_lock);
    memcpy(&h.volnams[j], (const void *)&labels[j]->volnam, sizeof(var_u));
    src[j] = open(v->file_name, O_RDONLY);
    if (src[j] < 0) { s = bkp_error(); goto done; }
  }
  if (DB_WriteFull(fd, &h, sizeof(h)) < 0) { s = bkp_error(); goto done; }
  for (j = 0; j < n; j++)
    if (DB_WriteFull(fd, labels[j], labels[j]->header_bytes) < 0)
    { s = bkp_error(); goto done; }

  for (;;)
  { pass++;
    for (j = 0; j < n; j++)
    { vol_def *v = shm_vols[vols[j]];
      label_block *l = labels[j];
      volnum = vols[j] + 1;
      for (block = 1; block <= l->max_block; block++)
      { if (partab.jobtab->attention) { s = -(ERRZ51 + ERRMLAST); goto done; }
        if (!pending[j][block / 8]) { block |= 7; continue; }
        if (!(pending[j][block / 8] & (1U << (block % 8)))) continue;
        while (SemOp(SEM_GLOBAL, WRITE));
        k = bkp_read_block(v, src[j], block, buf, !first || typ == BKP_FULL);
        SemOp(SEM_GLOBAL, -curr_lock);
        if (k < 0 || (k && bkp_record(fd, j, block, buf, l->block_size) < 0))
        { s = bkp_error(); goto done; }
        if (k) unsynced += l->block_size;
      }
    }
    first = 0;
    // Flush the large body without holding database locks. Only a small
    // residual set is eligible for the atomic snapshot/publication below.
    // But not after every pass: writes made during a slow flush would leave
    // more than the final tail each time, and it would never converge. At most
    // BKP_SYNC_BYTES and the tail wait for the flush before publication.
    if (pass == 1 || unsynced > BKP_SYNC_BYTES)
    { if (SyncFD(fd) < 0) { s = bkp_error(); goto done; }
      unsynced = 0;
    }
    volnum = oldvol;
    syslocked = SemTryBackupLocks(vols, n);
    locked = syslocked ? n : 0;
    tail = 0;
    if (locked)
    { int garbage = bkp_garbage_pending();
      SemOp(SEM_WD, -WRITE);
      for (j = 0; j < n; j++)
      { vol_def *v = shm_vols[vols[j]];
        if (v->upto || v->dismount_flag) goto done;
        if (v->blkchanged > BKP_TAIL_BYTES / SHM_GET(v->vollab_ref)->block_size)
          tail = BKP_TAIL_BYTES + 1;
        else tail += (size_t)v->blkchanged * SHM_GET(v->vollab_ref)->block_size;
      }
      if (partab.jobtab->attention) { s = -(ERRZ51 + ERRMLAST); goto done; }
      if (tail <= BKP_TAIL_BYTES && !garbage) break;
      SemReleaseBackupVolumes(vols, n);
      locked = 0;
      SemOp(SEM_SYS, systab->maxjob);
      syslocked = 0;
    }
    // Not converged (or locks contended): take individual snapshots of
    // change maps, so no writer has to wait on a lock held by another volume.
    tail = 0;
    for (j = 0; j < n; j++)
    { vol_def *v = shm_vols[vols[j]];
      volnum = vols[j] + 1;
      while (SemOp(SEM_GLOBAL, WRITE));
      mapsize = SHM_GET(v->vollab_ref)->header_bytes - SIZEOF_LABEL_BLOCK;
      memcpy(pending[j], SHM_GET(v->chgmap_ref), mapsize);
      memset(SHM_GET(v->chgmap_ref), 0, mapsize);
      tail += v->blkchanged;
      v->blkchanged = 0;
      SemOp(SEM_GLOBAL, -curr_lock);
    }
    if (!tail) MSleep(10);
  }

  // The final ordinary lock acquisition defines the snapshot. Append only
  // the bounded residual set; the final allocation maps supersede earlier
  // records for any blocks freed or reused during the scan.
  h.time = time(NULL);
  for (j = 0; j < n; j++)
  { vol_def *v = shm_vols[vols[j]];
    volnum = vols[j] + 1;
    for (block = 1; block <= SHM_GET(v->vollab_ref)->max_block && v->blkchanged; block++)
    { if (!SHM_GET(v->chgmap_ref)[block / 8]) { block |= 7; continue; }
      if (!(SHM_GET(v->chgmap_ref)[block / 8] & (1U << (block % 8)))) continue;
      k = bkp_read_block(v, src[j], block, buf, 1);
      if (k < 0 || (k && bkp_record(fd, j, block, buf, SHM_GET(v->vollab_ref)->block_size) < 0))
      { s = bkp_error(); goto done; }
    }
    memcpy(labels[j], SHM_GET(v->vollab_ref), SHM_GET(v->vollab_ref)->header_bytes);
  }
  if (DB_WriteFull(fd, &rec, sizeof(rec)) < 0 ||
      lseek(fd, 0, SEEK_SET) < 0 || DB_WriteFull(fd, &h, sizeof(h)) < 0)
  { s = bkp_error(); goto done; }
  for (j = 0; j < n; j++)
    if (DB_WriteFull(fd, labels[j], labels[j]->header_bytes) < 0)
    { s = bkp_error(); goto done; }
  if (SyncFD(fd) < 0) { s = bkp_error(); goto done; }
  k = close(fd); fd = -1;
  if (k < 0 || !bkp_destination_ok(path) || rename(tmp, path) < 0)
  { s = bkp_error(); goto done; }
  s = 0;
  fprintf(stderr, "-I-BACKUP: %u scan pass(es), %zu residual bytes\n", pass, tail);

done:
  // Release SYS before journaling, but retain the volume locks through
  // revision advancement so no post-snapshot write can use the old revision.
  if (syslocked)
  { volnum = oldvol;
    SemOp(SEM_SYS, systab->maxjob);
  }
  for (j = 0; j < owned; j++)
  { vol_def *v = shm_vols[vols[j]];
    volnum = vols[j] + 1;
    if (!locked) while (SemOp(SEM_GLOBAL, WRITE));
    if (!s && typ != BKP_CUMULATIVE)
    { SHM_GET(v->vollab_ref)->bkprevno++;
      v->map_dirty_flag |= VOLLAB_DIRTY;
    }
    if (!s && SHM_GET(v->vollab_ref)->journal_available)
    { int jfd = attach_jrn(vols[j], partab.jnl_fds, partab.jnl_seq);
      if (jfd > 0)
      { jrnrec jj;
        memset(&jj, 0, sizeof(jj));
        jj.action = JRN_BACKUP;
        jj.time = MTIME(0);
        DoJournal(&jj, 0);
        FlushJournal(vols[j], jfd, 0);
        SyncFD(jfd);
      }
    }
    v->track_changes = 0;
    v->bkprunning = 0;
    memset(SHM_GET(v->chgmap_ref), 0, SHM_GET(v->vollab_ref)->header_bytes - SIZEOF_LABEL_BLOCK);
    v->blkchanged = 0;
    if (!locked) SemOp(SEM_GLOBAL, -curr_lock);
  }
  if (locked) SemReleaseBackupVolumes(vols, n);
  if (fd >= 0) close(fd);
  if (tmp) { if (s) unlink(tmp); free(tmp); }
  for (j = 0; j < n; j++)
  { if (src[j] >= 0) close(src[j]);
    free(labels[j]); free(pending[j]);
  }
  free(buf);
  volnum = oldvol;
  fprintf(stderr, s ? "-E-BACKUP: failed (%d)\n" : "-I-BACKUP: completed\n", s);
  return s;
}

short DB_Restore(const char *bkp_path, int bkp_vol, const char *vol_path)
{ bkphdr_t h;
  union { label_block l; u_char bytes[SIZEOF_LABEL_BLOCK]; } head;
  label_block *labels[MAX_VOL] = {NULL}, *l, *base = NULL;
  u_char *seen[MAX_VOL] = {NULL}, *buf = NULL;
  int src = -1, dst = -1, old = -1, j, v, legacy;
  char *tmp = NULL;
  struct stat st, ost;
  u_int rec, block;
  ssize_t got;
  off_t remaining;
  short s = BKP_INVALID;

  if (!bkp_destination_ok(vol_path)) return bkp_error();
  src = open(bkp_path, O_RDONLY);
  if (src < 0) return bkp_error();
  if (fstat(src, &st) < 0) goto io;
  if (!S_ISREG(st.st_mode) || bkp_same_file(&st, vol_path)) goto done;
  if (DB_ReadFull(src, &h, sizeof(h)) < 0) goto io;
  legacy = h.magic == (u_int)~MUMPS_MAGIC;
  if ((!legacy && h.magic != BKP_MAGIC_V2 && h.magic != BKP_MAGIC_V3) ||
      h.type < BKP_FULL || h.type > BKPLAST ||
      !h.nvols || h.nvols > MAX_VOL || bkp_vol < 1 ||
      (u_int)bkp_vol > h.nvols) goto done;
  bkp_vol--;
  for (j = 0; j < h.nvols; j++)
  { if (DB_ReadFull(src, head.bytes, sizeof(head.bytes)) < 0) goto io;
    if (!bkp_valid_label(&head.l) ||
        memcmp((const void *)&head.l.volnam, &h.volnams[j], sizeof(var_u)))
      goto done;
    labels[j] = malloc(head.l.header_bytes);
    seen[j] = calloc(head.l.max_block / 8 + 1, 1);
    if (!labels[j] || !seen[j]) goto io;
    memcpy(labels[j], head.bytes, sizeof(head.bytes));
    if (DB_ReadFull(src, (u_char *)labels[j] + sizeof(head.bytes),
                   head.l.header_bytes - sizeof(head.bytes)) < 0) goto io;
    if (!bkp_allocated(labels[j], 0) || !bkp_allocated(labels[j], 1)) goto done;
  }
  l = labels[bkp_vol];
  buf = malloc(256 * 1024);
  if (!buf) goto io;
  dst = bkp_temp(vol_path, &tmp);
  if (dst < 0) goto io;
  if (h.type != BKP_FULL)
  { old = open(vol_path, O_RDONLY);
    if (old < 0) goto io;
    if (fstat(old, &ost) < 0 ||
        DB_ReadFull(old, head.bytes, sizeof(head.bytes)) < 0) goto io;
    if (!S_ISREG(ost.st_mode) || !bkp_valid_label(&head.l) || !head.l.clean ||
        memcmp((const void *)&head.l.volnam, (const void *)&l->volnam, sizeof(var_u)) ||
        head.l.block_size != l->block_size || head.l.header_bytes != l->header_bytes ||
        head.l.max_block > l->max_block || head.l.bkprevno != l->bkprevno ||
        ost.st_size != bkp_offset(&head.l, head.l.max_block + 1)) goto done;
    base = malloc(head.l.header_bytes);
    if (!base) goto io;
    memcpy(base, head.bytes, sizeof(head.bytes));
    if (DB_ReadFull(old, (u_char *)base + sizeof(head.bytes),
                   head.l.header_bytes - sizeof(head.bytes)) < 0) goto io;
    if (lseek(old, 0, SEEK_SET) < 0) goto io;
    remaining = ost.st_size;
    while (remaining)
    { if (partab.jobtab->attention) { s = -(ERRZ51 + ERRMLAST); goto done; }
      size_t len = remaining > 256 * 1024 ? 256 * 1024 : (size_t)remaining;
      if (DB_ReadFull(old, buf, len) < 0 || DB_WriteFull(dst, buf, len) < 0)
        goto io;
      remaining -= len;
    }
  }
  if (ftruncate(dst, bkp_offset(l, l->max_block + 1)) < 0) goto io;
  for (;;)
  { if (partab.jobtab->attention) { s = -(ERRZ51 + ERRMLAST); goto done; }
    do { got = read(src, &rec, 1); } while (got < 0 && errno == EINTR);
    if (got < 0) goto io;
    if (!got && legacy) break;
    if (!got) goto done;
    if (DB_ReadFull(src, (char *)&rec + 1, sizeof(rec) - 1) < 0) goto io;
    if (!rec && !legacy)
    { do { got = read(src, buf, 1); } while (got < 0 && errno == EINTR);
      if (got != 0) goto done;
      break;
    }
    v = VOLNO(rec);
    block = BLKNO(rec);
    if (v < 0 || (u_int)v >= h.nvols || !block ||
        block > labels[v]->max_block) goto done;
    if (DB_ReadFull(src, buf, labels[v]->block_size) < 0) goto io;
    if (h.magic == BKP_MAGIC_V2 && (!bkp_allocated(labels[v], block) ||
        (seen[v][block / 8] & (1U << (block % 8))))) goto done;
    seen[v][block / 8] |= 1U << (block % 8);
    if (v == bkp_vol && bkp_allocated(l, block) &&
        (lseek(dst, bkp_offset(l, block), SEEK_SET) < 0 ||
         DB_WriteFull(dst, buf, l->block_size) < 0)) goto io;
  }
  // Full archives require all allocated blocks. Incrementals must at least
  // supply blocks absent from the base's allocation map.
  for (j = 0; j < h.nvols; j++)
    for (block = 1; block <= labels[j]->max_block; block++)
      if (bkp_allocated(labels[j], block) &&
          !(seen[j][block / 8] & (1U << (block % 8))) &&
          (h.type == BKP_FULL ||
           (j == bkp_vol && base &&
            (block > base->max_block || !bkp_allocated(base, block))))) goto done;
  // Zero freed blocks so subsequent map recovery cannot resurrect them.
  if (base)
  { memset(buf, 0, l->block_size);
    for (block = 1; block <= base->max_block; block++)
      if (bkp_allocated(base, block) && !bkp_allocated(l, block) &&
          (lseek(dst, bkp_offset(l, block), SEEK_SET) < 0 ||
           DB_WriteFull(dst, buf, l->block_size) < 0)) goto io;
  }
  l->clean = 1;
  l->journal_available = l->journal_requested = 0;
  memset(l->journal_file, 0, sizeof(l->journal_file));
  if (h.type != BKP_CUMULATIVE) l->bkprevno++;
  if (lseek(dst, 0, SEEK_SET) < 0 ||
      DB_WriteFull(dst, l, l->header_bytes) < 0 ||
      bkp_publish(&dst, tmp, vol_path) < 0) goto io;
  s = 0;
  goto done;
io:
  s = bkp_error();
done:
  if (src >= 0) close(src);
  if (dst >= 0) close(dst);
  if (old >= 0) close(old);
  if (tmp) { if (s) unlink(tmp); free(tmp); }
  for (j = 0; j < MAX_VOL; j++) { free(labels[j]); free(seen[j]); }
  free(base);
  free(buf);
  fprintf(stderr, s ? "-E-RESTORE: failed (%d)\n" : "-I-RESTORE: completed\n", s);
  return s;
}

// Give a block which is being changed a new block version. Every call takes a
// number of its own, so no two changes of a block, whoever makes them, carry
// the same one; a transaction can then tell by comparing versions that a block
// it has read was changed since. Call it whenever block content changes, also
// if the block is queued for writing already. WRITE lock needed.
void TX_Set(gbd *ptr)
{ u_int64 txid;
  label_block *lab;

  ASSERT((0 < volnum) && (volnum < MAX_VOL + 1));
  ASSERT(NULL != SHM_GET(shm_vols[volnum - 1]->vollab_ref));
  ASSERT(0 == shm_vols[volnum - 1]->local_name[0]);
  ASSERT(WRITE == curr_lock);

  lab = (label_block *) SHM_GET(shm_vols[volnum - 1]->vollab_ref);
  txid = ++lab->txid;
  shm_vols[volnum - 1]->map_dirty_flag |= VOLLAB_DIRTY;
  SHM_GET(ptr->mem_ref)->blkver_lo = (0x0FFFFFFFFUL & txid);
  SHM_GET(ptr->mem_ref)->blkver_hi = (0x0FFFFFFFFUL & (txid >> 32));
  MEM_BARRIER;
}


void TX_Next(void)
{ 
  ASSERT((0 < volnum) && (volnum < MAX_VOL + 1));
  ASSERT(NULL != SHM_GET(shm_vols[volnum - 1]->vollab_ref));
  ASSERT(0 == shm_vols[volnum - 1]->local_name[0]);
  ASSERT(WRITE == curr_lock);

  SHM_GET(shm_vols[volnum - 1]->vollab_ref)->txid++;
  shm_vols[volnum - 1]->map_dirty_flag |= VOLLAB_DIRTY;
  MEM_BARRIER;
}


int SyncFD(int fd)
{ int rc;

#ifdef __APPLE__
  rc = fcntl(fd, F_FULLFSYNC);
#else
  rc = fsync(fd);
#endif

  return rc;
}


// Write the label and map block, which a mount has just changed (TX id, clean
// flag), and make sure it is on disk before anything else happens. Returns 0,
// or a negative MUMPS error.
short WriteLabel(int fd, const void *label, int bytes)
{ if ((lseek(fd, 0, SEEK_SET) != 0) ||
      (DB_WriteFull(fd, label, bytes) < 0) ||
      (SyncFD(fd) < 0))
    return -(errno+ERRMLAST+ERRZLAST);
  return 0;
}


void ClearLastBlk(void)
{ int netjobs;          // #jobs + #net daemons

  netjobs = systab->maxjob + shm_vols[0]->num_of_net_daemons;
  bzero(&SHM_GET(shm_vols[volnum - 1]->last_blk_used_ref)[0],   // zot all
                netjobs * sizeof(u_int));
  bzero(&SHM_GET(shm_vols[volnum - 1]->last_blk_written_ref)[0],// zot all
                netjobs * sizeof(u_int));
}


int OpenFile(const char *path, int mode)
{ int fd, i;

#if defined(MV1_F_NOCACHE)
# if defined(__linux__)
  fd = open(path, O_DIRECT | mode);
# endif
# if defined(__APPLE__)
  fd = open(path, mode);
  if (-1 != fd)
    i = fcntl(fd, F_NOCACHE, 1);
# endif
#else
  fd = open(path, mode);
#endif
  return fd;
}

// vim:ts=8:sw=8:et
