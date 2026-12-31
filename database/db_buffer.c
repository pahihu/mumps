// File: mumps/database/db_buffer.c
//
// module database - Buffer Management Database Functions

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
#include <errno.h>                      		// error stuf
#include <fcntl.h>					// for open()
#include <sys/types.h>					// for semaphores
#include <sys/ipc.h>					// for semaphores
#include <sys/sem.h>					// for semaphores
#include "mumps.h"					// standard includes
#include "database.h"
#include "tp.h"					// database protos
#include "proto.h"					// standard prototypes
#include "error.h"					// error strings
#include "rwlock.h"                                     // for barrier
#ifdef MV1_TXCHECK
#include <stddef.h>
#endif

//typedef struct GBD                              	// global buf desciptor
//{ int block;                                    	// block number
//  struct GBD *next;                             	// next entry in list
//  struct DB_BLOCK *mem;                         	// memory addr of block
//  struct GBD *dirty;                            	// to write -> next
//  time_t last_accessed;                         	// last time used
//} gbd;                                          	// end gbd struct
//
// This is a table of the meanings for the following arrangements of member
// contents:
//                     ---------------------------------------
//                     |  block  |  *dirty   |  last_access  |
//                     ---------------------------------------
// GBD is on freelist      0         NULL            0	(or should be)
//
// GBD is being read      SET        NULL            0
//  in from disk.
//
// GBD been garbaged,     SET        SET             0
//  but is on a dirty list.
//
// Note: if dirty pointer is less than (gbd *)3 then this dirty pointer has
// been set by a function to reserve this gbd.
//
// Note also that every GBD should always have its "mem" member set, not NULL.
//
// SEM_GBD is used for reading/writing GBDs and the hash table
//

// A short transfer is not a successful database block operation.
ssize_t DB_ReadFull(int fd, void *buf, size_t len)
{ size_t done = 0;
  while (done < len)
  { ssize_t n = read(fd, (char *)buf + done, len - done);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0)
    { if (n == 0) errno = EIO;
      return -1;
    }
    done += n;
  }
  return (ssize_t)done;
}

ssize_t DB_WriteFull(int fd, const void *buf, size_t len)
{ size_t done = 0;
  while (done < len)
  { ssize_t n = write(fd, (const char *)buf + done, len - done);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0)
    { if (n == 0) errno = EIO;
      return -1;
    }
    done += n;
  }
  return (ssize_t)done;
}

#define Unlink_GBD(vol,x)   UnlinkGBD(vol,x,__FILE__,__LINE__)

void UnlinkGBD(int vol, gbd *oldptr,                    // unlink a GBD
        const char *caller_path, int caller_line)
{ int hash;
  gbd *ptr;

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted

  ASSERT(WRITE == curr_lock);                           // need WRITE lock

  hash = oldptr->hash;                                  // the chain
  // fprintf(stderr,"Unlink_GBD(): hash=%d\r\n",hash); fflush(stderr);
  ASSERT2(0 <= hash);
  ASSERT2(hash < GBD_HASH);
  ptr = SHM_GET(shm_vols[vol]->gbd_hash_ref[hash]);	        // get the list
  if (ptr == oldptr)					// is this it
  { SHM_SET(shm_vols[vol]->gbd_hash_ref[hash], SHM_GET(oldptr->next_ref));    // unlink it
    ptr = 0;                                            // removed
  }
  else						        // inside the chain
  { SHM_SET(SHM_GET(oldptr->prev_ref)->next_ref, SHM_GET(oldptr->next_ref));                  // nxt of prev is my nxt
    ptr = SHM_GET(oldptr->prev_ref);                                 // point to prev
  }
  if (SHM_GET(oldptr->next_ref))                                     // if not last
    SHM_SET(SHM_GET(oldptr->next_ref)->prev_ref, ptr);                           //   point to head/prev

  SHM_SET(oldptr->prev_ref, NULL);                                  // clear chain ptrs
  SHM_SET(oldptr->next_ref, NULL);
  oldptr->hash = -1;                                    // out of hash chains
}


void Link_GBD(gbd *newptr)                              // lnk gbd in hash chain
{ int hash;
  gbd *ptr;

  ASSERT(-1 == newptr->hash);                           // no chain no.
  ASSERT(0 != newptr->block);                           // has block no.

  hash = GBD_BUCKET(newptr->block);                     // calc chain no
  ptr = SHM_GET(shm_vols[volnum-1]->gbd_hash_ref[hash]);          // get head
  newptr->hash = hash;                                  // store chain no
  SHM_SET(newptr->prev_ref, NULL);                                  // no prev
  SHM_SET(newptr->next_ref, ptr);                                   // next is old head
  if (ptr)                                              // not empty chain ?
    SHM_SET(ptr->prev_ref, newptr);                                 // set prev
  SHM_SET(shm_vols[volnum-1]->gbd_hash_ref[hash], newptr);       // set as new head
}


//-----------------------------------------------------------------------------
// Function: Reserve_GBD
// Descript: Called with WRITE lock, reserve GBD buffer, remember
//           that it was reserved.
// Input(s): p - GBD buffer to reserve.
// Return:   None.
//
#ifdef MV1_TXCHECK
// Development check: every block whose content changes under the WRITE lock
// must get a new block version (TXSET). A section remembers each block it
// fetches (or creates), and DB_WillUnlock() compares them again. Violations
// are written to stderr ("TXCHECK: ..."), tests/database-txstamp.py looks.
#define TXC_MAX 4096
static struct { gbd *p; u_int block; u_int64 hash; u_int64 ver; } txc[TXC_MAX];
static int txc_n = 0;

static u_int64 TXC_Hash(gbd *p)
{ const u_char *b = (const u_char *) SHM_GET(p->mem_ref);
  int size = SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size;
  int vo = (int) offsetof(DB_Block, blkver_lo);
  u_int64 h = 1469598103934665603ULL;
  int i;

  for (i = 0; i < size; i++)
  { if ((i >= vo) && (i < vo + 8)) continue;           // the version itself
    h = (h ^ b[i]) * 1099511628211ULL;
  }
  return h;
}

static u_int64 TXC_Ver(gbd *p)
{ DB_Block *b = SHM_GET(p->mem_ref);

  return ((u_int64) b->blkver_hi << 32) | b->blkver_lo;
}

void TXC_Note(gbd *p)
{ int i;

  if (!writing || (WRITE != curr_lock)) return;
  for (i = 0; i < txc_n; i++)
    if (txc[i].p == p) return;
  if (TXC_MAX == txc_n) return;
  txc[txc_n].p = p;
  txc[txc_n].block = p->block;
  txc[txc_n].hash = TXC_Hash(p);
  txc[txc_n].ver = TXC_Ver(p);
  txc_n++;
}

void TXC_Reset(void)
{ txc_n = 0;
}

static void TXC_Check(void)
{ int i;

  for (i = 0; i < txc_n; i++)
  { gbd *p = txc[i].p;

    if ((p->block == txc[i].block) && (TXC_Hash(p) != txc[i].hash) &&
        (TXC_Ver(p) == txc[i].ver))
    { fprintf(stderr, "TXCHECK: block %u changed without a new block version "
                      "(version %llu)\r\n", txc[i].block,
                      (unsigned long long) txc[i].ver);
      fflush(stderr);                                   // report, carry on
    }
  }
  txc_n = 0;
}
#define TXC_NOTE(p)     TXC_Note(p)
#else
#define TXC_NOTE(p)
#define TXC_Check()
#endif

#define MAX_RESERVED_GBDS       (2*MAXTREEDEPTH)
static int numReservedGBDs = 0;                         // no. of reserved GBDs
static gbd *reservedGBDs[MAX_RESERVED_GBDS];            // reserved GBDs

void Reserve_GBD(gbd *p)
{
  ASSERT(writing);                                      // check writing

  SHM_SET(p->dirty_ref, (gbd *) 1);                                 // reserve it
  if (0 == p->rsvd)                                     // not marked?
  { if (MAX_RESERVED_GBDS == numReservedGBDs)           //   rsvd buffer full?
    { mv1_panic("reserved GBD buffer overflow");        //     do panic
    }
    p->rsvd = 1;                                        //   mark it
    reservedGBDs[numReservedGBDs++] = p;                //   save GBD
  }
}

//-----------------------------------------------------------------------------
// Function: DB_WillUnlock
// Descript: Called when WRITE lock will be released on the DB file.
//           releases all reserved GBD buffers in the global buffer cache.
// Input(s): None.
// Return:   None.
//
extern int initGarbed;

void DB_WillUnlock(void)
{ int i;                                                // a handy int
  gbd *ptr;                                             // a GBD ptr

  ASSERT(writing);                                      // check writing
  TXC_Check();                                          // MV1_TXCHECK only

  for (i = 0; i < numReservedGBDs; i++)                 // check each rsvd GBD
  { ptr = reservedGBDs[i];
    if (DIRTY_RESERVED(ptr))                            // if reserved
      SHM_SET(ptr->dirty_ref, 0);                                   //   release it
    ptr->rsvd = 0;
  }
  numReservedGBDs = 0;
  initGarbed = 1;
  return;
}


void Release_GBDs(int stopat)
{ if (0 == stopat)
  { while (level >= 0)                                  // for each
    { if (blk[level])
      { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)             // if we reserved it
        { SHM_SET(blk[level]->dirty_ref, NULL);                     // clear that
        }
      }
      level--;                                          // previous
    }
    // level = 0;
  }
  else
  { while (level)                                       // for each
    { if (blk[level])
      { if (SHM_GET(blk[level]->dirty_ref) == (gbd *) 1)             // if we reserved it
        { SHM_SET(blk[level]->dirty_ref, NULL);                     // clear that
        }
      }
      level--;                                          // previous
    }
  }
}

//-----------------------------------------------------------------------------
// Function: Get_block
// Descript: Get specified block into blk[level] - get GBD first
//	     The gbd found is returned in blk[level]
//	     ->dirty is set to (gbd *) 1 if (writing)
//	     ->last_accessed is set to the current time
//	     The block pointers idx & iidx are setup, Index is set to LOW_INDEX
// Input(s): Block number to get
// Return:   0 -> Ok, negative MUMPS error
//

extern pid_t mypid;

/*
 * Optional scan-resistant replacement ring. This is a soft admission policy,
 * not a partition: all descriptors remain in the shared hash and global
 * CLOCK allocator. A job that has filled its ring preferentially recycles its
 * own recently loaded, still-cold data pages. Dirty or busy pages and upper
 * tree levels never become ring victims. The normal allocator is the fallback.
 *
 * Only process-local state is added. A ring entry is an index and block number,
 * not a retained pointer, and is revalidated under the exclusive DB lock.
 * No disk or shared-memory layout change.
 */
#define CACHE_RING_MAX 512
#define CACHE_RING_PROBES 32
typedef struct
{ int slot;
  u_int block, own_refs;
} cache_ring_entry;
typedef struct
{ const vol_def *volume;
  const gbd *head;
  int nbuf, size, count, next, hand, reuse_slot, last_leaf;
  cache_ring_entry entry[CACHE_RING_MAX];
  unsigned long long fills, local, fallback, probes, dirty, hot;
} cache_ring;
static cache_ring cache_rings[MAX_VOL];
static pid_t cache_ring_pid;
static int cache_ring_mode = -2;   // -2: not initialized, -1: auto, 0: off
static const char *cache_ring_report;
int db_cache_scan;   // enabled after the first allocation in scan mode
static int cache_ring_registered;

static void CacheRingReport(void)
{ int i;
  FILE *fp;
  char path[1024];

  if (!cache_ring_report || cache_ring_pid != getpid()) return;
  if (snprintf(path, sizeof(path), "%s/%ld.csv", cache_ring_report,
               (long)cache_ring_pid) >= (int)sizeof(path)) return;
  fp = fopen(path, "w");
  if (!fp) return;
  for (i = 0; i < MAX_VOL; i++)
  { cache_ring *r = &cache_rings[i];
    if (r->fills || r->local || r->fallback)
      fprintf(fp, "%d,%d,%llu,%llu,%llu,%llu,%llu,%llu\n",
              i+1, r->size, r->fills, r->local, r->fallback,
              r->probes, r->dirty, r->hot);
  }
  fclose(fp);
}

static cache_ring *CacheRingForVolume(void)
{ cache_ring *r;
  vol_def *v = shm_vols[volnum-1];
  int size;
  pid_t pid = getpid();

  if (cache_ring_pid != pid || cache_ring_mode == -2)
  { const char *opt = getenv("MUMPS_CACHE_RING");
    char *end;
    long n;
    memset(cache_rings, 0, sizeof(cache_rings));
    cache_ring_pid = pid;
    cache_ring_mode = 0;                          // experimental, opt-in
    db_cache_scan = opt && (!strcmp(opt, "scan") || !strncmp(opt, "scan:", 5));
    if (opt && (!strcmp(opt, "scan") || !strcmp(opt, "auto")))
      cache_ring_mode = -1;
    else if (opt && *opt)
    { n = strtol(db_cache_scan ? opt+5 : opt, &end, 10);
      if (!*end && n > 0 && n <= CACHE_RING_MAX)
        cache_ring_mode = (int)n;
    }
    if (!cache_ring_mode) db_cache_scan = 0;
    cache_ring_report = getenv("MUMPS_CACHE_RING_REPORT");
    if (cache_ring_report && !cache_ring_registered)
    { atexit(CacheRingReport);
      cache_ring_registered = 1;
    }
  }
  // Daemons have no client working set. Retain the normal policy.
  if (!cache_ring_mode || !partab.jobtab ||
      (db_cache_scan && (writing || wanna_writing))) return NULL;
  r = &cache_rings[volnum-1];
  if (r->volume != v || r->head != SHM_GET(v->gbd_head_ref) || r->nbuf != v->num_gbd)
  { memset(r, 0, sizeof(*r));
    r->volume = v;
    r->head = SHM_GET(v->gbd_head_ref);
    r->nbuf = v->num_gbd;
    size = cache_ring_mode;
    if (size == -1)
    { size = v->num_gbd / (2 * systab->maxjob);
      if (size < 8) size = 8;
      if (size > 256) size = 256;
    }
    if (size > v->num_gbd / 4) size = v->num_gbd / 4;
    r->size = size;
    r->reuse_slot = -1;
    r->last_leaf = -1;
  }
  return r->size ? r : NULL;
}

static gbd *CacheRingVictim(cache_ring *r, time_t now)
{ int i, k, pos, limit;
  gbd *p;
  cache_ring_entry *e;

  if (!r || r->count < r->size) return NULL;
  limit = r->size < CACHE_RING_PROBES ? r->size : CACHE_RING_PROBES;
  for (i = 0; i < limit; i++)
  { pos = r->hand;
    r->hand = (r->hand + 1) % r->size;
    e = &r->entry[pos];
    if (e->slot < 0 || e->slot >= r->nbuf || !e->block) continue;
    p = &SHM_GET(shm_vols[volnum-1]->gbd_head_ref)[e->slot];
    r->probes++;
    if (p->block != e->block || p->hash < 0 || p->hash >= GBD_HASH)
      continue;
    if (SHM_GET(p->dirty_ref) != NULL || p->rsvd || p->last_accessed <= 0 ||
        p->last_accessed >= now)
    { r->dirty++; continue; }
    // Scan mode discounts consecutive references to the same admitted leaf
    // by this job (several records may occupy a page). Other references are
    // evidence of reuse, subject to normal GCLOCK aging.
    if (REFD_VALUE(p) > (db_cache_scan ? e->own_refs : 1) ||
        SHM_GET(p->mem_ref)->type <= 64 ||
        !memcmp(SHM_GET(p->mem_ref)->global.buf, "$GLOBAL", 8))
    { r->hot++; continue; }
    for (k = 0; k <= level && k < MAXTREEDEPTH; k++)
      if (blk[k] == p) break;
    if (k <= level && k < MAXTREEDEPTH) continue;
    r->reuse_slot = pos;
    r->local++;
    return p;
  }
  return NULL;
}

static void CacheRingRemember(cache_ring *r, gbd *p)
{ int pos;
  if (!r) return;
  r->fills++;
  if (r->reuse_slot >= 0)
    pos = r->reuse_slot;                           // replace the same slot
  else
  { pos = r->next;
    r->next = (r->next + 1) % r->size;
    if (r->count < r->size) r->count++;
  }
  r->entry[pos].slot = (int)(p - r->head);
  r->entry[pos].block = p->block;
  r->entry[pos].own_refs = 1;
  if (db_cache_scan && SHM_GET(p->mem_ref)->type > 64 &&
      memcmp(SHM_GET(p->mem_ref)->global.buf, "$GLOBAL", 8))
    r->last_leaf = pos;
  else if (r->last_leaf == pos)
    r->last_leaf = -1;
  r->reuse_slot = -1;
}

// Only consecutive hits on the last admitted leaf are discounted. Looking
// up every ring entry on a cache hit would penalize the shared-reader path.
void DB_CacheRingTouch(gbd *p)
{ cache_ring *r;
  cache_ring_entry *e;
  if (!db_cache_scan || writing || wanna_writing) return;
  r = &cache_rings[volnum-1];
  if (r->volume != shm_vols[volnum-1] || r->last_leaf < 0 ||
      r->head != SHM_GET(shm_vols[volnum-1]->gbd_head_ref)) return;
  e = &r->entry[r->last_leaf];
  if (e->block == p->block && e->slot == p-r->head &&
      e->own_refs != (u_int)-1)
    e->own_refs++;
}

static gbd *GetGBDEx(cache_ring **ring_out);

static short GetBlockEx(u_int blknum,char *file,int line)      // Get block
{ int i;
  short s;
  off_t file_off;
  gbd *ptr;
  int refd_inited = 0;
  int upgraded = 0;
  cache_ring *ring;

  ATOMIC_INCREMENT(shm_vols[volnum-1]->stats.logrd);
  if (LB_ENABLED == gbd_local_state)
  { ASSERT((curr_lock == READ || curr_lock == WRITE) && !writing && !wanna_writing);
    ptr = LB_GetBlock(blknum);
    if (NULL == ptr)
      return -(ERRZ94 + ERRMLAST);
    blk[level] = ptr;
    goto exitP;
  }

  // A read lock protects both the hash chain and the tree path.
  ASSERT(curr_lock == READ || curr_lock == WRITE);
  if (curr_lock != READ && curr_lock != WRITE)
    return -(ERRZ61 + ERRMLAST);
  ptr = SHM_GET(shm_vols[volnum-1]->gbd_hash_ref[GBD_BUCKET(blknum)]);
  while (ptr != NULL)
  { if (ptr->block == blknum && GBD_ACCESSED(ptr) > 0)
    { blk[level] = ptr;
      goto exit;
    }
    ptr = SHM_GET(ptr->next_ref);
  }
  // The only safe in-place upgrade is an atomic, nonblocking conversion.
  // On failure the caller still owns READ and must restart the traversal.
  if (curr_lock != WRITE)
  { if (!SemTryUpgrade()) return DB_RESTART;
    upgraded = 1;
  }
  // Publish only a fully read buffer, under the exclusive lock.
  file_off = (off_t) blknum - 1;			// block#
  file_off = (file_off * (off_t) SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size)
           + (off_t) SHM_GET(shm_vols[volnum-1]->vollab_ref)->header_bytes;
  if (volnum > 1)
  { if (shm_vols[volnum-1]->file_name[0] == 0)
    { if (partab.vol_fds[volnum-1])
        close(partab.vol_fds[volnum-1]);
      partab.vol_fds[volnum-1] = 0;
      s = -(ERRZ72+ERRMLAST);
      goto read_error;
    }
    if (partab.vol_fds[volnum-1] == 0)
    { i = open(shm_vols[volnum-1]->file_name, O_RDONLY);
      if (i < 0)
      { s = -(errno+ERRMLAST+ERRZLAST);
        goto read_error;
      }
      partab.vol_fds[volnum-1] = i;
    }
  }

  ptr = GetGBDEx(&ring);
  if (!ptr)
  { if (!upgraded) mv1_panic("GetBlock: insufficient preflight cache space");
    s = DB_RESTART;
    goto read_error;
  }
  blk[level] = ptr;
  shm_vols[volnum-1]->stats.phyrd++;
#ifdef MV1_CACHE_IO
  fprintf(stderr,"%d %20lld R %u\r\n",mypid,monotonic_time(),blknum);
  fflush(stderr);
#endif
  if (lseek(partab.vol_fds[volnum-1], file_off, SEEK_SET) != file_off ||
      DB_ReadFull(partab.vol_fds[volnum-1], SHM_GET(blk[level]->mem_ref),
                  SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size) < 0)
  { s = -(errno+ERRMLAST+ERRZLAST);
    shm_vols[volnum-1]->stats.diskerrors++;
    Free_GBD(volnum-1, blk[level]);
    blk[level] = NULL;
    goto read_error;
  }
  blk[level]->block = blknum;
  REFD_READ_INIT(blk[level]);
  refd_inited = 1;
  REFD_TYPED_INIT(blk[level]);
  blk[level]->last_accessed = MTIME(0);
  Link_GBD(blk[level]);
  CacheRingRemember(ring, blk[level]);
  goto exit;
read_error:
  if (upgraded) SemOp(SEM_GLOBAL, WR_TO_R);
  return s;
exit:
  // Already queued buffers can be modified without another Queit().
  if (writing && curr_lock == WRITE && shm_vols[volnum-1]->bkprunning)
    Mark_changes(volnum-1, blknum);
  if (LB_FILL == gbd_local_state)			// local buffer fill?
  { LB_AddBlock(blk[level]);				//   add to local buffer
  }
  if ((writing) && (RESERVED(blk[level])))	        // if writing
  { Reserve_GBD(blk[level]);                            // reserve it
  }
  GBD_TOUCH(blk[level]);                              // set access time
  TXC_NOTE(blk[level]);
  if (!refd_inited)
  { REFD_MARK(blk[level]);
    if (db_cache_scan) DB_CacheRingTouch(blk[level]);
  }
  if (upgraded) SemOp(SEM_GLOBAL, WR_TO_R);
exitP:
  MEM_BARRIER;
  if (tp_level)						// transaction: remember
  { DB_Block *tb = SHM_GET(blk[level]->mem_ref);	//   the version we saw
    TPG_ReadBlock(volnum-1, blk[level]->block,
                  ((u_int64) tb->blkver_hi << 32) | tb->blkver_lo);
  }
  Index = LOW_INDEX;					// first one
  idx = (u_short *) SHM_GET(blk[level]->mem_ref);			// point at the block
  iidx = (int *) SHM_GET(blk[level]->mem_ref);			// point at the block
#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"--- E:GetBlock\r\n"); fflush(stderr);
#endif
  return 0;						// return success
}

short GetBlock(u_int blknum,char *file,int line)        // Get block
{
  if (LB_ENABLED == gbd_local_state)
    return GetBlockEx(blknum,file,line);  // only inspect the private snapshot
  Check_BlockNo(volnum-1, blknum,                       // check blknum, die
                CBN_ALLOCATED | CBN_INRANGE,    
                "Get_block", file, line, 1);
  return GetBlockEx(blknum,file,line);
}

short GetBlockRaw(u_int blknum, char *file, int line)   // Get block, raw
{ short s;
  s = Check_BlockNo(volnum-1, blknum, CBN_INRANGE,      // check blknum
                        "Get_block_raw", file, line, 0);
  if (s < 0)
    return s;
  return GetBlockEx(blknum,file,line);
}

//-----------------------------------------------------------------------------
// Function: New_block
// Descript: Get new block into blk[level] - get GBD first
//	     The gbd found is returned in blk[level]
//	     ->dirty is set to (gbd *) -1
//	     ->last_accessed is set to the current time
//	     The entire block is zeroed
//	     The block pointers idx & iidx are setup, Index is set to LOW_INDEX
// Input(s): none
// Return:   0 -> Ok, negative MUMPS error
// Note:     curr_lock MUST be WRITE when calling this function
//
short New_block()					// get new block
{ int i;						// a handy int
  u_int blknum;						// the block#
  u_char *c;						// character ptr
  u_char *end;						// end of map
  int hash;
  cache_ring *ring;

// NEED TO ADD A CHECK FOR A DIRTY MAP SCAN IN PROGRESS HERE

  ASSERT(WRITE == curr_lock);                           // need WRITE lock

  blk[level] = GetGBDEx(&ring);
  if (!blk[level])
    mv1_panic("New_block: insufficient cache space under exclusive lock");

  Index = LOW_INDEX;					// first one
  c = (u_char *)SHM_GET(shm_vols[volnum-1]->first_free_ref);	// look at first_free
  end = ((u_char *) SHM_GET(shm_vols[volnum-1]->map_ref))		// start
	+ (SHM_GET(shm_vols[volnum-1]->vollab_ref)->max_block / 8); // plus bits
  while (c <= end)					// scan map
  { if (*c != 255)					// is there space
    { blknum = (c - ((u_char *) SHM_GET(shm_vols[volnum-1]->map_ref))) * 8; // base number
      for (i = 0; ((1 << i) & *c); i++);		// find first free bit
      blknum = blknum + i;				// add the little bit
      if (blknum <= SHM_GET(shm_vols[volnum-1]->vollab_ref)->max_block)
      { *c |= (1 << i);					// mark block as used
	Mark_map_dirty(volnum-1, blknum);		// mark map dirty
        blk[level]->block = blknum;			// save in structure
        Reserve_GBD(blk[level]);                        // reserve it
	blk[level]->last_accessed = MTIME(0);		// accessed
        REFD_NEW_INIT(blk[level]);                      // mark referenced
        Link_GBD(blk[level]);
        CacheRingRemember(ring, blk[level]);
	bzero(SHM_GET(blk[level]->mem_ref), SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size);
        TXC_NOTE(blk[level]);
        MEM_BARRIER;
	SHM_SET(shm_vols[volnum-1]->first_free_ref, c);		// save this
        shm_vols[volnum-1]->stats.blkalloc++;        // update stats
        DBG(mv1log(0,"New_block: blk=%d",blknum));
#ifdef MV1_CACHE_IO
        fprintf(stderr,"%d %20lld A %d\r\n",mypid,monotonic_time(),blk[level]->block);
        fflush(stderr);
#endif
	return 0;					// return success
      }
    }
    c++;						// point at next
  }							// end map scan
  Free_GBD(volnum-1, blk[level]);			// give it back
  return -(ERRMLAST + ERRZ11);				// error - no room
}

void WriteBlock(gbd *gbdptr)				// write GBD
{ off_t file_off;                               	// for lseek() et al
  int i;						// a handy int
  u_int blkno;                                          // block#
  int dbfd;

//  if (!writing)
//    shm_vols[volnum-1]->stats.eventcnt++;            // update stats

#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"WriteBlock: %d %p\r\n",gbdptr->block,SHM_GET(gbdptr->dirty_ref));fflush(stderr);
#endif
#ifdef MV1_CACHE_IO
  fprintf(stderr,"%d %20lld W %d\r\n",mypid,monotonic_time(),gbdptr->block);
  fflush(stderr);
#endif
  blkno = gbdptr->block;
  dbfd = partab.vol_fds[volnum - 1];
  Check_BlockNo(volnum-1, blkno,                        // check blkno validity
                CBN_INRANGE | CBN_ALLOCATED,
                "WriteBlock", 0, 0, 1);         
  file_off = (off_t) blkno - 1;		                // block#
  file_off = (file_off * (off_t)
	SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size)
	+ (off_t) SHM_GET(shm_vols[volnum-1]->vollab_ref)->header_bytes;
  file_off = lseek( dbfd, file_off, SEEK_SET);          // seek to block
  if (file_off < 1)
  { shm_vols[volnum-1]->stats.diskerrors++;	        // count an error
    mv1_panic("lseek failed in WriteBlock()!!");        // die on error
  }
  i = DB_WriteFull( dbfd, SHM_GET(gbdptr->mem_ref),
	 SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size);    // write it
  if (i < 0)
  { shm_vols[volnum-1]->stats.diskerrors++;	        // count an error
    mv1_panic("write failed in WriteBlock()!!");
  }
  shm_vols[volnum-1]->stats.phywt++;                 // count a write
  SHM_SET(gbdptr->dirty_ref, NULL);
  MEM_BARRIER;
}							// end write code

//-----------------------------------------------------------------------------
// Function: Get_GBDs
// Descript: Ensure there are n available GDBs
// Input(s): number of GBDs required
// Return:   none
// Note:     No lock is held when calling this function.
//	     When it completes, it returns with a write lock held.
//

#define GBD_SLEEP               (10)
#define GBD_TRIES_PER_SEC	(4 * (1000 / GBD_SLEEP))
#define GBD_TRIES		(60 * GBD_TRIES_PER_SEC)

void Get_GBDs(int greqd)				// get n free GBDs
{ return Get_GBDsEx(greqd, 0);
}

//-----------------------------------------------------------------------------
// Function: Get_GBDs
// Descript: Ensure there are n available GDBs
// Input(s): number of GBDs required
// Return:   none
// Note:     No lock is held when calling this function.
//	     When it completes, it returns with a write lock held.
//

// block allapotok
//      szabad                  a free listaban van
//      piszkos                 modositottak a blokkot
//      piszkos + sorban van    modositottak a blokkot + WD sorban van
//      nem piszkos             nem modositottak
//
void Get_GBDsEx(int greqd, int haslock)			// get n free GBDs
{ int i, j;						// a handy int
  int curr;						// current count
  gbd *ptr;						// and pointer
  time_t now;						// current time
  int pass = 0;						// pass number
  int num_gbd = shm_vols[volnum-1]->num_gbd;         // local var
  // int locked[5], clean, freelst;

start:
  if (!haslock)
    while (SemOp(SEM_GLOBAL, WRITE));                   // get write lock
  haslock = 0;                                          // clear for next turns
  curr = 0;						// clear current  
  ptr = SHM_GET(shm_vols[volnum-1]->gbd_hash_ref [GBD_HASH]);	// head of free list
  while (ptr != NULL)					// while some there
  { curr++;						// count it
    if (curr >= greqd)					// if enough there
    { return;						// just exit
    }
    ptr = SHM_GET(ptr->next_ref);					// point at next
  }							// end while

  now = MTIME(0) + 1;				        // get current time

  // fprintf(stderr,"Get_GBDs(): search begin\r\n"); fflush(stderr);

  // clean = 0; freelst = 0; for (i = 0; i < 5; i++) locked[i] = 0;
  i = (shm_vols[volnum-1]->hash_start + 1) % num_gbd;// where to start
  for (j = 0; j < num_gbd; j++, i = (i + 1) % num_gbd)
  { ptr = &SHM_GET(shm_vols[volnum-1]->gbd_head_ref)[i];
    // if (GBD_HASH == ptr->hash) freelst++;
    // if (DIRTY_RESERVED(ptr)) locked[(int) ptr->dirty]++;
    if ((GBD_HASH == ptr->hash)                       	// skip GBDs on free lst
        || DIRTY_RESERVED(ptr))	                        //   or reserved
      continue;
    if (0 == ptr->block)  				// if no block
    { // fprintf(stderr,"Get_GBDs(): block == 0\r\n"); fflush(stderr);
      // fprintf(stderr,"Get_GBDs(): before Unlink_GBD\r\n"); fflush(stderr);
      if (ptr->hash != -1)
        Unlink_GBD(volnum-1, ptr);                      // unlink ptr
      // fprintf(stderr,"Get_GBDs(): after Unlink_GBD\r\n"); fflush(stderr);
      Free_GBD(volnum-1, ptr);                          // hook to free
      curr++;						// count this
      if (curr >= greqd)				// if enough there
        return;					        // just exit
      continue;					        // next ptr
    }							// end - no block
    // if (ptr->dirty == NULL) clean++;
    if ((SHM_GET(ptr->dirty_ref) == NULL) &&				// if free
        (now > ptr->last_accessed) &&                   //   and not viewed
        (0   < ptr->last_accessed))			//   and there is a time
    { curr++;					        // count that
      if (curr >= greqd)				// if enough there
        return;					        // just exit
    }
  }

  // If writeback cannot make progress, report the actual descriptor
  // state while it is still protected by the global lock. A timeout
  // otherwise cannot distinguish queued writes from leaked reservations.
  if (pass >= GBD_TRIES)
  { int reserved = 0, dirty = 0, pinned = 0;
    char msg[256];
    for (j = 0; j < num_gbd; j++)
    { ptr = &SHM_GET(shm_vols[volnum-1]->gbd_head_ref)[j];
      if (GBD_HASH == ptr->hash) continue;
      if (DIRTY_RESERVED(ptr)) reserved++;
      else if (SHM_GET(ptr->dirty_ref)) dirty++;
      else if (ptr->block && ptr->last_accessed <= 0) pinned++;
    }
    snprintf(msg, sizeof(msg),
             "Get_GBDs: Can't get enough GBDs after 60 seconds: "
             "VOL%d requested=%d available=%d total=%d "
             "reserved=%d dirty=%d pinned/zotted=%d dirtyQ=%d",
             volnum, greqd, curr, num_gbd, reserved, dirty, pinned, DirtyQ_Len());
    SemOp(SEM_GLOBAL, -curr_lock);
    mv1_panic(msg);
    return;
  }
  if (0 == (pass & 3))                                  // will wait ?
    shm_vols[volnum - 1]->stats.gbswait++;           //   update stats
  SemOp(SEM_GLOBAL, -curr_lock);			// release our lock
  if (pass & 3)
    SchedYield();                                       // yield
  else
  { MSleep(GBD_SLEEP);                                  // wait
  }
  pass++;						// increment a pass
  // fprintf(stderr,"Get_GBDs(): greqd = %d, curr = %d, clean = %d, freelst = %d [", greqd, curr, clean, freelst);
  // for (i = 1; i < 5; i++) fprintf(stderr, " %d", locked[i]);
  // fprintf(stderr, "]\r\n");
  // fflush(stderr);
  goto start;						// try again
}

//-----------------------------------------------------------------------------
// Function: Get_GBD
// Descript: Get a GBD into blk[level]
//	     ->block, next, dirty and last_accessed are cleared
//	     The block pointers idx & iidx are setup
//	     The block is NOT zeroed
// Input(s): none
// Return:   none
// Note:     curr_lock MUST be WRITE when calling this function
//

static
gbd* GetGBDEx(cache_ring **ring_out)				        // get a GBD
{ int i, j;						// a handy int
  time_t now;						// current time
  gbd *ptr;						// loop gbd ptr
  gbd *oldptr;					        // remember last unrefd
  int avail;                                            // flag available blk
  int num_gbd = shm_vols[volnum-1]->num_gbd;         // local var
  int oldpos, k;
  u_int oldval;
  cache_ring *ring = CacheRingForVolume();

  if (ring_out) *ring_out = ring;
  if (ring) ring->reuse_slot = -1;
  ASSERT(WRITE == curr_lock);                           // need WRITE lock

#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"ENTER GBD\r\n"); fflush(stderr);
#endif
  oldval  = (u_int) -1;
  oldptr = NULL;
  oldpos = -1;
  if (SHM_GET(shm_vols[volnum-1]->gbd_hash_ref [GBD_HASH]))	// any free?
  { oldptr = SHM_GET(shm_vols[volnum-1]->gbd_hash_ref [GBD_HASH]);// get one
    ASSERT(GBD_HASH == oldptr->hash);                   // in free list
    SHM_SET(shm_vols[volnum-1]->gbd_hash_ref [GBD_HASH]
      , SHM_GET(oldptr->next_ref));			                // unlink it
    // fprintf(stderr,"Get_GBD(): from free list\r\n"); fflush(stderr);
#ifdef MV1_CACHE_IO
    fprintf(stderr,"%d %20lld F\r\n",mypid,monotonic_time());
    fflush(stderr);
#endif
    goto exit;						// common exit code
  }

  now = MTIME(0) + 1;				        // get current time

  oldptr = CacheRingVictim(ring, now);
  if (oldptr) goto unlink_gbd;                     // leave global CLOCK hand alone
  if (ring) ring->fallback++;

  i = (shm_vols[volnum-1]->hash_start + 1) % num_gbd;// where to start
  for (j = 0; j < num_gbd; j++, i = (i + 1) % num_gbd)  // for each GBD
  { ptr = &SHM_GET(shm_vols[volnum-1]->gbd_head_ref)[i];
    if (DIRTY_RESERVED(ptr))                            // skip if reserved
      continue;
    if (!writing)
    { // Preserve the current block as well as ancestors: DATA may still
      // need its original record after crossing to a right sibling.
      for (k = 0; k <= level; k++)
        if (blk[k] == ptr) break;
      if (k <= level) continue;
    }
    if (0 == ptr->block)  				// no block ?
    { oldptr = ptr;                                     // mark this
      oldpos = i;				        // remember this
      // fprintf(stderr,"Get_GBD(): from block == 0/unreferenced clean\r\n");
      // fflush(stderr);
      goto unlink_gbd;				        // common exit code
    }							// end found expired
    avail = (SHM_GET(ptr->dirty_ref) == NULL) &&			// if free
	    (now > ptr->last_accessed) &&               //   and not viewed
            (0   < ptr->last_accessed);                 //   and not being read
    if (avail)
    { if (REFD_VALUE(ptr))                              // used ?
      { REFD_UNMARK(ptr);                               //   decr. ref
        if ((REFD_VALUE(ptr)) &&                        // search
            (REFD_VALUE(ptr) < oldval))                 //   for min.
        { oldptr = ptr;                                 //     used
          oldpos = i;
          oldval = REFD_VALUE(ptr);
        }
      }
      if (0 == REFD_VALUE(ptr))                         // not used ?
      { oldptr = ptr;                                   //  use it
        oldpos = i;
        goto unlink_gbd;
      }
    }
  }							// end for every GBD

  // The caller must wait for cache room *before* following any
  // database pointers. Releasing the lock here invalidates those pointers.
  if (NULL == oldptr) return NULL;

  // NB.
  // - oldval can be zero, if we decrement from 1
  // - every ref should be decremented by (oldval-1)
  if (oldval && --oldval)
  { for (i = 0; i < num_gbd; i++)                       // for each GBD
    { ptr = &SHM_GET(shm_vols[volnum-1]->gbd_head_ref)[i];
      if ((0    == ptr->block) ||                       // no block ?
          (NULL != SHM_GET(ptr->dirty_ref)))                         //   or dirty ?
        continue;
      avail = (now > ptr->last_accessed) &&             // not viewed
              (0   < ptr->last_accessed);               //   and not being read
      if (avail)
      { if (REFD_VALUE(ptr))
        { REFD_DEC(ptr,oldval);
        }
      }
    }
  }							// end for every GBD
unlink_gbd:
#ifdef MV1_CACHE_IO
  fprintf(stderr,"%d %20lld C %d(%d)\r\n",mypid,monotonic_time(),oldptr->block,oldptr->refd);
  fflush(stderr);
#endif
  if (!ring || ring->reuse_slot < 0)
    shm_vols[volnum-1]->hash_start = oldpos;

  // fprintf(stderr,"Get_GBD(): before Unlink_GBD\r\n"); fflush(stderr);
  if (oldptr->hash != -1)
    Unlink_GBD(volnum-1, oldptr);                       // unlink oldptr
  // fprintf(stderr,"Get_GBD(): after Unlink_GBD\r\n"); fflush(stderr);

exit:
  oldptr->block = 0;			                // no block attached
  // fprintf(stderr,"Get_GBD(): exit\r\n"); fflush(stderr);
  SHM_SET(oldptr->next_ref, NULL);				        // clear link
  if (writing)                                          // writing?
  { Reserve_GBD(oldptr);                                //   reserve it
  }
  else
  { SHM_SET(oldptr->dirty_ref, NULL);                               // clear dirty
  }
  oldptr->last_accessed = (time_t) 0;		        // and time
  REFD_READ_INIT(oldptr);                               // mark refd
  SHM_SET(oldptr->prev_ref, NULL);                                  // clear prev link
  oldptr->hash = -1;                                    // clear hash chain
  MEM_BARRIER;
  idx = (u_short *) SHM_GET(oldptr->mem_ref);			// set this up
  iidx = (int *) SHM_GET(oldptr->mem_ref);			        // and this
  return oldptr; 
}

void Get_GBD(void)                                      // get a GBD
{ blk[level] = GetGBDEx(NULL);				// store where reqd
  if (!blk[level])
    mv1_panic("Get_GBD: insufficient cache space under exclusive lock");
#ifdef MV1_CACHE_DEBUG
  fprintf(stderr,"EXIT GBD\r\n"); fflush(stderr);
#endif
}


//-----------------------------------------------------------------------------
// Function: Free_GBD
// Descript: Free specified GBD (if ->block non-zero, remove from hash table)
// Input(s): GDB pointer
// Return:   none
// Note:     curr_lock MUST be WRITE when calling this function
//
void Free_GBD(int vol, gbd *free)			// Free a GBD
{ gbd *ptr;						// a handy pointer

  ASSERT(0 <= vol);                                     // valid vol[] index
  ASSERT(vol < MAX_VOL);
  ASSERT(NULL != SHM_GET(shm_vols[vol]->vollab_ref));             // mounted
  ASSERT(free->vol == vol);                             // same volume

  ASSERT(WRITE == curr_lock);                           // need WRITE lock

  if (free->block)					// if there is a blk#
  { Unlink_GBD(vol, free);                              // unlink GBD ptr
  }

  SHM_SET(free->prev_ref, NULL);
  REFD_CLEAR(free);
  free->hash = GBD_HASH;
  SHM_SET(free->next_ref, SHM_GET(shm_vols[vol]->gbd_hash_ref[GBD_HASH]));    // get free list
  SHM_SET(shm_vols[vol]->gbd_hash_ref[GBD_HASH], free); 	        // link it in
  free->block = 0;					// clear this
  SHM_SET(free->dirty_ref, NULL);					// and this
  free->last_accessed = (time_t) 0;			// and this
  MEM_BARRIER;
  return;						// and exit
}

// vim:ts=8:sw=8:et
