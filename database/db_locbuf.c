#include <stdio.h>
#include <stdlib.h>				// for malloc()
#include <strings.h>                            // for bcopy()
#include <time.h>
#include <sys/types.h>				// for types
#include "mumps.h"
#include "database.h"
#include "error.h"
#include "proto.h"
#include "tp.h"


// One snapshot consists exclusively of blocks copied during one real read
// transaction. Never extend its lifetime on a hit or mix in newer blocks.
static u_int64 snapshot_start;
static u_int snapshot_config;
static gbd *last_leaf;
static u_int last_flags;
#define LB_TIMEOUT_MASK 0x7fffU
#define LB_FAILED (-(ERRZ94 + ERRMLAST))

static u_int LB_Config(void)
{ return __atomic_load_n(&systab->locbufTO, __ATOMIC_ACQUIRE);
}

u_int LB_Timeout(void)
{ return LB_Config() & LB_TIMEOUT_MASK;
}

void LB_SetTimeout(u_int timeout)
{ u_int old = LB_Config(), updated;
  // Upper bits are a configuration generation: even off/on between two
  // reads in another job invalidates that job's previous snapshot.
  do {
    updated = ((old & ~LB_TIMEOUT_MASK) + LB_TIMEOUT_MASK + 1U) | timeout;
  } while (!__atomic_compare_exchange_n(&systab->locbufTO, &old, updated,
                                        0, __ATOMIC_RELEASE, __ATOMIC_RELAXED));
  LB_Clear();
}

static u_int64 LB_Now(void)
{ struct timespec ts;
  if (clock_gettime(CLOCK_MONOTONIC, &ts)) return 0;
  return (u_int64)ts.tv_sec * 1000000000ULL + ts.tv_nsec;
}

void LB_Clear(void)
{ partab.gbd_nlocal = 0;
  snapshot_start = 0;
  last_leaf = NULL;
}

void LB_CleanUp(void)
{ free(partab.gbd_local);
  free(partab.gbd_mem);
  partab.gbd_local = NULL;
  partab.gbd_mem = NULL;
  LB_Clear();
  gbd_local_state = LB_DISABLED;
}

void LB_Init(void)
{ int i;
  LB_CleanUp();
  partab.gbd_mem = malloc(MAX_LOCBUF * MAX_LOCBLK);
  partab.gbd_local = calloc(MAX_LOCBUF, sizeof(gbd));
  if (!partab.gbd_mem || !partab.gbd_local)
  { LB_CleanUp();
    return;
  }
  for (i = 0; i < MAX_LOCBUF; i++)
    SHM_SET(partab.gbd_local[i].mem_ref,
      (struct DB_BLOCK *)(partab.gbd_mem + i * MAX_LOCBLK));
}

gbd *LB_GetBlock(u_int blknum)
{ int i;
  for (i = 0; i < partab.gbd_nlocal; i++)
  { gbd *ptr = &partab.gbd_local[i];
    if (ptr->vol == volnum - 1 && ptr->block == blknum)
      return ptr;
  }
  // The caller may still have pointers into this snapshot. Only the wrapper
  // discards it, after the failed operation has unwound and unlocked.
  return NULL;
}

// Unlike last_blk_used in shared memory, this hint always refers to the
// same private snapshot, and carries the directory flags of that lookup.
gbd *LB_LastLeaf(void)
{ if (last_leaf && last_leaf->vol == volnum - 1 &&
      SHM_GET(last_leaf->mem_ref)->type == db_var.uci + 64 &&
      !X_NE(SHM_GET(last_leaf->mem_ref)->global, db_var.name.var_xu))
  { partab.jobtab->last_block_flags[volnum - 1] = last_flags;
    return last_leaf;
  }
  return NULL;
}

void LB_RememberLeaf(u_int block)
{ last_leaf = LB_GetBlock(block);
  last_flags = partab.jobtab->last_block_flags[volnum - 1];
}

void LB_AddBlock(gbd *ptr)
{ int i, size;
  if (!partab.gbd_local || LB_Config() != snapshot_config)
    return;
  ASSERT(curr_lock == READ || curr_lock == WRITE);
  size = SHM_GET(shm_vols[volnum-1]->vollab_ref)->block_size;
  if (size > MAX_LOCBLK || partab.gbd_nlocal == MAX_LOCBUF)
    return;
  if (LB_GetBlock(ptr->block)) return;
  if (!partab.gbd_nlocal)
    snapshot_start = LB_Now();
  if (!snapshot_start) return;
  i = partab.gbd_nlocal++;
  partab.gbd_local[i].block = ptr->block;
  bcopy(SHM_GET(ptr->mem_ref), SHM_GET(partab.gbd_local[i].mem_ref), size);
  SHM_SET(partab.gbd_local[i].dirty_ref, NULL);
  partab.gbd_local[i].last_accessed = 1;
  partab.gbd_local[i].refd = 1;
  partab.gbd_local[i].vol = volnum - 1;
}

int LB_Valid(void)
{ u_int64 now = LB_Now();
  return partab.gbd_nlocal && LB_Config() == snapshot_config &&
         now && now >= snapshot_start &&
         now - snapshot_start <
           (u_int64)(snapshot_config & LB_TIMEOUT_MASK) * 1000000ULL;
}

static void LB_Begin(void)
{ u_int config = LB_Config();
  gbd_local_state = LB_DISABLED;
  if (tp_level)					// a transaction reads live blocks
  { LB_Clear();
    return;
  }
  if (!partab.gbd_local || !(config & LB_TIMEOUT_MASK))
  { LB_Clear();
    return;
  }
  if (config != snapshot_config) LB_Clear();
  snapshot_config = config;
  gbd_local_state = partab.gbd_nlocal ? LB_ENABLED : LB_FILL;
}

// Retry at most once; a cache miss is not a database error.  The normal
// traversal owns real locks, including on the private-cache path.
#define LB_WRAP(fn) \
{ short s; \
  LB_Begin(); \
  s = fn; \
  if (gbd_local_state == LB_ENABLED && s == LB_FAILED) \
  { LB_Clear(); \
    snapshot_config = LB_Config(); \
    gbd_local_state = (snapshot_config & LB_TIMEOUT_MASK) ? LB_FILL : LB_DISABLED; \
    s = fn; \
  } \
  if ((s < 0 && s != -ERRM7) || LB_Config() != snapshot_config) LB_Clear(); \
  gbd_local_state = LB_DISABLED; \
  return s; \
}

short LDB_Get(mvar *var, u_char *buf)
LB_WRAP(DB_Get(var,buf))

short LDB_GetEx(mvar *var, u_char *buf, int wrlock, int old_stat)
{ if (wrlock)
  { LB_Clear();
    return DB_GetEx(var,buf,wrlock,old_stat);
  }
  return LDB_Get(var,buf);
}

short LDB_Data(mvar *var, u_char *buf)
LB_WRAP(DB_Data(var,buf))

short LDB_DataEx(mvar *var, u_char *buf, cstring *dat)
LB_WRAP(DB_DataEx(var,buf,dat))

short LDB_Order(mvar *var, u_char *buf, int dir)
LB_WRAP(DB_Order(var,buf,dir))

short LDB_OrderEx(mvar *var, u_char *buf, int dir, cstring *dat)
LB_WRAP(DB_OrderEx(var,buf,dir,dat))

short LDB_Query(mvar *var, u_char *buf, int dir, int docvt)
LB_WRAP(DB_Query(var,buf,dir,docvt))

short LDB_QueryEx(mvar *var, u_char *buf, int dir, int docvt, cstring *dat)
LB_WRAP(DB_QueryEx(var,buf,dir,docvt,dat))

