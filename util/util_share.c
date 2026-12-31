// File: mumps/util/util_share.c
//
// module MUMPS util_share - shared memory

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
#include <string.h>
#include <strings.h>                            // for bzero()
#include <time.h>                               // for localtime()
#include <sys/types.h>                          // for u_char def
#include <errno.h>                              // error stuf
#include <signal.h>                             // for kill()
#include <sched.h>                              // for sched_yield()
#include <sys/ipc.h>                            // shared memory
#include <sys/shm.h>                            // shared memory
#include <sys/sem.h>                            // semaphores
#include <sys/time.h>                           // for gettimeofday()
#include <unistd.h>                             // for usleep()
#include "mumps.h"                              // standard includes
#include "error.h"                              // standard includes
#include "proto.h"                              // standard includes
#include "database.h"                           // for MTIME()
#include "compile.h"
#include "rwlock.h"                             // for SemLock()/SemUnlock()

#ifdef __APPLE__
#include <mach/mach_time.h>
u_int64 monotonic_time(void)
{ return mach_absolute_time();
}
#endif
#ifdef __linux__
#include <time.h>
u_int64 monotonic_time(void)
{ struct timespec time;
  clock_gettime(CLOCK_MONOTONIC, &time);
  return (u_int64)time.tv_sec * 1000000000 + time.tv_nsec;
}
#endif

//****************************************************************************
//**  Function: UTIL_time2horolog - converts time to local         ***
//**  HOROLOG format                                               ***
int UTIL_time2horolog(time_t sec, char *ret_buffer)
{ struct tm     *buf;                           // struct for localtime()
  int day;                                      // number of days
  int ret;                                      // return value

  buf = localtime( &sec );                      // get GMT-localtime
#if !defined __CYGWIN__ && !defined __sun__
  sec = sec + buf->tm_gmtoff;                   // adjust to local
#endif
  day = sec / SECDAY + YRADJ;                   // get number of days
  sec = sec % SECDAY;                           // and number of seconds
  if (sec < 0) { day--; sec += SECDAY; }        // normalize pre-1970 times
  ret = sprintf( ret_buffer, "%d,%d", day, (int) sec); // construct horolog
  return ( ret );				// Size of ret_buffer
}

//****************************************************************************
//**  Function: UTIL_assert - my assert() funcion, if supplied     ***
//**  prints the caller of the function which called ASSERT()      ***
void UTIL_assert(int cond, const char *expr,
               const char *fn, const char *path, int line,
               const char *caller_path, int caller_line)
{
  if (!cond)
  { if (curr_lock)
    { SemOp( SEM_GLOBAL, -curr_lock);
    }
    if (caller_path)
    { fprintf(stderr, "Assertion failed: (%s), function %s at %s:%d, called from %s:%d\r\n", expr, fn, path, line, caller_path, caller_line);
    }
    else
    { fprintf(stderr, "Assertion failed: (%s), function %s at %s:%d\r\n", expr, fn, path, line);
    }
    fflush(stderr);
    *((volatile u_char*) NULL) = 0;
    exit(-1);
  }
}

// Shared-memory ABI signature (not an on-disk format version).
uint32_t UTIL_ShmABI(void)
{ // Reject mixed pointer sizes, structure layouts and semaphore backends.
  const size_t layout[] = { sizeof(void *), sizeof(systab_struct),
    sizeof(jobtab_t), sizeof(vol_def), sizeof(gbd), sizeof(locktab),
    sizeof(rbd), MAX_VOL, MAX_JOB, SEM_MAX,
#ifdef MV1_SHSEM
    1,
#ifdef MV1_CKIT
    2,
#elif defined(MV1_SRWLOCK)
    3,
#else
    4,
#endif
#else
    0,
#endif
  };
  uint32_t hash = 2166136261U;
  size_t i;
  for (i = 0; i < sizeof(layout)/sizeof(layout[0]); i++)
    hash = (hash ^ (uint32_t)layout[i]) * 16777619U;
  return hash;
}

// Attach shared memory, returning zero or an errno value.
int UTIL_Share(const char *dbf)                 // pointer to dbfile name
{ key_t shar_mem_key;                           // memory "key"
  int shar_mem_id;                              // memory id
  int sem_id;					// semaphore id
  int i;
  systab_struct *sad;				// systab address
  shar_mem_key = ftok(dbf, MUMPS_SYSTEM);       // get a unique key
  if (shar_mem_key == -1) return (errno);       // die on error
  shar_mem_id = shmget(shar_mem_key, 0, 0);     // attach to existing share
  if (shar_mem_id == -1) return (errno);        // die on error
  struct shmid_ds info;
  if (shmctl(shar_mem_id, IPC_STAT, &info) < 0) return errno;
  if (info.shm_segsz < sizeof(*sad)) return EINVAL;
  sad = UTIL_MapShare(shar_mem_id);
  if (sad == (void *)-1) return errno;
  if (__atomic_load_n(&sad->shm_magic, __ATOMIC_ACQUIRE) != SHM_MAGIC ||
      sad->shm_abi != UTIL_ShmABI() ||
      sad->vol_offset < sizeof(*sad) ||
      sad->vol_offset > info.shm_segsz ||
      info.shm_segsz - sad->vol_offset < MAX_VOL * sizeof(vol_def) ||
      sad->maxjob < 1 || sad->maxjob > MAX_JOB ||
      (sad->vol_offset - sizeof(*sad)) / sizeof(jobtab_t) < (size_t)sad->maxjob)
  { fprintf(stderr, "Incompatible or uninitialized MUMPS shared memory; restart the environment.\n");
    shmdt(sad);
    return EINVAL;
  }
  sem_id = semget(shar_mem_key, 0, 0);
  if (sem_id < 0 || sem_id != sad->sem_id)
  { i = sem_id < 0 ? errno : EINVAL;
    shmdt(sad);
    return i;
  }
  systab = sad;
  shm_jobs = (jobtab_t *)((char *)sad + sizeof(*sad));
  for (i = 0; i < MAX_VOL; i++)
    shm_vols[i] = (vol_def *)((char *)sad + sad->vol_offset) + i;
  return(0);                                    // return 0 for OK
}

static int curr_sem[SEM_MAX][MAX_VOL + 1];	// 0 - no volnum, VOL1 - VOL16
       int curr_sem_init = 1;

const  char *sem_file;
       int  sem_line;

pid_t mypid = 0;
extern void mv1_log_init();

// Never wait for an upgrade while holding a read lock. The kernel/backend
// must change ownership atomically, or leave the read lock unchanged.
int SemTryUpgrade(void)
{
  ASSERT(curr_lock == READ && !writing && !curr_sem_init);
  ASSERT(curr_sem[SEM_GLOBAL][volnum] == READ);
  ASSERT(LB_ENABLED != gbd_local_state);
  if (READ == WRITE) return 1;
  if (!TryGlobalUpgrade()) return 0;
  curr_sem[SEM_GLOBAL][volnum] = WRITE;
  curr_lock = WRITE;
  return 1;
}

// Backup must not wait for one lock while holding another: a writer may
// need SYS (e.g. replication), and the shared-memory backend has ONE
// physical global lock for all volumes. Acquire the group all-or-nothing.
int SemTryBackupLocks(const int *vols, int n)
{ int j;
#ifndef MV1_SHSEM
  struct sembuf ops[MAX_VOL + 2];
  ops[0] = (struct sembuf){SEM_SYS, WRITE, SEM_UNDO | IPC_NOWAIT};
  ops[1] = (struct sembuf){SEM_WD, WRITE, SEM_UNDO | IPC_NOWAIT};
#endif
  ASSERT(!curr_sem_init && curr_sem[SEM_SYS][volnum] == 0 &&
         curr_sem[SEM_WD][volnum] == 0);
  for (j = 0; j < n; j++)
  { ASSERT(curr_locks[vols[j]+1] == 0);
    ASSERT(curr_sem[SEM_GLOBAL][vols[j]+1] == 0);
#ifndef MV1_SHSEM
    ops[j+2] = (struct sembuf){SEM_GLOBAL + vols[j], WRITE, SEM_UNDO | IPC_NOWAIT};
#endif
  }
#ifdef MV1_SHSEM
  if (!LatchTryLock(&systab->shsem[SEM_SYS])) return 0;
  if (!LatchTryLock(&systab->shsem[SEM_WD]))
  { LatchUnlock(&systab->shsem[SEM_SYS]); return 0; }
  if (!TryLockWriter(&systab->glorw[0]))
  { LatchUnlock(&systab->shsem[SEM_WD]);
    LatchUnlock(&systab->shsem[SEM_SYS]); return 0; }
#else
  if (semop(systab->sem_id, ops, n+2) < 0) return 0;
#endif
  LB_Clear();
  curr_sem[SEM_SYS][volnum] = WRITE;
  curr_sem[SEM_WD][volnum] = WRITE;
  for (j = 0; j < n; j++)
  { curr_locks[vols[j]+1] = WRITE;
    curr_sem[SEM_GLOBAL][vols[j]+1] = WRITE;
  }
  return 1;
}

// Release only the physical lock once on the shared-lock backend.
void SemReleaseBackupVolumes(const int *vols, int n)
{ int j, saved = volnum;
  for (j = n-1; j >= 0; j--)
  { volnum = vols[j]+1;
#ifdef MV1_SHSEM
    if (j)
    { ASSERT(curr_lock == WRITE && curr_sem[SEM_GLOBAL][volnum] == WRITE);
      curr_lock = curr_sem[SEM_GLOBAL][volnum] = 0;
      continue;
    }
#endif
    SemOp(SEM_GLOBAL, -WRITE);
  }
  volnum = saved;
}

short SemOpEx(int sem_num, int numb,
              const char *file, int line)       // Add/Remove semaphore
{ short s;                                      // for returns
  int i;                                        // for try loop
  char msg[128];

  ASSERT((volnum > -1) && (volnum < MAX_VOL+1));// valid volume
  if (volnum)
  { ASSERT(NULL != SHM_GET(shm_vols[volnum-1]->vollab_ref));   // volume mounted
  }
  // fprintf(stderr,"%s:%d @%d=%d/%d curr=%d\r\n",file,line,volnum,sem_num,numb,curr_sem[sem_num][volnum]);

  sem_file = file;
  sem_line = line;
  if (mypid == 0)
  { mypid = getpid();
    mv1_log_init();
  }
  // fprintf(stderr,"%5d %20lld %08X %d %3d %s:%d\r\n",
  //                 mypid, monotonic_time(),
  //                 systab->shsem[SEM_GLOBAL], sem_num, numb,
  //                 file, line); fflush(stderr);

  if (curr_sem_init)
  { for (i = 0; i < SEM_MAX; i++)
    { bzero(curr_sem[i], sizeof(curr_sem[i]));
    }
    curr_sem_init = 0;
  }
  if (numb == 0)				// check for junk
  { return 0;					// just return
  }
  if ((SEM_GLOBAL == sem_num) &&
      (curr_lock != curr_sem[sem_num][volnum]))
  { sprintf(msg,"SemOp(): curr_lock unsynchronized curr_lock=%d curr_sem=%d @ %s:%d",
                 curr_lock, curr_sem[sem_num][volnum], file, line);
    mv1_panic(msg);
  }
  if ((SEM_GLOBAL == sem_num) &&                // global lock ?
      (abs(curr_lock) >= systab->maxjob) &&     //   AND already have WRITE lock
      (numb < 0))                               //   AND acquire
  { sprintf(msg,"SemOp(): have WRITE lock, sem_num=%d numb=%d curr_lock=%d @ %s:%d",
                 sem_num, numb, curr_lock, file, line);
    mv1_panic(msg);
  }
  curr_sem[sem_num][volnum] += numb;            // keep track changes
  if (abs(curr_sem[sem_num][volnum]) > systab->maxjob)
  { sprintf(msg, "SemOp(): overload sem_num=%d numb=%d curr_sem[%d]=%d @ %s:%d",
                  sem_num, numb, volnum, curr_sem[sem_num][volnum], 
                  file, line);
    mv1_panic(msg);
  }
  
  // Ordinary exclusive operations can change blocks, including VIEW,
  // metadata and writes through the API. Do not retain our old snapshot.
  if (sem_num == SEM_GLOBAL && numb == WRITE &&
      gbd_local_state == LB_DISABLED)
    LB_Clear();
#ifdef MV1_TXCHECK
  if (sem_num == SEM_GLOBAL && numb == WRITE) TXC_Reset();
#endif

  for (i = 0; i < 5; i++)                       // try this many times
  { if (0 == i)                                 // first iteration ?
    { if ((SEM_GLOBAL == sem_num) &&            // GLOBAL lock ?
          writing &&                            //   writing ?
          (0 < numb))                           //   unlock ?
        DB_WillUnlock();                        //     call back
    }
    s = (numb < 0) ? SemLock(sem_num, numb) : SemUnlock(sem_num, numb);
    if ((s == 0) && (SEM_GLOBAL == sem_num) && (WRITE == numb) &&
        partab.jobtab && systab->tpgate &&      // somebody commits a
        (systab->tpgate != (u_int) mypid))      //   transaction: wait for it
    { u_int g = systab->tpgate;                 //   (db_tp.c); a dead
      SemUnlock(sem_num, -numb);                //   owner is dropped
      if (partab.jobtab->trap)
      { curr_sem[sem_num][volnum] -= numb;
        return -(ERRZ51+ERRMLAST);
      }
      if ((kill((pid_t) g, 0) == -1) && (errno == ESRCH))
        __sync_bool_compare_and_swap(&systab->tpgate, g, 0);
      else
        usleep(2000);
      i = -1;                                   // and try again
      continue;
    }
    if (s == 0)					// if that worked
    { if (SEM_GLOBAL == sem_num)                // adjust curr_lock
        curr_lock += numb;
      return 0;					// exit success
    }
    if (numb < 1)                               // if it was an add
    { if (partab.jobtab == NULL)		// from a daemon
	mv1_panic("SemOp() error in write daemon");// yes - die
      if (partab.jobtab->trap)                  // and we got a <Ctrl><C>
      { curr_sem[sem_num][volnum] -= numb;      // adjust tracking info
        return -(ERRZ51+ERRMLAST);              // return an error
      }
    }
  }
  curr_sem[sem_num][volnum] -= numb;
  if (systab->start_user == -1)			// If shutting down
  { exit (0);					// just quit
  }
  mv1_panic("SemOp() failed");                  // die...
  return 0;                                     // shouldn't get here
}

u_int semslot(int pass)
{
  u_int slot;
  db_stat *stats;

  slot  = (u_int) MTIME(0);
  if (partab.jobtab)
    slot += partab.jobtab->pid + partab.jobtab->commands +
            partab.jobtab->grefs;
  stats = &shm_vols[0]->stats;
  slot += stats->dbget + stats->dbset + stats->dbkil + 
          stats->dbdat + stats->dbord + stats->dbqry;
  return slot ^ (u_int) pass;
}

// Optional per-process hint; a collision is not fatal and the kernel can
// choose any available address. Accept the older spelling as well.
void *UTIL_MapShare(int id)
{ const char *var = getenv("MV2_SHMAT");
  void *hint = NULL, *mapped;
  if (!var) var = getenv("MV1_SHMAT");
  if (var && sscanf(var, "%p", &hint) == 1 && hint)
  { mapped = shmat(id, hint, 0);
    if (mapped != (void *)-1) return mapped;
  }
  return shmat(id, NULL, 0);
}

/* vim:set ts=8 sw=8 et: */
