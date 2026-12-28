// Non-recursive read-write lock
// Based on code from Jeff Preshing
// https://github.com/preshing/cpp11-on-multicore
//
#include <stdlib.h>
#include <stdio.h>
#include <assert.h>
#include <errno.h>
#include <math.h>
#include <sys/sem.h>
#include <sys/time.h>
#include <sys/types.h>
#include <unistd.h>

#include "mumps.h"
#include "database.h"
#include "proto.h"

static u_int          semop_time;

extern const char *sem_file;
extern       int   sem_line;
extern     pid_t   mypid;
       const char *rtn;

#ifdef USE_LIBATOMIC_OPS
#define ATOMIC_SYNC     AO_nop_full()
#else
#define ATOMIC_SYNC     __sync_synchronize()
#endif

static
int Semop(int semid, struct sembuf *sops, size_t nsops)
{
  int s;
#ifdef MV1_PROFILE
  struct timeval st, et;

  gettimeofday(&st, NULL);
#endif
  s = semop(semid, sops, nsops);           // doit
#ifdef MV1_PROFILE
  gettimeofday(&et, NULL);
  semop_time = 1000000 * (et.tv_sec  - st.tv_sec) +
                         (et.tv_usec - st.tv_usec);
#endif
  return s;
}


#define MAX_NTRCBUF     1024

typedef struct TRCITEM
{ u_int64  stamp;
  uint32_t status;
  int      numb;
  const char *file;
  int      line;
} trcitem_t;

trcitem_t trcbuf[MAX_NTRCBUF];
int ntrcbuf = 0;

static
void mv1_log(uint32_t old_status, int numb)
{
  trcbuf[ntrcbuf].stamp  = monotonic_time();
  trcbuf[ntrcbuf].status = old_status;
  trcbuf[ntrcbuf].numb   = numb;
  trcbuf[ntrcbuf].file   = sem_file;
  trcbuf[ntrcbuf].line   = sem_line;
  ntrcbuf++; ntrcbuf &= (MAX_NTRCBUF - 1);
}

void mv1_log_init(void)
{ int i;

  for (i = 0; i < MAX_NTRCBUF; i++)
    trcbuf[i].stamp = 0;
  ntrcbuf = 0;
}

void mv1_log_flush(void)
{ int i;

  for (i = 0; i < MAX_NTRCBUF; i++)
  { trcitem_t *t = &trcbuf[i];
    if (0 == t->stamp) continue;
    fprintf(stderr,"%5d %16lld %08X %3d   %s:%d\r\n",
                  mypid, t->stamp,
                  t->status, t->numb, t->file, t->line);
  }
}


// Checking and profiling versions of semaphore operations
// Source: pahihu@gmail.com

static struct timeval sem_start[SEM_MAX];

#ifdef MV1_SHSEM

// The CPU-scaled spin/yield policy is the default for shared semaphores.
// Build with -DMV1_DEVSYS=0 to retain the former fixed spin/sleep policy.
#ifndef MV1_DEVSYS
#define MV1_DEVSYS 1
#endif

#define SPINSLEEP 100

#if MV1_DEVSYS
#define SPINNUM   systab->numcpu2
#define SPINTRY   (16*1024)
#else
#define SPINNUM   4
#define SPINTRY   (256*1024)
#endif

// The native lock's ordinary spin probes back off while waiting for the
// internal latch. Do not use these for a genuinely nonblocking lock group.
#if !defined(MV1_CKIT) && !defined(MV1_SRWLOCK)
#define SpinTryWriter(lok) MV1ProbeLockWriter(lok)
#define SpinTryReader(lok) MV1ProbeLockReader(lok)
#else
#define SpinTryWriter(lok) TryLockWriter(lok)
#define SpinTryReader(lok) TryLockReader(lok)
#endif

static
void SpinLockWriter(RWLOCK_T *lok)
{
  int i, j;

#if !defined(MV1_CKIT) && !defined(MV1_SRWLOCK)
  // In single-job mode a daemon's READ is also WRITE. Register a
  // contending writer immediately, rather than repeatedly losing to the
  // foreground job during spin/sleep rounds. The native lock then hands
  // ownership to a queued writer before permitting a fresh acquisition.
  if (systab->maxjob == 1)
  { LockWriter(lok);
    return;
  }
#endif
  for (i = 0; i < SPINNUM; i++)
  { for (j = 0; j < SPINTRY; j++)
    { if (SpinTryWriter(lok))
        return;
#if MV1_DEVSYS
      if (0 == (i & 3))
        SchedYield();
#endif
    }
#if !MV1_DEVSYS
    MSleep(SPINSLEEP);
#endif
  }
  LockWriter(lok);
}

static
void SpinLockReader(RWLOCK_T *lok)
{
  int i, j;

  for (i = 0; i < SPINNUM; i++)
  { for (j = 0; j < SPINTRY; j++)
    { if (SpinTryReader(lok))
        return;
#if MV1_DEVSYS
      if (0 == (i & 3))
        SchedYield();
#endif
    }
#if !MV1_DEVSYS
    MSleep(SPINSLEEP);
#endif
  }
  LockReader(lok);
}
#endif

#define NUMTRY  (16*1024)

short TrySemLock(int sem_num, int numb)
{
  short s;
  int i, j;
  int numcpu2;
#ifndef MV1_SHSEM
  struct sembuf buf={0, 0, SEM_UNDO|IPC_NOWAIT};// for semop()
#endif
#ifdef MV1_PROFILE
  struct timeval st, et;

  gettimeofday(&st, NULL);
#endif

  numcpu2 = systab->numcpu2;
  s = 0;
#ifdef MV1_SHSEM
  if (SEM_GLOBAL == sem_num)
  { if (numb == WRITE)
    { SpinLockWriter(&systab->glorw[0]);
    }
    else if (numb == READ)
    { SpinLockReader(&systab->glorw[0]);
    }
    else
    { char msg[64];
      sprintf(msg, "TrySemLock(): numb=%d", numb);
      mv1_panic(msg);
    }
  }
  else {
#ifdef MV1_CKIT
    LatchLock(&systab->shsem[sem_num]); // CK has a void blocking operation
#else
    // Do not report ownership if the shared latch timed out.
    s = LatchLock(&systab->shsem[sem_num]);
#endif
  }
#else
  if (SEM_GLOBAL == sem_num)                    // adjust sem_num
  { sem_num += volnum - 1;                      //   take volume into account
  }
  buf.sem_num = (u_short) sem_num;              // get the one we want
  buf.sem_op = (short) numb;                    // and the number of them
  for (i = 0; i < numcpu2; i++)
  { for (j = 0; j < NUMTRY; j++)
    { s = Semop(systab->sem_id, &buf, 1);       // doit
      if (0 == s)
        return 0;
      if (0 == (i & 3))
        SchedYield();
    }
  }
#endif

#ifdef MV1_PROFILE
  gettimeofday(&et, NULL);
  semop_time = 1000000 * (et.tv_sec  - st.tv_sec) +
                         (et.tv_usec - st.tv_usec);
#endif
  return s;
}

int TryGlobalUpgrade(void)
{
#ifdef MV1_SHSEM
# ifdef MV1_CKIT
  // No atomic upgrade primitive in the CK backend: restart instead.
  return 0;
# else
  return TryUpgradeReader(&systab->glorw[0]);
# endif
#else
  struct sembuf buf = { (u_short)(SEM_GLOBAL + volnum - 1),
                        (short)(WRITE - READ), SEM_UNDO | IPC_NOWAIT };
  return Semop(systab->sem_id, &buf, 1) == 0;
#endif
}

short SemLock(int sem_num, int numb)
{
  short s;
  u_int semop_time_sav;
#ifndef MV1_SHSEM
  struct sembuf buf={0, 0, SEM_UNDO};           // for semop()
#endif
#ifdef MV1_PROFILE
  int stx;                                      // semtab[] index
#endif

#ifdef MV1_PROFILE
  stx = sem_num;                                // calc. semtab[] index
  if (SEM_GLOBAL == sem_num) stx += volnum - 1;
  stx <<= 1;
  if (-1 == numb)       // READ lock
    stx++;
#endif

  semop_time = 0;
  s = TrySemLock(sem_num, numb);
  semop_time_sav = semop_time; 
#ifndef MV1_SHSEM
  if (s != 0)
  { if (SEM_GLOBAL == sem_num)                  // adjust sem_num
    { sem_num += volnum - 1;                    //   take volume into account
    }
    buf.sem_num = (u_short) sem_num;            // get the one we want
    buf.sem_op = (short) numb;                  // and the number of them
    s = Semop(systab->sem_id, &buf, 1);         // doit
  }
#endif

#ifdef MV1_PROFILE
  if (s == 0)
  { semtab[stx].semop_time += semop_time_sav;
    gettimeofday(&sem_start[sem_num], NULL);
  }
#endif
  return s;
}
 
short SemUnlock(int sem_num, int numb)
{
  short s;
#ifndef MV1_SHSEM
  struct sembuf buf={0, 0, SEM_UNDO};           // for semop()
#endif
#ifdef MV1_PROFILE
  int stx;                                      // semtab[] index
  struct timeval tv;
  u_int curr_held_time;
#endif

#ifdef MV1_PROFILE
  stx = sem_num;                                // calc. semtab[] index
  if (SEM_GLOBAL == sem_num) stx += volnum - 1;
  stx <<= 1;
  if (-1 == numb)                               // READ lock
    stx++;
#endif

  s = 0;
#ifdef MV1_SHSEM
  if (SEM_GLOBAL == sem_num)
  { if (numb == -WRITE)
      UnlockWriter(&systab->glorw[0]);
    else if (numb == WR_TO_R)
      UnlockWriterToReader(&systab->glorw[0]);
    else if (numb == -READ)
      UnlockReader(&systab->glorw[0]);
    else
    { char msg[64];
      sprintf(msg, "SemUnLock(): numb=%d", numb);
      mv1_panic(msg);
    }
  }
  else {
    LatchUnlock(&systab->shsem[sem_num]);
  }
#else
  if (SEM_GLOBAL == sem_num)                    // adjust sem_num
  { sem_num += volnum - 1;                      //   take volume into account
  }
  buf.sem_num = (u_short) sem_num;              // get the one we want
  buf.sem_op = (short) numb;                    // and the number of them
  s = Semop(systab->sem_id, &buf, 1);
#endif

#ifdef MV1_PROFILE
  gettimeofday(&tv, NULL);
  curr_held_time = 1000000 * (tv.tv_sec  - sem_start[sem_num].tv_sec) +
                             (tv.tv_usec - sem_start[sem_num].tv_usec);
  semtab[stx].held_time += curr_held_time;
  sem_start[sem_num] = tv;
  semtab[stx].semop_time += semop_time;
  semtab[stx].held_count++;
#endif

  return s;
}

// vim:ts=8:sw=8:et
