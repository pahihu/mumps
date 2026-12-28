#include <stdio.h>
#include <stdlib.h>
#include <strings.h>
#include <unistd.h>
#include <errno.h>
#include <sched.h>
#include <sys/types.h>
#include <sys/time.h>

#include "mumps.h"
#include "proto.h"

extern void mv1_panic(char*);

#if defined(MV1_SHSEM) && !defined(MV1_CKIT)

#ifdef USE_LIBATOMIC_OPS
#define inter_add(ptr,incr) AO_fetch_and_add_acquire_read(ptr,incr)
#else

AO_t inter_add(volatile AO_t *ptr, AO_t incr)
{
  AO_t oldval, newval;
  do
  { oldval = *ptr;
    newval = oldval + incr;
  } while(!__sync_bool_compare_and_swap(ptr, oldval, newval));
  return newval;
}

#endif


/* --- LATCH --- */

#define USE_EXPBACK             1

#define LOCK_TRIES_PER_SEC      (4 * 1000)
#define LOCK_TRIES              (50 * LOCK_TRIES_PER_SEC)
#define LOCK_SLEEP              1
#ifdef USE_EXPBACK
#define LOCK_SPINS              8
#else
#define LOCK_SPINS              1024
#endif

#ifndef USE_LIBATOMIC_OPS
#define LATCH_FREE 0
#endif


void MV1LatchInit(MV1LATCH_T *latch)
{
#ifdef USE_LIBATOMIC_OPS
  *latch = AO_TS_INITIALIZER;
#else
  MV1LatchUnlock(latch);
#endif
}


int MV1LatchTryLock(MV1LATCH_T *latch)
{
#ifdef USE_LIBATOMIC_OPS
  AO_TS_t ret;
  ret = AO_test_and_set_acquire_read(latch);
  return AO_TS_CLEAR == ret;
#else
  AO_t expected = LATCH_FREE;

  // Acquire on success; a failed try need not write the busy cache line.
  return __atomic_compare_exchange_n(latch, &expected, LATCH_FREE + 1,
                                     0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED);
#endif
}


void MV1LatchUnlock(MV1LATCH_T *latch)
{
#ifdef USE_LIBATOMIC_OPS
  AO_CLEAR(latch);
#else
  __atomic_store_n(latch, LATCH_FREE, __ATOMIC_RELEASE);
#endif
}

void MicroSleep(u_long useconds)
{
  struct timeval tout;

  tout.tv_sec = 0;
  tout.tv_usec = useconds;
  select(0, NULL, NULL, NULL, &tout);
}

int MV1LatchLock(MV1LATCH_T *latch)
{ int i, j;
  u_int slot;

  for (i = 0; i < LOCK_TRIES; i++)
  { for (j = 0; j < LOCK_SPINS; j++)
    { if (MV1LatchTryLock(latch))
        return 0;
#ifdef USE_EXPBACK
      slot = random() & ((1 << j) - 1);
      MicroSleep(slot);
#endif
    }
#ifdef USE_EXPBACK
    if (0 == (i & 3))
      sched_yield();
#else
    if (i & 3)
      sched_yield();
    else
      MicroSleep(1000 * LOCK_SLEEP);
#endif
  }
  // fprintf(stderr, "lock_latch: timeout\n");
  errno = ETIMEDOUT;
  return -1;
}


/* --- SEM --- */

void MV1SemInit(MV1SEM_T *sem)
{
  bzero(sem, sizeof(MV1SEM_T));
  MV1LatchInit(&sem->g_latch);
}


void MV1SemWait(MV1SEM_T *sem)
{ int i, j, s, done;
  u_int slot;
  
  for (i = 0; i < LOCK_TRIES; i++)
  { for (j = 0; j < LOCK_SPINS; j++)
    { done = 0;
      s = MV1LatchLock(&sem->g_latch);
      if (s < 0)
      { mv1_panic("SemWait(): failed [g_latch]");
      }
      if (sem->ntok)
      { sem->ntok--;
        done = 1;
      }
      MV1LatchUnlock(&sem->g_latch);
      if (done)
        return;
#ifdef USE_EXPBACK
      slot = random() & ((1 << j) - 1);
      MicroSleep(slot);
#endif
    }
#ifdef USE_EXPBACK
    if (0 == (i & 3))
      sched_yield();
#else
    if (i & 3)
      sched_yield();
    else
      MicroSleep(1000 * LOCK_SLEEP);
#endif
  }
  // fprintf(stderr, "SemWait(): timeout\n");
  // fflush(stderr);
  mv1_panic("SemWait(): failed");
}


void MV1SemSignal(MV1SEM_T *sem, int numb)
{ int s;

  s = MV1LatchLock(&sem->g_latch);
  if (s < 0)
  { mv1_panic("SemSignal(): failed [g_latch]");
  }
  sem->ntok += numb;
  MV1LatchUnlock(&sem->g_latch);
}


/* --- RWLOCK --- */

int MV1RWLockInit(MV1RWLOCK_T *lok, int maxjob)
{
  bzero(lok, sizeof(MV1RWLOCK_T));

  MV1LatchInit(&lok->g_latch);

  MV1LatchInit(&lok->wr_latch);
  MV1LatchLock(&lok->wr_latch);

  MV1SemInit(&lok->rd_sem);

  return 0;
}


void MV1LockWriter(MV1RWLOCK_T *lok)
{ int dowait, s;
  char msg[128];

  dowait = 0;
  s = MV1LatchLock(&lok->g_latch);
  if (s < 0)
  { mv1_panic("LockWriter(): failed [g_latch]");
  }
  if (lok->readers || lok->writers)
  { dowait = 1;
  }
  lok->writers++;
  MV1LatchUnlock(&lok->g_latch);

  if (dowait)
  { // fprintf(stderr, "LockWriter(): %d waiting...\n", getpid());
    // fflush(stderr);
    s = MV1LatchLock(&lok->wr_latch);
    if (s < 0)
    { sprintf(msg,"LockWriter(): failed [wr_latch] %d,%d,%d",
                    lok->readers,lok->wait_to_read,lok->writers);
      mv1_panic(msg);
    }
  }
}


static inline int ProbeWriterHeld(MV1RWLOCK_T *lok)
{ int ok = !lok->readers && !lok->writers;

  if (ok) lok->writers++;
  MV1LatchUnlock(&lok->g_latch);
  return ok;
}

int MV1TryLockWriter(MV1RWLOCK_T *lok)
{
  // Backup may hold SYS and WD. Never wait for the internal latch here.
  if (!MV1LatchTryLock(&lok->g_latch)) return 0;
  return ProbeWriterHeld(lok);
}

// Ordinary global-lock spinning may wait/back off for the short internal
// latch, but does not register as a waiting writer until the spin budget
// expires. This is the original high-contention acquisition policy.
int MV1ProbeLockWriter(MV1RWLOCK_T *lok)
{
  if (MV1LatchLock(&lok->g_latch) < 0)
  { mv1_panic("ProbeLockWriter(): failed [g_latch]");
    return 0;
  }
  return ProbeWriterHeld(lok);
}

int MV1TryUpgradeReader(MV1RWLOCK_T *lok)
{ int ok;
  if (!MV1LatchTryLock(&lok->g_latch)) return 0;
  ok = (lok->readers == 1 && lok->writers == 0);
  if (ok)
  { lok->readers = 0;
    lok->writers = 1;
  }
  MV1LatchUnlock(&lok->g_latch);
  return ok;
}

void MV1UnlockWriter(MV1RWLOCK_T *lok)
{ int s;

  s = MV1LatchLock(&lok->g_latch);
  if (s < 0)
  { mv1_panic("UnlockWriter(): failed [g_latch]");
  }
  ASSERT(0 == lok->readers);
  lok->writers--;
  ASSERT(0 <= lok->writers);
  if (lok->wait_to_read)
  { lok->readers = lok->wait_to_read;
    lok->wait_to_read = 0;
    MV1SemSignal(&lok->rd_sem, lok->readers);
  }
  else if (lok->writers)
    MV1LatchUnlock(&lok->wr_latch);
  MV1LatchUnlock(&lok->g_latch);
}


void MV1UnlockWriterToReader(MV1RWLOCK_T *lok)
{ int s;
  AO_t wait_to_read;

  s = MV1LatchLock(&lok->g_latch);
  if (s < 0)
  { mv1_panic("UnlockWriterToReader(): failed [g_latch]");
  }
  ASSERT(0 == lok->readers);
  lok->writers--;
  wait_to_read = lok->wait_to_read;
  lok->readers = 1 + lok->wait_to_read;
  lok->wait_to_read = 0;
  MV1SemSignal(&lok->rd_sem, wait_to_read);
  MV1LatchUnlock(&lok->g_latch);
}


void MV1LockReader(MV1RWLOCK_T *lok)
{ int dowait;
  int i, s;

  dowait = 0;
  s = MV1LatchLock(&lok->g_latch);
  if (s < 0)
  { mv1_panic("LockReader(): failed [g_latch]");
  }
  if (lok->writers)
  { dowait = 1;
    lok->wait_to_read++;
  }
  else
    lok->readers++;
  MV1LatchUnlock(&lok->g_latch);

  if (dowait)
  { // fprintf(stderr, "LockReader(): %d waiting...\n", getpid());
    // fflush(stderr);
    MV1SemWait(&lok->rd_sem);
  }
}


static inline int ProbeReaderHeld(MV1RWLOCK_T *lok)
{ int ok = !lok->writers;

  if (ok) lok->readers++;
  MV1LatchUnlock(&lok->g_latch);
  return ok;
}

int MV1TryLockReader(MV1RWLOCK_T *lok)
{
  if (!MV1LatchTryLock(&lok->g_latch)) return 0;
  return ProbeReaderHeld(lok);
}

int MV1ProbeLockReader(MV1RWLOCK_T *lok)
{
  if (MV1LatchLock(&lok->g_latch) < 0)
  { mv1_panic("ProbeLockReader(): failed [g_latch]");
    return 0;
  }
  return ProbeReaderHeld(lok);
}

void MV1UnlockReader(MV1RWLOCK_T *lok)
{ int s;

  s = MV1LatchLock(&lok->g_latch);
  if (s < 0)
  { mv1_panic("UnlockReader(): failed [g_latch]");
  }
  ASSERT(0 != lok->readers);
  lok->readers--;
  ASSERT(0 <= lok->readers);
  if ((0 == lok->readers) && (0 < lok->writers))
    MV1LatchUnlock(&lok->wr_latch);
  MV1LatchUnlock(&lok->g_latch);
}


// --- Slim R/W lock -------------------------

#define CAS(x,y,z)	__sync_bool_compare_and_swap(x,y,z)

#define SRWLOCK_EXCLUSIVE	((AO_t) -1L)

void SRWInit(SRWLOCK_T *lok)
{ 
  *lok = SRWLOCK_INIT;
}

void SRWLockExclusive(SRWLOCK_T *lok)
{ u_int count;

  count = 0;
  while (!CAS(lok, 0L, SRWLOCK_EXCLUSIVE))
  { if (0 == (++count & 3))
      sched_yield();
  }
}

void SRWUnlockExclusive(SRWLOCK_T *lok)
{ u_int count;

  count = 0;
  while (!CAS(lok, SRWLOCK_EXCLUSIVE, 0L))
  { if (0 == (++count & 3))
      sched_yield();
  }
}

int SRWTryLockExclusive(SRWLOCK_T *lok)
{
  return CAS(lok, 0L, SRWLOCK_EXCLUSIVE);
}

int SRWTryUpgradeShared(SRWLOCK_T *lok)
{
  return CAS(lok, 1L, SRWLOCK_EXCLUSIVE);
}

void SRWDowngradeExclusive(SRWLOCK_T *lok)
{ u_int count;

  count = 0;
  while (!CAS(lok, SRWLOCK_EXCLUSIVE, 1L))
  { if (0 == (++count & 3))
      sched_yield();
  }
}

void SRWUnlockShared(SRWLOCK_T *lok)
{ AO_t oldval, newval;
  u_int count;

  count = 0;
  do
  { if (0 == (++count & 3))
      sched_yield();
    MEM_BARRIER;
    oldval = *lok;
    newval = oldval - 1;
  } while (!CAS(lok, oldval, newval));
}

void SRWLockShared(SRWLOCK_T *lok)
{ AO_t oldval, newval;
  u_int count;

  count = 0;
  do
  { do
    { if (0 == (++count & 3))
        sched_yield();
      MEM_BARRIER;
      oldval = *lok;
    } while (SRWLOCK_EXCLUSIVE == oldval);
    newval = oldval + 1;
  } while (!CAS(lok, oldval, newval));
}

int SRWTryLockShared(SRWLOCK_T *lok)
{ AO_t oldval;

  oldval = __atomic_load_n(lok, __ATOMIC_RELAXED);
  if (SRWLOCK_EXCLUSIVE == oldval) return 0;
  return CAS(lok, oldval, oldval + 1);
}

#undef CAS

#endif
