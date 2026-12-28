/* Exercise actual lock bookkeeping and cache-miss conversion. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/mman.h>
#include <sys/sem.h>
#include <sys/wait.h>
#include "mumps.h"
#include "database.h"
#include "proto.h"

#define NBUF (MAXTREEDEPTH + 4)
static vol_def vol;
static label_block label;
static gbd buffers[NBUF];
static unsigned char pages[NBUF][4096] __attribute__((aligned(8)));
static jobtab_t job;
static u_int last_used;
static unsigned char map = 15;

#ifndef MV1_SHSEM
static int test_sem = -1;
static void remove_sem(void)
{
    if (test_sem >= 0) semctl(test_sem, 0, IPC_RMID);
}
#endif

int main(void)
{
    int ready[2], release[2], status, i;
    const int backup_vols[] = {0, 1};
    char token = 'x';
    pid_t child;
    FILE *disk = tmpfile();
    unsigned char page[4096] = {0};

    alarm(30); /* a blocking upgrade would deadlock this test */
    assert(disk);
    assert(DB_WriteFull(fileno(disk), page, sizeof(page)) == sizeof(page));
    page[0] = 65;
    assert(DB_WriteFull(fileno(disk), page, sizeof(page)) == sizeof(page));
    /* Block 3 is allocated in the bitmap but truncated on disk. */
    systab = mmap(NULL, sizeof(*systab), PROT_READ | PROT_WRITE,
                  MAP_SHARED | MAP_ANON, -1, 0);
    assert(systab != MAP_FAILED);
    systab->maxjob = 8;
    systab->numcpu2 = 1;
    systab->Mtime = 100;
    shm_jobs = &job;
    partab.jobtab = &job;
    shm_vols[0] = &vol;
    shm_vols[1] = &vol;
    SHM_SET(vol.vollab_ref, &label);
    SHM_SET(vol.map_ref, &map);
    SHM_SET(vol.last_blk_used_ref, &last_used);
    SHM_SET(vol.gbd_head_ref, buffers);
    vol.num_gbd = NBUF;
    label.block_size = sizeof(page);
    label.max_block = 7;
    volnum = 1;
    partab.vol_fds[0] = fileno(disk);
#ifdef MV1_SHSEM
    RWLockInit(&systab->glorw[0], systab->maxjob);
    LatchInit(&systab->shsem[SEM_SYS]);
    LatchInit(&systab->shsem[SEM_WD]);
#else
    test_sem = semget(IPC_PRIVATE, SEM_MAX, IPC_CREAT | 0600);
    assert(test_sem >= 0);
    atexit(remove_sem);
    systab->sem_id = test_sem;
    assert(semctl(test_sem, SEM_GLOBAL, SETVAL, systab->maxjob) == 0);
    assert(semctl(test_sem, SEM_GLOBAL + 1, SETVAL, systab->maxjob) == 0);
    assert(semctl(test_sem, SEM_SYS, SETVAL, systab->maxjob) == 0);
    assert(semctl(test_sem, SEM_WD, SETVAL, systab->maxjob) == 0);
#endif
#if defined(MV1_SHSEM) && !defined(MV1_CKIT) && !defined(MV1_SRWLOCK)
    /* Backup holds SYS and WD while trying the global lock. A busy
       internal latch must mean "try again", not wait for that latch. */
    assert(SemOp(SEM_GLOBAL, WRITE) == 0);
    assert(SemOp(SEM_GLOBAL, -WRITE) == 0);
    assert(MV1LatchTryLock(&systab->glorw[0].g_latch));
    alarm(2);
    assert(!TryLockReader(&systab->glorw[0]));
    assert(!TryLockWriter(&systab->glorw[0]));
    assert(!SemTryBackupLocks(backup_vols, 2));
    alarm(30);
    assert(!curr_locks[1] && !curr_locks[2]);
    assert(LatchTryLock(&systab->shsem[SEM_SYS]));
    LatchUnlock(&systab->shsem[SEM_SYS]);
    assert(LatchTryLock(&systab->shsem[SEM_WD]));
    LatchUnlock(&systab->shsem[SEM_WD]);
    MV1LatchUnlock(&systab->glorw[0].g_latch);
    puts("BUSY INTERNAL LATCH NONBLOCKING BACKUP ROLLBACK PASS");

    /* Ordinary spin probes use latch backoff but never queue for the
       logical RW lock. Only the eventual blocking acquire may do that. */
    {
        RWLOCK_T *lock = &systab->glorw[0];
        assert(MV1ProbeLockWriter(lock));
        assert(!MV1ProbeLockWriter(lock) && !MV1ProbeLockReader(lock));
        assert(lock->writers == 1 && !lock->readers && !lock->wait_to_read);
        UnlockWriter(lock);
        assert(MV1ProbeLockReader(lock));
        assert(MV1ProbeLockReader(lock));
        assert(!MV1ProbeLockWriter(lock));
        assert(lock->readers == 2 && !lock->writers && !lock->wait_to_read);
        UnlockReader(lock);
        UnlockReader(lock);
        assert(MV1ProbeLockWriter(lock));
        UnlockWriter(lock);
        puts("ORDINARY SPIN PROBES DO NOT QUEUE PASS");
    }
#endif
#if defined(MV1_SHSEM) && !defined(MV1_CKIT)
    {
        SRWLOCK_T slim;
        SRWInit(&slim);
        SRWLockExclusive(&slim);
        alarm(2);
        assert(!SRWTryLockShared(&slim));
        alarm(30);
        SRWUnlockExclusive(&slim);
        assert(SRWTryLockShared(&slim));
        assert(SRWTryUpgradeShared(&slim));
        SRWDowngradeExclusive(&slim);
        SRWUnlockShared(&slim);
        puts("SLIM TRY READER NONBLOCKING PASS");
    }
#endif
    assert(SemOp(SEM_GLOBAL, WRITE) == 0);
    for (i = 0; i < NBUF; i++)
    {
        SHM_SET(buffers[i].mem_ref, (struct DB_BLOCK *)pages[i]);
        Free_GBD(0, &buffers[i]);
    }
    level = 0;
    assert(Get_block(1) == 0 && curr_lock == WRITE);
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);

    assert(pipe(ready) == 0 && pipe(release) == 0);
    child = fork();
    assert(child >= 0);
    if (!child)
    {
        close(ready[0]); close(release[1]);
    assert(SemTryBackupLocks(backup_vols, 2));
    assert(curr_locks[1] == WRITE && curr_locks[2] == WRITE);
    assert(SemOp(SEM_WD, -WRITE) == 0);
    assert(SemOp(SEM_SYS, -WRITE) == 0);
    SemReleaseBackupVolumes(backup_vols, 2);
    assert(!curr_locks[1] && !curr_locks[2]);
    puts("ATOMIC MULTIVOLUME BACKUP LOCK GROUP PASS");
        assert(SemOp(SEM_GLOBAL, READ) == 0);
        assert(write(ready[1], &token, 1) == 1);
        assert(read(release[0], &token, 1) == 1);
        assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
        _exit(0);
    }
    close(ready[1]); close(release[0]);
    assert(read(ready[0], &token, 1) == 1);
    assert(!SemTryBackupLocks(backup_vols, 2));
    assert(!curr_locks[1] && !curr_locks[2]);
    /* A second reader can traverse a warm cache with the first still held. */
    assert(SemOp(SEM_GLOBAL, READ) == 0);
    assert(Get_block(1) == 0 && curr_lock == READ);
    assert(!SemTryUpgrade() && curr_lock == READ);
    level = 1;
    assert(Get_block(2) == DB_RESTART && curr_lock == READ);
    assert(SHM_GET(vol.gbd_hash_ref[GBD_BUCKET(2)]) == NULL ||
           SHM_GET(vol.gbd_hash_ref[GBD_BUCKET(2)])->block != 2);
    puts("SHARED CACHE HIT AND CONTENDED UPGRADE PASS");

    /* A contended miss cannot continue with the old tree path. */
    last_used = 1;
    assert(write(release[1], &token, 1) == 1);
    assert(DB_RestartRead() == 0 && curr_lock == WRITE);
    assert(level == -1 && last_used == 0 && !idx && !iidx && !record && !chunk);
    for (i = 0; i < MAXTREEDEPTH; i++) assert(!blk[i]);
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
    assert(waitpid(child, &status, 0) == child && status == 0);
    close(ready[0]); close(release[1]);
    assert(SemTryBackupLocks(backup_vols, 2));
    assert(curr_locks[1] == WRITE && curr_locks[2] == WRITE);
    assert(SemOp(SEM_WD, -WRITE) == 0);
    assert(SemOp(SEM_SYS, -WRITE) == 0);
    SemReleaseBackupVolumes(backup_vols, 2);
    assert(!curr_locks[1] && !curr_locks[2]);
    puts("ATOMIC MULTIVOLUME BACKUP LOCK GROUP PASS");
    puts("CONTENDED RESTART DISCARDS PATH PASS");

#if !defined(MV1_SHSEM) || !defined(MV1_CKIT)
    assert(SemOp(SEM_GLOBAL, READ) == 0);
    assert(SemTryUpgrade() && curr_lock == WRITE);
    assert(SemOp(SEM_GLOBAL, WR_TO_R) == 0 && curr_lock == READ);
    level = 0;
    assert(Get_block(2) == 0 && curr_lock == READ);
    assert(blk[0]->block == 2 && SHM_GET(blk[0]->mem_ref)->type == 65);
    level = 1;
    assert(Get_block(3) < 0 && curr_lock == READ);
    assert(!blk[1]); /* failed disk read must not publish the buffer */
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
    puts("ATOMIC UPGRADE, DOWNGRADE AND READ ERROR PASS");

    /* No reclaimable descriptor: return with READ, do not wait or panic. */
    assert(SemOp(SEM_GLOBAL, WRITE) == 0);
    SHM_SET(vol.gbd_hash_ref[GBD_HASH], NULL);
    for (i = 0; i < NBUF; i++) SHM_SET(buffers[i].dirty_ref, GBD_RESERVED);
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
    assert(SemOp(SEM_GLOBAL, READ) == 0);
    level = 0;
    assert(Get_block(3) == DB_RESTART && curr_lock == READ);
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
    puts("CACHE EXHAUSTION UPGRADE RETRY PASS");
#endif
#if defined(MV1_SHSEM) && !defined(MV1_CKIT) && !defined(MV1_SRWLOCK)
    /* In single-job mode daemon READ == WRITE. A contending daemon must
       register as a waiting writer and receive the handoff before a new
       foreground acquisition can succeed. */
    {
        extern int curr_sem_init;
        RWLOCK_T *lock = &systab->glorw[0];
        systab->maxjob = 1;
        assert(READ == WRITE);
        assert(SemOp(SEM_GLOBAL, WRITE) == 0);
        assert(pipe(ready) == 0 && pipe(release) == 0);
        child = fork();
        assert(child >= 0);
        if (!child)
        {
            close(ready[0]); close(release[1]);
            curr_lock = 0;
            curr_sem_init = 1;
            assert(write(ready[1], &token, 1) == 1);
            assert(SemOp(SEM_GLOBAL, READ) == 0);
            assert(write(ready[1], &token, 1) == 1);
            assert(read(release[0], &token, 1) == 1);
            assert(SemOp(SEM_GLOBAL, -READ) == 0);
            _exit(0);
        }
        close(ready[1]); close(release[0]);
        assert(read(ready[0], &token, 1) == 1);
        for (;;)
        {
            int queued;
            assert(MV1LatchLock(&lock->g_latch) == 0);
            queued = lock->writers == 2;
            MV1LatchUnlock(&lock->g_latch);
            if (queued) break;
            usleep(1000);
        }
        assert(SemOp(SEM_GLOBAL, -WRITE) == 0);
        assert(!TryLockWriter(lock));
        assert(read(ready[0], &token, 1) == 1);
        assert(!TryLockWriter(lock));
        assert(write(release[1], &token, 1) == 1);
        assert(waitpid(child, &status, 0) == child && status == 0);
        close(ready[0]); close(release[1]);
        assert(SemOp(SEM_GLOBAL, WRITE) == 0);
        assert(SemOp(SEM_GLOBAL, -WRITE) == 0);
        puts("SINGLE-JOB EXCLUSIVE DAEMON HANDOFF PASS");
    }
#endif
#ifndef MV1_SHSEM
    assert(semctl(test_sem, SEM_GLOBAL, GETVAL) == systab->maxjob);
#endif
    fclose(disk);
    munmap(systab, sizeof(*systab));
    return 0;
}
