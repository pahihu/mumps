/* A scan should recycle its own cold pages rather than flush the cache. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/mman.h>
#include <sys/sem.h>
#include "mumps.h"
#include "database.h"
#include "proto.h"

#define NBUF 64
#define NBLOCK 200
static vol_def vol;
static label_block label;
static gbd buffers[NBUF];
static unsigned char pages[NBUF][4096] __attribute__((aligned(8)));
static jobtab_t job;
static u_int last_used;
static unsigned char map[32];
static int scan_mode;
#ifndef MV1_SHSEM
static int test_sem = -1;
static void remove_sem(void)
{
    if (test_sem >= 0) semctl(test_sem, 0, IPC_RMID);
}
#endif

static gbd *resident(unsigned int b)
{
    gbd *p;
    for (p=SHM_GET(vol.gbd_hash_ref[GBD_BUCKET(b)]); p; p=SHM_GET(p->next_ref))
        if (p->block == b) return p;
    return NULL;
}
static void load(unsigned int b)
{
    level = 0;
    blk[0] = NULL;
    assert(Get_block(b) == 0);
    assert(blk[0]->block == b && SHM_GET(blk[0]->mem_ref)->type == 65);
    if (scan_mode) {
        /* Reading several records in the same leaf is still a scan. */
        assert(Get_block(b) == 0);
        assert(Get_block(b) == 0);
    }
}
int main(int argc, char **argv)
{
    int i, kept = 0, enabled;
    FILE *disk = tmpfile();
    unsigned char page[4096] __attribute__((aligned(8))) = {0};
    DB_Block *data = (DB_Block *)page;
    assert(argc == 2);
    scan_mode = !strcmp(argv[1], "scan");
    enabled = scan_mode || !strcmp(argv[1], "on");
    assert(setenv("MUMPS_CACHE_RING", scan_mode ? "scan:8" : enabled ? "8" : "0", 1) == 0);
    alarm(30);
    assert(disk);
    data->type = 65;
    memcpy(data->global.buf, "SCAN", 4);
    for (i=0; i<NBLOCK; ++i)
        assert(DB_WriteFull(fileno(disk), page, sizeof(page)) == sizeof(page));
    memset(map, 255, sizeof(map));
    systab = mmap(NULL, sizeof(*systab), PROT_READ | PROT_WRITE,
                  MAP_SHARED | MAP_ANON, -1, 0);
    assert(systab != MAP_FAILED);
    systab->maxjob = 8;
    systab->numcpu2 = 1;
    systab->Mtime = 100;
    shm_jobs = &job;
    partab.jobtab = &job;
    shm_vols[0] = &vol;
    SHM_SET(vol.vollab_ref, &label);
    SHM_SET(vol.map_ref, map);
    SHM_SET(vol.last_blk_used_ref, &last_used);
    SHM_SET(vol.gbd_head_ref, buffers);
    vol.num_gbd = NBUF;
    label.block_size = sizeof(page);
    label.max_block = NBLOCK;
    volnum = 1;
    partab.vol_fds[0] = fileno(disk);
#ifdef MV1_SHSEM
    RWLockInit(&systab->glorw[0], systab->maxjob);
#else
    test_sem = semget(IPC_PRIVATE, SEM_MAX, IPC_CREAT | 0600);
    assert(test_sem >= 0);
    atexit(remove_sem);
    systab->sem_id = test_sem;
    assert(semctl(test_sem, SEM_GLOBAL, SETVAL, systab->maxjob) == 0);
#endif
    assert(SemOp(SEM_GLOBAL, WRITE) == 0);
    for (i=0; i<NBUF; ++i) {
        SHM_SET(buffers[i].mem_ref, (struct DB_BLOCK *)pages[i]);
        Free_GBD(0, &buffers[i]);
    }
    for (i=1; i<=NBUF; ++i) load(i);
    /* Protect several ring candidates in different ways. */
    gbd *dirty=resident(57), *pinned=resident(58), *hot=resident(59);
    assert(dirty && pinned && hot);
    SHM_SET(dirty->dirty_ref,GBD_RESERVED);
    pinned->last_accessed=200;
    load(59); /* repeated reference */
    /* Also preserve an active ancestor during a cache miss. */
    gbd *ancestor=resident(60);
    level=1;
    blk[0]=ancestor;
    blk[1]=NULL;
    assert(Get_block(65)==0 && ancestor->block==60);
    for (i=66; i<=180; ++i) load(i);
    assert(resident(57)==dirty && resident(58)==pinned);
    for (i=1; i<=56; ++i) kept += resident(i)!=NULL;
    printf("CACHE RING %s: %d/56 unrelated pages survived 116 misses\n",argv[1],kept);
    if (enabled) {
        assert(kept==56 && resident(59)==hot);
        /* Make all remaining scan pages unavailable: fall back, don't deadlock. */
        for (i=57; i<=180; ++i) {
            gbd *p=resident(i);
            if (p) p->last_accessed=200;
        }
        load(181);
        assert(resident(181));
        assert(resident(57)==dirty && resident(58)==pinned && resident(59)==hot);
        puts("CACHE RING PROTECTED VICTIMS AND FALLBACK PASS");
    } else assert(kept<56);
    assert(SemOp(SEM_GLOBAL, -curr_lock) == 0);
    fclose(disk);
    munmap(systab,sizeof(*systab));
    return 0;
}
