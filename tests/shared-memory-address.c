/* Attach through the public API while the startup address remains occupied. */
#include <assert.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/ipc.h>
#include <sys/shm.h>
#include "mumps.h"
#include "proto.h"
#include "database.h"
#include "mv1api.h"

int main(int argc, char **argv)
{
    MV1DB db;
    MV1VAR var;
    long value = 0;
    void *startup, *alias;
    char hint[64];
    int id;

    assert(argc >= 2 && argc <= 4);
    if (argc == 2)
    { /* Simulate an old absolute-address header, then a different ABI.
         Neither may be interpreted as a live environment. */
        systab_struct *old;
        id = shmget(ftok(argv[1], MUMPS_SYSTEM), sizeof(*old),
                    IPC_CREAT | IPC_EXCL | 0600);
        assert(id >= 0);
        old = shmat(id, NULL, 0);
        assert(old != (void *)-1);
        old->shm_magic = (uintptr_t)old;
        assert(UTIL_Share(argv[1]) == EINVAL);
        old->shm_magic = SHM_MAGIC;
        old->shm_abi = UTIL_ShmABI() ^ 1U;
        assert(UTIL_Share(argv[1]) == EINVAL);
        assert(systab == NULL);
        assert(shmdt(old) == 0);
        assert(shmctl(id, IPC_RMID, NULL) == 0);
        puts("INCOMPATIBLE SHARED MEMORY REJECTED PASS");
        return 0;
    }
    startup = (void *)(uintptr_t)strtoull(argv[2], NULL, 16);
    id = shmget(ftok(argv[1], MUMPS_SYSTEM), 0, 0);
    assert(id >= 0);
    /* If the startup address is usable here, occupy it with an alias.
       If it isn't, the address is already unavailable to the new job. */
    alias = shmat(id, startup, 0);
    if (alias == (void *)-1)
        alias = shmat(id, NULL, 0);
    assert(alias != (void *)-1);
    snprintf(hint, sizeof(hint), "%p", alias);
    assert(unsetenv("MV2_SHMAT") == 0);
    assert(setenv("MV1_SHMAT", hint, 1) == 0);
    /* The requested address is demonstrably occupied. The attach must
       fall back to another address, not detach or overwrite the alias. */
    assert(mv1_initialize(&db, argv[1], "MGR") == 0);
    assert((void *)systab != startup && (void *)systab != alias);
    assert(((systab_struct *)alias)->shm_magic == SHM_MAGIC);
    printf("startup=%p occupied=%p API=%p\n", startup, alias, (void *)systab);

    if (argc == 4)
    { /* The other process must reclaim this routine, lock and pinned VIEW
         after we are killed, without interpreting our private pointers. */
        assert(DB_ViewGet(1, 1) != NULL);
        fflush(stdout);
        assert(mv1_xecute(&db, "D Hold^ShmTest") == 0);
        abort();  /* The test should kill this job while it is sleeping. */
    }

    assert(mv1_var_init(&var) == 0);
    assert(mv1_var_insert(&var, "SHMTEST", NULL, NULL) == 0);
    assert(mv1_global_get_long(&db, &var, &value) == 0 && value == 123);
    assert(mv1_global_set_long(&db, &var, 456) == 0);
    assert(mv1_xecute(&db, "D Run^ShmTest") == 0);
    assert(mv1_global_get_long(&db, &var, &value) == 0 && value == 457);
    assert(mv1_rundown(&db) == 0);
    assert(shmdt(alias) == 0);

    puts("DIFFERENT ADDRESS AND OCCUPIED HINT API PASS");
    return 0;
}
