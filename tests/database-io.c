/* Compile against libmv1api.a; see tests/README.md. */
#include <assert.h>
#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "mumps.h"
#include "database.h"
#include "proto.h"

int main(void)
{
    FILE *f = tmpfile();
    unsigned char buf[5];
    static systab_struct sys;
    static vol_def vol;
    static label_block label;
    unsigned char map = 3;

    assert(f != NULL);
    assert(DB_WriteFull(fileno(f), "abc", 3) == 3);
    assert(lseek(fileno(f), 0, SEEK_SET) == 0);
    errno = 0;
    assert(DB_ReadFull(fileno(f), buf, sizeof(buf)) == -1);
    assert(errno == EIO);
    assert(!memcmp(buf, "abc", 3));
    assert(lseek(fileno(f), 0, SEEK_SET) == 0);
    assert(DB_ReadFull(fileno(f), buf, 3) == 3);
    fclose(f);

    /* A corrupt pointer must not index beyond the allocation bitmap. */
    systab = &sys;
    shm_vols[0] = &vol;
    SHM_SET(vol.vollab_ref, &label);
    SHM_SET(vol.map_ref, &map);
    label.max_block = 7;
    assert(Check_BlockNo(0, 1, CBN_INRANGE | CBN_ALLOCATED,
                         "test", NULL, 0, 0) == 0);
    assert(Check_BlockNo(0, 0, CBN_INRANGE | CBN_ALLOCATED,
                         "test", NULL, 0, 0) < 0);
    assert(Check_BlockNo(0, UINT_MAX, CBN_INRANGE | CBN_ALLOCATED,
                         "test", NULL, 0, 0) < 0);
    assert(Check_BlockNo(0, 7, CBN_INRANGE | CBN_ALLOCATED,
                         "test", NULL, 0, 0) < 0);
    puts("SHORT READ AND BLOCK RANGE PASS");
    return 0;
}
