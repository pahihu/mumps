// Direct boundary and randomized tests for documented binary-value extensions.
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/types.h>
#include <string.h>
#include "mumps.h"
#include "error.h"
#include "proto.h"
#include "symbol.h"
#include "init.h"

static cstring a, b, result;
static unsigned seed = 0x372cd1u;
static unsigned rnd(unsigned max)
{
    seed = seed * 1664525u + 1013904223u;
    return (seed >> 8) % max;
}

static void test_bits(void)
{
    int len, len2, bit, pos, i, j, expected, flag;
    unsigned char model[130];
    for (i = 0; i < 300; i++)
    {
        len = rnd(sizeof(model));
        a.len = Dzbitstr(a.buf, len);
        memset(model, 0, sizeof(model));
        for (j = 0; j < len; j++)
        {
            bit = rnd(2);
            model[j] = bit;
            b.len = Dzbitset(b.buf, &a, j+1, bit);
            assert(b.len > 0);
            a = b;
        }
        assert(Dzbitlen(&a) == len);
        expected = 0;
        for (j = 0; j < len; j++)
        {
            assert(Dzbitget(&a, j+1) == model[j]);
            expected += model[j];
        }
        assert(Dzbitcount(&a) == expected);
        for (pos = 1; pos <= len+1; pos++)
            for (bit = 0; bit <= 1; bit++)
            {
                for (j = pos-1; j < len && model[j] != bit; j++);
                expected = j < len ? j+1 : 0;
                assert(Dzbitfind3(&a, bit, pos) == expected);
            }
        len2 = rnd(sizeof(model));
        flag = rnd(2);
        b.len = Dzbitstr2(b.buf, len2, flag);
        result.len = Dzbitand(result.buf, &a, &b);
        assert(Dzbitlen(&result) == (len < len2 ? len : len2));
        for (j = 0; j < len && j < len2; j++)
            assert(Dzbitget(&result, j+1) == (model[j] & flag));
        result.len = Dzbitor(result.buf, &a, &b);
        assert(Dzbitlen(&result) == (len > len2 ? len : len2));
        for (j = 0; j < len || j < len2; j++)
            assert(Dzbitget(&result, j+1) == ((j < len ? model[j] : 0) | (j < len2 ? flag : 0)));
        result.len = Dzbitxor(result.buf, &a, &b);
        assert(Dzbitlen(&result) == (len > len2 ? len : len2));
        for (j = 0; j < len || j < len2; j++)
            assert(Dzbitget(&result, j+1) == ((j < len ? model[j] : 0) ^ (j < len2 ? flag : 0)));
        result.len = Dzbitnot(result.buf, &a);
        assert(Dzbitlen(&result) == len);
        for (j = 0; j < len; j++)
            assert(Dzbitget(&result, j+1) == !model[j]);
    }
    // A valid but incompressible MAX_STR_LEN input must not wrap a short
    // length or overflow the RLE pack scratch buffer.
    result.buf[0] = 0;
    for (j = 1; j < MAX_STR_LEN; j++) result.buf[j] = j & 255;
    extern short BitPack(u_char *, short);
    assert(BitPack(result.buf, MAX_STR_LEN) == -ERRM75);
    // A small encoded value can expand beyond the permitted string size.
    a.buf[0] = 0;
    for (j = 1; j < 1+2*257; j += 2)
    { a.buf[j] = 129; a.buf[j+1] = 0; }
    a.len = j;
    assert(Dzbitlen(&a) < 0);
    assert(Dzbitnot(result.buf, &a) < 0);
    a.len = 2; a.buf[1] = 127;
    assert(Dzbitlen(&a) < 0);
    b.len = Dzbitstr(b.buf, 0);
    assert(Dzbitor(result.buf, &b, &a) < 0);
}

static void test_lists(void)
{
    // One-byte length header followed by a truncated body.
    a.len = 1; a.buf[0] = 127;
    b.len = 1; b.buf[0] = 'x';
    assert(Dlist2(result.buf, &a, 1) < 0);
    assert(Dlist3(result.buf, &a, 1, 1) < 0);
    assert(Dlistdata2(&a, 1) < 0);
    assert(Dlistget3(result.buf, &a, 1, &b) < 0);
    assert(Dlistfind3(&a, &b, 0) < 0);
    assert(Dlistlength(&a) < 0);
    // Large header at nonzero offset: previously short offset overflow.
    a.len = 3; a.buf[0] = 0; a.buf[1] = 255; a.buf[2] = 255;
    assert(Dlistlength(&a) < 0);
    assert(Dlist2(result.buf, &a, 2) < 0);
    // Maximum size list, including maximum number of zero-length elements.
    a.len = MAX_STR_LEN;
    memset(a.buf, 0, a.len);
    assert(Dlistlength(&a) == MAX_STR_LEN);
    assert(Dlist3(result.buf, &a, 1, -1) == MAX_STR_LEN);
    assert(Dlist2(result.buf, &a, -1) == 0);
    assert(Dlistbuild(result.buf, &a) == -ERRM75);
}

extern void ST_Free(chr_x *var);
extern void Bits_Init(void);
static void test_storage(void)
{
    int i;
    char name[32];
    chr_x var;
    ST_Init();
    assert(ST_Storage() == ST_MAX);
    for (i = 0; i < ST_MAX; i++)
    {
        sprintf(name, "var%d", i);
        X_set(name, &var, strlen(name));
        assert(ST_Create(&var) >= 0);
        assert(ST_Storage() == ST_MAX-i-1);
    }
    X_set("overflow", &var, 8);
    assert(ST_Create(&var) < 0);
    for (i = 0; i < ST_MAX; i++)
    {
        sprintf(name, "var%d", i);
        X_set(name, &var, strlen(name));
        ST_Free(&var);
    }
    assert(ST_Storage() == ST_MAX);
}

int main(void)
{
    Bits_Init();
    test_bits();
    test_lists();
    test_storage();
    puts("EXTENSION VALUE BOUNDARIES PASS");
    return 0;
}
