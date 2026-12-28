// Direct boundary and randomized tests for documented binary-value extensions.
#include <assert.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/types.h>
#include <string.h>
#include "mumps.h"
#include "error.h"
#include "proto.h"
#include "symbol.h"
#include "init.h"
#include "rle.h"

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

// Compare against the original canonical encoder and an independent
// uncompressed byte model, including arbitrary valid noncanonical inputs.
static unsigned char raw_a[MAX_STR_LEN], raw_b[MAX_STR_LEN], raw_r[MAX_STR_LEN];
static unsigned char packed[2*MAX_STR_LEN+1];

static int raw_bytes(int bits)
{ return (bits+7)/8; }

static void make_bits(cstring *v, unsigned char *raw, int bits, int mode)
{
    int n = raw_bytes(bits), i, j, count, byte, at = 1;
    for (i = 0; i < n; i += count)
    {
        count = mode == 0 ? 1 : 1 + rnd(260);
        if (count > n-i) count = n-i;
        byte = rnd(256);
        for (j = 0; j < count; j++) raw[i+j] = byte;
    }
    if (bits & 7) raw[n-1] &= 255 << (8-(bits&7));
    v->buf[0] = bits & 7;
    // Use arbitrarily split literal spans, NOPs and legal two-byte runs.
    if (mode == 2)
    {
        for (i = 0; i < n; i += count)
        {
            if (rnd(3) == 0) v->buf[at++] = 128;
            count = 1 + rnd(128);
            if (count > n-i) count = n-i;
            for (j = 1; j < count && raw[i+j] == raw[i]; j++);
            if (j == count && j >= 2 && rnd(2))
            { v->buf[at++] = 257-count; v->buf[at++] = raw[i]; }
            else
            { v->buf[at++] = count-1; memcpy(v->buf+at, raw+i, count); at += count; }
        }
        v->buf[at++] = 128;
    }
    else at += RLE_Pack(raw, n, v->buf+1);
    v->len = at;
}

static void expect_packed(int actual, int bits)
{
    int n = raw_bytes(bits), enc;
    if (bits & 7) raw_r[n-1] &= 255 << (8-(bits&7));
    enc = RLE_Pack(raw_r, n, packed);
    if (enc >= MAX_STR_LEN)
    { assert(actual == -ERRM75); return; }
    assert(actual == enc+1);
    result.len = actual;
    assert(result.buf[0] == (bits&7));
    assert(!memcmp(result.buf+1, packed, enc));
    assert(Dzbitlen(&result) == bits);
}

static void test_bit_segments(void)
{
    int t, i, la, lb, n, pos, flag, expected, ob, op, actual, na, nb;
    for (t = 0; t < 1800; t++)
    {
        la = rnd(20000); lb = rnd(20000);
        if (t < 32) { la = t; lb = 31-t; }
        make_bits(&a, raw_a, la, t%(BitTrusted() ? 2 : 3));
        make_bits(&b, raw_b, lb, (t/3)%(BitTrusted() ? 2 : 3));
        na = raw_bytes(la); nb = raw_bytes(lb);
        assert(Dzbitlen(&a) == la);
        expected = 0;
        for (i = 0; i < la; i++) expected += (raw_a[i/8] >> (7-(i&7))) & 1;
        assert(Dzbitcount(&a) == expected);
        for (i = 0; i < 10; i++)
        {
            pos = 1 + rnd(la+20); flag = rnd(2);
            expected = pos <= la ? (raw_a[(pos-1)/8] >> (7-((pos-1)&7))) & 1 : 0;
            assert(Dzbitget(&a,pos) == expected);
            for (ob = pos-1; ob < la; ob++)
                if (((raw_a[ob/8] >> (7-(ob&7))) & 1) == flag) break;
            assert(Dzbitfind3(&a,flag,pos) == (ob < la ? ob+1 : 0));
        }
        for (i = 0; i < na; i++) raw_r[i] = ~raw_a[i];
        expect_packed(Dzbitnot(result.buf,&a),la);
        for (op = 0; op < 3; op++)
        {
            n = op == 0 ? (la < lb ? la:lb) : (la > lb ? la:lb);
            for (i = 0; i < raw_bytes(n); i++)
            {
                int x = i < na ? raw_a[i] : 0, y = i < nb ? raw_b[i] : 0;
                raw_r[i] = op == 0 ? x&y : op == 1 ? x|y : x^y;
            }
            actual = op == 0 ? Dzbitand(result.buf,&a,&b) :
                     op == 1 ? Dzbitor(result.buf,&a,&b) : Dzbitxor(result.buf,&a,&b);
            expect_packed(actual,n);
        }
        pos = 1+rnd(la+1200); flag = rnd(2);
        n = la > pos ? la : pos;
        memset(raw_r,0,raw_bytes(n)); memcpy(raw_r,raw_a,na);
        ob = 1 << (7-((pos-1)&7));
        if (flag) raw_r[(pos-1)/8] |= ob;
        else raw_r[(pos-1)/8] &= ~ob;
        expect_packed(Dzbitset(result.buf,&a,pos,flag),n);
        // Output may alias an input.
        actual = Dzbitset(a.buf,&a,pos,flag);
        assert(actual == result.len && !memcmp(a.buf,result.buf,actual));
    }

    // Maximum valid length, boundary run splits, and a distant SET.
    n = (MAX_STR_LEN-1)*8;
    a.len = Dzbitstr(a.buf,0);
    memset(raw_r,0,MAX_STR_LEN-1); raw_r[MAX_STR_LEN-2] = 1;
    expect_packed(Dzbitset(result.buf,&a,n,1),n);
    a = result;
    assert(Dzbitcount(&a) == 1 && Dzbitfind2(&a,1) == n);
    assert(Dzbitset(result.buf,&a,n+1,1) == -ERRM75);
    // The exact maximum encoded length fits; extending by one byte does not.
    na = 32512; // 254 full literal segments plus the bit-count header
    for (i = 0; i < na; i++) raw_a[i] = i%251+1;
    a.buf[0] = 0;
    a.len = 1+RLE_Pack(raw_a,na,a.buf+1);
    assert(a.len == MAX_STR_LEN);
    for (i = 0; i < na; i++) raw_r[i] = ~raw_a[i];
    expect_packed(Dzbitnot(result.buf,&a),na*8);
    assert(Dzbitset(result.buf,&a,na*8+1,1) == -ERRM75);
    // Construct two valid compressed inputs whose XOR is too large to encode.
    // Each has alternating 128-byte repeat/literal spans; their literals do
    // not overlap, and the result is incompressible.
    na = MAX_STR_LEN-1;
    for (i = 0; i < na; i++)
    {
        raw_a[i] = i&128 ? (i%251)+1 : 0;
        raw_b[i] = i&128 ? 0 : (i%251)+1;
    }
    a.buf[0] = b.buf[0] = 0;
    a.len = 1+RLE_Pack(raw_a,na,a.buf+1);
    b.len = 1+RLE_Pack(raw_b,na,b.buf+1);
    assert(a.len > 0 && b.len > 0);
    assert(Dzbitxor(result.buf,&a,&b) == -ERRM75);
    assert(Dzbitor(result.buf,&a,&b) == -ERRM75);

    // Every operation must reject malformed suffixes even if its answer
    // could have been obtained from a preceding valid segment.
    b.len = Dzbitstr(b.buf,0);
    for (t = 0; t < 5; t++)
    {
        a.buf[0] = 0; a.buf[1] = 129; a.buf[2] = 255;
        a.len = 4;
        switch (t)
        {
        case 0: a.buf[3] = 127; break; // truncated literal
        case 1: a.buf[3] = 255; break; // missing repeat value
        case 2: a.buf[0] = 8; a.len = 3; break; // bad header
        case 3: a.buf[0] = 1; a.len = 3; break; // nonzero padding
        default:
            a.len = 1;
            for (i = 0; i < 256; i++)
            { a.buf[a.len++] = 129; a.buf[a.len++] = 0; }
            break;
        }
        assert(Dzbitlen(&a) < 0 && Dzbitcount(&a) < 0);
        if (!BitTrusted()) assert(Dzbitget(&a,1) < 0 && Dzbitfind2(&a,1) < 0);
        assert(Dzbitset(result.buf,&a,1,1) < 0 && Dzbitnot(result.buf,&a) < 0);
        assert(Dzbitand(result.buf,&b,&a) < 0 && Dzbitand(result.buf,&a,&b) < 0);
        assert(Dzbitor(result.buf,&b,&a) < 0 && Dzbitxor(result.buf,&a,&b) < 0);
    }
}

// Exercise last-byte edits and appends around literal and repeat limits.
// The old encoder is the oracle; a successful fast path must retain its
// byte-for-byte representation, not just the same logical bitmap.
static void test_bit_append(void)
{
    static const int runs[] = {1,2,3,4,126,127,128,129,130,255,256,257};
    int t, i, j, count, n, bits, pos, len, flag, actual, mask;
    for (t = 0; t < 900; t++)
    {
        n = 0;
        for (i = 0; i < 12; i++)
        {
            count = runs[rnd(sizeof(runs)/sizeof(runs[0]))];
            memset(raw_a+n, rnd(5) == 0 ? 255 : rnd(8), count);
            n += count;
        }
        bits = n*8-rnd(8);
        if (bits&7) raw_a[n-1] &= 255 << (8-(bits&7));
        a.buf[0] = bits&7;
        a.len = 1+RLE_Pack(raw_a,n,a.buf+1);
        for (j = 0; j < 8; j++)
        {
            pos = j < 2 ? bits-j : bits + runs[rnd(sizeof(runs)/sizeof(runs[0]))]*8 + rnd(8);
            flag = j&1;
            len = pos > bits ? pos : bits;
            memset(raw_r,0,raw_bytes(len));
            memcpy(raw_r,raw_a,n);
            mask = 1 << (7-((pos-1)&7));
            if (flag) raw_r[(pos-1)/8] |= mask;
            else raw_r[(pos-1)/8] &= ~mask;
            expect_packed(Dzbitset(result.buf,&a,pos,flag),len);
            b = a;
            actual = Dzbitset(b.buf,&b,pos,flag);
            assert(actual == result.len && !memcmp(b.buf,result.buf,actual));
        }
    }

    if (BitTrusted()) return; // the trusted producer promises canonical RLE
    // Valid but noncanonical prefixes, without NOPs in most cases. Append
    // many canonical runs after them so the fast path would copy the prefix
    // if it incorrectly accepted the malformed canonical structure.
    for (t = 0; t < 8; t++)
    {
        static const unsigned char prefixes[][6] = {
            {128},                 // no-op
            {255,7},               // 2-byte repeat
            {2,7,7,7},             // triple inside literal
            {0,7,0,9},             // adjacent short literals
            {254,7,254,7},         // short repeat followed by same byte
            {0,7,254,7},           // triple across literal/repeat boundary
            {1,7,7,254,7},         // triple starts two bytes before boundary
        };
        static const int sizes[] = {1,2,4,4,4,4,5};
        a.buf[0] = 0;
        a.len = 1;
        if (t < 7)
        { memcpy(a.buf+1,prefixes[t],sizes[t]); a.len += sizes[t]; }
        else
        { a.buf[a.len++] = 127;
          for (i=0;i<127;i++) a.buf[a.len++] = i&1;
          a.buf[a.len++] = 7; // full literal ends with 7
          a.buf[a.len++] = 0; a.buf[a.len++] = 7;
          a.buf[a.len++] = 254; a.buf[a.len++] = 7; // triple across 3 segments
        }
        for (i=0;i<20;i++)
        { a.buf[a.len++] = 254; a.buf[a.len++] = 100+i; }
        n = RLE_Unpack(a.buf+1,a.len-1,raw_a);
        memcpy(raw_r,raw_a,n);
        raw_r[n] = 0; raw_r[n+1] = 128;
        expect_packed(Dzbitset(result.buf,&a,n*8+9,1),n*8+9);
    }

    // Fused reads cannot return early, even after finding the answer or
    // when the requested position is outside the vector or invalid.
    a.buf[0] = 0; a.buf[1] = 129; a.buf[2] = 255; a.buf[3] = 255;
    a.len = 4;
    for (i=0;i<4;i++)
    {
        static const int positions[] = {INT_MIN,0,1,INT_MAX};
        pos = positions[i];
        assert(Dzbitget(&a,pos) == -(ERRMLAST+ERRZ75));
        assert(Dzbitfind3(&a,1,pos) == -(ERRMLAST+ERRZ75));
        assert(Dzbitset(result.buf,&a,pos,1) == -(ERRMLAST+ERRZ75));
    }
    a.len = 3;
    assert(Dzbitget(&a,0) == -(ERRMLAST+ERRZ74));
    assert(Dzbitfind3(&a,1,INT_MIN) == -(ERRMLAST+ERRZ74));
    assert(Dzbitget(&a,INT_MAX) == 0 && Dzbitfind3(&a,1,INT_MAX) == 0);
    // A long canonical-looking prefix followed by an invalid segment must
    // be rejected even by the SET tail path; do not touch aliased output.
    a.buf[0] = 0; a.len = 1;
    for (i=0;i<30;i++)
    { a.buf[a.len++] = 254; a.buf[a.len++] = i; }
    a.buf[a.len++] = 255;
    b = a;
    assert(Dzbitset(a.buf,&a,2000,1) == -(ERRMLAST+ERRZ75));
    assert(!memcmp(a.buf,b.buf,a.len));
    assert(Dzbitget(&a,1) == -(ERRMLAST+ERRZ75));
    assert(Dzbitfind3(&a,0,1) == -(ERRMLAST+ERRZ75));
    // Searching for zero must not report a zero padding bit.
    a.len = 3; a.buf[0] = 1; a.buf[1] = 0; a.buf[2] = 128;
    assert(Dzbitcount(&a) == 1 && Dzbitfind3(&a,0,1) == 0);
    assert(Dzbitget(&a,2) == 0 && Dzbitfind3(&a,1,2) == 0);
}

static void test_trusted_bits(void)
{
    int i, t;
    unsigned char *p;
    cstring *shortval;
    BitSetTrusted(1);
    test_bits();
    test_bit_segments();
    test_bit_append();
    // Allocate just the encoded data, without the nominal cstring buffer.
    // ASan will catch even a one-byte read beyond the supplied payload.
    for (t = 0; t < 2; t++)
    {
        p = malloc(sizeof(short)+4);
        assert(p);
        shortval = (cstring *)p;
        shortval->len = 4;
        shortval->buf[0] = 0; shortval->buf[1] = 0;
        shortval->buf[2] = 128; shortval->buf[3] = t ? 255 : 127;
        assert(Dzbitget(shortval,1) == 1 && Dzbitfind2(shortval,1) == 1);
        assert(Dzbitget(shortval,9) < 0 && Dzbitfind3(shortval,1,9) < 0);
        assert(Dzbitlen(shortval) < 0 && Dzbitcount(shortval) < 0);
        assert(Dzbitnot(result.buf,shortval) < 0);
        assert(Dzbitset(result.buf,shortval,1,1) < 0);
        b.len = Dzbitstr(b.buf,1);
        assert(Dzbitand(result.buf,&b,shortval) < 0);
        assert(Dzbitor(result.buf,shortval,&b) < 0);
        assert(Dzbitxor(result.buf,&b,shortval) < 0);
        assert(Dzbitset(shortval->buf,shortval,1,1) < 0);
        assert(shortval->buf[2] == 128);
        BitSetTrusted(0);
        assert(Dzbitget(shortval,1) < 0 && Dzbitfind2(shortval,1) < 0);
        BitSetTrusted(1);
        free(p);
    }
    // Partial last byte and trailing legal NOPs: never search padding.
    a.len = 5; a.buf[0] = 1; a.buf[1] = 0; a.buf[2] = 128;
    a.buf[3] = a.buf[4] = 128;
    assert(Dzbitget(&a,1) == 1 && Dzbitget(&a,2) == 0);
    assert(Dzbitfind2(&a,0) == 0 && Dzbitfind3(&a,1,2) == 0);
    assert(Dzbitnot(result.buf,&a) > 0);
    // Trusted writers must reject late errors without publishing staged
    // output, even on the large canonical-tail candidate path.
    a.len = 1; a.buf[0] = 0;
    for (i = 0; i < 30; i++)
    { a.buf[a.len++] = 254; a.buf[a.len++] = i; }
    a.buf[a.len++] = 255;
    b = a;
    assert(Dzbitset(a.buf,&a,2000,1) < 0 && !memcmp(a.buf,b.buf,a.len));
    assert(Dzbitnot(a.buf,&a) < 0 && !memcmp(a.buf,b.buf,a.len));
    b.len = Dzbitstr(b.buf,7);
    result = a;
    assert(Dzbitand(a.buf,&b,&a) < 0 && !memcmp(a.buf,result.buf,a.len));
    assert(Dzbitor(a.buf,&a,&b) < 0 && !memcmp(a.buf,result.buf,a.len));
    assert(Dzbitxor(a.buf,&b,&a) < 0 && !memcmp(a.buf,result.buf,a.len));
    // Successful aliasing, including unequal partial byte lengths.
    a.len = Dzbitstr2(a.buf,11,1); b.len = Dzbitstr2(b.buf,5,1);
    a.len = Dzbitnot(a.buf,&a);
    assert(Dzbitlen(&a) == 11 && Dzbitcount(&a) == 0);
    b.len = Dzbitor(b.buf,&a,&b);
    assert(Dzbitlen(&b) == 11 && Dzbitcount(&b) == 5);
    a.len = Dzbitxor(a.buf,&a,&b);
    assert(Dzbitlen(&a) == 11 && Dzbitcount(&a) == 5);
    b.len = Dzbitand(b.buf,&a,&b);
    assert(Dzbitlen(&b) == 11 && Dzbitcount(&b) == 5);
    // Expansion limits when the requested bit requires reaching the bad span.
    a.len = 1; a.buf[0] = 0;
    for (i = 0; i < 256; i++)
    { a.buf[a.len++] = 129; a.buf[a.len++] = 0; }
    assert(Dzbitget(&a,262128) < 0 && Dzbitfind2(&a,1) < 0);
    assert(Dzbitset(result.buf,&a,262128,1) < 0);
    BitSetTrusted(0);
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
    test_bit_segments();
    test_bit_append();
    test_trusted_bits();
    test_lists();
    test_storage();
    puts("EXTENSION VALUE BOUNDARIES PASS");
    return 0;
}
