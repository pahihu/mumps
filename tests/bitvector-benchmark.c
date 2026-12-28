// Fixed-input microbenchmarks for validation and $ZBIT operations.
// Run against baseline and candidate libraries with identical compiler flags.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <sys/types.h>
#include "mumps.h"
#include "proto.h"
#include "rle.h"

extern void Bits_Init(void);
static cstring a, b, out;
static unsigned char raw[MAX_STR_LEN];
static volatile unsigned sink;
static unsigned rng = 1234567;
static unsigned random_byte(void)
{
    rng = rng * 1664525u + 1013904223u;
    return rng >> 24;
}
static void fill(cstring *v, int n, int pattern)
{
    int i, k;
    if (pattern == 4) {
        v->buf[0] = 0;
        for (i = 0; i < n; i += 2) {
            v->buf[i+1] = 255; // legal but noncanonical 2-byte repeat
            v->buf[i+2] = random_byte();
        }
        v->len = n+1;
        return;
    }
    for (i = 0; i < n; ++i)
        switch (pattern) {
        case 0: raw[i] = 0; break;
        case 1: raw[i] = (i % 512 == 0) ? random_byte() : 0; break;
        case 2: raw[i] = (i % 128 < 96) ? 255 : random_byte(); break;
        case 5: raw[i] = i%3 ? raw[i-1] : random_byte(); break;
        case 6:
            raw[i] = 0;
            for (k=0;k<8;k++) if (random_byte()<13) raw[i] |= 1u<<k;
            break;
        default: raw[i] = random_byte(); break;
        }
    v->buf[0] = 0;
    v->len = 1 + RLE_Pack(raw, n, v->buf + 1);
}
static double now(void)
{
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec + t.tv_nsec * 1e-9;
}
static int bench_op(int op, int n)
{
    switch (op) {
    case 0: return Dzbitlen(&a);
    case 1: return RLE_Unpack(a.buf+1, a.len-1, out.buf);
    case 2: return Dzbitlen(&a) + RLE_Unpack(a.buf+1, a.len-1, out.buf);
    case 3: return Dzbitcount(&a);
    case 4: return Dzbitget(&a, n*4+1);
    case 5: return Dzbitfind3(&a, 1, n*4+1);
    case 6: return Dzbitset(out.buf, &a, n*4+1, 1);
    case 7: return Dzbitnot(out.buf, &a);
    case 8: return Dzbitand(out.buf, &a, &b);
    case 9: return Dzbitor(out.buf, &a, &b);
    case 10: return Dzbitxor(out.buf, &a, &b);
    case 11: return Dzbitstr2(out.buf, n*8, 1);
    case 12: return Dzbitset(out.buf, &a, n*8, 1);
    case 13: return Dzbitset(out.buf, &a, n*8+9, 1);
    case 14: return Dzbitget(&a, n*8);
    default: return Dzbitfind3(&a, 1, 1);
    }
}
int main(int argc, char **argv)
{
    static const char *names[] = {"validate","unpack","validate+unpack","count","get","find","set","not","and","or","xor","str","set-last","set-extend","get-last","find-first"};
    static const char *patterns[] = {"zero","sparse","mixed","random","fragmented","short-runs","aim-sparse"};
    int lengths[] = {16, 128, 1024, 30000};
    int j,p,o,i,rep,n,tr;
    double t, elapsed, best;
    Bits_Init();
    if (argc > 2) {
        if (strcmp(argv[2], "trusted")) return 2;
        BitSetTrusted(1);
    }
    puts("pattern,bytes,encoded_a,encoded_b,operation,ns_per_call");
    for (j=0; j<4; ++j) {
        n=lengths[j];
        for (p=0; p<7; ++p) {
            if (argc > 1 && strcmp(argv[1], patterns[p])) continue;
            fill(&a,n,p); fill(&b,n,p);
            for (o=0; o<16; ++o) {
                if (bench_op(o,n)<0) abort();
                rep=1;
                do {
                    rep*=2;
                    t=now();
                    for(i=0;i<rep;++i) sink+=(unsigned)bench_op(o,n);
                    elapsed=now()-t;
                } while(elapsed<0.008 && rep<6194304);
                best=1e9;
                for(tr=0;tr<3;++tr) {
                    t=now();
                    for(i=0;i<rep;++i) sink+=(unsigned)bench_op(o,n);
                    elapsed=(now()-t)*1e9/rep;
                    if(elapsed<best) best=elapsed;
                }
                printf("%s,%d,%d,%d,%s,%.1f\n",patterns[p],n,a.len,b.len,names[o],best);
                fflush(stdout);
            }
        }
    }
    return 0;
}
