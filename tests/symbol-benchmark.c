// Standalone benchmark of SET, GET, QUERY and KILL of local arrays.
// Compatible with the original list-backed stable branch as well.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "mumps.h"
#include "init.h"
#include "proto.h"
#include "symbol.h"
#include "compile.h"

static cstring value, key;
static u_char buf[MAX_STR_LEN + 1];

static void set_key(mvar *v, int i)
{
  key.len = snprintf((char *)key.buf, sizeof(key.buf), "%d", i);
  v->slen = 0;
  v->nsubs = 255;
  v->slen = UTIL_Key_BuildEx(v, &key, v->key);
}

static double elapsed(clock_t begin)
{
  return (double)(clock() - begin) / CLOCKS_PER_SEC;
}

static void bench(int n)
{
  mvar v = {0};
  int i;
  clock_t t;
  double set, get, query, kill;
  strcpy((char *)v.name.var_cu, "array");
  v.uci = UCI_IS_LOCALVAR;
  value.len = 1;
  memcpy(value.buf, "x", 2);

  t = clock();
  for (i = 1; i <= n; ++i)
  {
    set_key(&v, i);
    if (ST_Set(&v, &value) != 1) exit(1);
  }
  set = elapsed(t);
  t = clock();
  for (i = n; i > 0; --i)
  {
    set_key(&v, i);
    if (ST_Get(&v, buf) != 1 || buf[0] != 'x') exit(1);
  }
  get = elapsed(t);
  t = clock();
  v.slen = 0;
  for (i = 1; i <= n; ++i)
    if (ST_QueryD(&v, buf) != 1 || buf[0] != 'x') exit(1);
  if (ST_QueryD(&v, buf) >= 0) exit(1);
  query = elapsed(t);
  t = clock();
  // Remove from the end of the range, not just the head of the old list.
  for (i = n; i > 0; --i)
  {
    set_key(&v, i);
    if (ST_Kill(&v)) exit(1);
  }
  kill = elapsed(t);
  printf("%d,%.6f,%.6f,%.6f,%.6f\n", n, set, get, query, kill);
  fflush(stdout);
}

// Stored-routine index and hot subscript: run the identical workload
// against the baseline and the candidate (no database necessary).
static void bench_hot(void)
{
  static jobtab_t job;
  struct { rbd header; chr_x name; } routine = {0};
  mvar v = {0};
  short *slots = mv1malloc(sizeof(short));
  int i, slot, saved;
  const int nodes = 30000, loops = 2000000;
  clock_t t;
  double get, getset;
  if (!slots) exit(1);
  slots[0] = -1;
  strcpy((char *)&routine.name, "array");
  routine.header.var_tbl = sizeof(rbd);
  routine.header.num_vars = 1;
  partab.jobtab = &job;
  job.cur_do = 1;
  SHM_SET(job.dostk[1].routine_ref, (u_char *)&routine);
  job.dostk[1].symbol = slots;
  v.uci = UCI_IS_LOCALVAR;
  v.volset = 1;
  value.len = 1;
  memcpy(value.buf, "x", 2);
  for (i = 1; i <= nodes; i++)
  {
    set_key(&v, i);
    if (ST_Set(&v, &value) != 1) exit(1);
  }
  slot = slots[0];
  set_key(&v, nodes / 2);
  t = clock();
  for (i = 0; i < loops; i++)
    if (ST_Get(&v, buf) != 1 || buf[0] != 'x') exit(1);
  get = elapsed(t);
  t = clock();
  for (i = 0; i < loops; i++)
    if (ST_GetEx(&v, buf, &saved) != 1 || saved != slot ||
        ST_SetEx(saved, &v, &value) != 1) exit(1);
  getset = elapsed(t);
  v.slen = 0;
  if (ST_Kill(&v)) exit(1);
  ST_SymDet(1, slots);
  puts("nodes,iterations,hot_get_s,hot_getset_s");
  printf("%d,%d,%.6f,%.6f\n", nodes, loops, get, getset);
}

int main(int argc, char **argv)
{
  ST_Init();
  if (argc > 1 && !strcmp(argv[1], "hot"))
  {
    bench_hot();
    return 0;
  }
  puts("nodes,set_s,get_s,query_s,kill_s");
  if (argc > 1)
    bench(atoi(argv[1]));
  else
  {
    bench(1000);
    bench(10000);
    bench(30000);
  }
  return 0;
}
