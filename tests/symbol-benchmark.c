// Standalone benchmark of SET, GET, QUERY and KILL of local arrays.
// Compatible with the original list-backed stable branch as well.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "mumps.h"
#include "init.h"
#include "proto.h"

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

int main(int argc, char **argv)
{
  ST_Init();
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
