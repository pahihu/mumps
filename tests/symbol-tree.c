// Exercise local-array balancing, replacement, traversal and lifetime.
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "mumps.h"
#include "symbol.h"
#include "init.h"
#include "proto.h"
#include "error.h"

#define N 1024
static unsigned char present[N];
static unsigned value[N];
static cstring input, output;
static u_char buf[MAX_STR_LEN + 1];
static jobtab_t job;
static uint32_t rng = 0x12345678;

static uint32_t random32(void)
{
  rng ^= rng << 13;
  rng ^= rng >> 17;
  rng ^= rng << 5;
  return rng;
}

static mvar var(const char *name, int n, int sub)
{
  mvar v = {0};
  strcpy((char *)v.name.var_cu, name);
  v.uci = UCI_IS_LOCALVAR;
  v.nsubs = 255;
  if (n >= 0)
  {
    input.len = snprintf((char *)input.buf, sizeof(input.buf), "%d", n);
    v.slen = UTIL_Key_BuildEx(&v, &input, v.key);
  }
  if (sub >= 0)
  {
    input.len = snprintf((char *)input.buf, sizeof(input.buf), "%d", sub);
    v.slen += UTIL_Key_BuildEx(&v, &input, v.key + v.slen);
  }
  return v;
}

static void put(mvar *v, unsigned number)
{
  input.len = snprintf((char *)input.buf, sizeof(input.buf), "%u", number);
  assert(ST_Set(v, &input) == input.len);
}

static ST_depend *root(const char *name)
{
  mvar v = var(name, -1, -1);
  int pos = ST_Locate(&v.name.var_xu);
  return pos < 0 || !symtab[pos].data ? NULL : symtab[pos].data->dep_root;
}

// Check all five RB invariants, parent links, sorted keys, exact count.
static int check_node(ST_depend *node, ST_depend *parent,
                      ST_depend *min, ST_depend *max, unsigned *count)
{
  int left, right;
  if (!node) return 1;
  assert(node->parent == parent);
  assert(!min || UTIL_Key_KeyCmp(min->bytes, node->bytes,
                                 min->keylen, node->keylen) < 0);
  assert(!max || UTIL_Key_KeyCmp(node->bytes, max->bytes,
                                 node->keylen, max->keylen) < 0);
  if (node->red)
  {
    assert(!node->child[0] || !node->child[0]->red);
    assert(!node->child[1] || !node->child[1]->red);
  }
  ++*count;
  left = check_node(node->child[0], node, min, node, count);
  right = check_node(node->child[1], node, node, max, count);
  assert(left == right);
  return left + !node->red;
}

static void check_tree(unsigned expected)
{
  ST_depend *r = root("x");
  unsigned count = 0;
  assert(!r || !r->red);
  check_node(r, NULL, NULL, NULL, &count);
  assert(count == expected);
}

static void check_values(void)
{
  int i, prev = -1;
  mvar v = var("x", -1, -1);
  for (i = 0; i < N; ++i)
  {
    mvar key = var("x", i, -1);
    int ret = ST_Get(&key, buf);
    if (present[i])
    {
      assert(ret >= 0 && strtoul((char *)buf, NULL, 10) == value[i]);
      assert(ST_QueryD(&v, buf) >= 0);
      assert(v.slen == key.slen && !memcmp(v.key, key.key, v.slen));
      assert(strtoul((char *)buf, NULL, 10) == value[i]);
      if (prev >= 0)
      {
        mvar p = var("x", prev, -1);
        assert(ST_Order(&p, buf, 1) > 0 && atoi((char *)buf) == i);
        assert(ST_Order(&key, buf, -1) > 0 && atoi((char *)buf) == prev);
      }
      prev = i;
    }
    else assert(ret == -ERRM6);
  }
  assert(ST_QueryD(&v, buf) < 0);
}

int main(void)
{
  unsigned count = 0, i, j;
  mvar v;
  ST_Init();
  partab.jobtab = &job;
  job.cur_do = 1;

  // Sorted insertion followed by reverse deletion exercises both rotations.
  for (i = 0; i < N; i++)
  {
    v = var("x", i, -1);
    put(&v, i);
    present[i] = 1;
    value[i] = i;
    check_tree(++count);
  }
  check_values();
  for (i = N; i-- > 0;)
  {
    v = var("x", i, -1);
    assert(ST_Kill(&v) == 0);
    present[i] = 0;
    check_tree(--count);
  }
  // Random insertion, replacement and deletion, invariant check after each.
  for (i = 0; i < 30000; ++i)
  {
    j = random32() % N;
    v = var("x", j, -1);
    if (random32() & 1)
    {
      value[j] = random32();
      put(&v, value[j]);
      if (!present[j]) ++count;
      present[j] = 1;
    }
    else
    {
      assert(ST_Kill(&v) == 0);
      if (present[j]) --count;
      present[j] = 0;
    }
    check_tree(count);
    if (i % 1000 == 0 && count) check_values();
  }
  check_values();
  v = var("x", -1, -1);
  assert(ST_Kill(&v) == 0);
  check_tree(0);

  // Sparse parent, value + descendants, KVALUE/KSUBS, prefix range boundaries.
  for (i = 0; i < 3; ++i)
    for (j = 0; j < N; ++j)
    {
      v = var("x", i, j);
      put(&v, j);
    }
  v = var("x", 1, -1);
  assert(ST_Data(&v, buf) == 2 && !strcmp((char *)buf, "10"));
  put(&v, 123);
  assert(ST_DataEx(&v, buf, &output) == 2 && !strcmp((char *)buf, "11"));
  assert(output.len == 3 && !memcmp(output.buf, "123", 3));
  assert(ST_Order(&v, buf, 1) == 1 && buf[0] == '2');
  assert(ST_KillEx(&v, KILL_VAL) == 0);
  check_tree(3 * N);
  put(&v, 456);
  assert(ST_KillEx(&v, KILL_SUBS) == 0);
  check_tree(2 * N + 1);
  assert(ST_Data(&v, buf) == 1 && buf[0] == '1');
  assert(ST_Kill(&v) == 0);
  check_tree(2 * N);

  // NEW swaps only the data root; restoring must free the temporary tree.
  v = var("x", -1, -1);
  assert(ST_New(1, &v.name) == 0);
  check_tree(0);
  v = var("x", 77, 88);
  put(&v, 1234);
  check_tree(1);
  ST_Restore((ST_newtab *)job.dostk[job.cur_do].newtab);
  check_tree(2 * N);

  // Exclusive NEW leaves x alone, but discards a newly created local.
  v = var("x", -1, -1);
  assert(ST_NewAll(1, &v.name) == 0);
  check_tree(2 * N);
  {
    mvar temp = var("temp", 1, 2);
    put(&temp, 42);
    assert(root("temp"));
    ST_Restore((ST_newtab *)job.dostk[job.cur_do].newtab);
    assert(!root("temp"));
  }
  check_tree(2 * N);

  // Argumentless NEW saves the complete original array and restores it.
  assert(ST_NewAll(0, NULL) == 0);
  check_tree(0);
  v = var("x", 5, 6);
  put(&v, 7);
  check_tree(1);
  ST_Restore((ST_newtab *)job.dostk[job.cur_do].newtab);
  check_tree(2 * N);

  // Alias shares the same tree; a scalar resize must keep aliases attached.
  v = var("x", -1, -1);
  {
    mvar alias = var("alias", -1, -1);
    short xpos = ST_Locate(&v.name.var_xu);
    short apos = ST_Create(&alias.name.var_xu);
    symtab[apos].data = symtab[xpos].data;
    symtab[apos].data->attach++;
    input.len = 16000;
    memset(input.buf, 'z', input.len);
    input.buf[input.len] = 0;
    assert(ST_Set(&alias, &input) == input.len);
    assert(symtab[apos].data == symtab[xpos].data);
    assert(ST_Get(&v, buf) == 16000);
    alias = var("alias", 0, 0);
    put(&alias, 9999);
    v = var("x", 0, 0);
    assert(ST_Get(&v, buf) == 4 && !strcmp((char *)buf, "9999"));
    assert(ST_Kill(&alias) == 0 && ST_Get(&v, buf) == -ERRM6);
    check_tree(2 * N - 1);
    // Detach the synthetic alias before freeing the remaining owner.
    --symtab[apos].data->attach;
    symtab[apos].data = NULL;
    alias = var("alias", -1, -1);
    assert(ST_Kill(&alias) == 0);
  }
  v = var("x", -1, -1);
  assert(ST_Kill(&v) == 0);
  check_tree(0);
  assert(ST_Storage() == ST_MAX);
  puts("LOCAL RED-BLACK TREE PASS");
  return 0;
}
