#ifndef _MUMPS_RBUF_H_
#define _MUMPS_RBUF_H_
// Shared cache of leaf blocks of remote (DGP) volumes, see db_rbuf.c

#define RB_PASS         (-32000)        // not served: ask the server as usual
#define RB_DEF_MB       8               // mumps -c: size of the area
#define RB_MAX_MB       1024
// ^$SYSTEM("remote_buffer_max_block") [KB]: a DGP reply holds less than 32 KB
#define RB_DEF_BLKKB    8
#define RB_MIN_BLKKB    4
#define RB_MAX_BLKKB    31

void   RB_SetMaxBlock(u_int kb);        // empties the cache
u_int  RB_MaxBlock(void);
void   RB_Create(void *area, size_t size);
void   RB_SetTimeout(u_int ms);         // 0 disables the cache
u_int  RB_Timeout(void);
void   RB_Stats(u_int64 *hits, u_int64 *misses);
void   RB_Floor(void);                  // this job: ignore older entries
void   RB_Written(int vol, const mvar *var, int kill); // var NULL: the volume
void   RB_Drop(int vol, int uci, const var_u *name, const u_char *sub,
               int slen, int kill);      // forget what others may serve
short  RB_Query(int vol, mvar *var, const mvar *ref, u_char *buf, int dir,
                int flags, cstring *dat);
short  RB_TxRead(int vol, mvar *var, int dir, mvar *out, u_char *val,
                 int *found);            // RB_PASS or length of val
short  RB_Get(int vol, mvar *var, u_char *buf);
short  RB_Data(int vol, mvar *var, u_char *buf, cstring *dat);
short  RB_Order(int vol, mvar *var, u_char *buf, int dir, cstring *dat);
// server side: the leaf of var as the reply to DGP_BLKV, returns its length
short  RB_ServerLeaf(mvar *var, const cstring *search, u_char *out);

#endif
