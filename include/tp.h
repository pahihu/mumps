// File: mumps/include/tp.h
//
// Transaction processing (TSTART, TCOMMIT, TROLLBACK, TRESTART)
//
// All state is private to the job. Nothing here is in shared memory, except
// systab->tpgate (see database/db_tp.c).

#ifndef _MUMPS_TP_H_
#define _MUMPS_TP_H_

#define TP_MAXFAILS     3                       // conflicts before serial mode
// TRESTARTs of a transaction: default and highest ^$SYSTEM("TP_MAXRESTARTS")
#define TP_MAXRESTARTS  1000
#define TP_MAXREAD      (1 << 20)               // blocks read by a transaction

#define TP_LOC_VALUE    0                       // old value (or undefined)
#define TP_LOC_CREATE   1                       // variable did not exist

extern int tp_level;                            // $TLEVEL
extern int tp_restarts;                         // $TRESTART
extern u_int tp_epoch;                          // attempt number
extern int tp_nolog;                            // local undo log suspended

// runtime/runtime_tp.c
short TP_Start(long asp, long ssp, long savasp, long savssp, int infor,
               u_char *pc);                     // TSTART
short TP_Commit(void);                          // 0 ok, 1 restart, <0 error
short TP_RollbackTo(int level);                 // TROLLBACK n, 0 < n < $TL
short TP_Restart(int conflict, long *asp, long *ssp, long *savasp,
                 long *savssp, int *infor, u_char **pc);
void TP_Rollback(void);                         // TROLLBACK, undo and end
void TP_Abort(void);                            // job exit: release everything
void TP_Forget(void);                           // fork child: it is not ours
int TP_AtStartFrame(void);                      // cur_do is the TSTART frame
short TP_LocLog(const var_u *name, u_int bind, const u_char *key, int klen,
                int kind, int hasold, const u_char *val, int vlen);
void TP_NoteNew(void *newtab);                  // NEW done in a transaction
void TP_NoteRestore(void *newtab);              // and undone
int TP_Hidden(int stindex, u_int bind, void **loc);     // ST_locdata
u_int TP_Binding(int stindex);                  // last NEW of a slot, or 0
int TP_Newer(int stindex);                      // NEWed after the savepoint
int TP_HiddenShare(const void *data, short *slot, u_int *bind, int max);

// symbol/symbol_util.c
void ST_TpApply(int kind, const var_u *name, u_int bind, const u_char *key,
                int klen, int hasold, const u_char *val, int vlen);
void ST_TpCreated(int fwd);                     // new data block for a slot

// database/db_tp.c
void TPG_Begin(void);                           // start recording reads
void TPG_Reset(void);                           // drop reads and changes
void TPG_Forget(void);                          // fork child: drop all of it
short TPG_Commit(void);                         // 0 ok, 1 conflict, <0 error
int TPG_Save(void);                             // savepoint, returns a mark
void TPG_Undo(int mark);                        // changes made since then
void TPG_Release(void);                         // no savepoints are left
short TPG_Serial(int on);                       // lock out other writers
void TPG_ReadBlock(int vol, u_int block, u_int64 ver);
short TPG_Intercept(void);                      // 1 yes, 0 no, -1 remote volume
int TPG_Conflicted(void);                       // read inconsistent data
short TPG_Set(cstring *data);                   // the following work on db_var
short TPG_Kill(int what);
short TPG_Get(u_char *buf, int *handled);
short TPG_Data(u_char *buf, cstring *dat);
short TPG_Order(u_char *buf, int dir, cstring *dat);
short TPG_Query(mvar *var, u_char *buf, int dir, int flags, cstring *dat);
extern int tp_repl_held;                        // commit holds SEM_REPL

#endif                                          // !_MUMPS_TP_H_
