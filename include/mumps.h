// File: mumps/include/mumps.h
//
// module MUMPS header file - standard includes

/*      Copyright (c) 1999 - 2016
 *      Raymond Douglas Newman.  All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 * 3. Neither the name of Raymond Douglas Newman nor the names of the
 *    contributors may be used to endorse or promote products derived from
 *    this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDER AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF
 * THE POSSIBILITY OF SUCH DAMAGE.
 *
 */

// sizeof() for structures added 23 Sep 2013.  NOTE: will change with changes
// to constant defs and the sizeof() info below will not be updated - rdn

#ifndef _MUMPS_MUMPS_H_                         // only do this once
#define _MUMPS_MUMPS_H_

#if defined(__linux) && !defined(MV1_SHSEM)
#define MV1_OSSEM
#endif

#ifdef MV1_OSSEM
# undef MV1_SHSEM
# define MEM_BARRIER    __sync_synchronize()
#else
# define MV1_SHSEM      1
# define MEM_BARRIER    __sync_synchronize()
#endif

#ifdef MV1_CKIT
# include <ck_ring.h>
#endif

// #define MV1_PROFILE     1

#include <stdint.h>
#ifdef __APPLE__
#include <sys/types.h>                          // u_char, u_int, ... for all includers
#endif
#ifdef MV1_SHSEM
# ifdef MV1_CKIT
#  include "usync_ck.h"
# else
#  include "usync_mv1.h"
# endif
#else
# define inter_add   __sync_add_and_fetch
#endif

#ifndef VOLATILE
# define VOLATILE
#endif

#define __ALIGNED__
#define __PACKED__	__attribute__ ((__packed__))

//** general constant definitions ***/

#define FALSE           0                       // nicer than using 0
#define TRUE            1                       // or 1

#define MUMPS_MAGIC     4155766917U             // seems unique
#define MUMPS_SYSTEM    50                      // MDC assigned number
#define MAX_MAP_CHUNKS	32			// 32 * 32 4K blocks for map
#define MAP_CHUNK	(4*1024)		// map is written in 4K chunks
#define MAX_MAP_BYTES	(MAX_MAP_CHUNKS * 32 * MAP_CHUNK) // 4MB for now
#define MAX_DATABASE_BLKS 2147483647            // max of 2**31-1 for now
#define VERSION_MAJOR   2026                    // Major version number
#define VERSION_MINOR   1                       // Minor version number
#define VERSION_TEST	0                       // Test version number
#define VERSION_EXT     "NP"                    // Neil. Pappalardo
#define KBYTE           ((size_t) 1024)         // 1024
#define MBYTE           ((size_t) 1048576)      // 1024*1024
#define DAEMONS         10                      // Jobs per daemon
#define MIN_DAEMONS     2                       // minimum of these
#define MAX_DAEMONS     10                      // maximum of these
#define MAX_NET_DAEMONS	10			// maximum of these
#ifdef  __APPLE__
#define PRVGRP          80                      // admin in OSX
#else
#define PRVGRP          0                       // Priv group FreeBSD and linux
#endif                                          // darwin

#define MAX_INT_DIGITS	9                       // can be an int at 9
#define DEFAULT_PREC    12                      // number of decimal places
#define MAX_NUM_BYTES	63                      // max size of a number
#define MAX_STR_LEN     32767                   // max size of a string
#define MAX_ECODE       1024                    // max len for $ECODE
#define MAX_NAME_BYTES  32                      // max len for names
#define MAX_SUBSCRIPTS  63                      // max no. of subscripts
#define DEFAULT_ZMINSPACE 1024                  // Min. space for Compress
#define DEFAULT_GBSYNC  300                     // Global Buffer Sync in sec
#define DEFAULT_IDXLOC  1                       // Compile indexed locals

#define SECDAY          86400                   // seconds per day ($H)
#define YRADJ           47117                   // days from 1 Jan 1841 to 1970

#define UCIS            64                      // always 64

// KeyCmp outputs
#define KEQUAL           0                      // outputs for..
#define K2_LESSER        1                      // .. KeyCmp function
#define K2_GREATER      -1                      // ***
#define KNOTEQUAL        2

#define MAX_DO_FRAMES   256                     // maximum permitted do_frame
#define STM1_FRAME	MAX_DO_FRAMES-1             // where $ST(-1) data goes
#define MAX_SEQ_IO      16                      // maximum sequential io chans
#define MAX_SEQ_NAME	256                     // max file name size
#define MAX_SEQ_OUT     6                       // max output terminator size
#define MAX_DKEY_LEN	16                      // max $KEY seq stored
#define MAX_IN_BUF	256			// max input buffer length
#define MAX_OUT_BUF	4096			// max output buffer length
#define SQ_FREE		0                       // SQ_Chan->type - free
#define SQ_FILE		1                       // SQ_Chan->type - disk file
#define SQ_TCP		2                       // SQ_Chan->type - tcpip
#define SQ_PIPE		3                       // SQ_Chan->type - local pipe
#define SQ_TERM		4                       // SQ_Chan->type - device
#define SQ_LF		-1                      // WRITE !
#define SQ_FF		-2                      // WRITE #

#define SQ_USE_ECHO     1                       // turn echo on
#define SQ_USE_NOECHO	2                       // turn echo off
#define SQ_USE_ESCAPE	4                       // turn escape on
#define SQ_USE_NOESCAPE	16                      // turn escape off
#define SQ_USE_DISCON	128                     // disconnect client from sock
#define SQ_USE_DELNONE	256                     // no delete function
#define SQ_USE_DEL8     512                     // use backspace as delete
#define SQ_USE_DEL127	1024                    // use delete as delete
#define SQ_USE_DELBOTH	2048                    // use both as delete
#define SQ_CONTROLC     4096                    // enable control c trapping
#define SQ_NOCONTROLC	8192                    // no control c trap, ignore it
#define SQ_CONTROLT     16384                   // enable control t status
#define SQ_NOCONTROLT	32768                   // disable control t status

#define IN_TERMS_SIZE   32                      // Input Terminator Array size

#define MIN_GBD		(40)                    // minumum number GBDs

#define MINRESTTIME	          10		// min. daemon rest time
#define DEFAULT_MAXRESTTIME	1000		// max. daemon rest time

#define VOLLAB_DIRTY	(1U<<31)		// volume label dirty

// Note the following three MUST be a power of 2 as they are masks for &
#define GBD_HASH        32768                   // hash size for global buffers
#define NUM_DIRTY       16384                   // max queued dirty chains
#define NUM_GARB        16384                   // max queued garbage blocks
#define GBD_HASH_SEED   0xBEEFCACEU             // hash seed for GBD
#define GBD_BUCKET(i)   (((i) ^ GBD_HASH_SEED) & (GBD_HASH - 1))

#define RBD_HASH        1023                    // hash size for routine names
#define GBD_FREE        GBD_HASH                // head of GBD free list

#define DB_VER          (3+(MAX_NAME_BYTES-8)*256)  // database version

// Global flags (from Global Directory) follow
#define GL_JOURNAL      1                       // Journal global flag
#define GL_TOP_DEFINED	2                       // Top node of global defined
#define GL_STAMP        4                       // Automatic stamp subscript
#define GL_FLAGS        7

#define LOCKTAB_SIZE    1024                    // 1kb per job
#define UCI_IS_LOCALVAR	255                     // for struct mvar
#define VAR_UNDEFINED	-1                      // undefined variable

#define MAX_ASTK        256                     // max depth of astk
#define MAX_SSTK        MBYTE                   // max string stack (1 MB)
#define MAX_ISTK        32768                   // max indirect stack

// Do frame types - negative numbers are error codes
#define TYPE_RUN        1                       // normal mumps startup
#define TYPE_JOB        2                       // got jobbed [0] only
#define TYPE_DO         3                       // DO
#define TYPE_EXTRINSIC	4                       // Extrinsic
#define TYPE_XECUTE     5                       // execute

#define DO_FLAG_TEST	1                       // $TEST value (0/1)
#define DO_FLAG_ATT     2                       // sym attach done
#define DO_FLAG_FOR     4                       // called from a FOR (infor)
#define DO_FLAG_ERROR	8                       // this is an error frame

// Signals we do something with (see jobtab->trap).  (Add as required)
#define SIG_HUP         1                       // SIGHUP	(ERR Z66)
#define SIG_CC          (1 << 2)                // control c signal (sigint)
#define SIG_QUIT        (1 << 3)                // SIGQUIT	(HALT)
#define SIG_TERM        (1 << 15)               // SIGTERM	(HALT)
#define SIG_STOP        (1 << 17)               // SIGSTOP	(HALT)
#define SIG_WS          (1 << 28)               // window size changes (ignore)
#define SIG_CT          (1 << 29)               // control t signal (siginfo)
#define SIG_U1          (1 << 30)               // user signal 1 (ERR Z67)
#define SIG_U2          (1 << 31)               // user signal 2 (ERR Z68)
// Unknown signals generate error Z69

#define MAX_JOB                 4096            // max number of jobs
#define MAX_VOL             	16              // max number of vols
#define VOL_FILENAME_MAX	256             // max chars in stored filename
//#define JNL_FILENAME_MAX	226             // max chars in journal filenam
#define JNL_FILENAME_MAX   (234-MAX_NAME_BYTES) // max chars in journal filenam
#define MAX_REPLICAS		16		// max number of replica envs

#define VOL_PROTECT		128		// VOL is protected
#define VOL_RDONLY		64		// VOL is read-only

#define BKP_FULL		0		// FULL backup
#define BKP_CUMULATIVE		1		// CUMULATIVE backup
#define BKP_SERIAL		2		// SERIAL backup
#define BKPLAST			BKP_SERIAL

// systab->historic bit flag meanings
#define	HISTORIC_EOK		1               // E syntax flag
#define HISTORIC_OFFOK		2               // GO/DO with offset OK
#define HISTORIC_DNOK		4               // $NEXT OK runtime/runtime_ssvn

// Semaphore defines
// Semaphores are setup with a value equal to systab->maxjob
// A read takes one semaphore unit
// A write takes systab->maxjob units

#define SEM_SYS         0                       // Systab Semaphore
#define SEM_LOCK        1                       // Lock Table Semaphore
#define SEM_ROU         2                       // routine buffers
#define SEM_WD          3                       // write daemons
#define SEM_REPL        4                       // job replication order
#define SEM_GLOBAL      5                       // global database module

#define SEM_MAX         (SEM_GLOBAL + MAX_VOL) // total number of these

#define KILL_VAL        1                       // kill only value
#define KILL_SUBS       2                       // kill only subscripts
#define KILL_ALL        (KILL_VAL + KILL_SUBS)  // kill all

#if defined(__sun__) || defined(__NetBSD__)
union semun {
        int             val;            /* value for SETVAL */
        struct semid_ds *buf;           /* buffer for IPC_STAT & IPC_SET */
        unsigned short  *array;         /* array for GETALL & SETALL */
};
typedef union semun semun_t;

#endif

#define MAX_TRANTAB	        512             // total number of entries+1
#define MAX_TRANTAB_HASH        (2 * MAX_TRANTAB)
#define TRANTAB_HASH_MASK       (MAX_TRANTAB_HASH - 1)

#define DGP_MAX_SYSTEMS         256

typedef unsigned long long      u_int64;        // unix unsigned quadword

//typedef u_int64 chr_q;                        // our quadword special
typedef struct __PACKED__ CHR_X
{
  u_char buf[MAX_NAME_BYTES];
} chr_x;                                        // our variable length special

typedef union __PACKED__ VAR_U 			// get at this two ways
{ chr_x var_xu;                                 // variable name (quadword)
  u_char var_cu[MAX_NAME_BYTES];                // variable name (as char[])
} var_u;                                        // variable name union

typedef struct __PACKED__ CSTRING 		// our string type
{ short len;                                    // length of it
  u_char buf[MAX_STR_LEN+1];                    // and the content
} cstring;                                      // end counted string

#define MV1_SUBSPOS     1

typedef struct __PACKED__ GVAR                  // ^[UCI,VOL]VAR
{ var_u name;                                   // variable name
  u_char volset;                                // volset number
  u_char uci;                                   // uci#
} gvar;

typedef struct __PACKED__ MVAR 			// subscripted MUMPS var
{ var_u name;                                   // variable name
  u_char volset;                                // volset number
  u_char uci;                                   // uci# -> 255 = local var
#ifdef MV1_SUBSPOS
  u_char nsubs;                                 // no. of subscripts
  u_char subspos[MAX_SUBSCRIPTS+1];             // subscript positions
#endif
  u_char slen;                                  // subs (key) length
  u_char key[256];                              // the subs (key) - allow for 0
} mvar;                                         // end MUMPS subs var

typedef struct __PACKED__ SIMPLE_MVAR
{ var_u name;                                   // variable name
  u_char volset;                                // volset number
  u_char uci;                                   // uci# -> 255 = local var
  u_char slen;                                  // subs (key) length
  u_char key[256];                              // the subs (key) - allow for 0
} simple_mvar;

typedef struct GLOREF_T
{ simple_mvar svar;				// global reference
  u_int block;					// block no.
  u_int blkver_lo;				// block version
  u_int blkver_hi;
  int Index;					// position
} gloref_t;

#define SIMPLE_MVAR_SIZE (sizeof(var_u) + 3*sizeof(u_char) + 2*sizeof(u_char))

#ifdef MV1_SUBSPOS
#define MVAR_SIZE    	(SIMPLE_MVAR_SIZE + sizeof(u_char)*(MAX_SUBSCRIPTS+1+1))
#else
#define MVAR_SIZE	SIMPLE_MVAR_SIZE
#endif
						// sizeof(mvar) = 267
//** common memory structures ***/

typedef struct __PACKED__ UCI_TAB
{ var_u name;                                   // uci name
  u_int global;                                 // ptr to global directory
} uci_tab;                                      // define the uci table

// A shared-memory reference is a byte offset from the attaching process's
// systab. Zero and the small GBD state markers retain their original values.
// The pointer member supplies a type to typeof only; never read/write it.
#define SHM_REF(T) union { uintptr_t offset; T type; }
#define SHM_GET(ref) ((__typeof__((ref).type)) ShmDecode((ref).offset))
#define SHM_SET(ref, ptr) do { \
  __typeof__((ref).type) shm_value_ = (ptr); \
  (ref).offset = ShmEncode((uintptr_t)shm_value_); \
} while (0)

typedef union __ALIGNED__ DATA_UNION           // diff types of msg data
{ SHM_REF(struct GBD *) gbddata_ref;                          // a gbd pointer
  u_int intdata;                                // or an integer (block number)
} msg_data;                                     // end data msg union

#define WD_WRITE	0
#define WD_NET		1

typedef struct __ALIGNED__ WD_TAB              // write daemon table
{ int pid;                                      // the wd's pid
  int type;					// 0 - write, 1 - network
  VOLATILE int doing;                           // what we are doing
  VOLATILE msg_data currmsg;                    // the current gbd */block#
} wdtab_struct;                                 // end write daemon structure

typedef struct __PACKED__ LABEL_BLOCK
{ u_int magic;                                  // mumps magic number
  u_int max_block;                              // maximum block number
  int header_bytes;                             // bytes in label/map
  int block_size;                               // bytes per data block
  VOLATILE var_u volnam;                        // volume name
  						//   (MAX_NAME_BYTES bytes)
  short db_ver;                                 // database version
  u_char journal_available;                     // jrnl turned on at startup
  u_char journal_requested;                     // && journal_available = ON
  VOLATILE u_char clean;                        // clean dismount flag
  char journal_file[JNL_FILENAME_MAX + 1];      // journal file name
  uci_tab uci[UCIS];                            // current ucis (at 256!!!)
  VOLATILE u_int64 txid;                        // TX id
  VOLATILE u_char bkprevno;                    	// Backup Revision No.
} label_block;         				// define the label block
						// sizeof(label_block) = 1024
#if MAX_NAME_BYTES == 8
#define SIZEOF_LABEL_BLOCK	1024            // (sizeof(label_block)+1023)
                                                //      / 1024
#else
#define SIZEOF_LABEL_BLOCK	4096
#endif

typedef struct __ALIGNED__ DB_STAT
{ u_int dbget;                                  // Global Gets
  u_int dbset;                                  // Global Sets
  u_int dbkil;                                  // Global Kills
  u_int dbdat;                                  // Global $DATAs
  u_int dbord;                                  // Global $ORDERs
  u_int dbqry;                                  // Global $QUERYs

  u_int lasttry;                                // Search Last Tries
  u_int lastok;                                 // Search Last Successes

  u_int lastwttry;                              // Write Last Tries
  u_int lastwtok;                               // Write Last Successes
  u_int eventcnt;                               // Event Count

  u_int logrd;                                  // Logical Block Reads
  u_int phyrd;                                  // Physical Block Reads

  u_int logwt;                                  // Logical Block Writes
  u_int phywt;                                  // Physical Block Writes

  u_int blkalloc;                               // Block Allocates
  u_int blkdeall;                               // Block Deallocates
  u_int blkreorg;                               // Block Reorganizes
  u_int diskerrors;                             // Disk write errors
  u_int dqstall;                                // No. of dirtyQ stalls
  u_int gqstall;                                // No. of garbQ stalls
  u_int gbwait;                                 // No. of waits for Get_GBD()
  u_int gbswait;                                // No. of waits for Get_GBDs()
  u_int rdwait;                                 // No. of waits for read()
  u_int lckwait;                                // No. of wait for LOCK
  u_int brdwait;                                // No. of waits for block LCK_SH
  u_int bwrwait;                                // No. of waits for block LCK_EX
} db_stat;                                      // database statistics

typedef struct MSEM_STAT
{
  u_int tryfailed_count;                        // no. of failed try locks
  u_int backoff_time;                           // usecs exp backoff time
  u_int held_time;                              // usecs to held the lock
  u_int held_count;                             // no. of times held
  u_int semop_time;
} sem_stat;

struct GBD;                                     // defined in "db_util.h"
struct RBD;                                     // see compile.h

typedef struct __ALIGNED__ VOL_DEF
{ SHM_REF(VOLATILE label_block *) vollab_ref;                 // ptr to volset label block
  SHM_REF(void *) map_ref;                                    // start of map area
  SHM_REF(VOLATILE void *) first_free_ref;                    // first word with free bits
  SHM_REF(u_char *) chgmap_ref;				// start of change map
  VOLATILE u_int blkchanged;			// no. of changed blocks
  VOLATILE int track_changes;			// track chg (chgmap/nchanged)
  SHM_REF(struct GBD *) gbd_hash_ref[GBD_HASH+1];             // gbd hash table
  SHM_REF(struct GBD *) gbd_head_ref;                         // head of global buffer desc
  int num_gbd;                                  // number of global buffers
  int hash_start;                               // GBD search starts here
  SHM_REF(void *) global_buf_ref;                             // start of global buffers
  SHM_REF(void *) zero_block_ref;                             // empty block in memory
  SHM_REF(struct RBD *) rbd_hash_ref[RBD_HASH+1];             // head of routine buffer desc
  SHM_REF(void *) rbd_head_ref;                               // head of routine buffer desc
  SHM_REF(void *) rbd_end_ref;                                // first addr past routine area
  int num_of_daemons;                           // number of daemons
  int num_of_net_daemons;			// number of network daemons
  wdtab_struct wd_tab[MAX_DAEMONS + MAX_NET_DAEMONS];// wr/net daemon info table
  VOLATILE int dismount_flag;                   // flag to indicate dismounting
  VOLATILE u_int map_dirty_flag;                // set if map is dirty
  VOLATILE int flags;				// flags: protected, read-only
  VOLATILE int writelock;                       // MUMPS write lock
  VOLATILE int bkprunning;			// backup running
  u_int upto;                                   // validating map up-to block
  int shm_id;                                   // GBD share mem id
#ifdef MV1_CKIT
  ck_ring_t dirtyQ;
  ck_ring_buffer_t dirtyQBuffer[NUM_DIRTY];     // dirty queue (for daemons)
  ck_ring_t garbQ;
  ck_ring_buffer_t garbQBuffer[NUM_GARB];       // garbage queue (for daemons)
  ck_ring_t rogbdQ;
#else
  SHM_REF(struct GBD *) dirtyQ_ref[NUM_DIRTY];                // dirty que (for daemons)
  VOLATILE int dirtyQw;                         // write ptr for dirty que
  VOLATILE int dirtyQr;                         // read ptr for dirty que
  u_int garbQ[NUM_GARB];                        // garbage que (for daemons)
  VOLATILE int garbQw;                          // write ptr for garbage que
  VOLATILE int garbQr;                          // read ptr for garbage que
#endif
  int syncjrn;                                  // fsync() jrn file
  VOLATILE u_int jrnbufsize;                    // current jrn buffer size
  u_int   jrnbufcap;                            // jrn buffer capacity
  SHM_REF(u_char *) jrnbuf_ref;                               // jrn buffer
  VOLATILE off_t jrn_next;                      // next free offset in jrn file
  VOLATILE time_t lastdojrn;                    // last DoJournal() time
  VOLATILE u_char jnl_seq;			// jrn sequence
  SHM_REF(u_int *) last_blk_used_ref;                         // actually setup for real jobs
  SHM_REF(u_int *) last_idx_used_ref;				//   same
  SHM_REF(u_int *) last_blk_written_ref;                      //   same
  size_t volset_size;                           // shared memory size of vol_def
  int gmb;                                      // global buffer cache in MB
  int jkb;                                      // jrn buffer cache in KB
  int gbsync;                                   // global buffer sync in sec
  char file_name[VOL_FILENAME_MAX];             // absolute pathname of volfile
  u_char local_name[MAX_NAME_BYTES];		// local VOL name for remote VOL
  u_char remote_vollab[SIZEOF_LABEL_BLOCK];	// remote VOL label
  u_char remote_sysid;                          // its system ID, for LOCKs
  db_stat stats;                                // database statistics
  u_int map_chunks[MAX_MAP_CHUNKS];		// bitmap for dirty map blocks in 4K chunks
} vol_def;                                      // end of volume def
						// sizeof(vol_def) = 57948

typedef struct __ALIGNED__ DO_FRAME
{ SHM_REF(u_char *) routine_ref;                // RBD or owner-only XECUTE source
  u_char *pc;                                   // owner-only current mumps pc
  short *symbol;                                // process space sym ptrs
  u_char *newtab;                               // process space new table
  u_char *endlin;                               // owner-only ENDLIN address
  var_u rounam;                                 // routine name
  u_char vol;                                   // rou source vol set #
  u_char uci;                                   // rou source uci #
  u_short line_num;                             // current routine line#
  u_char estack;                                // current estack offset
  u_char type;                                  // see TYPE_??? def
  u_char level;                                 // current argless do level
  u_char flags;                                 // flags for this frame
  long savasp;                                  // saved asp
  long savssp;                                  // saved ssp
  long asp;                                     // entry asp
  long ssp;                                     // entry ssp
  long isp;                                     // entry indirect pointer
} do_frame;            				// do frame
						// sizeof(do_frame) = 96

// *** SEQIO specific *** //

typedef struct __ALIGNED__ FORKTAB
{ int job_no;
  int pid;
} forktab;

typedef struct __ALIGNED__ SERVERTAB
{ int slots;
  int taken;
  int cid;
  u_char name[MAX_SEQ_NAME];
  forktab *forked;                              // owner-only heap pointer
} servertab;

typedef struct __ALIGNED__ SQ_CHAN
{ u_char type;                                  // type of device
  u_char options;                               // type specific options
  u_char mode;                                  // how object is opened
  int fid;                                      // os supplied file id

  servertab s;

  u_short dx;                                   // $X
  u_short dy;                                   // $Y
  u_char name[MAX_SEQ_NAME];                    // name of what was opened
  short dkey_len;                               // $KEY length stored
  u_char dkey[MAX_DKEY_LEN+1];                  // stored $KEY (null term)
  short out_len;                                // length of output terminator
  u_char out_term[MAX_SEQ_OUT];                 // the output terminator
  u_char in_terms[IN_TERMS_SIZE];               // input terminator bit mask
  int    in_terms_crlf;                         // Input Terminator is CRLF
  u_char inbuf[MAX_IN_BUF];			// Input buffer
  int    ninbuf;				// Input buffer length
  int    inpos;					// Input buffer read position
  u_char outbuf[MAX_OUT_BUF];			// Output buffer
  int    outpos;				// Output buffer write position
  var_u nmspace;                                // routine for namespace
} SQ_Chan;                                      // define the $I stuf

// *** End SEQIO specific *** //

typedef struct __ALIGNED__ JOBTAB
{ int pid;                                      // O/S PID (0 if unused)
  int cur_do;	                             	// current do frame addr
  u_int commands;                               // commands executed
  u_int grefs;                                  // global references
  u_int last_block_flags[MAX_VOL];              // journal etc of last db block
  u_int last_written_flags[MAX_VOL];            // last written db blk flags
  short error_frame;                            // frame error happened in
  short etrap_at;                               // where $ET was invoked
  int trap;                                     // outstanding traps
  int attention;                                // do something
  short async_error;                            // async erors
  uid_t user;                                   // user number
  short priv;                                   // privs this job
  short precision;                              // decimal precision
  u_char io;                                    // current io index
  u_char test;                                  // current $TEST (0/1)
  u_char uci;                                   // current uci number
  u_char vol;                                   // current volset number
  u_char luci;                                  // current lock uci number
  u_char lvol;                                  // current lock volset number
  u_char ruci;                                  // current rou uci number
  u_char rvol;                                  // current rou volset number
  mvar last_ref;                                // $REFERENCE
  u_char zjuDATA_len;                           // ZJournalUser_data length
  u_char zjuDATA[256];                          // ZJournalUser_data
  short start_len;                              // length start data
  u_char start_dh[14];                          // store start time here
  do_frame dostk[MAX_DO_FRAMES];                // the do stack
  SQ_Chan seqio[MAX_SEQ_IO];                    // sequential io stuf
  SHM_REF(struct GBD *) view_ref[MAX_VOL];                    // locked view buffers
} jobtab_t;            				// define jobtab
						// sizeof(jobtab) = 21939

typedef struct __ALIGNED__ LOCKTAB             // internal lock tables
{ SHM_REF(struct LOCKTAB *) fwd_link_ref;                     // point at next one
  int size;                                     // how many bytes
  int job;                                      // int job (-1 = free)
  short lock_count;                             // how many times locked by job
  short byte_count;                             // size of following reference
  u_char vol;                                   // vol number
  u_char uci;                                   // uci number (255 = local)
  var_u name;                                   // var name
  u_char key[256];                              // and the key
} locktab;             				// define locktab

typedef struct __PACKED__ TTENTRY               // trantab entry
{ uint32_t from_h;                              // hash value
  var_u  from_global;                           // from global
  u_char from_vol;                              //   volumeset#
  u_char from_uci;                              //   uci#
  var_u  to_global;                             // to global
  u_char to_vol;                                //   volumeset#
                                                //       0 - rtn.spec
                                                //     255 - not translated
  u_char to_uci;                                //   uci#
  u_char to_var[128];                           // global name
  u_char to_var_len;                            // global namek length
} ttentry;             				// define trantab entry

typedef struct __PACKED__ THENTRY               // trantab hash entry
{ int    tti;                                   // tab[] index
  uint32_t from_h;                              // hash value
  var_u  from_global;                           // from global
  u_char from_vol;                              //      volumeset#
  u_char from_uci;                              //      uci#
} thentry;                                      // define tranhash entry

typedef struct __ALIGNED__ TRANTAB              // define trantab
{ int ntab;                                     // max ttentry used
  ttentry tab[MAX_TRANTAB];                     // translation tables
  thentry hash[MAX_TRANTAB_HASH];               // trantab hash
} trantab;

typedef struct __ALIGNED__ REPLJPOS            // place in a journal
{ unsigned long long id;                        // journal ID
  off_t off;                                    // offset
  char file[VOL_FILENAME_MAX];                  // journal file
} repljpos;

typedef struct __ALIGNED__ REPLTAB
{ char connection[VOL_FILENAME_MAX];		// connection URL in nanomsg fmt
  int  cascaded;			        // cascaded?
  int  enabled;                                 // enabled?
  trantab tt;                                   // replica TRANTAB
  int  optional;                                // replicate from the journal
  int  gen;                                     // bumped on settings change
  int  status;                                  // REPL_xxx
  int  override[MAX_VOL];                       // use startpos, not replica's
  repljpos startpos[MAX_VOL];                   // where to start a new replica
  repljpos ackpos[MAX_VOL];                     // what the replica stored
} repltab;

typedef struct __ALIGNED__ SYSTAB              // system tables
{ uintptr_t shm_magic;                         // shared layout identifier
  uint32_t shm_abi;                            // shared structure configuration
  size_t vol_offset;                           // offset of contiguous volume descriptors
  int maxjob;                                   // maximum jobs permitted
  int sem_id;                                   // GBD semaphore id
  int historic;                                 // Enn, tag+off, $NEXT etc
  int precision;                                // decimal precision
  int TranVAR;                                  // also translate ^VAR
  trantab tt;                                   // trantab
  uid_t start_user;                             // he's priv too
  SHM_REF(void *) lockstart_ref;                              // head of lock table
  size_t locksize;                              // how many bytes
  SHM_REF(locktab *) lockhead_ref;                            // head of used locks
  SHM_REF(locktab *) lockfree_ref;                            // head of lock free space
  size_t addoff;                                // off from systab to add buff
  size_t addsize;                               // add buff size
  VOLATILE u_int64 TxId;                        // TX id
  VOLATILE int ZMinSpace;                       // Min. Space for Compress()
  VOLATILE int ZotData;                         // Kill zeroes data blocks
  VOLATILE int ZRestTime;			// Current daemon rest time
  VOLATILE int ZMaxRestTime;			// Maximum daemon rest time
  u_char dgpURL[64];				// DGP URL base
  int dgpPORT;					// DGP port base
  int dgpSNDTO;                                 // DGP send timeout
  int dgpRCVTO;                                 // DGP receive timeout
  int tpMAXRESTARTS;                            // TRESTARTs allowed, 0: none
  u_short dgpID;				// DGP system ID
  u_char dgpLOCKTO;				// DGP LOCK timeout (0-60)
  u_char dgpULOK;				// DGP local ULOK in progress
  u_char dgpROUAGE;                             // DGP remote routine age (0-60)
  int dgpREPCLNTO;                              // DGP repl. cln timeout (0-60)
  int dgpREPSRVTO;                              // DGP repl. srv timeout (0-60)
  int dgpDUMPMSG;                               // DGP message dump
  int dgp_repl_clients[MAX_REPLICAS];           // DGP repl. client system IDs
  time_t dgp_repl_lastclnchk[MAX_REPLICAS];     // DGP repl. server-side
                                                //   last client check
  u_char dgp_repl_servers[DGP_MAX_SYSTEMS];     // DGP repl. servers connected
  time_t dgp_repl_lastsrvchk[DGP_MAX_SYSTEMS];  // DGP repl. client-side
                                                //   last server check
  VOLATILE time_t dgpRESTART;			// DGP RESTART phase timeout
  int dgpSTART[MAX_JOB];			// client: MV1_PIDs (0-4096)
  int numcpu2;                                  // number of CPUs x 2
  time_t Mtime;
#ifdef MV1_SHSEM
  LATCH_T shsem[SEM_GLOBAL];                    // shared semaphores
  RWLOCK_T glorw[MAX_VOL];
#endif
  VOLATILE u_int delaywt;                       // delay WRITEs
  long long repl_epoch;                         // identifies this run
  int crashed;                                  // not dismounted properly
                                                // (vol->upto gets cleared)
  repltab replicas[MAX_REPLICAS];		// database replicas
  char bkpfile[VOL_FILENAME_MAX];		// backup file name
  u_int bkpvolmask;				// backup VOL mask 
						//   OR volume index to restore
  int bkptyp;					// backup type
  // values: 0 - FULL, 1 - CUMULATIVE, 2 - SERIAL
  char rstfile[VOL_FILENAME_MAX];		// file to restore
  u_int locbufTO;				// timeout (low 15 bits), generation
  size_t rbuf_off;                              // remote cache, 0 none
  int compidxloc;                               // compile indexed locals
  int dgpLINKID;                                // DGP link shm id, -1 none
  int dgpBATCH;                                 // DGP link max. batch size
  int dgpWINDOW;                                // DGP link messages under way
  VOLATILE u_int tpgate;                        // PID committing a transaction
} systab_struct;                                // end of systab
                                                // Followed by jobtab.
						// sizeof(systab_struct) = 256

extern systab_struct *systab;
extern jobtab_t *shm_jobs;                      // process-local address
extern vol_def *shm_vols[MAX_VOL];              // process-local addresses
#define SHM_MAGIC ((uintptr_t)0x4d563252U)       // MV2 relocatable layout

// Owner-only data (local GBD memory and XECUTE source) can also use
// these accessors: unsigned arithmetic round-trips the private address in
// its owner. No other process may decode such references. Stored-routine
// references, in contrast, are decoded by dead-job cleanup in any process.
static inline uintptr_t ShmEncode(uintptr_t ptr)
{ return ptr <= 5 ? ptr : ptr - (uintptr_t)systab; }

static inline uintptr_t ShmDecode(uintptr_t ref)
{ return ref <= 5 ? ref : ref + (uintptr_t)systab; }

extern sem_stat semtab[2*SEM_MAX];
extern int sem_id;                              // global semaphore id


// MUMPS time
#define MTIME(x)        systab->Mtime           // updated by daemon 0

//** process memory structures ***/
//** PARTAB definitions **

#define MAX_LOCBUF	16
#define MAX_LOCBLK	8192

#define LB_DISABLED	0
#define LB_ENABLED	1
#define LB_FILL		2

typedef struct __ALIGNED__ PARTAB              // define the partition table
{ jobtab_t *jobtab;                             // our jobtab entry
  int vol_fds[MAX_VOL];                         // the filedes for the volumes
  int jnl_fds[MAX_VOL];                         // the filedes for journals
  u_char jnl_seq[MAX_VOL];			// the seq. numbers of journals
  int dgp_sock[MAX_VOL];			// DGP sockets for remote VOLs
  int dgp_sock_ep[MAX_VOL];                     // DGP socket endpoints
  int dgp_repl[MAX_REPLICAS];			// DGP sockets for replicas
  int dgp_repl_ep[MAX_REPLICAS];                // DGP repl.socket endpoints
  int dgpREPL_SYSID;                            // DGP remote system ID for msg
  int debug;                                    // debug in progress
  u_char *sstk_start;                           // start of string stack
  u_char *sstk_last;                            // last byte of sstk
  var_u *varlst;                                // var list for compiler
  int checkonly;                                // used by compiler
  u_char **sp;                                  // source ptr for compile
  cstring **lp;                                 // start of the line (ditto)
  int *ln;                                      // line num for $&%ROUCHK()
  cstring *compmsg;                             // last compiler msg
  mvar src_var;                                 // temp space for src mvar
  u_long lastseq;				// last SEQUENCE time
  int lenseq;					// SEQUENCE length
  long long curseq;				// current SEQUENCE value
  simple_mvar seqref;				// last SEQUENCE ref
  u_char *gbd_mem;				// local buffer memory
  int gbd_nlocal;				// no. of local buffers
  char bkpfile[VOL_FILENAME_MAX], rstfile[VOL_FILENAME_MAX];
  u_int bkpvolmask;
  int bkptyp;
  struct GBD *gbd_local;			// local GBD table
  int daemon;                                   // daemon flag
}partab_struct;        				// end of partab type
						// sizeof(partab) = 339

extern partab_struct partab;                    // globalize partab
extern u_char *astk[];                          // address stack
extern u_char sstk[];                           // string stack
extern u_char *mumpspc;                         // mumps prog pointer

#define MV1_PID (partab.jobtab - shm_jobs)


#endif                                          // !_MUMPS_MUMPS_H_

// vim:ts=8:sw=8:et
