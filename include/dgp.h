#ifndef _MUMPS_DGP_H_
#define _MUMPS_DGP_H_

#include <unistd.h>
#include <stdint.h>
#include <arpa/inet.h>					// for ntoh() stuff

#include "mumps.h"

#if !defined(htonll) || !defined(ntohll)
uint64_t HToNLL(uint64_t hostlonglong);
uint64_t NToHLL(uint64_t netlonglong);
#define htonll	HToNLL
#define ntohll	NToHLL
#endif


// Both ends check it. Change it when an older system would misread a message.
// 1: stable branch (and development-on-stable before the check)
// 2: version checked, batches
// 3: request tags of the DGP link, LOCKs in batches
// 4: transactions on remote volumes
// 5: leaf blocks for the remote cache
#define DGP_VERSION	 5

#define DGP_ERR	 	 0
#define DGP_LOKV	 2	/* L ^GLB 	*/
#define DGP_ULOK	 4	/* L     	*/
#define DGP_ZALL	 6	/* L +^GLB 	*/
#define DGP_ZDAL	 8	/* L -^GLB	*/
#define DGP_GETV	10	/* $G(^GLB)	*/
#define DGP_SETV	12	/* S ^GLB=VAL	*/
#define DGP_KILV	14	/* K ^GLB	*/
#define DGP_ORDV	16	/* $O(^GLB[,DIR[,VAR]]) */
#define DGP_QRYV	18	/* $Q(^GLB[,DIR[,VAR]]) */
#define DGP_DATV	20	/* $D(^GLB[,VAR])	*/
#define DGP_ZINC	22	/* $ZINCREMENT(^GLB,DAT) */

#define DGP_SRV		26	/* normal response */
#define DGP_SER		28	/* error response, only status is sent */
#define DGP_PING        30      /* system id */
#define DGP_RSTA        32      /* replication start */
#define DGP_REND        34      /* replication end   */

#define DGP_SYNC        36      /* pipeline probe */

/* Several requests of different JOBs in one message (DGP link). After the
   header follow entries of [u_int id][u_int len][len bytes of a message]; the
   reply has the same form, with the ids of the requests. */
#define DGP_BATCH       42

/* Transactions, see db_tp.c. DGP_TXRD reads a node for a transaction.
   DGP_TXCM validates the reads of a transaction and applies its changes; it
   is longer than msglen can tell, so its length follows the header. */
#define DGP_BLKV        48      /* leaf block, see db_rbuf.c */
#define DGP_TXRD        44
#define DGP_TXCM        46
#define DGP_TXMAX       (768 * 1024)    /* DGP_TXCM, below NN_RCVMAXSIZE */
#define DGP_F_VALIDATE  1               /* DGP_TXCM: do not apply */
#define DGP_TX_OK       0               /* DGP_TXCM replies */
#define DGP_TX_CHANGED  1               /* what was read is not there now */
#define DGP_TX_BUSY     2               /* the commit gate is taken */
#define DGP_LINK_DEF    1       /* link: server daemons used */
#define DGP_WINDOW_DEF  2       /* link: data messages under way */
#define DGP_WINDOW_MAX  16
#define DGP_BATCH_MAX   24      /* entries, stays below NN_RCVMAXSIZE (1MB) */
#define DGP_BATCH_BYTES (sizeof(DGPHeader) + DGP_BATCH_MAX * \
                (2 * sizeof(u_int) + sizeof(DGPRequest) + sizeof(DGPTag)))
#define DGP_ISLOCK(c)   ((DGP_LOKV == (c)) || (DGP_ULOK == (c)) || \
                         (DGP_ZALL == (c)) || (DGP_ZDAL == (c)))
#define DGP_BATCHABLE(c) (DGP_ISLOCK(c) || (DGP_GETV == (c)) || \
                          (DGP_SETV == (c)) || (DGP_KILV == (c)) || \
                          (DGP_ORDV == (c)) || (DGP_QRYV == (c)) || \
                          (DGP_DATV == (c)) || (DGP_ZINC == (c)) || \
                          (DGP_BLKV == (c)))
// requests which must not be applied a second time
#define DGP_ONCE(c)     ((DGP_SETV == (c)) || (DGP_KILV == (c)) || \
                         (DGP_ZINC == (c)) || (DGP_ZALL == (c)) || \
                         (DGP_ZDAL == (c)))

#define DGP_MNTV	64	/* mount remote VOL */

#define DGP_F_RDAT	128	/* request data for ORDV/QRYV/DATV */
#define DGP_F_PREV	 64	/* reverse direction for ORDV/QRYV  */
#define DGP_F_NOUCI      32     /* original var didn't had UCI */
#define DGP_F_NOVOL      16     /* original var didn't had VOL */
#define DGP_F_CASD        8     /* cascaded replication */
#define DGP_F_PIPE        4     /* pipelined SET/KILL, see dgp_pipe.c */

/* NB. vvv--- same encoding as in mumps.h ---vvv */ 
#define DGP_F_KSUBS	  2	/* KSUBSCRIPTS ^GLB */
#define DGP_F_KVAL	  1	/* KVALUE ^GLB */
#define DGP_F_KALL	(DGP_F_KSUBS+DGP_F_KVAL)	/* K ^GLB */

#define DGP_SYSJOB	(0x0FF000 + systab->dgpID)
#define DGP_SYSID(x)	(((x)-1)/MAX_JOB)
#define DGP_MAX_LOCKTO          60
#define DGP_MAX_ROUAGE	        60
#define DGP_MAX_REPCLNTO        60
#define DGP_DEF_REPCLNTO        10
#define DGP_MAX_REPSRVTO        60
#define DGP_RESTARTTO	         5
#define DGP_DEF_RECVTO	        60	// client receive timeout [s]

#define DGP_REPL_DISCONNECTED   -1
#define DGP_REPL_BROKEN         -2

#define ATTR_PACKED	__attribute__ ((__packed__))

typedef struct ATTR_PACKED DGPDATA
{ short len;
  u_char  buf[32768];
} DGPData;

typedef struct ATTR_PACKED DGPHEADER
{ u_char  code;			/* message code */
  u_char  version;		/* DGP version */
  u_int   remjob;		/* client remote JOB number,
				     OR JOB parameter for LOCK commands,
				     OR server PID */
  u_char  hdrlen;		/* length of the header */
  u_char  msgflag;		/* message flags */
  u_short msglen;		/* length of message including header */
} DGPHeader;

typedef struct ATTR_PACKED DGPREQUEST
{ DGPHeader header;
  DGPData   data;
  u_char    buf[1024];
} DGPRequest;

typedef struct ATTR_PACKED DGPREPLY
{ DGPHeader header;
  DGPData   data;
  u_char    buf[1024];
} DGPReply;

/* Appended by the DGP link to a DGP_ONCE() request, after msglen bytes. The
   server repeats its reply if it has applied (link, seq) of the JOB already.
   Network byte order. */
typedef struct ATTR_PACKED DGPTAG
{ u_int   link;                 /* the link process, never 0 */
  u_int   seq;                  /* its number of the request */
  u_short resent;               /* 0, or seconds since first sent + 1 */
} DGPTag;

#define DGP_HAUSNUMERO  4096

const char *DGP_StrError(int err);
short DGP_ErrNo(void);

short DGP_GetConnectionURL(const char* uri, char *buf);
short DGP_GetRemoteVOL(const char *uri, char *buf);
const char* DGP_GetServerURL(const char* base_url, int port);
short DGP_Connect(int vol);
short DGP_Disconnect(int vol);

short DGP_Translate(trantab *tt, mvar *var, cstring *varstr);

short DGP_MkRequest(DGPRequest *req,
		    u_char code,
		    u_char flag,
		    mvar *var,
		    short len,
		    const u_char *buf);

short DGP_MkRequestStr(DGPRequest *req,
		    u_char code,
		    u_char flag,
		    cstring *varstr,
		    short len,
		    const u_char *buf);

short DGP_MkLockRequest(DGPRequest *req,
		    u_char code,
		    int count,
		    const cstring *list,
		    int job);

void DGP_MkError(DGPReply *rep, short s);
void DGP_MkValue(DGPReply *rep, short len, const u_char *buf);
void DGP_MkStatus(DGPReply *rep, short s);

void DGP_AppendValue(DGPReply *rep, short len, const u_char *buf);
short DGP_GetValue(DGPReply *rep, u_char *buf);

short DGP_Dialog(int vol, DGPRequest *req, DGPReply *rep);

void  DGP_MsgDump(const char* fn, int dosend, DGPHeader *header, short status, int sock);


short DGP_ReplConnect(int i, int p_getsysid);
short DGP_ReplSYSID(int i);
short DGP_ReplPing(int i);
short DGP_ReplPingSend(int i);
short DGP_ReplPingRecv(int i);
short DGP_ReplStart(int i);
short DGP_ReplEnd(int i);
short DGP_ReplDisconnect(int i);
short DGP_PipeUpdate(int vol, DGPRequest *req);
// send a DGP_TXCM: 0 answered, 1 sent but no answer, <0 not sent
short DGP_TxDialog(int vol, u_char *msg, int len, DGPReply *rep);
void DGP_TxClose(int vol);
// server side, in db_tp.c
short TPG_ServerRead(DGPRequest *req, DGPReply *rep);
void TPG_ServerCommit(u_char *msg, int len, DGPReply *rep);
int DGP_LinkDialog(int vol, DGPRequest *req, DGPReply *rep, short *status);
int DGP_LinkWorkers(void);
short DGP_LinkSet(int n);
short DGP_LinkStart(int n);
void DGP_PipeClose(int vol);
void DGP_CloseSockets(void);                            // before fork()
short DGP_ReplDialog(int i, DGPRequest *req, DGPReply *rep);
short DGP_ReplDialogSend(int i, DGPRequest *req);
short DGP_ReplDialogRecv(int i, DGPReply *rep);

#endif
