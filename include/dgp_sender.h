// Journal based replication to OPTIONAL replicas
#ifndef _MUMPS_DGP_SENDER_H_
#define _MUMPS_DGP_SENDER_H_

#define DGP_RPOS        38      // ask the replica's journal position
#define DGP_RAPPLY      40      // apply a journal record

// values of repltab.status
#define REPL_OFF        0       // disabled
#define REPL_CONNECT    1       // connecting
#define REPL_SYNC       2       // catching up
#define REPL_CURRENT    3       // nothing left to send
#define REPL_DOWN       4       // no answer
#define REPL_RESYNC     5       // updates are missing: restore and restart
#define REPL_ERROR      6       // replica returned an error

// DGP_RAPPLY data: this header, then the source VOL name, the journal file
// name (both zero terminated), the global reference and the data
typedef struct ATTR_PACKED REPLAPPLY
{ u_int   srcid;                // primary's system ID
  long long epoch;              // replica run this was meant for
  u_char  action;               // JRN_SET, JRN_KILL or 0: position only
  u_char  what;                 // KILL type
  u_char  cascaded;             // forward further ?
  u_char  vlen;                 // VOL name length, incl. zero
  unsigned long long id;        // journal ID ...
  unsigned long long off;       // ... and offset after this record
  u_short flen;                 // journal file name length, incl. zero
  u_short rlen;                 // reference length
  u_short dlen;                 // data length
} replapply;

int   ReplSender_Start(void);                           // fork the sender
short DGP_ReplPosition(DGPRequest *req, DGPReply *rep); // replica side
short DGP_ReplApply(DGPRequest *req, DGPReply *rep);    // replica side
short Repl_EndPosition(int vol, repljpos *pos);         // end of the journal
short Repl_BackupPosition(int vol, repljpos *pos);      // after last BACKUP

#endif
