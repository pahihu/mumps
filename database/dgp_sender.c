// Journal based replication to OPTIONAL replicas.
//
// The primary applies and journals an update without waiting. A separate
// process reads the journals and sends the records, one at a time, to each
// optional replica. The replica remembers the position (journal file, ID,
// offset) in ^%REPL, so it continues where it stopped. SET and KILL are
// replayed in journal order, so sending a record again does no harm.

#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <errno.h>
#include <sys/shm.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <arpa/inet.h>

#include "mumps.h"
#include "database.h"
#include "proto.h"
#include "error.h"
#include "dgp.h"
#include "dgp_sender.h"

#ifdef MV1_DGP

#include <nanomsg/nn.h>
#include <nanomsg/reqrep.h>

#define HDR_END   (sizeof(u_int) + sizeof(off_t))       // first record
#define RECMAX    40000                                 // largest record

//-----------------------------------------------------------------------------
// Journal reading

static
unsigned long long JournalID(int fd)                    // 0 - has no ID
{ u_char rec[JRN_CREATE_SIZE];
  jrnrec *jj = (jrnrec *) rec;
  unsigned long long id;

  if (pread(fd, rec, JRN_CREATE_SIZE, HDR_END) != JRN_CREATE_SIZE) return 0;
  if ((jj->action != JRN_CREATE) || (jj->size != JRN_CREATE_SIZE)) return 0;
  bcopy(rec + MIN_JRNREC_SIZE, &id, sizeof(id));
  return id;
}


static
off_t JournalEnd(int vol, int fd, const char *file)     // flushed bytes
{ struct stat sb;

  if (0 == strcmp(file, SHM_GET(shm_vols[vol]->vollab_ref)->journal_file))
    return shm_vols[vol]->jrn_next;
  if (fstat(fd, &sb) < 0) return -1;
  return sb.st_size;
}


// Position after the newest record which is (or will be) in the journal
short Repl_EndPosition(int vol, repljpos *pos)
{ int fd;
  label_block *lab = SHM_GET(shm_vols[vol]->vollab_ref);

  pos->id = 0;
  if ((0 == lab->journal_available) || (0 == lab->journal_file[0]))
    return -1;
  fd = open(lab->journal_file, O_RDONLY);
  if (fd < 0) return -1;
  pos->id = JournalID(fd);
  close(fd);
  strcpy(pos->file, lab->journal_file);
  pos->off = shm_vols[vol]->jrn_next + shm_vols[vol]->jrnbufsize;
  return pos->id ? 0 : -1;
}


// Position after the last BACKUP record of the current journal
short Repl_BackupPosition(int vol, repljpos *pos)
{ int fd;
  off_t off, end;
  u_char rec[MIN_JRNREC_SIZE];
  jrnrec *jj = (jrnrec *) rec;
  off_t found = 0;

  if (Repl_EndPosition(vol, pos) < 0) return -1;
  fd = open(pos->file, O_RDONLY);
  if (fd < 0) return -1;
  end = shm_vols[vol]->jrn_next;
  for (off = HDR_END; off < end; off += (jj->size + 3) & ~3)
  { if ((pread(fd, rec, MIN_JRNREC_SIZE, off) != MIN_JRNREC_SIZE) ||
        (jj->size < MIN_JRNREC_SIZE))
      break;
    if (jj->action == JRN_BACKUP)
      found = off + ((jj->size + 3) & ~3);
  }
  close(fd);
  pos->off = found;
  return found ? 0 : -1;
}


//-----------------------------------------------------------------------------
// Primary side: the sender process

typedef struct SENDER
{ int sock;                             // -1 - not connected
  int gen;                              // settings generation
  int sysid;                            // replica's system ID, 0 - unknown
  int vol;                              // VOL being served
  int busy;                             // waiting for a reply ?
  int asking;                           //   to DGP_RPOS ?
  time_t deadline;                      // for the reply
  time_t retry;                         // don't try before
  time_t checked;                       // last asked the replica
  long long epoch;                      // replica run we are talking to
  int known[MAX_VOL];                   // cursor set ?
  int gap[MAX_VOL];                     // updates missing
  int moved[MAX_VOL];                   // skipped records worth telling
  repljpos cur[MAX_VOL];                // next record to read
  repljpos acked[MAX_VOL];              // what the replica has stored
  repljpos next;                        // cursor after the pending record
} sender;

static sender snd[MAX_REPLICAS];
static DGPRequest sreq;
static DGPReply srep;
static u_char rec[RECMAX];


static
void SenderClose(int i, int status)
{ if (snd[i].sock >= 0) nn_close(snd[i].sock);
  snd[i].sock = -1;
  snd[i].sysid = 0;
  snd[i].busy = 0;
  bzero(snd[i].known, sizeof(snd[i].known));    // ask the replica again
  bzero(snd[i].gap, sizeof(snd[i].gap));
  snd[i].retry = MTIME(0) + 1;
  systab->replicas[i].status = status;
}


static
int Timeout(void)
{ return (systab->dgpREPCLNTO > 0) ? systab->dgpREPCLNTO : DGP_DEF_REPCLNTO;
}


// Send 'len' bytes of data already in sreq.data.buf
static
int SenderSend(int i, u_char code, int len)
{ int msglen = sizeof(DGPHeader) + sizeof(short) + len;

  sreq.header.code    = code;
  sreq.header.version = DGP_VERSION;
  sreq.header.remjob  = htonl(systab->dgpID * MAX_JOB);
  sreq.header.hdrlen  = sizeof(DGPHeader);
  sreq.header.msgflag = 0;
  sreq.header.msglen  = htons(msglen);
  sreq.data.len       = htons(len);
  if (nn_send(snd[i].sock, &sreq, msglen, NN_DONTWAIT) < 0)
    return -1;                                  // not (yet) connected
  snd[i].busy = 1;
  snd[i].asking = (code == DGP_RPOS);
  if (code == DGP_RPOS) snd[i].checked = MTIME(0);
  snd[i].deadline = MTIME(0) + Timeout();
  return 0;
}


// Send the record with its new position, or just the position (action 0)
static
int SendApply(int i, u_char action, u_char what,
              const u_char *ref, int rlen, const u_char *data, int dlen)
{ replapply *a = (replapply *) &sreq.data.buf[0];
  u_char *p = (u_char *) (a + 1);
  int v = snd[i].vol;
  repljpos *to = &snd[i].next;

  if (sizeof(replapply) + MAX_NAME_BYTES + 1 + strlen(to->file) + 1 +
      rlen + dlen > sizeof(sreq.data.buf) + sizeof(sreq.buf))
  { snd[i].gap[v] = 1;
    systab->replicas[i].status = REPL_RESYNC;
    return -2;
  }
  a->srcid = systab->dgpID;
  a->epoch = snd[i].epoch;
  a->action = action;
  a->what = what;
  a->cascaded = systab->replicas[i].cascaded;
  a->vlen = UTIL_Cat_VarU(p, &SHM_GET(shm_vols[v]->vollab_ref)->volnam) + 1;
  p[a->vlen - 1] = '\0';
  p += a->vlen;
  a->id = to->id;
  a->off = to->off;
  a->flen = strlen(to->file) + 1;
  bcopy(to->file, p, a->flen);
  p += a->flen;
  a->rlen = rlen;
  bcopy(ref, p, rlen);
  p += rlen;
  a->dlen = dlen;
  bcopy(data, p, dlen);
  p += dlen;
  return SenderSend(i, DGP_RAPPLY, p - &sreq.data.buf[0]);
}


static
void SenderReply(int i)
{ int bytes, v = snd[i].vol;
  short len;

  bytes = nn_recv(snd[i].sock, &srep, sizeof(srep), NN_DONTWAIT);
  if (bytes < 0)
  { if (MTIME(0) > snd[i].deadline)
      SenderClose(i, REPL_DOWN);
    return;
  }
  snd[i].busy = 0;
  len = ntohs(srep.data.len);
  if (srep.header.code != DGP_SRV)
  { fprintf(stderr, "replica %d: error %d\r\n", i + 1, len);
    SenderClose(i, REPL_ERROR);
    return;
  }
  if (snd[i].asking)                            // "sysid epoch [id offset epoch file]"
  { repljpos pos = systab->replicas[i].startpos[v];
    repljpos stored;
    long long off;
    int n;

    srep.data.buf[len] = '\0';
    n = sscanf((char *) srep.data.buf, "%d %lld %llu %lld %*d %255[^\n]",
                &snd[i].sysid, &snd[i].epoch, &stored.id, &off, stored.file);
    n--;                                        // not counting the epoch
    stored.off = off;
    if ((0 == systab->replicas[i].override[v]) && strstr((char *) srep.data.buf,
                                                        " lost"))
      pos.id = 0;                               // the replica crashed: RESYNC
    else if ((n == 4) && (0 == systab->replicas[i].override[v]))
      pos = stored;
    snd[i].cur[v] = pos;
    snd[i].acked[v] = pos;
    if ((n != 4) || systab->replicas[i].override[v])
      snd[i].acked[v].off = 0;                  // replica has to store it
    snd[i].known[v] = 1;
  }
  else
  { snd[i].cur[v] = snd[i].next;
    snd[i].acked[v] = snd[i].next;
    systab->replicas[i].override[v] = 0;
  }
  systab->replicas[i].ackpos[v] = snd[i].acked[v];
}


// Read the next record at the cursor and send it, when it has to be sent.
// Return: 1 - did something, 0 - caught up
static
int SenderStep(int i)
{ int v = snd[i].vol;
  repljpos *cur = &snd[i].cur[v];
  jrnrec *jj = (jrnrec *) rec;
  int fd, n, skipped = 0;
  off_t end;
  struct stat sb;

  if ((0 == cur->id) || (0 == cur->file[0]))
    goto gap;
  fd = open(cur->file, O_RDONLY);
  if ((fd < 0) || (JournalID(fd) != cur->id))
  { if (fd >= 0) close(fd);
    goto gap;
  }
  end = JournalEnd(v, fd, cur->file);
  if (cur->off > end + shm_vols[v]->jrnbufsize)
  { close(fd);
    goto gap;
  }

  while (skipped < 1000)
  { if (cur->off + (off_t) MIN_JRNREC_SIZE > end)
      break;
    if (pread(fd, rec, MIN_JRNREC_SIZE, cur->off) != MIN_JRNREC_SIZE)
      break;
    n = (jj->size + 3) & ~3;
    if ((jj->size < MIN_JRNREC_SIZE) || (n > RECMAX))
    { close(fd);
      goto gap;
    }
    if (cur->off + jj->size > end)
      break;
    if (pread(fd, rec, jj->size, cur->off) != jj->size)
      break;

    if (jj->action == JRN_GAP)
    { close(fd);
      goto gap;
    }
    if (jj->action == JRN_NEXT)                 // switch journals
    { u_char *p = rec + MIN_JRNREC_SIZE;
      unsigned long long id;
      off_t off;
      bcopy(p, &id, sizeof(id));
      bcopy(p + sizeof(id), &off, sizeof(off));
      cur->id = id;
      cur->off = off;
      snd[i].moved[v] = 1;
      strncpy(cur->file, (char *) p + sizeof(id) + sizeof(off),
                                        sizeof(cur->file) - 1);
      close(fd);
      return 1;
    }

    snd[i].next = *cur;
    snd[i].next.off = cur->off + n;

    if ((jj->action == JRN_SET) || (jj->action == JRN_KILL))
    { u_char *trail = rec + jj->size - JRN_TRAILER;
      u_char origin = trail[1];

      if ((origin != JRN_NOFWD) &&
          ((origin == JRN_LOCAL) || (origin != snd[i].sysid)))
      { mvar var;
        u_char tmp[2048];                       // room for the reference
        cstring *ref = (cstring *) tmp;
        u_char *data = rec;
        int dlen = 0;
        short s;

        bzero(&var, sizeof(var));
        var.name.var_xu = jj->name.var_xu;
        var.volset = v + 1;
        var.uci = jj->uci;
        var.slen = jj->slen;
        bcopy(jj->key, var.key, jj->slen);
        if (jj->action == JRN_SET)
        { cstring *d = (cstring *) (rec + offsetof(jrnrec, key) + jj->slen);
          data = d->buf;
          dlen = d->len;
        }
        if (systab->replicas[i].tt.ntab)        // only the listed globals
          s = DGP_Translate(&systab->replicas[i].tt, &var, ref);
        else
        { s = UTIL_String_Mvar(&var, ref->buf, MAX_SUBSCRIPTS);
          if (s >= 0) ref->len = s;
        }
        if (s >= 0)
        { close(fd);
          n = SendApply(i, jj->action, trail[0], ref->buf, ref->len,
                                                        data, dlen);
          if (n == -2) return 0;                // too large: RESYNC
          if (n < 0)
          { if (MTIME(0) > snd[i].retry + Timeout())
              SenderClose(i, REPL_DOWN);
            return 0;
          }
          return 1;
        }
      }
    }
    // nothing to send. NB. do not report our own position records, two
    // replicas feeding each other would do so for ever
    if (((jj->action == JRN_SET) || (jj->action == JRN_KILL)) &&
        memcmp(&jj->name.var_cu[0], "%REPL\0", 6))
      snd[i].moved[v] = 1;
    *cur = snd[i].next;
    skipped++;
  }
  close(fd);
  if (skipped)
    return 1;
  // an old file which ends without JRN_NEXT: the chain is broken
  if (strcmp(cur->file, SHM_GET(shm_vols[v]->vollab_ref)->journal_file) &&
      (cur->off >= end) && (0 == stat(cur->file, &sb)) &&
      (MTIME(0) > sb.st_mtime + 5))
    goto gap;
  if (snd[i].moved[v] || (0 == snd[i].acked[v].off))
  { snd[i].moved[v] = 0;
    snd[i].next = *cur;                         // let the replica know
    return (SendApply(i, 0, 0, rec, 0, rec, 0) < 0) ? 0 : 1;
  }
  return 0;

gap:
  snd[i].gap[v] = 1;
  systab->replicas[i].status = REPL_RESYNC;
  return 0;
}


static
int SenderRun(int i)                            // Return: 1 - did something
{ repltab *r = &systab->replicas[i];
  sender *s = &snd[i];
  int v, nvol, gaps = 0, did = 0;

  if ((s->gen != r->gen) || (0 == r->enabled) || (0 == r->optional))
  { s->gen = r->gen;
    if (s->sock >= 0) SenderClose(i, REPL_OFF);
    s->retry = 0;
    if (0 == r->enabled) r->status = REPL_OFF;
  }
  if ((0 == r->enabled) || (0 == r->optional))
    return 0;

  if (s->sock < 0)
  { if (MTIME(0) < s->retry) return 0;
    s->sock = nn_socket(AF_SP, NN_REQ);
    if (s->sock < 0) return 0;
    if (nn_connect(s->sock, r->connection) < 0)
    { SenderClose(i, REPL_DOWN);
      return 0;
    }
    s->retry = MTIME(0);
    if (r->status != REPL_DOWN) r->status = REPL_CONNECT;
  }
  if (s->busy)
  { SenderReply(i);
    return !s->busy;
  }

  for (nvol = 0; nvol < MAX_VOL; nvol++)        // round robin over the VOLs
  { v = (s->vol + 1) % MAX_VOL;
    s->vol = v;
    if ((NULL == SHM_GET(shm_vols[v]->vollab_ref)) || shm_vols[v]->local_name[0] ||
        (0 == SHM_GET(shm_vols[v]->vollab_ref)->journal_file[0]))
      continue;
    if (s->gap[v])
    { gaps++;
      continue;
    }
    if (0 == s->known[v])
    { u_char *p = &sreq.data.buf[0];
      int len = sprintf((char *) p, "%d ", systab->dgpID);
      len += UTIL_Cat_VarU(p + len, &SHM_GET(shm_vols[v]->vollab_ref)->volnam);
      if (SenderSend(i, DGP_RPOS, len) < 0)
      { if (MTIME(0) > s->retry + Timeout())
          SenderClose(i, REPL_DOWN);
        return 0;
      }
      return 1;
    }
    did = SenderStep(i);
    if (did || s->busy)
    { if (s->busy || did)
        r->status = REPL_SYNC;
      return did;
    }
    if (s->gap[v]) gaps++;
  }
  if (gaps)
    r->status = REPL_RESYNC;
  else
    r->status = REPL_CURRENT;
  if (MTIME(0) > s->checked + Timeout() / 2)    // idle: is it still there,
  { bzero(s->known, sizeof(s->known));          //   the same run, and not
    bzero(s->gap, sizeof(s->gap));              //   gone ?
  }
  return 0;
}


// Nothing to do right now: wake up as soon as a reply arrives
static
void SenderWait(void)
{ struct nn_pollfd pfd[MAX_REPLICAS];
  int i, n = 0;

  for (i = 0; i < MAX_REPLICAS; i++)
    if ((snd[i].sock >= 0) && snd[i].busy)
    { pfd[n].fd = snd[i].sock;
      pfd[n].events = NN_POLLIN;
      n++;
    }
  if (n)
    nn_poll(pfd, n, 20);
  else
    usleep(20000);
}


static
void SenderMain(void)
{ int i, did;
  pid_t wd = shm_vols[0]->wd_tab[0].pid;

  for (i = 0; i < MAX_REPLICAS; i++)
  { snd[i].sock = -1;
    snd[i].gen = -1;
  }
  for (;;)
  { if (shm_vols[0]->dismount_flag || kill(wd, 0))
      break;
    did = 0;
    for (i = 0; i < MAX_REPLICAS; i++)
    { if (0 == systab->replicas[i].connection[0])
        break;
      did |= SenderRun(i);
    }
    if (!did)
      SenderWait();
  }
  shmdt(systab);
  exit(0);
}


int ReplSender_Start(void)                      // called by init_start
{ int fit, i;
  char logfile[VOL_FILENAME_MAX + 32];
  char *slash;

  fit = ForkIt(-1);
  if (fit > 0) return 0;                        // parent
  if (fit < 0) return errno;

  signal(SIGINT, SIG_IGN);
  partab.daemon = 1;
  partab.jobtab = NULL;
  strcpy(logfile, shm_vols[0]->file_name);
  slash = strrchr(logfile, '/');
  strcpy(slash ? slash + 1 : logfile, "replsender.log");
  if (!freopen("/dev/null", "r", stdin) || !freopen("/dev/null", "w", stdout) ||
      !freopen(logfile, "a", stderr))
    exit(1);
  for (i = 3; i < 64; i++) close(i);
  SenderMain();
  return 0;
}


//-----------------------------------------------------------------------------
// Replica side, called by the network daemon

// Build ^%REPL(srcid,"srcvol") of the first VOL, MGR UCI
static
short PositionVar(mvar *var, int srcid, const char *srcvol)
{ u_char tmp[256];
  cstring *s = (cstring *) tmp;
  u_char vol[MAX_NAME_BYTES + 1], uci[MAX_NAME_BYTES + 1];

  vol[UTIL_Cat_VarU(vol, &SHM_GET(shm_vols[0]->vollab_ref)->volnam)] = '\0';
  uci[UTIL_Cat_VarU(uci, &SHM_GET(shm_vols[0]->vollab_ref)->uci[0].name)] = '\0';
  s->len = sprintf((char *) s->buf, "^[\"%s\",\"%s\"]%%REPL(%d,\"%s\")",
                                        uci, vol, srcid, srcvol);
  return UTIL_MvarFromCStr(s, var);
}


short DGP_ReplPosition(DGPRequest *req, DGPReply *rep)
{ mvar var;
  int srcid;
  char srcvol[MAX_NAME_BYTES + 1];
  u_char val[VOL_FILENAME_MAX + 64];
  int n;
  short s;

  req->data.buf[req->data.len] = '\0';
  if (2 != sscanf((char *) req->data.buf, "%d %32s", &srcid, srcvol))
    return -ERRM38;
  s = PositionVar(&var, srcid, srcvol);
  if (s < 0) return s;
  partab.dgpREPL_SYSID = 0;
  s = DB_Get(&var, &rep->data.buf[0]);
  if ((s == -ERRM6) || (s == -ERRM7)) s = 0;    // never heard of it
  if (s < 0) return s;
  // After a crash the stored position may be ahead of the data (or behind,
  // or gone). Trust only positions written since we started.
  if (systab->crashed && (s > 0))
  { long long epoch = 0;
    rep->data.buf[s] = '\0';
    if ((1 != sscanf((char *) rep->data.buf, "%*u %*u %lld", &epoch)) ||
        (epoch != systab->repl_epoch))
    { cstring *v = (cstring *) val;             // remember it, the next
      v->len = sprintf((char *) v->buf, "lost");//   restart may be clean
      s = DB_Set(&var, v);
      if (s < 0) return s;
      s = 4;
      bcopy("lost", &rep->data.buf[0], s);
    }
  }
  n = sprintf((char *) val, "%d %lld ", systab->dgpID, systab->repl_epoch);
  if (s > VOL_FILENAME_MAX + 32) s = 0;
  bcopy(&rep->data.buf[0], val + n, s);
  DGP_MkValue(rep, n + s, val);
  return 0;
}


short DGP_ReplApply(DGPRequest *req, DGPReply *rep)
{ replapply *a = (replapply *) &req->data.buf[0];
  u_char *srcvol = (u_char *) (a + 1);
  u_char *file = srcvol + a->vlen;
  u_char *ref = file + a->flen;
  u_char *data = ref + a->rlen;
  u_char tmp[sizeof(short) + 2048];
  cstring *str = (cstring *) tmp;
  u_char val[sizeof(short) + VOL_FILENAME_MAX + 64];
  cstring *pos = (cstring *) val;
  static u_char dbuf[sizeof(short) + 32768];
  cstring *d = (cstring *) dbuf;
  mvar var;
  short s = 0;

  if ((a->rlen > 2040) || (a->flen > VOL_FILENAME_MAX))
    return -ERRM38;
  if (a->epoch != systab->repl_epoch)           // we restarted: the sender
    return -(ERRZ85+ERRMLAST);                  //   has to ask again
  if (a->action)
  { str->len = a->rlen;
    bcopy(ref, str->buf, a->rlen);
    str->buf[a->rlen] = '\0';
    s = UTIL_MvarFromCStr(str, &var);
    if (s < 0) return s;
    if ((0 == var.volset) || (0 == var.uci)) return -ERRM26;
    partab.dgpREPL_SYSID = a->cascaded ? a->srcid : 0;
    if (a->action == JRN_SET)
    { d->len = a->dlen;
      bcopy(data, d->buf, a->dlen);
      d->buf[a->dlen] = '\0';
      s = DB_Set(&var, d);
    }
    else if (a->action == JRN_KILL)
      s = DB_KillEx(&var, a->what);
    partab.dgpREPL_SYSID = 0;
    if (s < 0) return s;
  }
  s = PositionVar(&var, a->srcid, (char *) srcvol);
  if (s < 0) return s;
  pos->len = sprintf((char *) pos->buf, "%llu %llu %lld %s",
                        (unsigned long long) a->id,
                        (unsigned long long) a->off,
                        systab->repl_epoch, (char *) file);
  s = DB_Set(&var, pos);
  if (s < 0) return s;
  DGP_MkStatus(rep, 0);
  return 0;
}

#else

short Repl_EndPosition(int vol, repljpos *pos) { return -1; }
short Repl_BackupPosition(int vol, repljpos *pos) { return -1; }

#endif
