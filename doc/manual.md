# A Terse Guide to MUMPS V2

Copyright 2018-2025 Andras Pahi. All rights reserved.

[Foreword](#foreword)

[Features](#features)

[Commands](#commands)

[Functions](#functions)

[Extended functions](#extended-functions)

[Variables](#variables)

[Structured System Variables](#ssvns)

[Limits](#limits)



## Foreword

MUMPS V1 and its derivative MUMPS V2 is small and efficient like a 
Swiss army knife. I do not repeat the MUMPS V1 manual of Ray Newman 
which can be found at `doc/MUMPS.epub`. Beware it is not a pure 
MUMPS-1995 implementation. If you want a MUMPS which does not contain 
implementation specific commands and functions use MV1 or MV1R2. 
In this text MUMPS refers to the MUMPS V2 implementation of the 
language which is based on MUMPS V1.



## Features

### Adaptive daemon rest time

By default MUMPS starts up a write daemon per 10 jobs up to a maximum of
10 write daemons. The MUMPS engine and the daemons are connected by two
queues: the dirty queue and the garbage queue respectively. Each daemon
checks the queues for work to be done. By default each daemon polls the
queues every 1000ms. When you make multiple pages dirty in the global cache
and the queue gets full you need to wait for the next poll time. Here
helps the adaptive rest time, which checks the statistics counters in the 
MUMPS environment and when there are processes waiting for free queue slots
it reduces the poll time. When the load vanishes it increases the poll time
again. To query the current rest time between write daemon polls, query
the *RESTTIME* system parameter. The *MAXRESTTIME* system parameter
controls the maximum poll time.


### Buffered files

In MUMPS files are buffered: the `READ` and `WRITE` commands buffers
their input/output respectively.


### Compressing globals

The *ZMINSPACE* system parameter controls how much space should remain free
in each database block when compressing globals in bytes.
By default there should be 1024 bytes of free space in each 
block. The minimum value is 128 bytes, the maximum is 90%
of the database block size of the first volume.

    SET ^$SYSTEM("ZMINSPACE")=1024 ;Leave 1024 bytes of free space


### Device terminator characters

In a `USE` command you can specify the input terminators with the
`TERMINATOR=$C(n,...)` parameter. The terminators are **not** restricted
to the control characters, any character can be specified.


### Journal buffer

Journaling works using a journal buffer, which gets flushed when full
or at least 1 seconds time is elapsed since the last journal entry.

Journal flushing is performed either synchronously or asynchronously.

When you use synchronous journal buffer flush, the journal file is
fsync()-ed to disk on every buffer flush. When you use asynchronous
journal buffer flush, the journal file is fsync()-ed only by a write
daemon once in every 1 seconds.

The size of the journal buffer can be specified on the command line
when you start up the MUMPS environment. The `-l` switch specifies the
size of the journal buffer in kilobytes. When you specify a positive
number the journal flush will be performed synchronously. When you
specify a negative number the flush will be asynchronous.

Example:

    # 1024KB journal buffer, synchronous buffer flush
    mumps -l 1024 testdb

    # 512KB journal buffer, asynchronous journal flush
    mumps -l -512 testdb


### Journal file change

You do not need to stop the MUMPS environment to change the journal 
file. While the environment is on-line, you can simply change the
journal file.

Example:

    SET ^$SYSTEM("VOL",1,"JOURNAL_FILE")="/path/to/newjrn"


### Journal user extra data

You can attach additional data to the SET and KILL journal records,
if you set the per job `ZJU` subscript.  The contents of the ssvn subscript is
attached to every journal record written.

Example:

    SET ^$JOB($JOB,"ZJU")="UID=42,CLIENT=MOON"


### KILLing data

When you `KILL` globals in the database, MUMPS does not overwrite
the free blocks with zeroes. If you need to ensure that the
previous data is not recoverable from the database blocks, set
the system parameter *ZOTDATA* to 1. By default *ZOTDATA* is
0 which means MUMPS does not zeroes free blocks.

    SET ^$SYSTEM("ZOTDATA")=0 ;Do not zero free blocks
    SET ^$SYSTEM("ZOTDATA")=1 ;Zero every free block


### Translation table

You could map globals with these feature from one volume set/UCI to
another. This is not new, just the implementation is changed. You could
have up to 511 translations in the table.

Setting `^$SYSTEM("TRANVAR")` to non-zero you could map a global 
from every UCI.  For example the following entry will map the `^TMP` 
global from every UCI to the `MGR` UCI.

    SET ^$SYSTEM("TRANTAB",1)="^[""MGR""]TMP=^TMP"
    SET ^$SYSTEM("TRANVAR")=1

By default the value of `^$SYSTEM("TRANVAR") is 0.


### Volume syncing

By default every 300 seconds the contents of each volume is fsync()-ed
to disk. There is a per volume parameter *GLOBAL_BUFFER_SYNC* which
controls the syncing. It contains the number of seconds between volume
syncs. Set to 0 to turn off volume syncing.

    SET ^$SYSTEM("VOL",1,"GLOBAL_BUFFER_SYNC")=180 ;Sync every 3 minutes
    SET ^$SYSTEM("VOL",1,"GLOBAL_BUFFER_SYNC")=0 ;Turn off vol sync


### Maximum volume size

The map block size defines the maximum possible volume size for a single
volume. It's minimum size is the block size of the volume (ie. the volume
file can grow to `8 * block size` blocks). The map block is allocated 
in 4K chunks when the volume is created, with the maximum size of 4MB 
(ie. the maximum volume file size is about 32M blocks). That means you
can have a maximum volume file size of about 128GB using 4KB blocks.


### Multiple volume sets

You can mount up to 16 volume sets in a multi-user MUMPS environment.
The volumes should be mounted in sequence, and cannot be unmounted
individually. Global buffers and journaling is per volume sets.
When you start up the MUMPS environment you should specify the initial
volume set which gets mounted, with additional shared memory space for
the global and journal buffer space of the additional volume sets.

The following command starts the MUMPS environment for 40 jobs with
20MB of global buffer space, 1024KB of journal buffer space with
asynchronous buffer flush for the initial volume set *testdb* and
32MB of additional space for volume mounting.

    mumps -j 40 -g 20 -l -1024 -a 32 testdb

To mount a new volume set, you can simply set the *FILE* parameter for
the next volume to the full path of the database file:

    SET ^$SYSTEM("VOL",2,"FILE")="/home/user/MUMPS/db/user.dat"

You can specify the global buffer size in megabytes and the journal
buffer size for the volume to be mounted before setting the *FILE*
parameter:

    SET ^$SYSTEM("VOL",2,"GLOBAL_BUFFER_SIZE")=8 ;8MB global buffer
    SET ^$SYSTEM("VOL",2,"JOURNAL_BUFFER_SIZE")=-256 ;256KB jnl buffer, async flush
    SET ^$SYSTEM("VOL",2,"FILE")="/home/user/MUMPS/db/app.dat"

Note: the uniqueness of the volume names is not checked.


### Remote volume sets

DGP (Distributed Global Protocol) is not compatible with any MUMPS networking
standards. It uses the [nanomsg library](http://nanomsg.org) and you should
compile the sources with the following additions in the Makefile:

    EXTRA += -DMV1_DGP=1
    LIBS  += -lnanomsg

The server MUMPS system starts network daemons. The maximum number of network
daemons is 10. The connection interface is specified as a transport protocol
base URL in the nanomsg library format and a base port number. Each network
daemon constructs its connection point from the URL and the base port number.

Example:

    mumps -i 1 -n 5 -u tcp://192.168.1.23 -p 2000 datadb

The command above will start the MUMPS environment which ID is 1, with 5 
network daemons, with the following connection point URLs:

    tcp://192.168.1.23:2000
    tcp://192.168.1.23:2001
    tcp://192.168.1.23:2002
    tcp://192.168.1.23:2003
    tcp://192.168.1.23:2004

The client MUMPS systems can mount a volume from a server MUMPS system,
with the following commands:

    SET ^$SYSTEM("VOL",2,"LOCAL_NAME")="AAA"
    SET ^$SYSTEM("VOL",2,"FILE")="tcp://192.168.1.23:2002/BBB"

This commands specify that the local volume "AAA" stands for the remote
volume "BBB" on the remote server. The client will connect using TCP/IP
protocol to the IP address 192.168.1.23 on port 2002. The remote volume 
"BBB" should be local on the server (ie. cannot be a remote volume set).

Using the volume "AAA" on the client system will transfer each database
command to the remote system and the results are coming from there.

Although you can specify a different local name for the remote volume,
the supplied M utilities cannot handle this (like ^%RD, ^%GD etc.)
A simple solution is to keep the mountable remote volume names distinct
and mount them on the clients with the same name as the remote volume
name.

The remote volume label is transferred to the clients, so the clients
can access the same UCIs as on the remote volume. On the clients you can
execute the routines stored on the remote volume. Since the tokenized
routine code is transferred to the client, the server and the client
should have the same word length (32-32bits or 64-64bits) and the same
byte order (eg. you cannot execute routines compiled on an IBM POWER
server on x86_64 clients). In the client environment you should not
compile routines on remote volumes. If you recompile a routine on the
sever the client still executes the old routine. The client on each
routine attach checks the remote routine age in the routine cache, if
it is greater than the system parameter `DGP_ROUTINE_AGE` it will
reload the routine from the server.

Each MUMPS environment participating in a remote environment (either
as a server or client) should have a unique system ID, which should be
specified on the command line, when you start the environment. The
unique system ID is necessary to support remote locking, because each
JOB will get a unique job number which is constructed from the system
ID and the local JOB number.

The maximum number of connected client and server MUMPS environments
is 254.

Timeouts specified on remote LOCKs are not used. Instead the system
parameter `DGP_LOCK_TIMEOUT` is used on the server system to specify a
timeout for the LOCK commands. First the locks are established on the local
system. If they succeed locks are placed on the remote system.

On normal job termination or client MUMPS environment shutdown the remote 
LOCKs are removed for the corresponding job or the client system as a whole.

When a client MUMPS environment is restarted, it removes all remaining
remote LOCKs from the server environments.

When a server MUMPS environment is restarted, the client environments get
notified and the client environments remove all local LOCKs related to
the server MUMPS environment and the corresponding local MUMPS jobs get 
lost remote LOCKs errors.

There is no timeout for sending replies from the server environment
to the client environments. You can set the timeout with the start
parameter `-t`. The timeout parameter is in seconds, -1 means no
timeout. You can query the send timeout value from the system parameter
`DGP_SEND_TIMEOUT`. If the server cannot send a reply to a client, 
the event is logged in the netdaemon log file.

The client environment waits 60 seconds for a server reply. You can
change this with the system parameter `DGP_RECV_TIMEOUT`, in seconds;
-1 means no timeout. A change applies to connections made afterwards. If
no reply arrives in time, the client gets an error; a `SET` or `KILL`
which ended this way may still be applied by the server. Since a server
may hold a `LOCK` for up to its LOCK timeout before it answers, a remote
`LOCK` waits up to 60 seconds longer.


#### DGP link

A client environment starts a process, the link, when it mounts its first
remote volume. It carries the remote requests of all jobs, using the
network daemons of the server: by default one (the port of the volume).
`S ^$SYSTEM("DGP_LINK")=n` makes it use `n` daemons (ports base to
base+n-1, so the server needs at least `n` of them); `0` stops it, and the
jobs then use connections of their own, as they also do during a restart of
the server and when mounting. A link which died is replaced by the next
request of a job, with the same number of daemons (tried every 5 seconds at
most, and meanwhile the jobs connect alone). A link stopped with `0` stays
stopped until `DGP_LINK` is set again.
`SET`, `KILL`, `$ZINCREMENT` and `LOCK` go to the daemon at the port of
the volume, and with `n` over 1 the reads go to the others. Pipelined
updates (`dgp_pipeline`) still use the connections of the jobs. A request
without a reply is sent again after 10 seconds or less. The server
remembers the last write it applied for each job, so a write sent again
is not applied twice. If the server was restarted meanwhile, such a write
gets an error (`Z96`), as it may or may not have been applied.
`LOCK`s are batched too.
Requests of
different jobs which wait for the same server daemon are sent in one
message, at most `^$SYSTEM("DGP_LINK_BATCH")` of them (1 to 24, default
24; 1 turns this off). A server older than this feature does not
understand such messages: upgrade servers first, or set 1. The replies of
a batch are sent together, when its last request is done.
`^$SYSTEM("DGP_LINK_WINDOW")` is the number of such messages under way on
a connection (1 to 16, default 2).
Its log is `dgplink.log`.

Both ends check the DGP protocol version (3). A system with another version,
such as one built from the stable branch, is refused: mounting it or
replicating to it gives `Z97` (NET: DGP version mismatch). A stable-branch
client or primary gets `Z82` or `Z88`, as it has no `Z97` message. Upgrade
all systems which talk to each other together.

### MUMPS environment replicas

This requires the nanomsg library as for the remote volume sets.
You could set upto 16 environment replicas. The journaling phase sends
remote messages on SET and KILL commands to the specified replicas.

If the replica is cascaded, then the replica will send replication
messages too. Any error got from the replica will stop the operation. 
A cascaded replica answers only after its own replicas answered, so the
client timeout has to cover the whole chain.
With the help of cascaded replicas you could configure cascading
replication where a server node replicates globals to client nodes
and any client will be replicated to the server and the other clients.
Beware of loops in the replication configuration.

The replication server sends *PING* messages to the replicas checking
the liveness of the connection. Send and receive timeout could be
specified on replication connections with the system parameter
`DGP_REPCLIENT_TIMEOUT` which denotes the timeout for the replica
(ie. the client) where the replication server sends updates it is
checked on the replication server (default 10 seconds, -1 waits forever
and blocks writes while a replica is down). The system parameter
`DGP_REPSERVER_TIMEOUT` denotes the replication server timeout
which is checked on the replica (ie. the client). The timeouts are
loggen in the netdaemon log files. The replication server sends the
*PING* messages at the rate of half of the `DGP_REPCLIENT_TIMEOUT`
system parameter.

To set replicas issue the following commands:

	SET ^$S("REPLICA",1,"CASCADED")=1
	SET ^$S("REPLICA",1,"CONNECTION")="tcp://192.168.1.23:2000"
	SET ^$S("REPLICA",2,"CASCADED")=0
	SET ^$S("REPLICA",2,"CONNECTION")="tcp://192.168.1.23:3000"

By default all globals are replicated to the replicas. You could
specify a translation table for each replica, if you want to restrict
and/or translate the globals. If a replica has a translation table
then only those globals are replicated which are in the table.

	SET ^$S("REPLICA",2,"TRANTAB",1)="^[""DEV"",""DATA""]REMGLO=^LOCGLO"

The replica should be enabled, to start replicate the globals.

	SET ^$S("REPLICA",2,"ENABLED")=1


### OPTIONAL replicas

A replica is MANDATORY by default: the update waits for it and fails when it
does not answer. An OPTIONAL replica is fed from the journal instead, by a
separate sender process. Writers never wait for it, it may lag behind, and it
catches up after it was down.

    S ^$S("REPLICA",1,"TYPE")="OPTIONAL"    ; before CONNECTION
    S ^$S("REPLICA",1,"CASCADED")=1         ; if it has to forward, likewise
    S ^$S("REPLICA",1,"CONNECTION")="tcp://host:port"
    S ^$S("REPLICA",1,"ENABLED")=1

The primary needs journaling on the volume and on each global, and its journal
file must have been created by this version (journals carry a unique ID). The
replica remembers its position in `^%REPL`. A replica without a position starts
with the updates made after it was enabled. TRANTAB and CASCADED work as for
mandatory replicas. Only local and cascaded updates are sent.

`^$S("REPLICA",n,"STATUS")` is OFF, CONNECTING, SYNCING, CURRENT, DOWN, RESYNC
or ERROR (see `replsender.log` next to the database).
`^$S("REPLICA",n,"POSITION",vol)` is the offset and journal file which the
replica has stored. Journal files are not removed automatically: keep them
until every optional replica has passed them.

RESYNC means that updates are missing: journaling was off, a journal file is
gone or was recreated, or the primary or the replica was not dismounted
properly. Bring the replica up to date from a backup, then set where to start:

    S ^$S("REPLICA",n,"START")="BACKUP"     ; after the last backup record
    S ^$S("REPLICA",n,"START")="END"        ; from now on

A volume restored from a backup keeps the journal file name of the original,
so on the same host use a relative name and a different directory.

Note: if a replica crashes and is restarted and then restarted again cleanly
before the primary reaches it, the loss is not detected.

### Volume states

A volume can be in 4 different states. Normal, write locked, read-only and
protected. When in normal state both read and write access is allowed.
When write locked, then read access is allowed, but writers wait until the 
volume is unlocked. When read-only then no write access is allowed, write 
access returns an error. When protected then no access is allowed, both read 
and write access returns an error. 

	SET ^$S("VOL",1,"WRITELOCK")=1	;write lock
	SET ^$S("VOL",1,"READONLY")=1	;read-only
	SET ^$S("VOL",1,"PROTECTED")=1	;protected


The flags are independent; protection takes precedence over read-only,
which takes precedence over write lock. Clear each flag by setting it to
zero. Setting a write lock repeatedly is harmless. It stops new database
writes, not background flushing of previously accepted writes. State changes
and backups are rejected while a privileged VIEW buffer is held.

### Online backup

While the database is running, one or more local volumes can be backed up.
MUMPS supports three types: `FULL`, `CUMULATIVE` and `SERIAL`.
Full backup saves all allocated blocks and their allocation map, then increments
the volume's `BACKUP_REVISION_NUMBER`. Cumulative backup saves all allocated
blocks whose revision matches the volume revision, together with the complete
allocation map. Serial backup works like cumulative backup but increments
the revision after successful completion. Failed backups do not advance it.

The volume selection is a bitmask: 1 corresponds to volume 1, 2 to volume 2,
4 to volume 3, etc. Archives contain volumes in ascending volume number order.

	SET ^$S("BACKUP_VOLUMES")=5              ;save VOL1 and VOL3
	SET ^$S("BACKUP_TYPE")="FULL"            ;or "CUMULATIVE" or "SERIAL"
	SET ^$S("BACKUP_FILE")="/path/to/backup" ;output backup file

Issue the settings in the same job. They are job-local (defaults: volume 1
and FULL). Setting BACKUP_FILE starts the operation synchronously.
The read-only status `^$S("VOL",n,"BACKUP_RUNNING")` is 1 during backup.

Backup uses a private copy of the allocation bitmap and tracks block changes
while scanning it. It copies current buffers (including queued dirty buffers)
rather than waiting for disk writeback. Subsequent passes copy blocks changed,
allocated or freed during earlier passes. Readers and writers remain enabled;
there is no backup-wide write lock, global write delay or forced queue drain.
When the remaining changed blocks fit in a small bounded tail (256 KiB of
block data), and queued garbage collection has caught up, backup takes the
ordinary selected-volume locks to copy that tail, save the final allocation
maps, publish the archive and advance the revisions. Disk synchronization
during this final step can briefly delay access. There is no pass limit
that forces writers to stop: if changes outpace scanning, convergence can
take longer or fail to occur until the job is cancelled. Existing administrator
write locks and flags are preserved. Manual TRACK_CHANGES must be disabled
before backup; administrative changes to tracking, volume expansion and map
repair are not permitted during backup. The snapshot is consistent at the
database block level, not a transaction spanning multiple independent writes;
coordinate applications that require a transaction-consistent snapshot.

Output is staged in a temporary file in the same directory and replaces the
destination only after the archive has been completely written and synced.
Multipass archives use a distinct format magic and end-of-archive marker.
The last record for each block wins; the final allocation map excludes freed
blocks. Earlier single-pass archives and legacy archives remain readable. The database
disk format is unchanged. Older versions cannot restore new archives; the
archive remains native-format (byte order, database version and time
representation). There is no payload checksum. If the job or machine is
forcibly terminated, restart the environment and take a new full backup before
relying on further incremental backups.

### Volume restore from backup

Restore to an offline file (not mounted in any environment).
`BACKUP_VOLUMES` is the one-based index of the volume in the archive, not a
bitmask. `RESTORE_FILE` is the destination. A full backup creates or replaces
the destination; incremental backups require the matching existing offline
volume. Apply a full backup first, then the desired cumulative backup or
serial backups in revision order. Cumulative restore does not advance the
revision; full and serial restore advance it to the source revision after
backup. Volume name, block geometry and expected revision are checked. The
eight-bit revision wraps, so keep archives in the correct sequence; it is not
a globally unique chain identifier.

	SET ^$S("RESTORE_FILE")="/path/to/volume" ;output volume file
	SET ^$S("BACKUP_VOLUMES")=2               ;restore 2nd volume from backup
	SET ^$S("BACKUP_FILE")="/path/to/backup"  ;input backup file

All settings must be issued in the same job. RESTORE_FILE is cleared after the
operation, or explicitly with an empty string. Restore stages the result in
a temporary file and publishes the complete volume by renaming it over the
destination. The previous file is unchanged if validation or writing fails.
Allow space for a second copy during incremental restore. The restored volume
is marked clean with journaling disabled; configure a new journal if required.
Reopen and run the integrity checker before production use.

Legacy archives can still be read; because they had no end marker, truncation
exactly at a record boundary cannot always be detected for legacy incrementals.
A full archive must contain every allocated block. A new archive must contain
its end marker and no trailing data.

### Routine object size

The maximum routine object size is 64KB. This is independent of the database
block size. The tokenized object code is stored in multiple nodes, if it does
not fit in 90% of the database block size.

The general layout for the multiple node object code storage is:

        ^$ROUTINE("RTN",0)=number of chunks
        ^$ROUTINE("RTN",0,0)=routine object code size
        ^$ROUTINE("RTN",0,1)=object code chunk 1
        ...
        ^$ROUTINE("RTN",0,N)=object code chunk N

### Shared memory address

Each process can attach the MUMPS shared memory segment at a different
virtual address. The kernel chooses the address by default; Linux ASLR
(`kernel.randomize_va_space=2`) can remain enabled, and macOS does not need
a guessed address.

`MV2_SHMAT` (or the legacy spelling `MV1_SHMAT`) can still contain a
hexadecimal preferred address, for example `0x200000000`. It is only an
optional per-process hint: if it is unavailable, the kernel chooses another
address. Unsetting both variables is recommended.

**Upgrade:** Stop every environment cleanly using the old executable before
installing the new executable and relinking MV1API clients. All jobs and
daemons of an environment must use the same compatible shared-memory layout.
The new executable rejects old or incompatible segments rather than trying
to interpret their absolute pointers. Start the existing database files
with the new executable; no database conversion or routine recompilation
is needed.

### MV1API

You can connect to a MUMPS environment with the use of the [MV1 connect API](https://github.com/pahihu/mumps/blob/development/mv1api/mv1api.h) using the
C language binding. It is somewhat similar to the DSM and MSM C APIs. The MUMPS
environment code is not thread-safe, thus do not use MV1 connect API from 
multiple threads. The code is not tested against a multi-volume set environment yet.


### Shared semaphore spin policy

When built with `MV1_SHSEM` (the default on macOS), ordinary global
reader and writer lock acquisition uses CPU-scaled bounded spin/yield
rounds before falling back to blocking acquisition. Explicit
`-DMV1_DEVSYS=1` remains compatible; use `-DMV1_DEVSYS=0` in the
compiler flags and clean rebuild to compare with the former fixed
spin/sleep policy. The OS semaphore backend is unchanged.

This is an acquisition policy only: shared-memory layouts, atomic
lock upgrades, nonblocking backup lock groups and single-job
writer handoff are not changed.

## User defined commands and functions

You could extend the command and function set of MUMPS with
user defined commands and functions. The only restriction is
that you should begin your commands and functions with the *ZZ*
prefix. The bytecode compiler will translate each such command
and function to a call to the corresponding tag in the routine
*%ZZCMD* or *%ZZFN* in the MGR UCI, respectively.

---

`ZZcmd a1:a2...`

Calls `ZZcmd^%ZZCMD(a1,a2...)`. Note the colon in the syntax to
enter multiple parameters for the command.

---

`$ZZfn(a1,a2...)`

Calls `ZZfn^%ZZFN(a1,a2...)`.


## Commands

`H[ANG] expr`

Supports fractional seconds, with millisecond sleep resolution.
Positive delays that cannot be represented in milliseconds generate an error.

---

### KILL commands

`KV[ALUE] glvn,...`

`KV[ALUE] (lvn,...)`

`KS[UBSCRIPTS] glvn,...`

`KS[UBSCRIPTS] (lvn)`

`KVALUE` kills only the value of a global node, but leaves intact
the descendants. `KSUBSCRIPTS` kills only the descendants of a
global node, but leaves the node intact.

### Transactions

`TS[TART]`, `TC[OMMIT]`, `TRO[LLBACK]`, `TRE[START]`, `$TL[EVEL]`, `$TR[ESTART]`

Optimistic transactions. Between the outermost `TSTART` and `TCOMMIT`
global changes are private to the job and visible only to it. `TCOMMIT`
checks, under a commit gate which holds off other writers, that no block read
by the transaction has changed; then the changes are replayed through the
normal `SET`/`KILL` path (journal and replication included). On conflict
the transaction restarts at `TSTART` (`$TRESTART` counts the restarts).
After 3 failed commits the next attempt holds the gate from the start; after
1000 restarts the error Z99 is raised. Local variables set or killed after
`TSTART` are restored automatically on restart and rollback; a variable list
on `TSTART` is accepted and ignored. Nested levels only count `$TLEVEL`;
`TROLLBACK` always rolls back everything, an argument other than 0 gives Z102.
Only whole-node `KILL` of globals is allowed (others give Z101), as is
`QUIT` or `GOTO` to another routine out of the `TSTART` frame. Transactions are
limited by the buffer cache and 64 MB of changes (Z100). The shared memory
layout changed (`systab->tpgate`): restart the environment after upgrading.
See `doc/MUMPS.md`.

---

---

## Extended functions

`$&%FILE(path,"ATIME")`

Returns the last access time for *path* in horolog format.

---

`$&%FILE(path,"MTIME")`

Returns the last modification time for *path* in horolog format.

---

`$&%FILE(path,"CTIME")`

Returns the last time when the file status changed for *path* in horolog format.

---

`$&%E(expr,"H")`

Returns the integer part of the numeric expression as an uppercase
hexadecimal string. The supported range is -2147483648 through 4294967295;
negative integers use their 32-bit unsigned representation. Values outside
that range generate an error. The original spelling `$&E(expr,"H")` is
also supported.

---

`$&%HOST("<client>","NAME")`


Returns the hostname/IP of current remote shell user.


## Functions

With these extensions you can spare an additional global read to get the
value of a global node. It used to be insignificant, for my problems it
is not.

`$D[ATA](glvn[,target])`

Works like `$D[ATA]`, except when a *target* is given it is
set to the value of *glvn* when it has a value. If the node is
undefined or has only descendants, the target is left unchanged.

---

`$O[RDER](glvn[,dir[,target]])`

Works like `$O[RDER]`, but it sets *target* to the value of
the returned node (not the input node), if it has a value. At the end
of traversal or for a node without a value, the target is unchanged.

---

`$Q[UERY](glvn[,dir[,target]])`

Works like `$Q[UERY]`, but it sets *target* to the value of
the returned node, if any. At the end of traversal the target is unchanged.
For all three functions, the target must be an ordinary local or global
variable, not a special variable or SSVN.

---

`$ZINCR[EMENT](glvn[,expr])`

Atomically increments *glvn* by 1, or with the value of
*expr*. If *glvn* is a global and *expr* is `SEQ`, then 
allocates a sequence of numbers to the MUMPS process and
gives back one at a time. An undefined sequence starts at zero. The
local sequence counter must be an integer representable as a signed
64-bit number. Reservations are disjoint between jobs, including forked
jobs, but unused reservations may create gaps. Do not reset or manually
modify a sequence counter while jobs can still hold reserved IDs.

### Object support

`$ZSEND(obj,"tag"[,arg1,arg2...])`

Calls dynamically `tag^class(obj,arg1,arg2...)` in the routine
named `class`.  The value of *obj* should be in the form
*value[@class]*.  Note the class part is optional. When it is
empty it will use `%Object` as the class and hence the routine
name. For more information see README.OOP and see the example
classes in oopex.rsa.

About the example: the root of the hierarchy is the `Animal`
class. There are three subclasses: `Dog`, `Duck` and `Toad`.

Run the `Example^Animal` routine. The subclasses can save and 
load themselves from globals in about 20 lines code.

Every class resides in an M routine which has the same name
as the class. The methods are labels/tags in the routine.
The first parameter of every method is the object instance, which
receives the message (you can call it whatever you want: this, self etc.)
The method parameters follow the instance parameter.

The object instance contains a simple string in the form of
*value@class*. Every class inherits from the `%Object` class.
If you want to specify more superclasses, put a `%Parents`
label in your routine, and after a `;;` separator, list the
superclasses separated by commas.
The inheritance order is from right to left: the rightmost
superclass is searched first, then we are going to the left.

If the method is not found in the class hierarchy, the `%Unknown`
method is called with the object instace, the message name and
the message parameters. For example `%Unknown(SELF,msg,a1,a2,a3)`
if you want to support 3 parameters only. The `msg` parameter
is the method name called. See in the example hierarchy the `SetAge`
call, which is not defined, the `%Unknown` method handles it.

The method call is dynamic, it is actually a message send.
We search for the specified label/tag in the routines according 
to the specified class hierarchy.
The method call is performed by `$ZSEND(instance,"message",param1,param2,...)`.
The result of the method search is cached in the local array
`%ZSEND`, to avoid the search when the same method is called
on an instance of the same class.

There are no instance variables, in the example the `%zobj`
local array contains them, indexed by the instance identifiers.

This object-oriented extension is fully dynamic, uses message
sends only, there are only a few predefined things.
The predefined identifiers are:

* the name `%Object` which is the root class
* the label `%Parents` which specify the superclasses
* the `%Unknown` method which handles the unknown messages
* the `%ZSEND` local array which is used by `$ZSEND`

---

### List functions

Lists solve the problem of embedding lists inside lists. The canonical
storage of multiple variable length fields in a single global is to use
a separator character. When you want to embed a list in another list you
should use another separator and so on.

`$LIST(lst[,from[,to]])`

`$LI(lst[,from[,to]])`

Returns list element in the range [*from*,*to*]. *From* defaults to 1
and *to* defaults to *from*. If *from* is -1 returns the last element of
list *lst*. If both *from* and *to* is given it returns a list.
If the element at position *from* is undefined, the single-element form
generates an error. An explicitly stored empty string is a defined value.

---

`$LISTBUILD([elt[,elt...]])`

`$LB([elt[,elt...]])`

Builds a list from *elt* elements. *Elt* can be empty.
You can concatenate lists to get a new list.

---

`$LISTDATA(lst[,pos])`

`$LD(lst[,pos])`

Returns 1 if the element is present in *lst* at position *pos*.
*Pos* defaults to 1.

---

`$LISTFIND(lst,val[,after])`

`$LF(lst,val[,after])`

Returns the position of *val* in list *lst*. If *val* is not found
it returns 0. Search begins after the position *after*. *After*
defaults to 0.

---

`$LISTGET(lst[,pos[,def]])`

`$LG(lst[,pos[,def]])`

Returns element at *pos* in list *lst*. *Pos* defaults to 1. If list
element is undefined at *pos* it returns the empty string or *def*
if given.

---

`$LISTLENGTH(lst)`               

`$LL(lst)`

Returns the number of elements in list *lst*.

---

`SET $LIST(lst[,from[,to]])=expr` 

`SET $LI(lst[,from[,to]])=expr`

It is similar to `SET $PIECE(...)`. Set the list *lst* to the value
given. *From* defaults to 1. In the 1 or 2 argument form, it replaces
the single element at *from* with the value of *expr*, appending undefined
padding if necessary. If the value of *expr* is a list, it is stored as a
single element. If the 3 argument form is used, it replaces the sublist from
position *from* to position *to* with the value of *expr*. If the
value of *expr* is a list, it replaces the sublist [*from*,*to*].
An explicit *to* of -1 extends the range through the last element.
Recompile routines that used an explicit -1 endpoint under older compilers,
which encoded it the same way as the omitted endpoint.

---

### Bit string functions

A bit string contains an arbitrary number of bits. For the bitwise 
operators the bit string arguments are not required to be equal in length. 
The *missing* tail parts are assumed to be zero. The bit string is stored
in RLE encoded format. Both the encoded and decoded representation (including
its one-byte header) must fit in the implementation string limit. Malformed
bit strings generate an error in the default strict mode; unused bits in
the last byte are not searchable.

#### Trusted bit vectors

For a job using only canonical RLE bit strings produced by `$ZBIT` functions,
including unchanged values fetched from locals or globals, opt in with:

```mumps
SET ^$JOB($JOB,"trusted_bitvectors")=1
; Perform bit vector operations
SET ^$JOB($JOB,"trusted_bitvectors")=0
```

The setting is readable and writable only by the current job, accepts `0`
(strict, the default) or `1` (trusted), and is reset to strict in new jobs,
including `JOB` and `$&%FORK` children. No privilege is required for the
current job. It does not change the stored representation or bytecode.

Trusted mode assumes canonical, valid inputs. `$ZBITGET` and `$ZBITFIND`
can return as soon as the answer is known, without inspecting unused
suffixes; malformed data there may therefore go undetected. The SET tail
fast path reuses the canonical prefix without checking canonicality again.
Other writers combine structural checks with the actual operation instead
of validating then scanning the input again. All consumed segments still
have their encoded bounds and maximum decoded size checked, and all writers
retain the output size limit, correct padding for valid inputs, and staged
output on errors. `$ZBITLEN` and `$ZBITCOUNT` still scan the whole vector.
Noncanonical inputs are outside the trusted contract; in particular a SET
may preserve noncanonical prefix bytes. Use strict mode for arbitrary
binary strings, external data, or data of unknown provenance.


`$ZBITAND(bstr1,bstr2)`

`$ZBA(bstr1,bstr2)`

Returns the bitwise logical AND of the bit string arguments. The length
of the result is the length of the shorter argument.

---

`$ZBITCOUNT(bstr)`

`$ZBC(bstr)`

Returns the number of 1s in the bit string.

---

`$ZBITFIND(bstr,flag[,pos])`

`$ZBF(bstr,flag[,pos])`

Returns the position of the first bit beginning at *pos* in the bit
string. If *flag* is zero it searches for the first 0, if not zero
it searches for the first 1. If *pos* is greater than the length of
the bit string 0 is returned. If the *flag* indicated bit is not found
then 0 is returned.

---

`$ZBITGET(bstr,pos)`

`$ZBG(bstr,pos)`

Returns the bit at position *pos* in the bit string. Position is counted
from 1. If *pos* is greater than the length of the bit string 0 is returned.

---

`$ZBITLEN(bstr)`

`$ZBL(bstr)`

Returns the length of the bit string, ie. the number of bits.

---

`$ZBITNOT(bstr)`

`$ZBN(bstr)`

Returns the bitwise logical NOT of the bit string.

---

`$ZBITOR(bstr1,bstr2)`

`$ZBO(bstr1,bstr2)`

Returns the bitwise logical OR of the bit string arguments. The length of
the result is the length of the longer argument.

---

`$ZBITSET(bstr,pos,flag)`

`$ZBS(bstr,pos,flag)`

Sets the bit at *pos* in the bit string according to the *flag* specified.
If *flag* is not zero, the bit is set, if zero then it is cleared. If *pos*
is greater than the length of the string the bit string is extended. It
returns the modified bit string.

---

`$ZBITSTR(len[,flag])`

Returns a bit string of length *len*. If *flag* is not zero, the bit string
is initialized with 1s, otherwise with 0s. The default value of *flag* is
zero.

---

`$ZBITXOR(bstr1,bstr2)`

`$ZBX(bstr1,bstr2)`

Returns the bitwise logical XOR of the bit string arguments. The length of
the result is the length of the longer argument.

---


## Variables

`$S[TORAGE]`

Returns the number of free slots in the local symbol table.

---

`$ZH[OROLOG]`

Similar to `$H[OROLOG]`, but returns fractional seconds with
microsecond resolution (six fractional decimal digits).


## SSVNs

Additional `^$SYSTEM` variables or changed behavior.

| Subscript          | Contains                  | Setable |
| ------------------ | ------------------------- | ------- |
| BACKUP_FILE        | Backup file name          | set with priv |
| BACKUP_TYPE        | Type of backup FULL, CUMULATIVE or SERIAL | set with priv |
| BACKUP_VOLUMES     | Backup VOL masks OR VOL index to restore  | set with priv |
| COMPMSG            | Last routine compilation message. | no |
| COMPIDXLOC         | Compile indexed locals.           | set with priv |
| DGP_ID             | Network ID of the MUMPS environment  | no |
| DGP_LINK | Server daemons used by the DGP link, default 1 (started at the first remote mount), 0 stops it | set with priv |
| DGP_LINK_BATCH | Requests in one message of the DGP link, default 24 | set with priv |
| DGP_LINK_WINDOW | Messages under way per connection of the DGP link, default 2 | set with priv |
| DGP_LOCK_TIMEOUT   | LOCK timeout for network locks (0-60sec) | set with priv |
| DGP_REPCLIENT_TIMEOUT | Timeout for replica connections (2-60sec) | set with priv |
| DGP_REPSERVER_TIMEOUT | Timeout for replication server connections (0-60sec) | set with priv |
| DGP_ROUTINE_AGE    | Max. remote routine age in routine cache (0-60sec) | set with priv |
| DGP_PORT           | Base port number for network daemons | no |
| DGP_RECV_TIMEOUT   | Client-side recv timeout in seconds, default 60  | set with priv |
| DGP_SEND_TIMEOUT   | Server-side send timeout in seconds  | no |
| DGP_URL            | Transport URL for network daemons    | no |
| DQLEN              | Dirty queue length        | no |
| MAXRESTTIME        | Maximum daemon rest time   | set with priv |
| REPLICA,n,CONNECTION | Replica connection URL   | set with priv |
| REPLICA,n,CASCADED   | Cascaded replication     | set with priv |
| REPLICA,n,ENABLED    | Replica status           | set with priv |
| REPLICA,n,TRANTAB,m  | Replica TRANTAB table    | set with priv |
| RESTTIME           | Daemon rest time          | no |
| RESTORE_FILE       | Volume file to restore from backup | set with priv |
| TRANVAR            | Translate `^VAR` from every UCI | set with priv |
| TSIZE              | sizeof(time_t)            | no |
| ZMINSPACE          | Min. free space in blocks | set with priv |
| ZOTDATA   	     | Zero free blocks          | set with priv |
| VOL,n,FILE         | file for volset n         | set with priv  (to mount volset) |
| VOL,n,BACKUP_REVISION_NUMBER | Backup revision number | set with priv |
| VOL,n,BACKUP_RUNNING      | Volume backup is running | read-only |
| VOL,n,TXID                | Last block version issued: every change of a block takes the next number, the block header keeps it | read-only |
| VOL,n,BLOCKS_CHANGED	    | Number of blocks changed | set with priv |
| VOL,n,GLOBAL_BUFFER_SIZE  | Global buffer (in MB)    | set with priv |
| VOL,n,GLOBAL_BUFFER_SYNC  | Volume sync in seconds   | set with priv |
| VOL,n,JOURNAL_BUFFER_SIZE | Journal buffer (in KB)   | set with priv |
| VOL,n,JOURNAL_FILE        | Journal file (incl path) | set with priv |
| VOL,n,PROTECTED           | Protect volume (no access) | set with priv |
| VOL,n,READONLY            | Read-only volume           | set with priv |
| VOL,n,TRACK_CHANGES	    | Track block changes in VOL | set with priv |
| VOL,n,param               | Usage parameters for vol set | no |

Additional `^$JOB` variables or changed behavior.

| Subscript          | Contains                  | Setable |
| ------------------ | ------------------------- | ------- |
| ZJU        | Journal user extra data          | yes |
| trusted_bitvectors | Current job trusted `$ZBIT` mode (0 or 1) | yes, own job only |

| Parameters | Contains |
| ---------- | ------------------- |
| dirty      | No. of dirty blocks |
| dqstall    | Dirty Queue Stalled |
| gbswait    | No. of waits before global write |
| gbwait     | No. of waits before global read |
| gqstall    | Garbage Queue Stalled |
| lastwtok   | Last Write Success |
| lastwttry  | Last Write Tries |
| lckwait    | No. of waits before `LOCK` |
| rdwait     | No. of waits because of block read |


## More information

The additional MUMPS commands and functions are inspired by several
MUMPS implementations. If you want to know more please consult the
respective descriptions below:

- `KVALUE`, `KSUBSCRIPT` see "The Annotated M[UMPS] Standards" by Ed de Moel
- `$DATA()`,`$ORDER()`,`$QUERY()` see current Cache documentation
- `$LIST` functions see documentation of MiniM or Cache 2.1
- `$ZBIT` functions see documentation of GT.M or MiniM or Cache 2.1
- `$ZSEND()` is similar to $ZMETHOD() of current Cache, but the inner
workings are entirely different. See README.OOP
- `$ZINCREMENT` function see documentation of GT.M
- `ZZ` commands and functions are similar to DTM, you can extend
MUMPS with commands/functions written in MUMPS
- `^%G` global lister, see the documentation in `doc/GlobalExtLister.pdf`

## Limits

| Feature                           | Value                    |
| --------------------------------- | ------------------------ |
| Language			    | M-1995 with extensions   |
| Maximum identifier length	    | 31 chars		       |
| Maximum routine object size	    | 64KB                     |
| Maximum lines in a routine        | 32767                    |
| Maximum no. of routine tags       | 1024                     |
| Maximum no. of different argument names in a routine | 256   |
| Maximum local variable length	    | 32KB		       |
| Maximum no. of volumes	    | 16		       |
| Volume block size		    | 4KB - 256KB	       |
| Volume size            	    | 32M blocks (128GB - 8TB) |
| Namespaces per volume (UCI)	    | 63		       |
| Maximum global key size	    | 255		       |
| Maximum subscript length          | 127                      |
| Maximum global value size	    | min(block size, 32KB)    |
| No. of global subscripts	    | 63                       |
| Global translation table size	    | 511		       |
| Maximum no. of jobs               | 4096                     |
| Maximum no. of write daemons	    | 10		       |
| Maximum JOB command length        | 32KB                     |
| Maximum no. of network daemons    | 10                       |
| Maximum no. of connected environments | 254                  |
| Maximum no. of environment replicas   | 16                   |

