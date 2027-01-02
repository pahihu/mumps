# MUMPS V2 Reference Manual

This manual merges *MUMPS - the Database*, the MUMPS V1 manual (`MUMPS.epub`), with
*A Terse Guide to MUMPS V2* (`manual.md`). Where the two differ, the latter is followed.

Copyright (c) 1999 - 2012 Raymond Douglas Newman. All rights reserved.\
Copyright 2018-2025 Andras Pahi. All rights reserved.

The MUMPS V1 manual is distributed under these terms:

> Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions
>
> 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
> 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
> 3. Neither the name of Raymond Douglas Newman nor the names of the contributors may be used to endorse or promote products derived from this software without specific prior written permission.

## Contents

- [Introduction](#introduction)
- [Features](#features)
- [Managing a MUMPS installation](#managing-a-mumps-installation)
- [DGP setup guide](#dgp-setup-guide)
- [Commands](#commands)
- [Functions](#functions)
- [User defined commands and functions](#user-defined-commands-and-functions)
- [External calls](#external-calls)
- [Variables](#variables)
- [Operators](#operators)
- [Structured System Variables](#structured-system-variables)
- [MUMPS Sequential IO](#mumps-sequential-io)
- [More information](#more-information)
- [Limits](#limits)

## Introduction

MUMPS V1 and its derivative MUMPS V2 is small and efficient like a 
Swiss army knife. This manual includes 
the MUMPS V1 manual of Ray Newman. Beware it is not a pure 
MUMPS-1995 implementation. If you want a MUMPS which does not contain 
implementation specific commands and functions use MV1 or MV1R2. 
In this text MUMPS refers to the MUMPS V2 implementation of the 
language which is based on MUMPS V1.

### ANSI/MDC X11.1-1995

The following discusses all language elements implemented in MUMPS V1 and the relation to the standard ANSI/MDC X11.1-1995.

### MUMPS Windowing API

The MUMPS Windowing Application Programmer's Interface has not been implemented and hence any elements relating specifically to that interface have not been implemented.

### Open MUMPS Interconnect

The Open MUMPS Interconnect Communication Protocol has not been implemented.
Remote access uses DGP instead, see [Remote volume sets](#remote-volume-sets).

### Transaction Processing

Transaction processing is implemented with optimistic concurrency control:
`TSTART`, `TCOMMIT`, `TROLLBACK`, `TRESTART`, `$TLEVEL` and `$TRESTART`.
See [`TS[TART]`](#tstart). Nested transaction levels can be rolled back
separately with `TROLLBACK n`, and there is no restore list for local variables.

### Mnemonic Name Space

SSVNs ^\$CHARACTER and ^\$DEVICE have not been implemented.

### Implementation Specific Syntax

The `$ZBIT` functions, `$ZSEND`, `$ZINCREMENT`, `$ZHOROLOG` and user defined
`ZZ` commands and functions are implemented as extensions.

### External Calls

User written external calls (Xcalls) are not currently supported, however, several external calls have been provided - see the MUMPS Documentation.

### Privilege

The use of the term 'suitably privileged' in this document means either that the command is in a library (%) routine or the user is privileged. In the unix case privileged means 'able to su to root' - for FreeBSD member of group wheel or the user who started the current environemnt.
With the current version, however, any user may edit or create a library routine if they have access to UCI 1.

### UCIs and Volume Sets

This implementation allows for up to 16 volume sets, each containing up to
sixty-three (63) UCIs (User Class Identifiers).

### VIEW and \$VIEW

One of the design aims of this implementation is the elimination of the VIEW command and the \$VIEW function for memory examination and modification. VIEW and \$VIEW are implemented purely for use on the database.

Exponentiation

The 'E' form of numbers is not supported by default. Specifically: +"2E3" = 2 not 2000. From version 1.09, this "feature" may be turned on with SET ^\$SYSTEM("EOK")=1.

### Routine Format

```text
A routine name is of the form: 1"%".30AN in UCI #1 only
                           or: 1A.30AN in any UCI

A routine source consists of one or more lines of the form:

        [label[formallist]] sp [levelindicator][commands][;comments]
   or   ;comments

After the first space additional spaces may be inserted for readability.

A label is one of:      1"%".30AN
                        1A.30AN
                        1.31N

A formallist is:        (var1[,var2[,...]])
A levelindicator is:    one or more dots (with optional spaces)
commands are:           a valid MUMPS command including its arguments.
Everything in the line from (and including) the first unquoted ; are comments.

The source of a routine is stored as ^$ROUTINE("NAME",line#)=linesource
The compiled routine is stored at ^$ROUTINE("NAME",0)=compiledcode
```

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

### Compressing globals

The *ZMINSPACE* system parameter controls how much space should remain free
in each database block when compressing globals in bytes.
By default there should be 1024 bytes of free space in each 
block. The minimum value is 128 bytes, the maximum is 90%
of the database block size of the first volume.

    SET ^$SYSTEM("ZMINSPACE")=1024 ;Leave 1024 bytes of free space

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

By default the value of `^\$SYSTEM("TRANVAR") is 0.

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

For setting it up, and for the limitations, see the
[DGP setup guide](#dgp-setup-guide).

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

While a remote LOCK waits, the server goes on serving other requests. At most
1024 LOCK requests can wait on a server at the same time; further ones fail at
once. If a job is killed while it holds or waits for a remote LOCK, the LOCK
may stay until a new job starts in its environment and cleans up.

Each job opens its own DGP connections when it first needs them. `JOB` and
`$&%FORK` close the connections of the parent job first, then parent and child
each reconnect when needed. All jobs of a client environment use the network
daemon whose port is given in the *FILE* parameter of the remote volume.

#### LOCKs on several systems

A `LOCK` with names on several systems takes them system by system, in the
order of the system IDs (the `-i` value of each environment), the local system
in its own place. Since every system uses the same order, two such `LOCK`s do
not block each other. For this each environment needs a unique system ID.

If a name cannot be locked, or a remote system reports an error, the names
already taken by this command are released, `$TEST` is 0 or the error is
raised. The order covers one command only: jobs which lock names one after the
other, as in `LOCK +^a LOCK +^b`, have to agree on the order themselves.

After a receive timeout the server may still grant the LOCK later. Such a LOCK
stays until the job does a `LOCK` without `+` or `-`, or ends.

#### Pipelined SET and KILL

A job can send its remote `SET`s and `KILL`s without waiting for each reply,
which makes bulk updates several times faster:

    SET ^$JOB($JOB,"dgp_pipeline")=1

The default is 0, and it is not inherited by `JOB`ed or `$&%FORK`ed jobs.
Up to 64 updates can be outstanding on a remote volume. The server applies
them in order and stops at the first one which fails or gets lost: nothing
after it is applied.

Before the job does something others may react to, it waits until all of its
updates have been applied:

- `LOCK` release (`LOCK` without `+`, and `LOCK -`),
- any other request to a remote volume, including reads,
- `SET`, `KILL` and `$ZINCREMENT` of globals on local volumes,
- an update of another remote volume,
- `READ` and `WRITE` commands, and `HANG`,
- `JOB`, `$&%FORK`, `$&%SPAWN`, `$&%SIGNAL` and SERVER sockets,
- the end of the job, and of each direct mode line.

**Errors are reported late.** The error of a failed update (e.g. database
full) is raised at a later update or at one of the points above, not at the
`SET` which caused it. `,Z96,` (*DGP pipelined update lost*) means that
updates may not have reached the server, e.g. because it was restarted or the
connection broke. After an error the job can go on using the volume. An error
found while the job is ending can only be written to its standard error,
so end with a `LOCK`, `HANG 0` or a read if it matters.

`dgp_recv_timeout` limits the wait for an acknowledgement. Both the client and
the server must run a version which knows pipelining.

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

Both ends check the DGP protocol version (5). A system with another version,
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

## Managing a MUMPS installation

The following discussion deals with using MUMPS on FreeBSD. For linux and any other O/S, the principles need to be followed but the files and directories may be different.

To start up MUMPS on system start, add a shell script like:

```text
#!/bin/sh
# Start the MUMPS environemnt
/usr/local/bin/mumps -j40 -g32 /mumpspath/mumpsdb
sleep 2
/usr/local/bin/mumps -x 'J ^startup H' /mumpspath/mumpsdb
```

into /usr/local/etc/rc.d/ and set it executable.

The following line needs to be inserted in /etc/rc.shutdown after the line: # Insert shutdown procedures here

```text
/usr/local/bin/mumps -x 'K ^$J' /mumpspath/mumpsdb
```

To use journaling, set it up by going into single user mode:

```text
1. Shutdown MUMPS if it is running
2. mumps -j1 mumpsdb
3. mumps mumpsdb

then, SET ^$SYSTEM("VOL",1,"JOURNAL_FILE")="/path/journal_file"
and   SET ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=1
then  KILL ^$J to exit MUMPS
and re-start normally.
```

Note that the journal\_file must not exist at this stage but must be read/writable by the group attached to the mumps executable.

```text
Journalling on each individual global (including ^$ROUTINE) is turned
on with: SET ^$GLOBAL("global","JOURNAL")=1
     eg. SET ^$GLOBAL("$ROUTINE","JOURNAL")=1 to journal all routine changes.
```

When a global is created, it takes it's JOURNAL value from ^\$GLOBAL("\$GLOBAL","JOURNAL"). Set this to 1 to journal all new globals.

To examine the current journal status:

```text
WRITE ^$SYSTEM("VOL",1,"JOURNAL_AVAILABLE") for 1/0 = on/off
WRITE ^$SYSTEM("VOL",1,"JOURNAL_SIZE") for the current size of the
journal file in bytes.
```

To zero the current journal file, SET ^\$SYSTEM("VOL",1,"JOURNAL\_SIZE")=0.

The journal file can also be changed while the environment is running, see
[Journal file change](#journal-file-change).

### To backup a MUMPS system, use a shell script like:

```text
#!/bin/sh
#
/usr/local/bin/mumps -x 'S ^$S("VOL",1,"WRITELOCK")=1' /one/onedb
sleep 5
mt rew
dump -0uaf /dev/nrsa0 /
sleep 10
mt fsf
dump -0uaf /dev/nrsa0 /usr
sleep 30
/usr/local/bin/mumps -x 'S ^$S("VOL",1,"JOURNAL_SIZE")=0' /one/onedb
/usr/local/bin/mumps -x 'S ^$S("VOL",1,"WRITELOCK")=0' /one/onedb
mt offline
```

Obviously, leave out the journal line if journalling is not in use.

A running database can also be backed up without write locking it, see
[Online backup](#online-backup).

## DGP setup guide

DGP (Distributed Global Protocol) lets the jobs of one MUMPS environment (the
*client*) use volume sets of another one (the *server*): globals, routines and
LOCKs. An environment can be both. This chapter is the way to set it up;
[Remote volume sets](#remote-volume-sets) describes the behaviour in detail.

**DGP has no authentication and no encryption.** Whoever can reach the ports of
the network daemons can read and change the data. Use it on a trusted network
only, or through a VPN or tunnel, and filter the ports with a firewall.

### 1. Build

DGP needs the [nanomsg library](http://nanomsg.org) and is not built by
default. With nanomsg under `/usr`, on Linux:

    make clean
    make mumps \
      EXTRA="-O -fsigned-char -Wall -Iinclude -Imv1api -D_FILE_OFFSET_BITS=64 -DMV1_DGP=1" \
      LIBS="-lnanomsg -lpthread -lm -lcrypt -lrt"

For another prefix add `-Iprefix/include` to `EXTRA` and `-Lprefix/lib` to
`LIBS`. Build all systems from the same version. `make test-all
NANOMSG=prefix` runs the tests.

### 2. Plan

- Give every environment its own system ID, 1 to 254 (`-i`). Without `-i` it is
  random, and remote LOCKs and transactions depend on it.
- Give every volume a distinct name, and mount it on the clients under the same
  name. The supplied utilities (`^%RD`, `^%GD`, ...) need this.
- Choose the number of network daemons on the server (`-n`, at most 10). They
  listen on the ports `-p` to `-p`+n-1. One is enough to start with; a client
  which sets `DGP_LINK` to n needs n of them.

The examples below use a server `192.168.1.10` (ID 1, volume `DATA`) and a
client (ID 2, volume `APP`).

### 3. Start the server

Create the volume once, then start the environment:

    mumps -v DATA -b 4 -s 20000 -e MGR /db/data.dat
    mumps -j 100 -g 64 -i 1 -n 4 -u tcp://192.168.1.10 -p 2000 /db/data.dat

This listens on ports 2000 to 2003. The defaults of `-u` and `-p` are
`tcp://127.0.0.1` (reachable from the same host only) and 1966. An environment
started for one job (`-j 1`) has no network daemons.

A remote `LOCK` which has to wait does so only as long as the server allows:
the default is not at all. Set it on the server (seconds, 0 to 60):

    SET ^$SYSTEM("DGP_LOCK_TIMEOUT")=10

### 4. Start the client and mount

The client needs no network daemons unless it serves others too:

    mumps -v APP -b 4 -s 20000 -e MGR /db/app.dat
    mumps -j 100 -g 64 -c 16 -i 2 /db/app.dat

Then, in a job of the client:

    SET ^$SYSTEM("VOL",2,"LOCAL_NAME")="DATA"
    SET ^$SYSTEM("VOL",2,"FILE")="tcp://192.168.1.10:2000/DATA"

`LOCAL_NAME` is set first. The part after the last `/` is the name of the volume
on the server, where it has to be a local volume. Volume numbers are used in
order (2, 3, ...), 16 volumes at most. Check it:

    WRITE ^$SYSTEM("VOL",2,"FILE"),!
    SET ^["MGR","DATA"]TEST(1)="hello" WRITE ^["MGR","DATA"]TEST(1),!

The UCIs of the remote volume are those of the server. An extended reference
names the UCI and the volume; an entry in `^$SYSTEM("TRANTAB")`, see
[Translation table](#translation-table), can keep them out of the programs.

### 5. Tune the client (optional)

    SET ^$SYSTEM("DGP_LINK")=4                 ; daemons used by the link
    SET ^$SYSTEM("remote_buffer_timeout")=2000 ; remote block cache, ms
    SET ^$JOB($JOB,"dgp_pipeline")=1           ; this job: do not wait for SET/KILL

| Setting | Default | Range | Meaning |
|---|---|---|---|
| `DGP_RECV_TIMEOUT` | 60 | -1 (none) up | seconds to wait for a reply |
| `DGP_LOCK_TIMEOUT` | 0 | 0 to 60 | set on the server: seconds a remote LOCK may wait |
| `DGP_ROUTINE_AGE` | 60 | 0 to 60 | seconds before a remote routine is checked again |
| `DGP_LINK` | 1 | 0 (off) to 64 | daemons used by the link |
| `DGP_LINK_BATCH` | 24 | 1 to 24 | requests in one message |
| `DGP_LINK_WINDOW` | 2 | 1 to 16 | messages under way on a connection |
| `remote_buffer_timeout` | 0 (off) | 0 to 30000 | ms a cached block may be used |
| `remote_buffer_max_block` | 8 | 4 to 31 | KB, largest block cached |
| `TP_MAXRESTARTS` | 1000 | 0 to 1000 | `TRESTART`s of a transaction |

The server send timeout is the start option `-t` (seconds, -1 none).

### 6. Start up, shut down, troubleshooting

Settings and mounts are lost when an environment stops: put them in the start
script. A mounted volume cannot be dismounted on its own. Stop the clients
before the server:

    printf 'KILL ^$JOB\nHALT\n' | mumps /db/app.dat      # on the client
    printf 'KILL ^$JOB\nHALT\n' | mumps /db/data.dat     # on the server

The logs are next to the database file: `netdaemon_N.log` on the server,
`dgplink.log` on the client.

| Error | Meaning |
|---|---|
| `Z96` | a pipelined or repeated update may not have reached the server |
| `Z97` | the systems have different DGP versions |
| `Z99` | the transaction reached its restart limit |
| `Z100` | the transaction is too large |
| `Z104` | a commit over several systems was done in part only |
| `Z105` | the outcome of a commit is unknown |

### DGP messaging: limitations

- All systems need the same DGP version (5). Others are refused with `Z97`.
- Routines of a remote volume run only if both systems have the same word length
  and byte order. Do not compile them on the client.
- At most 254 systems, 10 network daemons, 1024 LOCKs waiting on a server.
- Every request which the cache does not answer is a round trip.
- The timeout of a remote `LOCK` is not used, `DGP_LOCK_TIMEOUT` of the server
  is. A LOCK may stay after a killed job or a receive timeout.
- A `SET` or `KILL` which ended in a receive timeout may still be applied.
- With `dgp_pipeline` errors are reported late, and such updates do not use the
  link.
- The replies of a batch are sent together, when its last request is done: a
  slow request delays the others in the batch.

### Transactions over DGP: limitations

A transaction can read and write remote volumes. Its changes are sent at
`TCOMMIT`. The systems taking part, the local one included, are committed one
after the other in the order of their system IDs. Volumes of the same system
are committed together.

> **A commit over several systems is not atomic.** If a system fails to commit
> after an earlier one has committed, the error `Z104` is raised and a line on
> stderr names the failing system and those which committed. **The committed
> systems are not restored**, the transaction is not restarted, and the systems
> after the failing one are not committed. The program has to repair the data.

Broken systems are not the only cause: another job which changes data read on a
later system, while earlier ones are being committed, causes `Z104` too.

- Each system is atomic. If more than one takes part, all are validated first,
  so a conflict found then restarts the transaction and nothing is committed.
- **Systems are not isolated from each other.** Two transactions which each read
  on one system what the other one writes on another can both commit.
- A transaction using a remote volume never locks out other writers. After 3
  conflicts it gets one more attempt, which can fail too: `Z99`.
- `Z105`: the first system to be written did not answer, or failed while
  writing. It may have applied all, part or nothing. The message is not sent
  again. A later system in that state gives `Z104`.
- A remote read is validated by reading it again and comparing. A value changed
  and changed back is no conflict. Reads of a transaction which has not yet
  committed may be inconsistent.
- The reads and changes for one remote system must fit in one message of 768 KB
  (else `Z100`, nothing is committed): roughly ten thousand nodes.

Where jobs contend for remote data, serialise them with a `LOCK` on that
system, with `DGP_LOCK_TIMEOUT` set there, and always check `$TEST`:

```mumps
TRANSFER(AMT) ;
 LOCK +^["MGR","DATA"]ACC:10 ELSE  WRITE "busy",! QUIT
 TSTART
 SET ^["MGR","DATA"]ACC("A")=$GET(^["MGR","DATA"]ACC("A"))-AMT
 SET ^["MGR","DATA"]ACC("B")=$GET(^["MGR","DATA"]ACC("B"))+AMT
 TCOMMIT
 LOCK -^["MGR","DATA"]ACC
 QUIT
```

### Remote block cache

The client can keep leaf blocks of remote volumes in a cache shared by all its
jobs. `$GET`, `$DATA`, `$ORDER` and `$QUERY` are answered from it. Reading the
same data again, and walking through neighbouring nodes, then need no round
trip.

- Size: `mumps -j jobs -c mb ...` when the environment starts (default 8, at
  most 1024, 0 for none). The server needs none for this.
- `SET ^$SYSTEM("remote_buffer_timeout")=ms` enables it.
- `SET ^$SYSTEM("remote_buffer_max_block")=kb` is the largest database block
  cached. Setting it empties the cache.
- `WRITE ^$SYSTEM("remote_buffer_stats")` gives `hits,misses`.

### Remote block cache: limitations

- **Data may be stale**, up to the timeout, and values read at different times
  need not have existed together. Do not enable it for programs which cannot
  live with that.
- A job does not use a block fetched before its last `LOCK`, `HANG`,
  `$ZINCREMENT`, `TSTART`, `TCOMMIT` or update of its own. Nothing else makes
  it read again: starting a job does not, nor does `READ`.
- An update drops the affected blocks of this environment. Updates made by
  other client systems, or on the server, are seen after the timeout or a
  synchronisation point. While a pipelined update is on its way, other jobs may
  cache the old block.
- Inside a transaction only blocks fetched after `TSTART` are used. `TCOMMIT`
  reads again on the server, so a stale read restarts the transaction, which
  counts as a conflict. Code may have acted on the stale value before that.
- Not cached: blocks larger than `remote_buffer_max_block` (never more than
  31 KB), globals translated on the server, `^$GLOBAL`.
- Reading from a global which does not exist, or which cannot be cached, takes
  two round trips while the cache is enabled. Leave it off if most remote data
  is of this kind.
- Both systems should have the same byte order, otherwise nothing is cached.

## Commands

### `; (comment)`

**Conditional:** Not permitted

**Arguments:** None

**Use:** Everything to the end of the current line (including ;) is ignored
When the ; is in the leftmost column, the entire line is ignored and hence does not effect the level (number of dots).

**Standard:** Complies except, in this implementation, ; is permitted on the left margin. This is not permitted by the standard.

**Example:**

```mumps
;This is a comment
```

### `B[REAK]`

**Conditional:** Valid

**Arguments:** Break specifier\
Argument indirection is not permitted.

**Use:** Suspends execution until receipt of a signal.

```text
The signal is QUIT as BREAK effectively does an XECUTE or DO.
The break specifier may be one of the following:
B "breakref:code" eg. "+13^FRED:D A^%DEBUG" ;Set breakpoint
B "breakref:" eg. "+13^FRED:" ;Set simple bp
B "breakref" eg. "+13^FRED" ;Clr breakpoint
B     eg. ;Break here
B "" eg. "" ;Clr all bp
Breakpoint processing is terminated with a QUIT. The QUIT may be
followed by an integer to execute that many commands before breaking
again. breakref is: [+line]^ROU
Notes: code must be less than 255 bytes.
```

**Standard:** Standard does not specify arguments or signal.

**Example:**

```mumps
B   ;Break here and make debug active
B "" ;Turn off debug
```

### `C[LOSE]`

**Conditional:** Valid

**Arguments:** list of channel numbers

**Use:** Relinquishes ownership of the specified channel. If the channel
is not currently open, the command is ignored.\
If the channel is current (ie. \$IO=channel) then \$IO is set to 0.
Note: Closing channel 0 is ignored.

**Standard:** The standard allows for device parameters to be specified.\
This has not been implemented in this version.

**Example:**

```mumps
C 1,2 ;Close output device and file
```

### `D[O]`

**Conditional:** Valid - also valid on each argument

**Arguments:** Zero or more entryref\[(argumentlist)\]\[postcondition\]\
entryref is of the form TAG\[^ROU\] or ^ROU.

**Use:** An argumentless DO initiates execution of an inner block of lines.
DO with arguments is a generalized call to a subroutine specified
by entryref. The line specified by entryref must have a level\
of one (ie. doesen't commence with a dot). If the line specified
by entryref doesn't have a level of one, an error M14 is thrown.
The argumentless form of DO also does a NEW \$TEST.

**Standard:** The standard allows for an entryref of the form TAG+OFFSET.\
This has not been implemented as it is considered to be a security problem.
(May be enabled with SET ^\$SYSTEM("OFFOK")=1)

**Example:**

```mumps
D   ;Do the following block of code
D TAG,EXT^ROU,TAG2(ARG1) ;Various subroutines
```

### `E[LSE]`

**Conditional:** Not permitted

**Arguments:** None

**Use:** If the value of \$TEST is 1 the remainder of the line is not executed.

**Standard:** Complies exactly

**Example:**

```mumps
E   W "The last IF was false",! ;Check $TEST
```

### `F[OR]`

**Conditional:** Not permitted

**Arguments:** Space or localvariable = one or more forparameter\
forparameter is of the form start\[:increment\[:end\]\]\
Argument indirection is not permitted.

**Use:** The scope of the FOR command begins with the next command on the
current line and extends to the end of the current line.\
Any FOR loop may be terminated by the execution of a QUIT or\
GOTO within the scope of the FOR.\
Execution of a QUIT terminates the innermost FOR whose scope contains
the QUIT. Execution of a GOTO terminates all FOR commands in the line
containing the GOTO.\
The test is made before the scope is executed - for example\
FOR I=10:1:9 DO SOMETHING ;This will do nothing

**Standard:** Complies exactly

**Example:**

```mumps
S OK=0 F   D   Q:OK ;Execute following block until OK is true
FOR I=1:1:3,5,7:1:9 W I ;Write out 1235789
F I=1:1 F J=1:1 D SUB GOTO DONE:OK ;Process all I and J until OK true
```

### `G[OTO]`

**Conditional:** Valid - also valid on each argument

**Arguments:** One or more entryref\[postcondition\]\
entryref is of the form TAG\[^ROU\] or ^ROU.

**Use:** GOTO is a generalized transfer of control. The line specified by
entryref must have a level of one (ie. doesen't commence with a dot),
except where the line specified has the same level as the line
containing the GOTO and both lines are in the same routine and
there are no lines between the two lines of a lower (numerically
less) level. Otherwise an error occurs with \$ECODE = M45.

**Standard:** The standard allows for an entryref of the form TAG+OFFSET.\
This has not been implemented as it is considered to be a security problem.
(May be enabled with SET ^\$SYSTEM("OFFOK")=1)

**Example:**

```mumps
GOTO DONE:OK,FAIL ;Dispatch on OK flag
```

### `H[ALT]`

**Conditional:** Valid

**Arguments:** None

**Use:** Execution of the process is terminated.

**Standard:** Complies exactly

**Example:**

```mumps
H ;All done
```

### `H[ANG]`

**Conditional:** Valid

**Arguments:** numeric expression

**Use:** If the numeric expression is greater than zero, execution is\
suspended for numeric expression seconds else the current time
slice is surrendered.

**Standard:** Complies exactly except for HANG 0

**Example:**

```mumps
H 30 ;Wait for 30 seconds
H 0 ;Give up the current timeslice (non-standard)
```

Supports fractional seconds, with millisecond sleep resolution.
Positive delays that cannot be represented in milliseconds generate an error.

### `I[F]`

**Conditional:** Not permitted

**Arguments:** zero or more truth valued expressions

**Use:** Each tve is evaluated in order. If true, \$TEST is set to 1\
and execution continues. If false \$TEST is set to 0 and\
execution of the current line terminates.\
The argumentless form is equivalent to IF \$TEST ...

**Standard:** Complies exactly

**Example:**

```mumps
IF A=B,C=D GOTO TEST ;Dispatch when A=B and C=D
```

### `J[OB]`

**Conditional:** Valid

**Arguments:** list of entryref\[(argumentlist)\]\[::timeout\]\
entryref is of the form \[TAG\]^ROU.

**Use:** The JOB command attempts to initiate another MUMPS process.

```text
If the argumentlist is present, it may not contain call by
reference ($ECODE = M40) and must not be longer than the
argument list at entryref.
If timeout is present, the condition reported by $TEST is the
success of initiating the process. If no timeout is present,
$TEST is unchanged and the current process is suspended until
the other process can be successfully initiated.
Note: The JOB command always "succeeds" and, if a timeout is present,
           $TEST is always set to 1.
```

**Standard:** Complies exactly

**Example:**

```mumps
JOB INT^ROUTINE("PARAM1") ;Start background job
```

### `K[ILL]`

**Conditional:** Valid

**Arguments:** space or variable list or (local variable list)

**Use:** With no arguments, make all current local variables undefined.
With variable list, make all listed variables and their descendants undefined.
With bracketed local variable list, make all local variables\
(unsubscripted) except those listed and their descendants undefined.

**Standard:** Complies exactly

**Example:**

```mumps
KILL (A,B) ;Remove all local variables except A and B
K ^DATABASE(1) ;Remove ^DATABASE(1) and its descendants
```

#### `KV[ALUE]` and `KS[UBSCRIPTS]`

`KV[ALUE] glvn,...`

`KV[ALUE] (lvn,...)`

`KS[UBSCRIPTS] glvn,...`

`KS[UBSCRIPTS] (lvn)`

`KVALUE` kills only the value of a global node, but leaves intact
the descendants. `KSUBSCRIPTS` kills only the descendants of a
global node, but leaves the node intact.

### `L[OCK]`

**Conditional:** Valid

**Arguments:** zero or more nrefs or (one or more nrefs) or plus (+) or minus (-)
followed by one nref or (one or more nrefs).\
nref is a valid MUMPS local or global variable name\
Other than zero nrefs may be followed by :timeout

**Use:** LOCK provides a generalized interlock facility. Execution of a LOCK
is not affected by, nor does it directly affect, the state or value
of any local or global variable, or the state of the naked indicator.
Its use is not required to access globals, nor does its use inhibit
other processes from accessing globals. It is an interlocking\
mechanism whose use depends on programmers establishing and following
conventions.

**Standard:** Complies exactly

**Example:**

```mumps
L +^DATABASE(1) ;Lock required part of the database
```

For LOCKs on remote volumes see [Remote volume sets](#remote-volume-sets).

### `M[ERGE]`

**Conditional:** Valid

**Arguments:** list of variable1 = variable2

**Use:** Copy variable2 and its descendants into variable1. If variable1
is a descendant of variable2 or variable2 is a descendant of variable1
then an error (M19) occurs.

**Standard:** Complies exactly

**Example:**

```mumps
M ^DATABASE(1)=LOCAL ;Save our data in the database
```

### `N[EW]`

**Conditional:** Valid

**Arguments:** space or local variable list or (local variable list)

**Use:** With no arguments, make all current local variables undefined.
With variable list, make all listed variables and their descendants undefined.
With bracketed local variable list, make all local variables except
those listed and their descendants undefined.\
Variables may not be subscripted variables (ie. only the top level
may be specified), however, NEW A also NEWs all descendants of A.
At the next QUIT at this level, all variables referenced by this
command are restored to their previous state.\
Additionally, the following system variables may be NEWed:\
\$ET\[RAP\] Standard - \$ET value is unchanged\
\$ES\[TACK\] Standard - \$ES is set to zero

**Standard:** Complies exactly

**Example:**

```mumps
NEW (A,B) ;Save all local variables except A and B
```

### `O[PEN]`

**Conditional:** Valid

**Arguments:** list of channel:(param1:param2)\[:timeout\[:namespace\]\]

**Use:** Obtain ownership of a device or file

```text
The channel is from 1 to 15 inclusive.
The first parameter is the "thing" that is being opened.
The second parameter describes how to open that "thing".
One and only one second parameter must be supplied. It may be
supplied in full or abbreviated to the initial character only.
First Parameter          Second Parameter
"/directory/file"            WRITE, APPEND, READ
"/dev/device"              WRITE, READ, IO
"host.domain port"     TCPIP
"port"                           SERVER[=n]
"pipe_name"              PIPE, NEWPIPE
```

**Standard:** Complies exactly

**Example:**

```mumps
O 1:("/home/joe/data.txt":"WRITE") C 1 ;Delete the file
O 2:("80":"S=4") U 2 R JOB ;Setup the server (4 jobs)
```

### `Q[UIT]`

**Conditional:** Valid

**Arguments:** space or value

**Use:** 1. Terminate the scope of a FOR - no arguments permitted\
2. Terminate a subroutine invoked with DO - no arguments permitted
3. Terminate an extrinisic function and return a value

**Standard:** Complies exactly

**Example:**

```mumps
Q:OK  ;Quit when done
Q RESULT ;Return the result
```

### `R[EAD]`

**Conditional:** Valid

**Arguments:** list of readargument - readargument is one of the following:\
string literal\
format command\
variable\[#count\]\[:timeout\]\
\*variable\[:timeout\]

**Use:** When readargument is either string literal or format command, the
READ command first cancels any pending read-ahead buffered by the
device, then functions as a WRITE command.\
When #count is present, that is the maximum number of characters
that will be read into the specified variable before the read is
terminated. Note that the #count form does not restrict the\
number of characters that may be read into the \$KEY variable.\
If :timeout is specified, \$TEST is set to 0 and \$KEY is set to null
if the read terminated because of expiration of specified time, 1
otherwise. In any case variable contains all characters received prior
to the timeout.\
\$X and \$Y are changed by all characters READ that are echoed as though
they had been written using WRITE.\
When the \*variable form is used, the ASCII value of the first character
read is returned in variable and \$KEY is set to null unless ESC
processing is on and an Escape \$C(27) is received, then variable is
given a value of 0 and \$KEY contains the escape sequence. If a timeout
expired then variable is equal to -1.\
\$X and \$Y are unchanged by the use of READ \*variable and any key
pressed does not echo on a terminal device.

**Standard:** Complies with the exception of the vague areas in the standard and
the use of character transforms which aren't implemented.

**Example:**

```mumps
READ !,"Answer: ",ANS:10 ;Give them 10 seconds to answer
```

### `S[ET]`

**Conditional:** Valid

**Arguments:** list of \[(\]destination\[,destination2,...)\]=source\
where destination is one of:\
variable\
\$EC\[ODE\]\
\$ET\[RAP\]\
\$EXTRACT(variable\[,n\[,m\]\])\
\$K\[EY\]\
\$PIECE(variable,delim\[,n\[,m\]\])\
\$X\
\$Y\
where source is an expression

**Use:** Assign a value to a variable or substitute new value into piece(s)
or character position(s) of variable.

**Standard:** Complies exactly with the extension of allowing SET VAR1=@VAR2.

**Example:**

```mumps
SET $ET="D ^%ERROR" ;Setup the errortrap
S $P(LIST,",",5)=DATE ;Update date in list piece 5
```

### `TC[OMMIT]`

**Conditional:** Valid

**Use:** Ends the current transaction level. `TCOMMIT` of the outermost level
validates the transaction and makes its global changes visible to all jobs.
If another job changed something the transaction has read, nothing is applied
and the transaction restarts at `TSTART`. Inner levels only decrement
`$TLEVEL`. Without a transaction the error Z98 is raised.

**Standard:** Extension (ANSI transaction processing, simplified).

### `TRE[START]`

**Conditional:** Valid

**Use:** Discards all changes of the transaction and continues at the
outermost `TSTART`, with `$TRESTART` incremented. Local variables changed
since `TSTART` are restored, as are `$TEST` and the DO/XECUTE/`$$`/FOR stack
of the `TSTART` frame. Without a transaction the error Z98 is raised.

### `TRO[LLBACK] [expr]`

**Conditional:** Valid

**Use:** Without an argument, or with 0, discards all changes of the
transaction and ends it (`$TLEVEL` is 0). A positive `n` smaller than
`$TLEVEL` rolls back to level `n`: what was changed since the `TSTART` which
left level `n` is undone, and the transaction goes on. A negative argument
drops that many levels, so `TROLLBACK -1` undoes the innermost one. Other
values give the error Z102, and without a transaction the error Z98 is raised.
Execution continues after `TROLLBACK`.

Globals and local variables are restored; `$TEST` and the DO/FOR stack are
not. What was read on a dropped level is still validated by `TCOMMIT`.

**Standard:** Extension.

```mumps
TSTART  SET ^A=1
TSTART  SET ^A=2,^B=1
TROLLBACK -1  ; $TLEVEL is 1, ^A is 1, ^B is as before
TCOMMIT
```

### `TS[TART] [argument]`

**Conditional:** Valid

**Use:** Starts a transaction (or increases `$TLEVEL`). Only the outermost
`TSTART` starts the transaction. An argument list (for example a list of
variables to restore) is parsed and ignored: every local variable which is
set, killed or modified otherwise after the outermost `TSTART` is restored
automatically when the transaction restarts or rolls back.

Global changes of a transaction are kept in a private change set of the
job; other jobs do not see them. Reads see the job's own changes. Each
database block read is remembered with its block version. `TCOMMIT` takes a
commit gate which holds off other writers, checks that all blocks still have
the version which was read, and replays the changes through the ordinary
`SET`/`KILL` path (journaling and replication are unchanged). On conflict the
transaction restarts. A conflict is a failed commit or a read of inconsistent
data. After 3 conflicts the next attempt holds the gate from its start, so
with local data it cannot fail; one more conflict raises the error Z99. The
gate is given up when the transaction uses a remote volume, so there the
fourth attempt can fail like the others: handle Z99 in the program.

`TRESTART` does not count as a conflict. A transaction may execute it as often
as `^$SYSTEM("TP_MAXRESTARTS")` says (0 to 1000, default 1000, 0: not
allowed), the next one raises Z99. The setting holds for all jobs and lasts
until the environment stops. `$TRESTART` counts restarts of both kinds.

**Limitations:**

- Globals translated to a routine give the error Z101. `KILL`, `KVALUE`,
  `KSUBSCRIPTS` and globals translated to another global (TRANTAB) are
  allowed, and so are remote volumes (see below).
- `NEW` and by-reference bindings made after `TSTART` are not undone by
  `TROLLBACK` (the values of the variables which they hide are restored); a restart cuts
  the `NEW`s of the `TSTART` frame.
- `QUIT` from the `TSTART` frame and `GOTO` to another routine give Z101 and
  roll the transaction back. `HALT` discards it.
- A transaction may read at most 1048576 blocks and hold 64 MB of changes
  (else Z100). It may be larger than the buffer cache: `TCOMMIT` then checks
  the blocks in batches, holding off other writers until it is done.
- A job that is not able to finish the replay (for example a database error
  in the middle of `TCOMMIT`) has applied part of its changes.
- Local database buffers are not used inside a transaction.
- `JOB` does not inherit a transaction.
- Code in the transaction may run more than once: avoid I/O.

**Remote (DGP) volumes** can be used, with restrictions: a commit over several
systems is not atomic. See [Transactions over
DGP](#transactions-over-dgp-limitations).

**Example:**

```mumps
TSTART
SET ^A=$GET(^A)+1,^B=$GET(^B)-1
TCOMMIT
```

### `U[SE]`

**Conditional:** Valid

**Arguments:** list of channel\[:parameters\[:namespace\]\]

**Use:** Make an owned device current for input and/or output.

```text
Valid parameters by file/device type are:
Parameter                                Use with types
TERMINATOR=$C(n,...)        all individual input terminators
OUTPUT=$C(n,...)                  all output terminator(s) - max 6
[NO]CONTROLC                    stdin
[NO]CONTROLT                     stdin
[NO]ESCAPE                          dev, tcp, pipe set/clear escape seq process
[NO]ECHO                               dev, tcp, pipe set/clear echo
DISCONNECT                        tcp (SERVER) disconnect the current client
DELETE=NONE                    dev setup key(s) for delete func
DELETE=BACK                    dev setup key(s) for delete func
DELETE=DELETE               dev setup key(s) for delete func
DELETE=BOTH                    dev setup key(s) for delete func
Note: TERMINATOR arguments must be in the range 0 to 31.
TERMINATOR=$C(13,10) means that a following a
is placed in $KEY not returned in the data.
```

**Standard:** Complies with the exception of the vague areas in the standard

**Example:**

```mumps
U TERM R *CHK:0 U FILE ;See if the user has hit a key
U 0:("TERMINATOR="_$C(1,5,10,13):"NOCONTROLC") ;Set terms, disable ^C
```

### `V[IEW]`

**Conditional:** Valid

**Arguments:** channel:offset\
where channel is minus volset number (ie. -n for volume set n)
offset is block number to read that block\
0 to free the view buffer\
minus block number to write previously read block

**Use:** Read and write disk data on an open view channel.\
NOTE: The volume set should be write locked before using VIEW.

**Standard:** As the standard is so vague, anything complies exactly

**Example:**

```mumps
VIEW -1:1 ;Get the global directory for MGR
```

### `W[RITE]`

**Conditional:** Valid

**Arguments:** list of writeargument\
where writeargument is one of the following\
format # carrige return, page feed combination\
! carrige return, linefeed combination or specified out term\
?n tab to character position n (leftmost posn is 0)\
/cmd\[(params)\] to provide device specific control\
expression - any valid MUMPS expression\
\*intexpr - output the ASCII character intexpr#256

**Use:** Output characters to the current output device.\
\$X and \$Y are altered as follows:\
Graphic char: incr \$X (31 \< character \< 127)\
Backspace: decr \$X to a minimum of 0\
line feed: incr \$Y\
carriage ret: \$X = 0\
form feed: \$X=0, \$Y=0\
WRITE \*intexpr does not alter \$X or \$Y

**Standard:** Complies exactly

**Example:**

```mumps
W "Heading",! ;Write Heading
```

### `X[ECUTE]`

**Conditional:** Valid - also valid on each argument

**Arguments:** list of expressions

**Use:** Executing MUMPS code which arises from the process of expression evaluation.
Each argument is treated as a DO label where label defines a virtual
line in the current routine that looks like label argument-content
and is followed by a line consisting simply of space QUIT.

**Standard:** Complies exactly

**Example:**

```mumps
X "W X=1":X=1,"W X not 1":X-1
```

## Functions

### `$A[SCII]`

**Form:**

```text
$A(expr[,int])
```

**Return:** The ASCII value of the intth character in the string.\
The default for int is 1.\
Should there not be an intth character, returns -1

**Standard:** Complies exactly

**Example:**

```mumps
$A("ABC",2) -> 66
```

### `$C[HAR]`

**Form:**

```text
$C(int1[,int2[,...]])
```

**Return:** A string made up of characters whose ASCII values are int1, int2,...
If the value of any int is less than 0 or greater than 255 then
that int is represented in the output string by nothing.\
Specifically \$C(-1,256) = "".

**Standard:** Complies exactly using the ASCII character set

**Example:**

```mumps
$C(65,66,-1,67) -> "ABC"
```

### `$D[ATA]`

**Form:**

```text
$D(variable)
```

**Return:**

```text
0 - Variable is undefined
  1 - Variable is defined but has no descendants
10 - Variable is undefined but has descendants
11 - Variable is defined and has descendants
```

**Standard:** Complies exactly

**Example:**

```mumps
K A S A(1)=42 W $D(A) -> 10
```

With these extensions you can spare an additional global read to get the
value of a global node. It used to be insignificant, for my problems it
is not.

**Extended form:** `$D[ATA](glvn[,target])`

Works like `$D[ATA]`, except when a *target* is given it is
set to the value of *glvn* when it has a value. If the node is
undefined or has only descendants, the target is left unchanged.

### `$E[XTRACT]`

**Form:**

```text
$E(expr[,start[,stop]])
where the default for start is 1 and the default for stop is start
```

**Return:** Characters from positions start thru stop of expression.\
Note: May also be used as the destination for the SET command.

**Standard:** Complies exactly

**Example:**

```mumps
$E("ABCD",-1,2) -> "AB"
```

### `$F[IND]`

**Form:**

```text
$F(expr1,expr2[,int])
```

**Return:** Commencing at character position int (default 1) returns the character
position imediately to the right of the first occurence of expr2 in
expr1. Specifically \$F("anything","") returns 1. If expr2 is not
found in expr1, returns 0.

**Standard:** Complies exactly

**Example:**

```mumps
$F("ABCDEF","CD") -> 5
```

### `$FN[UMBER]`

**Form:**

```text
$FN(numexp,code[,int])
where code is zero or more of the following
P or p suround negative numbers with parentheses, positive with spaces
T or t format with trailing sign or (if suppressed) space
, (comma) insert a comma every three significant digits
+ (plus) force a plus sign on positive values
- (minus) suppress the minus sign on negative values
Note: P may not be used with T, plus or minus ($EC="M2")
```

**Return:** Returns numexp edited as per code rounded to int decimal places if int is specified.

**Standard:** Complies exactly

**Example:**

```mumps
$FN(1234.567,"T+,",2) -> 1,234.57+
```

### `$G[ET]`

**Form:**

```text
$G(variable[,expr])
```

**Return:** The value of variable if defined, else expr (default null).\
Note expr (if specified) is always evaluated.

**Standard:** Complies exactly

**Example:**

```mumps
$G(^DATABASE(1),"Undefined") -> "Undefined" if $D(^DATABASE(1))#2=0
```

### `$J[USTIFY]`

**Form:**

```text
$J(expr,int1[,int2])
```

**Return:** expr space padded on the left to a length of int1 characters.\
If int2 is specified, expr is first rounded to int2 decimal places.

**Standard:** Complies exactly

**Example:**

```mumps
$J("ABC",5) -> " ABC"
$J(.456,6,2) -> " 0.46"
```

### `$L[ENGTH]`

**Form:**

```text
$L(expr1[,expr2])
```

**Return:** If expr2 is specified, returns the number plus one of the\
nonoverlapping occurances of expr2 in expr1 or if expr2 is\
the empty string returns 0.\
If expr2 is not specified, returns a count of characters in expr1.

**Standard:** Complies exactly

**Example:**

```mumps
$L("ABC") -> 3
$L("ABC,DEF,GHI",",") -> 3
```

### `$NA[ME]`

**Form:**

```text
$NA(variable[,int])
```

**Return:** If int unspecified or greater than the number of subscripts in
variable, return full name of variable. If int is less that zero,
throw error M39. If int is zero return name of unsubscripted variable.
Else, return variable name and int subscripts up to total number.

**Standard:** Complies exactly

**Example:**

```mumps
$NA(A(1,2,3),0) -> "A"
S %=$D(^A(1,2,3)) W $NA(^(6)) -> ^A(1,2,6)
```

### `$O[RDER]`

**Form:**

```text
$O(subscripted variable[,int])
where int must be 1 or -1
```

**Return:** The next (int = 1 or not specified) or previous (int = -1) element
at the specified level. The empty string may be specified as a seed.
The collating sequence used is the MUMPS collating sequence.

**Standard:** Complies exactly using the MUMPS collating sequence

**Example:**

```mumps
K A S A(1,2)="",A(1,4)="" then
$O(A(1,"")) -> 2
$O(A(1,""),1) -> 4
$O(A(1,2)) -> 4
$O(A(1,4),-1) -> 2
```

**Extended form:** `$O[RDER](glvn[,dir[,target]])`

Works like `$O[RDER]`, but it sets *target* to the value of
the returned node (not the input node), if it has a value. At the end
of traversal or for a node without a value, the target is unchanged.

### `$P[IECE]`

**Form:**

```text
$P(expr1,expr2[,int1[,int2]])
int1 defaults to 1, int2 defaults to int1
```

**Return:** Returns the substring of expr1 bounded by but not including the int1th
to int2th occurance of expr2 in expr1.\
Note: May also be used as the destination for the SET command.

**Standard:** Complies exactly

**Example:**

```mumps
$P("ABC,DE,FG,H,I",",",2,4) -> "DE,FG,H"
```

### `$QL[ENGTH]`

**Form:**

```text
$QL(name-expr)
where name-expr evaluates to the name of a variable
```

**Return:** Returns the number of subscripts in the name

**Standard:** Complies exactly

**Example:**

```mumps
$QL("A(3)") -> 1
S %=$D(^A(1,2,3)) W $QL($NA(^(6))) -> 3
```

### `$QS[UBSCRIPT]`

**Form:**

```text
$QS(name-expr,int)
where name-expr evaluates to the name of a variable
```

**Return:** If int = -1 returns the environment if provided\
If int = 0 returns the un-subscripted variable name\
Else returns the intth subscript if it exists

**Standard:** Complies exactly

**Example:**

```mumps
$QS("^ABC(1,6,2)",2) -> 6
```

### `$Q[UERY]`

**Form:**

```text
$Q(variable[,int])
where int must be 1 or -1
```

**Return:** The next (int = 1 or not specified) or previous (int = -1) record
in the database or local variable table. The use of this function
causes the naked indicator to point at variable.\
The returned value will include an environment value only if the
original specification did.

**Standard:** Complies with the exception that the standard does not allow the second argument.
The standard states "The use of this function causes the naked
indicator and \$REFERENCE to become empty." This has not been done.

**Example:**

```mumps
K A S A(4,3)="" W $Q(A) -> "A(4,3)"
```

**Extended form:** `$Q[UERY](glvn[,dir[,target]])`

Works like `$Q[UERY]`, but it sets *target* to the value of
the returned node, if any. At the end of traversal the target is unchanged.
For all three functions, the target must be an ordinary local or global
variable, not a special variable or SSVN.

### `$R[ANDOM]`

**Form:**

```text
$R(int)
where int is not less than one ($EC = "M3" if int<1)
```

**Return:** Returns a random number in the range 0 to int-1.

**Standard:** Complies exactly

**Example:**

```mumps
$R(1) -> 0
```

### `$RE[VERSE]`

**Form:**

```text
$RE(expr)
```

**Return:** expr in the reverse order

**Standard:** Complies exactly

**Example:**

```mumps
$RE("ABC") -> "CBA"
```

### `$S[ELECT]`

**Form:**

```text
$S(tve1:expr1[,tve2:expr2[,...]])
tve is a truth value expression
```

**Return:** exprn where tven is the first true tve else error "M4"

**Standard:** Complies exactly

**Example:**

```mumps
K A W $S($D(A):1,1:4) -> 4
```

### `$ST[ACK]`

**Form:**

```text
$ST(int[,code])
where int is -1, 0, 1 to $ST(-1)
and code is PLACE, MCODE, ECODE (case insensitive)
```

**Return:**

```text
$ST(-1) returns the largest value for which $ST(value) returns a non-empty string.
$ST(0) returns an implementation specific value indicating how this
process was started, either RUN or JOB.
$ST(n) where n is 1 to $ST(-1) returns how this level of process stack
was created (one of DO, XECUTE, $$ or an error code like ",M6,").
While int is zero or greater, the following codes may be used:
ECODE the list of ecodes added at this level
MCODE the source line of code identified by "PLACE" below
PLACE the location of a command at this stack level as follows:
a) if int is not equal to $STACK and $ST(int,"ECODE") is
    empty, the last command executed.
b) if int is equal to $STACK and $ST(int,"ECODE") is
    empty, the currently executing command.
c) if $ST(int,"ECODE") is not empty, the last command to
    start execution while $ST(int,"ECODE") was empty.
```

**Standard:** Complies exactly

**Example:**

```mumps
$ST(1) -> "DO"
```

### `$T[EXT]`

**Form:**

```text
$T(entryref)
where entryref is TAG[^ROU] or +OFF[^ROU]
and ROU defaults to the current routine
```

**Return:** The content of the specified line of the source routine.\
Specifically \$T(+n^ROU) is equivalent to ^\$ROUTINE("ROU",n).\
The exception to this is +0 returns the routine name.

**Standard:** Complies exactly

**Example:**

```mumps
$T(+0^ROU) -> ROU
$T(+0) -> current routine name
```

### `$TR[ANSLATE]`

**Form:**

```text
$TR(expr1,expr2[,expr3])
```

**Return:** expr1 with each character contained in expr2 removed and replaced
with the character in the same position in expr3 if provided.

**Standard:** Complies exactly

**Example:**

```mumps
$TR("ABCDEF","FED","*$") -> "ABC$*"
```

### `$V[IEW]`

**Form:**

```text
$V(channel,offset[,size[,data]])
```

**Return:** Data for a 'read' of null for a 'write'.\
A 'write' is done when arg4 (data) is provided.\
If size is 1 (default), 2 or 4 the data is integer else string.

**Standard:** As the standard is so vague, anything complies exactly

**Example:**

```mumps
W $V(-1,20,2) ; Index for first key in block
```

### `$ZINCR[EMENT]`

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
name. For more information see [README.OOP](../README.OOP) and see the example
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

## External calls

Note: The name of an Xcall may not be abbreviated.

### `$&%DIRECTORY` - Examine host directory

**Form:**

```text
$&%DIRECTORY(filespec or null)
```

**Return:** Next matching file - null when done

**Example:**

```mumps
S DIR(1)=$&%DIRECTORY("/home/*") ;Setup for directory
F I=2:1 Q:DIR(I-1)=""  S DIR(I)=$&%DIRECTORY("") ;Get remaining entries (if any)
```

### `$&%ERRMSG` - Get text version of an error code

**Form:**

```text
$&%ERRMSG(error_code)
```

**Return:** text version of the error

**Example:**

```mumps
W $&%ERRMSG("M1") -> "Naked indicator undefined"
```

### `$&%FILE` - Obtain information on a file or Device

**Form:**

```text
$&%FILE(filespec,param)
```

**Return:**

```text
Param    Returns
EXISTS  true (1) if the file/device exists else 0
SIZE        size of the file in bytes, error if the file doesn't exist
```

**Example:**

```mumps
W $&%FILE("/home/fred/.Xdefaults","EXISTS") ;Check for file
```

Further parameters:

`$&%FILE(path,"ATIME")`

Returns the last access time for *path* in horolog format.

`$&%FILE(path,"MTIME")`

Returns the last modification time for *path* in horolog format.

`$&%FILE(path,"CTIME")`

Returns the last time when the file status changed for *path* in horolog format.

### `$&%FORK` - Create another process identical to current

**Form:**

```text
$&%FORK(dummy)
```

**Return:** Failure: 0\
Success (parent): Child MUMPS job number\
Success (child): Minus (Parent MUMPS job number)

**Example:**

```mumps
S JN=$&%FORK("") ;Create duplicate process
```

### `$&%GETENV` - Get value of an environment variable

**Form:**

```text
$&%GETENV(environment)
```

**Return:** Content of specifiec environment variable.

**Example:**

```mumps
S ED=$&%GETENV("EDITOR") ;Get value of EDITOR
```

### `$&%HOST` - Do host/ip lookup

**Form:**

```text
$&%HOST(spec,param)
```

**Return:**

```text
Param  Returns
IP          ip address of specified host name
NAME  hostname of the current or specified machine
```

**Example:**

```mumps
W $&%HOST("fred.local","IP") ;Get ip address
W $&%HOST($&%HOST("","NAME"),"IP") ;Get current sys ip
```

`$&%HOST("<client>","NAME")`


Returns the hostname/IP of current remote shell user.

### `$&%IC` - Check the database

**Form:**

```text
$&%IC(vol,flag)
where flag: -2 means validate and fix the map block
                     -1 means validate the map block
                     0 means check entire database
                     blk means check blk and descendants
```

**Return:** Number of errors found - errors are printed on \$IO

**Example:**

```mumps
S ERR=$&%IC(1,0) ;Check the database
```

### `$&%OPCOM` - Log a message or write on a device

**Form:**

```text
$&%OPCOM("message"[,device])
```

**Return:** null string

**Example:**

```mumps
S %=$&%OPCOM("Invalid login attempt on "_$P($D,",",3)) ;Log it
S %=$&%OPCOM("Hello there","/dev/ttyd0")
```

### `$&%ROUCHK` - Check compile syntax for a routine

**Form:**

```text
$&%ROUCHK(routine)
```

**Return:** zero

**Example:**

```mumps
S %=$&%ROUCHK("ROU") ;Check syntax of ROU
```

### `$&%SETENV` - Set value of an environment variable

**Form:**

```text
$&%SETENV(environment,value)
```

**Return:** null

**Example:**

```mumps
S dummy=$&%SETENV("EDITOR","xed") ;Change EDITOR to xed
```

### `$&%SIGNAL` - Send unix signal to process

**Form:**

```text
$&%SIGNAL(pid,sig)
```

**Return:** 1 if OK, 0 on fail, error M99 if pid\<1 or sig\<0 or sig\>31

**Example:**

```mumps
S %=$&%SIGNAL(pid,0) ;Check to see if pid is still there
```

### `$&%SPAWN` - Spawn a host o/s process

**Form:**

```text
$&%SPAWN(command)
```

**Return:** null string

**Example:**

```mumps
S %=$&%SPAWN("stty onlcr;ls -l /home/joe;stty -onlcr")
```

### `$&%VERSION` - Obtain implementation and version

**Form:**

```text
$&%VERSION("NAME") - The argument is ignored
NOTE: This is for compatability with VAX-DSM
```

**Return:** Current MUMPS version, O/S and build date/time

**Example:**

```mumps
$&%VERSION("NAME") -> "MUMPS V1.60 for Darwin x86_64 Built Oct 13 2012 at 09:44:52"
```

### `$&%WAIT` - Wait on a child process

**Form:**

```text
$&%WAIT(pid,type) - type may be "BLOCK" to block
```

**Return:** Error or "pid number#error\_code#terminate signal number"

**Example:**

```mumps
S %=$&%WAIT(PID) ; Wait for child
```

### `$&%ZWRITE` - Dump local symbols

**Form:**

```text
$&%ZWRITE(0) - The argument is ignored
     NOTE: This is for compatability with VAX-DSM
or $&%ZWRITE(global_ref) All local variables are stored as subscripts of global_ref with their data.
```

**Return:** null string

**Example:**

```mumps
S %=$&%ZWRITE(0) ;Dump the entire local symbol table to $IO
```

### `$&E` - Edit a string

**Form:**

```text
$&E(expr[,param]) where param may be numeric or string as follows
Num Str Meaning
     1  P   trim Parity
     2  D  Discard all spaces and tabs
     4  C  discard all Control characters
     8  B  discard Beginning spaces and tabs
   16  R  Reduce spaces and tabs to one space
   32  U  convert lower case to Upper case
   64   L  convert upper case to Lower case
 128  T  discard Trailing spaces and tabs
 256  Q  preserve Quoted (except for parity trim)
The default action if param is omitted is 445 which is 1+4+8+16+32+128+256 or "PCBRUTQ".
```

**Return:** Returns an edited form of the expression

**Example:**

```mumps
$&E("     this is       JUNK   ") -> "THIS IS JUNK"
```

`$&%E(expr,"H")`

Returns the integer part of the numeric expression as an uppercase
hexadecimal string. The supported range is -2147483648 through 4294967295;
negative integers use their 32-bit unsigned representation. Values outside
that range generate an error. The original spelling `$&E(expr,"H")` is
also supported.

### `$&DEBUG` - Dump info on console

**Form:**

```text
$&DEBUG(param) as follows
Param Dumps to Console
RBD    Routine Buffer Descriptors
LTD     Lock Table Descriptors
SEMS Semaphores
```

**Return:** null

**Example:**

```mumps
W $&DEBUG("LTD") ; Dump the lock table descriptors
```

### `$&PASCHK` - Check a user password

**Form:**

```text
$&PASCHK(user,password)
```

**Return:** Returns 1 if valid else 0

**Example:**

```mumps
I '$&PASCHK(USR,PASS) W "Access failed",! H ;Check the password
```

### `$&V` - Screen address

**Form:**

```text
$&V(line,col)
```

**Return:** The escape sequence to address to line lin, column col on an ANSI standard terminal.

**Example:**

```mumps
$&V(10,40) -> $C(27,91,49,48,59,52,48,72)
```

### `$&X` - Simple checksum

**Form:**

```text
$&X(expr)
```

**Return:** The sum of the ASCII values of all characters in expr.

**Example:**

```mumps
$&X("ABC") -> 198
```

### `$&XRSM` - CCITT Cyclic Redundancy Check

**Form:**

```text
$&XRSM(expr)
```

**Return:** A three byte CRC (no longer used).

**Example:**

```mumps
$&X("ABC") -> "%GC"
```

## Variables

### `$D[EVICE]`

**Return:** 0 or 1,error\_code,error\_text If piece 1 is 0, returns a full\
description of the channel in piece 3 (eg. file/device name\
or ip address port) and the type in piece 2 where the type is:\
1 - disk file\
2 - tcpip\
3 - local pipe\
4 - device

**Standard:** Complies exactly except may not be set.

**Example:**

```mumps
$D -> "0,2,203.18.85.33 80"
```

### `$EC[ODE]`

**Return:** null or all current MUMPS errors surrounded with commas

**Standard:** Complies exactly

**Example:**

```mumps
$EC -> ""
```

### `$ES[TACK]`

**Return:** Additional stack levels since last NEW \$ES. May be NEWed.

**Standard:** Complies exactly

**Example:**

```mumps
$ES -> 0
```

### `$ET[RAP]`

**Return:** Set to code to execute in the event of an error. May be NEWed and SET.

**Standard:** Complies exactly

**Example:**

```mumps
$ET -> "D ^%ERROR"
```

### `$H[OROLOG]`

**Return:** number of days since 31 Dec 1840, comma, number of seconds since midnight.

**Standard:** Complies exactly

**Example:**

```mumps
$H -> 57623,29373 (Wednesday 07 Oct 1998 08:09:33)
```

### `$I[O]`

**Return:** The current io channel.

**Standard:** Complies exactly

**Example:**

```mumps
$I -> 0
```

### `$J[OB]`

**Return:** Process Identification Number (Note, this is not the O/S PID).

**Standard:** Complies exactly

**Example:**

```mumps
$J -> n
```

### `$K[EY]`

**Return:** Control sequence which terminated the last read from the current
device. May be set.

**Standard:** Complies exactly

**Example:**

```mumps
$K -> $C(27,91,65) ;The key/p
```

### `$P[RINCIPAL]`

**Return:** The principal io device (if any).

**Standard:** Complies exactly (always returns 0)

**Example:**

```mumps
$P -> "0"
```

### `$Q[UIT]`

**Return:** Returns 1 if the current level was invoked as an extrinsic function.
Else returns 0.

**Standard:** Complies exactly

**Example:**

```mumps
$Q -> 0
```

### `$R[EFERENCE]`

**Return:** Returns the name of the global variable that defined the current value
of the "naked indicator" (or is empty when the "naked indicator" is
currently undefined).

**Standard:** This is not defined in the standard.

**Example:**

```mumps
$R -> ""
```

### `$ST[ACK]`

**Return:** Returns the current level of the process stack.

**Standard:** Complies exactly

**Example:**

```mumps
$ST -> 0
```

### `$S[TORAGE]`

**Return:** Number of free slots in the local symbol table.

**Standard:** Complies exactly

**Example:**

```mumps
$S -> n
```

### `$SY[STEM]`

**Return:** v,s where v is an integer value allocated by the MDC to an implementor
and s is defined by that implementor in such a way as to be able to be
unique for all the implementor's systems.

**Standard:** Complies exactly

**Example:**

```mumps
$SY -> "50,MUMPS V1.60 for Darwin x86_64 Built Oct 13 2012 at 09:44:52"
```

### `$T[EST]`

**Return:** Returns 1 if the last IF or OPEN, LOCK, JOB or READ with timeout was
successful, else returns 0.

**Standard:** Complies exactly

**Example:**

```mumps
$T -> 0
```

### `$X`

**Return:** Approximate horizontal position of the cursor on the current device.

**Standard:** Complies exactly

**Example:**

```mumps
$X -> 0
```

### `$Y`

**Return:** Approximate vertical position of the cursor on the current device.

**Standard:** Complies exactly

**Example:**

```mumps
$Y -> 0
```

### `$TL[EVEL]`

**Return:** The transaction level: 0 outside a transaction.

**Standard:** Extension

### `$TR[ESTART]`

**Return:** How many times the current transaction has restarted. It is 0
outside a transaction and after `TCOMMIT`.

**Standard:** Extension

### `$ZH[OROLOG]`

Similar to `$H[OROLOG]`, but returns fractional seconds with
microsecond resolution (six fractional decimal digits).

## Operators

All operators comply exactly with the standard.

| Operator | Name | Use | Example |
| --- | --- | --- | --- |
| `_` | Underscore | String concatenation | `"A"_"B" -> "AB"` |
| `+` | Plus | Addition | `1+1 -> 2` |
| `-` | Minus | Subtraction | `4-3 -> 1` |
| `*` | Asterix | Multiplication | `2*2 -> 4` |
| `/` | Slash | Division | `8/2 -> 4` |
| `\` | Back slash | Integer division | `5\2 -> 2` |
| `#` | Hash | Modulo | `5#2 -> 1` |
| `**` | Asterix Asterix | Raise to the power | `3**2 -> 9` |
| `=` | Equals | Equality test | `2=2 -> 1` |
| `<` | Less than | Compare for less than | `1<2 -> 1` |
| `>` | Greater than | Compare for greater than | `1>2 -> 0` |
| `]` | Right square bracket | Compare for follows | `"B"]"A" -> 1` |
| `[` | Left square bracket | Contains | `"ABC"["A" -> 1` |
| `]]` | Right square bracket Right square bracket | Sorts after | `" "]]2 -> 1` |
| `'` | Single quote | Logical not - may be used with any relational operator or expression | `'4 -> 0` |
| `&` | Ampersand | Logical and | `4&0 -> 0` |
| `!` | Exclamation | Logical or | `4!0 -> 1` |
| `?` | Question | Pattern match - see following section on Pattern Match | `"ABC"?1.UNP -> 1` |
| `@` | Commercial at | Indirection - see following section on Indirection | `S A="B",@A=1 sets B to 1` |

**Note:** All MUMPS operations are performed in a strict left to right order.
For example: 1+2\*3 -\> 9\
Parentheses () may be used to alter this order.\
For example: 1+(2\*3) -\> 7

### Pattern Match

```text
Code   Class              Valid characters
  A        Alphabetic     A -> Z, a -> z
  C        Control           0 -> 31, 127 -> 255
  E        Everything     0 -> 255
  L         Lower case   a -> z
  N       Numeric          0 -> 9
  P       Punctuation   32 -> 47, 58 -> 64, 91 -> 96, 123 -> 126
  U      Upper case     A -> Z
  lit      Literal              as specified
```

A pattern is specified as a list of one or more patternatoms.\
A patternatom consists of a minimum, dot, maximum and one or more codes
where at least one of minimum, dot, maximum must be specified and
the default minimum is zero and the default maximum is infinite.
If the dot is not used then an exact number of that patternatom is required.

Alternation where a number of patternatoms may be enclosed in parathensis
separated by commas indicates logical or of each specified patternatom.
eg: 2(1U,1N,1P) -\> 2UNP

### Indirection

There are two forms of indirection, these are Name indirection and argument indirection.
Name indirection is where the name of a variable (or part of the name of a
variable) is replaced by @ind (or @ind@).\
For example: S A="ABC" W @A will write the contents of ABC\
and W @A@(1) will write the contents of ABC(1)\
S A="ABC(2)" W @A@(1) will write the contents of ABC(2,1)\
Argument indirection is where one or more arguments are replaced by @ind.
For example: S A="B=1,C=2" S @A will assign 1 to B and 2 to C\
Note: Argument indirection may not be used with the BREAK, FOR
and VIEW commands.

## Structured System Variables

The names of ssvs are case insensitive and may be abreviated to ^\$x where x is the first alphabetic character in the name of the ssv.

Note: \$QUERY() may not be used on any ssvn.\
MERGE may not be used on any ssvn except to compile a routine into ^\$ROUTINE (eg. M ^\$R("name")=^UTILITY(\$J).)

### `^$GLOBAL`

**Form:**

```text
^$G(name)=""
```

**Use:** Provides a list of all globals in a UCI\
\$ORDER() may be used for the global name.\
^\$GLOBAL(name) returns the block number of the top pointer block for the global 'name'.
^\$GLOBAL("\$GLOBAL") returns the global directory block number.
^\$GLOBAL("\$GLOBAL","JOURNAL") sets/returns the default journal action.
^\$GLOBAL(name,"CHARACTER") will return "M".\
^\$GLOBAL(name,"JOURNAL") may be set to 1 to journal the global.
This ssv may be used as the source of any MUMPS command but may
not be used as the destination except that ...,"JOURNAL") may be set.

**Standard:** Does not provide collation sequence.

**Example:**

```mumps
S G="" F S G=$O(^$G(G)) Q:G="" W G,! ;List all globals in this UCI
```

### `^$JOB`

**Form:**

```text
^$J(job#)=""
```

**Use:** Provides a list of all jobs in the environment, this ssv exists once
for each environment and is assumed to be in UCI number 1, volset 1.
^\$JOB returns the maximum permitted number of jobs.\
\$ORDER() may be used for the job number only. It returns the job
numbers of currently active jobs only.\
The following second etc level subscripts are also provided.

**Standard:** Does not provide character information. Does provide additional info.

**Example:**

```mumps
W ^$J(JN,"$REFERENCE"),!,^$J(JN,"$STACK",^$J(JN,"$STACK"),"MCODE"),!
;Write last global reference and current routine line source for job JN
K ^$J(104) ;Abort job 104
K ^$J ;Shutdown the system
```

| Subscript | Contains | Setable |
| --- | --- | --- |
| \$IO | Current channel number | no |
| \$IO,ch# | Name of device/file on chan | no |
| \$REFERENCE | Last global reference | no |
| \$STACK | Current stack level | no |
| \$STACK,lev | as for \$STACK(level) | no |
| \$STACK,lev,MCODE | as for \$STACK(level,MCODE) | no |
| \$STACK,lev,PLACE | as for \$STACK(level,PLACE) | no |
| CHARACTER | Always returns "M" | no |
| COMMANDS | Number of commands executed | no |
| dgp_pipeline | Pipelined remote SET/KILL of the current job (0 or 1), see [Remote volume sets](#remote-volume-sets) | yes, own job only |
| GLOBAL | Global environment (uci#) | by cur job |
| GLOBAL_VOL | Global environment (volset#) | by cur job |
| GREFS | Number of global references | no |
| LOCK | Lock environemnt (uci#) | by cur job |
| LOCK_VOL | Lock environemnt (volset#) | by cur job |
| OWNER | Name of owner | no |
| OWNER_ID | Id number of owner | yes with priv |
| PID | Operating system process id | no |
| PRECISION | Current arithmetic precission | yes |
| PRIORITY | Current process priority | yes with priv |
| PRIV | Current process privilege | yes with priv |
| PROCESS_START | Date,Time process started | no |
| ROUTINE | Routine environment (uci#) | by cur job |
| ROUTINE_NAME | Routine name | no |
| ROUTINE_VOL | Routine environment (volset#) | by cur job |
| trusted_bitvectors | Current job trusted `$ZBIT` mode (0 or 1) | yes, own job only |
| ZJU | Journal user extra data | yes |

This ssv may be used as the source of any MUMPS command and a ^\$J(n)
node may be KILLed by a privileged (or same) user or process.\
Note: K ^\$J is a signal to shutdown the environment.

### `^$LOCK`

**Form:**

```text
^$L(variable_reference)=owning_job#,lock_count
```

**Use:** Provides a list of all LOCKs held in a UCI.\
This ssv may be used as the source of any MUMPS command and may be
KILLed by suitably privileged jobs.

**Standard:** The standard is too vague to say

**Example:**

```mumps
S L="" F S L=$O(^$L(L)) Q:L="" W ^$L(L),?10,L,! ;List all locks
```

### `^$ROUTINE`

**Form:**

```text
^$R("routine_name")=""
```

**Use:** Provides storage for all routines in a UCI as:\
^\$ROUTINE("name",0)=compiledcode\
^\$ROUTINE("name",line#)=linesource\
This ssv may be used as the source of any MUMPS command and may be
MERGEd and KILLed by suitably privileged jobs. Note that a MERGE
to ^\$R() must be from a suitable source - this re-stores the routine
source and compiles it into ^\$R(name,0). \$ORDER is available.\
MERGE ^\$R(rou)=^\$R(rou) may be used to re-compile a routine.\
^\$ROUTINE(name,"CHARACTER") will return "M".

**Standard:** Provides more.

**Example:**

```mumps
M ^$R("TESTROU")=^UTILITY($J)
```

Large compiled routines are stored in several nodes, see [Routine object size](#routine-object-size).

### `^$SYSTEM`

**Form:**

```text
^$S(...)=data
```

**Use:** Provides system specific data (eg. database statistics)\
This ssv may be SET and KILLed by suitably privileged jobs where indicated.
\$ORDER is available for ^\$S("VOL","") and ^\$S("VOL",n,"UCI","").

**Standard:** Does not conform.

**Example:**

```mumps
W ^$S("VOL",1,"dbget") ; Print DB Gets
S ^$S("VOL",1,"UCI",2)="FRED" ; Create environment
```

| Subscript | Contains | Setable |
| --- | --- | --- |
| \$NEXTOK | Enable/Disable `$NEXT` | set with priv |
| BACKUP_FILE | Backup file name | set with priv |
| BACKUP_TYPE | Type of backup FULL, CUMULATIVE or SERIAL | set with priv |
| BACKUP_VOLUMES | Backup VOL masks OR VOL index to restore | set with priv |
| COMPIDXLOC | Compile indexed locals. | set with priv |
| COMPMSG | Last routine compilation message. | no |
| DGP_ID | Network ID of the MUMPS environment | no |
| DGP_LINK | Server daemons used by the DGP link, default 1 (started at the first remote mount), 0 stops it | set with priv |
| DGP_LINK_BATCH | Requests in one message of the DGP link, default 24 | set with priv |
| DGP_LINK_WINDOW | Messages under way per connection of the DGP link, default 2 | set with priv |
| DGP_LOCK_TIMEOUT | LOCK timeout for network locks (0-60sec) | set with priv |
| DGP_PORT | Base port number for network daemons | no |
| DGP_RECV_TIMEOUT | Client-side recv timeout in seconds, default 60 | set with priv |
| DGP_REPCLIENT_TIMEOUT | Timeout for replica connections (2-60sec) | set with priv |
| DGP_REPSERVER_TIMEOUT | Timeout for replication server connections (0-60sec) | set with priv |
| DGP_ROUTINE_AGE | Max. remote routine age in routine cache (0-60sec) | set with priv |
| DGP_SEND_TIMEOUT | Server-side send timeout in seconds | no |
| DGP_URL | Transport URL for network daemons | no |
| DQLEN | Dirty queue length | no |
| EOK | Enable/Disable exponent junk | set with priv |
| MAXRESTTIME | Maximum daemon rest time | set with priv |
| OFFOK | Enable/Disable DO/GO offset | set with priv |
| PRECISION | Current arithmetic precision | yes |
| REPLICA,n,CASCADED | Cascaded replication | set with priv |
| REPLICA,n,CONNECTION | Replica connection URL | set with priv |
| REPLICA,n,ENABLED | Replica status | set with priv |
| REPLICA,n,POSITION,vol | Journal position stored by an optional replica | no |
| REPLICA,n,START | `BACKUP` or `END`: where to restart an optional replica | set with priv |
| REPLICA,n,STATUS | State of an optional replica | no |
| REPLICA,n,TRANTAB,m | Replica TRANTAB table | set with priv |
| REPLICA,n,TYPE | `OPTIONAL` or the default MANDATORY, see [OPTIONAL replicas](#optional-replicas) | set with priv |
| RESTORE_FILE | Volume file to restore from backup | set with priv |
| RESTTIME | Daemon rest time | no |
| TRANTAB,n | `dest_global=source_glob`, see [Translation table](#translation-table) | set with priv |
| TRANVAR | Translate `^VAR` from every UCI | set with priv |
| TSIZE | sizeof(time_t) | no |
| VOL,n,BACKUP_REVISION_NUMBER | Backup revision number | set with priv |
| VOL,n,BACKUP_RUNNING | Volume backup is running | read-only |
| VOL,n,TXID | Last block version issued: every change of a block takes the next number, the block header keeps it | read-only |
| VOL,n,BLOCK | Block size for volume set n | no |
| VOL,n,BLOCKS_CHANGED | Number of blocks changed | set with priv |
| VOL,n,FILE | file for volset n | set with priv  (to mount volset) |
| VOL,n,FREE | Number of free blocks in volume | no |
| VOL,n,GLOBAL_BUFFER_SIZE | Global buffer (in MB) | set with priv |
| VOL,n,GLOBAL_BUFFER_SYNC | Volume sync in seconds | set with priv |
| VOL,n,HEADER | Header block size for volume n | no |
| VOL,n,JOURNAL_AVAILABLE | Current journal status | no |
| VOL,n,JOURNAL_BUFFER_SIZE | Journal buffer (in KB) | set with priv |
| VOL,n,JOURNAL_FILE | Journal file (incl path) | set with priv |
| VOL,n,JOURNAL_REQUESTED | Enable/Disable journal | set with priv |
| VOL,n,JOURNAL_SIZE | Current journal file size | yes, to 0 to zero the journal |
| VOL,n,NAME | Name of volume set | yes, in single user mode |
| VOL,n,param | Usage parameters for vol set | no |
| VOL,n,PROTECTED | Protect volume (no access) | set with priv |
| VOL,n,READONLY | Read-only volume | set with priv |
| VOL,n,SIZE | Size of volume set in blocks | yes, in single user mode |
| VOL,n,TRACK_CHANGES | Track block changes in VOL | set with priv |
| VOL,n,UCI,n | Environment (UCI) name | yes (to create UCI) |
| VOL,n,WRITELOCK | Writable status of volume set | yes (to 1 or 0) |
| ZMINSPACE | Min. free space in blocks | set with priv |
| ZOTDATA | Zero free blocks | set with priv |

The `VOL,n,param` usage parameters are:

| Parameter | Contains |
| --- | --- |
| blkalloc | Block Allocates |
| blkdeall | Block Deallocates |
| blkreorg | Block Reorganizes |
| dbdat | Global \$DATAs |
| dbget | Global Gets |
| dbkil | Global Kills |
| dbord | Global \$ORDERs |
| dbqry | Global \$QUERYs |
| dbset | Global Sets |
| diskerrors | Physical disk errors |
| lastok | Search Last Successes |
| lasttry | Search Last Tries |
| logrd | Logical Block Reads |
| logwt | Logical Block Writes |
| phyrd | Physical Block Reads |
| phywt | Physical Block Writes |
| dirty | No. of dirty blocks |
| dqstall | Dirty Queue Stalled |
| gbswait | No. of waits before global write |
| gbwait | No. of waits before global read |
| gqstall | Garbage Queue Stalled |
| lastwtok | Last Write Success |
| lastwttry | Last Write Tries |
| lckwait | No. of waits before `LOCK` |
| rdwait | No. of waits because of block read |

## MUMPS Sequential IO

### Introduction

MUMPS IO may be performed to the following classes:

```text
Devices
Files
Network
Pipes
```

The MUMPS commands that are used to do IO are:

```text
OPEN
USE
WRITE
READ
CLOSE
```

How to use these commands with each class is discussed below.

### Buffering

In MUMPS files are buffered: the `READ` and `WRITE` commands buffers
their input/output respectively.

### Input terminators

In a `USE` command you can specify the input terminators with the
`TERMINATOR=$C(n,...)` parameter. The terminators are **not** restricted
to the control characters, any character can be specified.

The 0 to 31 restriction mentioned for `TERMINATOR` below no longer applies.

### Devices

The Device class includes such things as the console, serial lines (terminals or printers), parallel ports (printers) and pseudo terminals (xterms).
Standard in (stdin) or MUMPS channel 0 (zero) is usually of class Device.

#### OPEN for Devices

NOTE: OPEN may not be used with MUMPS channel 0.

The OPEN command is of the form:

```text
OPEN channel:(device:mode)[:timeout[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive.
device is the full device specification - like /dev/cuaa0.
mode is one of:
    IO - open the device for both Reading and Writing
    READ - open the device for Reading only
    WRITE - open the device for Writing only
timeout is the optional time in seconds to wait for the device.
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

For example:

```mumps
OPEN 1:("/dev/lpt0":"W") ;Open the printer for writing
```

#### USE for Devices

The USE command is of the form:

```text
USE channel[:parameters[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive. parameters are zero or more
    of the following. If more than one parameter is supplied, they must be enclosed in
    parenthesis () and separated with colons.
    TERMINATOR=$C(n,...) Specify the input terminators. All input terminators must
        be in the range of ASCII 0 to ACSII 31. The special case of $C(13,10)
        requires both characters to be in the input stream to terminate input. The
        terminating character(s) is/are returned in the special variable $KEY.
    The default input terminator for this class is $C(13).

    OUTPUT=$C(n,...) Specify the output terminators to output when WRITE ! is
        executed. This may be up to 6 (six) characters.
    The default output terminators for this class are $C(13,10).

    [NO]CONTROLC Enable/Disable interuption of a running process.
    NOTE: This applies to stdin only and defaults to CONTROLC.

    [NO]CONTROLT Enable/Disable mimi process status.
    NOTE: This applies to stdin only and defaults to CONTROLT.

    [NO]ESCAPE Enable/Disable escape sequence processing. When enabled, escape
        sequences are returned in the variable $KEY.
    The default for this class is ESCAPE.

    [NO]ECHO Enable/Disable character echo.
    The default for this class is ECHO.

    DELETE= Define the character delete key as NONE, BACK $C(8), DELETE $C(127) or
        BOTH $C(8) and $C(127).
    The default for this class is DELETE=DELETE.
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

#### WRITE for Devices

The WRITE command is of the form:

```text
WRITE comma separated list of writearguments
```

where writearguments are:

```text
# output terminator, page feed combination
! carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
expression - output any valid MUMPS expression
*intexpr - output the ASCII character intexpr#256
```

#### READ for Devices

The READ command is of the form:

```text
READ comma separated list of readarguments
```

where readarguments are:

```text
# output terminator, page feed combination
! output carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
variable[#count][:timeout] - input data to a maximum length of [#count] into a MUMPS
    variable.
*variable[:timeout] - input one ASCII character as an integer (0 to 255)
```

If :timeout is specified and is zero or a positive number, the system will wait that many seconds for data to become available. Should the read be a \*variable and a single character is received or should the \[#count\] be reached or a terminator be received, then \$TEST is set to 1. Else \$TEST is set to zero.
If the form READ "literal",VAR is used, all typeahead is canceled before the read is done.

#### CLOSE for Devices

The CLOSE command is of the form:

```text
CLOSE channel
```

Note: Closing channel 0 is ignored.

### Files

The File class includes text files (binary or ASCII).\
Standard in (stdin) or MUMPS channel 0 (zero) can be of class File.

#### OPEN for Files

NOTE: OPEN may not be used with MUMPS channel 0.

The OPEN command is of the form:

```text
OPEN channel:(file:mode)[:timeout[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive.
file is the full file specification - like /home/me/myfile.
mode is one of:
    APPEND - open the file for Writing and append to the end of the file
    READ - open the file for Reading only
    WRITE - open the file for Writing only and delete the current file
timeout doesn't do anything for a file
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

For example:

```mumps
OPEN 1:("/home/me/myfile":"W") ;Open myfile for writing
```

#### USE for Files

The USE command is of the form:

```text
USE channel[:parameters[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive. parameters are zero or more
    of the following. If more than one parameter is supplied, they must be enclosed in
    parenthesis () and separated with colons.
    TERMINATOR=$C(n,...) Specify the input terminators. All input terminators must
        be in the range of ASCII 0 to ACSII 31. The special case of $C(13,10)
        requires both characters to be in the input stream to terminate input. This
        is typically used for reading files created on DOS. The terminating
        character(s) is/are returned in the special variable $KEY.
    The default input terminator for this class is $C(10).

    OUTPUT=$C(n,...) Specify the output terminators to output when WRITE ! is
        executed. This may be up to 6 (six) characters.
    The default output terminator for this class is $C(10).
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

#### WRITE for Files

The WRITE command is of the form:

```text
WRITE comma separated list of writearguments
```

where writearguments are:

```text
# output terminator, page feed combination
! carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
expression - output any valid MUMPS expression
*intexpr - output the ASCII character intexpr#256
```

#### READ for Files

The READ command is of the form:

```text
READ comma separated list of readarguments
```

where readarguments are:

```text
# output terminator, page feed combination
! output carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
variable[#count] - input data to a maximum length of [#count] into a MUMPS variable.
*variable - input one ASCII character as an integer (0 to 255)
```

#### CLOSE for Files

The CLOSE command is of the form:

```text
CLOSE channel
```

Note: Closing channel 0 is ignored.\
A file may be deleted by opening it for WRITE then closing it. For example:

```text
OPEN 1:("file":"W") ;Open file to be deleted
CLOSE 1 ;Delete it
```

### Network

The Network class includes tcp socket connections (Server or Client).
Standard in (stdin) or MUMPS channel 0 (zero) can be of class Network.

#### OPEN for Network

NOTE: OPEN may not be used with MUMPS channel 0.

The OPEN command is of the form:

```text
OPEN channel:(port/address:mode)[:timeout[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive.
port/address is the port to be opened (Server) or the ip address space port (Client).
mode is one of:
    TCPIP - open the specified ip address/port combination (Client connection)
    SERVER[=n] - open the specified port in Server mode. When =n is specified fork
        each connection up to a maximum of n simultaneous jobs.
timeout specifies the time to wait for the connection to become available (Client) or to
    wait for a client to connect (Server).
An error will occur when a non-existant address is assessed after a specific time. Both
    the error and the time are O/S specific as follows:  linux FreeBSD Timeout (secs) 3
    60 Error Z313 Z260
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

For example:

```mumps
OPEN 1:("80":"S=5") ;Open http port as server
```

#### USE for Network

The USE command is of the form:

```text
USE channel[:parameters[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive. parameters are zero or more
    of the following. If more than one parameter is supplied, they must be enclosed in
    parenthesis () and separated with colons.
    TERMINATOR=$C(n,...) Specify the input terminators. All input terminators must
        be in the range of ASCII 0 to ACSII 31. The special case of $C(13,10)
        requires both characters to be in the input stream to terminate input. This
        is typically used for reading files created on DOS. The terminating
        character(s) is/are returned in the special variable $KEY.
    The default input terminator for this class is $C(13).

    OUTPUT=$C(n,...) Specify the output terminators to output when WRITE ! is
        executed. This may be up to 6 (six) characters.
    The default output terminator for this class is $C(13).
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

#### WRITE for Network

The WRITE command is of the form:

```text
WRITE comma separated list of writearguments
```

where writearguments are:

```text
# output terminator, page feed combination
! carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
expression - output any valid MUMPS expression
*intexpr - output the ASCII character intexpr#256
```

#### READ for Network

The READ command is of the form:

```text
READ comma separated list of readarguments
```

where readarguments are:

```text
# output terminator, page feed combination
! output carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
variable[#count] - input data to a maximum length of [#count] into a MUMPS variable.
*variable - input one ASCII character as an integer (0 to 255)
```

#### CLOSE for Network

The CLOSE command is of the form:

```text
CLOSE channel
```

Note: Closing channel 0 is ignored.

### Pipes

The Pipes class includes named unix pipes

#### OPEN for Pipes

The OPEN command is of the form:

```text
OPEN channel:(pipe:mode)[:timeout[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive.
pipe is the full pipe specification - like /home/me/mypipe.
mode is one of:
    NEWPIPE - open a new named pipe for reading.
    PIPE - open an existing named pipe for writing.
timeout doesn't do anything for a pipe
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

For example:

```mumps
OPEN 1:("/home/me/mypipe":"N") ;Open mypipe for reading
```

#### USE for Pipes

The USE command is of the form:

```text
USE channel[:parameters[:namespace]]
```

where:

```text
channel is the MUMPS channel number from 1 to 15 inclusive. parameters are zero or more
    of the following. If more than one parameter is supplied, they must be enclosed in
    parenthesis () and separated with colons.
    TERMINATOR=$C(n,...) Specify the input terminators. All input terminators must
        be in the range of ASCII 0 to ACSII 31. The special case of $C(13,10)
        requires both characters to be in the input stream to terminate input. This
        is typically used for reading files created on DOS. The terminating
        character(s) is/are returned in the special variable $KEY.
    The default input terminator for this class is $C(13,10).

    OUTPUT=$C(n,...) Specify the output terminators to output when WRITE ! is
        executed. This may be up to 6 (six) characters.
    The default output terminator for this class is $C(13,10).
namespace is optional and must be the name of a routine that performs any required
    control sequences. For example see %X364 from the distribution.
```

#### WRITE for Pipes

The WRITE command is of the form:

```text
WRITE comma separated list of writearguments
```

where writearguments are:

```text
# output terminator, page feed combination
! carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
expression - output any valid MUMPS expression
*intexpr - output the ASCII character intexpr#256
```

#### READ for Pipes

The READ command is of the form:

```text
READ comma separated list of readarguments
```

where readarguments are:

```text
# output terminator, page feed combination
! output carrige return, linefeed combination or specified out terminator
?n tab to character position n (leftmost posn is 0)
/cmd[(params)] to provide device specific control (see namespace)
variable[#count] - input data to a maximum length of [#count] into a MUMPS variable.
*variable - input one ASCII character as an integer (0 to 255)
```

#### CLOSE for Pipes

The CLOSE command is of the form:

```text
CLOSE channel
```

### MUMPS Web Server

The MUMPS web server is distributed as part of the utilities.

```text
Routines:       %WWW    Main Server Loop
                %WWW1   Subroutines
                %WWWU   Utilities
```

To start the MUMPS Web Server, as super user, J ^%WWW\
All documents accessed by the server are expected to be in ^%D as:

```text
        ^%D(index,0) = name
        ^%D(index,version,line) = data
        ^%D(name) = index
```

If the part of the name after the last dot is:

```text
        jpg or JPG      The file is a jpeg image
        gif or GIF      The file is a gif image
        class or CLASS  The file is a java class
        anything else   The file is text/html
```

Text files may be created and edited using ^%DED or the MCL commands DCHANGE and DSCAN.
A Directory of current documents may be obtained using ^%DD or the MCL command DDIRECT.
Also %WWWU may be used as a front end to the data in ^%D, providing:

```text
1. Edit a document
2. List documents
3. Delete a document
4. Import a document
```

```text
The server expects http commands like:

   GET /filename HTTP/1.0
and
   GET /?extrinsic&fld=data...

To get a trace dump of incoming data, S ^WWW=1 - the trace is saved in ^WWW(n)=data.

To log connections set ^WWWLOG=1.

For the filename case, the default name is index.html.
Any directory specified is ignored (eg /dir/file -> file).


For the extrinsic case, two arguments are passed by reference.
The first is an array of the data exactly as received from the browser.
The second is an array of the form (field)=data where the %nn values have been resolved.

If the return value is not null, it is displayed as an error message.

If the value of the top node of the first argument is not null, it is treated as a document to transmit.

The extrinsic may write data directly to the browser as the channel (10) is current when the extrinsic is accessed. There is no need for the extrinsic to return in this case, it may just halt.

An extrinsic interface could be added to %M, for example:

   < A HREF="?$$WWW^%25M&CMD=SHO%20SYS" > click here for SHO SYS < /A >

will give some system info - Note the 25 after the % is required as % is used as an escape character by http.
```

## More information

The additional MUMPS commands and functions are inspired by several
MUMPS implementations. If you want to know more please consult the
respective descriptions below:

- `KVALUE`, `KSUBSCRIPT` see "The Annotated M[UMPS] Standards" by Ed de Moel
- `$DATA()`,`$ORDER()`,`$QUERY()` see current Cache documentation
- `$LIST` functions see documentation of MiniM or Cache 2.1
- `$ZBIT` functions see documentation of GT.M or MiniM or Cache 2.1
- `$ZSEND()` is similar to \$ZMETHOD() of current Cache, but the inner
workings are entirely different. See [README.OOP](../README.OOP)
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
