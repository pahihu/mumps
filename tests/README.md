# Database regression tests

`make test-all` runs every test, including the DGP ones, and prints a summary.
It rebuilds from clean for each kind of binary and continues after a failure.
Set `NANOMSG=prefix` if nanomsg is not under `/usr/local` (empty: skip the DGP
tests), `STABLE=/path/mumps` to also run `dgp_version.py`, and
`ONLY="word ..."` to run a part. Run it on a machine with no other use of
ports 20000-25000.

For the database tests alone, from the repository root on Linux:

    make test-database

On macOS use the project's normal Darwin flags:

    make OSTYPE=darwin test-database

To exercise the native shared-memory backend on Linux, without changing its
default OS semaphore selection, clean first and explicitly set `MV1_SHSEM`:

    make clean
    make -j EXTRA='-O -fsigned-char -Wall -Iinclude -Imv1api -D_FILE_OFFSET_BITS=64 -DMV1_SHSEM' test-database

The CPU-scaled spin policy is the default with `MV1_SHSEM` (including
macOS builds). It performs bounded spin rounds based on
`systab->numcpu2` and yields during the spin budget. Explicit
`-DMV1_DEVSYS` or `-DMV1_DEVSYS=1` selects the same policy.
For comparison with the former fixed spin/sleep policy, clean first
and add `-DMV1_DEVSYS=0` to the build flags. This option does not
disable spinning entirely; it restores four fixed rounds with sleeps. Ordinary multi-job global
lock probes wait/back off for the short internal latch but do not
register as queued readers or writers until the spin budget expires.
In contrast, backup and atomic read-to-write conversion use strictly
nonblocking probes. Single-job mode retains immediate writer queuing.

Clean again before returning to the default backend. On macOS, the native
shared-memory locks remain the default. Shut down all environments before
switching binaries/backends; the shared-memory layouts differ.

`make test-shared-memory` (also part of `test-database`) starts a disposable
environment without a fixed hint, occupies its startup mapping in an
independent API client, and requires that the client successfully attach at
a different address. It executes an already-cached routine, accesses globals,
takes locks, checks local snapshots, and verifies asynchronous writeback and
reopen. It rejects incompatible headers and checks that another process
reclaims a killed job's routine, lock and pinned VIEW references. An unusable hint must fall back to a normal kernel-selected address.
Use the normal ASLR configuration; do not disable address randomization.

The single-job test uses a one-megabyte cache, repeated writes and KILL of
a much larger tree, reads and reopen checks. The native shared lock must
queue exclusive daemon requests promptly when READ and WRITE have the same
value. The lock regression also tests nonblocking acquisition/backup
rollback with a busy internal latch, the optional slim try-reader, and
exclusive handoff to a queued daemon.

The tests use disposable volumes in a temporary directory, including nonstandard
but supported 5 KiB headers, a second mounted volume, a cache smaller than the
data set, and concurrent jobs. They stop their test environments before deleting
the files. No user database is opened or converted.

The block I/O test checks a truncated read and invalid block numbers.
The interpreter test checks global flags, ORDER/QUERY and data values, map
boundaries, multiple volumes, concurrent read/write/KILL, reopen and full
integrity checks.

The lock regression holds a second reader in another process to prove that a
warm cache hit is concurrent, a contended cache miss cannot block upgrading,
and a retry discards the old path. It also checks uncontended conversion,
downgrade after cache fill or read error, and retry when all descriptors are
reserved. The optional CK lock backend deliberately uses restart-only fallback.

## Experimental process-local cache replacement ring

The default remains the existing shared GCLOCK policy. Set
`MUMPS_CACHE_RING=scan` in the environment of participating client processes
to constrain read-side cache replacements only. The scan policy discounts
consecutive hits by the loading job on the last admitted leaf, so reading
multiple records in a leaf does not immediately promote it. It is an advisory
reuse heuristic, not exclusive ownership, and shared GCLOCK aging can obscure
references by other jobs.
The broader experimental policy `MUMPS_CACHE_RING=auto` (or an explicit size)
also considers write-side allocations; it does not discount repeated hits.
Use the scan policy preferentially for sequential readers. An explicit
read-only ring size is also supported (e.g. `MUMPS_CACHE_RING=scan:64`).
Set the environment for participating client processes
(including parents of MUMPS JOBs). An explicit integer 1--512 selects the ring
size in descriptors, limited to a quarter of the volume's cache. Auto targets
half the cache divided by the configured maximum job count, clamped to 8--256
descriptors and the quarter-cache limit. Set it to 0 or unset it to disable.
The ring is not a cache partition and allocations from the free list remain
unrestricted. Only clean, low-reference data buffers can be locally recycled;
normal GCLOCK is used when no eligible ring entry is available. The process
does not retain a shared buffer pointer across transactions.

For diagnostics only, set `MUMPS_CACHE_RING_REPORT` to an existing directory.
On normal process exit, nonempty statistics are written to PID.csv (volume,
ring size, fills, local victims, global fallback attempts, candidate probes,
busy/pinned skips, hot/metadata skips). These counters describe eviction
attempts, not necessarily successfully completed reads. No on-disk database
or shared-memory structure is changed.

The ring test uses a 64-page cache, a scan of 116 new pages, and protected
dirty, pinned, reused and active tree-path buffers. It exercises both modes
and verifies the normal allocator remains available when the ring is blocked.
The scan-mode variant repeats reads on each admitted leaf. The interpreter
scan test reads several records per leaf and checks that the actual
last-used-block fast path preserves the hot working set.

## Local symbol-table red-black tree

Run `make test-symbol` (or `make OSTYPE=darwin test-symbol` on macOS).
The C test checks ordering, parent links, red/black colors, equal black
height and the exact node count after sorted and randomized mutations;
it also tests prefix KILL, NEW/restore and shared variable data. The
interpreter test checks M collation, sparse multidimensional arrays,
forward/reverse ORDER and QUERY, target values, KVALUE/KSUBSCRIPTS and
symbol dumps using a disposable database.

Run `make benchmark-symbol` for CPU seconds spent on ascending SET,
descending GET, forward QUERY and descending KILL at 1,000, 10,000 and
30,000 subscripted values. The benchmark source also builds against the
old list-based implementation for a direct comparison. To test another
size, run `./tests/symbol-benchmark 50000`.

Only subscripted local nodes use the tree; the symbol-name hash table,
compiled symbol indices, NEW records, root scalar data and persistent
database layout retain their existing representations. The dependent
node no longer caches its own decoded subscript positions (not needed
for tree comparisons); encoded keys remain the collation authority.
Lookup, insertion/replacement and ORDER/QUERY seeks are O(log n);
prefix deletion of k values is O(log n + k log n), and whole-array
destruction is O(n) with logarithmic recursion depth.

## Process-local database read snapshots

Enable with `SET ^$SYSTEM("local_buffer_timeout")=100` (milliseconds;
0 disables, maximum 30000). This is a shared setting, not a per-job
setting. A job retains at most 16 private 8 KiB buffers (larger database
blocks use the shared cache). A filled snapshot may return another job's
old data until its fixed monotonic deadline; it is not a transaction or
a substitute for M LOCK. It never refreshes its age on a hit. Local
writes, HANG, LOCK and timeout setting changes discard the snapshot.
A forked job starts with an empty snapshot.
On a miss the entire lookup is repeated under normal locking, copying
only blocks encountered in that single traversal; a lock-upgrade restart
also discards the incomplete snapshot.

Local hits bypass the shared GBD hash, allocation map and reference
metadata. They still acquire the real database read lock: the old
implementation simulated semaphore acquisition while consulting mutable
shared metadata. A private last-leaf hint retains the fast path without
mixing old block data with newer shared hints. There is no on-disk format
or shared structure size change, but the timeout word now contains a
configuration generation in its upper bits. Restart the environment and
use matching binaries for all jobs when upgrading.

The regression `python3 tests/database-local-buffer.py` (also included
in `make test-database`) uses independent processes synchronized through
stdin to verify actual stale snapshot hits, expiry, config changes,
read-after-write, increment, HANG/LOCK boundaries, cross-leaf traversal
with value targets, concurrent tree rebuilds, separate volumes, larger
blocks and integrity.

## Documented language extensions

Run `make test-extensions` (or `make OSTYPE=darwin test-extensions` on macOS).
The C boundary test exercises list parsing, RLE expansion limits, randomized
bit searches and the complete symbol-name free list. The interpreter test
uses a disposable volume, compiles small routines through MERGE, and checks
HANG, KVALUE/KSUBSCRIPTS (including exclusive and indirect forms), value
targets, increments and concurrent/forked SEQ, object dispatch, user-defined
ZZ commands/functions, file times, hexadecimal conversion, client hostname,
list and bit-string functions, STORAGE and ZHOROLOG.

No database or binary list/bit-string format changes are needed. The compiler
now uses a previously spare bytecode opcode for explicit SET $LIST ranges;
the new runtime can run old routines, but do not use an older executable with
newly compiled routines using that opcode. Recompile routines using an
explicit -1 endpoint to get the corrected range semantics.


## Indexed local access

The routine bytecode variable index continues to map to a pinned symbol-table
slot (the first access attaches it, subsequent accesses do not hash the name).
An indexed FOR and a by-reference actual argument use that same mapping.
Each allocated local data block also retains its last exact subscript hit;
GET and SET of that encoded key bypass tree traversal, including GET/SET
pairs for local increments. Different keys still use the red-black tree.
The hint is shared by aliases, transferred during scalar reallocation, and
updated or cleared when a node is replaced or deleted. NEW saves the entire
data block, so restoration also restores its own valid hint. No bytecode or
database format changes are needed.

`make test-symbol` includes a C test that temporarily hides the name hash
chain to verify indexed access, checks the cached node belongs to the live
tree, and executes a stored bytecode routine with FOR, NEW, by-reference
parameters, KILL and recreation of the same indexed local.

For the repeated-key benchmark, run `make benchmark-symbol` to build the
benchmark and then `./tests/symbol-benchmark hot`. It times two million
indexed GETs and GET/SET pairs against one hot key in a 30,000-node array.

### Compressed bit-vector operations

The existing $ZBIT encoding is unchanged: one tail-bit count byte,
literal spans of 1–128 bytes and repeat spans of 2–128 bytes (0x80 is
a no-op). All operands are still fully validated before any result is returned, including
an unused operand of an empty AND/OR/XOR, truncated suffixes, expansion
limits and unused tail bits. The runtime now walks validated spans instead
of expanding whole bit strings. The streaming writer preserves the original
RLE_Pack canonical encoding, including runs/literals crossing input segment
boundaries, and rejects output larger than MAX_STR_LEN. Only a compressed
output buffer and at most one 128-byte transformed literal span are staged.
BitPack and DzbitlenP are retained for compatibility.

The extension tests compare the encoded result to RLE_Pack and a separate
byte model, including noncanonical input, two-byte repeat spans, no-ops,
partial final bytes, unequal lengths, an empty argument, aliased output,
maximum lengths and malformed trailing data. The interpreter regression
also runs these functions from a stored compiled routine.

Run `make benchmark-bitvector` for CSV microbenchmarks (nanoseconds/call,
best of three timed samples after calibration). For an apples-to-apples
baseline, copy tests/bitvector-benchmark.c to a clean baseline checkout,
build both with identical flags, then run each on the same host. The seven
patterns cover all-zero, sparse, mixed, pseudorandom literals, short canonical
three-byte runs, deliberately noncanonical fragmented two-byte repeats, and
synthetic 5% set-bit density (aim-sparse). The benchmark also exercises
last-byte modification, extension, last-bit GET and first-match FIND.
Pass a pattern name to the benchmark executable to measure only that pattern. The three validation rows
measure Dzbitlen, the unchecked RLE_Unpack on known valid data, and the sum
of those calls. No unchecked decoder is introduced into production paths.

Expect the largest gains for long runs, but shorter strings and pathological
fragmented streams can cost more to re-encode. These are warm-cache runtime
microbenchmarks, not database or application throughput measurements.

SET of the final byte or extension of a sufficiently large, canonical
vector reuses the unchanged compressed prefix. The checked segment walk
also proves canonicality and retains the final three segments for re-encoding
so a change at the tail can never alter an already-copied literal/run
boundary. Noncanonical or interior edits use the ordinary streaming writer.
The output is still byte-for-byte identical to RLE_Pack; prefix and suffix
are copied only after the combined encoded length has been checked.

LEN, GET, COUNT and FIND share one checked scan. GET and FIND switch to
validation-only processing after locating a provisional answer, so malformed
suffixes, invalid padding and expansion limits take precedence over a
successful lookup (or an invalid position). COUNT counts literals and
multiplies repeated-byte populations in the same scan. No unchecked early
return or cache of validation results is used.

Trusted bit vectors: `make test-extensions` exercises both modes against the
canonical encoder, including malformed/truncated inputs, expansion and output
limits, aliasing, padding, new-job reset, and compiled routines. To compare
strict and trusted mode for identical sparse inputs, run `make benchmark-bitvector`
then `./tests/bitvector-benchmark aim-sparse` and
`./tests/bitvector-benchmark aim-sparse trusted` (only canonical workloads
belong in trusted mode).

## Block versions

Every change of a block gives it a new block version (`TX_Set()`, the `TXSET`
calls), numbered by the TX id of the volume (`^$SYSTEM("VOL",n,"TXID")`).
`tests/database-txstamp.py` checks that no change misses it. It needs a binary
built with `-DMV1_TXCHECK`, which remembers the blocks of each write section
and reports changed ones without a new version; clean first:

    make clean
    make -j mumps EXTRA='-O -fsigned-char -Wall -Iinclude -Imv1api -D_FILE_OFFSET_BITS=64 -DMV1_TXCHECK'
    MUMPS_BIN=./mumps python3 tests/database-txstamp.py

It also checks that the TX id jumps ahead at every mount, so that numbers
issued before a crash are never issued again. It removes the shared memory
and semaphores its environments created while it ran; do not run other
environments at the same time.

## Transactions

`tests/transactions.py` runs `TSTART`/`TCOMMIT`/`TROLLBACK`/`TRESTART` against a
disposable database: overlay reads (`$DATA`, `$ORDER`, `$QUERY`), local variable
undo, restarts through DO, `$$`, XECUTE and FOR, errors, concurrent counters,
the lock-out after 3 failed commits and validation restarting a reader.

    MUMPS_BIN=./mumps python3 tests/transactions.py

Like the other environment tests it needs seconds of idle time after another
environment was stopped, and it removes the shared memory it created.
