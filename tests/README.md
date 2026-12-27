# Database regression tests

From the repository root on Linux:

    make test-database

On macOS use the project's normal Darwin flags:

    make OSTYPE=darwin test-database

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
