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
