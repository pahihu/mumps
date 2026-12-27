#!/usr/bin/env python3
"""Exercise the existing disk format, buffer pressure and concurrent jobs.

Run from repository root after building: python3 tests/database-regression.py
Only creates and modifies disposable volumes in a temporary directory.
"""
import os
from pathlib import Path
import subprocess
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def invoke(*args, expected=None, allow_error=False):
    p = subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                       text=True, timeout=90)
    result = p.stdout.replace("\r", "").replace("\n", "")
    if not allow_error and (p.returncode or "$ECODE=" in result or (args[0] == "-x" and p.stderr)):
        raise AssertionError((args, p.returncode, result[:500], p.stderr))
    if expected is not None and result != expected:
        raise AssertionError((args, result[:500], expected[:500], p.stderr))
    return p


def check_db(db, cmd, expected=None, allow_error=False):
    return invoke("-x", cmd, db, expected=expected, allow_error=allow_error)


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-db-test-") as tmp:
        db = Path(tmp) / "db"
        # Deliberately non-4K-aligned header: final bitmap write must stop
        # at byte 5120, not overwrite the first data block.
        invoke("-v", "TEST", "-b", 4, "-s", 4095, "-m", 5, db)
        db2 = Path(tmp) / "db2"
        invoke("-v", "SECOND", "-b", 4, "-s", 4095, "-m", 5, db2)
        invoke("-j8", "-g1", "-a32", db)
        try:
            check_db(db, 'S ^X(1)="one",^X(2)="two"')
            check_db(db, 'W $D(^X(1)),":",$O(^X(1)),":",$Q(^X(1))',
                     '1:2:^X(2)')
            # Three-argument ORDER/QUERY returns the value as well as key.
            check_db(db, 'W $O(^X(1),1,v),":",v,":",$Q(^X(1),1,v),":",v',
                     '2:two:^X(2):two')
            # Nonexistent directory entry sorts before X; must not modify X.
            p = check_db(db, 'S ^$G("A","JOURNAL")=1', allow_error=True)
            assert ",M7," in p.stdout + p.stderr, (p.stdout, p.stderr)
            check_db(db, 'W ^$G("X","JOURNAL")', '0')
            check_db(db, 'W $O(^X(2)),":",$D(^X(1))', ':1')
            print("FLAGS AND ORDER PASS", flush=True)

            # More distinct data blocks than the 256-buffer cache.
            n = 1400
            value = "abcdefghij" * 100
            check_db(db, f'S v="{value}" F i=1:1:{n} S ^R(i)=v_i')
            expected = "".join(f"{i}:" for i in range(1, n + 1))
            check_db(db, f'F i=1:1:{n} W $L(^R(i)),":"',
                     "".join(f"{len(value)+len(str(i))}:" for i in range(1,n+1)))
            check_db(db, f'F i=0:1:{n-1} W $O(^R(i)),":"', expected)
            print("CACHE PRESSURE PASS", flush=True)
            # Let the asynchronous map writer run and verify the header
            # boundary on disk even before the environment is shut down.
            time.sleep(3)
            with db.open("rb") as f:
                f.seek(5120)
                assert f.read(1) == bytes([65]), "Global directory overwritten"
            print("PARTIAL MAP CHUNK PASS", flush=True)

            # Exercise the per-volume semaphore, including async map flush.
            check_db(db, f'S ^$S("VOL",2,"GLOBAL_BUFFER_SIZE")=1,^$S("VOL",2,"FILE")="{db2}"')
            check_db(db, 'S ^["MGR","SECOND"]Y(1)="second"')
            check_db(db, f'S v="{value}" F i=2:1:400 S ^["MGR","SECOND"]Y(i)=v_i')
            check_db(db, 'W ^["MGR","SECOND"]Y(1),":",$&%IC(2,0)', 'second:0')
            time.sleep(2)
            with db2.open("rb") as f:
                f.seek(5120)
                assert f.read(1) == bytes([65]), "Volume 2 directory overwritten"
            print("SECOND VOLUME PASS", flush=True)

            def reader():
                for _ in range(3):
                    check_db(db, f'F i={n}:-1:1 W $E(^R(i),1001,1010),":"',
                             "".join(f"{i}:" for i in range(n, 0, -1)))
                    check_db(db, f'F i=0:1:{n-1} W $O(^R(i)),":"', expected)

            def writer(k):
                for _ in range(3):
                    check_db(db, f'S v="{value}" F i=1:1:350 S ^W{k}(i)=v_i')
                    check_db(db, f'K ^W{k}')
            with ThreadPoolExecutor(max_workers=4) as executor:
                futures = [executor.submit(reader), executor.submit(reader),
                           executor.submit(writer, 1), executor.submit(writer, 2)]
                for future in futures:
                    future.result()
            print("CONCURRENT READ/WRITE/KILL PASS", flush=True)

            # Mutate the *same* tree, not just independent globals. DATA's
            # value target must agree with the status of that same call.
            def race_writer():
                for _ in range(5):
                    check_db(db, f'K ^RACE S v="{value}" F i=1:1:700 S ^RACE(i)=v_i')
                check_db(db, 'K ^RACE')

            def race_reader():
                for _ in range(3):
                    check_db(db, f"""S p="{value}" F i=1:1:700 S v="missing",d=$D(^RACE(i),v) I ((d=0)&(v'="missing"))!((d=1)&(v'=(p_i))) W "bad" """, '')
                    check_db(db, f"""S p="{value}" F i=699:-1:0 S v="missing",k=$O(^RACE(i),1,v) I (k'="")&(v'=(p_k)) W "bad" """, '')
                    check_db(db, f"""S p="{value}" F i=0:1:699 S v="missing",k=$Q(^RACE(i),1,v) I (k'="")&($E(v,1,1000)'=p) W "bad" """, '')

            with ThreadPoolExecutor(max_workers=3) as executor:
                futures = [executor.submit(race_writer), executor.submit(race_reader),
                           executor.submit(race_reader)]
                for future in futures:
                    future.result()
            print("SAME-TREE REBUILD AND CONCURRENT DATA/ORDER/QUERY PASS", flush=True)
            time.sleep(2)  # allow asynchronous map and dirty buffers to flush
        finally:
            check_db(db, 'K ^$J', allow_error=True)
            time.sleep(2)

        # Verify the same unconverted files reopen and retain their data.
        invoke("-j8", "-g1", db2)
        try:
            check_db(db2, 'W ^Y(1),":",$E(^Y(400),1001,1010),":",$&%IC(1,0)',
                     'second:400:0')
        finally:
            check_db(db2, 'K ^$J', allow_error=True)
            time.sleep(2)
        invoke("-j8", "-g1", db)
        try:
            check_db(db, 'W ^X(1),":",$E(^R(1400),1001,1010)', 'one:1400')
            check_db(db, 'W $&%IC(1,0)', '0')
            print("REOPEN AND INTEGRITY PASS", flush=True)
        finally:
            check_db(db, 'K ^$J', allow_error=True)
            time.sleep(2)


        # Expansion may not allocate even one bit past the existing bitmap.
        expanded = Path(tmp) / "expanded"
        invoke("-v", "EXPAND", "-b", 4, "-s", 1023, "-m", 5, expanded)
        invoke("-j1", "-g1", expanded)
        try:
            p = check_db(expanded, 'S ^$S("VOL",1,"SIZE")=8192',
                         allow_error=True)
            assert ",M38," in p.stdout + p.stderr, (p.stdout, p.stderr)
            assert expanded.stat().st_size == 5120 + 1023 * 4096
            check_db(expanded, 'S ^$S("VOL",1,"SIZE")=8191 W ^$S("VOL",1,"SIZE"),":",^$S("VOL",1,"FREE")',
                     '8191:8190')
            assert expanded.stat().st_size == 5120 + 8191 * 4096
            print("EXPANSION BITMAP LIMIT PASS", flush=True)
        finally:
            check_db(expanded, 'K ^$J', allow_error=True)
            time.sleep(2)


if __name__ == "__main__":
    main()
