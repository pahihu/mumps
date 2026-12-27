#!/usr/bin/env python3
"""Private DB snapshots: timeout, mutation, retry and multi-volume behaviour."""
import os
from pathlib import Path
import select
import subprocess
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def run(*args, expected=None):
    p = subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                       text=True, timeout=90)
    assert not p.returncode and "$ECODE=" not in p.stdout, (args, p.stdout, p.stderr)
    if expected is not None:
        assert not p.stderr and p.stdout == expected, (args, p.stdout, p.stderr, expected)
    return p


def reader(db, command, interactions):
    """Use READ on stdin as a barrier, not HANG (which clears local buffers)."""
    p = subprocess.Popen([str(BIN), "-x", command, str(db)], stdin=subprocess.PIPE,
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    try:
        for expected, action in interactions:
            assert select.select([p.stdout], [], [], 10)[0], "reader timed out"
            assert p.stdout.readline().strip() == expected
            action()
            p.stdin.write("go\n")
            p.stdin.flush()
        out, err = p.communicate(timeout=10)
        assert not p.returncode and not err, (out, err, p.returncode)
        return out.strip()
    finally:
        if p.poll() is None:
            p.kill()
            p.communicate()


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-local-buffer-") as tmp:
        db, db2, large = (Path(tmp) / s for s in ("db", "db2", "large"))
        run("-v", "TEST", "-b", 4, "-s", 4095, db)
        run("-v", "SECOND", "-b", 4, "-s", 4095, db2)
        run("-v", "LARGE", "-b", 16, "-s", 1023, large)
        run("-j8", "-g1", "-a32", db)
        def x(cmd, expected=None):
            return run("-x", cmd, db, expected=expected)
        timeout = '^$S("local_buffer_timeout")'
        try:
            x(f'S {timeout}=30000,^X(1)="old",^X(2)="two" W {timeout}', "30000")
            x('W ^X(1),":" S ^X(1)="new" W ^X(1),":" K ^X(1) W $D(^X(1))',
              "old:new:0")
            x('S ^X(1)=1 W ^X(1),":",$ZINCR(^X(1),1),":",^X(1)', "1:2:2")
            x('S ^X(1)="old"')
            assert reader(db, 'W ^X(1),! R x W ^X(1),! R x W ^X(1),!', [
                ("old", lambda: x('S ^X(1)="new"')),
                ("old", lambda: x(f'S {timeout}=0,{timeout}=30000')),
            ]) == "new"
            print("LOCAL HIT, OWN WRITES, INCREMENT, CONFIG GENERATION PASS", flush=True)

            x(f'S {timeout}=200,^X(1)="old"')
            def expire():
                x('S ^X(1)="new"')
                time.sleep(.35)
            assert reader(db, 'W ^X(1),! R x W ^X(1),!', [("old", expire)]) == "new"
            x(f'S {timeout}=30000,^X(1)="old"')
            assert reader(db, 'W ^X(1),! R x H 0 W ^X(1),!', [
                ("old", lambda: x('S ^X(1)="new"'))
            ]) == "new"
            x('S ^X(1)="old"')
            assert reader(db, 'W ^X(1),! R x L +^X:1 W ^X(1),! L', [
                ("old", lambda: x('S ^X(1)="new"'))
            ]) == "new"
            print("MONOTONIC EXPIRY, HANG AND LOCK INVALIDATION PASS", flush=True)

            value = "abcdefghij" * 100
            x(f'S v="{value}" F i=1:1:400 S ^R(i)=v_i')
            x('F i=1:1:400 W $E(^R(i),1001,1010),":"',
              "".join(f"{i}:" for i in range(1,401)))
            x('F i=0:1:399 S k=$O(^R(i),1,v) W k,":",$E(v,1001,1010),";"',
              "".join(f"{i}:{i};" for i in range(1,401)))
            x('F i=0:1:399 S k=$Q(^R(i),1,v) W k,":",$E(v,1001,1010),";"',
              "".join(f"^R({i}):{i};" for i in range(1,401)))
            x('F i=400:-1:2 S k=$O(^R(i),-1,v) W k,":",$E(v,1001,1010),";"',
              "".join(f"{i}:{i};" for i in range(399,0,-1)))
            x('F i=400:-1:1 W $D(^R(i),v),":",$E(v,1001,1010),";"',
              "".join(f"1:{i};" for i in range(400,0,-1)))
            print("MULTI-BLOCK GET/DATA/ORDER/QUERY AND VALUE TARGETS PASS", flush=True)

            # Repeated splits/merges/reuse of the same tree while two
            # readers exercise snapshot misses and the locked fallback.
            def writer():
                for _ in range(4):
                    x(f'K ^RACE S v="{value}" F i=1:1:350 S ^RACE(i)=v_i')
                x('K ^RACE')

            def scan():
                for _ in range(3):
                    x(f"""S p="{value}" F i=0:1:349 S v="missing",k=$O(^RACE(i),1,v) I (k'="")&(v'=(p_k)) W "bad" """, "")
                    x(f"""S p="{value}" F i=1:1:350 S v="missing",d=$D(^RACE(i),v) I ((d=0)&(v'="missing"))!((d=1)&(v'=(p_i))) W "bad" """, "")
            with ThreadPoolExecutor(max_workers=3) as pool:
                tasks = [pool.submit(writer), pool.submit(scan), pool.submit(scan)]
                for task in tasks:
                    task.result()
            print("CONCURRENT LOCAL SNAPSHOTS AND TREE REBUILD PASS", flush=True)

            x(f'S ^$S("VOL",2,"GLOBAL_BUFFER_SIZE")=1,^$S("VOL",2,"FILE")="{db2}"')
            x(f'S ^$S("VOL",3,"GLOBAL_BUFFER_SIZE")=2,^$S("VOL",3,"FILE")="{large}"')
            x('S ^["MGR","SECOND"]X(1)="second",^["MGR","LARGE"]X(1)="large"')
            x('F i=1:1:30 W ^X(1),":",^["MGR","SECOND"]X(1),":",^["MGR","LARGE"]X(1),";"',
              "new:second:large;" * 30)
            x(f'S {timeout}=0 W {timeout},":",^X(1)', "0:new")
            time.sleep(3)  # allow asynchronous garbage collection to drain
            x('W $&%IC(1,0),":",$&%IC(2,0),":",$&%IC(3,0)', "0:0:0")
            print("VOLUME ISOLATION, OVERSIZE FALLBACK, DISABLE AND INTEGRITY PASS", flush=True)
        finally:
            x('K ^$J')
            time.sleep(2)


if __name__ == "__main__":
    main()
