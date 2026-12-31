#!/usr/bin/env python3
"""Every block whose content changes must get a new block version.

The block version (blkver in the block header) is what a transaction compares
at COMMIT, so a change which keeps the old version cannot be detected.

Needs a binary built with -DMV1_TXCHECK (make clean first):
    make EXTRA="... -DMV1_TXCHECK" mumps && MUMPS_BIN=./mumps python3 tests/database-txstamp.py
There each write section remembers the blocks it touches, and at its end
reports on stderr if a block changed without a new version ("TXCHECK: block ..."). With
another binary only the data checks run, and the test fails (set
TXSTAMP_ALLOW_PLAIN=1 to run them anyway).

The workloads re-modify blocks which are still queued for writing, split and
merge blocks, kill sub-trees, compress, and change global flags.
"""
import os
from pathlib import Path
import subprocess
import sys
import time
import tempfile

from proc_util import env_procs, ipc_ids, remove_ipc_since, stop_env

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def has_checker():
    return b"TXCHECK:" in BIN.read_bytes()


def run(db, cmd, to=300):
    p = subprocess.run([str(BIN), "-x", cmd, str(db)], capture_output=True,
                       text=True, timeout=to)
    out = p.stdout.replace("\r", "").replace("\n", "")
    return p.returncode, out, p.stderr


def mcode(*stmts):
    """Each statement on its own, as a FOR takes the rest of its line."""
    return " ".join('X "%s"' % st.replace('"', '""') for st in stmts)


# utils COMPRESS: from level 15 down, as long as the global name has no subscripts
def compress(g):
    return ('S LEV=15 F  S LEV=$&%%COMPRESS("%s",LEV) S LEV=LEV-1 Q:LEV<2' % g)


WORKLOADS = [
    # (name, M code, expected output)
    ("inserts split blocks",
     mcode('F I=1:1:3000 S ^A(I)=I') + ' W $O(^A(""),-1)', "3000"),
    ("replace in place, still queued",
     mcode('F K=1:1:4 F I=1:1:3000 S ^A(I)=I+K') + ' W ^A(3000)', "3004"),
    ("values change size",
     mcode('F K=1:1:6 F I=1:3:3000 S ^A(I)=$J(I,K*7)') + ' W $L(^A(1))', "42"),
    ("new globals and sub-trees",
     mcode('F I=1:1:300 S ^G(I,"x")=I,^G(I,"y",1)=I') + ' W $D(^G(300,"y",1))', "1"),
    ("kill single nodes",
     mcode('F I=1:2:3000 K ^A(I)') + ' W $O(^A(""))', "2"),
    ("kill sub-trees",
     mcode('F I=1:1:300 K ^G(I,"y")') + ' W $D(^G(1,"x")),$D(^G(1,"y"))', "10"),
    ("kill a whole global",
     mcode('K ^G') + ' W $D(^G)', "0"),
    ("refill after kills",
     mcode('F I=1:1:2000 S ^B(I,1)=I,^B(I,2)=I', 'F I=1:5:2000 K ^B(I)') + ' W $D(^B(2000))', "10"),
    ("compress, as utils COMPRESS does",
     mcode('N LEV ' + compress("^A"), 'N LEV ' + compress("^B")) + ' W $D(^A(2)),$D(^B(2))', "110"),
    ("global flags",
     mcode('S ^$G("A","JOURNAL")=1', 'S ^$G("A","JOURNAL")=0') + ' W $D(^A(2))', "1"),
    ("deep tree, long keys: pointer block splits",
     mcode('F I=1:1:9000 S ^D($J(I,70))=I') + ' W $O(^D(""),-1)=$J(9000,70)', "1"),
    ("random inserts into full blocks",
     mcode('S X=7 F I=1:1:4000 S X=(X*1103+12345)#100003,^R(X)=I') + ' W $D(^R)>0', "1"),
    ("values of 3000 bytes",
     mcode('F I=1:1:300 S ^L(I)=$J(I,3000)', 'F I=1:1:300 S ^L(I)=$J(I,2000)') + ' W $L(^L(300))', "2000"),
    ("kill spread over a deep tree",
     mcode('F I=1:3:9000 K ^D($J(I,70))') + ' W $D(^D($J(2,70)))', "1"),
    ("kill a deep tree",
     mcode('K ^D', 'K ^R', 'K ^L') + ' W $D(^D)+$D(^R)+$D(^L)', "0"),
    ("create a UCI and its global directory",
     mcode('S ^$SYSTEM("VOL",1,"UCI",3)="TST"', 'S ^["TST"]U(1)=1', 'S ^["TST"]U(1)=2')
     + ' W ^["TST"]U(1)', "2"),
    ("mixed again after compress",
     mcode('F I=1:1:1500 S ^A(I+10000)=I', 'F I=1:7:1500 K ^A(I+10000)') + ' W $D(^A(10002))', "1"),
]


def txid(db):
    rc, out, err = run(db, 'W ^$SYSTEM("VOL",1,"TXID")', 30)
    return int(out) if (rc == 0 and out.isdigit()) else None


def start(db):
    subprocess.run([str(BIN), "-j8", "-g1", "-a32", str(db)], check=True,
                   capture_output=True)
    for _ in range(60):                                 # daemons start up first
        rc, out, err = run(db, "W 1", 30)
        if rc == 0 and out.endswith("1"):
            return
        time.sleep(1)
    raise RuntimeError("the environment of %s does not answer" % db)


def stop(db, kill):
    """Shut the environment down, or crash it (kill -9)."""
    ps = lambda: env_procs(os.getcwd(), str(db), BIN)
    if kill:
        for pid, _ in ps():
            os.kill(pid, 9)
    else:
        try:
            run(db, "K ^$J", 30)
        except subprocess.TimeoutExpired:
            pass
    stop_env(ps)


def check_txid(db, ipc_before):
    """The TX id numbers the block versions: it grows with every change, and every
    mount, after a clean dismount or a crash, skips far ahead, as blocks on disk
    may carry versions which the label does not know of."""
    failed = 0
    SKIP = 1 << 40
    a = txid(db)
    run(db, 'F I=1:1:200 S ^T(I)=I')
    b = txid(db)
    ok = a is not None and b is not None and b >= a + 200
    print(("PASS  " if ok else "FAIL  ") + "TX id grows with every block change (%s -> %s)" % (a, b))
    failed += not ok

    stop(db, kill=False)
    remove_ipc_since(ipc_before)
    start(db)
    c = txid(db)
    ok = c is not None and c >= b + SKIP
    print(("PASS  " if ok else "FAIL  ") + "restart after a clean dismount skips ahead (%s -> %s)" % (b, c))
    failed += not ok

    run(db, 'F I=1:1:200 S ^T(I)=I+1')
    d = txid(db)
    stop(db, kill=True)
    remove_ipc_since(ipc_before)
    start(db)
    e = txid(db)
    # the label may lag by what was not flushed: still far above all issued numbers
    ok = d is not None and e is not None and e > d + SKIP // 2
    print(("PASS  " if ok else "FAIL  ") + "restart after a crash issues numbers above all earlier ones (%s -> %s)" % (d, e))
    failed += not ok
    return failed


def main():
    if not has_checker() and not os.environ.get("TXSTAMP_ALLOW_PLAIN"):
        print("FAIL: %s was not built with -DMV1_TXCHECK" % BIN)
        return 1
    failed = 0
    ipc_before = ipc_ids()
    with tempfile.TemporaryDirectory(prefix="mumps-txstamp-") as tmp:
        db = Path(tmp) / "db"
        subprocess.run([str(BIN), "-v", "TEST", "-b", "4", "-s", "4000", str(db)],
                       check=True, capture_output=True)
        try:
            start(db)
            for name, code, want in WORKLOADS:
                rc, out, err = run(db, code)
                caught = err.count("TXCHECK")
                ok = (rc == 0) and not caught and out.endswith(want)
                print(("PASS  " if ok else "FAIL  ") + name, flush=True)
                if not ok:
                    failed += 1
                    print("      rc=%s out=%r want %r" % (rc, out[-80:], want))
                    if caught:
                        print("      %d block(s) changed without a new version, e.g. %s"
                              % (caught, err.split("\n")[0].strip()))
                    elif err.strip():
                        print("      " + err.strip()[-300:])
            failed += check_txid(db, ipc_before)
        finally:
            try:
                run(db, "K ^$J", 30)                    # shut the environment down
            except subprocess.TimeoutExpired:
                pass
            stop_env(lambda: env_procs(os.getcwd(), str(db), BIN))
            remove_ipc_since(ipc_before)
    print("%d failed" % failed)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
