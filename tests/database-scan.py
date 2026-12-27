#!/usr/bin/env python3
"""Exercise record scans through the interpreter, including last-used hits."""
import os
from pathlib import Path
import subprocess
import tempfile
import time

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def run(*args, mode="0"):
    env = dict(os.environ, MUMPS_CACHE_RING=mode)
    p = subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                       env=env, text=True, timeout=90)
    assert p.returncode == 0 and (args[0] != "-x" or not p.stderr) and "$ECODE=" not in p.stdout, p
    return p.stdout.strip()


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-scan-test-") as tmp:
        db = Path(tmp) / "db"
        run("-v", "SCAN", "-b", 4, "-s", 4095, db)
        def x(cmd, mode="0"):
            return run("-x", cmd, db, mode=mode)
        def start():
            run("-j8", "-g1", db)
        def stop():
            x("K ^$J")
            time.sleep(2)
        def reads():
            return int(x('W ^$S("VOL",1,"phyrd")'))
        start()
        try:
            x('S v=$J("",1400) F i=1:1:1400 S ^SCAN(i)=v_i')
            x('S v=$J("",1400) F i=1:1:64 S ^HOT(i)=v_i')
        finally:
            stop()
        misses = {}
        for mode in ("0", "scan"):
            start()
            try:
                x('F i=1:1:64 S v=^HOT(i)')
                assert x('F i=1:1:1400 S v=^SCAN(i) I $E(v,1401,1410)\'=i W "bad"', mode) == ""
                before = reads()
                assert x('F i=1:1:64 S v=^HOT(i) I $E(v,1401,1410)\'=i W "bad"') == ""
                misses[mode] = reads() - before
                assert x("W $&%IC(1,0)") == "0"
            finally:
                stop()
        print(f"RECORD SCAN: hot probe physical reads {misses['0']} -> {misses['scan']}")
        assert misses["0"] > 0 and misses["scan"] < misses["0"]
        print("RECORD SCAN FAST-PATH PASS")


if __name__ == "__main__":
    main()
