#!/usr/bin/env python3
"""Single-job cache pressure: foreground and write daemons serialize."""
import os
from pathlib import Path
import subprocess
import tempfile
import time

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-single-") as tmp:
        db = Path(tmp) / "db"

        def run(*args, expected=None, allow_error=False):
            p = subprocess.run([str(BIN), *map(str, args), str(db)], cwd=tmp,
                               capture_output=True, text=True, timeout=90)
            output = p.stdout.replace("\r", "").replace("\n", "")
            if not allow_error:
                assert p.returncode == 0 and "$ECODE=" not in output, (
                    args, p.returncode, output, p.stderr)
                if expected is not None:
                    assert output == expected, (args, output, expected)
                if args[0] == "-x":
                    assert not p.stderr, (args, p.stderr)
            return p

        def start():
            run("-j1", "-g1")

        def stop():
            run("-x", "K ^$J", allow_error=True)
            time.sleep(2)

        run("-v", "SINGLE", "-b", 4, "-s", 8191)
        start()
        try:
            # 256 GBDs, but each 3000-byte record requires about one page.
            # Repeated SET/KILL forces both writeback and garbage collection.
            run("-x", 'S ^$S("ZOTDATA")=1,v=$J("",3000) F r=1:1:3 K ^A F i=1:1:1400 S ^A(i)=v_i',
                expected="")
            run("-x", 'F i=1:1:1400 I $E(^A(i),3001,3010)\'=i W "bad:",i',
                expected="")
            run("-x", 'W $D(^A(1400)),":",$&%IC(1,0)', expected="1:0")
        finally:
            stop()

        start()
        try:
            run("-x", 'W $E(^A(1400),3001,3010),":",$&%IC(1,0),":",$&%IC(1,-1)',
                expected="1400:0:0")
        finally:
            stop()
        assert not (Path(tmp) / "MUMPS_CRASH").exists()
        print("SINGLE-JOB CACHE PRESSURE, WRITEBACK AND REOPEN PASS", flush=True)


if __name__ == "__main__":
    main()
