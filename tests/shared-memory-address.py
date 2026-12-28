#!/usr/bin/env python3
"""Exercise independent mappings, routine/lock caches and async writeback."""
import os
from pathlib import Path
import re
import subprocess
import tempfile
import time

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()
API = Path("tests/shared-memory-address").resolve()
env = dict(os.environ)
env.pop("MV1_SHMAT", None)
env.pop("MV2_SHMAT", None)


def run(*args, expected=None, extra_env=None):
    p = subprocess.run([str(BIN), *map(str, args)], env=env | (extra_env or {}),
                       capture_output=True, text=True, timeout=90)
    assert p.returncode == 0 and "$ECODE=" not in p.stdout, (args, p)
    if expected is not None:
        assert p.stdout.strip() == expected and not p.stderr, (args, p)
    return p


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-relocation-") as tmp:
        db = Path(tmp) / "db"
        run("-v", "TEST", "-b", 4, "-s", 4095, db)
        p = subprocess.run([str(API), str(db)], env=env, capture_output=True,
                           text=True, timeout=30)
        assert p.returncode == 0, p
        print(p.stdout, end="", flush=True)
        p = run("-j8", "-g1", db)
        address = re.search(r"Systab attached at ([0-9a-fA-F]+)", p.stderr)[1]
        def x(cmd, expected="", **kw):
            return run("-x", cmd, db, expected=expected, **kw)
        try:
            x('S ^SHMTEST=122,a(1)="ShmTest",a(2)="Run L +^SHMLOCK S ^SHMTEST=^SHMTEST+1 L  Q",a(3)="Hold L +^SHMLOCK S ^READY=$J H 60 Q" M ^$R("ShmTest")=a')
            x("D Run^ShmTest")
            x("W ^SHMTEST", "123")
            p = subprocess.run([str(API), str(db), address], env=env,
                               capture_output=True, text=True, timeout=30)
            assert p.returncode == 0, p
            print(p.stdout, end="", flush=True)
            x("W ^SHMTEST", "457")
            # An invalid/unavailable hint must not prevent a normal client.
            x("D Run^ShmTest", extra_env={"MV2_SHMAT": "0x1"})
            x("W ^SHMTEST", "458")
            holder = subprocess.Popen([str(API), str(db), address, "hold"],
                                      env=env, stdout=subprocess.PIPE,
                                      stderr=subprocess.PIPE, text=True)
            try:
                # The holder's API helper verifies that it cannot use the
                # daemon's startup mapping. Wait until it holds a routine.
                for _ in range(100):
                    assert holder.poll() is None, holder.communicate()
                    p = run("-x", "W $G(^READY)", db)
                    if p.stdout.strip():
                        break
                    time.sleep(.05)
                else:
                    raise AssertionError("holder never reached barrier")
                x("L +^SHMLOCK:0 W $T", "0")
            finally:
                holder.kill()
                holder.communicate(timeout=10)
            # Startup of the next job reclaims the dead job's references.
            x("L +^SHMLOCK:0 W $T L", "1",
              extra_env={"MV2_SHMAT": "0x" + address})
            print("DEAD JOB ROUTINE, LOCK AND VIEW CLEANUP PASS", flush=True)
            x('S ^$S("local_buffer_timeout")=1000 W ^SHMTEST,":",^SHMTEST', "458:458")
            x("W $&%IC(1,0)", "0")
        finally:
            run("-x", "K ^$J", db)
            time.sleep(2)
        run("-j8", "-g1", db)
        try:
            x("W ^SHMTEST,\":\",$&%IC(1,0)", "458:0")
        finally:
            run("-x", "K ^$J", db)
            time.sleep(2)
        print("RELOCATABLE CACHE WRITEBACK AND REOPEN PASS", flush=True)


if __name__ == "__main__":
    main()
