#!/usr/bin/env python3
"""Exercise volume state and backup/restore on disposable volumes only."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def invoke(*args, expected=None, error=None):
    p = subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                       text=True, timeout=90)
    out = p.stdout.replace("\r", "").replace("\n", "")
    if error:
        assert error in p.stdout + p.stderr, (args, p.stdout, p.stderr)
    else:
        assert not p.returncode and "$ECODE=" not in out, (args, p.returncode, out, p.stderr)
        assert "-E-" not in p.stderr, (args, out, p.stderr)
        if expected is not None:
            assert out == expected, (args, out, expected, p.stderr)
    return p


def check(db, cmd, **kw):
    return invoke("-x", cmd, db, **kw)


def backup(db, path, typ="FULL", mask=1, **kw):
    return check(db, f'S ^$S("BACKUP_VOLUMES")={mask},^$S("BACKUP_TYPE")="{typ}",^$S("BACKUP_FILE")="{path}"', **kw)


def restore(db, archive, path, index=1, **kw):
    return check(db, f'S ^$S("RESTORE_FILE")="{path}",^$S("BACKUP_VOLUMES")={index},^$S("BACKUP_FILE")="{archive}"', **kw)


def start(db):
    invoke("-j8", "-g1", "-a32", db)


def stop(db):
    check(db, "K ^$J")
    time.sleep(2)


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-backup-") as tmp:
        d = Path(tmp)
        db, db2 = d/"db", d/"db2"
        full, cum, serial, nextserial = [d/x for x in ("full","cum","serial","next")]
        restored, restored2 = d/"restored", d/"restored2"
        invoke("-v", "TEST", "-b", 4, "-s", 1023, "-m", 5, db)
        invoke("-v", "SECOND", "-b", 8, "-s", 2047, "-m", 8, db2)
        start(db)
        try:
            check(db, f'S ^$S("VOL",2,"GLOBAL_BUFFER_SIZE")=1,^$S("VOL",2,"FILE")="{db2}"')
            check(db, 'S ^X="zero",^K(1)="delete",^["MGR","SECOND"]Y="second"')
            check(db, 'S ^$S("VOL",1,"READONLY")=1')
            check(db, 'W ^X', expected="zero")
            check(db, 'S ^X=1', error=",Z93,")
            check(db, 'K ^K', error=",Z93,")
            check(db, 'S ^$S("VOL",1,"PROTECTED")=1')
            check(db, 'W ^X', error=",Z92,")
            check(db, 'S ^X=1', error=",Z92,")
            check(db, 'S ^$S("VOL",1,"PROTECTED")=0,^$S("VOL",1,"READONLY")=0')
            check(db, 'S ^$S("VOL",1,"WRITELOCK")=1,^$S("VOL",1,"WRITELOCK")=1')
            check(db, 'W ^X', expected="zero")
            check(db, 'S ^$S("VOL",1,"READONLY")=1')
            check(db, 'S ^X=1', error=",Z93,")
            check(db, 'S ^$S("VOL",1,"READONLY")=0')
            check(db, 'S ^["MGR","SECOND"]Y="second"')
            writer = subprocess.Popen([str(BIN), "-x", 'S ^X="unlocked"', str(db)], stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            try:
                time.sleep(.5)
                assert writer.poll() is None
                check(db, 'S ^$S("VOL",1,"WRITELOCK")=0')
                assert writer.communicate(timeout=10) == (b"", b"")
                assert writer.returncode == 0
            finally:
                if writer.poll() is None:
                    writer.kill()
                    writer.wait()
            check(db, 'W ^X', expected="unlocked")
            print("VOLUME STATES PASS", flush=True)

            check(db, 'S ^$S("VOL",1,"WRITELOCK")=1')
            backup(db, full, mask=3)
            check(db, 'W ^$S("VOL",1,"WRITELOCK"),":",^$S("VOL",1,"BACKUP_RUNNING"),":",^$S("VOL",1,"BACKUP_REVISION_NUMBER")', expected="1:0:1")
            check(db, 'S ^$S("VOL",1,"WRITELOCK")=0')
            restore(db, full, restored)
            restore(db, full, restored2, 2)
            archive_before = full.read_bytes()
            legacy = d/"legacy"
            legacy.write_bytes((int.from_bytes(archive_before[:4], sys.byteorder) ^ 1).to_bytes(4, sys.byteorder) + archive_before[4:-4])
            legacy_db = d/"legacy_db"
            restore(db, legacy, legacy_db, 2)
            assert legacy_db.read_bytes() == restored2.read_bytes()
            backup(db, full, mask=5, error="$ECODE=")
            assert full.read_bytes() == archive_before
            check(db, 'W ^$S("VOL",1,"BACKUP_RUNNING"),":",^$S("VOL",1,"BACKUP_REVISION_NUMBER")', expected="0:1")
            truncated = d/"truncated"
            previous = restored.read_bytes()
            truncated.write_bytes(archive_before[:-4])
            restore(db, truncated, restored, error="$ECODE=")
            assert previous == restored.read_bytes()
            restore(db, truncated, d/"absent", error="$ECODE=")
            assert not (d/"absent").exists()
            print("MULTIVOLUME FULL, LEGACY AND MANUAL LOCK PRESERVATION PASS", flush=True)

            check(db, 'S ^X="cumulative" K ^K S v=$J("",1000) F i=1:1:100 S ^A(i)=v_i')
            backup(db, cum, "CUMULATIVE")
            restore(db, cum, restored)
            check(db, 'W ^$S("VOL",1,"BACKUP_REVISION_NUMBER")', expected="1")
            check(db, 'S ^X="serial" K ^A S ^B(1)="new"')
            backup(db, serial, "SERIAL")
            restore(db, serial, restored)
            check(db, 'W ^$S("VOL",1,"BACKUP_REVISION_NUMBER")', expected="2")
            check(db, 'S ^X="final",^B(2)="two"')
            backup(db, nextserial, "SERIAL")
            previous = restored.read_bytes()
            truncated.write_bytes(nextserial.read_bytes()[:-4])
            restore(db, truncated, restored, error="$ECODE=")
            assert previous == restored.read_bytes()
            restore(db, nextserial, restored)
            print("CUMULATIVE AND SERIAL CHAIN PASS", flush=True)
            old = restored.read_bytes()
            restore(db, nextserial, restored, error="$ECODE=")
            assert old == restored.read_bytes()
            restore(db, cum, d/"missing", error="$ECODE=")
            assert not (d/"missing").exists()
            restore(db, full, db, error="$ECODE=")
            backup(db, db, error="$ECODE=")
            backup(db, d/"notthere"/"bad", error="$ECODE=")
            check(db, 'W ^$S("VOL",1,"BACKUP_RUNNING"),":",^$S("VOL",1,"BACKUP_REVISION_NUMBER")', expected="0:3")
            check(db, 'S ^AFTER=1')
            print("FAILURE ATOMICITY, REVISION AND ALIAS PROTECTION PASS", flush=True)
            concurrent, concurrent_db = d/"concurrent", d/"concurrent_db"
            writer = subprocess.Popen([str(BIN), "-x",
                'S v=$J("",1000) F r=1:1:10 K ^R F i=1:1:250 S ^R(i)=v_i',
                str(db)], stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            try:
                backup(db, concurrent)
                assert writer.communicate(timeout=90) == (b"", b"")
                assert writer.returncode == 0
            finally:
                if writer.poll() is None:
                    writer.kill()
                    writer.wait()
            restore(db, concurrent, concurrent_db)
            print("CONCURRENT SET/KILL BACKUP PASS", flush=True)
        finally:
            stop(db)
        for volume, cmd, expected in (
            (restored, 'W ^X,":",$D(^K),":",$D(^A),":",^B(1),":",^B(2),":",^$S("VOL",1,"BACKUP_REVISION_NUMBER"),":",$&%IC(1,0),":",$&%IC(1,-1)', "final:0:0:new:two:3:0:0"),
            (restored2, 'W ^Y,":",$&%IC(1,0)', "second:0"),
            (concurrent_db, 'W $&%IC(1,0),":",$&%IC(1,-1)', "0:0")):
            start(volume)
            try:
                check(volume, cmd, expected=expected)
            finally:
                stop(volume)
        print("RESTORED VOLUME REOPEN AND INTEGRITY PASS", flush=True)


if __name__ == "__main__":
    main()
