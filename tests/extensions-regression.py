#!/usr/bin/env python3
"""Documented language extensions, in a disposable M environment."""
import concurrent.futures
import os
from pathlib import Path
import re
import subprocess
import tempfile
import time
from datetime import datetime

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def invoke(*args, env=None):
    return subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                          text=True, timeout=90, env=env)


def run(*args, expected=None, env=None):
    p = invoke(*args, env=env)
    result = p.stdout.replace("\r", "").replace("\n", "")
    if p.returncode or "$ECODE=" in result or (args[0] == "-x" and p.stderr):
        raise AssertionError((args, p.returncode, result[:500], p.stderr))
    if expected is not None and result != expected:
        raise AssertionError((args, result[:500], expected[:500]))
    return result


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-extensions-") as tmp:
        db = Path(tmp) / "db"
        run("-v", "TEST", "-b", 4, "-s", 100, db)
        run("-j8", "-g1", "-a32", db)
        try:
            def check(cmd, expected, env=None):
                return run("-x", cmd, db, expected=expected, env=env)

            def error(cmd, code):
                p = invoke("-x", cmd, db)
                assert p.returncode > 0 and f",{code}," in p.stdout, (cmd, p)

            # HANG uses fractional seconds, and $ZH has six fractional digits.
            t = time.monotonic()
            check("H .075 W 1", "1")
            assert time.monotonic() - t >= .060
            for _ in range(10):
                h = run("-x", "W $ZHOROLOG", db)
                assert re.fullmatch(r"\d+,\d+\.\d{6}", h), h

            check('S a=1,a(1)=2,b=3,b(1)=4 KV (b) W $D(a),":",$D(b) '
                  'KS (b) W ":",$D(a),":",$D(b)', '10:11:0:11')
            check('S a=1,a(1)=2 KV a K a W $D(a)', '0')
            check('S ^a=1,^a(1)=2,^a(1,1)=3 KV ^a(1) '
                  'W $D(^a(1)),":" KS ^a W $D(^a),":",$D(^a(1,1))', '10:1:0')
            check('S a=1,a(1)=2,v="a" KV @v W $D(a),":" KS @v W $D(a)', '10:0')

            # Value targets: successful reads change the target, valueless
            # nodes and end-of-traversal leave it untouched.
            for a in ("a", "^a"):
                check(f'K {a} S {a}(1)="one",{a}(2)="two",{a}(3,1)="kid",v="old" '
                      f'W $D({a}(1),v),":",v,":",$O({a}(1),1,v),":",v,":",'
                      f'$Q({a}(2),-1,v),":",v,":",$D({a}(3),v),":",v,":",'
                      f'$O({a}(2),1,v),":",v,":",$O({a}(3),1,v),":",v',
                      f'1:one:2:two:{a}(1):one:10:one:3:one::one')
            check('S ^a(1)="one" W $D(^a(1),^target),":",^target', '1:one')
            error('W $O(a(1),0,v)', 'Z12')
            error('S a=1 W $D(a,^$ROUTINE("Bad",1))', 'M29')

            check('W $&%E(255,"H"),":",$&E(65535,"H"),":",$&%E(4294967295,"H"),":",$&%E(-1,"H")', 'FF:FFFF:FFFFFFFF:FFFFFFFF')
            error('W $&%E(4294967296,"H")', "M28")
            f = Path(tmp) / "file"
            f.write_text("test")
            os.utime(f, (-123456789, 1700000200))
            stat = f.stat()
            def horolog(ts):
                d = datetime.fromtimestamp(ts)
                return f"{(d.date()-datetime(1840,12,31).date()).days},{d.hour*3600+d.minute*60+d.second}"
            for attr, ts in (("ATIME", stat.st_atime), ("MTIME", stat.st_mtime), ("CTIME", stat.st_ctime)):
                check(f'W $&%FILE("{f}","{attr}")', horolog(ts))
            check('W $&%HOST("<client>","NAME")', '2001:db8::1',
                  env={**os.environ, "SSH_CLIENT": "2001:db8::1 1234 22"})
            check('S x=$STORAGE,a=1 W ($S<x)', '1')

            # Explicit list values, undefined slots, empty strings, nesting,
            # ranges, single-element updates, range splicing and padding.
            check('S a=$LISTBUILD("a",,"","c") W $LISTLENGTH(a),":",$LISTDATA(a,2),":",'
                  '$LD(a,3),":",$LISTGET(a,2,"D"),":",$LG(a,3,"D"),":",$LIST(a,-1),":",'
                  '$LISTFIND(a,"c"),":",$LF(a,"a",1)', '4:0:1:D::c:4:0')
            check('S a=$LB("a","b","c") S $LIST(a,2)="X" W $LL(a),":",$LI(a,2),":",$LI(a,3)',
                  '3:X:c')
            check('S a=$LB("a","b","c") S $LI(a,2,3)=$LB("X","Y") '
                  'W $LL(a),":",$LI(a,2),":",$LI(a,3)', '3:X:Y')
            check('S a=$LB("a","b","c") S $LI(a,2,-1)=$LB("X") '
                  'W $LL(a),":",$LI(a,-1)', '2:X')
            check('S a=$LB("a") S $LI(a,4)="X" W $LL(a),":",$LD(a,2),":",$LI(a,4)', '4:0:X')
            check('S a=$LB() S $LI(a,-1)="X" W $LL(a),":",$LI(a)', '1:X')
            check('S a=$LB("a","b","c") S $LI(a,2)=$LB("x","y") '
                  'W $LL(a),":",$LI($LI(a,2),2),":",$LI($LI(a,2,3),2)', '3:y:c')
            for expr in ('$LI($C(127),1)', '$LD($C(127),1)', '$LG($C(127),1)',
                         '$LF($C(127),"x")', '$LL($C(127))', '$LI($C(127),1,1)'):
                error("W "+expr, "Z76")
            error('W $LI($LB(,),1)', 'Z77')

            # Empty bit strings, unequal lengths, partial final bytes, and
            # aliases. Check results by decoding rather than comparing RLE.
            check('S a=$ZBITSTR(3,1),b=$ZBITSTR(10) S b=$ZBITSET(b,8,1) '
                  'W $ZBITLEN(a),":",$ZBITCOUNT(a),":",$ZBITGET(a,4),":",'
                  '$ZBITFIND(a,0),":",$ZBF(a,0,2),":",$ZBF(b,1,7),":",'
                  '$ZBC($ZBITNOT(a)),":",$ZBL($ZBITAND(a,b)),":",'
                  '$ZBC($ZBITOR(a,b)),":",$ZBC($ZBITXOR(a,b))', '3:3:0:0:0:8:0:3:4:4')
            check('S a=$ZBITSTR(0),b=$ZBITSTR(19,1) W $ZBL($ZBA(a,b)),":",'
                  '$ZBC($ZBO(a,b)),":",$ZBC($ZBX(b,a)),":",$ZBL($ZBN(a)),":",'
                  '$ZBG($ZBS(a,9,1),9)', '0:19:19:0:1')
            check('W $ZBC($ZBITSTR(2,.5)),":",$ZBG($ZBS($ZBITSTR(1),1,-.5),1),":",'
                  '$ZBF($ZBITSTR(1,1),.5)', '2:1:1')
            check('W $ZBL($ZBITSTR(262128)),":",$ZBC($ZBITSTR(262128,1))', '262128:262128')
            for expr in ('$ZBL($C(0,127))', '$ZBC($C(0,255))',
                         '$ZBN($C(1))', '$ZBG($C(0,255),1)',
                         '$ZBO($ZBITSTR(0),$C(0,127))'):
                error("W "+expr, "Z75")
            error('W $ZBITSTR(2147483647)', 'M75')
            mode = '^$J($J,"trusted_bitvectors")'
            check(f'W {mode} S {mode}=1 W ":",{mode} S {mode}=0 W ":",{mode}', '0:1:0')
            check(f'S {mode}=1,a=$C(0,0,128,255) W $ZBG(a,1),":",$ZBF(a,1)', '1:1')
            error(f'S {mode}=1 W $ZBG($C(0,0,128,255),9)', 'Z75')
            error(f'S {mode}=1 W $ZBN($C(0,0,128,255))', 'Z75')
            error(f'S {mode}=1 S {mode}=0 W $ZBG($C(0,0,128,255),1)', 'Z75')
            error(f'S {mode}=2', 'M28')
            check(f'W {mode}', '0')


            # Compile small class hierarchy and user extensions via MERGE
            # into the routine SSVN (the documented compiler entry).
            def routine(name, lines):
                source = ','.join(f'a({i})="{line.replace(chr(34), chr(34)*2)}"'
                                  for i, line in enumerate(lines, 1))
                check(f'S {source} M ^$R("{name}")=a', '')
            routine("%Object", ["%Object", '%Unknown(self,msg) Q msg'])
            routine("Left", ["Left", 'Method(self) Q "L"', 'Both(self) Q "L"'])
            routine("Right", ["Right", 'Other(self) Q "R"', 'Both(self) Q "R"'])
            routine("Child", ["Child", "%Parents ;;Left,Right"])
            check('W $ZSEND("x@Right","Method"),":",$ZSEND("x@Child","Method"),":",'
                  '$ZSEND("x@Child","Method"),":",$ZSEND("x@Child","Both"),":",'
                  '$ZSEND("x@Child","Missing"),":",$ZSEND("x@Child","Missing")', 'Method:L:L:R:Missing:Missing')
            routine("%ZZFN", ["%ZZFN", 'ZZADD(a,b) Q a+b', 'ZZF1(a) Q a'])
            routine("%ZZCMD", ["%ZZCMD", 'ZZSAVE(a,b) S ^zz=a+b Q', 'ZZC1(a) S ^zz=a Q'])
            check('ZZSAVE 2:3 W ^zz,":",$ZZADD(4,5)', '5:9')
            check('ZZC1 7 W ^zz,":",$ZZF1(8)', '7:8')
            routine("ListTest", ["ListTest", 'Run() S x=$LB(1,2,3) S $LI(x,2,-1)=$LB(4) Q $LL(x)'])
            check('W $$Run^ListTest()', '2')
            routine("BitTest", ["BitTest",
                'Run() S a=$ZBITSTR(262128),b=$ZBITSET(a,131073,1)',
                ' S c=$ZBITNOT(b),d=$ZBITAND(b,c),e=$ZBITOR(b,c),f=$ZBITXOR(e,c)',
                ' Q $ZBC(d)_":"_$ZBC(e)_":"_$ZBF(f,1)_":"_$ZBG(f,131073)_":"_$ZBL(f)'])
            check('W $$Run^BitTest()', '0:262128:131073:1:262128')
            check(f'S {mode}=1 W $$Run^BitTest()', '0:262128:131073:1:262128')
            routine("TrustedJob", ["TrustedJob", f'Run S ^trustedchild={mode} Q'])
            check(f'K ^trustedchild S {mode}=1 J Run^TrustedJob '
                  'F i=1:1:100 Q:$D(^trustedchild)  H .01', '')
            check('W ^trustedchild', '0')
            check(f'K ^trustedchild S {mode}=1,f=$&%FORK '
                  f'X "I f<0 S ^trustedchild=^$J($J,""trusted_bitvectors"") H" '
                  'X "F i=1:1:100 Q:$D(^trustedchild)  H .01" '
                  f'W ^trustedchild,":",{mode}', '0:1')


            # Increment with concurrent interpreters. SEQ starts at zero
            # and reserves batches; unused IDs may create gaps.
            check('K ^ctr,^seq W $ZINCREMENT(a),":",$ZINCR(a,-.5)', '1:.5')
            def worker(_):
                return run("-x", 'F i=1:1:200 S x=$ZINCR(^ctr) W $ZINCR(^seq,"SEQ"),":"', db)
            with concurrent.futures.ThreadPoolExecutor(max_workers=3) as pool:
                results = list(pool.map(worker, range(3)))
            ids = [int(x) for r in results for x in r.split(":") if x]
            assert len(ids) == len(set(ids)) == 600, len(set(ids))
            check('W ^ctr', '600')
            check('S ^badseq=9223372036854775807', '')
            error('W $ZINCR(^badseq,"SEQ")', "M28")
            check('W ^badseq', '9223372036854775807')
            check('S ^badseq=.5', '')
            error('W $ZINCR(^badseq,"SEQ")', "M28")
            check('W ^badseq', '.5')
            error('S a="' + '9'*200 + '" W $ZINCR(a)', "M92")
            # A fork must not inherit the parent's still-reserved ID.
            check('K ^child,^forkseq S a=$ZINCR(^forkseq,"SEQ"),f=$&%FORK '
                  'X "I f<0 S ^child=$ZINCR(^forkseq,""SEQ"") H" '
                  'X "F i=1:1:100 Q:$D(^child)  H .01" '
                  'S b=$ZINCR(^forkseq,"SEQ") W (a\'=b)&(a\'=^child)&(b\'=^child)', '1')

            print("DOCUMENTED EXTENSIONS PASS", flush=True)
        finally:
            run("-x", "K ^$J", db)


if __name__ == "__main__":
    main()
