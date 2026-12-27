#!/usr/bin/env python3
"""Exercise local-array language semantics using a disposable database."""
import os
from pathlib import Path
import subprocess
import tempfile

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()


def run(*args, expected=None):
    p = subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                       text=True, timeout=90)
    result = p.stdout.replace("\r", "").replace("\n", "")
    if p.returncode or "$ECODE=" in result or (args[0] == "-x" and p.stderr):
        raise AssertionError((args, p.returncode, result[:500], p.stderr))
    if expected is not None and result != expected:
        raise AssertionError((args, result[:500], expected[:500]))
    return p


def main():
    with tempfile.TemporaryDirectory(prefix="mumps-local-") as tmp:
        db = Path(tmp) / "db"
        run("-v", "TEST", "-b", 4, "-s", 100, db)
        run("-j4", "-g1", "-a32", db)
        try:
            def check(cmd, expected):
                run("-x", cmd, db, expected=expected)

            check('S a="root",a(1)="one",a(1,2)="child",a(2)="two",a("x")="str" '
                  'W $D(a),":",$D(a(1)),":",$D(a(1,1)),":",$O(a(1)),":",'
                  '$O(a(""),-1),":",$Q(a(1)),":",$Q(a(1),-1),":",$Q(a(2),-1)',
                  '11:11:0:2:x:a(1,2):a:a(1,2)')
            check('S a(-2)=1,a(-.5)=2,a(0)=3,a(.5)=4,a(2)=5,a("02")=6,a("x")=7 '
                  'S k="" F i=1:1:7 S k=$O(a(k)) W k,":"',
                  '-2:-.5:0:.5:2:02:x:')
            check('S a(1,1)=1,a(1,2)=2,a(2)=3 W $O(a(1,2)),":",'
                  '$O(a(1,1),-1),":",$O(a(1,""),-1),":",$O(a(1,"")),":",$O(a(1))',
                  '::2:1:2')
            check('S a(1)=1,a(1,2)=2,a(2)=3 KVALUE a(1) '
                  'W $D(a(1)),":",$D(a(1,2)),":" KSUBSCRIPTS a(1) W $D(a(1)),":",$D(a(2))',
                  '10:1:0:1')
            check('S a(1)="one",a(2)="two" W $O(a(1),1,v),":",v,":",$Q(a(1),1,v),":",v',
                  '2:two:a(2):two')
            check('X "F i=1:1:10000 S a(i)=i" X "F i=1:2:10000 K a(i)" '
                  'W $O(a("")),":",$O(a(""),-1),":",$D(a(9999)),":",a(10000)',
                  '2:10000:0:10000')
            check('S a(1)="one",a(2)="two" W $&%ZWRITE(0)', 'a(1)=onea(2)=two')
            # MERGE compiles real stored bytecode (unlike command-line XECUTE).
            lines = [
                "IndexTest",
                'Run() N a,i,s S a=10,a(1)=20,s=0',
                ' F i=1:1:100 S s=s+a(1),a(1)=a(1)+1',
                ' D Scope D Alias(.a)',
                ' W s,":",a,":",a(1),":",$D(a(2)),":",i',
                ' K a S a(1)=7 W ":",a(1),":",$D(a) Q',
                'Scope N a S a=99,a(1)=99 Q',
                'Alias(x) S x=x+1,x(1)=x(1)+1,x(2)=7 Q',
            ]
            source = ','.join(f'a({i})="{line.replace(chr(34), chr(34)*2)}"'
                              for i, line in enumerate(lines, 1))
            check(f'S {source} M ^$R("IndexTest")=a', '')
            check('D Run^IndexTest()', '6950:11:121:1:100:7:10')
            # Fill the entire 256-entry compiler table. The last index
            # has an existing named fallback because volset is one byte.
            lines = ["FullIndex Q"]
            for start in range(0, 256, 16):
                lines.append(("Run S " if start == 0 else " S ") + ",".join(f"v{i}={i}" for i in range(start, start+16)))
            lines.append(' S overflow=256 W v0,":",v254,":",v255,":",overflow Q')
            source = ','.join(f'a({i})="{line.replace(chr(34), chr(34)*2)}"'
                              for i, line in enumerate(lines, 1))
            check(f'S {source} M ^$R("FullIndex")=a', '')
            check('D Run^FullIndex', '0:254:255:256')
            print("INDEXED LOCAL BYTECODE PASS", flush=True)
            print("LOCAL ARRAY INTERPRETER PASS", flush=True)
        finally:
            run("-x", "K ^$J", db)


if __name__ == "__main__":
    main()
