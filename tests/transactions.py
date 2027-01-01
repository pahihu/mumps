#!/usr/bin/env python3
"""TSTART, TCOMMIT, TROLLBACK, TRESTART, $TLEVEL and $TRESTART.

Runs real stored routines in a disposable database: the control flow of a
restart through DO, $$ and XECUTE frames, FOR loops, by-reference arguments
and NEW all need compiled code, and the commit of concurrent jobs needs real
processes.
"""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()
sys.path.insert(0, str(Path(__file__).resolve().parent))
from proc_util import env_procs, ipc_ids, remove_ipc_since, stop_env  # noqa: E402

failures = 0


def invoke(*args, timeout=120):
    return subprocess.run([str(BIN), *map(str, args)], capture_output=True,
                          text=True, timeout=timeout)


def xq(code):
    """An XECUTE of code, for a FOR loop which must not swallow the line."""
    return 'X "' + code.replace('"', '""') + '" '


def clean(p):
    return p.stdout.replace("\r", "").replace("\n", "")


def main():
    global failures
    ipc_before = ipc_ids()
    with tempfile.TemporaryDirectory(prefix="mumps-tp-") as tmp:
        db = Path(tmp) / "db"
        started = False
        try:
            assert invoke("-v", "TEST", "-b", 4, "-s", 4000, db).returncode == 0
            assert invoke("-j", 20, "-g", 1, "-a", 32, db).returncode == 0
            started = True
            good = 0
            for _ in range(150):               # daemons need a moment
                p = invoke("-x", 'S ^ready=1 W ^ready,$D(^ready)', db)
                good = good + 1 if clean(p) == "11" else 0
                if good == 3:
                    break
                time.sleep(.2)
            else:
                raise RuntimeError("the environment does not answer")

            def x(cmd):
                p = invoke("-x", cmd, db)
                x.err = p.stderr.strip()
                return clean(p)
            x.err = ""

            def check(name, cmd, expected):
                global failures
                got = x(cmd)
                ok = got == expected
                print(("PASS " if ok else "FAIL ") + name, flush=True)
                if not ok:
                    failures += 1
                    print(f"   cmd: {cmd}\n   expected: {expected!r}\n"
                          f"   got:      {got!r}", flush=True)
                    if x.err:
                        print(f"   stderr:   {x.err[-300:]}", flush=True)

            def error(name, cmd, code):
                global failures
                p = invoke("-x", cmd, db)
                ok = p.returncode > 0 and f",{code}," in p.stdout
                print(("PASS " if ok else "FAIL ") + name, flush=True)
                if not ok:
                    failures += 1
                    print(f"   cmd: {cmd}\n   got: {p.stdout!r}", flush=True)

            def routine(name, lines):
                source = ','.join(f'a({i})="{l.replace(chr(34), chr(34) * 2)}"'
                                  for i, l in enumerate(lines, 1))
                r = x(f'S {source} M ^$R("{name}")=a')
                assert r == "", r

            # --- the commands and special variables
            check("levels", 'W $TL,$TR TS  W $TL TS  W $TL TC  W $TL TC  W $TL',
                  "001210")
            check("abbreviations", 'TSTART  W $TLEVEL TCOMMIT  W $TLEVEL,$TRESTART',
                  "10" + "0")
            check("TSTART argument list ignored",
                  'TS (a,b):SERIAL  W $TL TC  TS *  W $TL TC  TS  W $TL TC',
                  "111")
            error("TCOMMIT without TSTART", 'TC', 'Z98')
            error("TROLLBACK without TSTART", 'TRO', 'Z98')
            error("TRESTART without TSTART", 'TRE', 'Z98')
            # TRESTART limit
            S = '^$SYSTEM("TP_MAXRESTARTS")'
            check("default restart limit", f'W {S}', "1000")
            error("restart limit too high", f'S {S}=1001', 'M28')
            error("restart limit negative", f'S {S}=-1', 'M28')
            check("limit 0: no TRESTART, TCOMMIT works", f'S {S}=0 TS  S ^g=7 TC  W ^g', "7")
            error("limit 0: TRESTART", 'TS  TRE', 'Z99')
            check("exactly as many TRESTARTs as the limit",
                  f'S {S}=5 TS () X "I $TR<5 TRE" W $TR TC  W $TL', "50")
            error("one TRESTART too many", 'TS () TRE', 'Z99')
            check("nothing is left of it", 'W $TL,",",$TR', "0,0")
            x(f'S {S}=1000')
            error("TROLLBACK to the current level", 'TS  TRO 1', 'Z102')
            error("TROLLBACK below zero", 'TS  TRO -2', 'Z102')
            error("TROLLBACK n without TSTART", 'TRO 1', 'Z98')
            check("TROLLBACK n", 'K ^g S x=1 TS  S x=2,^g=1 TS  S x=3,^g=2 TS  S x=4,^g=3 '
                  'TRO 1 W $TL,x,^g TC  W ^g', "1211")
            check("TROLLBACK -1 and commit", 'K ^g TS  S ^g(1)=1 TS  K ^g S ^g(2)=2 '
                  'TRO -1 TC  W $D(^g(1)),$D(^g(2))', "10")
            check("NEW is not undone, the hidden value is",
                  'S x=1 TS  S x=2 N x S x=3 TRO  W x', "3")
            check("postconditionals", 'TS:0  W $TL TS:1  W $TL TC:0  W $TL TC:1  W $TL',
                  "0110")

            # --- globals
            check("commit", 'K ^g S ^g=1 TS  S ^g=2 W ^g TC  W ^g', "22")
            check("rollback", 'K ^g S ^g=1 TS  S ^g=2,^g(1)=3 W ^g TRO  W ^g,$D(^g(1))', "21" + "0")
            check("kill rollback",
                  'K ^g S ^g=1,^g(1)=2,^g(2)=3 TS  K ^g W $D(^g) TRO  W $D(^g),^g(2)',
                  "011" + "3")
            check("nested levels commit once",
                  'K ^g TS  S ^g=1 TS  S ^g(1)=2 TC  W $TL TC  W ^g,^g(1),$TL', "112" + "0")
            check("TROLLBACK drops all levels",
                  'K ^g TS  S ^g=1 TS  S ^g(1)=2 TRO  W $TL,$D(^g)', "00")
            check("reads see the changes",
                  'K ^g S ^g(1)=1,^g(3)=3 TS  S ^g(2)=2 K ^g(1) '
                  'W $D(^g(1)),$D(^g(2)),$D(^g(3)),$D(^g)," " S i="" '
                  + xq('F  S i=$O(^g(i)) Q:i=""  W i,","') + 'TRO',
                  "01110 " + "2,3,")
            check("order backwards and $QUERY",
                  'K ^g S ^g(1)=1,^g(3)=3 TS  S ^g(2)=2,^g(4)=4 K ^g(3) S i="" '
                  + xq('F  S i=$O(^g(i),-1) Q:i=""  W i,","') +
                  'W "|",$Q(^g(1)),"|",$Q(^g(2),-1),"|",$Q(^g(4)),"|" TRO',
                  "4,2,1,|^g(2)|^g(1)||")
            check("kill covers a subtree, a later set stays",
                  'K ^g S ^g(1,1)=1,^g(1,2)=2,^g(2)=3 TS  K ^g(1) S ^g(1,5)=5 '
                  'W $D(^g(1,1)),$D(^g(1,5)),$D(^g(1)),$O(^g(1,"")) TC  '
                  'W "|",$D(^g(1,1)),$D(^g(1,5))',
                  "0" + "1" + "10" + "5" + "|01")
            check("$ORDER with data",
                  'K ^g S ^g(1)=1,^g(2)=2 TS  S ^g(1)=11 S x=$O(^g(""),1,v) W x,v TC',
                  "111")
            check("$ZINCREMENT in a transaction",
                  'K ^g S ^g=5 TS  W $ZINCR(^g)," " W $ZINCR(^g,3) TRO  W ^g', "6 95")
            check("string subscripts and numbers collate",
                  'K ^g TS  S ^g("b")=1,^g("a")=2,^g(10)=3,^g(9)=4,^g(-1)=5 S i="" '
                  + xq('F  S i=$O(^g(i)) Q:i=""  W i,","') + 'TRO',
                  "-1,9,10,a,b,")

            check("KVALUE in a transaction",
                  'K ^g S ^g(1)=1,^g(1,1)=2 TS  KV ^g(1) W $D(^g(1)),^g(1,1) TC  '
                  'W $D(^g(1)),^g(1,1)', "102102")
            check("KSUBSCRIPTS in a transaction",
                  'K ^g S ^g(1)=1,^g(1,1)=2 TS  KS ^g(1) W $D(^g(1)),^g(1) TC  '
                  'W $D(^g(1)),^g(1)', "1111")
            check("partial KILLs rolled back",
                  'K ^g S ^g=1,^g(1)=2 TS  KV ^g KS ^g W $D(^g) TRO  W $D(^g),^g,^g(1)',
                  "0" + "11" + "12")
            # TRANTAB entry target=source: ^tsrc means ^tdst
            x('S ^$SYSTEM("TRANTAB",1)="^[""MGR""]tdst=^[""MGR""]tsrc"')
            check("translated global in a transaction",
                  'K ^tsrc TS  S ^tsrc=1 W ^tsrc,^["MGR"]tdst TC  W ^["MGR"]tdst', "111")
            x('K ^$SYSTEM("TRANTAB",1)')

            # --- local variables
            check("locals rolled back",
                  'S x=1,x(1)=5 TS  S x=2,y=3,x(1)=6,x(2)=7 K x(1) '
                  'W x,y TRO  W x,$D(y),$D(x),x(1),$D(x(2))', "231" + "0" + "11" + "5" + "0")
            check("kill of a variable rolled back",
                  'S x=1,x(1)=2,x(1,1)=3 TS  K x W $D(x) TRO  W $D(x),x,x(1),x(1,1)',
                  "0" + "11" + "123")
            check("KSUBSCRIPTS / KVALUE rolled back",
                  'S x=1,x(1)=2 TS  KS x W $D(x) KV x W $D(x) TRO  W $D(x),x,x(1)',
                  "1" + "0" + "11" + "12")
            check("locals commit",
                  'S x=1 TS  S x=2,y=3 TC  W x,y', "23")
            check("restart restores locals",
                  'S x=1 TS  S x=x+1 X "I $TR<3 TRE" W x," ",$TR TC', "2 3")
            check("longer value rolled back",
                  'S x="a" TS  S x="abcdefghijklmnopqrstuvwxyz0123456789" TRO  W x', "a")

            routine("TPT", [
                "TPT ; transaction tests",
                "RES(n) ; restart from a deeper frame",
                ' S c=0,^tpt=0',
                ' TS  S c=c+1,^tpt=^tpt+1 D DEEP(n) W "tr=",$TR," " TC  Q c_":"_^tpt_":"_$TR',
                "DEEP(n) N z S z=c",
                ' I $TR<n TRE',
                ' Q',
                "FN(n) ; from an extrinsic function",
                ' S c=0 TS  S c=c+1 S r=$$F2(n) TC  Q c_":"_r',
                "F2(n) I $TR<n TRE",
                ' Q $TR',
                "XEC(n) ; from XECUTE",
                ' S c=0 TS  S c=c+1 X "I $TR<"_n_" TRE" S t=$TR TC  Q c_":"_t',
                "FOR(n) ; inside a FOR loop",
                ' S s=0 F i=1:1:3 S x=0 D ONE(i,n)',
                ' Q s_":"_$TR',
                "ONE(i,n) TS  S x=x+i,s=s+x",
                ' I i=2,$TR<n TRE',
                ' TC  Q',
                "REF() ; by reference",
                ' S a=1,b=2 TS  D INC(.a) S b=b+10',
                ' I $TR<1 TRE',
                ' TC  Q a_":"_b_":"_$TR',
                "INC(v) S v=v+1 Q",
                "NEWT() ; NEW in the TSTART frame",
                ' S x=1,y=1 D N1 Q x_y_$TL',
                "N1 TS  N x S x=5,y=y+1",
                ' I $TR<1 TRE',
                ' TC  Q',
                "QUITF ; QUIT from the TSTART frame",
                ' D Q1 Q "after:"_$TL',
                "Q1 TS  S ^tpq=1 Q",
                "GOTOF ; GOTO another routine from the TSTART frame",
                ' TS  G TPT2^TPT2',
            ])
            check("restart through DO", 'W $$RES^TPT(2)', "tr=2 1:1:0")
            check("restart through $$", 'W $$FN^TPT(2)', "1:2")
            check("restart through XECUTE", 'W $$XEC^TPT(2)', "1:2")
            check("restart in a FOR loop", 'W $$FOR^TPT(1)', "6:0")
            check("restart by reference", 'W $$REF^TPT', "2:12:0")
            check("NEW in the TSTART frame, restart", 'W $$NEWT^TPT()', "120")
            error("QUIT from the TSTART frame", 'D QUITF^TPT', 'Z101')
            check("QUIT rolled the transaction back", 'W $D(^tpq),$TL', "00")
            error("GOTO another routine", 'D GOTOF^TPT', 'Z101')

            # HALT inside a transaction discards it
            x('K ^h TS  S ^h=1 H')
            check("HALT discards", 'W $D(^h)', "0")

            # --- concurrency
            x('K ^cnt S ^cnt=0')
            routine("TPC", [
                "TPC",
                "RUN(n) F i=1:1:n TS  S ^cnt=^cnt+1 TC ",
                " Q",
                "RUNR(n) S r=0 F i=1:1:n TS  S ^cnt=^cnt+1 S r=r+$TR TC ",
                " Q r",
                "RUNH(n) S r=0 F i=1:1:n TS  S v=^cnt H .002 S ^cnt=v+1 S r=r+$TR TC ",
                " Q r",
            ])
            jobs = 8
            per = 300
            procs = [subprocess.Popen([str(BIN), "-x", f'W $$RUNR^TPC({per})', str(db)],
                                      stdout=subprocess.PIPE, text=True)
                     for _ in range(jobs)]
            restarts = 0
            for p in procs:
                out, _ = p.communicate(timeout=300)
                restarts += int(out.replace("\r", "").strip() or 0)
            check(f"{jobs} jobs x {per} increments, no lost update",
                  'W ^cnt', str(jobs * per))
            print(f"     ({restarts} restarts)", flush=True)

            x('K ^cnt S ^cnt=0')
            jobs, per = 6, 25
            procs = [subprocess.Popen([str(BIN), "-x", f'W $$RUNH^TPC({per})', str(db)],
                                      stdout=subprocess.PIPE, text=True)
                     for _ in range(jobs)]
            restarts = 0
            for p in procs:
                out, _ = p.communicate(timeout=300)
                restarts += int(out.replace("\r", "").strip() or 0)
            check(f"{jobs} jobs x {per} slow increments (lock-out after 3 failures)",
                  'W ^cnt', str(jobs * per))
            ok = restarts > 0
            print(("PASS " if ok else "FAIL ") + f"conflicts happened ({restarts} restarts)",
                  flush=True)
            if not ok:
                failures += 1

            # more blocks than the buffer cache holds (-g 1: 1 MB)
            x('S v="",$P(v,"x",900)="" X "F i=1:1:2000 S ^big(i)=v"')
            total = str(2000 * 899)
            routine("TPB", [
                "TPB",
                'SUM() N i,n S n=0,i="" F  S i=$O(^big(i)) Q:i=""  S n=n+$L(^big(i))',
                " Q n",
                "RD() TS  S n=$$SUM() TC  Q n",
                "WR() TS  S n=$$SUM(),^sum=n TC  Q ^sum",
                "SLOW(w) TS  S n=$$SUM() H 1 S t=$TR S:w ^sum=n TC  Q n_\":\"_t",
                "UPD H .5 S ^big(1)=\"\" Q",
            ])
            check("large transaction, read only", 'W $$RD^TPB()', total)
            check("large transaction with a write", 'W $$WR^TPB()', total)
            for w, name in ((0, "read only"), (1, "with a write")):
                x('S v="",$P(v,"x",900)="" S ^big(1)=v')
                p = subprocess.Popen([str(BIN), "-x", f'W $$SLOW^TPB({w})', str(db)],
                                     stdout=subprocess.PIPE, text=True)
                x('D UPD^TPB')
                out, _ = p.communicate(timeout=120)
                ok = out.replace("\r", "").strip() == f"{1999 * 899}:1"
                print(("PASS " if ok else "FAIL ") + f"large transaction restarted, {name}",
                      flush=True)
                if not ok:
                    failures += 1
                    print("   got", repr(out))

            # a read-only transaction is restarted when its data changed
            x('S ^ro=1')
            routine("TPR", [
                "TPR",
                "RD() TS  S v=^ro H .5 S t=$TR TC  Q v_\":\"_t",
                "WR H .2 S ^ro=2 Q",
            ])
            p = subprocess.Popen([str(BIN), "-x", 'W $$RD^TPR', str(db)],
                                 stdout=subprocess.PIPE, text=True)
            time.sleep(.2)
            x('D WR^TPR')
            out, _ = p.communicate(timeout=60)
            ok = out.replace("\r", "").strip() == "2:1"
            print(("PASS " if ok else "FAIL ") + "validation restarts a reader", flush=True)
            if not ok:
                failures += 1
                print("   got", repr(out))
        finally:
            if started:
                try:
                    invoke("-x", 'K ^$J', db, timeout=30)
                except subprocess.TimeoutExpired:
                    pass
            stop_env(lambda: env_procs(os.getcwd(), str(db), BIN))
            remove_ipc_since(ipc_before)
    time.sleep(5)                   # a new environment right after is flaky
    print("failures:", failures)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
