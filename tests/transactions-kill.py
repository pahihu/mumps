#!/usr/bin/env python3
"""Partial KILLs (KVALUE, KSUBSCRIPTS) of globals in a transaction.

Random SETs and KILLs are made on a global outside a transaction and on a
copy inside one. Every node must look the same ($DATA, $GET, $ORDER and
$QUERY in both directions), inside the transaction and after TCOMMIT.
"""
import os
import random
import sys
import time
from pathlib import Path
import subprocess
import tempfile

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()
sys.path.insert(0, str(Path(__file__).resolve().parent))
from proc_util import env_procs, ipc_ids, remove_ipc_since, stop_env  # noqa: E402

SUBS = ['1', '2', '"a"']
KEYS = [''] + [f'({a})' for a in SUBS] + [f'({a},{b})' for a in SUBS for b in SUBS] \
    + [f'(1,{a},{b})' for a in SUBS for b in SUBS]


def look(g):
    """Commands which write everything that can be seen of a global."""
    out = []
    for k in KEYS:
        r = g + k
        out.append(f'W $D({r}),":",$G({r},"-"),";"')
        out.append(f'W $P($Q({r}),"^",2,99)["(",";",$P($Q({r}),"(",2,9),";"')
        out.append(f'W $P($Q({r},-1),"(",2,9),"/",$Q({r},-1)="",";"')
        if k:
            out.append(f'W $O({r}),",",$O({r},-1),";"')
    return out


def main():
    ipc_before = ipc_ids()
    failures = 0
    with tempfile.TemporaryDirectory(prefix="mumps-tpk-") as tmp:
        db = Path(tmp) / "db"
        started = False

        def x(cmd):
            p = subprocess.run([str(BIN), "-x", cmd, str(db)], capture_output=True,
                               text=True, timeout=120)
            return p.stdout.replace("\r", "").replace("\n", "")

        def routine(lines):
            r = x('K a ' + ' '.join(
                'S a(%d)="%s"' % (i, s.replace('"', '""'))
                for i, s in enumerate(lines, 1)) + ' M ^$R("TPK")=a')
            assert r == "", r

        try:
            assert subprocess.run([str(BIN), "-v", "TEST", "-b", "4", "-s", "4000",
                                   str(db)], capture_output=True).returncode == 0
            assert subprocess.run([str(BIN), "-j", "4", "-g", "1", str(db)],
                                  capture_output=True).returncode == 0
            started = True
            for _ in range(150):
                if x('S ^ready=1 W ^ready') == "1":
                    break
                time.sleep(.2)
            time.sleep(1)
            rounds = int(os.environ.get("ROUNDS", 150))
            for seed in range(rounds):
                rnd = random.Random(seed)

                def ops(n, inside):
                    ref, tx = [], []
                    for i in range(n):
                        k = rnd.choice(KEYS)
                        what = rnd.choice(['S', 'S', 'S', 'K', 'KV', 'KS'])
                        arg = (lambda g: f'{g}{k}="v{inside}{i}"') if what == 'S' \
                            else (lambda g: g + k)
                        ref.append(f'{what} {arg("^ref")}')
                        tx.append(f'{what} {arg("^tx")}')
                    return ref, tx

                body = ['T ; test', 'RUN K ^ref,^tx']
                ref0, tx0 = ops(rnd.randint(0, 12), 0)
                ref1, tx1 = ops(rnd.randint(1, 12), 1)
                body += [' ' + c for c in ref0 + ref1 + tx0]  # no transaction
                body += [' TS'] + [' ' + c for c in tx1]
                for g, lab in (('^ref', 'A'), ('^tx', 'B')):
                    body += [f' D {lab}']
                body += [' TC  W "|"', ' D B', ' Q']
                for g, lab in (('^ref', 'A'), ('^tx', 'B')):
                    body += [f'{lab} ' + look(g)[0]]
                    body += [' ' + c for c in look(g)[1:]]
                    body += [' W "|"', ' Q']
                routine(body)
                got = x('D RUN^TPK')
                parts = got.split('|')
                # ref, tx inside, (the TCOMMIT marker), tx after the commit
                parts = [p for p in parts if p]
                if len(parts) != 3 or len(set(parts)) != 1:
                    failures += 1
                    print(f"FAIL seed {seed}: {got[:200]!r}")
                    print("\n".join(body[:body.index(" D A")]))
                    for p in parts[1:]:
                        for i, (a, b) in enumerate(zip(parts[0].split(';'),
                                                       p.split(';'))):
                            if a != b:
                                print("first difference at field", i, repr(a), repr(b))
                                break
                    if failures > 2:
                        break
            print(f"{seed + 1} random transactions, {failures} failures")
        finally:
            if started:
                x('K ^$J')
            stop_env(lambda: env_procs(os.getcwd(), str(db), BIN))
            remove_ipc_since(ipc_before)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
