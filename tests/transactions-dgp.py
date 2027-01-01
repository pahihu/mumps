#!/usr/bin/env python3
"""Transactions on remote (DGP) volumes.
Usage: tests/transactions-dgp.py [./mumps] [baseport]

Three systems on 127.0.0.1: A (SYSID 1) runs the transactions, B (2) and
C (3) are mounted as volumes RB and RC. A reaches B through a proxy which can
delay or swallow the commit message, to make a partial commit and a lost reply.
"""
import os
import random
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from proc_util import env_procs, ipc_ids, remove_ipc_since, stop_env  # noqa: E402

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "./mumps")
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9500
D = tempfile.mkdtemp(prefix="mumps-tpd-")
ENV = {"A": 1, "B": 2, "C": 3}
PORT = {"A": BASE, "B": BASE + 20, "C": BASE + 40}
PROXY = BASE + 60
B = '^["MGR","RB"]'
C = '^["MGR","RC"]'
failures = 0

hold = {"delay": 0, "drop": False, "seen": threading.Event()}


def pipe(src, dst, requests):
    """Forward SP/TCP: 8 byte header, then frames of 8 byte length + data."""
    try:
        def read(n):
            b = b""
            while len(b) < n:
                d = src.recv(n - len(b))
                if not d:
                    raise OSError
                b += d
            return b
        dst.sendall(read(8))
        while True:
            head = read(8)
            data = read(struct.unpack(">Q", head)[0])
            # request id(s), then the DGP header: code at 0, msgflag at 7
            if requests and len(data) > 12 and data[4] == 46 and data[11] == 0:
                hold["seen"].set()
                if hold["drop"]:
                    hold["reply_lost"] = True       # never answered,
                    dst.sendall(head + data)        # but applied
                    continue
                time.sleep(hold["delay"])
            if not requests and hold.get("reply_lost"):
                hold["reply_lost"] = False
                continue
            dst.sendall(head + data)
    except OSError:
        pass
    finally:
        for s in (src, dst):
            try:
                s.shutdown(socket.SHUT_RDWR)
            except OSError:
                pass


def proxy(listener):
    while True:
        try:
            c, _ = listener.accept()
        except OSError:
            return
        s = socket.create_connection(("127.0.0.1", PORT["B"]))
        threading.Thread(target=pipe, args=(c, s, True), daemon=True).start()
        threading.Thread(target=pipe, args=(s, c, False), daemon=True).start()


def x(env, cmd, to=60):
    try:
        p = subprocess.run([M, "-x", cmd, f"{D}/{env}"], capture_output=True,
                           text=True, errors="replace", timeout=to)
    except subprocess.TimeoutExpired:
        return "TIMEOUT"
    return p.stdout.replace("\r", "").replace("\n", "")


def bg(env, cmd):
    return subprocess.Popen([M, "-x", cmd, f"{D}/{env}"], stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, text=True, errors="replace")


def check(name, got, want):
    global failures
    ok = got == want
    print(("PASS " if ok else "FAIL ") + name, flush=True)
    if not ok:
        failures += 1
        print(f"   want {want!r}\n   got  {got!r}", flush=True)


def routine(env, name, lines):
    x(env, "K ^tmp")
    for at in range(0, len(lines), 20):
        sets = ",".join('^tmp(%d)="%s"' % (i + 1, lines[i].replace('"', '""'))
                        for i in range(at, min(at + 20, len(lines))))
        assert x(env, "S " + sets) == ""
    assert x(env, f'M a=^tmp M ^$R("{name}")=a') == ""


def differential(rounds):
    """Random updates and reads: in a transaction on B and C as outside one."""
    subs = ["1", "2", '"a"']
    keys = [""] + [f"({a})" for a in subs] + \
        [f"({a},{b})" for a in subs for b in subs]

    def look(g):
        out = []
        for k in keys:
            r = g + k
            out.append(f'W $D({r}),":",$G({r},"-"),";"')
            out.append(f'W $P($Q({r}),"(",2,9),"/",$Q({r})="",";"')
            out.append(f'W $P($Q({r},-1),"(",2,9),"/",$Q({r},-1)="",";"')
            if k:
                out.append(f'W $O({r}),",",$O({r},-1),";"')
        return out

    bad = 0
    for seed in range(rounds):
        rnd = random.Random(seed)
        gs = [(B + "ref", B + "tx"), (C + "ref", C + "tx")]

        def ops(n, tag):
            ref, tx = [], []
            for i in range(n):
                k = rnd.choice(keys)
                what = rnd.choice(["S", "S", "S", "K", "KV", "KS", "Z"])
                r, t = gs[rnd.randrange(2)]
                for out, g in ((ref, r), (tx, t)):
                    if what == "S":
                        out.append(f'S {g}{k}="v{tag}{i}"')
                    elif what == "Z":
                        out.append(f"S z=$ZINCREMENT({g}{k})")
                    else:
                        out.append(f"{what} {g}{k}")
            return ref, tx

        ref0, tx0 = ops(rnd.randint(0, 10), 0)
        ref1, tx1 = ops(rnd.randint(1, 10), 1)
        body = ["T ; test", "RUN K " + ",".join(g for p in gs for g in p)]
        body += [" " + c for c in ref0 + ref1 + tx0] + [" TS"]
        body += [" " + c for c in tx1]
        body += [" D A", " D B", " TC  D B", " Q"]
        for lab, side in (("A", 0), ("B", 1)):
            cmds = look(gs[0][side]) + look(gs[1][side]) + ['W "|"']
            body += [f"{lab} {cmds[0]}"] + [" " + c for c in cmds[1:]] + [" Q"]
        routine("A", "TPD", body)
        parts = [p for p in x("A", "D RUN^TPD").split("|") if p]
        if len(parts) != 3 or len(set(parts)) != 1:
            bad += 1
            print("seed", seed, "\n".join(body[:body.index(" D A")]))
            print([p[:300] for p in parts])
            break
    check(f"{rounds} random transactions on two remote volumes", bad, 0)


def main():
    global failures
    ipc_before = ipc_ids()
    listener = socket.socket()
    listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    listener.bind(("127.0.0.1", PROXY))
    listener.listen(64)
    threading.Thread(target=proxy, args=(listener,), daemon=True).start()
    try:
        for e, n in ENV.items():
            subprocess.run([M, "-v", "DB" + e, "-b", "4", "-s", "4000", e], cwd=D,
                           stdout=subprocess.DEVNULL, check=True)
            subprocess.run([M, "-j", "20", "-g", "4", "-r", "4", "-i", str(n),
                            "-n", "3", "-u", "tcp://127.0.0.1", "-p",
                            str(PORT[e]), e], cwd=D, stdout=subprocess.DEVNULL,
                           stderr=subprocess.DEVNULL, check=True)
        time.sleep(12)                          # the (re)start phase
        for vol, name, port, db in ((2, "RB", PROXY, "DBB"),
                                    (3, "RC", PORT["C"], "DBC")):
            x("A", f'S ^$SYSTEM("VOL",{vol},"LOCAL_NAME")="{name}"')
            x("A", f'S ^$SYSTEM("VOL",{vol},"FILE")="tcp://127.0.0.1:{port}/{db}"')
        check("volumes mounted", x("A", f"K {B}x,{C}x W $D({B}x),$D({C}x)"), "00")
        x("A", 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=8')

        check("write to two systems and locally",
              x("A", f"K ^l TS  S ^l=1,{B}x=2,{C}x=3 W ^l,{B}x,{C}x TC  "
                     f"W ^l,{B}x,{C}x"), "123123")
        check("seen by the remote systems",
              x("B", "W ^x") + x("C", "W ^x"), "23")
        check("TROLLBACK sends nothing",
              x("A", f"TS  S {B}x=9 K {C}x TRO  W {B}x,{C}x"), "23")
        check("TROLLBACK n",
              x("A", f"TS  S {B}x=5 TS  S {B}x=6,{C}x=7 TRO 1 TC  W {B}x,{C}x"),
              "53")
        check("read only", x("A", f"TS  S a={B}x+{C}x TC  W a"), "8")
        differential(int(os.environ.get("ROUNDS", 100)))

        # somebody else changes what we read: restart
        x("A", f"S {B}x=1,{C}x=1 K ^l")
        p = bg("A", f"TS  S a={C}x H 4 S {B}y=a+($TR*100),^l=a TC  W a")
        time.sleep(2)
        x("C", "S ^x=5")
        check("restart after a remote change", p.communicate(timeout=60)[0].strip(), "5")
        check("  applied once", x("B", "W ^y") + "," + x("A", "W ^l"), "105,5")

        # Jobs on two systems update several systems. Data spread over systems
        # which jobs contend for needs a LOCK, else TCOMMIT can end up with
        # only some of them committed (Z104).
        x("A", f"K ^n,{B}n,{C}n,{B}k")
        x("B", "K ^m,^k")
        x("A", "K ^k")
        for vol, name, port, db in ((2, "RC", PORT["C"], "DBC"),
                                    (3, "RA", PORT["A"], "DBA")):
            x("B", f'S ^$SYSTEM("VOL",{vol},"LOCAL_NAME")="{name}"')
            x("B", f'S ^$SYSTEM("VOL",{vol},"FILE")="tcp://127.0.0.1:{port}/{db}"')
        # A remote LOCK waits only as long as the server holds the request
        # (DGP_LOCK_TIMEOUT, default 0): set it, and check $TEST
        x("C", 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
        loop = ("F i=1:1:25 L +" + C + "lk:60 W:'$T \"NOLOCK\" Q:'$T  TS  "
                "S {0}=$G({0})+1,{1}=$G({1})+1,{2}=$G({2})+1 TC  L -" + C + "lk")
        jobs = [bg("A", loop.format("^n", B + "n", C + "n")) for _ in range(3)]
        jobs += [bg("B", loop.format("^n", C + "n", "^m")) for _ in range(3)]
        errs = "".join((j.communicate(timeout=200)[0] or "").strip() for j in jobs)
        check("6 jobs on 2 systems with a LOCK: no errors", errs, "")
        n = [x("A", "W ^n"), x("B", "W ^n"), x("C", "W ^n")]
        check("  no increment lost", n, ["75", "150", "150"])

        # one system written per transaction, in both directions at once
        # Without a LOCK they conflict, and a job may run out of attempts (Z99):
        # whatever was committed must be there
        x("A", "K ^done"), x("B", "K ^done")
        loop = "F i=1:1:25 TS  S {0}=$G({0})+1 TC  S %=$ZINCREMENT(^done)"
        jobs = [bg("A", loop.format(B + "k")) for _ in range(3)]
        jobs += [bg("B", loop.format('^["MGR","RA"]k')) for _ in range(3)]
        errs = "".join((j.communicate(timeout=200)[0] or "").strip() for j in jobs)
        check("commits in opposite directions: no error but Z99",
              errs.replace("$ECODE=,Z99,Transaction restart limit exceeded", ""), "")
        check("  no committed increment lost",
              [x("B", "W ^k"), x("A", "W ^k")],
              [x("A", "W $G(^done)"), x("B", "W $G(^done)")])
        print(f"     ({errs.count('Z99')} of 6 jobs ended with Z99)", flush=True)

        # B commits first; C's data changes while B is slow
        x("A", f"S {B}x=1,{C}x=1")
        hold.update(delay=3, drop=False)
        hold["seen"].clear()
        p = bg("A", f'S $ET="W $E($EC,1,99) H" TS  S a={C}x,{B}x=2,{C}w=a TC  W "no"')
        assert hold["seen"].wait(30)
        x("C", "S ^x=7")
        out, err = p.communicate(timeout=60)
        check("partial commit is reported", "Z104" in out and "no" not in out, True)
        check("  the message names them", "system 3 failed (data changed), 1 of 2" in err, True)
        check("  B stays committed, C not",
              x("B", "W ^x") + "," + x("C", "W $D(^w)"), "2,0")

        # the reply of the commit is lost: the outcome is unknown
        hold.update(delay=0, drop=True)
        x("B", "K ^u")
        out = x("A", f'S $ET="W $E($EC,1,99) H" TS  S {B}u=$G({B}u)+1 TC  W "no"')
        hold["drop"] = False
        check("lost reply is reported", "Z105" in out and "no" not in out, True)
        time.sleep(3)
        check("  the message was not sent again", x("B", "W ^u"), "1")
    finally:
        listener.close()
        for e in ENV:
            x(e, "K ^$J", 20)
            stop_env(lambda: env_procs(D, e, M))
        remove_ipc_since(ipc_before)
    print(f"failures: {failures}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
