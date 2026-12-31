#!/usr/bin/env python3
"""Nested TSTART, TCOMMIT and TROLLBACK n against a model.

Random routines set and kill locals and globals on several transaction
levels, with NEW, by-reference arguments and a TRESTART. Everything visible is
written at random points and compared with a simple model: TSTART takes a
copy of all values, TROLLBACK puts the copy back into the variables which
still exist (a NEW is not undone).
"""
import os
import random
import subprocess
import sys
import tempfile
import time
from pathlib import Path

BIN = Path(os.environ.get("MUMPS_BIN", "./mumps")).resolve()
sys.path.insert(0, str(Path(__file__).resolve().parent))
from proc_util import env_procs, ipc_ids, remove_ipc_since, stop_env  # noqa: E402

NAMES = ["a", "b", "c"]
SUBS = [(), (1,), (2,), (1, 1), (1, 2)]


def ref(name, sub):
    return name + ("(%s)" % ",".join(map(str, sub)) if sub else "")


class Gen:
    """Makes a program: a list of blocks, block 0 is the main one."""

    def __init__(self, rnd):
        self.rnd = rnd
        self.blocks = []
        self.n = 0

    def data_op(self, names):
        r = self.rnd
        name = r.choice(names + ["^g"])
        sub = r.choice(SUBS)
        kind = r.choice(["S", "S", "S", "K", "KV", "KS"])
        self.n += 1
        return (kind, name, sub, "v%d" % self.n)

    def block(self, depth, formal=None):
        r = self.rnd
        idx = len(self.blocks)
        ops = []
        self.blocks.append((formal, ops))
        names = NAMES + ([formal] if formal else [])
        if depth and r.random() < .5:
            ops.append(("NEW", r.choice(NAMES)))
        for _ in range(r.randint(2, 14 if not depth else 7)):
            x = r.random()
            if x < .50:
                ops.append(self.data_op(names))
            elif x < .62:
                ops.append(("TS",))
            elif x < .68:
                ops.append(("TC",))
            elif x < .76:
                ops.append(("TRO", r.randint(-3, 3)))
            elif x < .86 and depth < 2:
                if r.random() < .5:
                    ops.append(("DO", self.block(depth + 1), None))
                else:
                    arg = r.choice(NAMES)
                    ops.append(("DO", self.block(depth + 1, "p%d" % (depth + 1)), arg))
            elif x < .89:
                ops.append(("TRE",))
            else:
                ops.append(("LOOK",))
        return idx


class Binding:
    def __init__(self):
        self.val = {}


class Restart(Exception):
    pass


class Model:
    def __init__(self, blocks):
        self.blocks = blocks
        self.g = Binding()
        self.env = [{n: Binding() for n in NAMES}]
        self.saves = []
        self.restarts = 0
        self.out = []

    def live(self):
        seen = {id(self.g): self.g}
        for scope in self.env:
            for b in scope.values():
                seen[id(b)] = b
        return seen

    def save(self):
        self.saves.append({k: (b, dict(b.val)) for k, b in self.live().items()})

    def restore(self, level):
        alive = self.live()
        for k, (b, val) in self.saves[level].items():
            if k in alive:
                b.val = dict(val)
        del self.saves[level:]

    def look(self):
        s = ["%d" % len(self.saves)]
        for name in NAMES + ["^g"]:
            v = self.g.val if name == "^g" else self.env[-1][name].val
            for sub in SUBS:
                below = any(len(k) > len(sub) and k[:len(sub)] == sub for k in v)
                s.append("%d%s" % ((10 if below else 0) + (sub in v), v.get(sub, "")))
        self.out.append(",".join(s) + ";")

    def run(self, idx, formal_binding=None):
        formal, ops = self.blocks[idx]
        scope = dict(self.env[-1])
        if formal:
            scope[formal] = formal_binding
        self.env.append(scope)
        try:
            for op in ops:
                self.step(op)
        finally:
            self.env.pop()

    def step(self, op):
        kind = op[0]
        level = len(self.saves)
        if kind == "NEW":
            self.env[-1][op[1]] = Binding()
        elif kind == "TS":
            self.save()
        elif kind == "TC":
            if level > 1:
                self.saves.pop()
        elif kind == "TRO":
            to = op[1] if op[1] >= 0 else level + op[1]
            if 0 < to < level:                  # the outer one stays
                self.restore(to)
        elif kind == "DO":
            _, idx, arg = op
            self.run(idx, self.env[-1][arg] if arg else None)
        elif kind == "TRE":
            if not self.restarts:
                raise Restart()
        elif kind == "LOOK":
            self.look()
        else:
            _, name, sub, value = op
            v = self.g.val if name == "^g" else self.env[-1][name].val
            if kind == "S":
                v[sub] = value
                return
            for k in list(v):
                if k[:len(sub)] != sub:
                    continue
                if (k == sub and kind != "KS") or (k != sub and kind != "KV"):
                    del v[k]

    def program(self, init, final):
        for op in init:
            self.step(op)
        while True:
            self.save()                         # the outermost TSTART
            try:
                for op in self.blocks[0][1]:
                    self.step(op)
                break
            except Restart:
                del self.env[1:]
                self.restore(0)
                self.restarts = 1
        self.look()
        if final == "TRO":
            self.restore(0)
        else:
            self.saves = []
        self.look()
        return "".join(self.out)


def m_lines(blocks, init, final):
    def cmd(op, level_check=True):
        kind = op[0]
        if kind == "NEW":
            return "N " + op[1]
        if kind == "TS":
            return "TS"
        if kind == "TC":
            return "I $TL>1 TC"
        if kind == "TRO":
            n = op[1]
            if n > 0:
                return "I $TL>%d TRO %d" % (n, n)
            if n < 0:
                return "I $TL>%d TRO %d" % (-n, n)
            return "S z=0"                      # TRO 0 ends the transaction
        if kind == "DO":
            _, idx, arg = op
            return "D L%d(%s)" % (idx, "." + arg if arg else "")
        if kind == "TRE":
            return "I '$TR TRE"
        if kind == "LOOK":
            return "D LOOK"
        k, name, sub, value = op
        return "%s %s" % (k, ref(name, sub)) + ('="%s"' % value if k == "S" else "")

    lines = ["T ; test", "RUN K ^g"]
    lines += [" " + cmd(op) for op in init]
    lines += [" TS"] + [" " + cmd(op) for op in blocks[0][1]]
    lines += [" D LOOK", " TRO" if final == "TRO" else ' X "F  Q:$TL<2  TC" TC',
              " D LOOK", " Q"]
    for i, (formal, ops) in enumerate(blocks[1:], 1):
        lines.append("L%d(%s) ;" % (i, formal or ""))
        lines += [" " + cmd(op) for op in ops]
        lines.append(" Q")
    look = ["LOOK W $TL"]
    for name in NAMES + ["^g"]:
        look += [' W ",",$D(%s),$G(%s)' % (ref(name, s), ref(name, s)) for s in SUBS]
    return lines + look + [' W ";"', " Q"]


def main():
    ipc_before = ipc_ids()
    failures = done = 0
    with tempfile.TemporaryDirectory(prefix="mumps-tps-") as tmp:
        db = Path(tmp) / "db"
        started = False

        def x(cmd):
            p = subprocess.run([str(BIN), "-x", cmd, str(db)], capture_output=True,
                               text=True, timeout=120)
            return p.stdout.replace("\r", "").replace("\n", "")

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
            first = int(os.environ.get("SEED", 0))
            for seed in range(first, first + int(os.environ.get("ROUNDS", 300))):
                rnd = random.Random(seed)
                gen = Gen(rnd)
                gen.block(0)
                init = [gen.data_op(NAMES) for _ in range(rnd.randint(0, 8))]
                final = rnd.choice(["TC", "TRO"])
                want = Model(gen.blocks).program(init, final)
                lines = m_lines(gen.blocks, init, final)
                src = ",".join('a(%d)="%s"' % (i, s.replace('"', '""'))
                               for i, s in enumerate(lines, 1))
                r = x('K ^$R("TPS")')
                for part in range(0, len(lines), 20):
                    chunk = ",".join('a(%d)="%s"' % (i + 1, lines[i].replace('"', '""'))
                                     for i in range(part, min(part + 20, len(lines))))
                    r = x('S %s M ^tps=a' % chunk if part else
                          'K ^tps S %s M ^tps=a' % chunk)
                    assert r == "", r
                r = x('M a=^tps M ^$R("TPS")=a')
                assert r == "", r
                got = x('D RUN^TPS')
                done += 1
                if got != want:
                    failures += 1
                    print("FAIL seed", seed)
                    print("\n".join(lines[:lines.index("LOOK W $TL")]))
                    w, g = want.split(";"), got.split(";")
                    for i in range(max(len(w), len(g))):
                        a, b = w[i:i + 1], g[i:i + 1]
                        if a != b:
                            print("look", i, "\n want", a, "\n got ", b)
                            break
                    break
            print(f"{done} random programs, {failures} failures")
        finally:
            if started:
                x('K ^$J')
            stop_env(lambda: env_procs(os.getcwd(), str(db), BIN))
            remove_ipc_since(ipc_before)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
