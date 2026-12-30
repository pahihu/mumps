#!/usr/bin/env python3
"""Direct DGP against the link prototype.  Usage: tests/dgp_link_bench.py [./mumps] [baseport]
Latency: one job. Throughput: 50 jobs. Both environments are on this host."""
import os, statistics, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9600
D = tempfile.mkdtemp(prefix='dgpbench')
REM = '^["MGR","REM"]'
N1, NJ, NOPS, ROUNDS = 20000, 50, 2000, 5

def m(env, *lines, to=250):
    p = subprocess.run([M, f'{D}/{env}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                       capture_output=True, text=True, timeout=to)
    return p.stdout.replace('M> ', '').strip()

LOOP = {'GET': f'F I=1:1:{{n}} S X={REM}d(I#100)',
        'SET': f'F I=1:1:{{n}} S {REM}d(I#100)="0123456789012345678901234567890123456789"'}

def one(op):
    """Seconds for N1 operations of one job, job start not counted."""
    t = time.time(); m('C', LOOP[op].format(n=1)); base = time.time() - t
    t = time.time(); m('C', LOOP[op].format(n=N1)); return time.time() - t - base

def many(op):
    """Seconds from release until NJ jobs have done NOPS operations each."""
    gate = subprocess.Popen([M, f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
    gate.stdin.write('L +^gate W "held",! R x\n'); gate.stdin.flush()
    while 'held' not in gate.stdout.readline():
        pass
    jobs = []
    for _ in range(NJ):
        p = subprocess.Popen([M, f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
        # touch the server first, so connecting is not timed
        p.stdin.write(f'S X={REM}d(0) L +^gate($J) {LOOP[op].format(n=NOPS)}\nH\n'); p.stdin.close()
        jobs.append(p)
    time.sleep(3)
    t = time.time()
    gate.stdin.write('\nL\nH\n'); gate.stdin.close()
    for p in jobs:
        p.stdout.read(); p.wait(timeout=250)
    t = time.time() - t
    gate.wait()
    return t

try:
    for e, sysid, port in (('C', 1, BASE), ('S', 2, BASE + 100)):
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        subprocess.run([M, '-j', '70', '-g', '20', '-r', '4', '-i', str(sysid), '-n', '4',
                        '-u', 'tcp://127.0.0.1', '-p', str(port), e], cwd=D,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    time.sleep(8)
    m('C', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{BASE + 100}/DBV"')
    m('C', f'F I=0:1:99 S {REM}d(I)="0123456789012345678901234567890123456789"')
    res = {}
    for r in range(ROUNDS):                     # interleaved, to share any drift
        for w in (0, 1, 4):
            m('C', f'S ^$SYSTEM("DGP_LINK")={w}')
            for op in LOOP:
                res.setdefault((op, w), []).append((one(op) / N1 * 1e6, NJ * NOPS / many(op)))
        print(f'round {r + 1} done', flush=True)
    print(f'\n{"":4} {"path":16} {"1 job us/op":>20} {"50 jobs ops/s":>24}')
    for op in LOOP:
        for w, name in ((0, 'direct'), (1, 'link, 1 worker'), (4, 'link, 4 workers')):
            lat, thr = zip(*res[op, w])
            print(f'{op:4} {name:16} {statistics.median(lat):6.1f} ({min(lat):.1f}-{max(lat):.1f}) '
                  f'{statistics.median(thr):9.0f} ({min(thr):.0f}-{max(thr):.0f})')
finally:
    for e in 'CS':
        m(e, 'K ^$J')
