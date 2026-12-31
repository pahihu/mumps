#!/usr/bin/env python3
"""Client side of the DGP benchmark: direct connections against the DGP link.
Start dgp_link_bench_server.py first, then give its address here, e.g.
  tests/dgp_link_bench_client.py tcp://192.168.1.10
Latency is measured with one job, throughput with --jobs jobs. A LOCK
operation is an L + and L - pair."""
import argparse, csv, os, re, shutil, statistics, subprocess, sys, tempfile, threading, time

ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawTextHelpFormatter)
ap.add_argument('server', help='tcp://HOST, or ipc://PATH as the server printed it')
ap.add_argument('--mumps', default='./mumps')
ap.add_argument('--port', type=int, default=9600)
ap.add_argument('--daemons', type=int, default=4, help='as on the server')
ap.add_argument('--jobs', type=int, default=50)
ap.add_argument('--ops', type=int, default=2000, help='per job, in the throughput runs')
ap.add_argument('--single', type=int, default=20000, help='operations of the latency runs')
ap.add_argument('--rounds', type=int, default=3)
ap.add_argument('--window', type=int, default=2, help='messages under way, batched runs (1-16)')
ap.add_argument('--log', default='/tmp/dgplink.log', help='where to keep the log of the link')
ap.add_argument('--only', default='GET,SET,ORDER,MIX,LOCK')
ap.add_argument('--csv', default='dgp_bench.csv', help='every measurement')
a = ap.parse_args()

M = os.path.abspath(a.mumps)
D = tempfile.mkdtemp(prefix='dgpcli')
SEP = '.' if a.server.startswith('ipc:') else ':'
VAL = '"0123456789012345678901234567890123456789"'
N = a.daemons
LOOPS = {'GET': 'F I=1:1:{n} S X={r}d(I#100)',
         'SET': 'F I=1:1:{n} S {r}d(I#100)=' + VAL,
         'ORDER': 'F I=1:1:{n} S X=$O({r}d(I#100))',
         'MIX': 'F I=1:1:{n} S:I#10 X={r}d(I#100) S:I#10=0 {r}d(I#100)=' + VAL,
         'LOCK': 'F I=1:1:{n} L +{r}l($J) L -{r}l($J)'}
OPS = a.only.split(',')
# name, DGP_LINK, DGP_LINK_BATCH, daemons used by direct connections
CONFIGS = [('direct, 1 daemon', 0, 1, 1), (f'direct, {N} daemons', 0, 1, N),
           ('link, 1 daemon', 1, 1, 1), ('link, 1, batched', 1, 24, 1),
           (f'link, {N} daemons', N, 1, 1), (f'link, {N}, batched', N, 24, 1)]
if N == 1:
    CONFIGS = [CONFIGS[0], CONFIGS[2], CONFIGS[3]]

def rem(i):
    """The i-th mount of the server, each using another of its daemons."""
    return f'^["MGR","R{chr(65 + i)}"]'          # names: letters only

def popen():
    return subprocess.Popen([M, f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True, errors='replace')

def m(*lines, to=600):
    p = popen()
    out = p.communicate(''.join(x + '\n' for x in lines) + 'H\n', timeout=to)[0]
    out = out.replace('M> ', '').strip()
    if '$ECODE' in out:
        sys.exit(f'error from mumps:\n{out}')
    return out

def one(op):
    """Microseconds per operation of one job, job start not counted."""
    def run(n):
        t = time.time()
        m(LOOPS[op].format(n=n, r=rem(0)))
        return time.time() - t
    base = run(1)
    return (run(a.single) - base) / a.single * 1e6

def many(op, spread):
    """Operations per second of all jobs together, and in seconds after the
    start: when the first, the median and the last job finished its loop, when
    the last one had exited, and when the first and the last one started."""
    m('K ^ready,^done')
    gate = popen()
    gate.stdin.write('L +^gate W "held",!\n')
    gate.stdin.flush()
    while 'held' not in gate.stdout.readline():
        pass
    jobs = []
    for j in range(a.jobs):
        p, r = popen(), rem(j % spread)
        # touch the server first, so connecting is not timed
        # FOR repeats the rest of its line, so the loop has a line of its own
        p.stdin.write(f'S X={r}d(0) S ^ready($J)=1 L +^gate($J) W "go",!\n'
                      f'{LOOPS[op].format(n=a.ops, r=r)}\n'
                      'S ^done($J)=1 W "end",!\nH\n')
        p.stdin.close()
        jobs.append(p)
    count = 'S N=0,X="" F  S X=$O(^{}(X)) Q:X=""  S N=N+1'
    until = time.time() + 60
    while m(count.format('ready'), 'W N') != str(a.jobs):
        if time.time() > until:
            sys.exit('not all jobs became ready')
        time.sleep(0.5)
    time.sleep(1)
    out, ends, exits = [''] * a.jobs, [None] * a.jobs, [None] * a.jobs
    gos = [None] * a.jobs

    def watch(j, p):
        for line in p.stdout:
            out[j] += line
            if line.strip().endswith('go'):       # got its LOCK: loop starts
                gos[j] = time.time()
            if line.strip().endswith('end'):
                ends[j] = time.time()
        p.wait()
        exits[j] = time.time()

    watchers = [threading.Thread(target=watch, args=(j, p), daemon=True)
                for j, p in enumerate(jobs)]
    for w in watchers:
        w.start()
    t = time.time()
    gate.stdin.write('L\nH\n')
    gate.stdin.close()
    for w in watchers:
        w.join(timeout=600)
    elapsed = time.time() - t
    gate.wait()
    bad = [o for o in out if '$ECODE' in o]
    done = m(count.format('done'), 'W N')
    if bad or done != str(a.jobs):
        sys.exit(f'only {done} of {a.jobs} jobs finished {op}:\n{bad[:1]}')
    if None in gos or None in ends or None in exits:
        sys.exit(f'a job of {op} did not finish in time')
    loops = sorted(e - t for e in ends)
    return (a.jobs * a.ops / elapsed, loops[0], statistics.median(loops), loops[-1],
            max(exits) - t, min(gos) - t, max(gos) - t)

def linkstats():
    """Requests per message, re-sent requests and expired messages of the link
    which ran last."""
    time.sleep(1)
    got = re.findall(r'(\d+) requests in (\d+) messages, (\d+) re-sent, (\d+) expired',
                     open(f'{D}/dgplink.log').read())
    if not got:
        return 0, 0, 0
    req, msg, resent, expired = map(int, got[-1])
    return req / max(msg, 1), resent, expired

def link(n, batch):
    m('S ^$SYSTEM("DGP_LINK")=0')
    if n:
        m(f'S ^$SYSTEM("DGP_LINK")={n}', f'S ^$SYSTEM("DGP_LINK_BATCH")={batch}',
          f'S ^$SYSTEM("DGP_LINK_WINDOW")={a.window}')

started = False
try:
    subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '1000', 'C'], cwd=D, check=True,
                   stdout=subprocess.DEVNULL)
    subprocess.run([M, '-j', str(a.jobs + 20), '-g', '20', '-r', '4', '-i', '1', 'C'],
                   cwd=D, check=True, stdout=subprocess.DEVNULL)
    started = True
    time.sleep(3)
    for i in range(N):              # a volume is mounted before the next is set
        m(f'S ^$SYSTEM("VOL",{i + 2},"LOCAL_NAME")="R{chr(65 + i)}"',
          f'S ^$SYSTEM("VOL",{i + 2},"FILE")="{a.server}{SEP}{a.port + i}/DBV"')
        m(f'S X=$D({rem(i)}d)', to=90)
    m(f'F I=0:1:99 S {rem(0)}d(I)={VAL}')

    res = {}
    for r in range(a.rounds):                   # interleaved, to share any drift
        for name, n, batch, spread in CONFIGS:
            for op in OPS:
                link(n, batch)
                lat = one(op)
                link(n, batch)                  # count the throughput run alone
                thr, first, median, last, gone, go1, go2 = many(op, spread)
                size, resent, expired = 0, 0, 0
                if n:
                    link(0, batch)
                    size, resent, expired = linkstats()
                res.setdefault((op, name), []).append(
                    (lat, thr, size, first, median, last, gone, resent, expired, go1, go2))
                print(f'round {r + 1}  {op:5} {name:20} {lat:7.1f} us  {thr:9.0f} ops/s'
                      f'  start {go1:.1f}-{go2:.1f} s, loops {first:.1f}/{median:.1f}/{last:.1f} s, exit {gone:.1f} s'
                      + (f'  {resent} re-sent, {expired} expired' if resent or expired else ''),
                      flush=True)

    with open(a.csv, 'w', newline='') as f:
        w = csv.writer(f)
        w.writerow(['jobs', 'window', 'op', 'config', 'round', 'us_per_op_1job', 'ops_per_s', 'requests_per_message',
                    'first_loop_s', 'median_loop_s', 'last_loop_s', 'last_exit_s',
                    'resent', 'expired', 'first_start_s', 'last_start_s'])
        for (op, name), rows in res.items():
            for i, row in enumerate(rows):
                w.writerow([a.jobs, a.window, op, name, i + 1] + [f'{x:.2f}' for x in row])
    print(f'\n{a.server}, {a.jobs} jobs, window {a.window}, {os.cpu_count()} CPUs here; medians (min-max)')
    print(f'{"":5} {"":20} {"1 job us/op":>22} {f"{a.jobs} jobs ops/s":>26} {"req/msg":>8}')
    for op in OPS:
        for name, n, batch, spread in CONFIGS:
            lat, thr, size = list(zip(*res[op, name]))[:3]
            print(f'{op:5} {name:20} {statistics.median(lat):7.1f} ({min(lat):.1f}-{max(lat):.1f})'
                  f' {statistics.median(thr):10.0f} ({min(thr):.0f}-{max(thr):.0f})'
                  + (f' {statistics.median(size):6.1f}' if n else ''))
    print(f'every measurement: {a.csv}')
finally:
    if started:
        subprocess.run([M, f'{D}/C'], input='K ^$J\nH\n', capture_output=True, text=True, timeout=60)
        time.sleep(3)           # the link writes its last line when it ends
    if os.path.exists(f'{D}/dgplink.log'):
        try:
            shutil.copyfile(f'{D}/dgplink.log', a.log)
            print(f'log of the link: {a.log}')
        except OSError as e:
            print(f'cannot copy the log of the link: {e}')
    shutil.rmtree(D, ignore_errors=True)
