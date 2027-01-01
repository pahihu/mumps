#!/usr/bin/env python3
"""DGP link prototype tests.  Usage: tests/dgp_link.py [./mumps] [baseport]
C is system 1 and mounts S, system 2, as REM. Linux only."""
import os, re, signal, socket, subprocess, sys, tempfile, threading, time
from proc_util import env_procs, file_user, segments

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9400
D = tempfile.mkdtemp(prefix='dgplink')
REM = '^["MGR","REM"]'
failed = []

def m(env, *lines, to=30):
    try:
        p = subprocess.run([M, f'{D}/{env}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                           capture_output=True, text=True, errors='replace', timeout=to)
    except subprocess.TimeoutExpired:
        return 'TIMEOUT'
    return re.sub(r'M> ?\n?', '', p.stdout + p.stderr).strip().replace('\n', ' / ')

def job(env, *lines):
    p = subprocess.Popen([M, f'{D}/{env}'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                         stderr=subprocess.STDOUT, text=True)
    p.stdin.write(''.join(x + '\n' for x in lines) + 'H\n')
    p.stdin.close()
    p.stdin = None
    return p

def out(p, to=90):
    try:
        return p.communicate(timeout=to)[0].replace('M> ', '').strip()
    except subprocess.TimeoutExpired:
        p.kill()
        return 'TIMEOUT'

def check(name, ok, got=''):
    print(('PASS  ' if ok else 'FAIL  ') + name + ('' if ok else f'\n      got {got!r}'), flush=True)
    if not ok:
        failed.append(name)

def procs(e):
    return env_procs(D, e, M)

def linkpid():
    """The process with dgplink.log as stderr."""
    return file_user(D + '/dgplink.log')

class Proxy:
    """TCP relay which can lose or delay what passes through it."""
    def __init__(self, port, target):
        self.swallow, self.mute, self.conns, self.target = False, False, [], target
        self.delay = 0                                  # seconds, for replies
        self.srv = socket.socket()
        self.srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        self.srv.bind(('127.0.0.1', port))
        self.srv.listen(64)
        threading.Thread(target=self.accept, daemon=True).start()

    def accept(self):
        while True:
            c, _ = self.srv.accept()
            try:
                s = socket.create_connection(('127.0.0.1', self.target))
            except OSError:                             # server is down
                c.close()
                continue
            self.conns += [c, s]
            for a, b, up in ((c, s, True), (s, c, False)):
                threading.Thread(target=self.pump, args=(a, b, up), daemon=True).start()

    def pump(self, a, b, up):
        try:
            while True:
                d = a.recv(65536)
                if not d:
                    break
                if not up and self.delay:
                    time.sleep(self.delay)
                if not (self.swallow if up else self.mute):
                    b.sendall(d)
        except OSError:
            pass
        for x in (a, b):
            try:
                x.shutdown(socket.SHUT_RDWR)
            except OSError:
                pass

def start(e, sysid, port, jobs='70'):
    subprocess.run([M, '-j', jobs, '-g', '20', '-r', '4', '-i', str(sysid), '-n', '4',
                    '-u', 'tcp://127.0.0.1', '-p', str(port), e], cwd=D,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

def mount():
    m('C', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{BASE + 100}/DBV"')

try:
    before = segments()
    for e, sysid, port in (('C', 1, BASE), ('S', 2, BASE + 100)):
        subprocess.run([M, '-v', 'DBV', '-b', '64', '-s', '1000', e], cwd=D, stdout=subprocess.DEVNULL)
        start(e, sysid, port)
    time.sleep(8)
    mount()

    r = m('C', 'W ^$SYSTEM("DGP_RECV_TIMEOUT")," ",^$SYSTEM("DGP_LINK")," ",'
               '^$SYSTEM("DGP_LINK_BATCH")," ",^$SYSTEM("DGP_LINK_WINDOW")')
    check('the mount starts the link: 1 daemon, batch 24, window 2',
          r == '60 1 24 2' and linkpid(), r)
    r = m('C', 'S ^$SYSTEM("DGP_LINK")=4 W ^$SYSTEM("DGP_LINK")')
    check('link starts', r == '4' and linkpid(), r)

    r = m('C', f'S {REM}a="x",{REM}a(1)="" W {REM}a,"|",{REM}a(1),"|",$G({REM}no,"none")')
    check('SET and GET over the link', r == 'x||none', r)
    r = m('C', f'W {REM}nosuch')
    check('undefined global is reported', 'M7' in r or 'undefined' in r.lower(), r)
    r = m('C', f'S X="" F I=1:1:2000 S X=X_"abcde" Q:$L(X)>2999',
          f'S {REM}big=X W {REM}big=X," ",$L({REM}big)')
    check('a 3000 byte value', r == '1 3000', r)

    # the requests really take the link: with the link stopped, they stall
    os.kill(linkpid(), signal.SIGSTOP)
    w = job('C', f'W "v:",{REM}a')
    time.sleep(2)
    check('GET waits for a stopped link', w.poll() is None)
    os.kill(linkpid(), signal.SIGCONT)
    r = out(w)
    check('  and completes when it continues', r == 'v:x', r)

    loop = (f'S E=0 F I=1:1:300 S {REM}t(J,I)=J*1000+I S:{REM}t(J,I)\'=(J*1000+I) E=E+1')
    ws = [job('C', f'S J={j}', loop, 'W "err:",E') for j in range(20)]
    res = [out(w) for w in ws]
    check('20 jobs, 300 SET+GET each', res == ['err:0'] * 20, res)

    # every operation: the same answers with the link as without
    ops = [f'K {REM}g S {REM}g(1)="a",{REM}g(2,1)="b",{REM}g(3)="c"',
           f'W $O({REM}g("")),$O({REM}g(1)),$O({REM}g(""),-1),$O({REM}g(3))="",!',
           f'W $O({REM}g(1),1,V)," ",$G(V,"-"),!',
           f'S X=$Q({REM}g) W X,!  W $Q(@X),!',
           f'W $D({REM}g),$D({REM}g(1)),$D({REM}g(2)),$D({REM}g(9)),!',
           f'K {REM}g(1) W $D({REM}g(1)),$O({REM}g("")),!',
           f'W $ZINCREMENT({REM}g("n"),5),",",$ZINCREMENT({REM}g("n")),!',
           f'L {REM}lk W $T L +{REM}lk2:1 W $T L -{REM}lk2 L  W "u",!']
    linked = m('C', *ops)
    m('C', 'S ^$SYSTEM("DGP_LINK")=0')
    direct = m('C', *ops)
    m('C', 'S ^$SYSTEM("DGP_LINK")=4')
    check('all operations: link and direct agree', linked == direct and '11' in linked,
          (linked, direct))

    for name, op in (('$ORDER', f'W $O({REM}g(""))'), ('LOCK', f'L +{REM}st:1 W $T'),
                     ('KILL', f'K {REM}st W 1')):
        os.kill(linkpid(), signal.SIGSTOP)
        w = job('C', op)
        time.sleep(1.5)
        check(f'{name} goes over the link', w.poll() is None)
        os.kill(linkpid(), signal.SIGCONT)
        out(w)

    holder = job('S', 'L +^held H 8')
    time.sleep(1)
    t = time.time()
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
    m('C', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
    w = job('C', f'L +{REM}held:20 W $T')
    time.sleep(1)
    r = m('C', f'W {REM}a')
    check('a waiting LOCK does not delay others', r == 'x', r)
    out(holder)
    r = out(w)
    check('  and is granted when free', r == '1', r)

    w = job('C', f'W {REM}a H 5 W {REM}a')
    time.sleep(2)
    m('C', 'S ^$SYSTEM("DGP_LINK")=0')
    r = out(w)
    check('stopping the link: a running job goes direct', r == 'xx', r)
    time.sleep(1)
    check('  link process has ended', linkpid() is None)

    r = m('C', f'W {REM}a')
    check('a stopped link stays stopped', r == 'x' and linkpid() is None, r)

    m('C', 'S ^$SYSTEM("DGP_LINK")=4')
    dead = linkpid()
    os.kill(dead, signal.SIGKILL)
    time.sleep(1)
    r = m('C', f'W {REM}a')
    check('dead link: the request is answered', r == 'x', r)
    time.sleep(1)
    r = m('C', f'W {REM}a," ",^$SYSTEM("DGP_LINK")')
    check('  and a new link runs, with the same 4 daemons',
          r == 'x 4' and linkpid() not in (None, dead), r)

    m('C', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=3')
    daemons = [p for p, _ in procs('S')]
    for p in daemons:
        os.kill(p, signal.SIGSTOP)
    t = time.time()
    r = m('C', f'W {REM}a')
    t = time.time() - t
    # twice the timeout: for the GET, and for the unlock when the job ends
    check('hung server: GET fails after the receive timeout', 'Z96' in r and 2 < t < 12, (r, t))
    for p in daemons:
        os.kill(p, signal.SIGCONT)
    time.sleep(1)
    r = m('C', f'W {REM}a')
    check('  and works afterwards', r == 'x', r)

    # batches: many jobs, all kinds of batched requests, then maximum values
    def linklog():
        m('C', 'S ^$SYSTEM("DGP_LINK")=0')
        time.sleep(1)
        got = re.findall(r'(\d+) requests in (\d+) messages', open(f'{D}/dgplink.log').read())
        return tuple(map(int, got[-1])) if got else (0, 0)

    loop = (f'S E=0 K {REM}b(J) F I=1:1:200 S {REM}b(J,I)=J*1000+I '
            f'S:{REM}b(J,I)\'=(J*1000+I) E=E+1 S:$D({REM}b(J,I))\'=1 E=E+1 '
            f'S:$O({REM}b(J,I),-1)\'=$S(I>1:I-1,1:"") E=E+1 '
            f'S:$ZINCREMENT({REM}b(J,"n"))\'=I E=E+1')
    for size in (24, 1):
        m('C', 'S ^$SYSTEM("DGP_LINK")=0')
        m('C', 'S ^$SYSTEM("DGP_LINK")=2', f'S ^$SYSTEM("DGP_LINK_BATCH")={size}')
        ws = [job('C', f'S J={j}', loop, 'W "err:",E') for j in range(30)]
        res = [out(w) for w in ws]
        check(f'batch size {size}: 30 jobs, all kinds', res == ['err:0'] * 30, res)
        nreq, nmsg = linklog()
        # how many share a message depends on the speed of the machine, so
        # batching itself is checked behind a slow proxy below
        ok = nreq >= 30000 and (nmsg <= nreq if size > 1 else nmsg == nreq)
        check(f'  {nreq} requests in {nmsg} messages', ok, (nreq, nmsg))

    # LOCKs in batches: many jobs contend, so some are parked
    m('C', 'S ^$SYSTEM("DGP_LINK")=0')
    m('C', 'S ^$SYSTEM("DGP_LINK")=1', 'S ^$SYSTEM("DGP_LINK_BATCH")=24',
      'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=30')
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=30', 'K ^n')
    loop = (f'S E=0 F I=1:1:40 L +{REM}mx:30 S:\'$T E=E+1 '
            f'S X=$G({REM}n),{REM}n=X+1 L -{REM}mx '
            f'L +{REM}own(J):5 S:\'$T E=E+1 L -{REM}own(J)')
    ws = [job('C', f'S J={j}', loop, 'W "err:",E') for j in range(20)]
    res = [out(w) for w in ws]
    r = m('S', 'W ^n')
    check('20 jobs take turns by LOCK: nothing lost', res == ['err:0'] * 20 and r == '800',
          (res, r))
    linklog()

    # jobs which do not contend show the batching of LOCKs
    m('C', 'S ^$SYSTEM("DGP_LINK")=1')
    loop = f'S E=0 F I=1:1:200 L +{REM}own(J):5 S:\'$T E=E+1 L -{REM}own(J)'
    ws = [job('C', f'S J={j}', loop, 'W "err:",E') for j in range(30)]
    res = [out(w) for w in ws]
    check('30 jobs, own LOCKs', res == ['err:0'] * 30, res)
    nreq, nmsg = linklog()
    check(f'  {nreq} requests in {nmsg} messages', 12000 <= nreq and nmsg <= nreq, (nreq, nmsg))

    m('C', 'S ^$SYSTEM("DGP_LINK")=1', 'S ^$SYSTEM("DGP_LINK_BATCH")=24')
    big = (f'S X="" F I=1:1:3000 S X=X_"0123456789"',
           f'S E=0 F I=1:1:20 S {REM}big(J)=X_J S:{REM}big(J)\'=(X_J) E=E+1')
    ws = [job('C', f'S J={j}', *big, 'W "err:",E') for j in range(10, 50)]
    res = [out(w) for w in ws]
    check('40 jobs with 30K values (messages near the limit)', res == ['err:0'] * 40, res)
    r = m('C', 'W ^$SYSTEM("DGP_LINK_BATCH")', 'S ^$SYSTEM("DGP_LINK_BATCH")=25')
    check('batch size is limited', r.startswith('24') and 'M28' in r, r)
    r = m('C', 'W ^$SYSTEM("DGP_LINK_WINDOW")', 'S ^$SYSTEM("DGP_LINK_WINDOW")=17')
    check('window defaults to 2 and is limited', r.startswith('2') and 'M28' in r, r)
    for window in (1, 16):
        m('C', f'S ^$SYSTEM("DGP_LINK_WINDOW")={window}')
        ws = [job('C', f'S J={j}', loop, 'W "err:",E') for j in range(30)]
        res = [out(w) for w in ws]
        check(f'window {window}: 30 jobs', res == ['err:0'] * 30, res)
    m('C', 'S ^$SYSTEM("DGP_LINK_WINDOW")=2')
    m('C', 'S ^$SYSTEM("DGP_LINK")=4')

    # requests lost on the way are sent again
    proxy = Proxy(BASE + 150, BASE + 100)
    m('C', f'S ^$SYSTEM("VOL",3,"LOCAL_NAME")="VIA"',
      f'S ^$SYSTEM("VOL",3,"FILE")="tcp://127.0.0.1:{BASE + 150}/DBV"')
    # slow replies make requests queue on any machine: then they must share
    via = '^["MGR","VIA"]'
    proxy.delay = 0.01
    for name, loop in (('SETs and GETs', f'F I=1:1:20 S {via}s(J,I)=I S:{via}s(J,I)\'=I E=E+1'),
                       ('LOCKs', f'F I=1:1:20 L +{via}own(J):30 S:\'$T E=E+1 L -{via}own(J)')):
        m('C', 'S ^$SYSTEM("DGP_LINK")=0')
        m('C', 'S ^$SYSTEM("DGP_LINK")=1')
        ws = [job('C', f'S J={j},E=0', loop, 'W "err:",E') for j in range(30)]
        res = [out(w) for w in ws]
        check(f'slow server, {name}: 30 jobs', res == ['err:0'] * 30, res)
        nreq, nmsg = linklog()
        check(f'  {name} were batched: {nreq} requests in {nmsg} messages',
              nreq >= 1200 and nmsg < nreq // 2, (nreq, nmsg))
    proxy.delay = 0

    m('C', 'S ^$SYSTEM("DGP_LINK")=1', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=30')
    r = m('C', f'W {via}a')
    check('through the proxy', r == 'x', r)
    for name, op, want in (('GET', f'W {via}a', 'x'), ('SET', f'S {via}r=7 W {via}r', '7')):
        proxy.swallow = True
        t = time.time()
        w = job('C', op)
        time.sleep(1)
        proxy.swallow = False
        r = out(w)
        t = time.time() - t
        check(f'a lost {name} is sent again', r == want and 3 < t < 15, (r, t))
    m('C', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=12')       # re-sent after 2s

    def lost_reply(*lines, between=None, restart=False):
        # the server applies the request, but its reply does not arrive
        proxy.mute = True
        w = job('C', *lines)
        time.sleep(1)
        if between:
            between()
        if restart:
            m('S', 'K ^$J')
            time.sleep(3)
            start('S', 2, BASE + 100)
            time.sleep(1)
        proxy.mute = False
        return out(w)

    r = lost_reply(f'W "v:",$ZINCREMENT({via}z)')
    got = m('C', f'W {via}z')
    check('lost reply: $ZINCREMENT is applied once', (r, got) == ('v:1', '1'), (r, got))
    r = lost_reply(f'L +{via}once:1 W "t:",$T L -{via}once H 6')
    check('lost reply: L + is granted', r == 't:1', r)
    m('C', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=12')
    holder = job('C', f'L +{via}two W "" L -{via}two H 8')
    time.sleep(1)
    r = m('S', 'L +^two:0 W $T L -^two')
    check('  and one L - releases it', r == '1', r)
    out(holder)
    r = lost_reply(f'S {via}s="old" W "ok"',
                   between=lambda: m('S', 'S ^s="new"'))
    got = m('S', 'W ^s')
    check('lost reply: a SET does not undo a later one', (r, got) == ('ok', 'new'), (r, got))
    r = lost_reply(f'W $ZINCREMENT({via}rs)', restart=True)
    got = m('S', 'W ^rs')
    check('server restarted before the reply: error, applied once',
          'Z96' in r and got == '1', (r, got))
    time.sleep(8)

    m('C', 'S ^$SYSTEM("DGP_LINK")=4', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=3')

    m('S', 'K ^$J')
    time.sleep(3)
    w = job('C', f'W "v:",{REM}a')
    time.sleep(1)
    start('S', 2, BASE + 100)
    r = out(w)
    check('GET issued while the server is down', r.startswith('v:x') or 'Z96' in r, r)
    time.sleep(8)
    r = m('C', f'W {REM}a')
    check('  server restarted: GET works', r == 'x', r)
finally:
    for e in 'CS':
        m(e, 'K ^$J')
    for _ in range(20):
        time.sleep(1)
        if not (procs('C') or procs('S') or linkpid() or segments() != before):
            break
    check('shutdown: no process left', not procs('C') and not procs('S') and linkpid() is None)
    check('  and no shared memory', segments() == before, (before, segments()))
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
