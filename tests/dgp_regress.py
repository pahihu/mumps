#!/usr/bin/env python3
"""DGP/replication regression tests.  Usage: tests/dgp_regress.py [./mumps] [baseport]
Starts throwaway environments on 127.0.0.1 in a temp dir. Takes a few minutes; Linux only (/proc)."""
import glob, os, re, signal, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9100
D = tempfile.mkdtemp(prefix='dgp')
ENV = {'P': 1, 'R': 2, 'S': 3, 'C': 4}                      # primary, replica, mount server, cascaded replica
PORT = {'P': BASE, 'R': BASE + 20, 'S': BASE + 40, 'C': BASE + 60}
failed = []

def m(env, *lines, to=30):
    """Run M commands in one job, return their output."""
    try:
        p = subprocess.run([M, f'{D}/{env}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                           capture_output=True, text=True, errors='replace', timeout=to)
    except subprocess.TimeoutExpired:
        return 'TIMEOUT'
    out = re.sub(r'M> ?\n?', '', p.stdout).strip().replace('\n', ' / ')
    return out + (f' [rc={p.returncode}]' if p.returncode else '')

def check(name, got, want):
    ok = got == want
    print(f"{'PASS' if ok else 'FAIL'}  {name}" + ('' if ok else f'\n      want {want!r}\n      got  {got!r}'), flush=True)
    if not ok:
        failed.append(name)

def start(e):
    subprocess.run([M, '-j', '20', '-g', '20', '-r', '4', '-i', str(ENV[e]), '-n', '3',
                    '-u', 'tcp://127.0.0.1', '-p', str(PORT[e]), e], cwd=D,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

def journal(e):
    m(e, f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/{e}.jrn"',
         'S ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=1', 'S ^$G("$GLOBAL","JOURNAL")=1')

def job(env, line):
    """Start a job in the background."""
    p = subprocess.Popen([M, f'{D}/{env}'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                         stderr=subprocess.DEVNULL, text=True)
    p.stdin.write(line + '\nH\n')
    p.stdin.close()
    p.stdin = None
    return p

def signal_env(e, sig):
    """Signal all processes of an environment."""
    for f in glob.glob('/proc/[0-9]*'):
        try:
            argv = open(f + '/cmdline', 'rb').read().split(b'\0')
            if os.readlink(f + '/cwd') == os.path.realpath(D) and argv[-2] == e.encode():
                os.kill(int(f[6:]), sig)
        except (OSError, IndexError):
            pass

def q(s):                                   # quote for an M string literal
    return '"' + s.replace('"', '""') + '"'

try:
    for e in ENV:
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        start(e)
    # mount straight away, while the server is still in its (RE)START phase
    time.sleep(1)
    r = m('P', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
               f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{PORT["S"]}/DBV"')
    check('mount during server restart phase (no crash)', str('rc=' not in r), 'True')
    check('mounted volume is readable', m('P', 'W $D(^["MGR","REM"]x)'), '0')
    time.sleep(10)
    for e in ('P', 'R', 'C'):
        journal(e)
    check('default replica client timeout', m('P', 'W $G(^$S("DGP_REPCLIENT_TIMEOUT"))'), '10')

    # a remote LOCK which has to wait must not hold up the network daemon
    R = '^["MGR","REM"]'
    def out(p):
        return p.communicate(timeout=40)[0].replace('M> ', '').strip()
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
    holder = job('S', 'L +^x H 6')
    time.sleep(1)
    waiters = [job('P', f'L +{R}x:30 W $T') for _ in range(2)]
    time.sleep(1)
    check('read while a remote LOCK waits', m('P', f'W $D({R}y)', to=3), '0')
    check('other remote LOCK while one waits', m('P', f'L +{R}z:5 W $T', to=3), '1')
    check('  still waiting', str(waiters[0].poll() is None), 'True')
    check('  granted when released', ''.join(out(p) for p in waiters), '11')
    holder.communicate(timeout=30)

    # a waiter which is killed must not get the lock afterwards
    holder = job('S', 'L +^x H 6')
    time.sleep(1)
    victim = job('P', f'L +{R}x:30 H 60')
    time.sleep(1)
    victim.kill()
    victim.wait()
    holder.communicate(timeout=30)
    time.sleep(2)
    m('P', 'W 1')                            # a new job cleans up after the dead
    check('killed waiter leaves no lock behind', m('S', 'L +^x:0 W $T'), '1')

    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=2')
    holder = job('S', 'L +^x H 8')
    time.sleep(1)
    t0 = time.time()
    check('remote LOCK gives up after DGP_LOCK_TIMEOUT', m('P', f'L +{R}x:30 W $T'), '0')
    check('  after waiting for it', str(1 < time.time() - t0 < 6), 'True')
    holder.communicate(timeout=30)

    holder = job('P', f'L +({R}a,{R}b,{R}c):5 W $T H 4')
    time.sleep(2)
    check('three remote LOCKs at once', ''.join(m('S', f'L +^{n}:0 W $T') for n in 'abcd'), '0001')
    holder.communicate(timeout=30)
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=0')

    # JOB and $&%FORK after the parent has connected to a remote volume
    m('S', 'S ^fk="val"')
    m('P', 'K A S A(1)="T S ^R=$G(^[""MGR"",""REM""]fk)_""-job"" Q",'
           'A(2)="F S X=$&%FORK("""") I X<0 S ^R=$G(^[""MGR"",""REM""]fk)_""-fork"" H",'
           'A(3)=" Q" M ^$R("FK")=A')
    for how, cmd in (('JOB', 'J T^FK'), ('$&%FORK', 'D F^FK')):
        check(f'remote volume in a child after {how}, and in the parent',
              m('P', f'K ^R S X=$G({R}fk) {cmd} H 5 W $G(^R),"/",$G({R}fk)', to=30),
              'val-' + ('job' if how == 'JOB' else 'fork') + '/val')

    def systt(n, entry):
        m('P', f'S ^$SYSTEM("TRANTAB",{n})={q(entry)}')
    systt(1, '^["MGR"]TA=^TQ')
    systt(3, '^["MGR"]TB=^TS')
    systt(5, '^["MGR"]TC=^TT')
    m('P', 'S ^$SYSTEM("TRANVAR")=1')
    systt(5, '')
    m('P', 'S ^TQ=1,^TS=1')
    check('deleting a TRANTAB entry keeps the others', m('P', 'W $D(^TA),$D(^TB)'), '11')
    for n in (1, 3):
        systt(n, '')
    m('P', 'S ^$SYSTEM("TRANVAR")=0')

    check('$O(,-1,var) node with descendants',
          m('P', 'S ^o(1)="a",^o(2)="b",^o(2,1)="c" S s=$O(^o(""),-1,v) W s,"=",$G(v)'), '2=b')
    check('$O(,-1,var) node without data',
          m('P', 'S ^n(2,1)="c" S s=$O(^n(""),-1,v) W s,"=",$D(v)'), '2=0')

    m('P', 'S ^$S("REPLICA",1,"CASCADED")=1',
           f'S ^$S("REPLICA",1,"CONNECTION")="tcp://127.0.0.1:{PORT["R"]}"',
           'S ^$S("REPLICA",1,"ENABLED")=1')
    m('P', 'S ^NEW(1)="first"')
    time.sleep(1)
    check('first SET of a global is replicated', m('R', 'W $G(^NEW(1))'), 'first')
    check('first SET of a global is journaled', str(b'first' in open(f'{D}/P.jrn', 'rb').read()), 'True')

    # the same with replica connections
    m('P', 'K A S A(1)="T S ^FKR(1)=""child"" Q" M ^$R("FKREP")=A')
    check('replicated SET before and after JOB',
          m('P', 'S ^FKR(0)="parent" J T^FKREP H 5 S ^FKR(2)="after" W "ok"', to=30), 'ok')
    time.sleep(1)
    check('  all three reach the replica',
          m('R', 'W $G(^FKR(0)),"/",$G(^FKR(1)),"/",$G(^FKR(2))'), 'parent/child/after')

    # a slow (stopped) replica must not block readers or unreplicated writes
    m('P', 'S ^$G("$GLOBAL","JOURNAL")=0', 'S ^NJ(0)=0', 'S ^$G("$GLOBAL","JOURNAL")=1')
    signal_env('R', signal.SIGSTOP)
    blocked = job('P', 'S ^SLOW(1)=1 W "ok"')
    time.sleep(2)
    check('writer waits for a slow replica', str(blocked.poll() is None), 'True')
    check('read while replication waits', m('P', 'W $G(^NEW(1))', to=4), 'first')
    check('unreplicated write while replication waits', m('P', 'S ^NJ(1)=1 W "ok"', to=4), 'ok')
    signal_env('R', signal.SIGCONT)
    check('waiting writer completes', str('ok' in blocked.communicate(timeout=30)[0]), 'True')

    # a job killed while holding the replication lock must not leave it locked
    signal_env('R', signal.SIGSTOP)
    victim = job('P', 'S ^SLOW(2)=2')
    time.sleep(2)
    victim.kill()
    victim.wait()
    signal_env('R', signal.SIGCONT)
    check('lock is released when its holder dies', m('P', 'S ^SLOW(3)=3 W "ok"', to=25), 'ok')

    # concurrent writers: same order on both sides, no lost increments
    jobs = [job('P', f'F i=1:1:300 S ^SAME(1)="{n}."_i,x=$ZINCREMENT(^CNT),y=$ZINCREMENT(^SAME(2),2) K:i#50=0 ^SAME(3) S ^SAME(3,{n})=i')
            for n in range(4)]
    for p in jobs:
        p.communicate(timeout=90)
    time.sleep(2)
    probe = 'W ^SAME(1),"|",^CNT,"|",^SAME(2) S s="" F  S s=$O(^SAME(3,s)) Q:s=""  W "|",s,"=",^(s)'
    check('concurrent $ZINCREMENT totals', m('P', 'W ^CNT,"|",^SAME(2)'), '1200|2400')
    check('replica equals primary after concurrent writers', m('R', probe), m('P', probe))

    # many jobs writing the same nodes: a misordered send shows up as a
    # difference (likely, but not certain, without SEM_REPL)
    m('P', 'S ^O(0)=0')
    jobs = [job('P', f'F i=1:1:300 S ^O(1,i)="{n}"') for n in range(6)]
    for p in jobs:
        p.communicate(timeout=90)
    time.sleep(2)
    probe = 'S s="" F  S s=$O(^O(1,s)) Q:s=""  W ^(s)'
    check('send order equals apply order', m('R', probe), m('P', probe))

    # cascade P -> R -> C: R answers only after C has the update
    def replica(src, n, dst, cascaded):
        m(src, f'S ^$S("REPLICA",{n},"CASCADED")={cascaded}',
               f'S ^$S("REPLICA",{n},"CONNECTION")="tcp://127.0.0.1:{PORT[dst]}"',
               f'S ^$S("REPLICA",{n},"ENABLED")=1')

    replica('R', 1, 'C', 0)
    check('cascaded SET is on C when the primary returns', m('P', 'S ^CAS(1)="x" W "ok"'), 'ok')
    check('  value on C', m('C', 'W $G(^CAS(1))'), 'x')
    m('P', 'S ^CAS(2)=2', 'K ^CAS(2)')
    check('cascaded KILL', m('C', 'W $D(^CAS(2))'), '0')
    signal_env('C', signal.SIGSTOP)
    blocked = job('P', 'S ^CAS(3)="y" W "ok"')
    time.sleep(2)
    check('primary waits for the end of the chain', str(blocked.poll() is None), 'True')
    check('read on R while it forwards', m('R', 'W $G(^CAS(1))', to=4), 'x')
    signal_env('C', signal.SIGCONT)
    check('  then completes', str('ok' in blocked.communicate(timeout=30)[0]), 'True')
    check('  value on C', m('C', 'W $G(^CAS(3))'), 'y')
    signal_env('C', signal.SIGSTOP)
    check('failure at the end of the chain reaches the primary',
          str('Z88' in m('P', 'S ^CAS(4)=4', to=25)), 'True')
    time.sleep(3)
    check('  not stored on P or R', m('P', 'W $D(^CAS(4))') + m('R', 'W $D(^CAS(4))'), '00')
    signal_env('C', signal.SIGCONT)
    time.sleep(2)
    check('  chain works again', m('P', 'S ^CAS(5)=5 W "ok"', to=25), 'ok')
    check('  value on C', m('C', 'W $G(^CAS(5))'), '5')
    m('R', 'S ^$S("REPLICA",1,"ENABLED")=0')

    # two-way cascading must not deadlock
    replica('R', 2, 'P', 1)
    jobs = [job(e, f'F i=1:1:200 S ^TW({n},i)={n}') for n, e in enumerate(['P', 'R', 'P', 'R'])]
    for p in jobs:
        p.communicate(timeout=60)
    probe = ['S n=0 F j=0:1:3 S s="" F  S s=$O(^TW(j,s)) Q:s=""  S n=n+1', 'W n']
    check('two-way cascaded writers', m('P', *probe) + '/' + m('R', *probe), '800/800')
    m('R', 'S ^$S("REPLICA",2,"ENABLED")=0')

    def trantab(n, entry):
        m('P', 'S ^$S("REPLICA",1,"ENABLED")=0', f'S ^$S("REPLICA",1,"TRANTAB",{n})={q(entry)}',
               'S ^$S("REPLICA",1,"ENABLED")=1')

    # targets: no environment, UCI only, UCI and VOL
    for n, (name, target) in enumerate([('A', '^DA'), ('B', '^["MGR"]DB'), ('C', '^["MGR","DBV"]DC')], 1):
        trantab(n, f'{target}=^{name}')
        m('P', f'S ^{name}(0)=0', to=15)
        check(f'TRANTAB target {target}: SET returns', m('P', f'S ^{name}(1)="{name}" W "ok"', to=15), 'ok')
        time.sleep(1)
        check(f'TRANTAB target {target}: value on replica', m('R', f'W $G(^D{name}(1))', to=15), name)

    # an entry restricted to MGR must not match the same name in another UCI
    for e in ('P', 'R'):
        m(e, 'S ^$S("VOL",1,"UCI",2)="TST"', 'S ^$G("$GLOBAL","JOURNAL")=1',
             'S ^["TST","DBV"]$G("$GLOBAL","JOURNAL")=1')
    trantab(4, '^["MGR","DBV"]DQ=^["MGR","DBV"]QQ')
    m('P', 'S ^["MGR","DBV"]QQ(0)=0', 'S ^["TST","DBV"]QQ(0)=0')
    m('P', 'S ^["MGR","DBV"]QQ(1)="mgr"', 'S ^["TST","DBV"]QQ(2)="tst"')
    time.sleep(1)
    check('UCI restricted TRANTAB entry', m('R', 'W $G(^DQ(1)),"|",$G(^DQ(2))'), 'mgr|')

    m('R', 'K ^$J')
    time.sleep(3)
    t = time.time()
    r = m('P', 'S ^A(9)=9 W "ok"', to=40)
    check('SET with replica down ends with Z88', str('Z88' in r and time.time() - t < 30), 'True')
    check('the failed SET is not stored on the primary', m('P', 'W $D(^A(9))'), '0')

    # the job which cleans up after a killed one must not crash
    victim = job('P', 'HANG 60')
    time.sleep(1)
    victim.kill()
    victim.wait()
    check('new job after kill -9, with a mounted volume', m('P', 'W "ok"'), 'ok')
finally:
    signal_env('C', signal.SIGCONT)
    for e in ENV:
        m(e, 'K ^$J', to=10)
    time.sleep(3)

print(f'{len(failed)} failed; environments left in {D}')
sys.exit(1 if failed else 0)
