#!/usr/bin/env python3
"""DGP/replication regression tests.  Usage: tests/dgp_regress.py [./mumps] [baseport]
Starts throwaway environments on 127.0.0.1 in a temp dir. Takes about 3 minutes."""
import os, re, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9100
D = tempfile.mkdtemp(prefix='dgp')
ENV = {'P': 1, 'R': 2, 'S': 3}                      # primary, replica, mount server: system IDs
PORT = {'P': BASE, 'R': BASE + 20, 'S': BASE + 40}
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
    for e in ('P', 'R'):
        journal(e)
    check('default replica client timeout', m('P', 'W $G(^$S("DGP_REPCLIENT_TIMEOUT"))'), '10')

    check('$O(,-1,var) node with descendants',
          m('P', 'S ^o(1)="a",^o(2)="b",^o(2,1)="c" S s=$O(^o(""),-1,v) W s,"=",$G(v)'), '2=b')
    check('$O(,-1,var) node without data',
          m('P', 'S ^n(2,1)="c" S s=$O(^n(""),-1,v) W s,"=",$D(v)'), '2=0')

    m('P', f'S ^$S("REPLICA",1,"CONNECTION")="tcp://127.0.0.1:{PORT["R"]}"',
           'S ^$S("REPLICA",1,"ENABLED")=1')
    m('P', 'S ^NEW(1)="first"')
    time.sleep(1)
    check('first SET of a global is replicated', m('R', 'W $G(^NEW(1))'), 'first')
    check('first SET of a global is journaled', str(b'first' in open(f'{D}/P.jrn', 'rb').read()), 'True')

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
finally:
    for e in ENV:
        m(e, 'K ^$J', to=10)
    time.sleep(3)

print(f'{len(failed)} failed; environments left in {D}')
sys.exit(1 if failed else 0)
