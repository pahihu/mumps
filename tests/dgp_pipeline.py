#!/usr/bin/env python3
"""Pipelined remote SET/KILL tests.  Usage: tests/dgp_pipeline.py [./mumps] [baseport]
Starts throwaway environments on 127.0.0.1 in a temp dir. Takes a few minutes; Linux only (/proc)."""
import glob, os, re, signal, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9100
D = tempfile.mkdtemp(prefix='dgp')
ENV = {'P': 1, 'S': 3, 'F': 4}                      # client, server, small (full) server
PORT = {e: BASE + 100 * i for i, e in enumerate(ENV)}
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

def job(env, *lines):
    """Start a job in the background."""
    p = subprocess.Popen([M, f'{D}/{env}'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                         stderr=subprocess.DEVNULL, text=True)
    p.stdin.write("".join(x + "\n" for x in lines) + "H\n")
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


import socket, threading

class Proxy:
    """TCP relay which can lose what the client sends"""
    def __init__(self, port, target):
        self.swallow, self.conns = False, []
        self.srv = socket.socket()
        self.srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        self.srv.bind(('127.0.0.1', port))
        self.srv.listen(64)
        self.target = target
        threading.Thread(target=self.accept, daemon=True).start()

    def accept(self):
        while True:
            c, _ = self.srv.accept()
            s = socket.create_connection(('127.0.0.1', self.target))
            self.conns += [c, s]
            for a, b, up in ((c, s, True), (s, c, False)):
                threading.Thread(target=self.pump, args=(a, b, up), daemon=True).start()

    def pump(self, a, b, up):
        try:
            while True:
                d = a.recv(65536)
                if not d:
                    break
                if not (up and self.swallow):
                    b.sendall(d)
        except OSError:
            pass
        for x in (a, b):
            try:
                x.shutdown(socket.SHUT_RDWR)
            except OSError:
                pass

    def drop(self):
        conns, self.conns = self.conns, []
        for x in conns:
            try:
                x.shutdown(socket.SHUT_RDWR)
            except OSError:
                pass

REM, FUL = '^["MGR","REM"]', '^["MGR","FUL"]'
ON = 'S ^$JOB($JOB,"dgp_pipeline")=1'
ERR = 'S $ET="S ^err=$EC S $EC="""" Q"'
COUNT = 'S C=0,J="" F  S J=$O(^a(J)) Q:J=""  S C=C+1'

def out(p, to=90):
    return p.communicate(timeout=to)[0].replace('M> ', '').strip()

try:
    for e in ENV:
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '100' if e == 'F' else '4000', e],
                       cwd=D, stdout=subprocess.DEVNULL)
        start(e)
    time.sleep(8)
    proxy = Proxy(int(PORT['S']) + 50, int(PORT['S']))
    m('P', f'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{int(PORT["S"]) + 50}/DBV"')
    m('P', f'S ^$SYSTEM("VOL",3,"LOCAL_NAME")="FUL"',
      f'S ^$SYSTEM("VOL",3,"FILE")="tcp://127.0.0.1:{PORT["F"]}/DBV"')

    check('pipelining is off by default', m('P', 'W ^$JOB($JOB,"dgp_pipeline")'), '0')
    check('  and can be switched on', m('P', ON, 'W ^$JOB($JOB,"dgp_pipeline")'), '1')
    check('own reads see 500 pipelined SETs',
          m('P', ON, f'F I=1:1:500 S {REM}a(I)=I', f'W $G({REM}a(1)),",",$G({REM}a(500))'), '1,500')
    check('  all on the server', m('S', COUNT, 'W C'), '500')
    check('pipelined KILL', m('P', ON, f'F I=1:1:500 K {REM}a(I)', f'W $D({REM}a)'), '0')

    reader = job('S', 'H 1 L +^m:60', COUNT, 'W C L -^m')
    w = job('P', ON, f'L +{REM}m F I=1:1:3000 S {REM}a(I)=I', f'L -{REM}m H 3')
    check('updates are applied before the lock is released', out(reader), '3000')
    out(w)

    m('S', 'K ^a')
    out(job('P', ON, f'F I=1:1:2000 S {REM}a(I)=I'))
    check('updates are applied before the job ends', m('S', COUNT, 'W C'), '2000')

    m('S', 'K ^a'); m('P', 'K ^flag')
    w = job('P', ON, f'F I=1:1:2000 S {REM}a(I)=I', 'S ^flag=1 H 5')
    check('updates are applied before a local global is set',
          m('P', 'F  Q:$D(^flag)  H .1', f'S J="",C=0 F  S J=$O({REM}a(J)) Q:J=""  S C=C+1', 'W C'), '2000')
    out(w)

    m('P', 'K A S A(1)="T S ^ch=$G(^[""MGR"",""REM""]a(1))_""/""_^$JOB($JOB,""dgp_pipeline"") Q" M ^$R("CH")=A')
    check('JOB: parent and child work on, child is synchronous',
          m('P', 'K ^ch', ON, f'S {REM}a(1)="x" J T^CH H 5 S {REM}a(2)="y"',
            f'W ^ch," ",{REM}a(2)', to=30), 'x/0 y')

    # fail-stop: a full database
    m('F', 'S ^ok=1')
    r = m('P', 'K ^err', ON, 'S V=$J("",2000)', f'{ERR} F I=1:1:5000 S {FUL}a(I)=V',
          'S $ET="" H 1', f'W ^err,"|",$G({FUL}ok)', to=90)
    check('server error reaches the job', str('Z11' in r), 'True')
    check('  and it can go on', r.split('|')[-1], '1')
    check('  nothing was applied after the failed SET',
          m('F', 'S C=0,L=0,J="" F  S J=$O(^a(J)) Q:J=""  S C=C+1,L=J', 'W C=L,":",C>0'), '1:1')

    # updates lost on the way
    def lose(*lines):
        """run a job whose updates sent from 2s to 5.5s disappear"""
        m('S', 'K ^a')
        w = subprocess.Popen([M, f'{D}/P'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                             stderr=subprocess.STDOUT, text=True, errors='replace')
        w.stdin.write(''.join(x + '\n' for x in lines) + 'H\n')
        w.stdin.close()
        w.stdin = None
        time.sleep(2)
        proxy.swallow = True
        time.sleep(3.5)
        proxy.swallow = False
        proxy.drop()
        try:
            return out(w)
        except subprocess.TimeoutExpired:
            w.kill()
            return 'TIMEOUT'
    kept = 'W $D(^a(1)),$D(^a(2)),$D(^a(20)),$D(^a(100))'

    r = lose(ON, f'S {REM}a(1)=1 H 1', 'H 3', f'F I=2:1:20 S {REM}a(I)=I',
             f'S {REM}a(100)=100 W "next:",$G({REM}a(100))')
    check('lost updates are reported, not waited for', str('pipelined update lost' in r), 'True')
    check('  and the job can go on', str('next:100' in r), 'True')
    check('  server has a prefix only', m('S', kept), '1001')

    routine = [f'T S $ET="S ^err=$EC S $EC="""" Q" S {REM}a(1)=1 H 4',
               f' F I=2:1:20 S {REM}a(I)=I',
               ' H 1',
               ' Q']
    m('P', 'K ^err', 'K A ' + ' '.join(f'S A({n})="{x.replace(chr(34), chr(34) * 2)}"'
                                       for n, x in enumerate(routine, 1)) + ' M ^$R("LOST")=A')
    lose(ON, 'D T^LOST')
    check('a lost update can be trapped by $ETRAP', m('P', 'W $G(^err)["Z96"'), '1')
    check('  server has a prefix only', m('S', kept), '1000')
finally:
    for e in ENV:
        subprocess.run([M, f'{D}/{e}'], input='K ^$J\nH\n', capture_output=True, text=True, timeout=30)
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
