#!/usr/bin/env python3
"""Remote LOCK ordering and error tests.  Usage: tests/dgp_lock.py [./mumps] [baseport]
P is system 1, S is system 3, and each mounts the other. Linux only."""
import os, re, signal, subprocess, sys, tempfile, time
from proc_util import env_procs

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9100
D = tempfile.mkdtemp(prefix='dgp')
ENV = {'P': 1, 'S': 3}                      # client, server, small (full) server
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
    for pid, _ in env_procs(D, e, M):
        try:
            os.kill(pid, sig)
        except OSError:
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

REM = '^["MGR","REM"]'

def out(p, to=90):
    try:
        return p.communicate(timeout=to)[0].replace('M> ', '').strip()
    except subprocess.TimeoutExpired:
        p.kill()
        return 'TIMEOUT'

def free(env, name):
    return m(env, f'L +{name}:0 W $T')

try:
    for e in ENV:
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        start(e)
    time.sleep(8)
    proxy = Proxy(int(PORT['S']) + 50, int(PORT['S']))
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
    m('P', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=20')
    m('P', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{int(PORT["S"]) + 50}/DBV"')
    m('S', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{PORT["P"]}/DBV"')

    # the value argument of a node without data must not get what an earlier
    # request (here a LOCK) left in the server
    r = m('P', f'K {REM}v S {REM}v(1)="a",{REM}v(2,1)="b" L {REM}leftover L',
          f'S V="old" W $O({REM}v(1),1,V),",",V S W="old" W ",",$D({REM}v(2),W),",",W')
    check('remote $ORDER/$DATA of a node without data keep the variable', r, '2,old,10,old')

    # ^a belongs to system 1, ^b to system 3: system 3 must take ^a first
    holder = job('P', 'L +^a H 6')
    time.sleep(1)
    w = job('S', f'L +(^b,{REM}a):30 W "got:",$T H 3')
    time.sleep(2)
    check('nothing taken on system 3 while waiting for system 1', free('S', '^b'), '1')
    out(holder)
    time.sleep(1)
    check('  then both are taken', free('S', '^b') + free('P', '^a'), '00')
    check('  and reported', out(w), 'got:1')

    # opposite lists, both systems, many times over
    loop = 'S N=0 F I=1:1:40 L +(^a,{}b):2 S:$T N=N+1 L -(^a,{}b)'
    p = job('P', loop.format(REM, REM), 'W "ok:",N')
    s = job('S', f'S N=0 F I=1:1:40 L +(^b,{REM}a):2 S:$T N=N+1 L -(^b,{REM}a)', 'W "ok:",N')
    check('no deadlock between two systems', out(p) + ' ' + out(s), 'ok:40 ok:40')

    # a failure at a later system releases the earlier ones
    m('S', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=2')
    m('P', 'S ^$SYSTEM("DGP_LOCK_TIMEOUT")=2')
    holder = job('S', 'L +^c H 8')
    time.sleep(1)
    check('LOCK fails when a later system has it', out(job('P', f'L +(^d,{REM}c):1 W $T')), '0')
    out(holder)
    holder = job('S', 'L +^e H 30')
    time.sleep(1)
    w = job('S', f'L +(^e,{REM}f):1 W $T H 6')
    time.sleep(4)
    check('  the earlier system is released', free('P', '^f'), '1')
    check('  result', out(w), '0')
    holder.kill(); holder.wait()

    # a remote SET or $ZINCREMENT drops the local buffer cache (LOCK would too,
    # and HANG, so the reader waits in a READ)
    m('P', 'S ^$SYSTEM("local_buffer_timeout")=30000')
    for name, op in (('SET', f'S {REM}n=1'), ('$ZINCREMENT', f'S I=$ZINCREMENT({REM}n)')):
        m('P', 'S ^z="old"')
        r = subprocess.Popen([M, '-x', f'W ^z,! R x {op} W ^z,!', f'{D}/P'], stdin=subprocess.PIPE,
                             stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
        first = r.stdout.readline().strip()
        m('P', 'S ^z="new"')
        check(f'remote {name} invalidates the local buffers',
              first + ',' + r.communicate('go\n', timeout=30)[0].strip(), 'old,new')

    # an error from the remote system must not pass for success
    m('P', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=2')
    w = job('P', f'S X=$D({REM}a) H 4', f'L +(^g,{REM}h):5', 'S T=$D(^$LOCK)',
            'S N="",C=0 F  S N=$O(^$LOCK(N)) Q:N=""  S C=C+1', 'W "locks:",C')
    time.sleep(2)
    proxy.swallow = True
    r = out(w)
    proxy.swallow = False
    check('no lock is left after a remote error', r[r.find('locks:'):], 'locks:0')
finally:
    # P goes down first: S must not wait for ever when unlocking there
    m('S', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=2')
    for e in ENV:
        subprocess.run([M, f'{D}/{e}'], input='K ^$J\nH\n', capture_output=True, text=True, timeout=30)
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
