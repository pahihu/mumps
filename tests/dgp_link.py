#!/usr/bin/env python3
"""DGP link prototype tests.  Usage: tests/dgp_link.py [./mumps] [baseport]
C is system 1 and mounts S, system 2, as REM. Linux only."""
import glob, os, re, signal, subprocess, sys, tempfile, time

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
    """(pid, argv) of the processes of an environment."""
    res = []
    for f in glob.glob('/proc/[0-9]*'):
        try:
            argv = open(f + '/cmdline', 'rb').read().split(b'\0')
            if os.readlink(f + '/cwd') == os.path.realpath(D) and argv[-2] == e.encode():
                res.append((int(f[6:]), argv))
        except (OSError, IndexError):
            pass
    return res

def segments():
    return len(open('/proc/sysvipc/shm').read().splitlines()) - 1

def linkpid():
    """The process with dgplink.log as stderr."""
    for f in glob.glob('/proc/[0-9]*'):
        try:
            if os.readlink(f + '/fd/2') == os.path.realpath(D) + '/dgplink.log':
                return int(f[6:])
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
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        start(e, sysid, port)
    time.sleep(8)
    mount()

    r = m('C', 'W ^$SYSTEM("DGP_RECV_TIMEOUT")," ",^$SYSTEM("DGP_LINK")')
    check('receive timeout defaults to 60, link off', r == '60 0', r)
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

    r = m('C', f'L +{REM}lk S {REM}o=1 L -{REM}lk W $O({REM}t("")),{REM}o')
    check('LOCK and $ORDER still go direct', r == '01', r)

    w = job('C', f'W {REM}a H 5 W {REM}a')
    time.sleep(2)
    m('C', 'S ^$SYSTEM("DGP_LINK")=0')
    r = out(w)
    check('stopping the link: a running job goes direct', r == 'xx', r)
    time.sleep(1)
    check('  link process has ended', linkpid() is None)

    m('C', 'S ^$SYSTEM("DGP_LINK")=4')
    os.kill(linkpid(), signal.SIGKILL)
    time.sleep(1)
    r = m('C', f'W {REM}a')
    check('dead link: jobs go direct', r == 'x', r)
    r = m('C', 'S ^$SYSTEM("DGP_LINK")=4 W ^$SYSTEM("DGP_LINK")')
    check('  and it can be started again', r == '4', r)

    m('C', 'S ^$SYSTEM("DGP_RECV_TIMEOUT")=3')
    daemons = [p for p, _ in procs('S')]
    for p in daemons:
        os.kill(p, signal.SIGSTOP)
    t = time.time()
    r = m('C', f'W {REM}a')
    t = time.time() - t
    check('hung server: GET fails after the receive timeout', 'Z96' in r and 2 < t < 8, (r, t))
    for p in daemons:
        os.kill(p, signal.SIGCONT)
    time.sleep(1)
    r = m('C', f'W {REM}a')
    check('  and works afterwards', r == 'x', r)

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
    time.sleep(3)
    check('shutdown: no process left', not procs('C') and linkpid() is None)
    check('  and no shared memory', segments() == before, (before, segments()))
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
