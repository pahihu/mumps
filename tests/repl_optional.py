#!/usr/bin/env python3
"""OPTIONAL (journal based) replica tests.  Usage: tests/repl_optional.py [./mumps] [baseport]
Starts throwaway environments on 127.0.0.1 in a temp dir. Linux only (/proc)."""
import glob, os, re, signal, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9600
D = os.path.realpath(tempfile.mkdtemp(prefix='repl'))
ENV = {'P': 1, 'R': 2, 'C': 3, 'S': 4}
PORT = {e: BASE + 20 * i for i, e in enumerate(ENV)}
failed = []
PART = os.environ.get('PART', '12')       # 1: catch-up, 2: TRANTAB, cascading, backup

def m(env, *lines, to=30):
    try:
        p = subprocess.run([M, f'{D}/{env}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                           capture_output=True, text=True, errors='replace', timeout=to, cwd=D)
    except subprocess.TimeoutExpired:
        return 'TIMEOUT'
    out = re.sub(r'M> ?\n?', '', p.stdout).strip().replace('\n', ' / ')
    return out + (f' [rc={p.returncode}]' if p.returncode else '')

def check(name, got, want):
    ok = got == want
    print(f"{'PASS' if ok else 'FAIL'}  {name}" + ('' if ok else f'\n      want {want!r}\n      got  {got!r}'), flush=True)
    if not ok:
        failed.append(name)

def eventually(name, env, expr, want, to=20):
    end = time.time() + to
    while True:
        got = m(env, expr)
        if got == want or time.time() > end:
            break
        time.sleep(0.3)
    check(name, got, want)

def status(name, src, n, want, to=20):
    eventually(name, src, f'W $G(^$S("REPLICA",{n},"STATUS"))', want, to)

def signal_env(e, sig):
    for f in glob.glob('/proc/[0-9]*'):
        try:
            argv = open(f + '/cmdline', 'rb').read().split(b'\0')
            if os.readlink(f + '/cwd') == D and argv[-2] == e.encode():
                os.kill(int(f[6:]), sig)
        except (OSError, IndexError):
            pass

def journal(e, name):
    m(e, 'S ^$G("$GLOBAL","JOURNAL")=1', f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/{name}"',
         'S ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=1')

def start(e):
    subprocess.run([M, '-j', '20', '-g', '20', '-r', '4', '-i', str(ENV[e]), '-n', '3',
                    '-u', 'tcp://127.0.0.1', '-p', str(PORT[e]), e], cwd=D,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

def stop(e):
    m(e, 'K ^$J', to=10)
    time.sleep(3)

def crash(e):
    """kill -9 an environment and remove its (only its) shared memory"""
    signal_env(e, signal.SIGKILL)
    time.sleep(1)
    for line in subprocess.run(['ipcs', '-m'], capture_output=True, text=True).stdout.splitlines():
        f = line.split()
        if len(f) >= 6 and f[0].startswith('0x') and f[5] == '0':
            subprocess.run(['ipcrm', '-M', f[0], '-S', f[0]], capture_output=True)

def replica(src, n, dst, kind='OPTIONAL', cascaded=0, trantab=()):
    r = f'"REPLICA",{n}'
    lines = [f'S ^$S({r},"TYPE")="{kind}"', f'S ^$S({r},"CASCADED")={cascaded}',
             f'S ^$S({r},"CONNECTION")="tcp://127.0.0.1:{PORT[dst]}"']
    lines += [f'S ^$S({r},"TRANTAB",{i + 1})="{x}"' for i, x in enumerate(trantab)]
    return m(src, *lines, f'S ^$S({r},"ENABLED")=1')

def enable(src, n, on):
    m(src, f'S ^$S("REPLICA",{n},"ENABLED")={on}')

DUMP = 'S r="^T" F  S r=$Q(@r) Q:r=""  W $P(r,"(",2),"=",@r,";"'

try:
    for e in ENV:
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        start(e)
    time.sleep(9)
    for e in ('P', 'R', 'C'):
        journal(e, f'{e}.jrn')

    if '1' in PART:
        print('--- basics')
        m('P', 'S ^T("before")=1')
        replica('P', 1, 'R')
        check('TYPE', m('P', 'W ^$S("REPLICA",1,"TYPE")'), 'OPTIONAL')
        status('new replica is current', 'P', 1, 'CURRENT')
        m('P', 'S ^T(1)="one",^T(2)="two",^T(2,1)="21",^T(3)=3,^T(3,1)=31,^T(4)=4,^T(4,1)=41',
               'K ^T(1)', 'KVALUE ^T(3)', 'KSUBSCRIPTS ^T(4)', 'S x=$ZINCREMENT(^T("n"),5)',
               'K A S A(1)="m1",A(2,3)="m23" M ^T("m")=A', 'S ^NEW(1)="new"')
        eventually('SET, KILL, KVALUE, KSUBSCRIPTS, $ZINC, MERGE', 'R', DUMP, m('P', DUMP).replace('"before")=1;', ''))
        eventually('first SET of a global', 'R', 'W $G(^NEW(1))', 'new')
        check('updates made before enabling are not sent', m('R', 'W $D(^T("before"))'), '0')
        check('POSITION is published', m('P', 'W ^$S("REPLICA",1,"POSITION")\'=""'), '1')

        m('S', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="PRI"',
               f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{PORT["P"]}/DBV"')
        m('S', 'S ^["MGR","PRI"]REMOTE=1')
        m('P', 'S ^AFTER=1')
        eventually('later write arrives', 'R', 'W $G(^AFTER)', '1')
        check('remote client write on the primary is not replicated',
              m('P', 'W $D(^REMOTE)') + m('R', 'W $D(^REMOTE)'), '10')

        jobs = [subprocess.Popen([M, f'{D}/P'], stdin=subprocess.PIPE, stdout=subprocess.DEVNULL,
                                 text=True, cwd=D) for n in range(6)]
        for n, p in enumerate(jobs):
            p.stdin.write(f'F i=1:1:300 S ^O(i)="{n}",x=$ZINCREMENT(^CNT)\nH\n')
            p.stdin.close()
        for p in jobs:
            p.wait(timeout=60)
        probe = 'S s="" F  S s=$O(^O(s)) Q:s=""  W ^(s)'
        eventually('concurrent writers: same order', 'R', probe, m('P', probe), 40)
        eventually('  no lost counts', 'R', 'W ^CNT', '1800')

        print('--- replica down and hung')
        stop('R')
        t = time.time()
        check('SET succeeds with replica down', m('P', 'S ^T("down")=1,^T("n")=100 K ^T(2) W "ok"'), 'ok')
        check('  without waiting', time.time() - t < 3, True)
        m('P', 'F i=1:1:20000 S ^BULK(i)=i', to=90)
        status('status DOWN', 'P', 1, 'DOWN', 30)
        start('R')
        eventually('catches up after restart', 'R', 'W $G(^T("down")),",",$G(^T("n")),",",$D(^T(2))', '1,100,0', 40)
        eventually('  20000 more records', 'R', 'W $G(^BULK(20000))', '20000', 40)
        status('  and is current', 'P', 1, 'CURRENT')

        signal_env('R', signal.SIGSTOP)
        t = time.time()
        check('writers are not blocked by a hung replica',
              m('P', 'F i=1:1:500 S ^H(i)=i', 'W "ok"', to=8), 'ok')
        time.sleep(12)
        signal_env('R', signal.SIGCONT)
        eventually('  which catches up later', 'R', 'W $G(^H(500)),",",$G(^H(1))', '500,1', 40)

        enable('P', 1, 0)
        m('P', 'S ^WHILEOFF=1')
        time.sleep(2)
        check('disabled: nothing is sent', m('R', 'W $D(^WHILEOFF)'), '0')
        enable('P', 1, 1)
        eventually('re-enabled: continues from the stored position', 'R', 'W $G(^WHILEOFF)', '1')

        print('--- primary restart')
        stop('R')
        m('P', 'S ^RESTART(1)=1')
        stop('P')
        start('P')
        time.sleep(9)
        m('P', 'S ^RESTART(2)=2')
        start('R')
        time.sleep(9)
        replica('P', 1, 'R')
        eventually('resumes after both restarted', 'R', 'W $G(^RESTART(1)),$G(^RESTART(2))', '12', 40)

        print('--- journal switch and gaps')
        stop('R')
        m('P', 'S ^SW(1)=1', f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/P2.jrn"', 'S ^SW(2)=2',
               f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/P3.jrn"', 'S ^SW(3)=3')
        start('R')
        eventually('catches up across three journal files', 'R', 'W $G(^SW(1)),$G(^SW(2)),$G(^SW(3))', '123', 40)
        status('  and is current', 'P', 1, 'CURRENT')

        m('P', 'S ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=0', 'S ^LOST=1')
        journal('P', 'P4.jrn')
        m('P', f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/P5.jrn"', 'S ^NOTSENT=1')
        status('journaling was off: RESYNC', 'P', 1, 'RESYNC')
        check('  nothing past the gap is sent', m('R', 'W $D(^LOST)+$D(^NOTSENT)'), '0')
        m('P', 'S ^$S("REPLICA",1,"START")="END"')
        status('START="END" restarts', 'P', 1, 'CURRENT')
        m('P', 'S ^RESUMED=1')
        eventually('  new updates arrive', 'R', 'W $G(^RESUMED)', '1')

        enable('P', 1, 0)
        print('--- crashes')
        crash('P')
        start('P')
        time.sleep(9)
        replica('P', 1, 'R')
        status('primary crashed: RESYNC', 'P', 1, 'RESYNC')
        m('P', 'S ^$S("REPLICA",1,"START")="END"')
        status('  restarted with START="END"', 'P', 1, 'CURRENT')
        m('P', 'S ^C1=1')
        eventually('  updates arrive', 'R', 'W $G(^C1)', '1')
        time.sleep(3)
        crash('R')
        start('R')
        status('replica crashed: RESYNC', 'P', 1, 'RESYNC', 40)
        stop('R')
        start('R')
        time.sleep(9)
        status('  still RESYNC after a clean restart', 'P', 1, 'RESYNC', 30)
    if '2' in PART:
        print('--- TRANTAB')
        if '1' not in PART:                 # slots are filled in order
            replica('P', 1, 'R')
            enable('P', 1, 0)
        replica('P', 2, 'C', trantab=('^DST=^SRC',))
        m('P', 'S ^SRC(1)="s",^OTHER=1')
        eventually('translated global', 'C', 'W $G(^DST(1))', 's')
        check('  others are not sent', m('C', 'W $D(^OTHER)+$D(^SRC)'), '0')
        enable('P', 2, 0)

        print('--- cascading')

        def chain(label, first, fc, second):
            """fresh P -> R -> C chain; P uses replica slot 3"""
            for e in ('P', 'R', 'C'):
                stop(e)
            for e in ('P', 'R', 'C'):
                start(e)
            time.sleep(9)
            replica('R', 1, 'C', second)
            replica('P', 1, 'R', first, fc)
            time.sleep(2)
            m('P', f'S ^K{label}=1')
            m('R', f'S ^L{label}=1')
            eventually(f'{label}: R has it', 'R', f'W $G(^K{label})', '1')
            eventually(f'{label}: R\'s own write is on C', 'C', f'W $G(^L{label})', '1')
            time.sleep(2)
            eventually(f'{label}: C has the primary\'s write', 'C', f'W $D(^K{label})', str(fc))

        chain('oo', 'OPTIONAL', 1, 'OPTIONAL')
        stop('C')
        m('P', 'S ^DEEP=1')
        eventually('  R has it while C is down', 'R', 'W $G(^DEEP)', '1')
        start('C')
        eventually('  C catches up from R', 'C', 'W $G(^DEEP)', '1', 40)
        chain('no', 'OPTIONAL', 0, 'OPTIONAL')
        chain('mo', 'MANDATORY', 1, 'OPTIONAL')
        chain('om', 'OPTIONAL', 1, 'MANDATORY')

        print('--- resync from a backup')
        for e in ('P', 'R', 'C'):
            stop(e)
        start('P')
        time.sleep(9)
        # NB. relative name: the restored copy must not append to P's journal
        m('P', 'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="B.jrn"', 'S ^SNAP(1)="in backup"')
        m('P', 'S ^$S("BACKUP_VOLUMES")=1', 'S ^$S("BACKUP_TYPE")="FULL"',
               f'S ^$S("BACKUP_FILE")="{D}/full.bkp"', to=60)
        m('P', 'S ^SNAP(2)="after backup"', 'K ^SNAP(9)')
        os.mkdir(f'{D}/new')
        m('P', f'S ^$S("RESTORE_FILE")="{D}/new/R"', 'S ^$S("BACKUP_VOLUMES")=1',
               f'S ^$S("BACKUP_FILE")="{D}/full.bkp"', to=60)
        subprocess.run([M, '-j', '20', '-i', str(ENV['R']), '-n', '3', '-u', 'tcp://127.0.0.1',
                        '-p', str(PORT['R']), 'R'], cwd=f'{D}/new',
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        time.sleep(9)

        def newm(*lines):
            p = subprocess.run([M, f'{D}/new/R'], input=''.join(x + '\n' for x in lines) + 'H\n',
                               capture_output=True, text=True, timeout=30, cwd=f'{D}/new')
            return re.sub(r'M> ?\n?', '', p.stdout).strip()

        check('restored copy has the backed up data', newm('W $G(^SNAP(1)),"|",$G(^SNAP(2))'), 'in backup|')
        m('P', 'S ^$S("REPLICA",1,"TYPE")="OPTIONAL"',
               f'S ^$S("REPLICA",1,"CONNECTION")="tcp://127.0.0.1:{PORT["R"]}"',
               'S ^$S("REPLICA",1,"START")="BACKUP"', 'S ^$S("REPLICA",1,"ENABLED")=1')
        time.sleep(5)
        check('START="BACKUP" sends what came after it', newm('W $G(^SNAP(2))'), 'after backup')
        status('  and is current', 'P', 1, 'CURRENT')
        newm('K ^$J')
        time.sleep(3)

        print('--- two-way')
        for e in ('P', 'R', 'C'):
            stop(e)
        for e in ('P', 'R'):
            start(e)
        time.sleep(9)
        replica('P', 1, 'R', cascaded=1)
        replica('R', 1, 'P', cascaded=1)
        time.sleep(2)
        m('P', 'F i=1:1:100 S ^TWP(i)=i')
        m('R', 'F i=1:1:100 S ^TWR(i)=i')
        eventually('P has R\'s writes', 'P', 'W $G(^TWR(100))', '100')
        eventually('R has P\'s writes', 'R', 'W $G(^TWP(100))', '100')
        time.sleep(4)
        size = lambda: m('P', 'W ^$S("VOL",1,"JOURNAL_SIZE")') + m('R', 'W ^$S("VOL",1,"JOURNAL_SIZE")')
        a = size()
        time.sleep(5)
        check('no ping-pong: journals stop growing', size(), a)
finally:
    for e in ENV:
        signal_env(e, signal.SIGCONT)
    for e in ENV:
        m(e, 'K ^$J', to=10)
    time.sleep(2)

print(f'{len(failed)} failed; environments left in {D}')
sys.exit(1 if failed else 0)
