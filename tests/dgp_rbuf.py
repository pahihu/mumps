#!/usr/bin/env python3
"""Shared cache of remote leaf blocks: tests/dgp_rbuf.py ./mumps [port]"""
import os, random, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1])
PORT = int(sys.argv[2]) if len(sys.argv) > 2 else 9300
D = tempfile.mkdtemp(prefix='dgprb')
ENV = ['S', 'C']                        # server and client
failed = []


def check(what, got, want):
    ok = got == want
    print(('PASS  ' if ok else 'FAIL  ') + what)
    if not ok:
        failed.append(what)
        print(f'      want {want!r}\n      got  {got!r}')


def sh(*args, **kw):
    return subprocess.run([M, *args], capture_output=True, text=True,
                          timeout=120, **kw).stdout


def m(env, *lines):
    """Run lines in one job."""
    if len(lines) == 1:
        return sh('-x', lines[0], f'{D}/{env}').strip()
    out = sh(f'{D}/{env}', input=''.join(x + '\n' for x in lines) + 'H\n')
    return out.replace('M> ', '').strip()


for i, e in enumerate(ENV):
    sh('-v', f'V{e}', '-b', '4', '-s', '20000', '-e', 'MGR', f'{D}/{e}')
    rc = subprocess.run([M, '-j', '20', '-i', str(i + 1), '-n', '3', '-u', 'tcp://127.0.0.1',
                         '-p', str(PORT + 10 * i), '-c', '1', '-a', '16', f'{D}/{e}'],
                        stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode
    assert rc == 0 and m(e, 'W "up"') == 'up', f'{e} did not start'
try:
    time.sleep(3)
    m('C', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"')
    m('C', f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{PORT}/VS"')
    assert m('C', 'W $D(^["MGR","REM"]nothing)') == '0', 'mount failed'
    R = '^["MGR","REM"]'
    # several levels of blocks, values of different sizes, nodes with and
    # without data and descendants
    m('S', 'S ^a="top",^e="" F I=1:1:3000 S:I#3 ^a(I)=$J(I,I#90) S:I#7=0 '
           '^a(I,"x")=I S:I#11=0 ^a("s"_I,2)=""')
    probe = ('S N="" F  S N=$O({g}(N),1,V) Q:N=""  W N,"=",$G(V),";",'
             '$D({g}(N)),";"')
    want = m('S', probe.format(g='^a'))
    keys = [str(random.randint(-5, 3100)) for _ in range(300)]
    keys += ['"s11"', '"s12"', '""""', '"zz"']
    pts = lambda g: ''.join(
        f'W $G({g}({k}),"-"),"|",$D({g}({k})),"|",$O({g}({k})),"|",$D({g}({k},"x")),"/"\n'
        for k in keys if k != '""""')
    script = lambda g: pts(g) + 'H\n'
    plain = sh(f'{D}/S', input=script('^a'))
    check('data is there', (m('S', 'W ^a(1)'), len(plain) > 1000, m('C', f'W {R}a(1)')), ('1', True, '1'))
    nocache = sh(f'{D}/C', input=script(R + 'a'))
    check('without the cache', nocache, plain)
    m('C', 'S ^$SYSTEM("remote_buffer_timeout")=30000')
    check('random $GET, $DATA, $ORDER', sh(f'{D}/C', input=script(R + 'a')), plain)
    check('  again, from another job', sh(f'{D}/C', input=script(R + 'a')), plain)
    check('$ORDER over all with values', m('C', probe.format(g=R + 'a')), want)
    check('top node and empty value',
          m('C', f'W $G({R}a),",",$D({R}a),",",$D({R}e),",",$D({R}none),",",$O({R}none(""))'),
          'top,11,1,0,')
    s0 = m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')
    m('C', f'S X={R}a(100)')
    m('C', f'S X={R}a(100)')
    s1 = m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')
    check('another job reads the same block without the server',
          int(s1[0]) - int(s0[0]) >= 1 and int(s1[1]) - int(s0[1]) <= 1, True)

    # staleness is allowed until a synchronisation point of the job
    for name, sync in (('LOCK', 'L +^q L -^q'), ('HANG', 'H 0'),
                       ('$ZINCREMENT', 'S I=$ZINCREMENT(^q)'),
                       ('TSTART/TCOMMIT', 'TS  TC ')):
        m('S', 'S ^a(1)="old"')
        r = subprocess.Popen([M, '-x', f'H 0 W {R}a(1),! R x W {R}a(1),! {sync} W {R}a(1),!', f'{D}/C'],
                             stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                             stderr=subprocess.DEVNULL, text=True)
        a = r.stdout.readline().strip()
        m('S', 'S ^a(1)="new"')
        check(f'{name} makes the job read again',
              a + ',' + ','.join(r.communicate('go\n', timeout=30)[0].split()),
              'old,old,new')

    for pipe in (0, 1):
        on = f'S ^$JOB($J,"dgp_pipeline")={pipe}'      # per job
        check(f'pipeline {pipe} is set', m('C', on, 'W ^$JOB($J,"dgp_pipeline")'), str(pipe))
        t = f'(pipeline {pipe}) '
        check(t + 'own SET of a cached node and of a new one',
              m('C', on, f'S X={R}a(2),Y=$D({R}a(3)) S {R}a(2)="two",{R}a(3)="three" W {R}a(2),",",{R}a(3)'),
              'two,three')
        check(t + '  seen by other jobs', m('C', f'W {R}a(2),",",{R}a(3)'), 'two,three')
        check(t + 'own KILL over many blocks',
              m('C', on, f'F I=1:1:500 S {R}k(I)=$J(I,50)',
                     f'S N="" F  S N=$O({R}k(N)) Q:N=""',
                     f'K {R}k W $D({R}k(1)),$D({R}k(400)),$O({R}k(""))'), '00')
        check(t + 'own $ZINCREMENT',
              m('C', on, f'S {R}z=1 W {R}z S I=$ZINCREMENT({R}z) W ",",{R}z'), '1,2')
    check('own change in a transaction',
          m('C', f'W {R}a(2) TS  S {R}a(2)="tp" TC  W ",",{R}a(2)'), 'two,tp')
    # backwards and $QUERY: with the cache as without it, outside and inside
    # of a transaction. ^b has no top node
    m('S', 'F I=1:1:1500 S ^b(I)=$J(I,I#70) S:I#5=0 ^b(I,"y",I)=I')
    walks = []
    for g in (R + 'a', R + 'b', R + 'e', R + 'none'):
        walks += [f'S N="" F  S N=$O({g}(N),-1) Q:N=""  W N,";"',
                  f'S N="" F  S N=$O({g}(N),-1,V) Q:N=""  W N,"=",$G(V),";"',
                  f'S N="{g.replace(chr(34), chr(34) * 2)}" F  S N=$Q(@N) Q:N=""  '
                  'W N,"=",@N,";"',
                  f'S N=$Q({g}(""),-1) F  Q:N=""  W N,";" S N=$Q(@N,-1)']
    points = [random.randint(-5, 3100) for _ in range(150)] + ['"s11"', '"zz"', 1, 3000]
    for g in (R + 'a', R + 'b'):
        walks += [f'W $O({g}({k}),-1),"|",$Q({g}({k})),"|",$Q({g}({k}),-1),"|",'
                  f'$O({g}({k},""),-1),"|",$Q({g}({k},"x"),-1),"/"' for k in points]
    lines = walks + ['H']
    text = ''.join(x + '\n' for x in lines)
    intx = 'TS\n' + ''.join(x + '\n' for x in walks) + 'TC\nH\n'
    m('C', 'S ^$SYSTEM("remote_buffer_timeout")=0')
    ref = sh(f'{D}/C', input=text)
    refx = sh(f'{D}/C', input=intx)
    m('C', 'S ^$SYSTEM("remote_buffer_timeout")=30000')
    check('the reference has data and no errors',
          (len(ref) > 100000, '$ECODE' in ref + refx), (True, False))
    h0 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
    check('reverse $ORDER and $QUERY', sh(f'{D}/C', input=text), ref)
    h1 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
    check('  served from the cache', h1 - h0 > 5000, True)
    check('  in a transaction', sh(f'{D}/C', input=intx), refx)
    for op, code, want in (('SET', f'S {R}b(1501)=1', '1501,1500'),
                           ('KILL', f'K {R}b(1501)', '1500,1499')):
        check(f'own {op} seen backwards',
              m('C', f'S X=$O({R}b(""),-1)', code,
                f'S Y=$O({R}b(""),-1) W Y,",",$O({R}b(Y),-1)'), want)

    # blocks larger than the limit are not cached
    sh('-v', 'VB', '-b', '16', '-s', '2000', '-e', 'MGR', f'{D}/B')
    m('S', f'S ^$SYSTEM("VOL",2,"GLOBAL_BUFFER_SIZE")=4,^$SYSTEM("VOL",2,"FILE")="{D}/B"')
    m('S', 'F I=1:1:2000 S ^["MGR","VB"]a(I)=$J(I,50)')
    m('C', 'S ^$SYSTEM("VOL",3,"LOCAL_NAME")="BIG"')
    m('C', f'S ^$SYSTEM("VOL",3,"FILE")="tcp://127.0.0.1:{PORT}/VB"')
    mb = '^$SYSTEM("remote_buffer_max_block")'
    check('default largest block', m('C', f'W {mb}'), '8')
    for bad in (3, 32):
        check(f'largest block {bad} is refused', 'M28' in m('C', f'S {mb}={bad}'), True)
    big = 'S N="",S=0 F  S N=$O(^["MGR","BIG"]a(N),-1,V) Q:N=""  S S=S+$TR(V," ")'
    for kb, cached in ((8, False), (16, True), (31, True)):
        m('C', f'S {mb}={kb}')
        h0 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
        got = m('C', big, 'W S')
        h1 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
        check(f'16 KB blocks with a limit of {kb}', (got, h1 - h0 > 1000), ('2001000', cached))
    m('C', f'S {mb}=8')

    # $QUERY names the volume as it is called here, by every way of reading
    m('S', 'S ^q(1)="one",^q(2)="two"')
    code = (f'W $Q({R}q),"|",$Q({R}q(1)),"|",$Q({R}q(2),-1),"|",@$Q({R}q)', )
    want = '^["MGR","REM"]q(1)|^["MGR","REM"]q(2)|^["MGR","REM"]q(1)|one'
    for ms in (0, 30000):
        m('C', f'S ^$SYSTEM("remote_buffer_timeout")={ms}')
        c = 'on' if ms else 'off'
        check(f'$QUERY names the local volume, cache {c}', m('C', *code), want)
        check(f'  in a transaction, cache {c}', m('C', 'TS', *code, 'TC'), want)

    # so do $NAME, $REFERENCE and ^$JOB(n,"$reference")
    one, two = '^["MGR","REM"]q(1)', '^["MGR","REM"]q(2)'
    check('$NAME names the local volume',
          m('C', f'W $NA({one}),"|",$NA({one},0),"|",@$NA({one})'),
          f'{one}|^["MGR","REM"]q|one')
    check('$REFERENCE names the local volume',
          m('C', f'S X={two} S R=$R W R,"|",@R,"|",^$J($J,"$reference")'), f'{two}|two|{two}')
    check('  local names are left alone',
          m('C', 'S a(1)=2 W $NA(a(1)),"|",$NA(^x(1)),"|",$NA(^["MGR"]x)'),
          'a(1)|^x(1)|^["MGR"]x')

    # inside a transaction
    walk = ('S N="" F  S N=$O({g}(N),1,V) Q:N=""  W N,"=",V,"/",$D({g}(N)),";"')
    want = m('S', walk.format(g='^a'))
    got = m('C', 'TS', walk.format(g=R + 'a'), 'TC')
    check('  between TSTART and TCOMMIT', got, want)
    h0 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
    m('C', 'TS', walk.format(g=R + 'a'), 'TC')
    h1 = int(m('C', 'W ^$SYSTEM("remote_buffer_stats")').split(',')[0])
    check('  served from the cache', h1 - h0 > 1000, True)
    m('S', 'S ^t=1,^t(1)="one",^t(3)="three"')
    check('own changes merged with cached reads',
          m('C', 'TS', f'S {R}t(2)="two" K {R}t(3)',
            f'S N="" F  S N=$O({R}t(N)) Q:N=""  W N,"=",{R}t(N),";"', f'W $D({R}t)', 'TC').replace('\n', ''),
          '1=one;2=two;11')
    m('S', 'S ^a(1)="old"')
    r = subprocess.Popen([M, '-x', f'H 0 TS () W "try",! S v={R}a(1) R x W {R}a(1),! TC  W v,!',
                          f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                         stderr=subprocess.DEVNULL, text=True)
    first = r.stdout.readline().strip()
    time.sleep(1)                       # the job has read, and waits in READ
    m('S', 'S ^a(1)="new"')
    got = r.communicate('go\ngo\n', timeout=30)[0].split()
    check('a stale hit restarts the transaction', [first, *got], ['try', 'old', 'try', 'new', 'new'])

    # a conflict on every attempt: three, one more in serial mode, then Z99
    for limit in (1000, 0):             # TRESTART limit does not matter here
        m('C', f'S ^$SYSTEM("TP_MAXRESTARTS")={limit}')
        r = subprocess.Popen([M, '-x', f'H 0 TS () S v={R}a(1) W $TR,! R x TC  W "committed",!',
                              f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                             stderr=subprocess.STDOUT, text=True)
        tries = []
        for i in range(4):
            tries.append(r.stdout.readline().strip())
            time.sleep(0.5)             # it waits in READ
            m('S', f'S ^a(1)="{limit}-{i}"')
            r.stdin.write('go\n')
            r.stdin.flush()
        rest = r.communicate(timeout=30)[0]
        check(f'remote conflicts end in Z99 (TP_MAXRESTARTS={limit})',
              (tries, 'Z99' in rest, 'committed' in rest), (['0', '1', '2', '3'], True, False))
    m('C', 'S ^$SYSTEM("TP_MAXRESTARTS")=1000')

    m('C', 'S ^$SYSTEM("remote_buffer_timeout")=200')
    m('C', f'S X={R}a(1)')
    m('S', 'S ^a(1)="later"')
    time.sleep(0.5)
    check('entries expire', m('C', f'W {R}a(1)'), 'later')

    # more leaves than slots (1 MB), several jobs at once
    m('C', 'S ^$SYSTEM("remote_buffer_timeout")=30000')
    m('S', 'F I=1:1:20000 S ^big(I)=$J(I,100)')
    loop = (f'S E=0\nF J=1:1:3000 S K=$R(20000)+1 S:{R}big(K)\'=$J(K,100) E=E+1\n'
            'W E\nH\n')
    ps = []
    for _ in range(6):
        p = subprocess.Popen([M, f'{D}/C'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                             text=True)
        p.stdin.write(loop)
        p.stdin.close()
        p.stdin = None
        ps.append(p)
    check('replacement under load', [p.communicate(timeout=120)[0].replace('M> ', '').strip() for p in ps], ['0'] * 6)
finally:
    for e in reversed(ENV):                 # the client first
        subprocess.run([M, f'{D}/{e}'], input='K ^$J\nH\n', capture_output=True,
                       text=True, timeout=30)
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
