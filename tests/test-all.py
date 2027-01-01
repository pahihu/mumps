#!/usr/bin/env python3
"""Run all tests in one go, see "make test-all".

The tests need three different binaries, so this script rebuilds from clean:
plain, with DGP, and with MV1_TXCHECK. A failure does not stop the run. At the
end the plain binary is built again.

Environment (set by the Makefile):
  NANOMSG  prefix of the nanomsg installation, empty: skip the DGP tests
  STABLE   a mumps binary of the stable branch, for tests/dgp_version.py
  ONLY     run only the tests whose name contains one of these words
"""
import os, signal, subprocess, sys, tempfile, time

MAKE = os.environ.get('MAKE', 'make')
EXTRA = os.environ.get('BASE_EXTRA', '-O -fsigned-char -Wall -Iinclude -Imv1api '
                                     '-D_FILE_OFFSET_BITS=64')
LIBS = os.environ.get('BASE_LIBS', '-lm -lcrypt -lrt')
NANOMSG = os.environ.get('NANOMSG', '/usr/local')
STABLE = os.environ.get('STABLE', '')
ONLY = os.environ.get('ONLY', '').split()
LOGS = tempfile.mkdtemp(prefix='testall')
TIMEOUT = 900                                   # seconds for one test
results = []


def engines():
    """Number of mumps processes, ours or not."""
    out = subprocess.run(['ps', '-A', '-o', 'comm='], capture_output=True, text=True).stdout
    return sum(os.path.basename(c.strip()) == 'mumps' for c in out.split('\n'))


def settle(before, seconds=60):
    """A test may return while its environments are still shutting down, and
    the next one could count their shared memory."""
    for _ in range(seconds):
        if engines() <= before:
            return
        time.sleep(1)


def run(name, cmd, env=None):
    log = f'{LOGS}/{name}.log'
    print(f'{name:28} ', end='', flush=True)
    start = time.time()
    before = engines()
    with open(log, 'w') as f:
        p = subprocess.Popen(cmd, stdout=f, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL,
                             env=dict(os.environ, PYTHONDONTWRITEBYTECODE='1', **(env or {})),
                             start_new_session=True)
        try:
            ok = p.wait(TIMEOUT) == 0
        except subprocess.TimeoutExpired:
            os.killpg(p.pid, signal.SIGKILL)
            p.wait()
            ok = False
    results.append((name, 'ok' if ok else 'FAIL'))
    print(f'{results[-1][1]:5} {time.time() - start:6.1f}s')
    settle(before)
    if not ok:
        with open(log, errors='replace') as f:
            print(''.join('    | ' + l for l in f.readlines()[-15:]), end='')
    return ok


def build(name, extra, libs, *targets):
    args = [f'EXTRA={extra}', f'LIBS={libs}']
    return (run(f'clean-{name}', [MAKE, 'clean']) and
            run(f'build-{name}', [MAKE, *args, *targets]))


def wanted(names):
    return [n for n in names if not ONLY or any(w in n for w in ONLY)]


def skip(name, why):
    results.append((name, 'SKIP'))
    print(f'{name:28} SKIP  ({why})')


def script(name, *args, env=None):
    return run(name, [sys.executable, f'tests/{name}.py', *args], env)


# ------------------------------------------------------------- plain binary
make_tests = wanted(['test-database', 'test-symbol', 'test-extensions'])
plain = wanted(['transactions', 'transactions-savepoint', 'transactions-kill'])
if (make_tests or plain) and build('plain', EXTRA, LIBS, 'mumps', 'libmv1api.a'):
    for t in make_tests:
        run(t, [MAKE, f'EXTRA={EXTRA}', f'LIBS={LIBS}', t])
    for t in plain:
        script(t)

# --------------------------------------------------------------- DGP binary
dgp = wanted(['dgp_regress', 'dgp_lock', 'dgp_pipeline', 'dgp_link', 'dgp_link_repl',
              'dgp_rbuf', 'transactions-dgp', 'repl_optional', 'dgp_version'])
if dgp and not NANOMSG:
    for t in dgp:
        skip(t, 'NANOMSG is empty')
elif dgp and build('dgp', f'{EXTRA} -DMV1_DGP=1 -I{NANOMSG}/include',
                   f'-L{NANOMSG}/lib -lnanomsg -lpthread {LIBS}', 'mumps',
                   *(['darwin.rpath'] if sys.platform == 'darwin' else [])):
    for i, t in enumerate(dgp):
        port = str(20000 + 500 * i)
        if t == 'repl_optional':                # its halves fail in one run
            for part in '12':
                run(f'{t}-{part}', [sys.executable, f'tests/{t}.py', './mumps', port],
                    {'PART': part})
        elif t != 'dgp_version':
            script(t, './mumps', port)
        elif STABLE:
            script(t, './mumps', STABLE, port)
        else:
            skip(t, 'STABLE is not set')

# ----------------------------------------------------------- TXCHECK binary
if wanted(['database-txstamp']) and build('txcheck', f'{EXTRA} -DMV1_TXCHECK', LIBS, 'mumps'):
    script('database-txstamp', env={'MUMPS_BIN': './mumps'})

# leave a usable binary behind
build('final', EXTRA, LIBS, 'mumps')

count = {s: sum(r == s for _, r in results) for s in ('ok', 'FAIL', 'SKIP')}
print(f"\n{count['ok']} ok, {count['FAIL']} failed, {count['SKIP']} skipped; logs in {LOGS}")
for name, r in results:
    if r == 'FAIL':
        print(f'  FAIL {name}')
sys.exit(1 if count['FAIL'] else 0)
