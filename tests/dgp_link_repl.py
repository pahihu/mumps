#!/usr/bin/env python3
"""Cascaded replication with the DGP link on and off.
Usage: tests/dgp_link_repl.py [./mumps] [baseport]
A and S replicate to each other, S also to R, all CASCADED. C mounts S."""
import os, re, subprocess, sys, tempfile, time

M = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else './mumps')
BASE = int(sys.argv[2]) if len(sys.argv) > 2 else 9700
D = tempfile.mkdtemp(prefix='dgprep')
ENV = {'A': 1, 'S': 2, 'R': 3, 'C': 4}
PORT = {e: BASE + 20 * i for i, e in enumerate(ENV)}
REM = '^["MGR","REM"]'
failed = []

def m(env, *lines, to=30):
    try:
        p = subprocess.run([M, f'{D}/{env}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                           capture_output=True, text=True, errors='replace', timeout=to)
    except subprocess.TimeoutExpired:
        return 'TIMEOUT'
    return re.sub(r'M> ?\n?', '', p.stdout + p.stderr).strip().replace('\n', ' / ')

def check(name, got, want):
    ok = got == want
    print(('PASS  ' if ok else 'FAIL  ') + name + ('' if ok else f'\n      want {want!r}\n      got  {got!r}'), flush=True)
    if not ok:
        failed.append(name)

def replica(src, n, dst):
    m(src, f'S ^$SYSTEM("REPLICA",{n},"CASCADED")=1',
      f'S ^$SYSTEM("REPLICA",{n},"CONNECTION")="tcp://127.0.0.1:{PORT[dst]}"',
      f'S ^$SYSTEM("REPLICA",{n},"ENABLED")=1')

def has(name):
    """Which of A, S, R have the global."""
    return ''.join(e for e in 'ASR' if m(e, f'W $D({name})') != '0')

try:
    for e, sysid in ENV.items():
        subprocess.run([M, '-v', 'DBV', '-b', '4', '-s', '4000', e], cwd=D, stdout=subprocess.DEVNULL)
        subprocess.run([M, '-j', '20', '-i', str(sysid), '-n', '3', '-u', 'tcp://127.0.0.1',
                        '-p', str(PORT[e]), e], cwd=D,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    time.sleep(10)
    for e in 'ASR':
        m(e, f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{D}/{e}.jrn"',
          'S ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=1', 'S ^$G("$GLOBAL","JOURNAL")=1')
    replica('A', 1, 'S')
    replica('S', 1, 'A')
    replica('S', 2, 'R')
    m('C', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"',
      f'S ^$SYSTEM("VOL",2,"FILE")="tcp://127.0.0.1:{PORT["S"]}/DBV"')

    for on, how in ((0, 'direct'), (2, 'link')):
        for e in 'AC':
            m(e, f'S ^$SYSTEM("DGP_LINK")={on}')
        g = f'^t{how}'
        check(f'{how}: written on A, forwarded by S', m('A', f'S {g}a=1 W 1') + ' ' + has(f'{g}a'), '1 ASR')
        check(f'{how}: written on S, sent to both', m('S', f'S {g}s=1 W 1') + ' ' + has(f'{g}s'), '1 ASR')
        r = m('C', f'S {REM}t{how}c=1 W {REM}t{how}c')
        check(f'{how}: written by a remote client, stays on S', r + ' ' + has(f'{g}c'), '1 S')
        r = m('C', f'K {REM}t{how}a W $D({REM}t{how}a)')
        check(f'{how}: KILL by a remote client, stays on S', r + ' ' + has(f'{g}a'), '0 AR')
        m('A', f'K {g}s')
        check(f'{how}: KILL on A, forwarded by S', has(f'{g}s'), '')
finally:
    for e in reversed(ENV):                      # client first: it unlocks
        m(e, 'K ^$J')
    print(f'environments left in {D}')
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
