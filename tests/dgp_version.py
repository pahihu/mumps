#!/usr/bin/env python3
"""A stable-branch DGP and this one must refuse each other with an error.
Usage: tests/dgp_version.py ./mumps /path/to/stable/mumps [baseport]"""
import os, re, subprocess, sys, tempfile, time

BIN = {'new': os.path.abspath(sys.argv[1]), 'old': os.path.abspath(sys.argv[2])}
BASE = int(sys.argv[3]) if len(sys.argv) > 3 else 9200
failed = []

def check(name, ok, got):
    print(('PASS  ' if ok else 'FAIL  ') + name + ('' if ok else f'\n      got {got!r}'), flush=True)
    if not ok:
        failed.append(name)

def pair(cv, sv, port):
    """Client and server environments of the given versions."""
    d = tempfile.mkdtemp(prefix='dgpver')
    ver = {'C': cv, 'S': sv}

    def m(e, *lines, to=40):
        try:
            p = subprocess.run([BIN[ver[e]], f'{d}/{e}'], input=''.join(x + '\n' for x in lines) + 'H\n',
                               capture_output=True, text=True, errors='replace', timeout=to)
        except subprocess.TimeoutExpired:
            return 'TIMEOUT'
        return re.sub(r'M> ?\n?', '', p.stdout + p.stderr).strip().replace('\n', ' / ')

    for i, e in enumerate('CS'):
        subprocess.run([BIN[ver[e]], '-v', 'DBV', '-b', '4', '-s', '1000', e], cwd=d, stdout=subprocess.DEVNULL)
        subprocess.run([BIN[ver[e]], '-j', '10', '-i', str(i + 1), '-n', '1', '-u', 'tcp://127.0.0.1',
                        '-p', str(port + 10 * i), e], cwd=d, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    time.sleep(10)
    return m, d, f'tcp://127.0.0.1:{port + 10}'

def shutdown(m):
    for e in 'CS':
        m(e, 'K ^$J', to=90)

# what the client must report: a stable client has no text for Z97
WANT = {('old', 'new'): 'Z82', ('new', 'old'): 'Z97', ('new', 'new'): None, ('old', 'old'): None}
port = BASE
for (cv, sv), want in WANT.items():
    print(f'--- {cv} client, {sv} server')
    m, d, url = pair(cv, sv, port)
    port += 20
    try:
        m('S', 'S ^a="there"')
        # setting FILE mounts, so this is where a mismatch is reported
        r = m('C', 'S ^$SYSTEM("VOL",2,"LOCAL_NAME")="REM"', f'S ^$SYSTEM("VOL",2,"FILE")="{url}/DBV"')
        if want:
            check('mount is refused with ' + want, want in r, r)
        r = m('C', 'W ^["MGR","REM"]a')
        check('read', ('$ECODE' in r) if want else r == 'there', r)
        r = m('C', 'S ^["MGR","REM"]b=1 W "stored"')
        check('write', ('$ECODE' in r) if want else r == 'stored', r)
        r = m('S', 'W $D(^b)')
        check('  as seen on the server', r == ('0' if want else '1'), r)
    finally:
        shutdown(m)

    print(f'--- {cv} primary, {sv} replica')
    m, d, url = pair(cv, sv, port)
    port += 20
    try:
        for e in 'CS':
            m(e, f'S ^$SYSTEM("VOL",1,"JOURNAL_FILE")="{d}/{e}.jrn"',
              'S ^$SYSTEM("VOL",1,"JOURNAL_REQUESTED")=1', 'S ^$G("$GLOBAL","JOURNAL")=1')
        connect = f'S ^$SYSTEM("REPLICA",1,"CONNECTION")="{url}"'
        if cv == 'old':                 # the type is set before the connection
            r = m('C', 'S ^$SYSTEM("REPLICA",1,"TYPE")="mandatory"', connect)
        else:
            r = m('C', connect, 'S ^$SYSTEM("REPLICA",1,"ENABLED")=1')
        # stable does not replicate the SET which creates a global
        r += ' / ' + m('C', 'S ^r(0)=0', 'S ^r=1 W "stored"')
        got = m('S', 'W "v:",$G(^r)')
        if want:
            check('the update is not applied', got == 'v:', (r, got))
            # stable reports any replica error as Z88
            code = 'Z88' if cv == 'old' else want
            check('the primary gets ' + code, code in r, r)
        else:
            check('the update is replicated', got == 'v:1', (r, got))
    finally:
        shutdown(m)
print(f'{len(failed)} failed')
sys.exit(1 if failed else 0)
