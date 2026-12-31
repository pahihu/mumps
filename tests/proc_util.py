"""Process and shared memory helpers of the DGP tests, for Linux (/proc) and
macOS/BSD (ps, lsof, ipcs)."""
import getpass, os, subprocess, time

def _lsof(*args):
    return subprocess.run(['lsof', '-w'] + list(args), capture_output=True,
                          text=True).stdout.split('\n')

def env_procs(directory, env, prog=None):
    """[(pid, argv)] of the processes of environment env started in directory."""
    directory = os.path.realpath(directory)
    res = []
    if os.path.isdir('/proc/self'):
        import glob
        for f in glob.glob('/proc/[0-9]*'):
            try:
                argv = open(f + '/cmdline', 'rb').read().split(b'\0')
                if os.readlink(f + '/cwd') == directory and argv[-2] == env.encode():
                    res.append((int(f[6:]), argv))
            except (OSError, IndexError):
                pass
        return res
    ps = subprocess.run(['ps', '-axww', '-o', 'pid=,args='], capture_output=True,
                        text=True).stdout
    for line in ps.splitlines():
        pid, _, args = line.strip().partition(' ')
        argv = args.split()
        if not pid.isdigit() or not argv or argv[-1] != env:
            continue
        if prog and os.path.basename(argv[0]) != os.path.basename(prog):
            continue
        cwd = [l[1:] for l in _lsof('-a', '-p', pid, '-d', 'cwd', '-Fn') if l[:1] == 'n']
        if cwd and os.path.realpath(cwd[0]) == directory:
            res.append((int(pid), [a.encode() for a in argv]))
    return res

def file_user(path):
    """pid of a process which has path open (the DGP link has dgplink.log), or None."""
    path = os.path.realpath(path)
    if os.path.isdir('/proc/self'):
        import glob
        for f in glob.glob('/proc/[0-9]*'):
            try:
                if os.readlink(f + '/fd/2') == path:
                    return int(f[6:])
            except OSError:
                pass
        return None
    for l in _lsof('-t', '--', path):
        if l.strip().isdigit():
            return int(l)
    return None

def segments():
    """Number of shared memory segments."""
    if os.path.exists('/proc/sysvipc/shm'):
        return len(open('/proc/sysvipc/shm').read().splitlines()) - 1
    return len(subprocess.run(['ipcs', '-m'], capture_output=True,
                              text=True).stdout.splitlines())

def remove_unattached_ipc():
    """Remove shared memory (and the semaphores of the same key) which no process
    uses, as left by a kill -9."""
    if os.path.exists('/proc/sysvipc/shm'):
        out = subprocess.run(['ipcs', '-m'], capture_output=True, text=True).stdout
        for line in out.splitlines():
            f = line.split()
            if len(f) >= 6 and f[0].startswith('0x') and f[5] == '0':
                subprocess.run(['ipcrm', '-M', f[0], '-S', f[0]], capture_output=True)
        return
    out = subprocess.run(['ipcs', '-m', '-a'], capture_output=True, text=True).stdout
    for line in out.splitlines():                       # T ID KEY MODE OWNER GROUP
        f = line.split()                                # CREATOR CGROUP NATTCH ...
        if len(f) >= 9 and f[0] == 'm' and f[8] == '0':
            subprocess.run(['ipcrm', '-m', f[1]], capture_output=True)
            if f[2] != '0x00000000':
                subprocess.run(['ipcrm', '-S', f[2]], capture_output=True)


def ipc_ids():
    """The shared memory segments and semaphore sets of this user, as a set of
    (kind, id); kind is 'm' or 's'."""
    res, user = set(), getpass.getuser()
    for kind in 'ms':
        out = subprocess.run(['ipcs', '-' + kind], capture_output=True, text=True).stdout
        for line in out.splitlines():
            f = line.split()
            if len(f) >= 5 and f[0] == kind and f[4] == user and f[1].isdigit():
                res.add((kind, f[1]))                   # T ID KEY MODE OWNER (macOS)
            elif len(f) >= 3 and f[0].startswith('0x') and f[2] == user and f[1].isdigit():
                res.add((kind, f[1]))                   # KEY ID OWNER (Linux)
    return res

def stop_env(procs_of, wait=30):
    """Wait for the processes of an environment to end after its shutdown, then
    kill what is left. procs_of() returns [(pid, argv)]."""
    end = time.time() + wait
    while procs_of() and time.time() < end:
        time.sleep(0.5)
    for pid, _ in procs_of():
        try:
            os.kill(pid, 9)
        except OSError:
            pass

def remove_ipc_since(before):
    """Remove the IPC objects which were not there in the snapshot before."""
    for kind, ident in sorted(ipc_ids() - before):
        subprocess.run(['ipcrm', '-' + kind, ident], capture_output=True)
