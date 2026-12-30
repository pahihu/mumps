#!/usr/bin/env python3
"""Server side of the DGP benchmark.  Run it on the server machine, then run
dgp_link_bench_client.py as it says.  Ctrl-C stops the server.

The network daemons listen on PORT .. PORT+daemons-1.  Use a trusted network
only: DGP has no authentication."""
import argparse, glob, os, shutil, signal, socket, subprocess, sys, tempfile, time

ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawTextHelpFormatter)
ap.add_argument('--mumps', default='./mumps')
ap.add_argument('--port', type=int, default=9600)
ap.add_argument('--daemons', type=int, default=4)
ap.add_argument('--listen', default='*', help='TCP address to listen on')
ap.add_argument('--ipc', action='store_true', help='Unix sockets; client on this host')
ap.add_argument('--logs', default='/tmp/dgp_server_logs',
                help='where to keep the logs of the daemons')
a = ap.parse_args()

M = os.path.abspath(a.mumps)
D = tempfile.mkdtemp(prefix='dgpsrv')
url = f'ipc://{D}/s' if a.ipc else f'tcp://{a.listen}'

def m(*lines):
    return subprocess.run([M, f'{D}/S'], input=''.join(x + '\n' for x in lines) + 'H\n',
                          capture_output=True, text=True, timeout=60)

def stop(*_):
    raise KeyboardInterrupt

signal.signal(signal.SIGTERM, stop)
signal.signal(signal.SIGHUP, stop)              # eg. the ssh session ends
started = False
try:
    subprocess.run([M, '-v', 'DBV', '-b', '64', '-s', '1000', 'S'], cwd=D, check=True,
                   stdout=subprocess.DEVNULL)
    subprocess.run([M, '-j', '20', '-g', '64', '-r', '16', '-i', '2', '-n', str(a.daemons),
                    '-u', url, '-p', str(a.port), 'S'], cwd=D, check=True,
                   stdout=subprocess.DEVNULL)
    started = True
    time.sleep(5)
    if 'ok' not in m('W "ok"').stdout:
        sys.exit('the server environment did not start')
    host = url if a.ipc else f'tcp://{socket.gethostname()}'
    print(f'server is running in {D}\non the client:\n'
          f'  tests/dgp_link_bench_client.py {host} --port {a.port} --daemons {a.daemons}\n'
          '(use the server\'s IP address if its name does not resolve)\nCtrl-C to stop', flush=True)
    while True:
        signal.pause()
except KeyboardInterrupt:
    print()
finally:
    if started:
        m('K ^$J')
        time.sleep(3)           # the daemons write while they stop
    logs = glob.glob(f'{D}/*.log')
    if logs:
        try:
            os.makedirs(a.logs, exist_ok=True)
            kept = tempfile.mkdtemp(prefix=time.strftime('%Y%m%d-%H%M%S-'), dir=a.logs)
            for f in logs:
                shutil.copy(f, kept)
            print(f'logs of the daemons: {kept}')
        except OSError as e:
            print(f'cannot copy the logs of the daemons: {e}')
    shutil.rmtree(D, ignore_errors=True)
