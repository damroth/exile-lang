#!/usr/bin/env python3
"""measure.py [--to FILE] CMD.. - run CMD and write one line,
`measure: rc R seconds S cpu_seconds C others_cpu_seconds O peak_rss_kb K
peak_vm_kb V`, to FILE
(appended) or to stderr after everything CMD printed:
  R - CMD's status, which is also measure.py's;
  S - its wall time, which a neighbour on the machine stretches;
  C - its CPU time, user and system (ru_utime + ru_stime of the same wait4),
      which a neighbour stretches too (shared memory bandwidth, a lower turbo
      clock with more cores busy);
  O - the CPU time every OTHER process on the machine used while CMD ran:
      the busy jiffies of /proc/stat (host-wide, in a container too) less C
      and less measure.py's own - how far from quiet the machine was;
  K - the peak RESIDENT set of CMD and whatever it waited for, from the
      rusage wait4 returns for CMD's pid alone (kB) - not RUSAGE_CHILDREN,
      which a shell that execs its last command hands down from the
      commands before it;
  V - the peak VIRTUAL size (VmPeak, kB) over CMD and its descendants, read
      from /proc every 0.05 s - the quantity a `ulimit -v` cap bounds.
The CI image has no /usr/bin/time; python3 is there for capture.py."""
import os, subprocess, sys, time

args = sys.argv[1:]
to = None
if args[:1] == ['--to']:
    to, args = args[1], args[2:]
if not args:
    sys.exit('measure: no command')

def tree_vm(root):
    kids = {}
    for d in os.listdir('/proc'):
        if not d.isdigit(): continue
        try:
            ppid = int(open('/proc/%s/stat' % d).read().rsplit(')', 1)[1].split()[1])
        except (OSError, IndexError, ValueError):
            continue
        kids.setdefault(ppid, []).append(int(d))
    peak, todo = 0, [root]
    while todo:
        p = todo.pop()
        todo += kids.get(p, [])
        try:
            for l in open('/proc/%d/status' % p):
                if l.startswith('VmPeak:'): peak = max(peak, int(l.split()[1]))
        except OSError:
            pass
    return peak

def busy():
    v = [int(x) for x in open('/proc/stat').readline().split()[1:]]
    return (v[0] + v[1] + v[2] + v[5] + v[6] + v[7]) / os.sysconf('SC_CLK_TCK')

b0, me0 = busy(), os.times()
t0 = time.time()
child = subprocess.Popen(args)
vm = 0
while True:
    pid, status, ru = os.wait4(child.pid, os.WNOHANG)
    if pid == child.pid: break
    vm = max(vm, tree_vm(child.pid))
    time.sleep(0.05)
seconds = time.time() - t0
b1, me1 = busy(), os.times()
cpu = ru.ru_utime + ru.ru_stime
others = max(0.0, (b1 - b0) - cpu - ((me1.user - me0.user) + (me1.system - me0.system)))
rc = os.WEXITSTATUS(status) if os.WIFEXITED(status) else -os.WTERMSIG(status)
child.returncode = rc
rss = ru.ru_maxrss
line = 'measure: rc %d seconds %.1f cpu_seconds %.1f others_cpu_seconds %.1f peak_rss_kb %d peak_vm_kb %d' % (rc, seconds, cpu, others, rss, vm)
if to:
    with open(to, 'a') as f: f.write(line + '\n')
else:
    print(line, file=sys.stderr)
sys.exit(rc if rc >= 0 else 128 - rc)
