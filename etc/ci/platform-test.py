#!/usr/bin/env python3
"""Runs the suites on a platform which is not the JVM:  etc/ci/platform-test.py <platform> [options] [terms...]

  js        Scala.js, under Node
  wasi      a WebAssembly component of Scala.js's, under wasmtime
  native    Scala Native, as an executable of this machine
  android   the JVM's classes dexed into an APK, on the device or emulator `adb` reaches

Fury builds one program of every suite for the platform (`suites/<platform>` in build.tel). It
is first asked which suites it has, and then each is run in a process of its own, so that a
suite which crashes its runtime, or never ends, costs that suite and not the run. Whatever a
suite prints is kept in out/platform-tests/<platform>/<suite>.log, and a line is printed for
each. The status is 0 if every suite passed, and 1 otherwise.

  --only <suite>     run this suite alone (its full name, as `abacist.Tests`); may be repeated
  --timeout <secs>   how long one suite may run before it is stopped (300)
  --no-build         run what the last build made, without building
  --list             name the suites the program has, and run none
  --fume             have fume run the program's suites, in place of this script: the run is
                     shown as it happens, recorded, and on fume's dashboard, as the JVM's are;
                     `--timeout` is then how long the whole run may take, and there is none
                     unless it is given

The terms are a selection, as `fume run` takes one, and are given to each suite.
"""
import os, platform, re, shutil, subprocess, sys, time, zipfile

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
DEVICE = '/data/local/tmp/soundness-suites.apk'

# wasmtime needs the proposals a component of Scala.js's uses, and must offer every interface
# the component's world imports, whether or not a suite touches it.
WASMTIME = ['wasmtime', 'run', '-W', 'function-references,gc,exceptions', '-S', 'http', '-S', 'inherit-network']

def machine():
  system = {'Darwin': 'darwin', 'Linux': 'linux'}.get(platform.system())
  processor = {'arm64': 'arm64', 'aarch64': 'arm64', 'x86_64': 'amd64', 'AMD64': 'amd64'}.get(platform.machine())
  if not system or not processor: sys.exit(f'platform-test: no executable is linked for {platform.system()} on {platform.machine()}')
  return f'{system}-{processor}'

# Each platform's module of build.tel, the universe it is built for, and its artifact.
def target(name):
  if name == 'js': return 'suites/js', 'sjsir', 'suites.js'
  if name == 'wasi': return 'suites/wasi', 'sjsir', 'suites.wasm'
  if name == 'native': return 'suites/native', 'nir', f'{machine()}/suites'
  if name == 'android': return 'suites/android', 'jvm', 'suites.apk'
  sys.exit(f'platform-test: {name} is not a platform: js, wasi, native or android')

def plain(text): return re.sub(r'\x1b\][^\x1b]*\x1b\\|\x1b\[[0-9;]*m', '', text)

# Where Fury keeps what it makes of a module: beneath its universe, but for the JVM's.
def place(directory, module, universe):
  return os.path.join(directory, module) if universe == 'jvm' else os.path.join(directory, module, universe)

# Builds the artifact, and says where Fury put it. Fury's status is not relied on, since it is
# 5 when an artifact for another machine's platform was not made, as well as when this one's
# was not: the artifact is looked for where the build says it went.
def build(module, universe, artifact, fresh):
  if fresh:
    print(f'platform-test: fury build {module} --artifact {artifact}', flush=True)
    run = subprocess.run(['fury', 'build', module, '--artifact', artifact], cwd=ROOT, capture_output=True, text=True)
    output = plain(run.stdout + run.stderr)
    os.makedirs(os.path.join(ROOT, 'out', 'platform-tests'), exist_ok=True)
    open(os.path.join(ROOT, 'out', 'platform-tests', module.replace('/', '-') + '.build.log'), 'w').write(output)
    found = re.findall(r'into (/\S+)', output)
    if found:
      path = os.path.join(place(found[-1], module, universe), 'artifacts', artifact)
      if os.path.exists(path): return path
    failed = [line for line in output.split('\n') if '✗' in line or 'not built' in line or 'not made' in line]
    print('\n'.join(failed[:40]))
    sys.exit(f'platform-test: {module} was not built; see out/platform-tests/{module.replace("/", "-")}.build.log')
  log = os.path.join(ROOT, 'out', 'platform-tests', module.replace('/', '-') + '.build.log')
  found = re.findall(r'into (/\S+)', open(log).read()) if os.path.exists(log) else []
  path = os.path.join(place(found[-1], module, universe), 'artifacts', artifact) if found else ''
  if not os.path.exists(path): sys.exit(f'platform-test: nothing has been built for {module}; run without --no-build')
  return path

def need(command, why):
  if not shutil.which(command): sys.exit(f'platform-test: {command} is not on the path, and {why}')

# The command which runs the program with these arguments.
def command(name, path, arguments):
  if name == 'js': return ['node', '--stack-size=4000', path] + arguments
  if name == 'native': return [path] + arguments
  if name == 'wasi': return WASMTIME + ['--env', 'SUITES_ARGUMENTS=' + '\n'.join(arguments), path]
  quoted = ' '.join("'" + argument.replace("'", "'\\''") + "'" for argument in arguments)
  return ['adb', 'shell', f'CLASSPATH={DEVICE} app_process /data/local/tmp platformtests.Main {quoted}']

# What runs the program on the device, for a host which gives it arguments as any program is
# given them. `adb shell` hands its words to the device's shell as one line, which would split
# a term at its spaces and expand its globs, so each argument is quoted for that shell. `-T`
# asks for no terminal: the frames arrive as they were written, apart from what is printed,
# and the status is the program's. Stopping `adb` leaves what it started running, so a signal
# stops that first.
WRAPPER = f"""#!/bin/sh
line=''
for argument in "$@"; do
  case $argument in *"'"*) echo "an argument with a quote in it cannot be given to the device" >&2; exit 2;; esac
  line="$line '$argument'"
done
adb shell -T "CLASSPATH={DEVICE} app_process /data/local/tmp platformtests.Main $line" &
child=$!
trap 'adb shell pkill -f platformtests.Main; kill $child 2>/dev/null' INT TERM
wait $child
"""

# The command which runs the program, for fume to add its own arguments to: `--suites`, or
# `--frames`, a suite and the selection. A component is given them on wasmtime's command line,
# and a device through a script which quotes them for it.
def program(name, path):
  if name == 'wasi': return WASMTIME + [path]

  if name == 'android':
    script = os.path.join(ROOT, 'out', 'platform-tests', 'android-suites')
    open(script, 'w').write(WRAPPER)
    os.chmod(script, 0o755)
    return [script]

  return command(name, path, [])

# One operand for `--program`: the words, each in quotes if it has a space in it.
def operand(words):
  for word in words:
    if "'" in word or '"' in word: sys.exit(f'platform-test: fume cannot be given a command with a quote in it: {word}')
  return ' '.join(f"'{word}'" if ' ' in word or not word else word for word in words)

def prepare(name, path):
  if name == 'js': need('node', 'runs the suites of Scala.js')
  if name == 'wasi': need('wasmtime', 'runs the WebAssembly component')
  if name == 'android':
    need('adb', 'reaches the device or emulator the suites run on')
    state = subprocess.run(['adb', 'get-state'], capture_output=True, text=True)
    if state.stdout.strip() != 'device': sys.exit('platform-test: adb reaches no device; start an emulator (`emulator -avd <name>`) or attach one')
    subprocess.run(['adb', 'push', resourced(path), DEVICE], check=True, capture_output=True)

# Fury's APK has the classes of every module, dexed, and none of their resources
# (propensive/fury#54), which a library reads through its class loader: the tables of Unicode,
# the Time Zone Database. The copy which is pushed has them added, from the classes of each
# module the program was compiled against. It is never installed, so nothing checks the
# signature this leaves stale.
def resourced(path):
  options = os.path.join(os.path.dirname(os.path.dirname(path)), 'options')
  lines = open(options).read().split('\n')
  classpath = lines[lines.index('-classpath') + 1].split(':') if '-classpath' in lines else []
  roots = [os.path.join(os.path.dirname(os.path.dirname(path)), 'classes')] + classpath
  copy = os.path.join(ROOT, 'out', 'platform-tests', 'suites-resourced.apk')
  shutil.copyfile(path, copy)

  with zipfile.ZipFile(copy, 'a', zipfile.ZIP_DEFLATED) as archive:
    present = set(archive.namelist())

    for root in roots:
      if os.path.isdir(root):
        for directory, _, files in os.walk(root):
          for file in files:
            name = os.path.relpath(os.path.join(directory, file), root)
            if not name.endswith(('.class', '.tasty', '.sjsir', '.nir')) and name not in present:
              present.add(name)
              archive.write(os.path.join(directory, file), name)
      elif root.endswith('.jar') and os.path.exists(root):
        with zipfile.ZipFile(root) as jar:
          for name in jar.namelist():
            if not name.endswith(('/', '.class', '.tasty')) and not name.startswith('META-INF/') and name not in present:
              present.add(name)
              archive.writestr(name, jar.read(name))

  return copy

def main():
  arguments = sys.argv[1:]
  if not arguments or arguments[0] in ('-h', '--help'): sys.exit(__doc__)
  name = arguments.pop(0)
  only, timeout, limited, fresh, listing, fume, terms = [], 300, False, True, False, False, []

  while arguments:
    argument = arguments.pop(0)
    if argument == '--only': only.append(arguments.pop(0))
    elif argument == '--timeout': timeout, limited = int(arguments.pop(0)), True
    elif argument == '--no-build': fresh = False
    elif argument == '--list': listing = True
    elif argument == '--fume': fume = True
    else: terms.append(argument)

  module, universe, artifact = target(name)
  path = build(module, universe, artifact, fresh)
  prepare(name, path)

  if fume:
    # `FUME` names another fume than the one on the path, as it does for `etc/doccheck.py`
    runner = os.environ.get('FUME', 'fume')
    need(runner, 'was asked to run the suites')
    if len(only) > 1: sys.exit('platform-test: fume runs one suite, or all of them: give --only once')
    chosen = ['--suite', only[0]] if only else []
    # fume's limit is on the whole run, where this script's is on each suite: none unless asked
    if limited: chosen += ['--timeout', str(timeout)]
    run = subprocess.run([runner, 'run', '--program', operand(program(name, path)), '--platform', name] + chosen + terms, cwd=ROOT)
    sys.exit(run.returncode)

  listed = subprocess.run(command(name, path, ['--suites']), capture_output=True, text=True, timeout=120)
  suites = [line.strip() for line in listed.stdout.split('\n') if re.fullmatch(r'[\w.$]+', line.strip())]

  if not suites:
    print(listed.stdout + listed.stderr)
    sys.exit(f'platform-test: the program for {name} named no suite')

  if listing:
    print('\n'.join(suites))
    return

  missing = [suite for suite in only if suite not in suites]
  if missing: sys.exit(f'platform-test: not among the suites for {name}: {", ".join(missing)}')
  if only: suites = only

  logs = os.path.join(ROOT, 'out', 'platform-tests', name)
  os.makedirs(logs, exist_ok=True)
  width = max(len(suite) for suite in suites)
  failed, passes, failures = [], 0, 0

  for suite in suites:
    started = time.time()

    try:
      run = subprocess.run(command(name, path, ['--suite', suite, '--diagnose=inspect,contrast'] + terms), capture_output=True, timeout=timeout)
      output = run.stdout.decode('utf-8', 'replace') + run.stderr.decode('utf-8', 'replace')
      status = run.returncode
    except subprocess.TimeoutExpired as expired:
      output = (expired.stdout or b'').decode('utf-8', 'replace') + (expired.stderr or b'').decode('utf-8', 'replace')
      status = None

    open(os.path.join(logs, suite + '.log'), 'w').write(output)
    # A line for each test, `[outcome] path`: an aspiration which is not yet met is no failure,
    # and neither is a suite with no tests, whose status is 1 for having nothing to show
    outcomes = re.findall(r'^\[([a-z-]+)\] ', output, re.M)
    passed = sum(1 for outcome in outcomes if outcome in ('pass', 'aspire-pass'))
    unpassed = sum(1 for outcome in outcomes if outcome in ('fail', 'throws', 'check-throws'))
    finished = re.search(r'^\d+ passed, \d+ failed\s*$', output, re.M)
    passes += passed; failures += unpassed
    elapsed = f'{time.time() - started:6.1f}s'

    if status is None: verdict = f'TIMEOUT  after {timeout}s'
    elif not finished: verdict = f'CRASH    status {status}, and no result'
    elif status in (0, 1) and unpassed == 0: verdict = f'pass     {passed} passed'
    elif status in (0, 1): verdict = f'FAIL     {unpassed} failed, {passed} passed'
    else: verdict = f'THREW    status {status}; {unpassed} failed, {passed} passed'

    if not verdict.startswith('pass'): failed.append(suite)
    print(f'{suite:<{width}}  {elapsed}  {verdict}', flush=True)

  print()
  print(f'platform-test: {name}: {len(suites) - len(failed)} of {len(suites)} suites passed; {passes} tests passed, {failures} failed')
  if failed: print(f'platform-test: not passed: {" ".join(failed)}; their output is in out/platform-tests/{name}')
  sys.exit(1 if failed else 0)

if __name__ == '__main__': main()
