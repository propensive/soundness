#!/usr/bin/env python3
"""Finds the escapes a module compiles without (category 7, stale, of
`doc/standards/capabilities.md`).

Every escape in a target's sources is removed in a scratch copy, and the target is compiled
single-shot with the pinned compiler (`rep/toolchain.sh`; an incremental build gives false
results under capture checking). Each error puts back the escape nearest above it, and the
compile is repeated until it passes: what is still removed then is what the target compiles
without, all at once. The working tree is not touched unless `--apply` is given.

  python3 etc/sweep-escapes.py exegesis.core              # report
  python3 etc/sweep-escapes.py exegesis.core --apply      # and remove them in the sources
  python3 etc/sweep-escapes.py exegesis.core --kinds hatch,annotation

A removal is exactly the text which would be committed: the hatch's name (and the colon of a
colon argument) goes and its argument stays; an annotation goes; a cast or a wrapper leaves its
argument in parentheses. Only the casts which are escapes are tried, and nothing inside an inline
definition or a quote, which is checked where it expands and not here. Lines are never added or dropped, so an error's line is the source's.
A target which compiles is not the whole story: a public member whose inferred type has changed
can break a dependent module, so build everything (`mill soundness.all`, `benches.compile`, the
tests) before believing a result.
"""

import os, re, shutil, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
QUALIFIER = r'(?:(?:scala\.)?caps\.)?(?:unsafe\.)?'
TYPES = r'(?:\[[^\[\]]*(?:\[[^\[\]]*\][^\[\]]*)*\])?'

KINDS = {
  'hatch':      re.compile(QUALIFIER+r'\bunsafeAssume(?:Pure|Separate)\b'+TYPES+r'(?::[ ]?(?=\S|$))?'),
  'annotation': re.compile(r'@'+QUALIFIER+r'untrackedCaptures\b[ ]?'),
  'cast':       re.compile(r'\bUniversal\.cast'+r'\[[^\[\]]*(?:\[[^\[\]]*(?:\[[^\[\]]*\][^\[\]]*)*\][^\[\]]*)*\]'+r'(?=\()'),
  'wrapper':    re.compile(r'\bArray\.unsafe(?:Frozen|Jvm)\b'+TYPES+r'(?=\()'),
}

# An error further below an escape than this is not taken as proof that the escape is needed.
WINDOW = 12

# The casts which are escapes, as `etc/check-escape-count.py` counts them: to `AnyRef`, to a type
# with a capture set, to an array type and to a cursor's `Storage`. Any other cast is left alone.
# A cast which is not an escape is often what keeps a member of an opaque type from resolving
# to itself, and the code compiles without it and then never returns.
ARRAY = re.compile(r'^(?:scala\.)?Array\s*\[.*\]$|^(?:proscenium\.)?Data$')
STORAGE = re.compile(r'\.Storage$')


def escaping(cast):
  target = cast[cast.index('[')+1:-1].strip()
  return target == 'AnyRef' or '^' in target or bool(ARRAY.match(target)) or bool(STORAGE.search(target))


ERROR = re.compile(r'^-- (?:\[E\d+\] )?.*Error: (\S+?):(\d+):\d+')


def code(line):
  # The part of a line which is not a comment; strings are left, since a hatch's name in one is
  # rare enough to cost only a compile.
  return line.split('//', 1)[0]


# An escape in an inline definition or in a quote is checked where the code expands, with the
# captures of that place: compiling the definition says nothing of it. The enclosing lines are
# found by indentation.
EXPANDED = re.compile(r"\binline\b|'\s?[{\[]|\$\s?\{")


def expanded(lines, number):
  indent = len(lines[number]) - len(lines[number].lstrip())
  if EXPANDED.search(code(lines[number])): return True
  for index in range(number - 1, -1, -1):
    line = lines[index]
    if not line.strip(): continue
    depth = len(line) - len(line.lstrip())
    if depth < indent:
      indent = depth
      if EXPANDED.search(code(line)): return True
    if indent == 0: break
  return False


def sites(path, kinds):
  found = []
  lines = open(path).read().split('\n')
  for number, line in enumerate(lines):
    for kind in kinds:
      for match in KINDS[kind].finditer(code(line)):
        if kind == 'cast' and not escaping(match.group(0)): continue
        if expanded(lines, number): continue
        found.append((path, number, match.start(), match.end(), kind, match.group(0).strip()))
  return found


def rewrite(path, removed):
  lines = open(path).read().split('\n')
  for _, number, start, end, _, _ in sorted(removed, key=lambda site: (site[1], -site[2])):
    lines[number] = lines[number][:start]+lines[number][end:]
  return '\n'.join(lines)


def compile(target, sources, removed, scratch):
  probe = f'{ROOT}/rep/_probe/{target.replace(".", "_", 1)}'
  shutil.rmtree(f'{scratch}/src', ignore_errors=True)
  shutil.rmtree(f'{scratch}/out', ignore_errors=True)
  os.makedirs(f'{scratch}/out')
  by_path = {}
  for site in removed: by_path.setdefault(site[0], []).append(site)
  copies = {}
  for path, group in by_path.items():
    copy = f'{scratch}/src/{os.path.relpath(path, ROOT)}'
    os.makedirs(os.path.dirname(copy), exist_ok=True)
    open(copy, 'w').write(rewrite(path, group))
    copies[copy] = path

  mapped = {original: copy for copy, original in copies.items()}
  options = open(f'{probe}/opts.txt').read().splitlines()
  classpath = open(f'{probe}/cp.txt').read().strip()
  arguments = options+['-classpath', classpath, '-d', f'{scratch}/out']+[mapped.get(s, s) for s in sources]
  with open(f'{scratch}/args.txt', 'w') as file:
    file.write('\n'.join('"%s"' % a.replace('"', '\\"') for a in arguments)+'\n')

  # Only the options captured from Mill: `REP_STOCK` keeps `toolchain.sh` from adding the build's
  # default `-Z` flags to a module which is compiled without some of them.
  environment = dict(os.environ, REP_STOCK='1')
  result = subprocess.run([f'{ROOT}/rep/toolchain.sh', f'@{scratch}/args.txt'], capture_output=True, text=True, cwd=ROOT, env=environment)
  log = re.sub(r'\x1b\[[0-9;]*m', '', result.stdout+result.stderr)
  errors = []
  for line in log.split('\n'):
    match = ERROR.match(line)
    if match:
      path = match.group(1)
      if not os.path.isabs(path): path = os.path.join(ROOT, path)
      errors.append((copies.get(path, path), int(match.group(2)) - 1))
  return result.returncode == 0, errors, log


def main():
  arguments = [a for a in sys.argv[1:] if not a.startswith('--')]
  if len(arguments) != 1: raise SystemExit(__doc__)
  target = arguments[0]
  kinds = list(KINDS)
  if '--kinds' in sys.argv: kinds = sys.argv[sys.argv.index('--kinds')+1].split(',')
  if '--kinds' in sys.argv: arguments = [a for a in arguments if a != ','.join(kinds)]
  probe = f'{ROOT}/rep/_probe/{target.replace(".", "_", 1)}'

  if not os.path.exists(f'{probe}/cp.txt'):
    os.makedirs(probe, exist_ok=True)
    subprocess.run([f'{ROOT}/rep/capture-core-classpath.sh', f'_probe/{target.replace(".", "_", 1)}', target],
                   cwd=ROOT, capture_output=True)

  if not os.path.exists(f'{probe}/cp.txt'): raise SystemExit(f'{target}: the classpath could not be captured')
  sources = [s for s in open(f'{probe}/src.txt').read().splitlines() if s.endswith('.scala') or s.endswith('.java')]
  every = [site for source in sources if source.endswith('.scala') for site in sites(source, kinds)]
  if not every:
    print(f'{target}: no escapes')
    return

  scratch = tempfile.mkdtemp(prefix='sweep-')
  try:
    passed, errors, log = compile(target, sources, [], scratch)
    if not passed:
      print(f'{target}: does not compile as it stands ({len(errors)} errors)')
      print('\n'.join(log.split('\n')[:20]))
      raise SystemExit(2)

    # Two passes. An error puts back the escape nearest above it, which is a guess when that
    # escape is far away: those put back on a guess are tried once more together, after the
    # escapes which were certainly needed have gone back.
    removed, doubtful, rounds = list(every), [], 0
    for attempt in (1, 2):
      while removed:
        rounds += 1
        passed, errors, log = compile(target, sources, removed, scratch)
        if passed: break
        restore, guessed = set(), set()
        for path, number in errors:
          above = [s for s in removed if s[0] == path and s[1] <= number]
          near = [s for s in removed if s[0] == path and number < s[1] <= number+2]
          if above:
            line = max(s[1] for s in above)
            chosen = [s for s in above if s[1] == line]
            restore.update(chosen)
            if number - line > WINDOW: guessed.update(chosen)
          restore.update(near)

        if not restore:
          # The errors are in files with nothing left removed, or name no file at all: the
          # cause is not local, so put back those in the files which have errors, or failing
          # that half of what is left.
          files = {path for path, _ in errors}
          restore = {s for s in removed if s[0] in files} or set(removed[len(removed)//2:])
          guessed.update(restore)

        removed = [s for s in removed if s not in restore]
        doubtful += [s for s in guessed if s not in doubtful]
        print(f'{target}: round {rounds}: {len(errors)} errors, {len(restore)} put back '
              f'({len(guessed)} on a guess), {len(removed)} still removed', file=sys.stderr)

      if attempt == 2 or not doubtful: break
      removed, doubtful = removed+doubtful, []

    print(f'{target}: {len(removed)} of {len(every)} escapes are not needed ({rounds} rounds)')
    for path, number, _, _, kind, text in removed:
      print(f'  {os.path.relpath(path, ROOT)}:{number+1}  {kind}  {text}')

    if '--apply' in sys.argv:
      by_path = {}
      for site in removed: by_path.setdefault(site[0], []).append(site)
      for path, group in by_path.items(): open(path, 'w').write(rewrite(path, group))
  finally:
    shutil.rmtree(scratch, ignore_errors=True)


main()
