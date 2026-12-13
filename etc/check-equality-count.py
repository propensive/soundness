#!/usr/bin/env python3
"""Ratchet on universal equality and hashing, while they are drained into `Discernible`.

Counts, per file, what the migration to typeclass equality removes: the calls which ask for
the universal comparison or hash by name, the hashes read as members, the `equals` and
`hashCode` a class overrides, `CanEqual`, the hash collections of the standard library and of
Java, the accumulator which edits an immutable map one key at a time, the universal instance
asked for by name outside Proscenium, and reference identity (`Universal.eq`). A file may never
gain more of any of them than `etc/equality-baseline.tsv` records; when a change removes
some, run with `--update` to lower the baseline and lock the improvement in.

Per-file rather than aggregate, so a file that regresses is caught even when another
improves by the same amount. Strings and comments are stripped before counting.

  python3 etc/check-equality-count.py            # the gate
  python3 etc/check-equality-count.py --totals   # the gauge, and the modules not yet flagged
  python3 etc/check-equality-count.py --update   # lower (or seed) the baseline
"""

import re, glob, sys, os

SETS = ['lib/*/src/*', 'src/*']

COLUMNS = [
  ('universalEqual', r'\bUniversal\.equals?\('),
  ('universalHash',  r'\bUniversal\.hash(?:Code)?\('),
  ('hashMember',     r'(?<!Universal)\.hashCode\b|\.##'),
  ('override',       r'\boverride\s+def\s+(?:equals|hashCode)\b'),
  ('canEqual',       r'\bCanEqual\b'),
  ('hashCollection', r'\b(?:HashMap|HashSet|LinkedHashMap|LinkedHashSet|TrieMap|ConcurrentHashMap'
                     r'|IdentityHashMap|WeakHashMap)\b'),
  ('accumulator',    r'\b(\w+)\s*=\s*\1\.define\('),
  # The universal instance asked for by name, past the strict setting, which a module would
  # otherwise be refused: an escape which no fallback list records. Proscenium defines it.
  ('universalGiven', r'\bEquatable\.Universal\b|\bDiscernible\.fallback\b'),
  # Reference identity, which is an operation of its own and not equality: counted so that a
  # comparison which wants a type's instance does not drift into it unseen.
  ('identity',       r'\bUniversal\.eq\('),
]

# Columns not counted inside the library which defines what they name.
OWNED = {'universalGiven': 'lib/proscenium/'}

BASELINE = 'etc/equality-baseline.tsv'

STRIP = [
  (re.compile(r'"""(?:.|\n)*?"""'), '""'),
  (re.compile(r'"(?:[^"\\\n]|\\.)*"'), '""'),
  (re.compile(r'/\*(?:.|\n)*?\*/'), ''),
  (re.compile(r'//[^\n]*'), ''),
]


def code(source):
  for pattern, replacement in STRIP: source = pattern.sub(replacement, source)
  return source


def sources():
  for pattern in SETS:
    for path in sorted(glob.glob(pattern+'/**/*.scala', recursive=True)): yield path


def counts(path):
  text = code(open(path).read())
  return {name: 0 if path.startswith(OWNED.get(name, '\0')) else len(re.findall(pattern, text))
          for name, pattern in COLUMNS}


def baseline():
  if not os.path.exists(BASELINE): return {}
  rows = {}
  for line in open(BASELINE):
    if line.startswith('#') or not line.strip(): continue
    fields = line.rstrip('\n').split('\t')
    rows[fields[0]] = dict(zip((name for name, _ in COLUMNS), map(int, fields[1:])))
  return rows


def write(current):
  with open(BASELINE, 'w') as file:
    file.write('# '+'\t'.join(['path']+[name for name, _ in COLUMNS])+'\n')
    for path in sorted(current):
      row = current[path]
      if not any(row.values()): continue
      file.write('\t'.join([path]+[str(row[name]) for name, _ in COLUMNS])+'\n')


def exempt():
  """The modules `build.mill` still compiles with universal equality."""
  found = re.search(r'val universalEquality: Set\[String\] = Set\s*\((.*?)\n\n', open('build.mill').read(), re.S)
  return sorted(re.findall(r'"([^"]+)"', found.group(1))) if found else []


def fallback():
  """The modules `build.mill` still lets find the universal instance for a type with none."""
  found = re.search(r'val fallbackEquality: Set\[String\] = Set\s*\((.*?)\)\n\n', open('build.mill').read(), re.S)
  return sorted(re.findall(r'"([^"]+)"', found.group(1))) if found else []


def modules():
  """Every source set of every library, named as its module is: `lib/x/src/core` is `x.core`."""
  for path in sorted(glob.glob('lib/*/src/*')):
    if os.path.isdir(path):
      parts = path.split('/')
      yield f'{parts[1]}.{parts[3]}'


current = {path: counts(path) for path in sources()}
totals = {name: sum(row[name] for row in current.values()) for name, _ in COLUMNS}
gauge = '  '.join(f'{name} {totals[name]}' for name, _ in COLUMNS)

if '--totals' in sys.argv:
  print(gauge)
  off = exempt()
  benches = [name for name in modules() if name.endswith('.bench')]
  print(f'{len(off)} modules and {len(benches)} benchmark modules still have universal equality:')
  print('  '+' '.join(off))
  loose = fallback()
  tests = [name for name in loose if name.endswith('.test')]
  print(f'{len(loose) - len(tests)} modules and {len(tests)} test modules still find the universal instance '
        'for a type which has none:')
  print('  '+' '.join(loose))
  raise SystemExit(0)

if '--update' in sys.argv:
  write(current)
  print(f'wrote {BASELINE}: {gauge}')
  raise SystemExit(0)

recorded = baseline()
risen, fallen, unlisted = [], [], []

for path, row in current.items():
  if path not in recorded:
    if any(row.values()): unlisted.append(path)
    continue
  for name, _ in COLUMNS:
    was, now = recorded[path][name], row[name]
    if now > was: risen.append((path, name, was, now))
    elif now < was: fallen.append((path, name, was, now))

for path, name, was, now in risen:
  print(f'error: {path}: {name} rose from {was} to {now}', file=sys.stderr)

for path in unlisted:
  print(f'error: {path} is not in {BASELINE} but uses universal equality or hashing', file=sys.stderr)

if risen or unlisted:
  print('', file=sys.stderr)
  print('Compare by the type\'s `Discernible` instance, or — where the universal comparison is', file=sys.stderr)
  print(f'what is meant — raise its row in {BASELINE} and say why in the PR description.', file=sys.stderr)
  raise SystemExit(1)

if fallen:
  for path, name, was, now in fallen: print(f'equality ratchet: {path}: {name} {was} -> {now}')
  print(f'Run `python3 {sys.argv[0]} --update` to lock these in.')
else:
  print(f'equality ratchet: {gauge} (at baseline)')
