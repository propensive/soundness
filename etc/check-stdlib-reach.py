#!/usr/bin/env python3
"""Ratchet on the calls which link large parts of the Java standard library (#2815).

The Scala.js and Scala Native linkers keep only what a program reaches, and one call can
reach a great deal: a `String.replaceAll`, a `split` with a pattern or a `matches` links
the whole of `java.util.regex`; naming a `Charset`, or a `getBytes` or `new String` which
takes one, links the charset codecs (`anticipation.Strings` has what to call instead); a
`BigDecimal` links `java.math`; a `String.format` or an `f""` links the formatter, and with it
both patterns and big numbers; and an immutable `Set`, `Map` or `Vector` of the
standard library links the hash tries or the vector, and much of the collections beneath.
`Double.parseDouble` is not counted: on Scala.js it uses the engine's own `RegExp`, which
costs under 2 KB.

Counts those calls per file in the library cores. A file may never gain more of any of
them than `etc/stdlib-reach-baseline.tsv` records; when a change removes some, run with
`--update` to lower the baseline and keep the improvement. `--totals` prints the gauge.

This is the queue of what is left; `etc/check-link-size.py` measures what a linked program
actually reaches, and is how a call which matters is found.
"""

import re, glob, sys, os

SETS = ['lib/*/src/core', 'lib/*/src/core-portable']

COLUMNS = [
  ('regex',   r'java\.util\.regex|scala\.util\.matching|\bjur\.|\.replaceAll\(|\.replaceFirst\('
              r'|\.split\(""|\.matches\(""|\bPrimitive\.(?:split|matches)\(|""\.r\b'),
  ('charset', r'java\.nio\.charset|\bjnc\.|\.getBytes\b|new String\('),
  ('bignum',  r'java\.math\b|\bBigDecimal\b|\bBigInteger\b|\bBigInt\b'),
  ('format',  r'\bString\.format\(|\.formatted\(|\.format\(""|(?<![\w])f""'),
  ('trie',    r'\bimmutable\.(?:Set|Map|HashSet|HashMap|Vector|Queue|SortedMap|SortedSet|TreeMap)\b'
              r'|\bscala\.(?:Vector|Set|Map)\b'),
]

BASELINE = 'etc/stdlib-reach-baseline.tsv'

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
    for path in sorted(glob.glob(pattern+'/*.scala')): yield path


def counts(path):
  text = code(open(path).read())
  return {name: len(re.findall(pattern, text)) for name, pattern in COLUMNS}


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


current = {path: counts(path) for path in sources()}
totals = {name: sum(row[name] for row in current.values()) for name, _ in COLUMNS}
gauge = '  '.join(f'{name} {totals[name]}' for name, _ in COLUMNS)

if '--totals' in sys.argv:
  print(gauge)
  raise SystemExit(0)

if '--update' in sys.argv:
  write(current)
  print(f'wrote {BASELINE}: {gauge}')
  raise SystemExit(0)

recorded = baseline()
empty = {name: 0 for name, _ in COLUMNS}
risen, fallen = [], []

for path, row in current.items():
  for name, _ in COLUMNS:
    was, now = recorded.get(path, empty)[name], row[name]
    if now > was: risen.append((path, name, was, now))
    elif now < was: fallen.append((path, name, was, now))

for path, name, was, now in risen:
  print(f'error: {path}: {name} rose from {was} to {now}', file=sys.stderr)

if risen:
  print('Each of these calls links a large part of the Java standard library into a Scala.js '
        'or Scala Native program (#2815); see etc/check-stdlib-reach.py.', file=sys.stderr)
  raise SystemExit(1)

for path, name, was, now in fallen: print(f'stdlib reach: {path}: {name} {was} -> {now}')
if fallen: print('Run `python3 etc/check-stdlib-reach.py --update` to lock these in.')
print(f'stdlib reach: {gauge}'+('' if fallen else ' (at baseline)'))
