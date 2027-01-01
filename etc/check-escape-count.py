#!/usr/bin/env python3
"""Ratchet on the escape surface (roadmap safety-2, safety-7 and core-3).

Counts, per file, every place the capture checker is overruled by hand — the four
`caps.unsafe` hatches — and the array conversions that hide a capture behind a helper
(`Array.unsafeFrozen`, `Array.unsafeJvm`, and
`!!`, the erased-evidence operator over `unsafeErasedValue`). It also counts the casts that
move a capability past the checker without any hatch: a cast to `AnyRef`, the "neutral carrier"
that a capability is stored as and later recovered from, and a cast whose target type carries a
capture set (`Universal.cast[Reader^](x)`), which reasserts one. Three more shapes do the same
with no capture set in sight: a cast to an array type (`Universal.cast[scala.Array[Byte]](x)`,
or to `Data`), which states that the array is frozen, or thaws one where the result expected is
exclusive; a cast to a cursor's abstract `Storage`, which no capture set can be written on; and
a call of one of the private helpers (`writable`, `pureBytes`, `pureByteArray`,
`pureCopyRange`) which give an array a capture set other than the one it was made with.
A file may never gain more of any of them than `etc/escape-baseline.tsv` records; when a change
removes some, run with `--update` to lower the baseline and lock the improvement in.

It also counts, per file, the `caps.unsafe` hatches that carry no reason tag. A reason tag is a
bracketed name from the closed vocabulary below, in a comment on the hatch's own line or on one
of the three lines above it: `// [pump-overlap] the pump consumes the intake …`. The tag says
which blocker the hatch is waiting on, so the residue can be read as a queue (`--tags`) rather
than a number. Untagged hatches are ratcheted like the rest: the count may only go down.

It also counts the `.stdlib` bridge — the view of a Soundness collection as the Scala
collection beneath it, which leaves every guarantee of the native API behind — in core and test
sources alike, but not in benchmarks, whose rival-side code uses it on purpose. Three shape
columns read that residue as a queue: the dysasymptotic gate bypasses (`.stdlib.head`,
`.stdlib(i)` and the size reads on a `List`, which should open the gate explicitly or use `prim`),
the round trips that convert and convert straight back (`.stdlib.toList`, `Array.from(xs.stdlib)`),
and `.stdlib.iterator`; `--stdlib` lists the residue by what follows the bridge. The direct
`import scala.collection` lines (roadmap core-3) are counted the same way.

It also counts the collection operations called through a companion — `List.size(xs)`,
`Set.iterator(set)`, `Map.visit(map)` — outside `proscenium`, which defines them, and
`murmuration`, which wraps them. They are the primitives the typeclass instances are written
with; anywhere else, the generic extension (`xs.size`, `set.each`) is the form, since the
primitive skips whatever the instance demands (a dysasymptotic gate, a proof that an element is
there). The rows left are instance bodies, code beneath the typeclasses, and the boundaries
where the standard library's iterator is what a compiler or JDK method takes. A constructor
(`List.from`, `Map.build`, `Set.empty`, `Set.vacant`, `Chain.defer`) is not one of them, and
nor is the freezing or thawing of a table (`Ledger.freeze`).

A reason tag belongs to a category, which says what is to be done about the sites that carry
it (`CATEGORIES` below; `doc/standards/capabilities.md` has the rubric). The tag's own category
is the default, and a site which differs says so after a colon: `// [live-view:3] …`. The
casts and the array wrappers take the same tags; those with none are counted in `untaggedCast`
and `untaggedWrapper`, which may only fall, and are category 0 in `--categories`. In a test or
a benchmark they need none: what is there is scaffolding by where it is, and is category 9.
Nor does an `AnyRef` cast which is an operand of `Universal.eq`: it is `identity` by its shape.
Nor does an `Array.unsafeFrozen` whose argument ends in `.nn`, the fresh array a Java method
returned: it is `java-boundary` by its shape. Nor does `!!`: it is `erased-evidence`, since the
compiler rejects every use of an erased value which would read it. Nor does an `Array.unsafeJvm`
or an array cast written as an argument of a call into the JDK, which is `java-boundary` too:
the call is to `String(…)`, to `System.arraycopy(…)`, or to a name which begins with one the
file imports a Java package under.

Per-file rather than aggregate, so a file that regresses is caught even when another improves
by the same amount. Strings and comments are stripped before counting hatches, so a comment
that mentions `unsafeAssumePure` does not inflate the number it is meant to describe.

  python3 etc/check-escape-count.py            # check against the baseline
  python3 etc/check-escape-count.py --update   # lower (or seed) the baseline
  python3 etc/check-escape-count.py --totals   # the gauge, one line
  python3 etc/check-escape-count.py --tags     # the residue per reason tag
  python3 etc/check-escape-count.py --categories  # every site by the category of its reason
  python3 etc/check-escape-count.py --stdlib   # the `.stdlib` residue per shape
  python3 etc/check-escape-count.py --companions  # the companion-call residue per library
"""

import re, glob, sys, os

SOURCES = 'lib/*/src/**/*.scala'
BASELINE = 'etc/escape-baseline.tsv'

HATCHES = [
  ('assumePure',     r'\bunsafeAssumePure\b'),
  ('assumeSeparate', r'\bunsafeAssumeSeparate\b'),
  ('untracked',      r'\buntrackedCaptures\b'),
  ('erasedValue',    r'\bunsafeErasedValue\b'),
]

WRAPPERS = [
  ('unsafeFrozen', r'\bArray\.unsafeFrozen\b'),
  ('unsafeJvm',    r'\bArray\.unsafeJvm\b'),
  ('frozen',       r'\bArray\.frozen\b'),
  ('erasedEvidence', r'(?<![!\w])!!(?![!=\w])'),
]

# Casts are counted by their type argument, read with balanced brackets, since a capturing target
# type is often nested (`Universal.cast[(Stream[Text] over Credit)^](…)`).
CASTS = ['anyRefCast', 'captureCast']

# A cast to a pure function type drops whatever the function captures, as `unsafeAssumePure`
# does, and names no capture set in doing so.
PURE_ARROW = re.compile(r'\??->(?!\{)')

# The shapes which say nothing of captures and change them all the same. An array type with no
# capture set is a frozen array, so a cast to one is `Array.unsafeFrozen` under another name
# (and a thaw, where an exclusive array is expected of it); `Storage` is abstract, and stands for
# an array. The helpers are the ones `hallucination`, `facsimile` and `phalanx` define: a `def`
# of one is not a use of it, and nor is a parameterless method which shares the name.
UNMARKED = ['arrayCast', 'storageCast', 'arrayRebind']
ARRAY = re.compile(r'^(?:scala\.)?Array\s*\[.*\]$|^(?:proscenium\.)?Data$')
STORAGE = re.compile(r'\.Storage$')
REBIND = re.compile(r'(?<![.\w])(?:writable|pureBytes|pureByteArray|pureCopyRange)\s*(?:\[[^\]]*\]\s*)?\((?!\s*\))')
DEFINITION = re.compile(r'\bdef\s+(?:writable|pureBytes|pureByteArray|pureCopyRange)\b')

# The `.stdlib` bridge and its shapes. A continuation line writes the bridge as `. stdlib`, so
# the dot and the name may be separated by spaces. The shapes overlap neither each other nor
# anything above; a bridge that fits none of them counts in `stdlib` alone.
BRIDGE = re.compile(r'\.\s*stdlib\b')
GATE = re.compile(r'\.\s*stdlib\s*(?:\.\s*(?:head|last|headOption|length|size|isEmpty|nonEmpty|updated|removed|incl|excl)\b|\()')
ROUND = re.compile(r'\.\s*stdlib\s*\.\s*to(?:\(|List\b|Vector\b|Set\b|Seq\b|Map\b|Array\b)|\bfrom\([^()]*\.\s*stdlib\b')
ITERATOR = re.compile(r'\.\s*stdlib\s*\.\s*iterator\b')
SHAPE = re.compile(r'\.\s*stdlib\b\s*(\.\s*\w+|\()?')
IMPORT = re.compile(r'^\s*import\s+scala\.collection\b')

STDLIB = ['stdlib', 'stdlibGate', 'stdlibRound', 'stdlibIterator', 'collectionImport']

# A collection operation called through its companion. The lookbehind keeps a qualified
# standard-library or Java companion (`sci.List.from`, `java.util.List.of`) out; `proscenium.`
# is the one qualifier which names ours.
COMPANION = re.compile(r'(?<![\w.])(?:proscenium\.)?(?:List|Set|Map|Sequence|Ledger|Chain)\.([a-z]\w*)\s*[\[(]')
CONSTRUCTORS = {'apply', 'empty', 'from', 'build', 'of', 'fill', 'tabulate', 'range', 'fixed',
                'optimize', 'unapplySeq', 'newBuilder', 'builder', 'single', 'derived',
                'vacant', 'freeze', 'thaw', 'defer', 'iterate', 'continually', 'cons', 'gathering'}
COMPANION_EXEMPT = ('lib/proscenium/', 'lib/murmuration/')

# The ambient error strategies — `strategies.throwUnsafely` and its siblings — are the single
# import that switches exception checking off: what prototyping, a `@main` and a demo want, and
# what library code should never need (a scoped `unsafely`, `safely`, `mitigate` or a `raises`
# is the honest form). Counted in core sources only; the rows left in the baseline are the
# sanctioned entry points and demos (`ethereal.cli`, `embarcadero/docker.scala`, `src/demo`,
# `src/example`, `tarantula_image.scala`, `stratiform.CheckedTests.scala`) and the umbrella's
# delegating given.
AMBIENT = re.compile(r'\bstrategies\s*\.\s*(?:throwUnsafely|throwSafely|uncheckedErrors|fatalErrors)\b')

# The casts and wrappers which carry no reason tag: appended, so that the columns before them
# keep their places in the baseline.
UNTAGGED = ['untaggedCast', 'untaggedWrapper']

COLUMNS = [name for name, _ in HATCHES+WRAPPERS]+CASTS+STDLIB+['untagged', 'ambientStrategy', 'companionCall']+UNMARKED+UNTAGGED

# What is to be done about a site, by the reason it exists.
CATEGORIES = {
  0: 'unclassified: no reason is recorded yet',
  1: 'compiler deficiency: reproduce it in `rep/`; the hatch waits on Proscala',
  2: 'reasoned low-level unsafety behind a safe API: keep, behind one gateway',
  3: 'unsound: a bug, to be fixed first',
  4: 'API design flaw: fix the API',
  5: 'a seam with unsafe code we do not control: keep, behind one gateway',
  6: 'language gap: no type can say what is true; reproduce it and describe the feature',
  7: 'stale: no longer needed; delete',
  8: 'not unsafe: nothing is overruled; one audited gateway',
  9: 'test scaffolding: a shared test helper, or keep with its reason',
  10: 'mislabelled purity: a declaration elsewhere says pure or capturing wrongly; fix it there',
}

# The category a tag has where its site names none.
CATEGORY = {
  'abstract-storage': 6, 'ambient-strategy': 8, 'aliased-read': 4, 'aliased-graph': 2,
  'anon-fresh-field': 1, 'borrowing-stateful': 1, 'by-name-capture': 6, 'by-name-receiver': 1,
  'chain-bridge': 4, 'chain-cell': 2, 'closure-capture': 1, 'construction-fresh': 1,
  'cursor-snapshot': 2, 'erased-evidence': 8, 'field-fresh-param': 1, 'fresh-in-lambda': 1,
  'hidden-state': 10, 'identity': 8, 'java-boundary': 5, 'live-view': 4, 'memo': 2,
  'pump-overlap': 4, 'quote-wall': 6, 'registry-lifetime': 4, 'specialized-interface': 6,
  'stdio-readonly': 4,
  'iterator-inner': 6, 'sealed-capture': 10, 'stdlib-boundary': 5, 'synchronized': 2,
  'test-harness': 9, 'transfer': 4, 'type-identity': 8,
}

# The closed vocabulary. Each tag names a blocker; `rep/DECISIONS.md` has the case behind it.
TAGS = {
  'abstract-storage':   'an abstract `Storage` type cannot carry `^` (probe P5)',
  'ambient-strategy':   'an ambient error strategy, pure by design as upstream\'s `canThrowAny` is',
  'aliased-read':       'an array read while another exclusive receiver holds its owner',
  'aliased-graph':      'mutable nodes reachable from several references (a linked or shared graph)',
  'anon-fresh-field':   'a fresh-typed field in an anonymous template hides its capability',
  'borrowing-stateful': 'a stateful instance minted by `new` cannot borrow an enclosing `this`',
  'by-name-capture':    'a by-name parameter is not a nameable capture (fork leg P4)',
  'by-name-receiver':   'a by-name argument captures the receiver of the call it is passed to',
  'chain-bridge':       'a lazy `Chain` made from a stream, an iterator or a cursor, whose legacy type is a pure chain',
  'chain-cell':         'the memo of a lazy `Chain` cell: what it retains is stated by the results of the factories',
  'closure-capture':    'a closure- or local-def-captured exclusive reads back read-only',
  'construction-fresh': 'the fresh capability an instance constitutes, laundered at its factory',
  'cursor-snapshot':    'a parser\'s snapshot of its cursor\'s buffer',
  'erased-evidence':    'compile-time evidence with no runtime content, built with an erased value',
  'field-fresh-param':  'a field whose type mentions a fresh parameter capability (probe P18)',
  'fresh-in-lambda':    'a fresh result minted inside a lambda or `try`',
  'hidden-state':       'mutable state in a class which is not declared `Mutable` or `Stateful`: its type says it has none',
  'java-boundary':      'an array crossing to or from a Java API that takes or returns raw arrays',
  'live-view':          'a pure-typed view (`Termcap`, …) over live, capturing state',
  'memo':               'a value computed once and kept: the write changes nothing a caller can observe',
  'pump-overlap':       'a pump consumes its target, which is read again afterwards',
  'quote-wall':         'a capture crossing a quote/splice boundary',
  'registry-lifetime':  'a handle smuggled through an application-lifetime registry',
  'sealed-capture':     'a value which captures a capability, given a pure type so that a holder of pure type may keep it',
  'specialized-interface': 'a specialized trait cannot be `Mutable`: the interface generated for each specialization has an empty capture set',
  'stdio-readonly':     'a writer held through a read-only standard-streams reference',
  'identity':           'a reference compared by identity: the cast only gives `Universal.eq` its operand',
  'iterator-inner':     'the inner iterator of `Iterator.flatMap`, held untyped because no field may hold a fresh capability',
  'stdlib-boundary':    'the stdlib iterator view minted for a stdlib or JDK API',
  'synchronized':       'state shared across threads under a lock, atomic or volatile: the honest model',
  'test-harness':       'test-only scaffolding, not library behaviour',
  'transfer':           'a resource moved into a task, whose previous owner consumed it',
  'type-identity':      'a cast between types which a test has shown to be one: no capture set changes',
}

TAG = re.compile(r'\[([a-z][a-z-]+)(?::(\d+))?\]')

assert set(CATEGORY) == set(TAGS), 'every tag has a default category'


# Whether a source is a suite's: `src/test`, or `src/test-jvm`, which holds the tests whose
# measure only the JDK has.
def tested(path):
  return '/src/test/' in path or '/src/test-jvm/' in path

def strip(line):
  line = re.sub(r'"(?:[^"\\\n]|\\.)*"', '""', line)
  return line.split('//', 1)[0]


def lines(path):
  text = open(path).read()
  text = re.sub(r'"""(?:.|\n)*?"""', lambda m: '""'+'\n'*m.group(0).count('\n'), text)
  text = re.sub(r'/\*(?:.|\n)*?\*/', lambda m: '\n'*m.group(0).count('\n'), text)
  return text.split('\n'), open(path).read().split('\n')


def tagged(raw, index):
  # Nearest first, so that a tag above one hatch is not credited to an adjacent one below it.
  for line in reversed(raw[max(0, index - 3):index + 1]):
    if '//' not in line: continue
    for tag, category in TAG.findall(line.split('//', 1)[1]):
      if tag in TAGS: return tag, int(category) if category else CATEGORY[tag]
  return None


# A cast is written `Universal.cast[T](value)`: `asInstanceOf` is hidden under `-Zbare-any`.
CAST = 'Universal.cast['


def casts(line):
  found = []
  start = 0

  while (begin := line.find(CAST, start)) >= 0:
    end = begin+len(CAST)
    depth = 1

    while end < len(line) and depth:
      if line[end] == '[': depth += 1
      elif line[end] == ']': depth -= 1
      end += 1

    found.append((line[begin+len(CAST):end-1], begin))
    start = end

  return found


# The argument lists of the identity comparisons on a line. An `AnyRef` cast inside one only
# gives `Universal.eq` an operand of the type it takes: the reference is compared and dropped.
EQ = 'Universal.eq('


def compared(line):
  spans = []
  start = 0

  while (begin := line.find(EQ, start)) >= 0:
    end = begin+len(EQ)
    depth = 1

    while end < len(line) and depth:
      if line[end] == '(': depth += 1
      elif line[end] == ')': depth -= 1
      end += 1

    spans.append((begin, end))
    start = begin+len(EQ)

  return spans


# The names a file imports Java's packages under (`import java.io as ji`, and `import
# juc.atomic as juca` through one of them), with `java` and `javax` themselves.
ALIAS = re.compile(r'^\s*import\s+([a-z]\w*)\.[\w.]+\s+as\s+(\w+)\s*$')


def aliases(code):
  found = {'java', 'javax'}

  for line in code:
    match = ALIAS.match(line)
    if match and match.group(1) in found: found.add(match.group(2))

  return found


# Whether the site at `at` is an argument of a call into the JDK: the innermost call around it
# on its line, looking through a cast, is to a name which begins with one of the file's names
# for a Java package, or is `String(…)` or `System.arraycopy(…)`. The array is handed to a
# method which takes a raw one, and a call whose arguments begin on another line is not read.
CALLEE = re.compile(r'[\w.]+$')


def handed(line, at, java):
  depth = 0
  index = at - 1

  while index >= 0:
    char = line[index]

    if char == ')': depth += 1
    elif char == '(' and depth: depth -= 1
    elif char == '(':
      before = line[:index]

      if before.endswith(']'):
        level = 0
        open_ = len(before) - 1

        while open_ >= 0:
          if before[open_] == ']': level += 1
          elif before[open_] == '[': level -= 1
          if not level: break
          open_ -= 1

        before = before[:max(open_, 0)]

      match = CALLEE.search(before)
      callee = match.group(0) if match else ''

      if callee != 'Universal.cast':
        return callee == 'String' or callee.endswith('System.arraycopy') or \
          callee.split('.')[0] in java and '.' in callee

    index -= 1

  return False


# The arguments of the `Array.unsafeFrozen` calls on a line which end in `.nn`: under explicit
# nulls that is the result of a Java method, so the array is the fresh one the method returned
# (`digest.digest().nn`), which nothing else holds. So is the array which one of a string's own
# methods returns (`Primitive.getBytes(text, charset)`), whose result is never null. A call whose
# argument runs on to another line is not read.
FROZEN = re.compile(r'\bArray\.unsafeFrozen\s*\(')
OWN = re.compile(r'(?:scala\.)?Primitive\.(?:getBytes|toCharArray|split)\(')


def returned(line):
  found = 0

  for match in FROZEN.finditer(line):
    end = match.end()
    depth = 1

    while end < len(line) and depth:
      if line[end] == '(': depth += 1
      elif line[end] == ')': depth -= 1
      end += 1

    argument = line[match.end():end - 1].strip()

    if not depth and (argument.endswith('.nn') or OWN.match(argument)): found += 1

  return found


def census(path):
  code, raw = lines(path)
  java = aliases(code)
  row = dict.fromkeys(COLUMNS, 0)
  tags = {}
  shapes = {}
  sites = {}
  bench = '/src/bench/' in path
  scaffold = bench or '/src/test/' in path

  # A site by its category and its tag, or by its kind where it has no tag.
  def site(kind, count, index, untagged, shape=None):
    if not count: return
    found = tagged(raw, index)
    if found is None and shape:
      key = (CATEGORY[shape], '['+shape+']')
    elif found is None and scaffold and untagged != 'untagged':
      key = (9, kind)
    elif found is None:
      row[untagged] += count
      key = (0, kind)
    else:
      key = (found[1], '['+found[0]+']')
      if untagged == 'untagged': tags[found[0]] = tags.get(found[0], 0) + count
    sites[key] = sites.get(key, 0) + count

  for index, line in enumerate(code):
    line = strip(line)
    for name, pattern in WRAPPERS:
      found = len(re.findall(pattern, line))
      row[name] += found
      if name == 'erasedEvidence':
        site(name, found, index, 'untaggedWrapper', 'erased-evidence')
      elif name == 'unsafeJvm':
        given = sum(1 for match in re.finditer(pattern, line) if handed(line, match.start(), java))
        site(name, given, index, 'untaggedWrapper', 'java-boundary')
        site(name, found - given, index, 'untaggedWrapper')
      else:
        fresh = returned(line) if name == 'unsafeFrozen' else 0
        site(name, fresh, index, 'untaggedWrapper', 'java-boundary')
        site(name, found - fresh, index, 'untaggedWrapper')

    if not bench:
      row['stdlib'] += len(BRIDGE.findall(line))
      row['stdlibGate'] += len(GATE.findall(line))
      row['stdlibRound'] += len(ROUND.findall(line))
      row['stdlibIterator'] += len(ITERATOR.findall(line))
      row['collectionImport'] += 1 if IMPORT.match(line) else 0
      if not tested(path): row['ambientStrategy'] += len(AMBIENT.findall(line))

      for match in SHAPE.finditer(line):
        shape = '.stdlib'+re.sub(r'\s+', '', match.group(1) or '')
        shapes[shape] = shapes.get(shape, 0) + 1

    if not path.startswith(COMPANION_EXEMPT):
      row['companionCall'] += sum(1 for name in COMPANION.findall(line) if name not in CONSTRUCTORS)

    spans = compared(line)

    for target, at in casts(line):
      shape = None
      if target.strip() == 'AnyRef':
        kind = 'anyRefCast'
        if any(begin < at < end for begin, end in spans): shape = 'identity'
      elif '^' in target or PURE_ARROW.search(target): kind = 'captureCast'
      elif ARRAY.match(target.strip()):
        kind = 'arrayCast'
        if handed(line, at, java): shape = 'java-boundary'
      elif STORAGE.search(target.strip()): kind = 'storageCast'
      else: continue
      row[kind] += 1
      site(kind, 1, index, 'untaggedCast', shape)

    if not DEFINITION.search(line):
      found = len(REBIND.findall(line))
      row['arrayRebind'] += found
      site('arrayRebind', found, index, 'untaggedCast')

    for name, pattern in HATCHES:
      found = len(re.findall(pattern, line))
      row[name] += found
      site(name, found, index, 'untagged')

  return row, tags, shapes, sites


def baseline():
  if not os.path.exists(BASELINE): return {}
  rows = {}
  for line in open(BASELINE):
    if line.startswith('#') or not line.strip(): continue
    fields = line.rstrip('\n').split('\t')
    rows[fields[0]] = dict(zip(COLUMNS, map(int, fields[1:])))
  return rows


def write(current):
  with open(BASELINE, 'w') as file:
    file.write('# '+'\t'.join(['path']+COLUMNS)+'\n')
    for path in sorted(current):
      row = current[path]
      if not any(row.values()): continue
      file.write('\t'.join([path]+[str(row[name]) for name in COLUMNS])+'\n')


paths = sorted(glob.glob(SOURCES, recursive=True))
results = {path: census(path) for path in paths}
current = {path: row for path, (row, _, _, _) in results.items()}
totals = {name: sum(row[name] for row in current.values()) for name in COLUMNS}


def gauge():
  return '  '.join(f'{name} {totals[name]}' for name in COLUMNS)


if '--totals' in sys.argv:
  print(gauge())
  raise SystemExit(0)

if '--tags' in sys.argv:
  counts = {}
  for _, tags, _, _ in results.values():
    for tag, count in tags.items(): counts[tag] = counts.get(tag, 0) + count

  for tag, count in sorted(counts.items(), key=lambda item: -item[1]):
    print(f'{count:5}  [{tag}]  {TAGS[tag]}')

  print(f'{totals["untagged"]:5}  untagged')
  raise SystemExit(0)

if '--categories' in sys.argv:
  # Each category with the tags, or the untagged kinds, which make it up; then category 0 by
  # library, since that is the order in which it is triaged.
  counts, libraries = {}, {}
  for path, (_, _, _, sites) in results.items():
    for key, count in sites.items():
      counts[key] = counts.get(key, 0) + count
      if key[0] == 0:
        library = path.split('/')[1]
        libraries[library] = libraries.get(library, 0) + count

  for category, meaning in CATEGORIES.items():
    members = {name: count for (number, name), count in counts.items() if number == category}
    print(f'{sum(members.values()):5}  {category}  {meaning}')
    for name, count in sorted(members.items(), key=lambda item: -item[1]):
      print(f'       {count:5}  {name}')

  print(f'{sum(counts.values()):5}  total')
  print()
  print('unclassified, by library:')
  for library, count in sorted(libraries.items(), key=lambda item: -item[1]):
    print(f'{count:5}  {library}')

  raise SystemExit(0)

if '--companions' in sys.argv:
  # The residue by library, largest first.
  counts = {}
  for path, row in current.items():
    library = path.split('/')[1]
    if row['companionCall']: counts[library] = counts.get(library, 0) + row['companionCall']

  for library, count in sorted(counts.items(), key=lambda item: -item[1]):
    print(f'{count:5}  {library}')

  print(f'{totals["companionCall"]:5}  total')
  raise SystemExit(0)

if '--stdlib' in sys.argv:
  # Each shape with the share of it that is test code, since the test suites hold most of the
  # residue and the two are drained differently.
  counts, tests = {}, {}
  for path, (_, _, shapes, _) in results.items():
    for shape, count in shapes.items():
      counts[shape] = counts.get(shape, 0) + count
      if tested(path): tests[shape] = tests.get(shape, 0) + count

  for shape, count in sorted(counts.items(), key=lambda item: -item[1]):
    print(f'{count:5}  {shape:28} {tests.get(shape, 0):5} in tests')

  print(f'{totals["stdlib"]:5}  {"total":28} {sum(tests.values()):5} in tests')
  raise SystemExit(0)

if '--update' in sys.argv:
  write(current)
  print(f'wrote {BASELINE}: {gauge()}')
  raise SystemExit(0)

recorded = baseline()
risen, fallen, unlisted = [], [], []

for path, row in current.items():
  if path not in recorded:
    if any(row.values()): unlisted.append(path)
    continue

  for name in COLUMNS:
    was, now = recorded[path].get(name, 0), row[name]
    if now > was: risen.append((path, name, was, now))
    elif now < was: fallen.append((path, name, was, now))

for path, name, was, now in risen:
  print(f'error: {path}: {name} rose from {was} to {now}', file=sys.stderr)

for path in unlisted:
  print(f'error: {path} is not in {BASELINE} but overrules the checker or bridges to the stdlib', file=sys.stderr)

if risen or unlisted:
  print('', file=sys.stderr)
  print('Remove the escape, or — if it is unavoidable — tag a hatch with the blocker it waits on', file=sys.stderr)
  print(f'(the vocabulary is in {sys.argv[0]}), raise its row in {BASELINE}, and say why in', file=sys.stderr)
  print('the PR description. A `.stdlib` bridge has no tag: prefer the native API, or open the', file=sys.stderr)
  print('dysasymptotic gate explicitly when the cost is the point.', file=sys.stderr)
  raise SystemExit(1)

if fallen:
  for path, name, was, now in fallen: print(f'escape ratchet: {path}: {name} {was} -> {now}')
  print(f'Run `python3 {sys.argv[0]} --update` to lock these in.')
else:
  print(f'escape ratchet: {gauge()} (at baseline)')
