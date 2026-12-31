#!/usr/bin/env python3
"""Census of, and ratchet on, what a Scala.js program linked from Soundness contains (#2815).

Reads the output of `mill 'sizes[<program>].fastLinkJS'` for each program in `tests/sizes`:
the linker's own optimizer has run, but every name is left as it was mangled, so each
top-level statement of the file names the class it belongs to. The census attributes the
bytes of every statement to that class's package.

    check-link-size.py                    fail if a standard-library package has grown
    check-link-size.py --update           record the present sizes as the baseline
    check-link-size.py --totals           print each program's size by family
    check-link-size.py --census parse     print one program's size by package
    check-link-size.py --reach 'java\\.util\\.regex' [--from fulminate] [--program parse]
                                          list the definitions outside the classes matching
                                          the first pattern which name one of them, which is
                                          how a package's callers are traced

Only the packages of the Java and Scala standard libraries are ratcheted, per program,
against `etc/link-size-baseline.tsv`: they are what a call in Soundness reaches by accident.
A Soundness package grows whenever its library does, so those are recorded but never fail.
A standard-library package may grow by `SLACK` bytes before it fails, since the optimizer
inlines differently from one build to the next.
"""

import os, re, sys

PROGRAMS = ['bare', 'message', 'text', 'parse', 'yaml', 'tel', 'tasks', 'umbrella']
BASELINE = 'etc/link-size-baseline.tsv'
SLACK = 2048


def output(program): return f'out/sizes/{program}/fastLinkJS.dest/main.js'


# The linker's abbreviations for the packages it meets most, longest first.
PREFIXES = [
  ('sjsr_', 'scala.scalajs.runtime.'), ('sjs_', 'scala.scalajs.'),
  ('sci_', 'scala.collection.immutable.'), ('scm_', 'scala.collection.mutable.'),
  ('scg_', 'scala.collection.generic.'), ('sc_', 'scala.collection.'),
  ('sr_', 'scala.runtime.'), ('s_', 'scala.'), ('jl_', 'java.lang.'), ('ju_', 'java.util.'),
  ('j_', 'java.'), ('L', ''),
]

SPECIAL = {'O': 'java.lang.Object', 'T': 'java.lang.String', 'RTLong': 'scala.scalajs.RTLong'}

# `$c_sci_Vector`, `$f_sc_Iterable__map__F1__O`, `$m_Lproscenium_List$`: a sigil, then the
# class, which ends at the first double underscore.
NAME = re.compile(r'\$[a-zA-Z]+_((?:[A-Za-z0-9$]|_(?!_))+)')

RUNTIME = '(runtime)'


def classname(mangled):
  if mangled in SPECIAL: return SPECIAL[mangled]
  if re.fullmatch(r'[FT]\d+', mangled):
    return ('scala.Function' if mangled[0] == 'F' else 'scala.Tuple') + mangled[1:]

  for prefix, package in PREFIXES:
    if mangled.startswith(prefix) and len(mangled) > len(prefix):
      return package + mangled[len(prefix):].replace('_', '.').replace('$und', '_')

  return None


def package(name):
  if name == RUNTIME: return RUNTIME
  parts = []
  for part in name.split('.')[:-1]:
    if not part[:1].islower(): break
    parts.append(part)
  if not parts: return RUNTIME
  if parts[0] not in ('java', 'scala'): return parts[0]
  return '.'.join(parts[:3])


def family(pack):
  if pack == RUNTIME: return RUNTIME
  if pack.startswith('scala.scalajs'): return RUNTIME
  if pack.startswith('scala.collection'): return 'scala.collection'
  if pack.startswith('java.') or pack == 'java': return 'java'
  if pack.startswith('scala'): return 'scala'
  return 'soundness'


def standard(pack): return pack.split('.')[0] in ('java', 'scala')


# Each chunk is a top-level statement: (class it belongs to, first line, text).
def chunks(path):
  owner, first, lines, pending = RUNTIME, '', [], []

  def owned(line):
    for match in NAME.finditer(line):
      name = classname(match.group(1))
      if name: return name
    return RUNTIME

  with open(path, encoding = 'utf-8') as source:
    for line in source:
      if line.startswith('/**'):
        pending.append(line)
      elif line[0] not in ' \t})\n':
        if lines: yield owner, first, ''.join(lines)
        owner, first, lines, pending = owned(line), line.rstrip(), pending + [line], []
      else:
        lines.append(line)

  if lines: yield owner, first, ''.join(lines)


def census(path):
  sizes = {}
  for owner, _, text in chunks(path):
    pack = package(owner)
    sizes[pack] = sizes.get(pack, 0) + len(text.encode('utf-8'))
  return sizes


def linked():
  found = [program for program in PROGRAMS if os.path.exists(output(program))]
  missing = [program for program in PROGRAMS if program not in found]
  return found, missing


def kb(size): return f'{size/1024:8.1f} KB'


def totals():
  found, missing = linked()
  for program in found:
    sizes = census(output(program))
    families = {}
    for pack, size in sizes.items(): families[family(pack)] = families.get(family(pack), 0) + size
    print(f'{program}: {kb(sum(sizes.values())).strip()}')
    for name, size in sorted(families.items(), key = lambda item: -item[1]):
      print(f'  {kb(size)}  {name}')
  for program in missing: print(f'{program}: not linked')


def show(program):
  sizes = census(output(program))
  for pack, size in sorted(sizes.items(), key = lambda item: -item[1]): print(f'{kb(size)}  {pack}')
  print(f'{kb(sum(sizes.values()))}  total')


def reach(target, origin, program):
  target, origin = re.compile(target), re.compile(origin) if origin else None
  callers = {}

  for owner, first, text in chunks(output(program)):
    if target.search(owner): continue
    if origin and not origin.search(owner): continue
    names = set()
    for match in NAME.finditer(text):
      name = classname(match.group(1))
      if name and target.search(name): names.add(name)
    if names: callers.setdefault(owner, []).append((first, sorted(names)))

  for owner in sorted(callers):
    print(owner)
    for first, names in callers[owner]:
      print(f'  {first[:110]}')
      print(f'    -> {", ".join(names)}')


def baseline():
  rows = {}
  if os.path.exists(BASELINE):
    with open(BASELINE) as source:
      for line in source:
        if line.startswith('#') or not line.strip(): continue
        program, pack, size = line.rstrip('\n').split('\t')
        rows[(program, pack)] = int(size)
  return rows


def update():
  found, missing = linked()
  if missing: sys.exit(f'not linked: {", ".join(missing)} (run `make sizes`)')
  with open(BASELINE, 'w') as target:
    target.write('# program\tpackage\tbytes\n')
    for program in found:
      for pack, size in sorted(census(output(program)).items()): target.write(f'{program}\t{pack}\t{size}\n')
  print(f'wrote {BASELINE}')


def check():
  found, missing = linked()
  if missing: sys.exit(f'not linked: {", ".join(missing)} (run `make sizes`)')
  recorded, failures, gains = baseline(), [], 0

  for program in found:
    for pack, size in sorted(census(output(program)).items()):
      before = recorded.get((program, pack), 0)
      if standard(pack) and size > before + SLACK:
        failures.append(f'{program}: {pack} is {size} bytes, and the baseline has {before}')
      elif standard(pack) and size + SLACK < before: gains += 1

    for (name, pack), before in recorded.items():
      if name == program and standard(pack) and before > SLACK and pack not in census(output(program)):
        gains += 1

  if failures:
    print('A linked program reaches more of the standard library than before (#2815):')
    for failure in failures: print(f'  {failure}')
    print('Trace the caller with `python3 etc/check-link-size.py --reach <pattern>`.')
    sys.exit(1)

  if gains: print(f'{gains} standard-library packages have shrunk: run with --update to keep it')
  print('link sizes: ok')


def main(arguments):
  def option(name, default = None):
    return arguments[arguments.index(name) + 1] if name in arguments else default

  if '--totals' in arguments: totals()
  elif '--census' in arguments: show(option('--census'))
  elif '--reach' in arguments: reach(option('--reach'), option('--from'), option('--program', 'parse'))
  elif '--update' in arguments: update()
  else: check()


if __name__ == '__main__': main(sys.argv[1:])
