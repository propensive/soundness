#!/usr/bin/env python3
"""Which hosts each module of build.tel could run on, from what its compiled classes refer to.

A module's class files name every class and member of the Java platform they use. Those are
sorted by the Java module which has them (`java.base`, `java.net.http`, ...), which is what
the module requires of a JDK; and they are looked for in what Scala.js and Scala Native
define of the Java library themselves (etc/hosts/Surface.scala reads that from their jars),
which decides whether the module could be hosted there.

  etc/check-host-reach.py                 the table, one line per module
  etc/check-host-reach.py --requires      each module's Java modules: build.tel has each but
                                          `java.base` as an `interface` of its `host` line
  etc/check-host-reach.py --missing M     what module M uses which a platform lacks
  etc/check-host-reach.py --surfaces      write etc/hosts/<platform>.tsv, the class lists
  etc/check-host-reach.py --candidates    modules which name universes, and not one they fit
  etc/check-host-reach.py --releases      the earliest JDK release each module could run on
  etc/check-host-reach.py --since M       what module M uses which came after JDK 17

The class files are mill's (`out/<project>/<module>/compile.dest`, and `js/` and `native/`
beneath it), or else those of the last `fury build`, so the answer is as fresh as the last
build of each. A module with a `universe` for a platform is judged by what was compiled for
that platform, and any other by what was compiled for the JVM. References through
`java.lang.invoke` are passed over: the JVM backend makes them for every lambda and string
concatenation, and the other backends do not. So is every class which names `scala.quoted`:
a macro runs in the compiler, on a JVM, whatever it is compiled for. A class which has both
a macro and code which runs is passed over whole, so the answer errs towards fitting.
"""
import collections, os, re, struct, subprocess, sys, zipfile, glob

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(ROOT, 'out', 'hosts')
CACHE = os.path.expanduser('~/Library/Caches/Coursier/v1/https/repo1.maven.org/maven2')
if not os.path.isdir(CACHE): CACHE = os.path.expanduser('~/.cache/coursier/v1/https/repo1.maven.org/maven2')

PLATFORMS = {
  'sjsir': ('scalajs-javalib', 'sjsir', ['io/github/scala-wasm/scalajs-javalib/*/scalajs-javalib-*.jar']),
  # `java.lang.Object`, `String`, `Class` and a few more are in Scala Native's runtime library
  'nir':   ('scala-native-javalib', 'nir', ['org/scala-native/javalib_native0.5_3/*/javalib_native0.5_3-*.jar',
                                            'org/scala-native/nativelib_native0.5_3/*/nativelib_native0.5_3-*.jar']),
}
SUBDIR = {'jvm': '', 'sjsir': 'js', 'nir': 'native'}
IGNORED = ('java/lang/invoke/',)

def newest(pattern):
  found = sorted(glob.glob(os.path.join(CACHE, pattern)))
  found = [f for f in found if not f.endswith('-sources.jar')]
  if not found: sys.exit(f'no jar matches {pattern} in the Coursier cache')
  return found[-1]

def jdk():
  """Each class of the running JDK, with the Java module which has it."""
  home = subprocess.run(['java', '-XshowSettings:properties', '-version'], capture_output=True, text=True).stderr
  home = re.search(r'java\.home = (.*)', home).group(1).strip()
  listing = subprocess.run([os.path.join(home, 'bin', 'jimage'), 'list', os.path.join(home, 'lib', 'modules')],
                           capture_output=True, text=True).stdout
  classes, module = {}, None
  for line in listing.split('\n'):
    if line.startswith('Module: '): module = line.split()[1]
    elif line.strip().endswith('.class') and module: classes[line.strip()[:-6]] = module
  return classes

def tool():
  """The compiled reader of platform libraries, and its classpath."""
  classes = os.path.join(OUT, 'classes')
  fetch = lambda *deps: subprocess.run(['cs', 'fetch', '--classpath', *deps], capture_output=True, text=True, check=True).stdout.strip()
  ir = newest('io/github/scala-wasm/scalajs-ir_2.13/*/scalajs-ir_2.13-*.jar')
  nir = newest('org/scala-native/nir_3/*/nir_3-*.jar')
  util = newest('org/scala-native/util_3/*/util_3-*.jar')
  libraries = ':'.join([ir, nir, util, fetch('org.scala-lang:scala3-library_3:3.3.6')])
  source = os.path.join(ROOT, 'etc', 'hosts', 'Surface.scala')
  stamp = os.path.join(classes, 'Surface.class')
  if not os.path.exists(stamp) or os.path.getmtime(stamp) < os.path.getmtime(source):
    os.makedirs(classes, exist_ok=True)
    compiler = fetch('org.scala-lang:scala3-compiler_3:3.3.6')
    subprocess.run(['java', '-cp', compiler, 'dotty.tools.dotc.Main', '-d', classes, '-cp', libraries, source],
                   check=True, stderr=subprocess.DEVNULL)
  return classes + ':' + libraries

class Surface:
  def __init__(self, platform):
    name, kind, patterns = PLATFORMS[platform]
    jars = [newest(pattern) for pattern in patterns]
    cached = os.path.join(OUT, name + '.members.tsv')
    if not os.path.exists(cached) or any(os.path.getmtime(cached) < os.path.getmtime(jar) for jar in jars):
      os.makedirs(OUT, exist_ok=True)
      with open(cached, 'w') as file:
        for jar in jars:
          subprocess.run(['java', '-cp', tool(), 'Surface', kind, jar], check=True, stdout=file, stderr=subprocess.DEVNULL)
    self.name, self.jar, self.platform = name, jars[0], platform
    self.parents, self.methods, self.fields = {}, collections.defaultdict(set), collections.defaultdict(set)
    for line in open(cached):
      row = line.rstrip('\n').split('\t')
      if row[0] == 'C': self.parents[row[1]] = [p for p in [row[2]] + row[3].split(',') if p and p != '-']
      elif row[0] == 'M': self.methods[row[1]].add((row[2], row[3]))
      elif row[0] == 'F': self.fields[row[1]].add(row[2])

  def ancestry(self, cls):
    seen, queue = [], [cls]
    while queue:
      current = queue.pop()
      if current in seen: continue
      seen.append(current)
      queue.extend(self.parents.get(current, []))
    if 'java/lang/Object' not in seen: seen.append('java/lang/Object')
    return seen

  def has(self, reference):
    kind, cls, name, descriptor = reference
    if cls.startswith('['): cls = 'java/lang/Object'
    if cls not in self.parents: return False
    if kind == 'C': return True
    parameters = descriptor[:descriptor.index(')') + 1] if kind == 'M' else '()'
    # Scala.js has no constructor of `String`: `new String(...)` is `String$.new(...)`
    if self.platform == 'sjsir' and (cls, name) == ('java/lang/String', '<init>'):
      return ('new', parameters) in self.methods['java/lang/String$']
    for owner in self.ancestry(cls):
      if kind == 'M' and (name, parameters) in self.methods[owner]: return True
      # A static field of a Java class is a member of a Scala object, read through a method
      if kind == 'F' and (name in self.fields[owner] or (name, '()') in self.methods[owner]): return True
    return False

class Releases:
  """What each release of the JDK had, from the record javac keeps for `--release` (ct.sym).
  What a release had only as a preview of a later one, it is taken not to have had."""
  FIRST, LAST = 17, 25

  def __init__(self):
    home = subprocess.run(['java', '-XshowSettings:properties', '-version'], capture_output=True, text=True).stderr
    home = re.search(r'java\.home = (.*)', home).group(1).strip()
    self.archive = zipfile.ZipFile(os.path.join(home, 'lib', 'ct.sym'))
    self.entries = {release: {} for release in range(self.FIRST, self.LAST + 1)}
    for name in self.archive.namelist():
      parts = name.split('/', 2)
      if len(parts) == 3 and name.endswith('.sig'):
        for release in self.entries:
          if '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ'[release] in parts[0]: self.entries[release][parts[2][:-4]] = name
    self.parsed = {}

  def parse(self, entry):
    if entry not in self.parsed:
      data = self.archive.read(entry)
      count = struct.unpack_from('>H', data, 8)[0]
      pool, offset, index = [None] * count, 10, 1
      while index < count:
        tag = data[offset]
        if tag == 1:
          length = struct.unpack_from('>H', data, offset + 1)[0]
          pool[index] = data[offset + 3:offset + 3 + length].decode('utf-8', 'replace'); offset += 3 + length
        elif tag in (7, 8, 16, 19, 20): pool[index] = struct.unpack_from('>H', data, offset + 1)[0]; offset += 3
        elif tag in (9, 10, 11, 12, 17, 18, 3, 4): offset += 5
        elif tag in (5, 6): offset += 9; index += 1
        elif tag == 15: offset += 4
        index += 1
      # Whether some attributes mark what has them as a preview of a later release: an
      # annotation `PreviewFeature`, which is looked for as any index of it among their bytes
      def preview(offset, attributes):
        marked = False
        for _ in range(attributes):
          length = struct.unpack_from('>I', data, offset + 2)[0]
          if pool[struct.unpack_from('>H', data, offset)[0]] == 'RuntimeInvisibleAnnotations':
            body = data[offset + 6:offset + 6 + length]
            for i in range(0, len(body) - 1):
              index = struct.unpack_from('>H', body, i)[0]
              if index < count and isinstance(pool[index], str) and 'PreviewFeature' in pool[index]: marked = True
          offset += 6 + length
        return marked, offset

      _, _, parent, interfaces = struct.unpack_from('>HHHH', data, offset)
      offset += 8
      parents = [pool[pool[parent]]] if parent else []
      for i in range(interfaces): parents.append(pool[pool[struct.unpack_from('>H', data, offset + 2 * i)[0]]])
      offset += 2 * interfaces
      members = set()
      for kind in ('F', 'M'):
        number = struct.unpack_from('>H', data, offset)[0]; offset += 2
        for _ in range(number):
          _, name, descriptor, attributes = struct.unpack_from('>HHHH', data, offset); offset += 8
          text = pool[descriptor]
          marked, offset = preview(offset, attributes)
          if not marked: members.add((kind, pool[name], text[:text.index(')') + 1] if kind == 'M' else ''))
      whole, _ = preview(offset + 2, struct.unpack_from('>H', data, offset)[0])
      self.parsed[entry] = (parents, members, whole)
    return self.parsed[entry]

  def has(self, release, reference):
    kind, cls, name, descriptor = reference
    if cls.startswith('['): cls = 'java/lang/Object'
    entries = self.entries[release]
    if cls not in entries or self.parse(entries[cls])[2]: return False
    if kind == 'C': return True
    wanted = (kind, name, descriptor[:descriptor.index(')') + 1] if kind == 'M' else '')
    seen, queue = set(), [cls]
    while queue:
      current = queue.pop()
      if current in seen or current not in entries: continue
      seen.add(current)
      parents, members, _ = self.parse(entries[current])
      if wanted in members: return True
      queue.extend(parents)
    return False

  def earliest(self, used):
    """The first release which has all of what is used, and what the one before it lacks."""
    for release in range(self.FIRST, self.LAST + 1):
      lacking = [r for r in used if not self.has(release, r)]
      if not lacking: return release
    return None

def references(path):
  """What one class file refers to: ('C', class), ('M'|'F', class, name, descriptor)."""
  data = open(path, 'rb').read()
  count = struct.unpack_from('>H', data, 8)[0]
  pool, offset, index = [None] * count, 10, 1
  while index < count:
    tag = data[offset]
    if tag == 1:
      length = struct.unpack_from('>H', data, offset + 1)[0]
      pool[index] = (1, data[offset + 3:offset + 3 + length].decode('utf-8', 'replace'))
      offset += 3 + length
    elif tag in (7, 8, 16, 19, 20): pool[index] = (tag, struct.unpack_from('>H', data, offset + 1)[0]); offset += 3
    elif tag in (9, 10, 11, 12, 17, 18): pool[index] = (tag,) + struct.unpack_from('>HH', data, offset + 1); offset += 5
    elif tag in (3, 4): offset += 5
    elif tag in (5, 6): offset += 9; index += 1
    elif tag == 15: offset += 4
    else: raise ValueError(f'{path}: constant pool tag {tag}')
    index += 1
  text = lambda i: pool[i][1]
  # A class which names `scala.quoted` is a macro's: it runs in the compiler, which is on a
  # JVM whatever the code it compiles is for
  if any(entry and entry[0] == 1 and 'scala/quoted/' in entry[1] for entry in pool): return set()
  found = set()
  for entry in pool:
    if entry is None: continue
    if entry[0] == 7:
      name = text(entry[1])
      while name.startswith('['): name = name[1:]
      if name.startswith('L') and name.endswith(';'): name = name[1:-1]
      if len(name) > 1: found.add(('C', name, '', ''))
    elif entry[0] in (9, 10, 11):
      owner = text(pool[entry[1]][1])
      member, descriptor = text(pool[entry[2]][1]), text(pool[entry[2]][2])
      found.add(('F' if entry[0] == 9 else 'M', owner, member, descriptor))
  return found

def modules():
  """Each module of build.tel: (project, module) with the universes it is for, and the modules
  of the build it includes or requires in each."""
  result, project, module, universe = collections.OrderedDict(), None, None, None
  def local(reference):
    parts = reference.split('/')
    if any('.' in part for part in parts): return None
    return (project, parts[0]) if len(parts) == 1 else tuple(parts)
  for line in open(os.path.join(ROOT, 'build.tel')):
    if match := re.match(r'project (\S+)', line): project, module = match.group(1), None
    elif match := re.match(r'  module (\S+)', line):
      module, universe = match.group(1), None
      result[(project, module)] = {'named': [], 'body': [], 'added': collections.defaultdict(list), 'removed': collections.defaultdict(list)}
    elif module and (match := re.match(r'    universe (\S.*)', line)):
      # A block may name several universes, and says the same of each
      universe = match.group(1).split('#')[0].split()
      result[(project, module)]['named'].extend(universe)
    elif module and (match := re.match(r'    (?:include|require) (\S+)', line)):
      universe = None
      if need := local(match.group(1)): result[(project, module)]['body'].append(need)
    elif module and universe and (match := re.match(r'      (include|require|exclude|obviate) (\S+)', line)):
      kind = 'added' if match.group(1) in ('include', 'require') else 'removed'
      if need := local(match.group(2)):
        for name in universe: result[(project, module)][kind][name].append(need)
    elif module and re.match(r'    \S', line) and not line.startswith('    #'): universe = None
  for details in result.values():
    # A module which names no universe is for whichever is asked for: the JVM, by default
    details['universes'] = set(details['named']) or {'jvm'}
    details['any'] = not details['named']
  return result

def needs(details, universe):
  removed = details['removed'][universe]
  return [need for need in details['body'] if need not in removed] + details['added'][universe]

def camel(name): return re.sub(r'-(.)', lambda m: m.group(1).upper(), name)

def classes(project, module, universe):
  for name in (module, camel(module)):
    directory = os.path.join(ROOT, 'out', project, name, SUBDIR[universe], 'compile.dest', 'classes')
    if os.path.isdir(directory):
      return [os.path.join(base, file) for base, _, files in os.walk(directory) for file in files if file.endswith('.class')]
  # What `fury build` compiled, where mill has compiled nothing: the newest of its builds
  if universe == 'jvm':
    built = glob.glob(os.path.expanduser(f'~/.cache/fury/build/*/{project}/{module}/classes'))
    if built:
      directory = max(built, key=os.path.getmtime)
      return [os.path.join(base, file) for base, _, files in os.walk(directory) for file in files if file.endswith('.class')]
  return None

def reach(project, module, universe, platform_classes):
  files = classes(project, module, universe)
  if files is None: return None
  found = set()
  for file in files:
    for reference in references(file):
      if reference[1].startswith(IGNORED): continue
      if reference[1] in platform_classes or reference[1].startswith('['): found.add(reference)
  return found

def show(reference):
  kind, cls, name, descriptor = reference
  return cls.replace('/', '.') if kind == 'C' else f"{cls.replace('/', '.')}.{name}{descriptor if kind == 'M' else ''}"

def main():
  arguments = sys.argv[1:]
  platform_classes = jdk()
  surfaces = {platform: Surface(platform) for platform in PLATFORMS}

  if arguments[:1] == ['--surfaces']:
    for platform, surface in surfaces.items():
      by_module = collections.defaultdict(list)
      for cls in sorted(surface.parents):
        if '$' not in cls and cls in platform_classes: by_module[platform_classes[cls]].append(cls)
      totals = collections.Counter(module for cls, module in platform_classes.items()
                                   if '$' not in cls and cls.startswith(('java/', 'javax/')))
      path = os.path.join(ROOT, 'etc', 'hosts', surface.name + '.tsv')
      with open(path, 'w') as file:
        file.write(f'# The classes of the Java platform which {os.path.basename(surface.jar)} defines, by the\n')
        file.write('# Java module which has each. Written by etc/check-host-reach.py --surfaces; the members\n')
        file.write(f'# of each are in out/hosts/{surface.name}.members.tsv.\n')
        for module in sorted(by_module):
          file.write(f'#\n# {module}: {len(by_module[module])} of {totals[module]} classes\n')
          for cls in by_module[module]: file.write(f"{module}\t{cls.replace('/', '.')}\t{len(surface.methods[cls])}\n")
      print(f'wrote {os.path.relpath(path, ROOT)}')
    return

  declared = modules()
  table = {}
  for (project, module), details in declared.items():
    row = {}
    jvm = reach(project, module, 'jvm', platform_classes)
    row['jvm'] = jvm
    for platform, surface in surfaces.items():
      own = reach(project, module, platform, platform_classes) if platform in details['universes'] else None
      used = own if own is not None else jvm
      row[platform] = None if used is None else sorted(r for r in used if not surface.has(r))
      row[platform + '-own'] = own is not None
    table[(project, module)] = row

  def requires(row):
    return sorted({platform_classes[r[1]] for r in (row['jvm'] or []) if r[1] in platform_classes})

  if arguments[:1] in (['--releases'], ['--since']):
    releases = Releases()
    if arguments[0] == '--since':
      project, module = arguments[1].split('/')
      for reference in sorted(table[(project, module)]['jvm'] or []):
        if not releases.has(Releases.FIRST, reference):
          first = next((r for r in range(Releases.FIRST, Releases.LAST + 1) if releases.has(r, reference)), None)
          print(f'{first}\t{show(reference)}')
      return
    for (project, module), row in table.items():
      if row['jvm'] is not None: print(f"{project}/{module}\t{releases.earliest(row['jvm'])}")
    return

  if arguments[:1] == ['--requires']:
    for (project, module), row in table.items():
      if row['jvm'] is not None: print(f"{project}/{module}\t{' '.join(requires(row))}")
    return

  if arguments[:1] == ['--missing']:
    project, module = arguments[1].split('/')
    for platform in PLATFORMS:
      missing = table[(project, module)][platform]
      print(f"{platform}: {'not compiled' if missing is None else len(missing)}")
      for reference in missing or []: print('  ' + show(reference))
    return

  # A module fits a platform if nothing it uses is missing there, and each module of the
  # build it includes or requires fits too.
  def fits(key, platform, seen=()):
    if key in seen or key not in table: return True
    row = table[key]
    if row[platform] is None: return None
    if row[platform]: return False
    results = [fits(need, platform, seen + (key,)) for need in needs(declared[key], platform)]
    if False in results: return False
    return None if None in results else True

  if arguments[:1] == ['--candidates']:
    for platform in PLATFORMS:
      for key, details in declared.items():
        if platform not in details['universes'] and not details['any'] and fits(key, platform):
          print(f'{platform}\t{key[0]}/{key[1]}')
    return

  print('module\tjava modules\tsjsir declared\tsjsir missing\tnir declared\tnir missing')
  for (project, module), row in table.items():
    if row['jvm'] is None:
      print(f'{project}/{module}\tnot compiled'); continue
    cells = [f'{project}/{module}', ' '.join(requires(row))]
    for platform in PLATFORMS:
      cells.append('yes' if platform in declared[(project, module)]['universes'] else 'no')
      cells.append('?' if row[platform] is None else str(len(row[platform])))
    print('\t'.join(cells))

if __name__ == '__main__': main()
