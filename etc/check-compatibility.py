#!/usr/bin/env python3
"""Check the compatibility table in etc/compatibility.tel against build.mill and against its own
rules, and fail if either is broken (roadmap item plat-1).

The table is written by hand: one `feature` for each thing a user may want to do, the libraries
under lib/ which supply it, and a cell for each platform on which it is not a plain tick. This
script derives, from build.mill, what each library is compiled for: a component's
`scalaJs`/`scalaNative` overrides (defaults: `scalaJs = true`, `scalaNative = scalaJs`) and its
`sources`/`jsSources`/`nativeSources` source sets decide whether the library's primary component
(`core`, or the first declared) cross-compiles, and whether its platform functionality has a
backend there or only on the JVM. For each platform that gives one of:

    yes   the primary component cross-compiles, and its platform functionality is available
    core  the primary component cross-compiles, but the backend is JVM-only (a `jvm`
          submodule, or a `*-jvm` source set with no replacement for the platform)
    no    the primary component is JVM-only
    wasi  (WebAssembly only) the library has a WASI backend submodule
    js    (WebAssembly only) it has none, and compiles through Scala.js as it does for `js`

and a row of the table may then say, of every library it names:

    yes, wasi, js   yes, partial, unverified or inapplicable
    core            partial, no, unverified or inapplicable
    no              no or inapplicable

so that support which the build does not have cannot be claimed, and support which the build
gains cannot go unrecorded. The other rules are those the schema at the head of the table
lists: every name a row uses is declared, every library is in exactly one row, and a cell has
only the members its verdict admits.

Usage:
    python3 etc/check-compatibility.py            # check etc/compatibility.tel; exit 1 on a fault
    python3 etc/check-compatibility.py --table    # print the matrix derived from build.mill
    python3 etc/check-compatibility.py --rows     # print each row's verdict for every platform
Run by `make build`.
"""
import os, re, sys

BUILD = 'build.mill'
TEL = 'etc/compatibility.tel'
COLUMNS = ['module', 'jvm', 'js', 'native', 'wasm', 'submodules']

LIBRARY = re.compile(r'^object (\w+) extends Library', re.M)
COMPONENT = re.compile(
    r'^  object (`?\w+`?)\s*(?:\n\s*)?extends\s+(\w+)(.*?)(?=^  object |\Z)', re.M | re.S)
FLAG = {platform: re.compile(r'override def scala%s\s*=\s*(true|false)' % platform)
        for platform in ('Js', 'Native')}
SOURCES = re.compile(r'override def (sources|jsSources|nativeSources)\s*=\s*Task\.Sources\((.*?)\)', re.S)
SOURCE_DIR = re.compile(r'os\.up / "([\w-]+)"')

# Which column of the build's matrix decides each platform of the table. A browser's
# WebAssembly is Scala.js's code, and Android and the JVM are not derived from the build.
BUILD_COLUMN = {'js': 'js', 'native': 'native', 'wasm': 'js', 'wasi': 'wasm'}
ALLOWED = {
    'yes': {'yes', 'partial', 'unverified', 'inapplicable'},
    'wasi': {'yes', 'partial', 'unverified', 'inapplicable'},
    'js': {'yes', 'partial', 'unverified', 'inapplicable'},
    'core': {'partial', 'no', 'unverified', 'inapplicable'},
    'no': {'no', 'inapplicable'},
}
# The members of a cell, and the verdicts each may accompany.
MEMBERS = {
    'integration': {'yes', 'partial'}, 'use': {'yes', 'partial'}, 'backend': {'yes', 'partial'},
    'since': {'yes', 'partial'}, 'requires': {'yes', 'partial'}, 'differs': {'yes', 'partial'},
    'evidence': {'yes', 'partial'}, 'lacks': {'partial'}, 'cause': {'no', 'partial'},
    'reason': {'no', 'inapplicable', 'unverified'}, 'roadmap': {'no', 'partial', 'unverified'},
    'note': {'yes', 'partial', 'no', 'inapplicable', 'unverified'},
}


def parse_build():
    text = open(BUILD).read()
    starts = [match.start() for match in LIBRARY.finditer(text)] + [len(text)]
    libraries = {}
    for begin, end in zip(starts, starts[1:]):
        block = text[begin:end]
        name = LIBRARY.match(block).group(1)
        components = {}
        for match in COMPONENT.finditer(block):
            component, kind, body = match.group(1).strip('`'), match.group(2), match.group(3)
            if kind not in ('Component', 'BareComponent'):
                continue
            js = FLAG['Js'].search(body)
            js = js.group(1) == 'true' if js else True
            native = FLAG['Native'].search(body)
            native = native.group(1) == 'true' if native else js
            # `None`: not overridden — the platform compiles the JVM module's `sources` as they are.
            sources = {'sources': [], 'jsSources': None, 'nativeSources': None}
            for sources_match in SOURCES.finditer(body):
                sources[sources_match.group(1)] = SOURCE_DIR.findall(sources_match.group(2))
            components[component] = {'js': js, 'native': native, 'sources': sources}
        libraries[name] = components
    return libraries


def platform_cell(components, primary, platform):
    """`yes`, `core` or `no` for one platform (`js` or `native`)."""
    if not primary[platform]:
        return 'no'
    sources = primary['sources']
    platform_sets = sources['jsSources' if platform == 'js' else 'nativeSources']
    # A platform source set naming a replacement for the JVM backend (`core-native`, `native`,
    # `core-portable`, …) is a backend of its own; one that only drops the `*-jvm` set, or a
    # `jvm` sibling component that this platform excludes, leaves the functionality JVM-only.
    if platform_sets:
        return 'yes'
    if platform_sets == [] and any(name.endswith('-jvm') for name in sources['sources']):
        return 'core'
    jvm = components.get('jvm')
    if jvm is not None and not jvm[platform]:
        return 'core'
    return 'yes'


def submodules(components, primary_name, primary):
    parts = []
    sets = sorted(set(sum((names or [] for names in primary['sources'].values()), [])))
    if sets:
        parts.append('backends: ' + '+'.join(sets))
    # Every other component whose platform pair differs from the primary's, by its own pair.
    LABELS = {(False, False): 'JVM-only', (True, False): 'JS-only', (False, True): 'Native-only',
              (True, True): 'everywhere'}
    groups = {label: [] for label in LABELS.values()}
    for name, component in components.items():
        pair = (component['js'], component['native'])
        if name != primary_name and pair != (primary['js'], primary['native']):
            groups[LABELS[pair]].append(name)
    for label, names in groups.items():
        if names:
            parts.append('%s: %s' % (label, ', '.join(names)))
    return '; '.join(parts)


def build_matrix():
    """One row per library under lib/: its name, then `jvm`, `js`, `native`, `wasm`, `submodules`."""
    libraries = parse_build()
    rows = []
    for library in sorted(os.listdir('lib')):
        components = libraries.get(library, {})
        if not components:
            rows.append([library, 'yes', '?', '?', '?', ''])
            continue
        primary_name = 'core' if 'core' in components else next(iter(components))
        primary = components[primary_name]
        js = platform_cell(components, primary, 'js')
        native = platform_cell(components, primary, 'native')
        if any(name in components for name in ('wasi', 'wasm')):
            wasm = 'wasi'
        else:
            wasm = {'yes': 'js', 'core': 'core', 'no': 'no'}[js]
        rows.append([library, 'yes', js, native, wasm, submodules(components, primary_name, primary)])
    return rows


class Node:
    def __init__(self, line, keyword, atoms):
        self.line, self.keyword, self.atoms, self.children, self.text = line, keyword, atoms, [], None

    def all(self, keyword):
        return [child for child in self.children if child.keyword == keyword]

    def one(self, keyword):
        found = self.all(keyword)
        return found[0].atoms[0] if found and found[0].atoms else None


def read_table():
    """The compounds of the table, as a tree. This reads only as much TEL as the table uses:
    two spaces of indentation to a level, a keyword and its atoms on a line, a run of two or more
    spaces after which atoms are divided only by such runs, text indented two levels beneath its
    keyword, and comments. The schema, which is the indented body of the first line, is skipped."""
    lines = open(TEL, encoding='utf-8').read().split('\n')
    if not lines or not lines[0].startswith('tel '):
        sys.exit('%s: line 1 is not a TEL pragma' % TEL)
    index = 1
    while index < len(lines) and (not lines[index].strip() or lines[index].startswith(' ')):
        index += 1
    root = Node(0, '', [])
    stack = [(-1, root)]
    while index < len(lines):
        line = lines[index]
        index += 1
        if not line.strip() or line.lstrip().startswith('#'):
            continue
        indent = len(line) - len(line.lstrip(' '))
        while stack[-1][0] >= indent:
            stack.pop()
        parent_indent, parent = stack[-1]
        if indent >= parent_indent + 4 and parent is not root:
            text = [line[parent_indent + 4:]]
            while index < len(lines) and (not lines[index].strip()
                                          or len(lines[index]) - len(lines[index].lstrip(' ')) >= parent_indent + 4):
                text.append(lines[index][parent_indent + 4:])
                index += 1
            parent.text = '\n'.join(text).rstrip()
            continue
        body = line.strip()
        hard = re.search(r' {2,}', body)
        if hard:
            atoms = body[:hard.start()].split(' ') + re.split(r' {2,}', body[hard.end():])
        else:
            atoms = body.split(' ')
        node = Node(index, atoms[0], atoms[1:])
        parent.children.append(node)
        stack.append((indent, node))
    return root


def check_table(matrix):
    root = read_table()
    faults = []
    fault = lambda node, message: faults.append('%s:%d: %s' % (TEL, node.line, message))

    platforms = {}
    for node in root.all('platform'):
        if not node.atoms or node.atoms[0] in platforms:
            fault(node, 'a platform needs an id which no other has')
            continue
        platforms[node.atoms[0]] = node
    for name, node in platforms.items():
        follows = node.one('follows')
        if follows is not None and (follows not in platforms or follows == name):
            fault(node, 'platform `%s` follows `%s`, which is not another platform' % (name, follows))
        if node.one('default') is None:
            fault(node, 'platform `%s` has no default' % name)
    groups = {node.atoms[0] for node in root.all('group') if node.atoms}

    def verdict(cells, name, seen=()):
        """The verdict a row gives for a platform: its own cell, or the cell of the platform
        which that one follows, or the platform's default."""
        if name in cells:
            return cells[name].atoms[1]
        follows = platforms[name].one('follows')
        if follows in platforms and follows not in seen:
            return verdict(cells, follows, seen + (name,))
        return platforms[name].one('default')

    def check_row(node, label, modules):
        cells = {}
        for cell in node.all('platform'):
            if len(cell.atoms) != 2:
                fault(cell, '%s: a cell is `platform <id> <verdict>`' % label)
                continue
            name, support = cell.atoms
            if name not in platforms:
                fault(cell, '%s: `%s` is not a declared platform' % (label, name))
                continue
            if name in cells:
                fault(cell, '%s: a second cell for `%s`' % (label, name))
            cells[name] = cell
            for member in cell.children:
                admits = MEMBERS.get(member.keyword)
                if admits is not None and support not in admits:
                    fault(member, '%s: `%s` does not belong in a cell which is `%s`' % (label, member.keyword, support))
            present = {member.keyword for member in cell.children}
            if support in ('no', 'inapplicable') and 'reason' not in present:
                fault(cell, '%s: a cell which is `%s` needs a `reason`' % (label, support))
            if support == 'partial' and not present & {'lacks', 'requires', 'differs', 'note'}:
                fault(cell, '%s: a `partial` cell says what makes it partial, with `lacks`, `requires`, `differs` or `note`' % label)
        row = {name: verdict(cells, name) for name in platforms}
        if row.get('jvm') == 'no':
            fault(node, '%s: every library runs on the JVM' % label)
        for name, column in BUILD_COLUMN.items():
            if name not in platforms:
                continue
            for module in modules:
                built = matrix.get(module, {}).get(column, '?')
                if built != '?' and row[name] not in ALLOWED[built]:
                    fault(cells.get(name, node), '%s: `%s` is `%s`, but build.mill makes `%s` `%s` there, which admits only %s'
                          % (label, name, row[name], module, built, ', '.join(sorted(ALLOWED[built]))))
        return row

    rows, owners = [], {}
    for feature in root.all('feature'):
        label = feature.atoms[0] if feature.atoms else '?'
        modules = [node.atoms[0] for node in feature.all('module') if node.atoms]
        if feature.one('group') not in groups:
            fault(feature, '%s: `%s` is not a declared group' % (label, feature.one('group')))
        if not modules:
            fault(feature, '%s: a feature names at least one module' % label)
        for module in modules:
            if module in owners:
                fault(feature, '%s: `%s` is already a module of `%s`' % (label, module, owners[module]))
            owners[module] = label
            if not os.path.isdir(os.path.join('lib', module)):
                fault(feature, '%s: there is no library `%s`' % (label, module))
        parts = feature.all('part')
        if not parts:
            rows.append((label, check_row(feature, label, modules)))
            continue
        if feature.all('platform'):
            fault(feature, '%s: a feature with parts has no cells of its own' % label)
        claimed = {}
        for part in parts:
            part_label = '%s/%s' % (label, part.atoms[0] if part.atoms else '?')
            narrowed = [node.atoms[0] for node in part.all('module') if node.atoms]
            for module in narrowed:
                if module not in modules:
                    fault(part, '%s: `%s` is not a module of the feature' % (part_label, module))
                if module in claimed:
                    fault(part, '%s: `%s` is already a module of `%s`' % (part_label, module, claimed[module]))
                claimed[module] = part_label
            rows.append((part_label, check_row(part, part_label, narrowed)))
        if claimed and set(modules) - set(claimed):
            fault(feature, '%s: no part names %s' % (label, ', '.join(sorted(set(modules) - set(claimed)))))

    for library in sorted(os.listdir('lib')):
        if os.path.isdir(os.path.join('lib', library)) and library not in owners:
            faults.append('%s: no feature names the library `%s`' % (TEL, library))
    return list(platforms), rows, faults


def main():
    built = build_matrix()
    if '--table' in sys.argv:
        for row in [COLUMNS] + built:
            print('\t'.join(row))
        return
    matrix = {row[0]: dict(zip(COLUMNS, row)) for row in built}
    platforms, rows, faults = check_table(matrix)
    if '--rows' in sys.argv:
        print('\t'.join(['row'] + platforms))
        for label, row in rows:
            print('\t'.join([label] + [row[name] or '?' for name in platforms]))
        return
    for message in faults:
        print(message)
    if faults:
        print('%s does not agree with the build or with its own rules: correct the rows named above.' % TEL)
    sys.exit(1 if faults else 0)


if __name__ == '__main__':
    main()
