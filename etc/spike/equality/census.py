import re, sys, collections
sites = {}   # (file,line,col,kind) -> type
loc = {}
for path in sys.argv[1:]:
    for line in open(path, errors='replace'):
        m = re.match(r'^(\d+)\] \[warn\] (lib/\S+|src/\S+):(\d+):(\d+)', line)
        if m: loc[m.group(1)] = (m.group(2), m.group(3), m.group(4)); continue
        m = re.match(r'^(\d+)\] (SPIKE-(?:UNIVERSAL|FLOAT)) (.*)$', line)
        if m and m.group(1) in loc:
            sites[loc[m.group(1)] + (m.group(2),)] = m.group(3)
def clean(t):
    t = re.sub(r'\s*@scala\.caps\.internal\.\w+', '', t)
    t = re.sub(r'\^\{[^}]*\}|\^', '', t)
    t = re.sub(r'\b(?:[a-z_][\w$]*\.)+', '', t)      # drop package/prefix paths
    return t.strip()
def leaves(t):
    # split a type into the nominal leaves under tuples, unions, intersections and known containers
    out = []; depth = 0; cur = ''
    def flush(s):
        s = s.strip()
        if not s: return
        m = re.match(r'^(Tuple\d+|List|Set|Map|Sequence|Ledger|Chain|Optional|Option|Some|Seq|Array|Progression|\*:)\[(.*)\]$', s)
        if m: out.extend(leaves(m.group(2))); return
        if s.startswith('(') and s.endswith(')'): out.extend(leaves(s[1:-1])); return
        out.append(re.sub(r'\[.*\]$', '[…]', s))
    for ch in t:
        if ch in '[(': depth += 1
        if ch in '])': depth -= 1
        if depth == 0 and ch in ',|&': flush(cur); cur = ''
        else: cur += ch
    flush(cur)
    return out
kinds = collections.Counter(k[3] for k in sites)
print(kinds)
mods = collections.Counter((k[0].split('/')[1], 'test' if '/src/test/' in k[0] else 'core', k[3]) for k in sites)
whole = collections.Counter(); leaf = collections.Counter(); leafsites = collections.Counter()
for k, t in sites.items():
    if k[3] != 'SPIKE-UNIVERSAL': continue
    c = clean(t); whole[c] += 1
    for l in set(leaves(c)): leaf[l] += 1
if '--whole' in sys.argv or True:
    print('distinct whole types', len(whole), 'distinct leaves', len(leaf))
    print('--- top whole'); [print(n, t[:110]) for t, n in whole.most_common(40)]
    print('--- top leaves'); [print(n, t[:110]) for t, n in leaf.most_common(80)]
