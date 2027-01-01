#!/usr/bin/env python3
"""American and British spelling in the documentation.

The English documentation (`en` in the Jiku store) is written in American English, as
doc/standards/style.md requires, and its British dialect `en/GB` differs from it only in
spelling. Both are kept so by this one table of word pairs, used four ways:

  --check [<dir>]   report every British spelling in the prose of <dir> (by default out/doc,
                    which `make docs` exports), and fail if there is one
  --to-us <dir>     rewrite the prose of every document in <dir> in American spelling
  --to-gb <dir>     rewrite it in British spelling: run it over a checkout of `en/GB`
  --compare <en> <gb>   fail unless the British documents in <gb> are the conversion of the
                    English ones in <en>, both as exported from the store (`make translations`)

Only prose is rewritten. Code fences (except ```tabular, whose cells are prose), inline code,
link targets, URLs and HTML tags are left exactly as they are, as are words which are joined
to code (`.color`, `color(`, `colorScheme`) and capitalized words that name a Scala definition
in lib/, such as `Color`. The table is a list of explicit pairs, never a pattern, so a word it
does not name is never changed: a new word with two spellings is added to PAIRS.

A word whose British spelling depends on its sense is left out: `license` and `licenses` (a
British verb, but `licence` as a noun), `program` (British in computing), `dialog` (British for a
dialog box), `artifact` (as built), `analog`, and `meter` except as a unit. So are words where
the British usage is a matter of style rather than spelling, such as `toward` and `spelled`.
"""

import difflib, os, re, sys, glob

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

# Stems which take -ize in American and -ise in British spelling, with the endings they take.
IZE = '''
  amortiz atomiz authoriz autocapitaliz canonicaliz capitaliz categoriz centraliz characteriz
  criticiz customiz daemoniz deprioritiz emphasiz externaliz finaliz generaliz globaliz harmoniz
  initializ internationaliz italiciz legitimiz lineariz localiz magnetiz materializ maximiz
  memoriz memoiz minimiz moderniz monetiz neutraliz normaliz optimiz organiz parameteriz
  parenthesiz polariz prioritiz quantiz randomiz rasteriz realiz recapitaliz recogniz relativiz
  reorganiz sanitiz serializ deserializ specializ stabiliz standardiz summariz synchroniz
  synthesiz theoriz tokeniz trivializ unauthoriz uncapitaliz uninitializ unrecogniz unorganiz
  utiliz vectoriz visualiz vocaliz apologiz arithmetiz determiniz skolemiz dequantiz
  minimiz canoniz energiz fertiliz mobiliz patroniz penaliz populariz
'''.split()

IZE_ENDINGS = ['e', 'es', 'ed', 'ing', 'er', 'ers', 'ation', 'ations', 'able', 'ability']

YZE = 'analy paraly cataly'.split()
# Not -es: British `analyses` is also the plural of `analysis`, in both spellings.
YZE_ENDINGS = ['e', 'ed', 'ing', 'er', 'ers']

# American → British, for every other class: -or/-our, -er/-re, -og/-ogue, -ense/-ence, doubled
# consonants, and the rest. Each inflection is listed, so that nothing is guessed.
PAIRS = '''
  color colour  colors colours  colored coloured  coloring colouring  colorful colourful
  colorless colourless  colorings colourings  discolored discoloured  multicolored multicoloured
  behavior behaviour  behaviors behaviours  behavioral behavioural  behaviorally behaviourally
  favor favour  favors favours  favored favoured  favoring favouring  favorite favourite
  favorites favourites  favorable favourable  unfavorable unfavourable  disfavor disfavour
  honor honour  honors honours  honored honoured  honoring honouring  honorable honourable
  dishonor dishonour  dishonored dishonoured
  neighbor neighbour  neighbors neighbours  neighboring neighbouring  neighborhood neighbourhood
  neighborhoods neighbourhoods
  labor labour  labors labours  labored laboured  laborious laborious
  armor armour  armors armours  armored armoured  armoring armouring  unarmored unarmoured
  flavor flavour  flavors flavours  flavored flavoured  flavoring flavouring
  rumor rumour  rumors rumours  vigor vigour  harbor harbour  harbors harbours  odor odour
  endeavor endeavour  endeavors endeavours  valor valour  splendor splendour  candor candour
  clamor clamour  parlor parlour  savior saviour  tumor tumour  vapor vapour  vapors vapours
  center centre  centers centres  centered centred  centering centring  recenter recentre
  centered centred  off-center off-centre
  fiber fibre  fibers fibres  theater theatre  theaters theatres  somber sombre  specter spectre
  caliber calibre  luster lustre  saber sabre  maneuver manoeuvre  maneuvers manoeuvres
  liter litre  liters litres  milliliter millilitre  milliliters millilitres  centiliter centilitre
  centimeter centimetre  centimeters centimetres  millimeter millimetre  millimeters millimetres
  kilometer kilometre  kilometers kilometres  micrometer micrometre  micrometers micrometres
  nanometer nanometre  nanometers nanometres  decimeter decimetre
  catalog catalogue  catalogs catalogues  cataloged catalogued  cataloging cataloguing
  defense defence  defenses defences  offense offence  offenses offences  pretense pretence
  labeled labelled  labeling labelling  labeler labeller  relabeled relabelled
  relabeling relabelling  unlabeled unlabelled  mislabeled mislabelled
  modeled modelled  modeling modelling  modeler modeller  unmodeled unmodelled  remodeled remodelled
  canceled cancelled  canceling cancelling  traveled travelled  traveling travelling
  traveler traveller  travelers travellers  signaled signalled  signaling signalling
  marshaled marshalled  marshaling marshalling  unmarshaled unmarshalled  unmarshaling unmarshalling
  fueled fuelled  fueling fuelling  leveled levelled  leveling levelling  channeled channelled
  channeling channelling  tunneled tunnelled  tunneling tunnelling  totaled totalled
  totaling totalling  dialed dialled  dialing dialling  equaled equalled  equaling equalling
  funneled funnelled  funneling funnelling  counseled counselled  rivaled rivalled
  unraveled unravelled  unraveling unravelling  quarreled quarrelled  initialed initialled
  jewelry jewellery  woolen woollen
  fulfill fulfil  fulfills fulfils  fulfillment fulfilment  enroll enrol  enrollment enrolment
  skillful skilful  willful wilful  installment instalment
  gray grey  grays greys  grayed greyed  grayscale greyscale  grayish greyish
  aluminum aluminium  skeptical sceptical  skeptic sceptic  cozy cosy  plow plough
  mold mould  molds moulds  molded moulded  aging ageing  acknowledgment acknowledgement
  acknowledgments acknowledgements  manoeuvre manoeuvre  sulfur sulphur  pajamas pyjamas
  maneuvering manoeuvring  maneuvered manoeuvred  mustache moustache  esthetic aesthetic
  encyclopedia encyclopaedia  enology oenology  anemia anaemia  anesthetic anaesthetic
  analyzability analysability
'''.split()

def build():
  us_to_gb = {}
  for stem in IZE:
    for ending in IZE_ENDINGS:
      us_to_gb[stem + ending] = stem[:-1] + 's' + ending
  for stem in YZE:
    for ending in YZE_ENDINGS:
      us_to_gb[stem + 'z' + ending] = stem + 's' + ending
  for us, gb in zip(PAIRS[0::2], PAIRS[1::2]):
    if us != gb: us_to_gb[us] = gb
  gb_to_us = {gb: us for us, gb in us_to_gb.items()}
  gb_to_us.update(metre='meter', metres='meters')
  return us_to_gb, gb_to_us

US_TO_GB, GB_TO_US = build()

# `meter` is a unit, which British spelling writes `metre`, and an instrument, which it does not:
# the gauges of ultimatum are meters in both. So it becomes `metre` only after a number, or a word
# which makes it a unit.
UNIT = {'meter': 'metre', 'meters': 'metres'}
UNIT_CONTEXT = re.compile(r'(?:\d|\b(?:square|cubic|per|newton|coulomb|joule|kilogram|in|tenths?|'
                          r'hundredths?|thousandths?|one|two|three|ten|hundred|thousand|million))[\s-]*$',
                          re.IGNORECASE)

def identifiers():
  """Every capitalized name defined or used in Scala source under lib/."""
  names = set()
  for path in glob.glob(os.path.join(ROOT, 'lib/*/src/**/*.scala'), recursive=True):
    with open(path, encoding='utf-8', errors='replace') as file:
      names.update(re.findall(r'\b[A-Z][A-Za-z0-9]*\b', file.read()))
  return names

# The spans of a line which are code, not prose: inline code (any number of backticks), link
# targets, autolinks and URLs, and HTML tags.
CODE = re.compile(r'(`+).*?\1|\]\([^)]*\)|<[^>\s]+>|https?://\S+|<[A-Za-z/][^>]*>')
WORD = re.compile(r"[A-Za-z]+(?:-[A-Za-z]+)*")
# In a TEL document, the lines which name something rather than describe it: the registry of error
# codes in errors/bolt.tel (`variant 7 request-cancelled`), and references to other modules.
TEL_NAMES = re.compile(r'^\s*(?:variant|subdivision|error|symbol|source|refer|base|import|project)\s')
FENCE = re.compile(r'^(\s*)(```+|~~~+)\s*([A-Za-z]*)')

def convert_word(word, table, protected):
  key = word.lower()
  if key not in table: return None
  target = table[key]
  if word == key: return target
  if word == key.capitalize():
    if word in protected: return None
    return target.capitalize()
  if word == key.upper(): return target.upper()
  return None

def convert_prose(text, table, protected, found):
  def replace(match):
    word = match.group(0)
    start, end = match.span()
    before = text[start - 1] if start > 0 else ' '
    after = text[end] if end < len(text) else ' '
    after2 = text[end + 1] if end + 1 < len(text) else ' '
    # A word joined to code: `.color`, `color(`, `color[`, `color.size`, `_color`, `color_`.
    if before in '._$#@/\\' or after in '([_$=' or (after == '.' and after2.isalpha()):
      return word
    parts = word.split('-')
    out = []
    for position, part in enumerate(parts):
      new = convert_word(part, table, protected)
      if new is None and table is US_TO_GB and part.lower() in UNIT:
        context = text[:start] + '-'.join(parts[:position]) + ('-' if position else '')
        if UNIT_CONTEXT.search(context): new = convert_word(part, UNIT, protected)
      if new is None: out.append(part)
      else:
        found.append((part, new))
        out.append(new)
    return '-'.join(out)
  return WORD.sub(replace, text)

def convert_line(line, table, protected, found, tick=None):
  """Convert the prose of one line. `tick` is the backtick run of inline code left open by an
  earlier line of the paragraph, and the result says which is left open by this one."""
  pieces, last = [], 0
  if tick is not None:
    close = re.search(r'(?<!`)' + tick + r'(?!`)', line)
    if close is None: return line, tick
    pieces.append(line[:close.end()])
    last = close.end()
  for match in CODE.finditer(line, last):
    pieces.append(convert_prose(line[last:match.start()], table, protected, found))
    pieces.append(match.group(0))
    last = match.end()
  rest = line[last:]
  opening = re.search(r'`+', rest)
  if opening is not None:
    pieces.append(convert_prose(rest[:opening.start()], table, protected, found))
    pieces.append(rest[opening.start():])
    return ''.join(pieces), opening.group(0)
  pieces.append(convert_prose(rest, table, protected, found))
  return ''.join(pieces), None

def code_spans(line):
  return sorted(match.group(0) for match in CODE.finditer(line))

def convert_text(text, table, protected, report=None, tel=False):
  lines = text.split('\n')
  fence = tick = None
  for index, line in enumerate(lines):
    if not line.strip(): tick = None
    match = FENCE.match(line)
    if fence is None and match:
      fence = (match.group(2)[0], len(match.group(2)), match.group(3))
      continue
    if fence is not None and match and match.group(2)[0] == fence[0] \
        and len(match.group(2)) >= fence[1] and not match.group(3):
      fence = None
      continue
    if fence is not None and fence[2] != 'tabular': continue
    if tel and TEL_NAMES.match(line): continue
    found = []
    new, tick = convert_line(line, table, protected, found, tick)
    if found:
      if code_spans(new) != code_spans(line) or new.count('`') != line.count('`'):
        raise SystemExit(f'spelling: code changed in line {index + 1}: {line!r}')
      if report is not None: report(index + 1, line, found)
      lines[index] = new
  return '\n'.join(lines)

def documents(directory):
  for path in sorted(glob.glob(os.path.join(directory, '**/*'), recursive=True)):
    # tags.md is the index of tags, whose names are identifiers, not prose.
    if os.path.isfile(path) and path.endswith(('.md', '.tel')) \
        and os.path.relpath(path, directory) != 'tags.md':
      yield path

def rewrite(directory, table):
  protected = identifiers()
  changed = 0
  for path in documents(directory):
    with open(path, encoding='utf-8') as file: text = file.read()
    new = convert_text(text, table, protected, tel=path.endswith('.tel'))
    if new != text:
      with open(path, 'w', encoding='utf-8') as file: file.write(new)
      changed += 1
  print(f'spelling: rewrote {changed} documents in {directory}')

def check(directory):
  if not os.path.isdir(directory):
    sys.exit(f'spelling: {directory} is missing: run `make docs` to export the documentation')
  protected = identifiers()
  problems = []
  for path in documents(directory):
    with open(path, encoding='utf-8') as file: text = file.read()
    relative = os.path.relpath(path, directory)
    def report(number, line, found):
      words = ', '.join(f'{old} → {new}' for old, new in found)
      problems.append(f'{relative}:{number}: {words}')
    convert_text(text, GB_TO_US, protected, report, tel=path.endswith('.tel'))
  for problem in problems: print(problem, file=sys.stderr)
  if problems:
    sys.exit(f'spelling: {len(problems)} lines of the English use British spelling, which '
             'doc/standards/style.md does not allow; `python3 etc/spelling.py --to-us doc` '
             'corrects them, and `en/GB` is where British spelling belongs')

def compare(english, british):
  """Fail unless every document in `british` is the conversion of the one in `english`."""
  for directory in (english, british):
    if not os.path.isdir(directory): sys.exit(f'spelling: {directory} is missing')
  protected = identifiers()
  def relative(directory): return {os.path.relpath(path, directory) for path in documents(directory)}
  ours, theirs = relative(english), relative(british)
  problems = [f'{name}: only in {english if name in ours else british}' for name in ours ^ theirs]
  for name in ours & theirs:
    with open(os.path.join(english, name), encoding='utf-8') as file: text = file.read()
    with open(os.path.join(british, name), encoding='utf-8') as file: actual = file.read()
    expected = convert_text(text, US_TO_GB, protected, tel=name.endswith('.tel'))
    if actual != expected:
      changes = [line for line in difflib.ndiff(expected.split('\n'), actual.split('\n'))
                 if line[:2] in ('- ', '+ ')]
      problems.append(f'{name}: {len(changes)} lines differ, the first `{changes[0].strip()}`')
  for problem in sorted(problems): print(f'spelling: {problem}', file=sys.stderr)
  if problems:
    sys.exit(f'spelling: {len(problems)} documents of the British English are not the conversion of '
             'the English (`-` is the conversion, `+` is what is stored)')
  print(f'spelling: the British English is the conversion of the English in {len(ours)} documents')

def main(arguments):
  if arguments[:1] == ['--check']:
    check(arguments[1] if len(arguments) > 1 else os.path.join(ROOT, 'out/doc'))
  elif len(arguments) == 3 and arguments[0] == '--compare': compare(arguments[1], arguments[2])
  elif len(arguments) == 2 and arguments[0] == '--to-us': rewrite(arguments[1], GB_TO_US)
  elif len(arguments) == 2 and arguments[0] == '--to-gb': rewrite(arguments[1], US_TO_GB)
  else: sys.exit(__doc__)

if __name__ == '__main__': main(sys.argv[1:])
