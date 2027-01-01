#!/usr/bin/env python3
"""Rewrites what `Text` and `String` being one type makes unnecessary:

  t"…", where nothing is substituted      to "…"
  text.s                                  to text
  "…".tt, and what Java returned, .nn.tt  to the same without `.tt`

It reads each file as Scala's own tokens, so what is inside a string or a comment is left, and
what is inside a substitution is not. A literal is left as it is if its text would change: if it
has an escape Scala does not know (`\\e`), or is triple-quoted and has any escape.

  etc/plain-literals.py [--check] FILE…      # `--check` counts, and changes nothing
  etc/plain-literals.py --fences FILE…       # the ```scala fences of Markdown documents
"""
import re
import sys

ESCAPES = re.compile(r'(?:[^\\]|\\[nrtb"\\]|\\u[0-9a-fA-F]{4})*', re.S)
WORD = re.compile(r'[A-Za-z_][A-Za-z0-9_]*')


class Rewriter:
    def __init__(self, source):
        self.source = source
        self.literals = self.kept = self.conversions = 0

    def text(self):
        out, _ = self.code(0, False)
        return out

    # The source from `i`, to its end or, in a substitution, to the brace which closes it
    def code(self, i, nested):
        s, out, depth = self.source, [], 0

        while i < len(s):
            c = s[i]
            if s.startswith('//', i):
                end = s.find('\n', i)
                end = len(s) if end < 0 else end
                out.append(s[i:end])
                i = end
            elif s.startswith('/*', i):
                level, end = 1, i + 2
                while level and end < len(s):
                    if s.startswith('/*', end): level, end = level + 1, end + 2
                    elif s.startswith('*/', end): level, end = level - 1, end + 2
                    else: end += 1
                out.append(s[i:end])
                i = end
            elif c == '"':
                end = self.plain(i)
                out.append(s[i:end])
                i = self.untext(end, out)
            elif c == '`':
                end = s.index('`', i + 1) + 1
                out.append(s[i:end])
                i = end
            elif c == "'":
                match = re.compile(r"'(?:\\u[0-9a-fA-F]{4}|\\.|[^\\\n])'", re.S).match(s, i)
                end = match.end() if match else i + 1
                out.append(s[i:end])
                i = end
            elif WORD.match(c):
                end = WORD.match(s, i).end()
                word = s[i:end]
                if end < len(s) and s[end] == '"':
                    literal, i = self.interpolated(end)
                    plain = self.unprefixed(literal) if word == 't' else None
                    if word == 't' and plain is None and '${' not in literal and '$' not in literal:
                        self.kept += 1
                    if plain is None: out.append(word + literal)
                    else:
                        self.literals += 1
                        out.append(plain)
                        i = self.untext(i, out)
                elif word == 's' and out and out[-1] == '.' and s[i - 1] == '.' \
                        and not (end < len(s) and s[end] in '(['):
                    out.pop()
                    self.conversions += 1
                    i = end
                    # `.s.tt` is a conversion there and back
                    i = self.untext(i, out)
                elif word == 'nn' and out and out[-1] == '.':
                    out.append(word)
                    i = self.untext(end, out)
                else:
                    out.append(word)
                    i = end
            elif c == '{':
                depth += 1
                out.append(c)
                i += 1
            elif c == '}':
                if nested and depth == 0: return ''.join(out), i
                depth -= 1
                out.append(c)
                i += 1
            else:
                out.append(c)
                i += 1

        return ''.join(out), i

    # Past a `.tt` at `i`
    def untext(self, i, out):
        match = re.compile(r'\.tt\b').match(self.source, i)
        if not match: return i
        self.conversions += 1
        return match.end()

    def plain(self, i):
        s = self.source
        if s.startswith('"""', i): return self.triple(s.index('"""', i + 3))
        i += 1
        while s[i] != '"': i += 2 if s[i] == '\\' else 1
        return i + 1

    # The end of a triple-quoted string which closes at `i`, where its last quotes may be its own
    def triple(self, i):
        while self.source.startswith('"', i + 3): i += 1
        return i + 3

    # An interpolated string whose quotes open at `i`: rewritten within, and where it ends
    def interpolated(self, i):
        s = self.source
        quotes = '"""' if s.startswith('"""', i) else '"'
        out = [quotes]
        i += len(quotes)
        while True:
            if s.startswith(quotes, i):
                end = self.triple(i) if quotes == '"""' else i + 1
                out.append(s[i:end])
                return ''.join(out), end
            if s.startswith('$$', i) or s.startswith('$"', i):
                out.append(s[i:i + 2])
                i += 2
            elif s.startswith('${', i):
                inner, i = self.code(i + 2, True)
                out.append('${' + inner + '}')
                i += 1
            elif s[i] == '\\' and quotes == '"':
                out.append(s[i:i + 2])
                i += 2
            else:
                out.append(s[i])
                i += 1

    # A `t` literal without its prefix, or `None` if it must keep it
    def unprefixed(self, literal):
        triple = literal.startswith('"""')
        body = literal[3:-3] if triple else literal[1:-1]
        if '$' in body.replace('$$', ''): return None
        body = body.replace('$$', '$')
        if triple and '\\' in body: return None
        if not triple and not ESCAPES.fullmatch(body): return None
        return ('"""' if triple else '"') + body + ('"""' if triple else '"')


def main(arguments):
    check = '--check' in arguments
    fences = '--fences' in arguments
    totals = [0, 0, 0]

    for path in (argument for argument in arguments if not argument.startswith('--')):
        with open(path, encoding='utf-8', newline='') as file: source = file.read()

        def rewrite(text):
            rewriter = Rewriter(text)
            result = rewriter.text()
            totals[0] += rewriter.literals
            totals[1] += rewriter.kept
            totals[2] += rewriter.conversions
            return result

        try:
            if fences:
                result = re.sub(r'(?ms)^(```scala[^\n]*\n)(.*?)(^```)',
                                lambda m: m[1] + rewrite(m[2]) + m[3], source)
            else: result = rewrite(source)
        except (IndexError, ValueError):
            print(f'{path}: not read to its end, and left as it is', file=sys.stderr)
            continue

        if result != source and not check:
            with open(path, 'w', encoding='utf-8', newline='') as file: file.write(result)

    print(f'{totals[0]} literals made plain, {totals[1]} kept for an escape, '
          f'{totals[2]} conversions dropped')


if __name__ == '__main__': main(sys.argv[1:])
