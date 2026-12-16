#!/usr/bin/env python3
# Writes lib/cosmopolite/src/core/cosmopolite.languages.scala: a type and a value for each
# language which has a two-letter code in the IANA Language Subtag Registry, the list which
# BCP 47 language tags (an `Accept-Language` header, the `lang` attribute) are made from. A
# code which the registry marks as deprecated is left out; a language's name is the first of
# its descriptions there.
#
#     python3 etc/generate-languages.py [registry-file]
#
# With no file, the registry is fetched from IANA. Run it when the registry gains a language,
# and commit the file it writes.

import os, re, sys, urllib.request

registry_url = "https://www.iana.org/assignments/language-subtag-registry/language-subtag-registry"
root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
target = os.path.join(root, "lib/cosmopolite/src/core/cosmopolite.languages.scala")
header_source = os.path.join(root, "lib/cosmopolite/src/core/cosmopolite.Language.scala")

# The sort orders which are not the root collation's are written by hand, in
# `cosmopolite.Collatable.scala`; a language named here is given the one named.
tailored = {"es": "spanish", "pl": "polish"}

if len(sys.argv) > 1: text = open(sys.argv[1], encoding="utf-8").read()
else: text = urllib.request.urlopen(registry_url).read().decode("utf-8")

date = re.match(r"File-Date: (\S+)", text).group(1)
languages = []

for record in text.split("\n%%\n")[1:]:
    fields = {}

    # A long value continues on a following line which starts with spaces.
    for line in re.sub(r"\n +", " ", record).split("\n"):
        match = re.match(r"([A-Za-z-]+): (.*)$", line)
        if match: fields.setdefault(match.group(1), match.group(2))

    code = fields.get("Subtag", "")

    if fields.get("Type") == "language" and len(code) == 2 and "Deprecated" not in fields:
        languages.append((code, fields["Description"]))

languages.sort()
header = open(header_source, encoding="utf-8").read().split("package cosmopolite")[0]

body = [
    "package cosmopolite",
    "",
    "import anticipation.*",
    "import gossamer.*",
    "",
    "// Written by `etc/generate-languages.py` from the IANA Language Subtag Registry of",
    f"// {date}: the {len(languages)} languages which have a two-letter code. Do not edit it by hand.",
    "//",
    "// Each language is a value, and a type of the same name which stands for it in the type of",
    "// a `Polyglot` or a `Locale`. Many of the codes are also words used elsewhere (`is`, `as`,",
    "// `to`, `or`), so a language is imported by name: `import languages.{en, fr}`.",
    "object languages:",
    "  // A language's sort order is the root collation's, unless it is given its own. (The types",
    "  // are written without `is`, which is Icelandic here.)",
    "  given collatable: [language] => (Collatable { type Self = language }) = Collatable.root[language]",
]

for code, collation in sorted(tailored.items()):
    body.append(f"  given {code}Collatable: (Collatable {{ type Self = {code} }}) = Collatable(Collatable.{collation})")

body += [
    "",
    "  // The language which a type stands for, sorting text as that type's `Collatable` has it.",
    "  private final class Coded[code](code: Text, name: Text)",
    "    ( using collatable: Collatable { type Self = code } )",
    "  extends Language(code, name):",
    "    type Code = code",
    "    def collation: Collation = collatable.collation",
]

for code, name in languages:
    body += [
        "",
        f"  type {code}",
        f'  val {code}: Language {{ type Code = {code} }} = Coded[{code}](t"{code}", t"{name}")',
    ]

open(target, "w", encoding="utf-8").write(header + "\n".join(body) + "\n")
print(f"{len(languages)} languages written to {os.path.relpath(target, root)}")
