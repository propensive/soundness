#!/usr/bin/env python3
"""Fail when the fuel on the path was not built with the compiler this build uses.

Fuel compiles the documents' fences, and reads the API out of the jars, with the compiler it
was itself built with. One built with another Proscala than `settings.scalaVersion` in
build.mill reads those jars, more or less, but compiles the fences as that other compiler
would: without the patches and the `-Z` options the libraries were compiled with, so that
samples which are right are reported as wrong (and, across a TASTy change, every entity is
unreadable, which is how 0.80.0 came to be released without its documentation). Nothing else
says so: the failures are ordinary compile errors, in whichever documents use what differs.

The same goes for the compiler's options. `.pyrocosm/fuel/config.tel` lists the ones the
fences are compiled with, by hand, and a `-Z` option the build gains and that list does not
is a behaviour the libraries have and the documents' samples lack: `-Zbare-equality` was one,
and every sample which matched a literal failed for want of a `CanEqual` nothing defines any
more. So every `-Z` option build.mill names must be in that list, or in `UNWANTED` below with
the reason the fences do without it.

The compiler is read from the launcher's manifest, so nothing is run and no daemon is started.
`FUEL` names another executable, as it does for `make fuelcheck`.
"""

import os
import re
import shutil
import sys
import zipfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


# The build's `-Z` options which the fences are not compiled with.
UNWANTED = {
    "-Zdistinct-unions": "a lint: its warnings are for the libraries' own sources",
    "-Zinline-source-maps": "shapes the bytecode's debug information, which no fence keeps",
}


def fail(message):
    print(f"check-fuel-compiler: {message}", file=sys.stderr)
    sys.exit(1)


def build_compiler():
    with open(os.path.join(ROOT, "build.mill"), encoding="utf-8") as source:
        found = re.search(r'^\s*val scalaVersion\s*=\s*"([^"]+)"', source.read(), re.MULTILINE)

    if not found:
        fail("build.mill declares no `scalaVersion`")

    return found.group(1)


def fuel_compilers(executable):
    """The versions of `scala3-compiler` the launcher's manifest names."""
    try:
        with zipfile.ZipFile(executable) as archive:
            manifest = archive.read("META-INF/MANIFEST.MF").decode("utf-8", "replace")
    except (OSError, KeyError, zipfile.BadZipFile) as error:
        fail(f"{executable} is not a fuel launcher whose manifest can be read: {error}")

    # A manifest wraps a long value onto lines which begin with a space.
    unfolded = manifest.replace("\r\n", "\n").replace("\n ", "")
    return sorted(set(re.findall(r"scala3-compiler_3-([^/\s]+?)\.jar", unfolded)))


def check_options():
    with open(os.path.join(ROOT, "build.mill"), encoding="utf-8") as source:
        build = set(re.findall(r'"(-Z[a-z][a-z-]*)"', source.read()))

    with open(os.path.join(ROOT, ".pyrocosm", "fuel", "config.tel"), encoding="utf-8") as source:
        fuel = set(re.findall(r"^scalac-option\s+(-Z[a-z][a-z-]*)\s*$", source.read(), re.MULTILINE))

    missing = sorted(build - fuel - set(UNWANTED))

    if missing:
        fail(
            f"build.mill compiles with {', '.join(missing)}, which .pyrocosm/fuel/config.tel "
            "does not give the fences: add a `scalac-option` line for each, or an entry in "
            "UNWANTED (etc/check-fuel-compiler.py) saying why the fences do without it"
        )


def main():
    check_options()
    name = os.environ.get("FUEL") or "fuel"
    executable = name if os.sep in name else shutil.which(name)

    if not executable or not os.path.isfile(executable):
        fail(f"there is no `{name}` to check: `make tools` installs the one etc/tools pins")

    wanted = build_compiler()
    found = fuel_compilers(executable)

    if not found:
        fail(f"{executable} names no compiler in its manifest")

    if found != [wanted]:
        fail(
            f"{executable} was built with Scala {', '.join(found)}, and build.mill compiles "
            f"with {wanted}: fences would be compiled as another compiler compiles them. "
            "Pin a fuel built with this compiler in etc/tools and run `make tools`, or name "
            "one with FUEL=…"
        )

    print(f"check-fuel-compiler: {executable} and build.mill agree on Scala {wanted}")


if __name__ == "__main__":
    main()
