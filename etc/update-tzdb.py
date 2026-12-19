#!/usr/bin/env python3
"""Vendors a release of the IANA Time Zone Database for aviation, and derives from it what
aviation's suite holds `Tzdb` to.

    python3 etc/update-tzdb.py              # the latest release, from data.iana.org
    python3 etc/update-tzdb.py <directory>  # a release which is already unpacked
    python3 etc/update-tzdb.py --dump <directory> <target>   # every transition, for a diagnosis

The data files are copied, as they were released, to `lib/aviation/res/core/aviation/tzdb`, with
the release's `version`. They are in the public domain (`LICENSE`, copied with them).

The reference is the Time Zone Database's own compiler: the same files are compiled with `zic`,
and every zone's transitions between the years 1800 and 2100 are read back from what it
writes. Those it writes out are read as they are; past the last of them a compiled zone has
only a rule, and Python's `zoneinfo` is asked what follows from it. (`zdump` would do both, but
the one macOS has cannot follow a rule whose change is before midnight, as Greenland's is.) A
transition is written as the second it happens at, counted from 1970 in UT, and what holds
from then on: the offset from UT in seconds, whether it is daylight saving time, and the
abbreviation. `lib/aviation/res/test/aviation/tzdb.transitions` has, for each zone, how many
transitions there are and the SHA-256 of those lines; a few zones are kept whole in
`tzdb.samples`, so that a failure there can be read. `zic` must be on the path (or in
`/usr/sbin`); the suite does not need it.

A release is downloaded over HTTPS; check its signature (`tzdata-latest.tar.gz.asc`) against
the key the Time Zone Database is signed with before committing what this writes."""

import calendar, datetime, hashlib, os, shutil, struct, subprocess, sys, tarfile, tempfile
import urllib.request, zoneinfo

FILES = ["africa", "antarctica", "asia", "australasia", "etcetera", "europe", "northamerica",
         "southamerica", "backward"]
EXTRA = ["version", "LICENSE"]
DATA = "lib/aviation/res/core/aviation/tzdb"
GOLDEN = "lib/aviation/res/test/aviation"
SAMPLES = ["Europe/London", "Europe/Dublin", "America/New_York", "Australia/Lord_Howe",
           "Asia/Kathmandu", "Africa/Casablanca", "Pacific/Apia", "Asia/Tehran",
           "America/St_Johns", "Antarctica/Troll", "Europe/Moscow", "Asia/Gaza"]
LOW, HIGH = 1800, 2100
EPOCH = datetime.datetime(1970, 1, 1, tzinfo=datetime.timezone.utc)

def tool(name):
    return shutil.which(name) or shutil.which(name, path="/usr/sbin") or sys.exit(f"no {name}")

def release():
    target = tempfile.mkdtemp(prefix="tzdata-")
    archive = os.path.join(target, "tzdata.tar.gz")
    urllib.request.urlretrieve("https://data.iana.org/time-zones/tzdata-latest.tar.gz", archive)
    data = os.path.join(target, "data")
    os.mkdir(data)
    with tarfile.open(archive) as tar: tar.extractall(data, filter="data")
    return data

def zones(source):
    names = []
    for file in FILES:
        for line in open(os.path.join(source, file), encoding="utf-8"):
            fields = line.split("#")[0].split()
            if len(fields) > 1 and fields[0] == "Zone": names.append(fields[1])
    return sorted(names)

def tzif(path):
    """The transitions a compiled zone writes out, each with what holds from it, and what
    holds before the first of them."""
    data = open(path, "rb").read()

    def counts(at):
        assert data[at:at + 4] == b"TZif", path
        return struct.unpack(">6l", data[at + 20:at + 44])

    isut, isstd, leap, times, types, chars = counts(0)
    # The first block has times of four bytes, and is passed over for the second, of eight.
    second = 44 + times*5 + types*6 + chars + leap*8 + isstd + isut
    isut, isstd, leap, times, types, chars = counts(second)
    at = second + 44
    instants = struct.unpack(f">{times}q", data[at:at + times*8])
    at += times*8
    indices = data[at:at + times]
    at += times
    kinds = [struct.unpack(">lBB", data[at + 6*n:at + 6*n + 6]) for n in range(types)]
    at += types*6
    names = data[at:at + chars]

    def state(index):
        offset, daylight, name = kinds[index]
        return f"{offset} {daylight} {names[name:names.index(0, name)].decode()}"

    return state(0), [(instant, state(index)) for instant, index in zip(instants, indices)]

def transitions(compiled, zone):
    """Every change of a zone between the start of `LOW` and the start of `HIGH`. Those the
    compiled zone writes out are read from it; after the last of them it has a rule, which
    `zoneinfo` follows, and is asked twice a day what holds, and then for the second it
    changed at."""
    path = os.path.join(compiled, zone)
    initial, explicit = tzif(path)
    low = calendar.timegm((LOW, 1, 1, 0, 0, 0))
    high = calendar.timegm((HIGH, 1, 1, 0, 0, 0))
    with open(path, "rb") as file: info = zoneinfo.ZoneInfo.from_file(file, key=zone)

    def held(instant):
        moment = EPOCH + datetime.timedelta(seconds=instant)
        local = moment.astimezone(info)
        offset = int(local.utcoffset().total_seconds())
        return f"{offset} {1 if local.dst() else 0} {local.tzname()}"

    lines = ["- " + initial]
    for instant, state in explicit:
        if instant < low: lines[0] = "- " + state
        elif instant < high: lines.append(f"{instant} {state}")

    start = max(low, explicit[-1][0] + 1 if explicit else low)
    previous = held(start)

    for instant in range(start + 43200, high + 43200, 43200):
        instant = min(instant, high - 1)
        current = held(instant)
        if current != previous:
            before, after = instant - 43200, instant
            while after - before > 1:
                middle = (before + after)//2
                if held(middle) == previous: before = middle
                else: after = middle
            lines.append(f"{after} {current}")
            previous = current

    # A change of nothing is no transition.
    kept = [lines[0]]
    for line in lines[1:]:
        if line.split(" ", 1)[1] != kept[-1].split(" ", 1)[1]: kept.append(line)

    return kept

def compile(source):
    compiled = tempfile.mkdtemp(prefix="tzcompiled-")
    # `-b fat` has every transition written out through the last year a rule names: the slim
    # form of an old `zic` drops those which follow the first rule that recurs for ever.
    files = [os.path.join(source, file) for file in FILES]
    command = [tool("zic"), "-b", "fat", "-d", compiled] + files
    subprocess.run(command, check=True)
    return compiled

def main():
    arguments = sys.argv[1:]

    if arguments[:1] == ["--dump"]:
        source, target = arguments[1], arguments[2]
        compiled = compile(source)
        with open(target, "w") as out:
            for zone in zones(source):
                out.write(f"Zone {zone}\n" + "".join(f"{line}\n" for line in transitions(compiled, zone)))
        return

    source = arguments[0] if arguments else release()
    version = open(os.path.join(source, "version")).read().strip()
    os.makedirs(DATA, exist_ok=True)
    os.makedirs(GOLDEN, exist_ok=True)
    for file in FILES + EXTRA: shutil.copyfile(os.path.join(source, file), os.path.join(DATA, file))

    compiled = compile(source)
    names = zones(source)

    with open(os.path.join(GOLDEN, "tzdb.transitions"), "w") as out:
        out.write(f"# tzdata {version}: zone, transitions from {LOW} to {HIGH}, SHA-256 of them\n")
        for zone in names:
            lines = transitions(compiled, zone)
            text = "".join(f"{line}\n" for line in lines).encode()
            out.write(f"{zone}\t{len(lines) - 1}\t{hashlib.sha256(text).hexdigest()}\n")

    with open(os.path.join(GOLDEN, "tzdb.samples"), "w") as out:
        out.write(f"# tzdata {version}: every transition of a few zones, as `zic` has them\n")
        for zone in SAMPLES:
            out.write(f"Zone {zone}\n" + "".join(f"{line}\n" for line in transitions(compiled, zone)))

    print(f"tzdata {version}: {len(names)} zones")

main()
