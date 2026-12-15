#!/usr/bin/env python3
"""Regenerates the WebIDL which Querencia bundles for the `Browser` ecosystem.

The definitions are those which Reffy extracts from the web platform's specifications into
the W3C's webref project (https://github.com/w3c/webref), one file for each specification.
Those named in SPECIFICATIONS are fetched at the revision REVISION of its `curated` branch
and written, one after another, to the single resource which `querencia.Browser` reads.

    python3 etc/update-web-idl.py

A specification is added by naming it here and running this again; the resource is checked
in, so the build does not need the network.
"""

import pathlib
import sys
import urllib.request

# The revision of webref's `curated` branch which is copied. The notice beside the resource
# names it too: change both together.
REVISION = "06a615a942b184e5d68945ffbe9cebe0d5734123"
SOURCE = "https://raw.githubusercontent.com/w3c/webref/" + REVISION + "/ed/idl/{}.idl"
TARGET = pathlib.Path(__file__).resolve().parent.parent / "lib/querencia/res/core/querencia/web.idl"

# The specifications a page and a service worker of a web application call upon.
SPECIFICATIONS = [
    "webidl", "dom", "html", "url", "fetch", "streams", "FileAPI", "xhr", "service-workers",
    "storage", "IndexedDB", "notifications", "push-api", "permissions", "background-sync",
    "periodic-background-sync", "badging", "manifest-incubations", "web-share", "web-locks",
    "screen-wake-lock", "clipboard-apis", "geolocation", "console", "hr-time", "cssom-view",
    "uievents", "pointerevents", "touch-events",
]

HEADER = """\
// GENERATED CONTENT - DO NOT EDIT: regenerate it with `python3 etc/update-web-idl.py`.
//
// The interface definitions of the web platform, as Reffy extracts them from its specifications
// into the W3C's webref project (https://github.com/w3c/webref), from which they are copied
// without change, at revision {revision}.
// Each part names the specification it is from, whose authors hold its copyright. They are
// not under the license of the rest of this work, but under those which `web.idl.notice`,
// beside this file, gives in full.
"""


def main() -> int:
    parts = [HEADER.format(revision=REVISION)]

    for name in SPECIFICATIONS:
        with urllib.request.urlopen(SOURCE.format(name), timeout=60) as response:
            parts.append(response.read().decode("utf-8").rstrip() + "\n")

    TARGET.write_text("\n".join(parts), encoding="utf-8")
    print(f"wrote {len(SPECIFICATIONS)} specifications to {TARGET}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
