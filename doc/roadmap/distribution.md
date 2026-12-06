# Distribution and Trust

To trust a platform is to trust its releases: that they say what changed, that a breaking change
comes with a way through, and that the files downloaded are the ones that were built and tested.
A program proved correct against one version of a library is not correct against a different
one substituted without notice.

## Where it stands

Every release is attested. The whole test suite runs from a clean build, and a signed record
of exactly which sources were built and tested is stored in the repository, where anyone can
check it. A release is made by signing a tag, and nothing can be merged without an attestation.

Every release carries migration instructions. Each change that a user of a library could
observe is described for an agent to apply: what changed, how to find the code it affects, the
exact rewrite, and how to confirm it. A release cannot be made without them. This is the answer
to the question of stability. APIs are free to improve because following them is cheap.

Releases are no longer published to Maven Central. Each is a signed release whose files are the
individual libraries, and Crux resolves them, and the releases they depend on, for the common
build tools. The applications and tools built with Soundness are distributed with Xek, as single
executables that verify their own upgrades.

Lira is the format meant to replace all of this. One archive holds every compiled form of a
library release, for the JVM, JavaScript and native code, with a manifest in TEL. Its
specification defines what it means for one version to be compatible with another, so that a
version number is a fact computed from an API. Signatures use an algorithm designed to resist
quantum computers. The format, its compatibility rules and its command-line tool are
implemented. Publishing through it is not.

## What comes next

Two checks finish the release discipline. A release cannot be made without an account of its
changes (`dist-1`), and a change to a library's sources cannot be merged unless the migration
instructions for the next release are changed with it (`dist-2`).

Lira's first test is a whole Soundness release, packed into archives and unpacked again,
identical byte for byte (`dist-3`). After that, every release is published as Lira archives,
attested in the same way as the build (`dist-7`), and Fury packs, signs and publishes them as
an ordinary part of releasing (`dist-5`). Version numbers are computed from the API, and an
incompatible change forces the version it should (`dist-4`).

The rest of the design is about trust between strangers (`dist-6`). A namespace is tied to a
domain name and verified through DNS, and every published archive is entered in a public log
that cannot be rewritten. One command checks an archive's signature, its namespace and its
entry in the log.

Two long goals follow. A new project builds and runs with nothing resolved from Maven Central
(`dist-8`). And the whole process is documented well enough that an outsider, with no
credentials and only public information, verifies a release (`dist-9`).
