# Documentation and Learnability

Documentation is part of the safety story. An API with no documentation invites guessing, and
guessing is how surprising failures get written. This is true of people, and more sharply true
of AI agents, which will confidently produce whatever the documentation fails to rule out. The
standard is complete coverage: every library taught, every API described, every error explained,
and every novel idea specified.

## Where it stands

Every library is covered by a tutorial, and the build fails if a new library arrives without
one. Every code example in the tutorials is run in Flame, the REPL, and its names are checked
against the sources. The conventions for error messages are a written standard.

Fuel builds the website from one source. It compiles the tutorials, the standards, the error
pages and this roadmap, and produces API pages from the compiled libraries, with descriptions
kept beside them.

The documentation is published in English and twelve translations. Jiku stores each document
once for every language and every release, and reports exactly which lines of a translation an
edit to the English has left behind.

## What comes next

Every error gets a stable code and a page that explains it (`doc-1`). The errors raised at
compiletime have theirs. About fifty types of runtime error do not, and a check in the build
will keep the types, codes and pages in step.

A translation that lags its source is worse than none, because it is trusted. Each release is
made with every supported language complete (`doc-9`).

API documentation is published for every library at every release (`doc-5`). The same
description of the API serves search (`tool-7`) and the calculation of version numbers
(`dist-4`), so this item is the foundation for both.

A few older pages on the website are still copies, kept by hand, of documents that have since
been rewritten. They are removed, so that every page has one source (`doc-6`). Every novel idea
in the platform, such as capture checking in practice, checked mutation and declared errors,
has a page of its own, and every tutorial that relies on the idea links to it (`doc-7`).

The theme ends with the hardest test of learnability there is (`doc-8`). An agent is given the
documentation and nothing else. It creates a project, builds it with Fury, tests it with Fume,
and deploys a web application with a server on the JVM and a front-end in the browser. The run
is repeated and recorded for every release.
