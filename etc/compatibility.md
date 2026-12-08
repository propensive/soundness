# Compatibility

The same Soundness code runs on the JVM, as a native executable, in a browser, inside a
WebAssembly component and on an Android device, and the table below says which features work
on each and on what terms. Most features work everywhere without change. Where one does not,
the table says what is missing, what is needed, or why the question does not arise.

## Six platforms

Soundness is written once, in Scala, and built for each platform by a different back end of
the compiler.

The **JVM** is the reference. Every feature is written there first and tested there on every
build, and the other columns are best read as differences from it.

**Scala Native** compiles a program ahead of time to an executable which needs no virtual
machine. **Scala.js** compiles it to JavaScript, for a browser or for Node.js. Each has its own
published artifacts, built from the same sources, and a build tool chooses between them.

**WebAssembly** has two columns, because it is used in two ways by two kinds of reader. In a
browser, a WebAssembly module takes the place of the JavaScript which Scala.js would produce.
Its host is still the browser and its libraries are still those of Scala.js, so its column
repeats the answers for Scala.js. Outside a browser, a WebAssembly *component* runs in a host
such as Wasmtime, on a server or as a plugin of another program. A component has no files,
clocks or sockets of its own. It has those its host grants, through the standard interfaces
called WASI, and a feature which needs one has a backend for it.

WASI should not be confused with WIT. WIT is the language in which the interfaces of a
component are written, WASI's among them. A program which defines interfaces of its own, or
calls another component's, uses WIT directly, and that is a feature with a row in the table
and not a platform with a column.

**Android** runs the JVM's bytecode, converted for the Android Runtime. It is the JVM's code on
a different library: Android provides much of the Java standard library, but not all of it.

## Why a feature may differ

Most of Soundness is computation. Parsing JSON, formatting a date or multiplying two matrices
needs nothing from the platform, so that code is the same everywhere, and its row is a tick
in every column.

A feature which touches the world is different. Reading a file, opening a socket, starting a
thread or asking the time must end in a call to something the platform provides, and each
platform provides something else. Soundness divides such a feature in two: an interface, which
is the same everywhere, and a *backend* for each platform, which implements the interface over
what that platform has. Code written against the interface does not name a platform, and moves
between them unchanged.

Compatibility is therefore a question about backends. A feature works on a platform if a
backend exists for it there, and works fully if that backend can do everything the interface
offers.

## Reading a cell

Each cell gives one of five verdicts:

```tabular
column  Verdict
column  Meaning
row  ✓ yes  everything the feature offers works
row  ◐ partial  the feature works, and the cell says what is missing, what it needs, or how it behaves differently
row  ✗ no  the feature could be offered on this platform and is not, and the cell says why
row  – not applicable  the question has no meaning: there is no browser document in a native executable
row  ? unverified  the feature is expected to work, and nothing has yet shown that it does
```

A cross and a dash are different answers. A cross is a gap, and its cell says whether the gap
is permanent, because the platform has nothing to build on, or temporary, because a standard
or some work is awaited. A dash is not a gap at all.

A cell which is more than a tick can be opened, and may then say four further things.

**What it lacks.** A backend may implement most of an interface. Each missing operation is
listed by name.

**What it requires.** A feature may need a later version of the runtime than the platform as
a whole, an option passed to it, a native library, or an interface which a WebAssembly host
must grant.

**How it differs.** The same call may behave differently where platforms differ underneath:
a task may run on a virtual thread on the JVM and on the event loop in a browser. A
difference which a program could observe is stated.

**How it is obtained.** This is described in the next section.

## Getting a feature on a platform

There are four ways in which a feature arrives, and the cell names the one which applies:

```tabular
column  Integration
column  What the user does
row  automatic  nothing: the same dependency and the same imports serve every platform
row  import  writes one import, which chooses the platform's backend
row  artifact  adds a further dependency to the build
row  manual  supplies a backend or some connecting code
```

Most features are automatic. A backend is chosen by import where a platform offers more than
one, or where the choice has consequences which should be visible in the source: the import
`socketBackends.javaBaseSockets` says, at the top of a file, what the sockets beneath it are
made of. A program for several platforms keeps such imports in one place, and nothing else
in it changes.

## What stands behind a claim

A tick is a claim, and the platforms are not all tested alike. Each column states its
evidence: whether the test suite runs on that platform on every build, whether programs are
linked and run, whether the code is only compiled, or whether a sample application is all
that has been tried. A cell with better or worse evidence than its column says so.

The table is checked against the build. Every row names the libraries which supply it, and
the build records which platforms each library is compiled for, so a tick cannot be published
for a library which is not built there.

## What the table does not say

It describes one release. A feature may arrive on a platform in a later one, and a cell which
is waiting on planned work links to the [roadmap](../roadmap/platforms.md).

It describes Soundness, and not the platforms. Whether a host grants a WebAssembly component
its sockets, or an Android device grants an application its permissions, is decided where
the program is deployed.
