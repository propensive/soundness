# The Roadmap

Soundness is a platform and an ecosystem for building software that is correct. Its libraries, its
compiler and its tools are designed together, so that whole kinds of bug cannot be written: a
failure that no signature admitted, a value that was null, an index out of range, a resource used
after it was closed, state mutated from two places at once, a dependency that changed under a
build.

The destination is the point at which a serious team can adopt the platform for real
applications. That point is not a version number. It is a set of conditions, each of which can be
checked, and they are listed below as [the gate](#the-gate). This roadmap describes the route to
it: nine themes, each with its own end state, and the work that remains in each.

## The vision

Every theme serves one philosophy, set out in the [philosophy](../philosophy/index.md)
pages:

- **Safety.** Code written with Soundness does not fail surprisingly at runtime. Every operation
  is total, or [declares the errors it raises](../philosophy/error-handling.md). Mutation is
  allowed only where the compiler proves it safe, and a signature's promises about effects are
  enforced.
- **Coherence.** Similar things share one API, and variation is a parameter and not a new name.
  Two things with the same name are the same thing.
- **Batteries included.** One platform serves command-line applications, web servers, browser
  front-ends, testing, scientific work and development tools. It implements open standards, and
  it is modular enough that an unused part costs nothing.
- **Parity of targets.** The JVM, JavaScript, native binaries, WebAssembly and Android are all
  real targets, and none is harder to build for than the JVM.
- **A native-feeling world.** Developing, debugging and running Soundness code never exposes the
  machinery beneath it. A stack trace, a printed value and a type name all appear in the
  platform's own terms.
- **Learnable, documented, specified.** Every API is documented, every error has a code and a
  page that explains it, and every novel idea has a specification. The documentation is written
  to be acted on by people and by AI agents alike, in every language it is published in.
- **Migration-first stability.** An API changes whenever a better or safer design exists.
  Stability comes from cheap migration: every breaking change is released with instructions
  precise enough for an agent to apply to a codebase.
- **A trusted toolchain.** Software is built, tested, explored, documented and distributed with
  tools that share the platform's philosophy, and every release can be verified by anyone: what
  was built, what was tested, and who signed it.

## The ecosystem

The platform is more than one repository. The libraries are Soundness itself. The compiler, the
tools and the formats are projects of their own, each built with Soundness and released on its
own schedule. The roadmap covers all of them.

```tabular
column  Project
column  Role
column  Today
row  Soundness  the libraries: 148 of them, from collections and text to HTTP, cryptography and PDF  released every week or two; each release is signed and attested
row  Proscala  the compiler: Scala 3 with about a hundred patches, most of them to capture checking  builds every Soundness release, and is released for each version of Scala from 3.9
row  TEL  the configuration and data language  specified, with implementations in Scala and Rust; every tool is configured with it
row  Pyrocosm  the framework the tools share: one interface model for the terminal and the web, common commands, error codes  in use by every tool below
row  Flare  the linter, and the census of unsafe constructs  checks every Soundness library as it compiles
row  Fume  the test and benchmark runner  runs every Soundness test, with coverage, a web dashboard and remote runs
row  Flame  the REPL, in the terminal and the browser  runs every example in the tutorials
row  Fuel  documentation: tutorials, API pages, presentations  builds this website
row  Jiku  the store that keeps a document in every language and at every release  holds this documentation in English and twelve translations
row  Xek  packages an application as a single executable for any platform  ships every tool here
row  Crux  resolves libraries published as signed releases, with no central repository  how Soundness and its dependents are resolved today
row  Lira  the library archive: one file with every compiled form of a release, and the rules for what is compatible with what  the format is implemented and its files can be signed and verified; publishing is not yet live
row  Fury  the build tool  validates a build and coordinates machines; it cannot yet build
row  Fever  the compiler service for Fury and for editors  runs scripts; it cannot yet compile a project
```

## The themes

Each theme has a page, a prefix for its items, and an end state.

```tabular
column  Theme
column  Prefix
column  End state
row  [Total foundations](core.md)  `core`  the Java and Scala standard libraries are out of sight: no library reaches them except through one sealed boundary, and nothing of them appears in a signature, a trace or a printed value
row  [Capabilities, effects and the compiler](safety.md)  `safety`  capture checking, separation checking and declared errors hold with no exemption, and the compiler that makes this possible stays compatible with mainline Scala
row  [Platform parity](platforms.md)  `plat`  JavaScript, native, WebAssembly and Android are no harder to build for than the JVM; a library is missing from a platform only where the platform cannot support it
row  [API coherence](api.md)  `api`  one name means one thing, variations are parameters, and every exported name is there on purpose
row  [Module boundaries](modularity.md)  `mod`  each library has one purpose, each algorithm one implementation, and the build is shallow and wide
row  [Documentation and learnability](documentation.md)  `doc`  every library, API and error is documented in every supported language, and an agent can go from nothing to a deployed application by reading
row  [The toolchain](tooling.md)  `tool`  building, testing, exploring, editing and debugging all happen with the ecosystem's own tools, and every commit carries its test, coverage and benchmark record
row  [Distribution and trust](distribution.md)  `dist`  every release says what changed and how to migrate, is published as signed Lira archives, and can be verified by an outsider
row  [Standards breadth](breadth.md)  `brd`  the standards a production team expects are all present
```

## What is tracked

The work that remains is a list of items. Each has a permanent identifier, which is never reused,
and a horizon. *Near* is the work in hand. *Mid* is what the near work makes possible. *Long*
approaches the theme's end state. A horizon is an order, not a date.

Each item has a criterion that can be run or observed, a measured starting point, and a status.
These are recorded in
[`status.tel`](https://github.com/propensive/soundness/blob/main/doc/roadmap/status.tel), together
with the items already finished. The tables below list only what is open.

Total foundations:

```tabular
column  Item
column  Goal
column  Horizon
row  `core-7`  an indexed sequence of the platform's own, with a mutable form that is frozen without a copy  near
row  `core-1`  sorted collections of the platform's own  near
row  `core-8`  queues, bit sets, and tables keyed by identity or held weakly  near to mid
row  `core-9`  one cell shares any mutable collection between threads, and no concurrent collection of the standard libraries is used  near to mid
row  `core-10`  no collection is slower than the standard one it replaces  near to mid
row  `core-3`  no library uses a Scala or Java collection, except at a boundary  near to mid
row  `core-4`  an index into a collection cannot be out of range  mid
row  `core-5`  nothing shaped by Java appears in a trace, a value or a type name  mid to long
row  `core-6`  an audit proves that no exported operation is partial  long
```

Capabilities, effects and the compiler:

```tabular
column  Item
column  Goal
column  Horizon
row  `safety-1`  no mutable field is hidden from capture checking  near
row  `safety-3`  every known compiler limitation has a reproduction that runs on the current compiler  near
row  `safety-7`  one census of unsafe constructs, recorded at each release  near
row  `safety-12`  a published standard for writing capability-checked code  near
row  `safety-10`  a by-name parameter can be named in a capture set  mid
row  `safety-4`  no escape from the checker remains in any library  mid to long
row  `safety-5`  libraries compiled with Proscala are tested from a mainline Scala project  long
row  `safety-6`  every component is separation-checked  long
```

Platform parity:

```tabular
column  Item
column  Goal
column  Horizon
row  `plat-2`  an Android application is built and signed in every release build  near to mid
row  `plat-8`  PDF reading and writing on JavaScript and native  near to mid
row  `plat-9`  keystores, and the signing of Android packages, without the JDK  near to mid
row  `plat-3`  JavaScript and native include every library they are able to  mid
row  `plat-6`  the browser as an application target, with typed access to every web API  mid
row  `plat-7`  compiled Scala interfaces are read without the compiler, on every platform  mid
row  `plat-4`  WebAssembly beyond its first seven backends  mid to long
row  `plat-5`  every exclusion from a platform is inherent, and this is checked  long
```

API coherence:

```tabular
column  Item
column  Goal
column  Horizon
row  `api-1`  a multi-word name is nested in the type that prefixes it  near
row  `api-2`  no name has two meanings, and no meaning has two names  near
row  `api-3`  abbreviations are spelled out  mid
row  `api-4`  the naming standards are checked by the build  mid
row  `api-7`  a general word is not claimed by one library  mid
row  `api-5`  the inventory of names to reconsider is empty  long
row  `api-6`  ten consecutive releases in which every change to an API came with migration instructions  long
```

Module boundaries:

```tabular
column  Item
column  Goal
column  Horizon
row  `mod-10`  the foundational libraries depend on less  near
row  `mod-3`  libraries that serve two purposes are split  near to mid
row  `mod-5`  one implementation each of checksums, Huffman coding and variable-length integers  mid
row  `mod-6`  the staged codec generators share one kernel  mid to long
row  `mod-7`  larger unifications, each considered on its merits  long
```

Documentation and learnability:

```tabular
column  Item
column  Goal
column  Horizon
row  `doc-1`  every error has a code and a page  near
row  `doc-9`  every supported language is complete at each release  near
row  `doc-5`  API documentation is published for every library  mid
row  `doc-6`  the website has one source for every page  mid
row  `doc-7`  every novel idea is one link from the APIs that use it  long
row  `doc-8`  an agent follows the documentation from nothing to a deployed application  long
```

The toolchain:

```tabular
column  Item
column  Goal
column  Horizon
row  `tool-1`  every tool is built against each Soundness release before it is announced  near
row  `tool-3`  the language server passes a scripted editing session  near to mid
row  `tool-14`  Fume reruns tests as sources change  near to mid
row  `tool-4`  Fury builds Soundness  mid
row  `tool-13`  Fever compiles projects and serves editors  mid
row  `tool-15`  Fuel compiles and runs every example in the documentation  mid
row  `tool-5`  agents reach the documentation, the error pages and this roadmap over MCP  mid
row  `tool-6`  generated test data with shrinking, or the argument against it  mid
row  `tool-11`  test coverage is recorded for every commit  mid
row  `tool-12`  benchmarks are recorded for every commit  mid
row  `tool-7`  the APIs can be searched by name, type and signature  long
row  `tool-8`  the record of a test run kept with the repository matches what was shown live  long
row  `tool-9`  no tool accepts configuration in any format but TEL  long
```

Distribution and trust:

```tabular
column  Item
column  Goal
column  Horizon
row  `dist-1`  a release cannot be made without an account of its changes  near
row  `dist-2`  a change to a library cannot be merged without migration instructions  near
row  `dist-3`  a whole Soundness release survives a round trip through Lira archives, byte for byte  near to mid
row  `dist-7`  every release is published as attested Lira archives  mid
row  `dist-4`  version numbers are computed from the API  mid
row  `dist-5`  Fury publishes Lira archives  mid
row  `dist-6`  one command verifies an archive's signature, its namespace and its entry in a public log  mid to long
row  `dist-8`  nothing is resolved from Maven Central  long
row  `dist-9`  an outsider verifies a release from public information alone  long
```

Standards breadth:

```tabular
column  Item
column  Goal
column  Horizon
row  `brd-2`  TOML  near
row  `brd-4`  QUIC and HTTP/3  long
row  `brd-5`  IMAP  long
```

Some items wait on others in a different theme:

```tabular
column  Item
column  Waits for
column  Because
row  `api-6`  `dist-2`  changes to the API are counted once the migration check exists
row  `doc-8`  `tool-4`  the walkthrough builds with Fury
row  `tool-7`  `doc-5`  search reads the published API documentation
row  `dist-4`  `doc-5`  a version is computed from the same description of the API
row  `dist-5`  `tool-4`  Fury must build before it can publish
row  `tool-4`  `tool-13`  Fury compiles Scala through Fever
```

One condition is outside the ecosystem's control. WebAssembly's standard interfaces must mature
before full HTTP and UDP can be expressed with them, and `plat-4` waits on that.

## The gate

The platform is ready for production when all of these are true. Each cites the items that
establish it.

```tabular
column  Condition
column  Items
row  No library uses a collection of the Scala or Java standard libraries, except at a boundary, and none of the platform's own is slower than the one it replaces  `core-3`, `core-10`
row  No escape from capture or separation checking remains in any library  `safety-4`
row  The table of platforms is enforced by the build, every exclusion in it has a reason, and an Android application is built and signed with each release  `plat-2`, `plat-3`
row  The inventory of names to reconsider is empty  `api-5`
row  Every error has a code and a page  `doc-1`
row  API documentation is published for every library  `doc-5`
row  Fury builds Soundness, and the result is identical to today's build  `tool-4`
row  The language server passes a scripted editing session  `tool-3`
row  Every breaking change in ten consecutive releases came with migration instructions an agent can apply  `dist-2`
row  Every release is published as attested Lira archives  `dist-7`
row  TOML is supported  `brd-2`
row  An agent, reading only the documentation, takes a new project from nothing to a tested and deployed web application for the JVM and the browser, using only the ecosystem's tools  `doc-8`
```

The last condition tests all the others together.

Several conditions that were once in the gate are already met: the compatibility layer over the
standard collections is empty, every library has a tutorial, Fume runs every test, and signed
tokens and passwordless authentication are supported.

### Beyond the gate

The gate is not the end of the roadmap. Past it are a build that resolves nothing from Maven
Central (`dist-8`), QUIC and IMAP (`brd-4`, `brd-5`), WebAssembly at full parity (`plat-4`,
`plat-5`), and a continuous test that libraries compiled with Proscala can be used from mainline
Scala (`safety-5`).
