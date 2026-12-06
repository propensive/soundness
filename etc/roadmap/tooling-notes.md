> These are the engineering notes for the roadmap's `tooling` theme as they stood at the review of
> 2026-10-21: the reasoning, measurements and recipes behind each item. The published page is
> `doc/roadmap/tooling.md`, and the status of each item is in `doc/roadmap/status.tel`. Figures here
> are a snapshot and are measured again before they are relied on.

# The Toolchain

Soundness code should be written, built, tested, explored and debugged with tools that share
its philosophy — total, honest, native-feeling — rather than through a Maven-era toolchain that
predates every idea the platform embodies. The end-state is a developer, human or agent, who
never leaves the ecosystem: flame for exploration, fury for building, fume for testing,
fluence for finding APIs, the exegesis LSP server inside any editor, a debugger that speaks
Soundness rather than Java, and the synesthesia MCP server giving agents the same access
programmatically.

The pieces are in different states, and the roadmap is honest about which. Of the tools
that live elsewhere, this track records only what Soundness owes each of them, never their own
progress:

```tabular
column  Tool
column  Role
column  Where
column  State
row  flame  exploration (the REPL)  its own repository  pinned in `etc/tools` (0.8.0), configured under `.pyrocosm/`
row  fury  building  its own repository  cannot yet build this repository
row  fume  testing  its own repository  pinned in `etc/tools` (0.8.3), configured under `.pyrocosm/`; runs this repository's suites
row  fluence  finding APIs  its own repository  not started
row  exegesis  the LSP server  this repository  working
row  vivisection  the debugger  this repository  working
row  synesthesia  the MCP server  this repository  working
```

fume is a front-end and runner over the probably framework, which remains the library. TEL —
the configuration language the whole toolchain standardizes on — is specified and implemented,
with stratiform as its reference implementation. The bootstrap test for the entire track is
Soundness being buildable by fury, attestation-equal to the Mill build.

The track's items, with their horizons and hard dependencies;
[`status.tel`](https://github.com/propensive/soundness/blob/main/doc/roadmap/status.tel)
records where each one stands:

```tabular
column  Item
column  Title
column  Horizon
column  Needs
row  tool-1  flame tracks current releases  near
row  tool-2  fume runs the suites  near → mid
row  tool-3  the LSP server serves a real session  near → mid
row  tool-4  Soundness builds with fury  mid
row  tool-5  agents reach everything over MCP  mid
row  tool-6  the property-testing question is settled  mid
row  tool-7  fluence searches the APIs  long  doc-5
row  tool-8  fume reports live to the web  long
row  tool-9  TEL everywhere  long
row  tool-10  a debugger that speaks Soundness  near → mid
row  tool-11  coverage is tracked  mid  tool-2
row  tool-12  benchmarks on every commit  mid  tool-2
```

## tool-1: flame tracks current releases

Horizon: near
Baseline: flame 0.8.0 is pinned in `etc/tools`; the current Soundness release is 0.72.0 (measured 2026-10-21; 0.3.0 and 0.68.0 on 2026-09-25; on 2026-08-01 flame built against 0.62.0 while the release was 0.64.0)

A REPL that lags the platform cannot be the platform's front door. flame builds against each
release as it happens, and staying current becomes a checked property rather than an intention.
Since #2044 flame is a pinned tool with its own `.pyrocosm/flame/config.tel`, and `make
doccheck` runs every tutorial's examples through it; nothing yet ties a Soundness release to a
green flame build.

Done when: flame's CI builds it against every new Soundness release, and a release is not
announced until that build is green.

## tool-2: fume runs the suites

Done: #2091 (2026-09-27), which re-enabled orthodoxy's suite
Baseline was fume 0.4.1 running the suite with 1 test suite (orthodoxy) disabled (measured 2026-09-25; fume did not exist and 3 suites were disabled on 2026-08-01); fume 0.8.3 runs every suite on 2026-10-21

fume is the testing tool over the probably framework: multiple report formats, live updates in
the terminal, and results recorded as git notes alongside the existing attestation notes. Its
first milestone — running this repository's own suites in CI — is reached: `make ci` is
`fume run` over the umbrella assembly named in `.pyrocosm/fume/config.tel`, and probably no longer
renders reports of its own. No suite is disabled.

Done when: fume runs the full Soundness suite in CI and

    grep -c 'enabled = false' build.mill    # 0

## tool-3: the LSP server serves a real session

Horizon: near → mid

exegesis provides the LSP framework; the criterion is lived experience made mechanical: a
scripted editor session — open, diagnose, complete, navigate — runs against a Soundness project
in CI. exegesis's own suite already drives an in-process server over JSON-RPC (initialize,
open, diagnose, hover, incremental change, completion, folding, rename and inlay hints), with
message framing tested over an in-memory `Stdio`; navigation (definition, references) and a
session against a real project in CI are what separate it from the criterion (2026-10-21).

Done when: the scripted editor-session test passes in CI.

## tool-4: Soundness builds with fury

Horizon: mid

The bootstrap is the criterion: `fury build` produces the same artifacts as the Mill build,
verified by the same attestation input-digest discipline, on this repository — the hardest
Scala build it will ever face. fury itself is an [external gate](index.md#dependencies); what
this item tracks is Soundness's side of the bootstrap — the things a build tool needs from this
repository's own libraries, each filed as an issue:

```tabular
column  Need
column  Issue
row  the manifest `source` record  #2022
row  section-scoped `Tool` records and `Setting`  #2023
row  the closed `Lira.Hash.Domain`  #2024
row  the `Materializer` cache against the store's derivative tier  #2025
row  a compiler-version accessor  #2026
row  the diagnostics `ScalacEdges` drops  #2027
row  retained compiler sessions for a daemon  #2028
row  TASTy UUIDs against LIRA §17 determinism  #2029
row  `Tel.Provider` records over custom validators (nested and repeatable compounds are done)  #2030
```

Done when: `fury build` builds Soundness from a clean checkout, attestation-equal to the Mill
build.

## tool-5: agents reach everything over MCP

Horizon: mid

synesthesia exposes the platform's knowledge to agents: module documentation, error
pages, roadmap status from `status.tel`, and migration instructions. An agent should never
need to clone the repository to answer "what does ↯/s.42.1 mean?" Today synesthesia is the
generic MCP library — tools, resources and prompts — and none of those resources exists.

Done when: a scripted MCP session resolves a bolt code to its page, a module to its topic
guide, and a roadmap item to its status, in CI.

## tool-6: the property-testing question is settled

Horizon: mid

probably tests over axes and spreads rather than `forAll` and shrinking. Either that is the
answer — in which case a philosophy page argues it — or generative testing with shrinking
ships in probably. Either artifact closes the item; what is not acceptable is the question
staying open by default.

Done when: probably ships `forAll`-style generation with shrinking, or a philosophy page
documents why axes and spreads are the design.

## tool-7: fluence searches the APIs

Horizon: long
Needs: doc-5

fluence makes the API surface searchable — by name, by type, by signature — over the extraction
pipeline that `doc-5` builds.

Done when: fluence answers name, type and signature queries against the current release's
published API documentation.

## tool-8: fume reports live to the web

Horizon: long

fume's second front-end: live test reporting over HTTP and WebSockets, the same data that
drives the terminal renderer.

Done when: a fume run can be watched live in a browser, and the recorded git-note report
matches what was streamed.

## tool-9: TEL everywhere

Horizon: long

Every ecosystem tool that needs configuration reads TEL, with stratiform as the reference
implementation. No tool in the ecosystem asks for YAML, JSON or HOCON configuration. The three
tools this repository runs — flare, flame and fume — already read theirs from
`.pyrocosm/<tool>/config.tel`.

Done when: no ecosystem tool's own configuration surface accepts any format but TEL.

## tool-10: a debugger that speaks Soundness

Done: #2306 (2026-10-21)
Baseline was a JDWP core, an expression evaluator and a DAP server whose suite drove a live session end to end, with an object inspecting as its JVM class name and no topic (measured 2026-09-25)

Debugging a running application should feel native, not hosted: breakpoints, stepping and
inspection through a Debug Adapter Protocol server, with inspected values rendered as their
Soundness types — the same no-Java-encodings discipline `core-5` applies to traces, applied
to live state. vivisection is that server: `vivisection.DapServer` handles the request set
(launch, attach, breakpoints, threads, stack traces, scopes, variables, evaluate, stepping),
and its suite's `DapClient` drives a live debuggee through a breakpoint, a `next` step and
inspection in the ordinary run, with each local rendered through its `Inspectable` instance
and an object snapshot shown by its simple name and identity rather than a JVM class name. The
topic is `doc/soundness/modules/debugging.md`.

Done when: a scripted DAP session — set a breakpoint, step, inspect a value rendered in
Soundness terms — passes against a running Soundness application in CI.

## tool-11: coverage is tracked

Horizon: mid
Needs: tool-2

probably's own scoverage reader went with its report renderer when fume took over reporting;
coverage returns as a fume concern, a tracked property rather than a one-off report: unit-test
coverage recorded for every commit, stored in git notes alongside the test reports, so the
trend is queryable and a regression is visible at review time. flare's unsafety census
(`safety-7`) already keeps its record this way, and is the pattern to follow.

Done when: every CI run records coverage in a git note, and a single command reports the
coverage delta between any two commits.

## tool-12: benchmarks on every commit

Horizon: mid
Needs: tool-2

The benchmark suites run for every commit, with results stored in git notes under the same
discipline as test reports and attestations, so performance history travels with the
repository and regressions are caught when they land, not when users notice.

Done when: every commit on the main branch carries a benchmark git note, and a single command
reports the benchmark delta between any two commits.
