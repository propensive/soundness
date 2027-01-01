# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Build Commands

- Build all modules: `mill soundness.all`
- Run all tests: `make test` (builds the umbrella assembly, then `fume run`; needs the `fume` binary on the path — tests and benchmarks have no main class and are only runnable through fume). Selection terms pass through as `make test TESTS='parser*'`.
- Watch mode for development: `mill -w soundness.all`
- Run single test: `mill module.test.run` (e.g., `mill abacist.test.run`)
- Compile every benchmark module: `mill benches.compile` (see "Benchmarks" below)
- Run the full CI test suite from a clean build and sign the result: `make attest` (see "CI workflow" below)

## Unsafety census

- Every checked component compiles with the flare plugin (`dev.propensive:flare-plugin`, a tool pinned
  in `etc/tools`; see AGENTS.md), configured by the `-P:flare:` options in `flareToolchain`. The
  census of unsafety indicators is no longer written by the build: `make unsafety` runs
  `flare metrics --dry-run`, which counts every rule in `.pyrocosm/flare/config.tel` over the
  sources; `flare metrics` records the census in git notes, commit by commit. It reports only —
  nothing fails on a count.
- The rule `S1.1` **is** strict: a method taking `(using Unsafe)` must be named `unsafe…`, or
  the build fails. `S1.2` (an `unsafe…` name must take the token) is advisory; eight definitions
  break it and are listed in `doc/standards/naming.md` with the follow-up that gates them.
  Read them from the census as `unsafe-ungated`, not from the build log: a `S1.2` **warning**
  is silently dropped when the compiler has already reported something at an enclosing
  position in that file, which is why the count exists.
- The gates that do fail are the per-file ratchets: `etc/check-escape-count.py` (the four
  `caps.unsafe` hatches, the array wrappers and casts that hide a capture, the `.stdlib` bridge
  in core *and* test sources with its gate-bypass/round-trip/iterator shapes, and direct
  `import scala.collection` lines; `--tags` and `--stdlib` read the residue as a queue, and
  `--categories` sorts every escape by what is to be done about it, as
  `doc/standards/capabilities.md` defines) and
  `etc/check-while-count.py` (`while`/`readUnchecked`/`charAt`, and it requires a comment on
  every `unsafeAttested` call). Roadmap item `safety-7` folds the latter into the former.
- `python3 etc/check-equality-count.py` (run by `make build`) ratchets, per file against
  `etc/equality-baseline.tsv`, what the migration from universal equality to `Discernible`
  removes: `Universal.equal`/`Universal.hash` calls, `hashCode`/`##`, overridden `equals` and
  `hashCode`, `CanEqual`, stdlib and Java hash collections, and one-key-at-a-time map
  accumulators. `-Zbare-equality` is on for every module, and its Scala.js and Scala Native variants, but those named in
  `settings.universalEquality` in `build.mill` (and the benchmarks); `--totals` prints the gauge
  and that list.

## Linked size

- `make sizes` links the small Scala.js programs in `tests/sizes` (`sizes[<name>].fastLinkJS`) and
  runs `python3 etc/check-link-size.py`, which attributes every definition of each linked file to
  its package and fails if a package of the Java or Scala standard library has grown past
  `etc/link-size-baseline.tsv` (#2815); `make attest` runs it too. Soundness's own packages are
  recorded but never fail. `--totals` prints the gauge, `--census <program>` one program by
  package, and `--reach '<class pattern>'` lists the definitions which name a matching class,
  which is how the caller that pulled a package in is found. Lower the baseline with `--update`.
- The linker keeps only what is reached, so a single call decides a great deal: a
  `String.replaceAll`, or a `split` or `matches` with a pattern, links the whole of
  `java.util.regex` (94 KB); naming a `java.nio.charset.Charset` links its codecs (160 KB); a
  standard-library `Vector` is 150 KB; and taking a tuple apart with `*:` at run time links every
  class from `Tuple1` to `Tuple22` (120 KB). Passing varargs on as `xs*`, from a method which is
  not `inline`, makes a `ListView` of them, which is a standard-library `LinearSeq` and links
  `LazyList` (90 KB); so does whatever else asks a `List` for its `.stdlib`, and matching the
  result of one may add `Vector` and `HashMap` (400 KB in all).
  `python3 etc/check-stdlib-reach.py` (run by `make build`) ratchets these kinds of call per
  file in the library cores against `etc/stdlib-reach-baseline.tsv` (`regex`, `charset`,
  `bignum`, `format` and `trie`): it is the queue of what is left, where the link census is the
  measure of what matters.

## Platform tests

- `make test-native`, `test-js`, `test-wasi` and `test-android` (`test-platforms` for all four)
  run the suites where there is no JVM: `etc/ci/platform-test.py <platform>` has Fury build
  one program of every enrolled suite (`suites/<platform>` in `build.tel`: an executable, a
  script for Node, a `wasi:cli/run` component for wasmtime, an APK run by `app_process` on
  whatever `adb` reaches), asks it which suites it has, and runs each in a process of its
  own. A suite's output is in `out/platform-tests/<platform>/<suite>.log`; `--only <suite>`
  runs one, and `--no-build` runs what was built last. They need `fury`, and are not part of
  `make build` or `make attest`.
- `--fume` hands the built program to fume (`fume run --program … --platform <platform>`) in
  place of the script's own loop: fume asks it for its suites and runs each with `--frames`,
  which writes the events to standard output as `probably.Streamer` frames them, so the run
  is shown test by test, recorded, and on the dashboard, as a JVM run is. `FUME` names a fume
  other than the one on the path. The entry point of each platform (`tests/platform/<platform>`)
  says how bytes reach standard output there, and sends what a test prints to standard error.
- Nothing there finds a suite by name, so the program's suites are those its module includes:
  a macro (`tests/platform/roster`) reads every `META-INF/services/probably.Suite` on its
  compile classpath. A suite is enrolled by an `include <library>/test` line in
  `suites/portable` (every platform), `suites/trigonometric` (not WASI, whose library has no
  `sin`) or `suites/hosted` (the JVM and Scala Native: threads, resources, files).
- A test whose measure is in the JDK (`java.time`, `MessageDigest`, `Character.UnicodeScript`)
  cannot be linked anywhere else and takes its whole suite with it. It goes in
  `lib/<name>/src/test-jvm/<name>.JvmTests.scala`, an `object JvmTests extends Suite(…)` of
  its own, which `Tests` in `build.mill` compiles where the directory exists and `build.tel`
  names under `universe jvm`.
- A suite which will not link for Scala Native says only that symbols are unreachable
  (propensive/fury#53); a reference to a JDK class from an `inline` method is found by
  reading which definitions name it. `-Zbolt-codes`, which Fury passes, is kept out of what
  `demilitarize` compiles (`larceny`), since it takes the code out of a macro's message.

## Benchmarks

- Each library's benchmarks live in `lib/<name>/src/bench` and are declared as `object bench
  extends Benchmarks(…)` in `build.mill`; the cross-format corpus is the top-level `bench` module
  over `src/bench`, run with `make bench`.
- **Benchmarks must keep compiling.** They are *not* in `soundness.all` or the `test` aggregate,
  so a library change that breaks one is otherwise invisible — that is exactly how all 11 of them
  came to rot behind the opaque-collections migration, and six again behind the array changes.
  The `benches` aggregate module exists to make them visible: `make build` runs `mill
  benches.compile`, and so does `make attest` (compile only; benchmarks are never run there), so
  run `make build` (not just `mill soundness.all`) after any change to a collection API, a core
  type's surface, or a `Benchmarks(…)` module's dependencies.
- A new benchmark module needs no registration: `benches` collects every `Benchmarks` child of
  every library automatically. A `bench` object with no `src/bench` directory compiles vacuously
  and proves nothing — `zeppelin.bench` is currently in that state.
- Benchmarks compare Soundness against third-party rivals, so a bench file mixes two worlds. Keep
  the rival side written as that library's own users would write it: mirror records declared with
  the stdlib `List`/`Nil` (derivation macros in circe, Jsoniter and borer cannot see through
  opaque `proscenium` types), rival monads using their own `flatMap` rather than Soundness's
  `bind`, and conversions crossing back over the greppable `.stdlib` bridge at the boundary.

## Documentation

- The documentation is a Jiku store in `.jiku/` (`language`: `en` → `fr` and others;
  `release`: 0.76.0 → 0.77.0 → `main`). `doc/` is its live tree: the English at `main`, as
  ordinary files in git, with the paths
  `soundness/{modules,api,glossary.tel,section.tel}`, `philosophy/`, `standards/`,
  `roadmap/`, `errors/`. Edit a document there, then run `jiku tag`, which
  stores `doc/` in the store and marks the translations it leaves stale; commit `doc/` and
  `.jiku/` together. Translations and released text are edited with `jiku edit` or
  `jiku checkout`. The `etc/` scripts read `out/doc`, which `make docs` exports
  (`jiku export out/doc en main`) and which fails while `doc/` has edits that are not
  tagged; `make build`, `doccheck` and `plumbing` run it first. `.jiku/readme.md` and
  `AGENTS.md` have the details.
- A change to `doc/` does **not** bring its translations with it: `jiku tag` lists the lines
  it leaves to translate in each language, and they are left until the release. One PR before
  the tag translates them all (`jiku todo <language> --checkout`, `jiku checkin`), until
  `make translations` passes; `AGENTS.md` ("Releasing") has the steps. A contributor
  from outside changes `doc/` alone; whoever merges their PR runs `jiku tag` for them.
- After a release is tagged, `jiku sync` is the first change, before any other documentation
  is stored: `make docs` fails (`etc/check-doc-store.py`) while a release tag has no snapshot in
  the store.

## API documentation

- `make fuelcheck` builds the whole documentation with fuel (`.pyrocosm/fuel/config.tel`): it
  compiles every document's fences, each document as one session, and merges every overlay in
  `doc/soundness/api` onto the API it reads from the test assembly and thirteen platform jars,
  which the target builds first; the result is `out/fuel`, and `fuel serve` shows it. A whole
  compile takes about half an hour, most of it the translations, since each language's text is
  compiled as its own. Exit status 4 is a fault in a document or an overlay; 6 is fuel's daemon
  failing (an exhausted heap says so); 2 is a command line it did not understand.
- **Narrow it while writing.** `make fuelcheck FUELCHECK='--language en'` compiles the English
  alone; `FUELCHECK=doc/soundness/modules/json.md` one document, `FUELCHECK=doc/soundness/api`
  the overlays, and the two combine. A partial compile checks its part exactly as a whole one
  would and leaves `out/fuel` alone. Fuel reads the Jiku store, not `doc/`, so **an edit is
  compiled only once `jiku tag` has stored it**; fuel says so when the two differ.
- **Fuel must be built with this build's compiler.** It compiles the fences, and reads the
  jars, with the Proscala it was built with, so a bump of `settings.scalaVersion` needs a fuel
  release on the same compiler pinned in `etc/tools`, and a new `-Z` option in `scalaOptions`
  needs a `scalac-option` line in `.pyrocosm/fuel/config.tel`. `etc/check-fuel-compiler.py`
  (run by `make fuelcheck` and by `release.docs`) fails on either, in a line; without it the
  symptom is hundreds of ordinary-looking errors in samples which are right.
- **A release is published without its documentation**, for that reason: the Fuel which could
  compile it is built upon the release. The `Documentation` workflow (`docs.yml`,
  `etc/release-docs.sh`) adds `soundness-docs` to the published release afterwards; `AGENTS.md`
  ("Releasing") has the command.
- The daemon's heap is `FUEL_JAVA_OPTIONS` (the Makefile and `etc/release-docs.sh` give it
  `-Xmx10g`), read only when a daemon starts: `fuel quit` first. A translation which is behind
  its English fails the whole compile, because a stale passage keeps its old code and its old
  overlay entries. Between releases the translations are behind, so `--language en` is the
  check for a change; the whole compile, like `make translations`, passes only once the
  translations have been brought up to date for a release.

## Tutorial examples

- Every ` ```scala ` fence in `doc/soundness/modules/*.md` is checked by `make doccheck` (or `make doccheck
  DOC=<tutorial>`), which evaluates the fences in order through the flame REPL's JSON API
  (`etc/doccheck.py`; needs the `flame` binary and the release's jars resolvable, which pinning it in a consumer's `etc/refs` does, through crux) and
  checks the names they use against the source (`etc/doccheck-names.py`). Run it after changing a
  tutorial or an API a tutorial documents. flame is built against the latest *release*, so a
  failure that names something renamed since (listed in the unreleased `etc/migration/<version>.md`) is reported
  as TOLERATED, not STALE. The conventions the checker relies on — the `// does not compile`
  marker, `<!-- doccheck: skip -->` before a fence that cannot run in a REPL, the
  `<!-- doccheck: language … -->` request, and `etc/fixtures/<tutorial>.scala` preambles — are
  in `doc/standards/style.md`. From a shell without `flame` on the path, set
  `FLAME=/path/to/flame`; a full run takes a couple of hours (hung fences cost two minutes
  each), so run it in the background and read the summary from stderr. `HTTP 500` means flame
  itself crashed on the fence.
- Loops and indexing are governed by `doc/standards/loops.md`: which shapes drain to which
  combinator, which receivers can carry a confined index at all, and the three shapes where a
  `while` may stay. `python3 etc/check-while-count.py` (run by `make build`) ratchets `while`,
  `readUnchecked` and `.charAt(` per file against `etc/while-baseline.tsv`, and rejects an
  `attested` with no comment naming its proof. Lower a row with `--update` when a change
  removes uses; `--totals` prints the roadmap gauge.
- `python3 etc/check-doc-coverage.py` (run by `make build`) maps every library to the tutorials
  that mention a name only it exports; a new library needs a tutorial, a section in an existing
  one, or an entry in the script's `INTERNAL` or `COVERED_BY` tables.

## Code Style

- Scala 3.8.3 with advanced language features (experimental modularity, null safety)
- CamelCase for classes, camelCase for methods, lowercase for packages
- Avoid abbreviations in identifiers, except well-established conventions
- Wildcard imports (e.g., `import fulminate.*`)
- Errors as subclasses of `fulminate.Error` with descriptive names
- Use `Optional` from `vacuous` module instead of `Option` (with `Unset` instead of `None`)
- `Text` is an alias of `String`. Write a plain `"…"` where nothing is substituted, in patterns
  too, and `t"…"` only for a substitution or the escape `\e`. Every module is compiled with
  `-Zbare-string`, which hides the methods Java gives a `String`: use Soundness's operation, or
  `Primitive.charAt(text, 0)` where there is none (its results are never null), or `text.stdlib`
  for the standard library's. `etc/plain-literals.py` rewrites older code.
- Heavy use of extension methods (often marked as `inline` or `transparent inline`)
- Tests extend `Suite(name)` class and implement `run()` method
- Test names should be descriptive, but under 70 characters
- Test assertions use fluent pattern (`. assert(_ == expectedValue)`)
- Strong emphasis on compile-time type safety: shared values are immutable, and mutation is
  exclusive and checked by the compiler (`doc/philosophy/checked-mutation.md`)
- Example data comes from Shakespeare: no arbitrary or real people, no company structure
  (`ceo`, `Employee`, `Org`), no `foo`/`bar`/`baz`. Choose an example for the feature it must
  show, not for its likeness to the one it replaces. `doc/standards/examples.md` has the palette
  of shapes and the names by length; `python3 etc/check-example-data.py` (run by `make build`)
  ratchets the retired vocabulary per file against `etc/example-data-baseline.tsv`.
- No coercion helpers: a small private or local `def` (or a `given Conversion`) that only
  re-wraps a value into the type the next line wants is a missing abstraction, not a fix; use the
  typeclass or bridge, or add one. `doc/standards/plumbing.md` has the rubric and the replacement
  table; `make plumbing` (`flare assess plumbing`) has a model score the candidates and records
  the verdicts in git notes under `refs/notes/flare-assess/plumbing`, keyed by each definition's
  locus and digest rather than by line.

### Given placement (issue #1632)

- A `given` goes in the **companion of its subject type** (or, failing that, the typeclass's
  companion) whenever module layering permits, so it resolves through implicit scope with no
  import. Companion-to-companion placement is equivalent for resolution; pick the companion
  that avoids the unwanted dependency edge.
- A given that **selects an implementation** (a policy, backend, format or style) goes in a
  carefully-named package (`strategies`, `logging`, `alphabets`, `optics`, `teletypeables`,
  `wasiApis`, …) and is imported decisively by name. Mirror the package as a `package <name>:`
  block in the component's `soundness_*.scala` export file; blocks of the same name from
  different libraries merge in the umbrella, so member names must be globally distinct.
- A given that is single-canonical but structurally un-anchorable (subject owned elsewhere,
  union/alias subject, or a platform component whose subject's companion is platform-neutral)
  stays at package top level with a **unique, library-qualified name** (`tarPathOpenable`,
  `terminalStdio`) and a comment explaining why; never a bare generic name, and never
  anonymous — an unnameable given cannot be selectively imported or disambiguated.
- A given whose subject has no companion to anchor to — a literal type argument such as
  `Typeface["sans-serif"]` — may live in the companion of a type its refinement names: the
  companion of a type member's type is in implicit scope too, which is how `object Web` holds
  `(Typeface of "sans-serif") is Typesettable in Web` and `object Print` the standard fourteen.
- Traps: `import p.*` does NOT import givens (use by-name imports or `given` selectors — a
  sweep that replaces a by-name given import with a wildcard silently drops the given);
  synthesized export forwarders lose capture-annotated refinements (hand-write delegating
  givens, as `soundness_scintillate_server.scala` does); and a lexically-scoped given
  (imported or same-package toplevel) outranks any companion given, which is what makes the
  choice-package pattern override defaults.
- How an importable given is *named* (family as role, choice-then-role, uniqueness with the
  package removed, provenance words such as `javaBase…`/`wasi…`/`scalaNative…`/`soundness…`)
  is `doc/standards/given-naming.md`.

## Workflow

### Before the first commit of any task

- Never commit while on `main` or in detached-HEAD state. Stop and create a new branch first.
- Whenever you create a new branch, make sure `main` is up-to-date with `origin/main`.

### Commits

- Commit incrementally as you edit. The bar is _incremental compilation passes_ for the code — full clean compilation is not required per commit, and tests don't need to compile or pass. If a change leaves the code uncompilable, keep editing until incremental compilation succeeds, then commit.
- Before each commit, always pause and propose the commit message and pause so the user can review the staged changes (and may decide to amend them).
- Push commits as soon as they're made.

### Commit messages

- Subject: imperative one-line summary (≤ 70 chars).
- Body (optional): explanation of _why_, not _what_. Markdown is fine.

### Pull requests

- A PR may **only** be opened after `make attest` has completed successfully and the corresponding signed attestation note has been pushed to `refs/notes/ci-attestation` (use `make push`, or `git push origin refs/notes/ci-attestation` after a plain `git push`). The GitHub `Build` check verifies that note; opening a PR without one will leave the check red.
- Let the user approve the title and body text before the PR is opened.
- Open as **ready for review** (not draft). Enable auto-merge so the PR merges as soon as the `Build` check passes.
- Immediately before opening the PR, make sure the branch is based upon the current `origin/main`, and rebase if necessary.
- When several PRs are in flight, stack them: base each new PR branch on the previous open PR's branch and merge bottom-up, so each is attested once. `AGENTS.md` explains why and the rules.
- Every PR that changes what a consumer of a Soundness library could observe (renames, moves, signatures, removals, behaviour) adds an entry to the next release's `etc/migration/<version>.md` (the one whose version has no tag yet; create it, for the next minor version, if every file there is released), written for an LLM to apply. `AGENTS.md` specifies the format; `etc/migration.md` explains the scheme.
- Title is a clear one-line description of the work.
- Body follows the PR template (shared by every propensive repository from `propensive/.github`'s `pull_request_template.md`): a single summary paragraph, a blank line, then Markdown release notes for users (with code examples if useful).
- Whenever a new commit is added to a PR, re-read the PR description and update it if it no longer accurately describes the full set of commits. Each new commit also requires a fresh `make attest && make push` before the `Build` check can pass.
- PRs from external contributors do not have valid attestations. To merge them, pull the branch locally, run `make attest`, and merge locally with `make push`.

### CI workflow

This repository runs CI locally and verifies signed attestations on GitHub Actions. The slow build/test work happens on the developer's machine; the GitHub `Build` check only verifies the attestation note.

- The Scala compiler is the `propensive/proscala` fork, resolved from its GitHub releases — no local compiler build is required. It is pinned as `settings.scalaVersion` in `build.mill` (`<upstream>-pro-<release>`, currently `3.11.0-1290e9d4f654750c-pro-1.13.2`: the build of Scala's `main` line in Proscala 1.13.2), and crux (`dev.propensive:crux-mill`) reads the release directly as a Coursier repository, forcing every `org.scala-lang` artifact to it; the jars live in Coursier's cache. The first build needs network access; the cache is reused offline thereafter, including by the throwaway-worktree attest build. The pin is part of the CI input digest, so changing it needs a new attestation, and a `./mill shutdown` and `./mill clean` before the next local build.
- The CI input set is controlled by `etc/ci/inputs` (a list of exclusions, in the syntax of a `.dockerignore`): everything *not* excluded there is part of the input digest. Anything inside it changes the input digest.
- `make attest` does a full, from-scratch build and runs the test suite in a throwaway git worktree checked out at HEAD (clean build cache every time; the committed tree, not the working tree). On success, it computes the input digest, signs it with SSH (`ssh-keygen -Y sign`), and attaches a JSON envelope (in-toto Statement v1 + signature) as a git note in `refs/notes/ci-attestation`. Set `SOUNDNESS_CI_SKIP_BUILD=1` to skip the build when you know the inputs are unchanged.
- The note is keyed by HEAD's **filtered tree** (`etc/ci/compute-filtered-tree.sh`: the commit's tree with every path removed which `etc/ci/inputs` excludes), not by the commit SHA. An attestation therefore depends only on the relevant content and survives squash, rebase and amend when the input set is unchanged; `verify-attest.sh` recomputes the filtered tree and looks the note up by it, falling back to a commit-keyed note for attestations made under the old scheme. The catch: squash-merging a branch that is *behind* `main` produces a tree nobody built, which has no attestation and fails the `Build` check on `main` — rebase onto `origin/main` before merging.
- The attest build runs mill with `--no-daemon` (each invocation is its own short-lived JVM, so concurrent attests/`mill -w` on the same machine never collide, and no `mill shutdown` is needed) and `-j 6` (caps concurrent compilers to bound peak heap; as fast as `-j 12` on a clean build but ~1.5 GB lower). Memory is sized for a 24 GB box: mill heap `-Xmx8g` (`.mill-jvm-opts`), the tests run inside the fume daemon's JVM, which takes no heap flags of its own (set `JAVA_TOOL_OPTIONS` before the daemon starts to size it). Override the job count with `SOUNDNESS_CI_JOBS`.
- The compilers run in-process in that one mill JVM, so the 8 GB heap is shared by every concurrent compile. The largest codec test modules (xylophone, stratiform, jacinta, ypsiloid, apoplexy) depend on nearly everything and are scheduled together at the very end of the graph; their classes are multi-megabyte (`DirectParsingTests$` is 6.6 MB with 7,000+ lambdas) because every `test` re-expands the `inline given` codec derivation at its own summon site — long-standing, not a regression, so do not bisect it. On a **16 GB machine** that tail exhausts the heap under mill's default parallelism (`OutOfMemoryError` in `org.objectweb.asm.Frame.merge` during `jacinta.test.compile`, after 1000+ s of GC thrash): `make test`/`make bench` therefore cap mill at `-j $(JOBS)` (4, or `SOUNDNESS_CI_JOBS`), and `make attest` should run with `SOUNDNESS_CI_JOBS=4` there. Run `./mill shutdown` first when a daemon has served a long session, and do not raise `-Xmx` above 8g on 16 GB — it only trades heap exhaustion for swapping.
- If only files outside the input set changed (docs, `.github/`, `.claude/`, etc.), the filtered tree is unchanged, so `make attest` finds the existing attestation and does not rebuild.
- `make verify-attest` is the local dry-run of what GitHub Actions does.
- `make push` pushes commits and the attestation notes ref together. Plain `git push` works too but you must also `git push origin refs/notes/ci-attestation`, otherwise the `Build` check will fail with "no attestation note".
- Required tooling locally: a JDK, `curl` and network access for the first toolchain download (see above), plus the userland the suite exercises (shells like zsh/fish/tmux, and PowerShell/Zig/Rust for the modules that shell out to them), Python 3, `ssh-keygen`, and `jiku` (pinned in `etc/tools`; `make docs` needs it). Optionally, `chromedriver` or `geckodriver`: tarantula's live browser tests run when one is on the path and are skipped with a printed notice when neither is, so a browser is not required to attest. The signing key defaults to `~/.ssh/id_ed25519`; override with `SOUNDNESS_CI_KEY=…`.
- The `make wasm-e2e` stage (also run by `make attest`) links the `.wasi` backends into two Wasm components (`tests/wasm/`; `mill wasm.component` exports `wasi:cli/run`, `mill wasm.httpComponent` exports `wasi:http/incoming-handler`), runs their scenarios under wasmtime — the only stage that exercises the WIT ABI at runtime — then packages both as Wasm OCI Artifacts (`mill wasm.image`, `wasm.httpImage`), checks each archive against the artifact layout, and re-runs the component extracted from the archive (the HTTP one under `wasmtime serve`). Regenerating `tests/wasm/*/bindings.scala` after a world changes is a manual step (`wit-bindgen scala tests/wasm/wit --world <name>`); the output is checked in. **Known generator bug:** for an exported function taking an imported resource, `wit-bindgen scala` types the parameter as its own generated facade while the backend casts the incoming handle to the canonical `scala.scalajs.wasi.…` one, so the guest links cleanly and then traps with `wasm trap: cast failure` on the first call. Substitute the `scala.scalajs.wasi.…` types by hand, as `tests/wasm/http/bindings.scala` does and documents. It additionally requires `wasmtime` (tested with 46.x; needs the `function-references`, `gc` and `exceptions` proposals), `wasm-tools`, and the **scala-wasm fork** of `wit-bindgen` (`cargo install --git https://github.com/scala-wasm/wit-bindgen --tag scala-wasm-wasm.4 wit-bindgen-cli`; the crates.io release lacks the `scala` generator). All scenarios are offline and deterministic; set `SOUNDNESS_CI_ONLINE=1` to also run the outgoing-HTTP scenario.
- The signer's email (from `git config user.email`) must appear in `etc/ci/allowed_signers` with their SSH public key. Adding a co-signer = a PR that adds a line.
