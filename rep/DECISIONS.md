# Capture-checking conversion — decision log

Judgement calls made during the CC completion work, for Jon's review. Policy baseline
(Jon, 2026-07-04): laundering (`unsafeAssumePure`/casts) is undesirable but acceptable to work
around compiler errors when provably safe and commented; a definite compiler bug may be worked
around by cast/launder with a comment; the patched compiler may be used without further approval.

## ⚑ Open design decisions for Jon (updated 2026-07-06)

1. **Given-captures-context — DECIDED (Jon, 2026-07-06)**: such instances "are most definitely
   capabilities and should be treated as such. This is generally true of any given that takes a
   capability as a parameter, not just Tactics." → capturing instance types, not laundering,
   for the service-class givens (cordillera AsyncTactic, caduceus `couriers.resend`,
   telekinesis.core, cataclysm.core, scintillate.server servers, ethereal DaemonService,
   jacinta.records). OPEN SUB-QUESTION flagged back to Jon: whether the already-shipped codec
   THUNK seals (jacinta/caesura/stratiform — approved in earlier rounds with documented
   invariants) should also be redone as capturing instance types; that cascade runs through
   wisteria derivation and is much larger, so they stand until he says otherwise.
2. **jacinta codec-thunk seal invariants** (shipped, needs blessing): `shape()` must never
   invoke its tactic; inner-codec thunks laundered pure on the argument that instance lifetime
   = given-resolution lifetime.
3. **parasite daemon error propagation** (`ad3511b34`, pre-existing flag): deleted
   handler-nesting tests + Task monad dropped `Tactic[AsyncError]`; bless or redesign.
4. **coaxial `port.listen`** — CLOSED (2026-07-15, capture-honesty Phase 5): `listen` is now
   a loan (`listen(lambda)(block: SocketService ?=> result)`), stop always in `finally`.
5. **zeppelin.core `Zip.Entry`** lazily-captured `storedBytes` thunk: genuine capture
   (LazyList-confinement limit); design case.
6. **tarantula `Navigator`** (browser session as capability), **probably.cli**
   `given testable: Testable = this` — RESOLVED in passing: probes now green (already-enabled
   punctuation.core/probably.cli reconfirmed 2026-07-06).
7. **contingency `dare`** inner `value => success` arrow: the lambda captures the ?=>-bound
   OptionalTactic; needs either a capturing arrow in the signature or the single-layer
   treatment (cannot express dependent capture without curried-dependent CFTs).
8. **Foci `tracks` composition**: the honest type of a `raises…tracks…` function VALUE needs
   curried dependent context functions ("Implementation restriction: not yet supported");
   options = compiler feature work, or a `Validate`/`protect` redesign avoiding function-value
   indirection in tests, or defer the 5 suites.

## ⚑ Capture-honesty campaign: decision packet for Jon (2026-07-15)

The campaign (branch series starting at `capture-honesty`) targets the two remaining dishonesty
classes: scope-introducing context functions whose context value is a live resource but not a
tracked capability (`profanity.interactive`, `tarantula.session`, `exoskeleton.sandbox`/`tmux`,
scintillate handlers, effect channels), and typeclass families without honest markers. Plan file:
`~/.claude/plans/soundness-has-been-updated-delegated-stardust.md`. Decisions needed, roughly in
the order the legs need them:

- **D1 — capability parents for scope-method context types** (needed for legs 2/4; proposal,
  confirm or adjust): `Terminal`, `Enclave.Tool`, `Tmux`, `WebDriver#Session`, `HttpConnection`,
  `Cli` (via its own declaration, not `Console`), `polaris.Buffer` → `caps.ExclusiveCapability`
  (each is a stateful, torn-down-after-scope resource); `capricious.Random`,
  `urticose.Internet` → `caps.SharedCapability` (aliasable effect evidence, no teardown). Scope
  methods then take form A (`block: Ctx ?=> result` with unconstrained `result`), matching
  `parasite.supervise`/`enigmatic.expose`, plus a CaptureTests-style negative regression each.
  AMENDED in Phase 2 (compiler-forced): `Random` and `Internet` are `caps.Unscoped`, not
  `SharedCapability` — `Unscoped extends ExclusiveCapability`, so the two classifiers cannot
  combine, and both types have deliberately-ambient static instances (`Random.global`,
  `object Online`, `internetAccess.online`) that scoped classifiers forbid. Unscoped is exactly
  contingency's ambient-strategy precedent: tracked in capture sets, storable statically.
- **D2 — coaxial `listen` scoped redesign** (existing ⚑4; needed for Phase 5): recommend the loan
  form `def listen[result](lambda: Input => Output)(block: SocketService^ ?=> result): result`
  (bind, run block, always stop in `finally`), which both fixes the `val server` fresh-escape and
  matches form A. Alternative: an `Openable`-style owner object (`Server.open(port)(handler)(...)`,
  the galilei `Result = Handle^` precedent). `caps.Unscoped` is a non-option (SocketService
  genuinely must not escape). Ethereal's process-lifetime daemon becomes
  `domainSocket.listen(handler) { service ?=> park() }`.
- **D3 — guillotine `Process`/`Job` as capabilities**: live process handles currently returned
  freely as plain classes. Classifying them is honest but the fallout sweep (every `.exec[]`/
  `.fork[]` caller: octogenarian, ethereal, tarantula, eucalyptus.syslog, exoskeleton.rig) makes
  it its own late leg. Go/no-go.
- **D4 — eucalyptus `Logger` as capability**: holds an `enqueue` closure; capability-classing it
  ripples through the `logs` alias exactly like `raises`/Tactic did (aliascap/ctxresult
  territory). Probe-gated own leg. Go/no-go.
- **D5 — wisteria capture-polymorphic `conjunction`/`disjunction`** (the ⚑1 open sub-question):
  the bare `typeclass[derivation]` results are the root cause of every downstream codec-thunk
  seal. Probe-first plan: (i) capturing leaf + derived product all-CC; (ii) through summonInline
  chains with `aka`-Tagged params; (iii) expanded inside a staged quote. Sweep scope = whichever
  stages are green. Two prior reverts recorded; treat as HIGH RISK. Go/no-go.
- **D6 — parasite `Task^`** (existing ⚑3-adjacent): honest `Task^`/`Daemon^` handle types would
  replace the 12 `unsafeAssumePure` sites in parasite core, but interact with the mercator
  `Monad` instance for `Task` (see below). Go/no-go.
- **D7 — Pure-flip policy for seal-bearing families**: flipping a trait to `Typeclass.Pure`
  makes future honest capturing instances impossible, so families whose instances carry seals or
  honest captures stay plain `Typeclass`: confirmed `Addable` (hellenism `LocalClasspath is
  Addable ^{pathTactic, ioTactic}` is honest), `Parsable` (instances capture resolution-scoped
  tactics by design — its own doc comment), `Extractable`/`Requirable` (sealed instances).
  Also `mercator.Functor` CANNOT flip while `Monad extends Functor` and parasite's `Task` Monad
  captures (a Pure parent would propagate); left plain, noted here.

Probe results (2026-07-15, `rep/probe-core.sh` with the p2 release toolchain; logs in
`rep/_probe/*/compile.log`): profanity.core RED (6 errors, E007 conversion shapes),
tarantula.core RED (1×E223 + 2×E007), surveillance.core RED (6, NativeWatcher),
scintillate.server RED (3, Tactic[ServerError] evidence shapes), ethereal.core RED (6+, E007),
exoskeleton.rig RED (1×E007, Enclave.scala:105), anthology.bundle RED (1×E007, Bundler.scala:98).
No macro-wall or quote-wall shapes at first depth — all seven look like ordinary conversion legs;
rig and bundle look trivial.

## Toolchain (2026-07-13: downloaded from the propensive/proscala releases)

(The release named below was current when written; `build.mill`'s `settings.scalaRelease` is
the authority — `3.9.1-dev-p17` as of 2026-10-07 — and `rep/toolchain.sh` reads it from there.)

Since 2026-07-13 the build downloads the compiler from the `propensive/proscala` GitHub releases
instead of reading a locally-built `release/` directory — so no local compiler build (or fork
checkout) is required to build soundness. `build.mill`'s `object toolchain` fetches the
`SOUNDNESS_SCALA_RELEASE` tag (default `3.9.0-RC1-p1`, the latest in the 3.9.0 stream) into a
shared cache `~/.cache/soundness/proscala/<tag>/lib`: it lists the release's assets via the GitHub
API, `curl`s each, verifies it against the published sha256, and writes a `.complete` sentinel so a
warm cache is a no-op (no network, offline-safe, and reused by the throwaway-worktree attest
build). Each release ships only the fork's own jars (`scala-library.jar`, `scala3-compiler.jar`,
the sbt bridge, the Scala.js stdlib, and the two `io.github.scala-wasm` Scala.js `1.22.0-wasm.4`
jars); everything else (scala-asm, the sbt compiler/util interfaces, jline, pprint …) resolves from
Maven Central. The coordinate version baked into the jars is `3.9.0-RC1-propensive` (distinct from
the `-p1` release tag).

Mill consumes the jars via a Maven-format repository view: `object toolchain` copies the fork jars
to versioned coordinates with minimal POMs (each entry carries its own coordinate version — the
Scala.js runtime jars keep the `1.22.0-wasm.4` Scala.js coordinate, everything else the Scala
coordinate); `trait Toolchain` adds it via `repositories` and overrides
`scalaCompilerClasspath`/`scalaCompilerBridge`. NB Zinc finds the stdlib in the compiler classpath
BY FILENAME, so that classpath uses the repo's versioned copies; the compiler's own third-party
runtime deps (scala-asm, compiler-interface, util-interface — not shipped in the release) are
coursier-resolved onto it. `SOUNDNESS_SCALA_HOME` still overrides with a locally-built `release`
directory (fork developers building the compiler themselves); the older
`/Users/propensive/work/worktrees/scala/soundness-*` worktrees are that local mode. After switching
toolchains: `./mill clean` (the compiler lives outside the CI input digest, so it does not
invalidate attestations).

**Scala.js / WIT note.** The `3.9.0-RC1-p1` compiler's Scala.js backend requires
`scala.scalajs.wit.witImportCall` (+ the `witPrim`/`witNamed`/`witList`/`witTuple`/`witOption`/
`witResult`/`witUnit`/`witParam` structural descriptors) as a member of `scala.scalajs.wit`. These
are NOT in upstream `io.github.scala-wasm`'s library — they are the intrinsic markers from the
`propensive/scala-wasm@witimportcall-marker` work. The proscala release therefore ships a
marker-patched `scalajs-library_2.13-1.22.0-wasm.4.jar` (its `wit.package$.class` carries those
methods); a plain upstream library makes every `-scalajs` compile fail with "package
scala.scalajs.wit does not have a member method witImportCall".

New compiler bugfixes: create `feature/3.8.4/<fix>` in the fork, merge into the build worktree's
branch, `make`, `./mill clean`. First candidate: the inliner-proxy bug (see the anon-instance
class above).

## Toolchain (historical)

- **Patched compiler `3.8.4-cc1`** (in use): the two-change cc/Setup.scala fix for the case-2
  pure-value box (dotty #16978 class), backported from `~/pub/scala3` branch `cc-pure-type-box-fix`
  (`1a871f44bc`, zero regressions on the captures corpus) onto the 3.8.4 tag. Worktree
  `~/pub/scala3-384-cc`, branch `cc-pure-type-box-fix-3.8.4`. Published to `~/.ivy2/local` via
  `sbt publishLocal` (doc generation disabled — the 3.8.4 doc task crashes). Anyone building
  Soundness needs this local publish until the fix is upstreamed; consider `etc/` scripting it.
- **Upstream PR**: the fix + two pos regression tests are PR-ready on `cc-pure-type-box-fix`;
  filing it (against scala/scala3 main, linking #16978) awaits Jon pressing the button.

## capturing-raises SOLVED at source: `caps.Unscoped` ambient tactics (2026-07-06)

Root understanding (from the CC docs Jon pointed at + compiler internals): the `raises`
existential in a non-inline method result accepts only capabilities whose LEVEL is visible from
it. `strategies.throwUnsafely` is a polymorphic given def, so each summon minted a FRESH tactic
at the use site's own level — never visible to the existential ("`any` cannot flow into {any²}").
That is why outer-scope handler tactics (`handle`/`recover`, boundary-based) always worked, why
`inline` methods worked (no method-result existential), and why the whole class only bit ambient
strategies inside deferred blocks.

Approaches tried and REJECTED:
- `Tactic extends caps.Control` (CanThrow-analogy, severing `Tactic <: Emit` with a derivation
  given): contingency compiled (with pure `contramap`/`combine` restrictions) but did NOT fix the
  repro — classification doesn't change level visibility.
- A single GLOBAL `throwTactic` val (holder object + the new `uses` clause on
  `object strategies`): FIXED the repro, but every USE site's enclosing object then needs its own
  `uses contingency.globalTactic.throwTactic` clause — an unacceptable cascade (kaleidoscope.Regex
  showed it immediately; every test Suite object would follow).

ADOPTED: classify the capture-free ambient tactics as **`caps.Unscoped`** ("capabilities that may
escape their environment" — the classifier guarantees they capture nothing scoped, and the level
check `acceptsLevelOf` exempts them). Changes (contingency only):
- `ThrowTactic extends Tactic[error], caps.Unscoped`; its `CanThrow` evidence moves to the
  `strategies` givens (even an ERASED constructor param is a retained capture!), and
  `record`/`abort` import `canThrowAny` locally (the uncheckedErrors idiom).
- New `UncheckedTactic`/`FatalTactic` classes, likewise Unscoped, replacing the anonymous given
  instances (the classifier must be on the declared type for the summon's fresh to adopt it).
- Boundary/handler tactics are untouched: they genuinely capture their `Label` and remain scoped
  — a boundary tactic escaping its boundary is still an error, which is exactly the guarantee
  soundness wants from CC.
Verified: rep/capturing-raises (zeppelin, the canonical red) is GREEN; the zeppelin cone compiles.

All-suite triage on the Unscoped design (full-clean gate, 37 enabled): **5 new greens —
apoplexy, ethereal, profanity, scintillate, archimedes** (exactly the pure ambient-tactic
suites; total 86/127). The 32 residual reds are the OTHER known classes, now with sharper
diagnostics:
- NEW crisp shape for the handler-provided cluster (zeppelin, telekinesis, ziggurat, burdock…):
  `Found: (contextual$N: Tactic[E]) Required: Tactic[E]^{any}` — a tactic BOUND AS A PARAMETER of
  an inner lambda (e.g. `capture[E]{…}`'s block) cannot flow OUTWARD into the enclosing method's
  local `any` in the callee's expected type. This is a level violation in the opposite direction
  from the ambient case — scoped handler tactics working as designed OR a follow-up encoding
  question for `capture`/the harness; next round's target.
- exoskeleton/obligatory/surveillance: safely/OptionalTactic boundary `Label` fresh-vars.
- caesura/jacinta/stratiform/xylophone/ypsiloid: the Foci `tracks` helper class (unchanged).
- austronesian/aviation: `unsafely` nested context-fn; quantitative/cataclysm/honeycomb: macros;
  plutocrat/serpentine/galilei/coaxial/parasite/baroque/breviloquence/enigmatic/panopticon/
  superlunary/wisteria/cordillera/perihelion/contingency: individual deep shapes as previously
  recorded.

## Post-Unscoped core probe (2026-07-06)

The five raises-blocked cores do NOT clear under the Unscoped design: anthology.bundle and
telekinesis.core stay red (handler-provided existential and given-captures-context respectively —
both already-catalogued residual classes); ethereal.core, scintillate.server and
embarcadero.containerd sit downstream. All five stay deferred pending those two classes.

## Compiler fix #3: `feature/3.8.4/aliascap` (2026-07-06) — handler-provided cluster SOLVED

The "handler-provided tactic" class (`Found: (contextual$N: Tactic[E]) / Required:
Tactic[E]^{any}` at raises-method calls inside `capture[E]{…}` blocks) is NOT about handler
tactics at all — the block shape was incidental. Root cause, isolated with a new SELF-CONTAINED
three-pass repro (`rep/handler-raises/`, check.sh compiles Contingency.scala CC-on, Zip.scala
CC-OFF, Use.scala CC-on): **mixed-compilation interop**. A method in a NON-capture-checked
module whose signature mentions the CC-compiled `raises` alias keeps the raw alias application
in its fluidified info (`Setup.fluidify` doesn't follow aliases); rechecking a call dealiases
LATE and exposes the cap from the ALIAS SYMBOL's own transformed info — where
`transformExplicitType`'s final `globalCapToLocal(tp2, Origin.InDecl(sym))` had pre-localized
`caps.any` to a LocalCap owned by `type raises` itself (`-Ycc-verbose`: "<any created in type
raises in the type of type raises>"). A package-level capability that no use-site tactic can
flow into. CC-compiled callees never consult that info (their Setup dealiases the alias and
localizes per use site) — which is why all-CC and single-pass variants were always green, and
why the class only ever bit test suites/cores sitting above a non-CC module (zeppelin.core,
ziggurat.packager, telekinesis.core…). Upstream: RED on stock 3.8.4 AND on `all/3.10.0` — an
unfixed upstream bug; the self-contained repro is upstream-report-ready.

Negative results first (both proven on the calibrated repro before the compiler fix):
- `inline def capture` + `inline block` does NOT fix it (the plan's recommended source fix):
  the inlined boundary tactic becomes a caller-local val and STILL cannot flow into the
  alias-level `any`.
- Everything the earlier triage recorded (explicit `raises` ascription, `unsafely{}`) fails for
  the same reason — nothing at any use site can reach the alias's own level.

FIX (fork branch `feature/3.8.4/aliascap`, one guard in cc/Setup.scala:540): skip the final
`globalCapToLocal` when `sym.isAliasType`, so a type alias's own info keeps `caps.any` global
and recheck freshens it per application (`Origin.Formal`) — exactly what CC-compiled callees
get via setup-time alias expansion. Verified: repro GREEN (mixed) + GREEN (all-CC unchanged);
REAL zeppelin_test.scala and ziggurat_test.scala compile single-shot under CC against their
captured classpaths. Corpus gate: before/after pass-fail + neg-output-hash diff over
tests/{pos,neg}-custom-args/captures, 616 entries — ZERO pass/fail changes; 3 neg tests
(boundschecks2/3, i19330) change only a diagnostic NOTE ("a root capability in the type of
type T" → "the root capability caps.any"), errors unchanged. Committed `5c0d44f33e` on
`feature/3.8.4/aliascap`; build worktree branch renamed to
`feature/3.8.4/make-unboxedpure-splicealias-aliascap` (merge `089fe22c4f`); both pushed.
The superseded remote name `feature/3.8.4/make-unboxedpure-splicealias` was left in place
(deleting remote branches needs Jon). Upstream-report candidate: rep/handler-raises is
self-contained and red on all/3.10.0.

### All-suite probe under aliascap (2026-07-06, single-shot dotc per suite via rep/probe-suite.sh)

Full-clean gate on the pre-existing enabled set first: 16497/16497 SUCCESS. Then all 38
deferred suites probed against freshly-captured CC classpaths. **12 new greens — burdock,
cordillera, cosmopolite, embarcadero, exoskeleton, gigantism, legerdemain, orthodoxy,
surveillance, telekinesis, zeppelin, ziggurat** (the whole handler-provided cluster plus most
of the safely/OptionalTactic class and five never-diagnosed suites). 26 still red, first-error
classes (logs in rep/_probe/<mod>/compile.log):
- **Foci/tracks cluster unchanged** (caesura, jacinta, stratiform, xylophone, ypsiloid): the
  helper-param lambda `_.as[R]`'s inner arrow captures the Foci binder (`?->{x$0}`) and won't
  conform to the pure declared chain. Tried and REJECTED at source: (a) `inline` helpers — the
  transparent-inline `validate` DSL types as `Any` inside an inline body ("value protect is not
  a member of Any"); (b) dependent CFT declaration `(foci: Foci[CellRef]^) ?=> Tactic^ ?->{foci}
  result` — "Implementation restriction: curried dependent context function types not yet
  supported"; (c) single-layer `(Foci[CellRef]^, Tactic[DsvError]^) ?=> result` — still
  "capability any cannot flow into {}" (invariant Foci type argument). Needs a
  validate/protect-side design, own round.
- **Singles as previously catalogued** (first errors unchanged in kind): austronesian (Unsafe
  nested ctx fn), aviation (protointernal Instant over Monotonic), baroque (?1.Result),
  breviloquence (Cbor Ast union), coaxial (SocketService^{any} escape), distillate (Extractable
  refinement), enigmatic (BlockCipherPadding^{any}), exegesis (TestServer needs to extend
  Capability), galilei (Path refinement), honeycomb (Text^'s1), panopticon (Optic refinement),
  plutocrat (path-dependent Money), serpentine (Text^'s1), wisteria (tactic-capture on
  Readable), quantitative + cataclysm (macro-under-cc).
- **Sharper now**: contingency.test (1 error: `dare`'s inner `value => success` arrow — the
  lambda captures the ?=>-bound OptionalTactic, level-blocked; contingency API question);
  parasite.test (1 error: AtomicReference boxed union at `captured.get().nn`); superlunary
  (dispatch fresh into Rig result + staging Conversion override); obligatory (parasite.Worker
  ?-> vs ?=>); perihelion (Message handler ?->'s1 vs ?=>).

Core probe (rep/probe-core.sh over the 23 deferred non-plugin components): **beneficence.core
GREEN** (flipped on); anthology.bundle/ethereal.core = method-result-existential (NOT fixed by
aliascap — the fresh lives in the enclosing method's own result type, a different level wall);
apoplexy.core/caduceus.resend/synesthesia.core/exegesis.core = the jacinta thunk cluster
(below); the rest unchanged in kind.

## jacinta codec-thunk seal (2026-07-06) — jacinta.schema GREEN, cluster reclassified

The jacinta-derivation cluster's mechanism, pinned by the post-aliascap probes: given
resolution synthesizes by-name thunks (`() => Json.boolean(x$1)`) for jacinta's PURE `->`
parameters — `{Encodable,Decodable}.apply(shape0: -> Morphology)` and the six
`-> (inner is Json.{De,En}codable)` collection/optional givens — and the consumer given's
`Tactic` param makes those thunks capture-carrying, violating the empty capture set.
FIX (jacinta.Json.scala): the eight slots became impure `=>` and are IMMEDIATELY laundered to
pure `() -> …` thunk vals via `caps.unsafe.unsafeAssumePure`, with safety comments (policy:
launder-with-comment). Safety argument: `shape()` only reads static metadata and never invokes
a tactic (documented invariant, ⚑ for Jon); the inner-codec thunks' captured tactic has the
same lifetime as the produced instance (both bound by one given resolution), preserving the
pre-CC status quo. The HONEST alternative — capturing instance types
(`(value is Json.Decodable)^{tactic}`) — is the given-captures-context design question; the
launder keeps codec instances pure until that is decided.
Result: **jacinta.schema GREEN** (flipped). apoplexy.core/caduceus.resend/synesthesia.core/
exegesis.core advance past the thunk errors and RECLASSIFY:
- `$_lazy_implicit_$N^{x$1, x$2}` vs pure (apoplexy:164, exegesis:72): the compiler-synthesized
  LAZY IMPLICIT wrapper class for recursive giv derivations captures the tactic params. New
  named class: **lazy-implicit-capture**. Possibly compiler-side; not yet reduced.
- `new couriers.resend(using x$1,…)` (caduceus:60): a given CLASS retains its Tactic given
  param as a field → instance type captures. This IS given-captures-context (telekinesis.core,
  cataclysm.core family) — genuine design decision for Jon.
- macro Expr shapes (synesthesia.internal:106 `Expr.summon[Tactic[JsonError]]` bound mismatch,
  apoplexy.internal:517 `asExprOf`): macro-under-cc family.

## Compiler fix #4: `feature/3.8.4/ctxresult` (2026-07-06) — stacked context-function results

anthology.bundle's residual (and embarcadero.containerd's, and parts of ethereal.core's) turned
out to be a SECOND fundamental compiler gap, isolated self-contained in `rep/stacked-raises/`
(check.sh; SingleLayerControl.scala proves the single-layer case is fine): a method whose result
STACKS capability context functions — `X logs E raises F`, or literal `A^ ?=> B^ ?=> T` — cannot
reference the outer layer's parameter from the inner layer's body:

    Reference `contextual$N` is not included in the allowed capture set {any}
    of an enclosing function literal ... any is a root capability in the result type of method f

Red on stock 3.8.4 AND upstream main; alias-independence proven (literal arrows fail
identically). Erasure FLATTENS these closure chains' parameters into the method's own parameter
list (`ContextFunctionResults`/ContextResultCount), so the level wall contradicts the
post-erasure reality. FIX (`feature/3.8.4/ctxresult`, `ae0b9842bf`, 36 lines):
`CheckCaptures.recheckDefDef` registers the chain closures (up to `contextResultCount(sym)`)
in a new `CCState.contextResultClosures` map; `acceptsLevelOf` maps a reference whose level
owner is such a closure up to the method. Corpus: ONE pass/fail change — neg test
`erased-methods2.scala` (header: "was a neg test before") now compiles; it encodes exactly this
limitation (stacked-CanThrow/safer-exceptions pattern), moved to pos in the commit. Build branch
now `feature/3.8.4/make-unboxedpure-splicealias-aliascap-ctxresult`; both pushed.

Post-fix probe of all residual reds: **new greens = embarcadero.containerd, obligatory.grpc,
stratiform.binary** (stacked-CFT class) plus census-gap discoveries below. anthology.bundle
ADVANCES to the serpentine `toward` macro class (`Found: Path{…}^'s2 / Required: (file : …)^{file}`
— inline-proxy singleton, macro-under-cc); ethereal.core advances to DaemonService
instance-capture (given-captures-context family) + the coaxial SocketService escape.

### Census correction (2026-07-06): multiline-extends targets were invisible

The earlier build.mill census regex missed submodules whose `extends` sits on a continuation
line. Newly probed: **ziggurat.packager GREEN, embarcadero.oci GREEN** (flipped);
punctuation.core/probably.cli were in fact ALREADY enabled (commit 248475a17 — the earlier
"red, reverted" note was stale; probes reconfirm green). Still red, new shapes catalogued:
burdock.core (E223 + fallible union-tactic chain), cordillera.core
(`given Tactic[Http2Error] = AsyncTactic()` — given-captures-context), superlunary.core
(compiler CRASH: MatchError on a Quote tree during recheck — macro-under-cc, crash variant).

## Phase 4 + unsafely fusion (2026-07-06): quantitative & cataclysm tests GREEN

- **quantitative.test**: the `checkable` MatchError was `UnitsMap.apply`'s `recur` falling to
  the empty map on `@caps.internal.inferred`-wrapped measures (`readUnitPower` had the strip;
  `recur` didn't). Strip added; the "no descriptive name" errors were downstream of the same
  empty map. GREEN (core stays non-CC — the transparent-macro pickling constraint on ENABLING
  quantitative.core is unchanged).
- **cataclysm.test**: `attributeFor`'s `ConstantType(StringConstant(…))` match got the same
  strip (cataclysm.protointernal.scala; gotchas: needs `import scala.compiletime.asMatchable`,
  and a case binder named `underlying` collides with anticipation's extension). GREEN.
- **`unsafely` single-layer fusion** (contingency_core.scala): the block type
  `Unsafe ?=> (ThrowTactic, CanThrow) ?=> success` was the stacked-CFT problem in VALUE-PARAM
  position (fix #4 only covers method results); fused to
  `(Unsafe, ThrowTactic[error, success]^, CanThrow[Exception]) ?=> success`, the documented
  `safely` idiom. Clears austronesian's `unsafely(…decode…)` sites and aviation's ts""-macro
  splices. GOTCHA repeated: after changing a signature spliced INTO quotes (`'{unsafely(…)}`
  in aviation.internal), dependents' pickled quotes are STALE under mill incremental — clean
  the quoting module (aviation.core) before judging errors.
- Residuals: austronesian now 1 error (enum-union `& Color^'s1` intersection — wisteria
  delegate typing); aviation back to its path-dependent `Instant over Monotonic` single.

## Typeclass de-Pure convergence (2026-07-06, in progress — SCOPE DECISION PENDING)

`Typeclass` no longer extends `Pure` (Jon's ruling). Wave-by-wave convergence so far:
- Wave 1-2: 35 `contramap`/`map` combinators → `(self2 is TC)^{this, lambda}` (precise; plain
  `^` was too coarse — it poisoned derived givens off GLOBAL receivers, e.g. fulminate's
  `text.contramap(_.tt)`; and `^{this}` fails where `this` is untracked-empty, e.g. Loggable —
  left bare there).
- Typeclass-as-SharedCapability EXPERIMENT (for implied captures / "no ^ anywhere"): REJECTED —
  `CSImpliedByCapability` is unconditionally `{any}`, so every companion holding given VALS
  (symbolism.Addable etc.) is forced to become a capability. Typeclass is now a PLAIN trait.
- Waves 3-4: latent tactic-capturing SAM givens, sealed pure with `unsafeAssumePure`
  (whole-instance form): distillate.Decodable primitives ×9 + Extractable + Requirable,
  capricious.Randomizable ×3, spectacular.Inspectable ×10.
- Wave 5 (current frontier): ambience.Property, geodesy, urticose ×8, obligatory framers ×3,
  turbulence Writable/Readable/Streamable/Aggregable ×9 — same shape.
- MEASURED TOTAL: ~145 tactic/emit-parameterized givens in 77 files tree-wide.
SCOPE DECISION (Jon, 2026-07-06): **(B) — honest capturing types**, falling back to (A) per
family only where structurally blocked. THE (B) PLAYBOOK, converged over
Framable/Writable/Readable/Streamable/Property/decodables/guillotine:
1. Capturing given result: `given name: (tactic: Tactic[E]) => ((X is TC)^{tactic}) = …` —
   DOUBLE parens required (the given-signature grammar rejects postfix `^{…}` after `=>`);
   all params in a clause must be named if any is.
2. Consumer evidence: context bounds cannot express capture — convert to explicit
   `(using tc: (X is TC)^)`. Strict-result methods (decode/writeTo/stdin) need nothing more;
   the capture matters only during the call. Hub conversions (distillate `.decode`,
   turbulence `writeTo`) absorb most downstream breakage.
3. Trait-level private helpers called from instance SAMs make every instance capture the
   TRAIT (`Tel2.this`) — hoist them to file level (stratiform `primitiveFault`).
4. Local `given Tactic = <launder>` vals are now THEMSELVES tracked (Tactic derives
   Capability → implied `^` on the val's type): replace with per-call `unsafely(…)`, whose
   tactic is minted inside so the closure stays pure (ambience javaClassVersion, serpentine
   trustedInstantiable).
5. Factory `apply`s: capture-polymorphic param + dependent result
   (`def apply(decoder: (X is D in F)^): ((X is TC)^{decoder})` — stratiform Tel.Decodable).
6. FALLBACK (A) seals remain ONLY for by-name element-codec params (`decodable: => inner is …`)
   which cannot be named in capture sets: jacinta collections, locomotion Protobuf collections,
   spectacular Inspectable collections, capricious Randomizable, distillate primitives (could be
   converted to named-tactic honest form later), caesura/stratiform/telekinesis codec factories.
7. Lazy-Stream results (`Streamable.stream`) cannot carry captures (Stream is pure — the
   LazyList confinement limit): the INSTANCE capture is tracked honestly; the stream's
   retention of it remains unexpressed, as before.

## Compiler fix #5 (2026-07-07): cast-argument boxing — the "inliner-proxy/aka-Tagged" class

Jon chose the fork fix over the interim revert. Root cause isolated with a NEW self-contained
repro (`rep/proxy-tagged/` — opaque covariant `Tagged` + companion `apply` + `aka`-style
extension + a capturing given, all inline): Setup boxes the type arguments of an UNDEALIASABLE
application (an opaque spelled outside its scope) via `normalizeCaptures`, but the special case
for `asInstanceOf`/type-test type arguments (Setup TypeApply traversal) skipped that boxing —
so the cast inside an opaque companion's `apply` produces an UNBOXED spelling of a type whose
canonical declaration-side spelling has boxed arguments, and the two spellings cannot compare
("is boxed but … is not"; with a singleton argument it surfaced as the
`Tagged[(any$proxy : …)^{any$proxy}]` mismatch). Diagnosis method: `Thread.dumpStack()` trace on
self-capturing-singleton creation → `boxDeeply` ← `normalizeCaptures` ← `transformResultType`,
then repro bisection (no-unwrap variant compiles; widened variant shows the raw box-status
message). FIX: box the arguments of undealiasable applications in cast type arguments exactly
as `normalizeCaptures` does elsewhere (one guarded case in Setup's TypeApply traversal).
Verified: repro GREEN; ulysses.core regression cleared; corpus fix4→fix5 diff EMPTY (modulo the
erased-methods2 relocation from fix #4). To be committed as `feature/3.8.4/castbox` once the
tree is green.

### ⚠ CORRECTION + resolution of the Setup wedge (2026-07-07 midnight)

**Everything tested between ~22:40 and ~23:20 ran a STALE 19:12 compiler jar**: the fork's
`make` does NOT propagate compile failures (exit 0 with errors in the log), and the LazyRef
guard had a visibility bug (`private val` in trait SetupTypeMap is invisible to
`toCapturing`'s `innerApply` — must be `protected`), so three successive "rebuilds" silently
failed. The "guard-only fixes gossamer" observation was actually the staleread build.
ALWAYS verify `release/lib/scala3-compiler.jar` mtime after `make`.

With the visibility fixed and a VERIFIED-fresh build, the true resolution:
- staleread REVERTED (still correct to drop it);
- ★ fix #7 = the SetupTypeMap **LazyRef cycle guard** (protected set, re-entrant LazyRefs
  returned unmapped) — cures the gossamer/suspension crash;
- ★ fix #8 = the SetupTypeMap **inert-type cache** (types mapping to themselves are never
  re-walked) — cures the exponential re-expansion of nested alias unions
  (honeycomb `Flow`/`Phrasing`; minimal repro: one `def f(x: Html of Flow)` never
  finished; STOCK RC1 hangs identically, 3.10.0 stream terminates — upstream-report both);
- fix #6 permitlazy, fix #9(sic, order) nullreceiver as before.
Full battery GREEN: gossamer, formrepro, legerdemain, punctuation, graffiti, proxy-tagged,
mandible-repro. Final clean+incremental gates running.

### 3.9.0-RC1: the honeycomb-consumer Setup wedge (late evening)

- `staleread` (fix #7) REVERTED: its semantics (serving newer-run denotations to stale-run
  readers) produced cyclic type views — first an infinite `current` loop, then an unbounded
  Setup alias recursion. Two failure modes were enough; wrong approach.
- ★ What ACTUALLY fixes the gossamer suspension crash: the **SetupTypeMap LazyRef cycle
  guard** (re-entered LazyRefs return unmapped; `mapConserveSuper` forced them eagerly).
  Deterministic repro flips RED→GREEN with the guard alone. Fix #7 is now the guard.
- ★ SEPARATE upstream RC1 defect: legerdemain/punctuation/graffiti (all heavy honeycomb
  consumers) WEDGE in CC Setup — `innerApply → mapOver(OrType) → apply` recursion over
  honeycomb's giant union types, interleaved with `mapFollowingAliases` and the
  `containsGlobalFreshDirectly` depFun conversion. **Stock 3.9.0-RC1 hangs identically**
  (coursier scalac, 5-min timeout) — NOT caused by our fork fixes. Testing the 3.10.0
  stream (all-main build) to decide backport-vs-new-fix.
- Jon: the 3.10.0 branch stream exists but needs more porting work before it could be a
  target row.

### 3.9.0-RC1 true-migration tail (session 2, evening)

⚠ The first "green" 3.9.0 gates were PARTIALLY 3.8.4-CONTAMINATED: running with
`SOUNDNESS_SCALA_HOME` but the old `3.8.4-propensive` version string let coursier serve
cached 3.8.4 artifacts for parts of the classpath (the exact hazard the build.mill comment
documents). Only gates with the BAKED `3.9.0-RC1-propensive` string are trustworthy. The
real RC1 tail, discovered iteratively:
- larceny plugin: `.nn` on `String.substring` (compiler API explicit-nulls).
- Self-aliased typeclass traits need explicit self types once combinators return capturing
  results (Loggable, Aggregable, Digestible, Rasterizable, Audible; swept all
  `trait X extends …Typeclass…: alias =>` occurrences).
- RC1 tracks by-name captures in SAM closures: gastronomy Digestible collection givens
  re-sealed (codec-thunk pattern); Digestible.contramap kept the PURE `->` form with a
  documented deviation from the impure-lambda convention (capturing form contaminates all
  SAM conversions in the file).
- turbulence Aggregable.bytesText: honest `^{decoder}` result.
- ★ FORK FIX #8 `nullreceiver`: backend crash «Cannot create ClassBType for special class
  symbol Null» (honeycomb) — genCallMethod's `useSpecificReceiver` guard uses
  `defn.isBottomClass`, which under `Mode.SafeNulls` (-Yexplicit-nulls) no longer counts
  `Null` as bottom, letting a Null-typed receiver reach descriptor emission. Fixed with the
  after-erasure bottom check / widening to Object. NB `make` branches TRACK `release/` and
  `.build/` — never `checkout -B` a bare-base branch inside the build worktree (artifact
  conflicts produce half-applied states); cherry-pick the compiler file out instead.
- ★ FORK FIX #7 `staleread` (earlier today): `current` returns the fresher denotation when
  a stale-run context (LazyRef/TypeMap closure surviving a macro-suspension re-run) reads
  an already-migrated denotation; the first attempt (guard in bringForward) LOOPED —
  the guard must live in `current` before the `toNewRun` dispatch.

### 3.9.0-RC1 migration (2026-07-07, session 2 continued)

Jon's direction: adopt the 3.9.0-RC1 fork row. State:
- Ported aliascap (one Setup.scala conflict: 3.9.0 adds an `initialVariance < 0` guard before
  the alias branch — merged as `else if sym.isAliasType`), ctxresult and castbox (clean
  cherry-picks) onto `release-3.9.0` (== tag 3.9.0-RC1); built
  `feature/3.9.0/make-unboxedpure-splicealias-aliascap-ctxresult-castbox[-permitlazy]`
  (worktree /tmp/fork-390-port, `VERSION 3.9.0-RC1-propensive`).
- ★ The June "gossamer denotation crash" (SortedSetFactoryDefaults invalid in run 2) does
  NOT reproduce under the five-fix compiler — gossamer.core compiles under CC on 3.9.0.
- ★ NEW FORK FIX #6 `permitlazy`: 3.9.0-RC1's sealed-Java-classes support (#25788) resolves
  `PermittedSubclasses` children EAGERLY during the enclosing completion → completion cycle
  on JDK 25's `java.lang.classfile` (upstream #25451; «Cyclic reference involving class
  BufferedMethodBuilder»). Fixed by moving `getClassSymbol` inside the deferred ChildAnnot
  tree. Repro: /tmp/mandible-repro (RED without, GREEN with). NB mandible itself no longer
  uses `java.lang.classfile` (own parser since the June note) — the fix future-proofs
  staging/runtime compilation on JDK 25.
- NB upstream `release-3.9.0` has moved past RC1 (prep commits); we stay on the RC1 tag per
  Jon's instruction. Rebase the row when 3.9.0-final lands.

### ⚠ CURRENT STATE (2026-07-07, session 2): CLEAN GATE GREEN 16508/16508 — commit series next

(Verified by a full `./mill clean` + `test.assembly` sweep, 425s, plus an incremental sweep
after a style-only cleanup pass over the new jacinta/JsonSchema code. NB the house-lint
SN-811 «space inside ( … )» warnings fire across the whole conversion diff's `=> (tactic: …)`
parameter blocks — a mechanical sweep candidate for Jon to rule on before or after merge.)

Fork fix #5 COMMITTED & PUSHED: `feature/3.8.4/castbox` (0159385d0d, off the 3.8.4 tag),
merged as `feature/3.8.4/make-unboxedpure-splicealias-aliascap-ctxresult-castbox`; the merge
reproduces the working Setup.scala byte-identically, so the already-built `release/` needs no
rebuild. This session's conversions (all incremental-green; clean gate = final word):
- locomotion.Protobuf: sealed the 7 primitives the earlier re-seal missed (int, u32/u64/
  s32/s64/b32/b64) + laundered the conjunction/disjunction decode lambdas (they close over
  the `provide`-summoned tactic) — cleared locomotion.test AND embarcadero.containerd.
- octogenarian_core `environmentDefaultGitCommand`: Instantiable evidence → `(…)^`
  (NB the `^` needs wrapping parens before a continuation `=>` line or the parser stops).
- ambience: Xdg methods un-sugar bounds to `(using instantiable: (…)^)`; Variable
  Instantiable-family givens take capturing evidence but their RESULTS are re-sealed bare
  (unsafeAssumePure), because `Environment.apply/selectDynamic`'s reader params must stay
  pure — they are summoned INSIDE STAGED QUOTES (ethereal daemon cli blocks).
- anticipation Paths.Resolver trusted/fromText: same seal, same quote reason
  (workingDirectory/temporaryDirectory inline resolvers expand inside quotes).
- guillotine Computable.instantiable: honest capturing (evidence + `^{evidence}` result).
- turbulence `load` extension: bound → `(using loadable: (result is Loadable by Text)^)`
  (cleared savagery.test).
- jacinta: fetchingRegistry given → named params + `JsonPointer.Registry^{client}` result
  (instance retains HttpClient); JsonPointer.apply registry param → `(…)^`; JsonSchema
  decodable re-sealed whole-instance with LOCAL laundered primitive codecs + a laundering
  `field` helper; discriminate reads `.root.string` directly (the jacinta.time dodge).
- ★ QUOTE RULE (hard-won): capturing by-name codec params (`=> ((…)^)`) and `^` on
  Json's at-Focus `as`/decodableAtFocus produce «Illegal capture reference: (?1 : Any)»
  when the summon chain is inline-expanded inside staged quotes (superlunary Stageable.json
  deserialize/extract under Rig.dispatch → ethereal/exoskeleton/profanity tests). Those
  were tried and REVERTED to bare; jacinta collection by-names must stay pure thunks.
  Trailing suspicion: the last ethereal.test ?1 (with everything reverted) is stale-zinc;
  clean gate decides. If it persists there, the ?1 minter is extract's
  `provide[entity is Decodable in Json]` expansion — debug with
  `scalac @/tmp/eth-args.txt -Ydebug-error` (args file has the captured classpath).
Remaining after gate: commit series + attest.

CLEAN-GATE VERDICT (11:09): the ?1 cluster was REAL, not zinc-stale — and several
incremental greens (punctuation, apoplexy, embarcadero) were stale. Root cause of the whole
tail: capturing PRIMITIVE codec givens (`^{tactic}`) meeting (i) wisteria's bare field
summons — including inside the `'{wisteria.internal.field[…]}` macro splice, where the
capture prints as «Illegal capture reference (?1 : Any)» — and (ii) superlunary's
quote-expanded Stageable bodies. Resolution per the sanctioned fallback clause: SEAL the
derivation-facing primitives — jacinta's 10 `Json.Decodable` primitives + `bytes` + the
`Json`-from-`Text` parser givens, xylophone's 7 `Decodable in Xml` scalars, gesticulate
`MediaType is Decodable in Text`, obligatory `Sse is Decodable in Text`. The capturing
by-name experiments in jacinta (`optional`/`array`/`map`) and the at-Focus `as`/
`decodableAtFocus` conversions were REVERTED to bare (quote rule). JsonSchema.decodable =
whole-instance seal + laundering local `field` helper. Also converted: guillotine
`Executable.apply()` Computable evidence `(…)^` (octogenarian `sh"which git"()`), and
octogenarian `GitRepo.addWorktree`/`Worktree` bare `Decodable in Text` evidence → `(…)^`.
Final tail: jacinta's `decodable` summonFrom TEXTUAL branch also sealed — it builds
`Json.Decodable(Morphology.Str)(provide[Tactic[JsonError]](…))`, whose lambda closes over
the provide-summoned tactic; under wisteria's bare field summon this rejected (embarcadero
Manifest's MediaType field). NB mill zinc staleness repeatedly produced false greens AND
false reds this session — `./mill clean <module>` on a suspect module, or the clean gate,
before believing any surprising result.

### superseded (2026-07-07 morning): 11/16508 targets failing, 42 errors — ALL the same shape

Full error texts persisted in `rep/_probe/remaining-errors.txt` (from the last full gate).
Every remaining error is the established consumer conversion: a summon of a now-capturing
codec instance against a BARE evidence/bound. Fix mechanically with the playbook (context
bound → `(using x: (…)^)`, or given result → `((…)^{tactic})` / `^` fresh where the SAM also
captures a raises-tactic; un-sugar `raises` to a named `using` when its tactic must appear in
a dependent result — see telekinesis.Receivable.apply). Remaining files:
- galilei `Handle.read`-style direct methods (bitumen tests' `.open(_.read[Data])`) — the
  Readable evidence on galilei's open/read methods.
- exoskeleton.completions ×8 (Xdg.dataDirs bound, workingDirectory.resolve, Pathname).
- jacinta.schema ×4 + jacinta_schema ×2 (more `field`-style bounds).
- octogenarian ×10 (its core Decodable-in-Text consumers), locomotion tests ×5 (Protobuf
  aggregable/read path), obligatory.GrpcFraming ×1, punctuation test ×1 (`as[List[…]]` chain),
  savagery/telekinesis/zeppelin/ziggurat tests (leaf summons in test code).
After green: (1) commit fork fix #5 as `feature/3.8.4/castbox` (implemented+corpus-clean in
the soundness-384 worktree, uncommitted), merge into the build branch, push; (2) the big
soundness commit series (Typeclass de-Pure; service capabilities; honest conversions; seals;
this log); (3) attest.

### Post-fix-5 convergence (2026-07-07, running log)

With fix #5 in, the wisteria `field`/`fieldInstance` capture-polymorphic edit was REVERTED
(it PRESERVED `^{any}` on every tactic-built summon, feeding fragile aka-Tagged/level shapes;
with the box asymmetry gone it was net-negative). chiaroscuro/spectacular tests and
embarcadero.oci/phoenicia cleared immediately. Since then, converted honestly: caduceus
Sendable.htmlDoc, archimedes+savagery Loadable (summon `(…)^` for inner Loadable),
graffiti streamable, stratiform.time twins, telekinesis Auth/Http.streamable/
Receivable/Servable/headers.selectDynamic evidence ×2, guillotine exec+await evidence,
eucalyptus test fixture; jacinta.time uses direct `json.root.long` (a `.as[Long]` resolution
mystery not worth chasing). GOTCHA: uncommitted build.mill flips were wiped a SECOND time by
probe classpath-capture traps (telekinesis.core, caduceus.resend re-flipped again) — COMMIT
build.mill flips promptly, or don't run captures with uncommitted flips.
REMAINING at last gate (fix mechanically): exoskeleton.completions (Xdg.dataDirs context
bound `[path: Instantiable across Paths from Text]` + workingDirectory.resolve + Pathname —
convert bounds to `(using (…)^)`); octogenarian tests (its core's Decodable-in-Text consumers,
same conversion); caesura tests + locomotion tests (derivation-facing primitive codec givens:
per Jon's fallback clause, RE-SEAL caesura.Dsv primitives+Spannable-path and
locomotion.Protobuf primitives — i.e. revert their `^{tactic}` results to bare + whole-instance
`unsafeAssumePure`, keeping the seals' comments; the honest form returns with the future
wisteria capture-polymorphism round); graffiti_test:254.

### ⚠ superseded in-flight handover (2026-07-06 late; fix #5 landed the next morning)

Gate: 15/16508 targets failing. The (B) conversion is ~90% complete but the final frontier is
the **wisteria-derivation chain**: derived products summon the now-capturing leaf codec givens
against BARE expected types. Attempted fix (wisteria.internal `field`/`fieldInstance` made
capture-polymorphic — currently IN the working tree): it clears the bare-refinement rejections
but wakes the **inliner-proxy/aka-Tagged class** — `Tagged[(any$proxy7 : TC{…}^{any})]` vs
`Tagged[(any$proxy7 : …)^{any$proxy7}]` in ulysses.core (REGRESSION on an enabled core),
chiaroscuro.test, spectacular.test — the `aka` context params over capturing singleton proxies
need the self-capture the inliner doesn't add. This is the surveillance-$proxy compiler class;
likely fork fix #5 territory (singleton proxy types of capturing instances should self-capture)
or a denominative/aka-machinery change.

NEXT-SESSION OPTIONS (decide, then finish):
(i) Fork fix #5 for the proxy self-capture, keeping everything honest; or
(ii) interim: REVERT the wisteria field/fieldInstance edits AND revert the leaf codec-given
    `^{tactic}` conversions in the families wisteria summons for currently-ENABLED test suites
    (caesura.Dsv primitives + Spannable path, serpentine Path.decodable, locomotion Protobuf
    primitives, octogenarian decoders, guillotine Computable, eucalyptus test fixture) back to
    SEALS, restoring gate-green with the rest of (B) intact; then do (i) at leisure.
ALSO OUTSTANDING: jacinta.Json:1194 discriminate rewrite has a type error (`.root.string`
already yields Text — drop the `.tt`); caesura_test:184 unknown; ulysses only red under the
wisteria edit. NOTHING from today's post-attest work is committed — the last attested commit
is `ebed8a998` (101/127 suites green). The working tree carries: service capabilities round
(committed already: caduceus/telekinesis flips are in build.mill? NO — the caduceus.resend +
telekinesis.core build.mill flips are ALSO uncommitted), Typeclass de-Pure, 35 combinator
annotations, all (B) conversions and seals, the wisteria edit, and this log.

STATE at the earlier sub-checkpoint (gate then: 11 of 16508 failing, all classified): the (B) conversion
covers anticipation, turbulence, distillate, ambience, urticose(+url), serpentine, galilei,
guillotine, hellenism(+jvm), nomenclature, geodesy, gesticulate, revolution, xylophone,
octogenarian, jacinta, breviloquence, caesura, stratiform, locomotion, chiaroscuro,
austronesian, telekinesis, caduceus, coaxial, obligatory + the earlier service capabilities.
REMAINING FRONTIER (next round): **wisteria-minted bare expected types** — the derivation
macros summon field codecs against pure refinements (`(Decodable in Dsv){type Self = Text}`),
rejecting capturing instances; fix in wisteria's inline machinery (`summonInline[(tc)^`-style)
— this is also the previously-catalogued wisteria-anchor-given class. Plus a tail of
unconverted consumers surfaced by it: octogenarian test path summons, guillotine
`Computable.dataStream` (throwUnsafely-instantiated), eucalyptus test Writable fixture,
jacinta/breviloquence `discriminate` (safely-scoped summon vs invariant Self bound).

## Given-captures round 1 (2026-07-06, post-ruling): caduceus.resend + telekinesis.core GREEN

Applying Jon's capability ruling. THE KEY STRUCTURAL SPLIT discovered immediately:
- **Service traits** (not `Typeclass`-derived) take the capability treatment cleanly:
  `Courier` and `HttpClient` now extend `caps.ExclusiveCapability` (instances retain
  tactics/backends/clients); `Orchestrate` likewise (retains the caller's render function).
  caduceus.resend GREEN (flipped); telekinesis.core GREEN (flipped) — the biggest dependency
  gate in the residual set.
- **`Typeclass`-family instances CANNOT be capabilities today**: `prepositional.Typeclass
  extends Findable, Pure` — making `Postable` a capability produced "Postable is a pure type,
  it makes no sense to add a capture set" plus "object Postable needs to extend Capability"
  (pure instance vals stored in the companion get implied `any`). RESOLVED (Jon, 2026-07-06):
  "`Typeclass` should not extend `Pure` because in general, it's not `Pure`" — the marker is
  dropped; instances' captures are tracked, not asserted away. The old comment warned that
  `contramap`-style combinators relied on the purity assertion; whatever the full gate
  surfaces from that is this round's worklist. The launder seals (jacinta/caesura/stratiform/
  Postable) remain in place for now — with Pure gone they can migrate to honestly-capturing
  given result types incrementally (each needs its consumers' context bounds converted to
  explicit capturing evidence, the coaxial `transmit` lesson).
- **coaxial `Serviceable`** given was ALREADY declared capturing (`(DomainSocket is
  Serviceable)^`); the blocker was the CONSUMER side — `transmit`/`exchange`'s context bound
  demanded a pure instance. Context bounds cannot express capturing evidence: replaced with an
  explicit `(using serviceable: (endpoint is Serviceable)^)` param (the locomotion lesson).
- **`getOrElse` under CC** (telekinesis.internal macro): the `B >: A` bound infers against the
  capture-decorated summon result and fails (E057); a plain `match` avoids the inference.
  General macro-tolerance lesson alongside the annotation-strips.
- cordillera.core: the AsyncTactic given-alias error has evolved away; its remaining first
  error is parasite's pure `?->{}` daemon-block arrow — gated on ⚑3 (daemon semantics), NOT
  on given-captures. Same for obligatory.test.

## Foci/tracks cluster round (2026-07-06): caesura GREEN; cluster dissolved into other classes

The cluster's real blocker: a `raises … tracks …` FUNCTION VALUE cannot be typed under CC (its
honest type is a curried DEPENDENT context function — "Implementation restriction: … not yet
supported"), so test helpers taking `decode: X => result raises E tracks F` params can never
accept the `_.as[R]` lambdas. WORKING PATTERN (caesura template):
1. Helpers become `inline def` with `inline decode`, so the lambda beta-reduces into
   `protect`'s inline position and no function value with the impossible type ever exists.
2. The transparent `validate` sugar types as `Any` inside an inline body ("value protect is
   not a member of Any" — transparent macros are not expanded while typing an enclosing inline
   def), so the helper constructs `Validate[Accrual, [r] =>> r raises E, Focus](initial,
   handler)` DIRECTLY — `validateWithin`'s tree extraction accepts the explicit construction,
   and the aka-named `prior`/`accrual` context accessors still resolve.
3. The derived decoder factory needs the jacinta-style seal: caesura's `DsvProductDecoder`
   ctor keeps its pure `Dsv -> derivation` lambda type and the CONSTRUCTION SITE launders the
   (tactic-capturing) derived lambda via `unsafeAssumePure` (laundering an impure CTOR PARAM
   inside the class does NOT work — the class still retains the param: "Reference …this.lambda
   is not included in {} of the self type"). Same seal applied to stratiform's
   `Tel.{Encodable,Decodable}.apply` shape thunks (stratiform.Tel2's `-> (inner is …)` given
   slots are the same latent trap as jacinta's and can be converted when needed).
Local case classes must stay OUTSIDE the inline helpers (method-local types in inline defs).
Results: **caesura GREEN (flipped)**; jacinta 34→16 errors and ypsiloid 10 — both now blocked
on a NEW named class: **wisteria-anchor-given capture** (`Reference contextual$N is not
included in the allowed capture set 's1 of the enclosing given instance wisteria$1` — the
anchor givens minted by wisteria's derivation reuse capture the consumer's tactic); stratiform
3 errors (enum-union intersection — austronesian's class — and the panopticon lens single);
xylophone 4 (x"" interpolator Text box + others). The `tracks` design question (⚑8) remains
for library-USER ergonomics, but tests no longer block on it.

## Compiler fix #2: `feature/3.8.4/splicealias` (2026-07-05) — anon-instance cluster SOLVED

Root cause of the "anon-instance fresh-var" class (mis-labelled earlier — the capture var was
incidental): when a pickled quote with type holes is unpickled, `PickledQuotes.spliceTypes`
substitutes hole-binder occurrences via a TreeTypeMap, but a symbol whose ClassInfo is unchanged
by the map — an anonymous class whose DECLARATIONS (not parents) mention a binder — is never
copied, so its members keep referring to the binder, whose pickled placeholder info is
`TypeAlias(Any)`. Plain compilation never re-reads those members; capture checking's recheck does
→ `type Self` dealias to `Any` → refinement-member conformance failure + "object creation
impossible". FIX (fork branch `feature/3.8.4/splicealias`, 13 lines): set each binder's own info
to its spliced type (stripping CC's `@caps.internal.inferred` wrappers, which would otherwise
fail the member's declared bounds in override checking) so survivors dealias correctly.
Verified: adversaria, vexillology, vicarious green under CC. TWO follow-ups from the full gate:
- The unscoped fix REGRESSED non-CC jacinta.test (`record.sub.date`): the polyvinyl record macro
  OBSERVES the binder alias through TypeRepr inspection and depends on the `Any` placeholder.
  The fix is therefore gated on `Feature.ccEnabledSomewhere` — non-CC compilation is preserved
  bit-for-bit; only capture-checked runs get the corrected dealiasing. (A future deeper fix would
  address the surviving references themselves — the ClassInfo-decls gap in ReplaceSplicedTyped.)
- wisteria.test stays DEFERRED: with the Specific box gone, its remaining error is pure
  tactic-capture (`Readable[Wrapped]^{given_Tactic_VariantError, wisteria.Tests}` vs the pure
  summon type; even an explicit `Readable[Wrapped]^` ascription is rejected — the required
  capture set prints as `{}`). Same family as the jacinta-derivation cluster; batch with it.
NOT this bug: surveillance.core (`$proxy` = Inliner term proxies, separate), sedentary.core
(`fqcn""` interpolation box). Build branch is now `feature/3.8.4/make-unboxedpure-splicealias`.
NB the wisteria false-green also re-proved: a module-scoped clean compile batch is NOT a valid
signal even for a single suite — only the full gate, then attest.

### Does Soundness compile BETTER on 3.9.0 / 3.10.0? — NO (2026-07-06)

Experiment: throwaway worktree (`/tmp/soundness-ccprobe`, detached at `212bde060`),
`SOUNDNESS_SCALA_HOME` pointed at the `all/3.9.0` and `all/3.10.0` release builds (the repo view
relabels the jars as `3.8.4-propensive`; provenance verified via classpath paths + TASTy minor
version), FULL `./mill clean` before every sweep, gate = `mill --keep-going test.assembly`
(16,497 targets). Baseline: on the 3.8.4 fork row this HEAD is entirely green (attested).

**VERDICT: neither newer row can build Soundness today; 3.8.4+fork remains the only viable
toolchain. The blocker is one shared upstream regression, not capture-checking quality.**

**★ THE shared hard blocker (upstream regression, absent in 3.8.4, present in 3.9.0-RC1 AND
current main):** compiling `gossamer.core` under CC crashes with
`AssertionError: denotation trait SortedSetFactoryDefaults invalid in run 2`
(`SingleDenotation.updateValidity` ← `bringForward`), while rechecking
`new mutable.BitSet(...)` in `gossamer.proximities`. Reproduces with a SINGLE direct dotc
invocation (not a Zinc artifact): the run advances to "run 2" via the compiler's own
macro-suspension, and CC's recheck then brings a stdlib TASTy denotation forward across runs
into the validity assertion. gossamer sits under everything (wisteria → spectacular → gossamer →
world), so both rows prune there. Candidate fork fix #3 / upstream report; repro recipe = compile
gossamer.core sources directly against a compiled classpath with the module's flags (sans
`-Wconf`, whose grammar 3.10 also rejects).

Per-row detail:
- **3.9.0 (`all/3.9.0`):** 49 modules green (incl. contingency.core with the full Unscoped/raises
  machinery, wisteria.core, adversaria, kaleidoscope, panopticon, polyvinyl cores) before the
  gossamer prune. Also red: larceny.plugin (3.8.4→3.9 compiler-API drift, `Constant.apply`).
  CC engine unchanged w.r.t. our fixes: case-2 repros RED on stock 3.9.0-RC1, GREEN on `all/3.9.0`
  — both fork fixes still required. Zero CC gains. Strictly worse than 3.8.4+fork.
- **3.10.0 (`all/main`):** the more interesting row. splicealias fixed natively (#26307); after
  experiment-local migration patches (below) 53 modules green incl. contingency.core AND
  wisteria.core; the graph then still dies at gossamer (same crash) plus a SECOND upstream
  compiler crash: adversaria.core hits `AssertionError` in `Inlines.inlineCallTrace`
  (`assert(ctx.source == pos.source)`, Inlines.scala:344) via `PickleQuotes.pickleAsTasty` —
  quote pickling of inline call traces with cross-file positions.
  Migration cost measured (experiment-local patches in the /tmp worktree, NOT on the branch):
  * 56 anonymous `using erased T` params + 12 anonymous `(erased T)` context-fn params must be
    named ("Erased method parameter must be named") — mechanical, 3.8.4-compatible.
  * proscenium must export `` Predef.`->` `` (3.10 demoted `ArrowAssoc` to a non-implicit and
    moved `->` to an inline extension).
  * NEW CC "Implementation restriction: polymorphic function types cannot wrap impure function
    types": 13 sites in wisteria Product/SumDerivation + vicarious. Fix that worked: make the
    FIRST value arrow after the poly binder pure (`typeclass[field] -> (…) ?=> result`) — inner
    context-fn impurity stays; all sites then compile, including the `aka`-Tagged DSL.
    (Beware the split-layout sites where the poly arrow and value arrow are on separate lines.)
  * larceny: `source.substring` is `String | Null` and 3.10's typed `Constant.apply` overloads
    reject it (3.8.4 took `Any`) — `.nn`; plus the same `-Wconf` grammar break at build level.
  * Deprecations (warnings only): `strictEqualityPatternMatching` now standard; `into` needs
    `-preview`.
- "More capture checking success"? NO new greens on either row: everything that compiled was
  already green on 3.8.4+fork. The residual CC classes (handler-tactic existential, Foci, etc.)
  remain UNTESTED on 3.10 — their modules sit above gossamer. Retest once the denotation crash
  has a fix; 3.10's CC engine is otherwise plausible (it processed the whole reachable graph
  without CC-specific failures beyond the poly-fn restriction).

### splicealias across compiler versions + fork branch conventions (2026-07-06)

Per-version necessity, established with a NEW self-contained calibrated repro
(`rep/splicealias-repro/` — macro splices a type hole into an anon class whose *decls* mention
the binder; `check.sh <scalac>` compiles the macro pass then the CC use pass; first synthetic
shape calibrated immediately, reproducing the exact adversaria signature
`Found: Object with repro.TC {...}^'s1, Required: repro.TC{type Self = String}`):

| row | stock | verdict |
|-----|-------|---------|
| 3.8.4 | RED | needed — `feature/3.8.4/splicealias` (existing) |
| 3.9.0-RC1 | RED (`PickledQuotes.scala` byte-identical to 3.8.4's) | needed — ported as `feature/3.9.0-RC1/splicealias` (clean cherry-pick of `ef98f60a79`) |
| main | — | NOT needed: upstream fixed the root cause 2026-06-25 — issue #25245, PR #26307 (`6d557cf587`): the ClassInfo case clones the decls scope whenever a decl references a spliced type, so `mapSymbols` copies the class and remaps member infos. This is exactly the "deeper fix" anticipated above, and it landed after the 3.9.0-RC1 cut. Consequence: no upstream PR for splicealias is warranted; the 3.8.4/3.9.0 branches are backports of a problem upstream has since fixed differently. |

Branch conventions settled with Jon: independent fixes (`unboxedpure`, `splicealias`) live as
single-feature branches directly off the version base and are combined ON-DEMAND by merges
(`feature/<ver>/make-…` hyphenated names for selective combos); `make`/`wasm`/`witcall` remain a
necessarily-stacked linear chain. NEW: per-version everything branches in a separate `all/`
namespace — `all/3.8.4`, `all/3.9.0-RC1`, `all/main` = the `make-wasm-witcall` stack tip + a
merge per independent feature (splicealias omitted on main per the verdict above). All merges
were clean; all three distributions build (`make`) and pass the repro matrix:
stock 3.8.4 RED / `all/3.8.4` GREEN; stock 3.9.0-RC1 RED / `all/3.9.0-RC1` GREEN; `all/main`
GREEN without splicealias. Branches pushed to propensive/scala.
NOTE (not acted on): the soundness build worktree stays on
`feature/3.8.4/make-unboxedpure-splicealias` — switching to `all/3.8.4` would swap the Scala.js
stdlib to the scala-wasm 1.22 runtime and add the wasm backend, requiring its own full gate +
re-attest. Also flagged: the 3.10.0 row's `make` Makefile bakes a stale `VERSION :=
3.9.0-RC1-propensive` (the `git.hash` in compiler.properties confirms the right tree; only the
string is wrong), and 3.8.4's unboxedpure commit still carries the stale `project/Build.scala`
pin `dottyVersion = 3.8.4-cc1` (inert under the Makefile build).

RENAMED (2026-07-06, same day): version rows `3.9.0-RC1` → `3.9.0` and `main` → `3.10.0`
(upstream main's `developedVersion` is 3.10.0), locally and on propensive/scala (old names
deleted from origin; worktree HEADs followed automatically). References above predate the
rename. 3.9.0-final prep is tracked via local branch `release-3.9.0` → `upstream/release-3.9.0`;
at rename time its HEAD == the 3.9.0-RC1 tag (zero prep commits), so the 3.9.0 row needed no
rebase — when upstream's branch moves, rebase the row's feature branches onto it and
reconstruct `all/3.9.0`.

## Audited branch changes — kept

- **17 `unsafeAssumePure` sites** (parasite ×13, ambience.Property:115, gossamer.Builder:53,
  ultimatum.Panes:59): ALL carry safety-argument comments already; compliant with the 2026-07-04
  policy. Worth re-probing after new CC work whether any become removable (esp. parasite's
  worker-registry pair, the known reach-capability hard case).
- **galilei Handle** (`86406d2f2`): dropped `is Streamable`/`is Writable` givens for direct
  `write`/`stream`/`read` methods. KEPT — the commit documents the genuine CC constraint (given
  resolution widens a scoped capability's capture to `{any}`), and the direct methods preserve
  function; consumers migrated. This is coherent with CC's goal: a scoped `Handle` must not escape
  through a widened given.
- **Calendar.jdn restructure** (`66f80a818`): under an *accruing* tactic the invalid-date path now
  returns `computeJdn(invalid)` instead of the old per-calendar sentinel. KEPT — the old sentinels
  were arbitrary and mutually inconsistent (`Date(2000,1,1)` here, `julianDay(0)` there); the new
  behaviour is uniform, deterministic, and arguably more sensible (Gregorian March 32 → April 1).
- **Pojo codec `provide` seal** (`c09ccbe35`): mirrors the established jacinta/stratiform/ypsiloid
  pattern. KEPT pending any test evidence to the contrary.

## Audited branch changes — flagged for Jon

- **parasite daemon error propagation** (`ad3511b34`, whose message wrongly claims "no source
  changes"): daemon-raised errors now escalate to `Fault` instead of an enclosing `handle` block;
  the tests "An error uncovered by an inner handler is handled by the outer handler" and "A case
  may re-emit a different error to the enclosing handler" were DELETED, and "A handler handles a
  daemon's emitted error" now asserts the inverse. This matches the known open design question
  (boundary-based Emit capture is CC-rejected), but it is a user-visible semantic change that
  should be either blessed or redesigned — not silently shipped.
  Also `given monad: (Monitor^, Probate^) => Monad[Task]` dropped its `Tactic[AsyncError]`
  requirement (whole instance laundered pure). Commented, but the dropped error-tracking on
  `bind`/`point`/`map` deserves explicit sign-off.

## Deferred-suite triage under `3.8.4-cc1` (2026-07-04, full-clean `mill -k test.assembly`)

Enabled 35 case-2-class suites; **6 green** (kept enabled): abacist (was "multi-blocker"!),
anticipation, chiaroscuro, mosquito, probably, spectacular. 29 red (toggles reverted), by class:

- **Anon-instance fresh-var** (adversaria, vexillology, vicarious, wisteria²⁄₂, aviation¹):
  `Found: Object with Trait {...}^'s1 / Required: Trait{pure refinement}` at an inline-given
  summon of a macro-built instance. NOT fixed by: the compiler patch, `extends caps.Pure` on the
  trait (contextual.Interpolation already has it and still boxes), macro-side ascription,
  macro-side `asInstanceOf`, or `transparent inline given` (all tried on adversaria — the Found
  type never changes, so the var attaches at expansion, not to the RHS). Does NOT reduce
  synthetically (a minimal trait+inline-given+anon-instance compiles clean).
  **ROOT CAUSE (direct dotc + -explain, 2026-07-04): not boxing at all.** The `^'s1` var is empty
  and irrelevant; the failing subtype step is
  `hasMatchingMember(anon.Self, [= Example1.type]) → evidence$1$11 <: Example1.type → Any <:
  Example1.type = false`: under CC's re-check of the (pickled-quote) macro expansion, the inline
  type-parameter proxy `evidence$1$11 := Example1.type` LOSES its alias and widens to `Any`, so
  the anon class's `type Self = entity` member no longer matches, with a follow-on "object
  creation impossible (2 unimplemented members)". Inliner/pickled-quotes proxy handling under CC
  (the proxy-type problem the #16978 thread flags), not a capture-set guard — a substantially
  bigger compiler fix than the two deployed guards. Deferred to its own workstream.
  Repro: `java -cp <3.8.4-cc1> dotty.tools.dotc.Main -classpath <adversaria.test cp> <its opts>
  -Ycc-new -language:experimental.captureChecking -explain lib/adversaria/src/test/adversaria_test.scala`.
- **Foci codec-helper** (caesura, jacinta, stratiform, xylophone, ypsiloid): `validateX(x)(_.as[R])`
  — the lambda's inferred `Foci[Focus^'s2]^'s3 ?->'s4 Tactic^'s5 ?->{x$0} R^'s6` won't unify with
  the declared `raises … tracks …` context-function type. The long-standing uncracked shape;
  unchanged by the compiler patch.
- **capturing-raises / ThrowTactic^{any} → raises ^{any²}** (telekinesis, scintillate, ethereal,
  profanity, apoplexy + the known 7): now clearly the dominant remaining class. Phase R
  (contingency encoding) or compiler work.
- **safely/OptionalTactic Label fresh-vars** (exoskeleton, obligatory): related to the above.
- **Singles**: serpentine (`toward` macro Text^'s1), galilei (Path Topic refinement), distillate
  (`As[Int]` extractor `Text^{}` — empty box INSIDE an inferred unapply type, not an explicit
  tpt, so the patch's strip doesn't reach it), panopticon (Optic `->{fresh}` varargs), coaxial
  (**real** escape finding: `port.listen` result leaks `any` into `val server` — possibly a
  genuine API smell worth a scoped redesign), parasite (AtomicReference boxed union), austronesian
  (`unsafely` nested context-fn), enigmatic (BlockCipherPadding given `^{any}`), baroque
  (Multiplicable `?1.Result`), breviloquence (Cbor Ast union), honeycomb (h"" Text^'s1),
  superlunary (dispatch fresh), aviation (Interpolation box + Tzdb raises tail).

Kept (unverified-but-harmless prep): wisteria_test's non-capturing `uncheckedErrors` tactic +
`provide[Tactic[VariantError]]` seal in the Readable fixture — the documented fix for the
derivation-capture half of wisteria's errors; the suite stays deferred on the Specific box.

## Attest-caught runtime regression: chiaroscuro labels under CC (fixed)

Enabling chiaroscuro.test compiled clean but FAILED 3 tests at runtime under attest — compile-green
≠ behaviour-preserved, again. Root cause (found by instrumenting `rudiments.internal.name`): under
capture checking, inferred types reaching an inline call site arrive as
`Double @scala.caps.internal.inferred`; `typeName`'s `TypeRepr.show` rendered the annotation, and
chiaroscuro's `rewrite` regex then extracted the LAST dotted segment — literally "inferred" — as
the display label (`Primitive(inferred, …)` instead of `Primitive(Double, …)`). The decomposition
VALUES and implicit branch selection were correct throughout; only the rendered name broke.
FIX (macro-tolerance, honest): `rudiments.internal.name` now strips any `scala.caps.*` annotation
(recursing into type arguments) before `.show`. All 12 chiaroscuro tests pass under CC.
LESSON for the taxonomy: `@scala.caps.internal.inferred` wrappers reach macros via inline type
parameters in EVERY CC-enabled module — any macro that pattern-matches or renders `TypeRepr`s
may need the same stripping (candidates: quantitative `checkable` MatchError, cataclysm
`Attribution` "must be a string literal" — the macro-under-cc class).

## Frontier-core enablement round (2026-07-04)

Attempted the six parasite-independent cores. **Enabled: imperial.core.**
- quantitative.core compiled under CC (fixes: `->` conversion params + `trait protointernal
  extends caps.Pure`) but was REVERTED to non-CC: the full gate showed the NON-CC
  `quantitative.test` breaking against the CC-compiled core — `0.5*Second/Metre` left an
  unreduced `?1.Result` (CanEqual failure). **New constraint discovered: a module whose
  TRANSPARENT macro givens yield refined types (divTypeclass etc.) pickles quotes under CC whose
  refinements no longer reduce in non-CC dependents.** Such macro-defining cores must be enabled
  only together with (or after) their dependents, or after a compiler-side fix. The
  `protointernal` purity marker is kept (compiles without CC; forward prep); the `->` params were
  reverted (`->` is CC-only syntax). The predicted `checkable` macro crash did NOT occur at core
  level (test-level concern).
- imperial.core: `case class BaseLayout extends caps.Pure` (pure path data; also keeps nested
  layouts' `Topic` tuple members like `Home.type` pure).
Deferred with findings:
- honeycomb.core: deep macro-under-cc (22 errors, several shapes: wildcard-summon `?N.Form^'s`
  refinements, quote patterns expecting `Expr[value^{}]^{}`, `$proxy` intersections). Direct
  Expr binding didn't reduce it. Needs its own session.
- aviation.core: 43 errors — the known Tzdb non-inlinable `raises` tail + `As[Base24]`
  extractor (distillate class).
- telekinesis.core (9) + cataclysm.core (3): a NEW named class — **given-captures-context-param**:
  `given x: Tactic[E] => X = …` instances capture their tactic (`Found: x{val x$1…}^{x$1}`,
  "cannot flow into {}"), plus cataclysm's `String.format` Java-varargs box (`Int` vs
  `(Object|Null)^'s1`). The given class is an API-design question (such givens ARE capabilities —
  declare them capturing, or restructure) tied to the Emit/Tactic capability model; batch with
  Phase R.

## Straggler-core sweep (2026-07-04, round 4)

**METHOD LESSON: a module-list clean compile (`mill clean && mill --keep-going <27 targets>`) is a
FALSE-GREEN signal** — 27/28 passed in isolation, but the full `test.assembly` gate re-ran them
with 14 real failures. Only the full-tree gate (then attest) counts.

Green (kept): **burdock.boot, stratiform.time** (+ imperial.core from round 3).
Red (reverted, first-error classes):
- probably.cli: `given testable: Testable = this` — `Suite^{any}` into pure `Testable` (the
  suite is genuinely capability-ish; needs a capturing `Testable^` declaration or design call).
- punctuation.core: synthesized union-literal tree (`H6` heading level `Int` vs `1|2|…|6`).
- surveillance.core: path-dependent `evidence$N$proxy1.Self` mismatch (inline proxy class again).
- jacinta.records: `class JsonBlueprint` is judged a capability (its `Intensional` field types
  carry captures) → object-capability wall.
- anthology.bundle: capturing-raises (`Tactic[ZipError]^ ?=>` existential).
- scintillate.server (gates the whole JVM stack), jacinta.schema, obligatory.grpc, profanity.core,
  archimedes.core, savagery.core, stratiform.binary/records, tarantula.core: not yet classified
  individually (mixed raises/capability shapes) — next round's worklist.
Skipped (downstream of reds, retried in round 5): apoplexy.core, caduceus.resend,
embarcadero.containerd, ethereal.core, exegesis.core, orthodoxy.core, obligatory.json,
perihelion.core, punctuation.ansi, sedentary.core, synesthesia.core.
zeppelin.core: deferred — `Zip.Entry` genuinely captures its lazy `storedBytes` thunk (the
LazyList-confinement limit); a real design case, not a spurious box.

## Straggler convergence rounds 5-8 (2026-07-04) — 10 modules enabled

**Enabled + gate-green: burdock.boot, stratiform.time, stratiform.records, obligatory.json,
perihelion.core, punctuation.ansi, archimedes.core, savagery.core, caduceus.resend,
orthodoxy.core** (full-clean `test.assembly` 16177/16177 SUCCESS).
`->` pure-function fixes: archimedes `QuantityEncodable.lambda`, savagery `Transformable(get, put)`,
stratiform `TelBlueprint.intensional`/`record`, and `polyvinyl.Specification.build`'s abstract
`transform` param (CC overrider stratiform matches with `->`; non-CC jacinta.records overrides
with `=>`, which non-CC compilation accepts).
Deferred with diagnosis:
- **jacinta-derivation cluster** (apoplexy.core, synesthesia.core, exegesis.core, jacinta.schema
  + cataclysm²): `Json.DecodableDerivation.derived`'s Morphology/field-decoder by-name thunks
  capture the consumer given's `Tactic[JsonError]` param (primitive field decoders are
  tactic-taking givens), and `Json.Decodable.apply(shape0: -> Morphology)` is (rightly) pure.
  ONE fix in jacinta's derivation/factory design would clear the whole cluster.
- **capturing-raises additions**: ethereal.core, embarcadero.containerd, anthology.bundle,
  scintillate.server (Loggable ?=> variants) — Phase R.
- tarantula.core: `Navigator.this` captured by nested `Server` (browser session is genuinely
  capability-like — design). sedentary.core: `fqcn""` Interpolation box (anon-instance class).
  jacinta.records: object-capability wall (Intensional fields). probably.cli: `Suite^{any}` into
  pure `Testable`. punctuation.core: synthesized union-literal tree. surveillance.core:
  `evidence$N$proxy1.Self` inline-proxy mismatch. zeppelin.core: genuine lazy-thunk capture.
- GOTCHA repeated twice now: `->` is CC-only syntax — reverting a module's toggle must also
  revert its `->` edits (quantitative, tarantula).

## larceny + vacuous suites: confirmed runtime-incompatible with CC (2026-07-04)

Both compile clean under CC but vacuous FAILS 3 tests at runtime ("Abstract type not proven
distinct…"): they are larceny `demilitarize` compile-error assertions, and with CC flags on the
test module the probed compilations legitimately produce different diagnostics. Not forced;
both stay deferred (as the old characterization predicted). Revisit only if the larceny plugin
grows CC awareness.

## Fixes applied in this pass

- **jacinta `divisible2`** (`jacinta.JsonPointer.scala:118`) and **ypsiloid `divisible2`**
  (`ypsiloid.YamlPath.scala:125`): the `Divisible:` SAM-factory form minted `Ordinal^'s1` under CC
  (jacinta was the attest-blocking red; ypsiloid only surfaced on a forced recompile — the CC
  multi-pass false-green effect). Replaced with explicit `new Divisible { … }` anonymous classes —
  compile under CC even on STOCK 3.8.4 and keep Scala.js linking intact (no `= lam` JS debt).
  These were the only two `by Ordinal` factory sites; the `by Text` twins don't box. NB the
  patched compiler does NOT fix this shape (fresh var on a pure opaque, not an empty set/tuple).
- **xenophile.wasm `enc`/`dec`** (`xenophile.Wasm.scala:52,61`): codec-builder lambda params
  changed `=>` → `->` (pure function). All 22 call sites pass pure accessors; a capturing lambda
  would make the codec instance itself a capability, which `Encodable`'s pure self type forbids.
  Surfaced only under `3.8.4-cc1` in the full-clean gate.
- **Scala.js under `3.8.4-cc1`**: `org.scala-js:scalajs-scalalib_2.13:3.8.4-cc1` does not exist
  upstream; republished the identical 3.8.4 jar under that version in `~/.ivy2/local` (hand-written
  ivy.xml). The payload is compiler-independent (sjsir of the 2.13 stdlib).
- **`.js` cross-modules × CC — pre-existing, deferred**: the `.js` modules inherit the JVM
  scalacOptions, so CC-enabled modules' js twins are capture-checked too — and they have NEVER been
  built on this branch (#1453 verified them on main, which has no CC; attest gates JVM only).
  Verified pre-existing on STOCK 3.8.4 (not caused by the compiler patch): contingency.core.js
  fails at `contingency.Fatal.scala:40` (`contramap`'s SAM instance captures `lambda` against
  Fatal's empty self capture set); contextual.core.js and panopticon.core.js also red. JVM twins
  of the same sources compile — the divergence is unexplained (plugin/tree differences?).
  Treat `jsAll` × CC as its own later workstream.


## Slicing: verification determinism and the platform-split transition (2026-07-08)

`commit.gpgsign=true` meant every re-slice re-signed commits, changing all SHAs despite
fixed commit dates — verification resume markers never matched. The verification series is
now sliced unsigned (deterministic SHAs); the final reviewed series is re-signed, with
equivalence proven by per-position tree-hash equality (trees exclude signatures).

The platform-split commit (serpentine+galilei) is a two-sided API transition: it moves the
OS platform types AND changes `Radical#length`/`decode` to `raises PathError`, so direct
path-API consumers (hellenism, urticose, zeppelin, octogenarian, bitumen, exoskeleton,
ziggurat, ethereal) fail in both directions across it (verified by hybrid probes: old-vs-new
at prefixes 32/64/102, new-vs-old in a final-tree-with-old-split build). They convert
atomically in the split commit. One-sided consumers (mandible, punctuation — plus profanity,
whose test deps on exoskeleton.rig) convert in their own commits ordered after it.
nomenclature's test is gated from its conversion until the split lands (its tests use
hellenism's capturing `cp""` interpolator).

The same analysis applies to zephyrine: its conversion removes `PositionTracking` and gives
`Cursor` a second (capture) type parameter, and Scala has no default type arguments, so all
Cursor-naming consumers (jacinta, honeycomb, xylophone, ypsiloid, cataclysm, stratiform,
telekinesis, scintillate, gesticulate, perihelion, obligatory) convert atomically with it.
Three unit-level cycles were broken with hybrid-build evidence (each 16508/16508 green):
harlequin converts after the fold (its md module needs new honeycomb; converted obligatory
tolerates old hyperbole), legerdemain converts after the fold (converted telekinesis
tolerates old legerdemain), and harlequin tolerates old punctuation/hellenism.

Every prefix of the final 107-commit series was verified by a full `test.assembly` build
(clean-retry on zinc cross-batch artifacts), split across two worktrees.

## Separation checking for the streaming kernel: Phase 0 characterization (2026-07-11)

Plan: apply `language.experimental.separationChecking` to the mutable streaming fast paths
(zephyrine windows/Conduit hand-off/Cursor, then turbulence and the HTTP stack), replacing
the convention-only single-owner discipline currently gated by `Unsafe`. Full plan in
`~/.claude/plans/now-that-we-have-expressive-summit.md`; probe suite + findings table in
`rep/sepcheck-probes/README.md`. All 20 probes green on BOTH rows (3.9.0-RC1-propensive and
3.10.0-propensive, single-shot fork scalac).

Key decisions established by the probes:

1. **Scoped CPS borrows are the window mechanism.** `reading[T](lambda: (storage, start,
   limit) ->{caps.any, this.rd} T)` rejects both refill-during-borrow and storage escape.
   First-class windows stay temporal (unexpressible) — raw accessors that remain keep
   `Unsafe`.
2. **Kernel stage types re-parent to `ExclusiveCapability, Stateful` — NOT `Mutable`.**
   Mutable implies the Unscoped classifier, and an Unscoped capability cannot capture
   non-Unscoped things (Cursor's `load` thunk, any stage wrapping an upstream). The
   exclusive/read-only discipline is identical without Unscoped.
3. **`Addressable.Storage` stays untracked.** The built-in Array-as-Mutable treatment does
   not compose through an abstract type member (bare abstract param = pure; fresh results
   don't flow; exclusive abstract fields can't be reassigned). Safety attaches to the
   STAGE capability; generic storage primitives keep their current typing. Concrete-array
   code (compaction, ensureCapacity-style swap, freeze) is fully supported.
4. **The read-only cascade is CC-level**: consumers compiled without the sepcheck import
   still get bare-ref = read-only against re-parented kernel types. Re-parenting is
   therefore a repo-visible API change (mechanical `^` sweep), gated behind the plan's
   decision gate; `consume`/hidden-set/freeze diagnostics remain per-unit.
5. The 3.9 row needs no SepCheck cherry-pick so far (`562b513a4e` absent but the anonymous
   factory shape is green). GOTCHA for kernel authors: declare normal members before
   `consume` methods in a template (later members are "hidden by" the consume result —
   upstream-reportable, like the abstract-Storage opacity).

## Sepcheck Phase 1/2 outcome: enforcement needs re-parenting; single-copy loader shipped (2026-07-11)

Two further probes killed Phase 1 as scoped (file-local `consume` in Conduit):

- `consume` on an UNTRACKED abstract-Storage param is VACUOUS — use-after-consume compiles
  clean. Combined with the P5 finding (Storage can't be tracked through the abstract
  member), a Conduit-internal consume helper would be safety theater; not shipped.
- A tracked carrier (concrete `Slab extends Mutable` field) fails differently
  (`p9-field-move.neg`, both rows): a tracked capability cannot be MOVED out of a field —
  the field read widens to a fresh `any` hiding the enclosing instance, rejecting the
  re-mint and everything after. No take/replace primitive exists. And the update-override
  rule chains commit/flush→publish→update all the way into Intake's public methods, so
  enforcement anywhere in Conduit requires the Stateful re-parenting of Intake itself.

CONCLUSION: separation checking's enforceable value for the kernel starts at Phase 3/4
re-parenting (exclusive/read-only stage discipline, consume factories/combinators, borrows,
freeze) and the hand-off/field-swap points keep one audited Unsafe site each even then.
Phases 1–2 as originally scoped deliver no checking; dropped in favour of presenting the
decision gate with this evidence.

Independently shipped (no sepcheck dependency): the stream→cursor single-copy refill.
`Cursor.Filler` (direct fill into the cursor buffer) replaces the materialize-then-copyChunk
loader in the stream-backed factory; the window is read, transferred and skipped within one
fill — the borrow discipline applied manually at the one place a cursor touches a window.
zephyrine suite 233/233; new benchmark `Cursor[Data].next over Stream, 100 × 100-byte
blocks`: 12.124 µs → 9.397 µs per 10 KB (82.5k → 106.4k op/s, ~29% more throughput).

## Sepcheck Phase 3: Cursor is now a stateful capability; fork fix #11; the parser wall (2026-07-11)

**Fork fix #11 `inlineupdate`** (both rows, pushed): inline accessors now inherit the
update classification (`AccessProxies.newAccessorSymbol` sets the Mutable flag, gated on
separationChecking) — without it every `inline update def` mutating a private var fails
inside its synthetic accessor. Probe P10 green on both rebuilt rows; build branches
rebuilt and pushed (3.9 `...-staleread` @016f16e656, `all/3.10.0` @86cd606d28).

**Cursor converted** (zephyrine suite 233/233): `extends caps.ExclusiveCapability,
caps.Stateful` (NOT Mutable, per P4); ~27 members classified `update` (no pure peek
exists: anything that can lazily refill mutates); `marks`/`offsets` fields `Array[Long]^`;
unit is separation-checked. Bare `Cursor` = read-only is enforced in CC-only consumers
(verified by deliberate-misuse compile).

**Transparent-factory gotcha**: the expansion's type pins the tracked-val refinement to
expansion-local `$proxy` singletons; avoidance then collapses the fresh capture to `^{}`
and every update call is rejected as read-only. Fix: all four factories bind and ascribe
`val cursor: Cursor[data, …]^` internally (load-bearing comment in file). COST: the
refinement is stripped — `Operand`/`Target` go abstract on factory-built cursors; the
per-medium extensions (peek/expect/buffer) are unaffected; direct `clone`/`seek`-operand
users cast (8 sites, zephyrine tests only). Upstream-reportable (with the P7/P9/P5 items).
The iterator factory's loader is additionally SEALED (`unsafeAssumePure`) and its
iterator param untracked.

**THE PARSER WALL (decision needed)**: jacinta's pooled `Parser` (ThreadLocal reuse,
`private var cursor` field) cannot hold an exclusive cursor in a CC-only unit — a fresh
capability cannot flow into an exclusive var field (`any` vs `any²`; the write-side dual
of P9), casts don't launder it, and `@untrackedCaptures` doesn't relax it under plain CC.
Options: (a) separation-check jacinta.Json.scala and classify Parser as
Stateful+ExclusiveCapability with update methods (~30 methods; the principled path — the
ThreadLocal pool then also needs a capability-aware shape); (b) fork accommodation
allowing fresh-into-`@untrackedCaptures`-field assignment under CC; (c) revert Cursor
exclusivity. jacinta reverted to pristine on this branch pending the decision; the other
8 parser modules are expected to hit the same pattern wherever they field-hold cursors.

## Sepcheck jacinta conversion: 95% done, blocked on cap-param field admission (2026-07-11)

Option 1 executed: `Parser` extracted from jacinta.Json.scala into its own separation-
checked unit (jacinta.Json.Parser.scala — keeps the derivation-bearing Json.scala away
from the sepcheck import), re-parented `ExclusiveCapability, Stateful`, ~40 methods
classified `update` by compiler-driven fixpoint sweep, `chars`/keyCache arrays exclusive,
`StringScanContinue` frozen to `IArray`, pool hand-out cast to `Parser^` (asserts the
per-thread single-owner invariant the ThreadLocal pool provides by construction).

Lessons that took bisection:
- A method result must be `Cursor[Data, {}]^` — the `^` matters (bare = implicit read-only
  `.rd` result) and the WILDCARD cap arg `Cursor[Data, ?]` misbehaves; use the concrete
  `{}` arg.
- Method-result freshes ARE admissible into exclusive fields (probe-proven, incl. cross-
  module and under the full flag set) — EXCEPT for classes with a `cap^` capture-set
  parameter: `p11-capparam-field.neg` (19 lines, self-contained) shows plain factory,
  ascribed local, consume adapter, and direct `new` ALL fail with "fresh … is not visible
  from any in variable …", and `@untrackedCaptures` does not relax it. Cursor has a cap
  param, so Parser's three cursor-reset assignments are blocked. FORK FIX #12 candidate:
  the admission logic (maxSubsumes/levelOK — ctxresult-adjacent) treats the CapSet type
  argument's presence as level-relevant. Until then jacinta.core does not compile; the
  conversion is committed as WIP.

## Fork fix #12 VERDICT: not a bug — Unscoped is the design; Cursor re-parented to Mutable (2026-07-11)

Jon's constraint (only fix genuine compiler bugs) applied to P11. Root cause found in
`Capability.acceptsLevelOf`: level checking is waived for Unscoped-classified capabilities
(`|| classifier.derivesFrom(defn.Caps_Unscoped)`). Scoped exclusive capabilities not
flowing into longer-lived fields is the INTENDED discipline — it protects a real hazard
(a pooled parser outlives the method frame; a cursor whose loader captured a `withFile`
handle must not be smuggled out via a field). NO COMPILER CHANGE.

Sound design instead: **Cursor extends `caps.Mutable`** (Unscoped), with the loader FIELD
sealed pure at the factory boundary (`unsafeAssumePure`, the one audited point) so the
class captures nothing non-Unscoped. Confinement moves to the API: the loader's
capabilities live in the `cap` TYPE ARGUMENT, and probe-verified, a cursor over a
file-reading loader CANNOT escape `withFile` (type-variable instantiation rejects the
leaked capability). zephyrine 233/233 green; jacinta's field assignments now admitted.

jacinta status: compiles down to 10 errors, all mechanical, two patterns:
1. **Cursor-op hiding**: any binding of the exclusive cursor field (explicit val, or the
   inliner's `Cursor_this` receiver proxy) is typed as a widened fresh whose hidden set
   covers the Parser itself, so parser state may not be touched afterwards in the same
   scope. DISCIPLINE (applied to reconcileLineation/moreSlow/bom): pre-read parser state
   into locals, bind the cursor ONCE inside a `locally:` block, do all cursor work through
   that binding, write parser state after the block. Remaining sites: holding/tail region
   (~714-740), parseWord (~826). NOTE: a toy WITHOUT Cursor's `cap^` type parameter does
   not exhibit the hiding (p14 shape is green) — the widened-fresh typing of
   cap-parameterized field reads is upstream-discussion-worthy, but the statement rule
   itself is by-design.
2. **`raises` result hides this** (line ~758 `tail`): update methods with `raises` sugar
   get context-function results that capture `this` — the established convention from the
   3.10 work applies: explicit `(using Tactic[...])` parameter instead of `raises`.
Also fixed en route: ThreadLocal pool is an erased `AnyRef` boundary with one rim cast
(`borrow()`), matching the Conduit-queue precedent; `TenPow`/`StringScanContinue` frozen
to `IArray`; Bcd.finish results freeze-asserted (opaque over post-finish-immutable array);
buffer-pool getters de-inlined (per-expansion reach caps don't unify).

## jacinta GREEN (298/298); the block-scoping discipline codified (2026-07-11)

jacinta.core compiles clean (from-scratch module build) and its full suite passes with the
Parser as a separation-checked stateful capability. gesticulate + telekinesis converted en
route (operand casts; `Cursor[Data, {}]^` params — concrete cap arg, never `?`, which
collapses inline receiver proxies to read-only; `Http.parse` returns `Request^` since the
body thunk legitimately retains the local cursor — local fresh may hide in a fresh result).

The reusable discipline for stateful holders mixing own state with a held capability:
1. NEVER bind the exclusive field (or let an inline method's receiver proxy bind it) in a
   scope that later touches other own-state: pre-read own state into locals, bind the
   capability ONCE inside a `locally:` block, do all capability work through that binding,
   write own state after the block.
2. Methods that READ the capability field must be non-inline (a private field read from
   inline code synthesizes an accessor whose exclusive result type is a template-level
   hider barring other member declarations — P7's member-order rule, unfixable by
   reordering since the accessor placement isn't source-controlled).
3. `raises` sugar on update methods → explicit `(using Tactic[...])` (context-function
   results hide `this`); same for methods returning fresh values built inside `yet`
   by-name operands or raising closures (hoist to a binding, or convert the method).
4. Scratch arrays: exclusive (`Array[T]^`) with element access through DIRECT field paths
   only (the Cursor.recordMark pattern); a local binding of one hides the owner.
5. Post-parse-frozen data: type it IArray and freeze at the single build site
   (`.immutable(using Unsafe)`) instead of laundering at use sites.
6. Cross-thread/pool rims stay as documented casts (ThreadLocal pool borrow()).

OBSERVATION (worth confirming upstream): once one unit of a module enables
separationChecking, CC-only units compiled in the same run exhibit sepcheck-flavoured
typing (fresh/rd decorations on Array/IArray construction, Stateful classification
demands) — the module effectively converts as a whole. Plan the per-module sweeps
accordingly (the module is the gating unit, not the file).

## Query per-module test failures: pre-existing, both compilers (2026-07-11)

The 5 telekinesis Query tests (`Query.make(...).show` expecting url-encoding) fail in
per-module `mill telekinesis.test.run` on a CLEAN build of MAIN with BOTH the
pre-inlineupdate and current compilers (verified via a scratch worktree at c494765a6 and
a temporary rebuild of the pre-fix compiler): `.show` resolves legerdemain's companion
`Query is Showable` (debug format). The attested umbrella `soundness.Tests` bundle
compiles all test sources together, where the implicit scope evidently differs. NOT a
regression from this branch or from fork fix #11 (which is thereby exonerated of
CC-only-unit effects). Left as-is; flagged for a separate look at the per-module/umbrella
implicit-scope divergence.

## Phase 4 in flight: kernel re-parented and Conduit split (2026-07-11, branch sepcheck-kernel)

zephyrine.core GREEN with the full Phase-4 kernel: Producer/Stream/Intake/Duct extend
`ExclusiveCapability, Stateful` (capture-friendly — NOT Mutable: implementations capture
iterators/queues/sockets) with honest update classification; Conduit is now a FACTORY
returning `((Intake[medium] over Credit)^, (Stream[medium] over Credit)^)` over a private
`SharedCapability` core (queue/atomics; volatiles untracked — JMM-managed);
through/flowTo/accepting are consume-typed (Phase 5's pipeline semantics), with
construction hoisted into `throughDuct`/`acceptingDuct` helpers whose consume PARAMETERS
carry explicit sets — a local binding of the fresh duct would hide it from the anonymous
class that wraps it (the statement rule); Ductile's `duct` takes `consume stage: Self^`.

New workarounds proven this leg:
- Overriding/implementing an update method requires RESTATING `update`.
- Fresh stateful instances capturing evidence type as `^{evidence, caps.any}` results
  (naming the evidence; hiding only their own state) — Sink.buffered, Source.stream.
- Varargs of capabilities: follow the compiler's hint — capture-polymorphic
  `[cap^](sources: (Stream[...])^{cap}*)` fixed Confluence's reach-leak; while-loops
  instead of for-comprehensions (the desugared foreach closure captures the reach).
- Collection/fiber rims carry `AnyRef` (the Conduit-queue precedent): Manifold's
  subscribers and Confluence's per-fiber hand-offs.

REMAINING for the next leg: ~10 errors in turbulence_core.scala (legacy LazyList-view
sections: freeze-casts + flow sites), then zephyrine tests (Conduit pair destructure),
coaxial/galilei/hieroglyph/scintillate/telekinesis sweeps (same recipes), Phase 5 surface
(borrow-based foreach/fold + freeze-based memoize on Stream^; combinators exist via the
consume-typed through), full gates. LazyList-bridge REMOVAL deliberately deferred: needs
Jon's API review (public break).

## Phase 4/5 sweep: repo compiles except telekinesis (2026-07-11, sepcheck-kernel)

Full `soundness.all` is green EXCEPT telekinesis.core (three small error classes left):
1. `Request is Showable` given: lambda param needs the Request refinement ascription
   (the class type now carries the body-thunk refinement).
2. `() => Stream(cursor.remainder.iterator)` at Http.scala:386: fresh-in-thunk-result
   admission ("any not visible from any² in method parse") — p11-family; likely needs a
   named helper returning the thunk, or a rim.
3. `Http.emptyBody()` result is bare (read-only) — needs `(Stream[Data] over Credit)^`.
Then: apoplexy/scintillate knock-ons from the thunk-type sweep (`=> (Stream[Data] over
Credit)^` swept across galilei/telekinesis/apoplexy), test suites, Phase 5 tests,
LazyList-bridge removal (Jon approved; NOT yet started — Streamable in 44 files), gates.

This leg's recipes: Producer factory results exclusive; serializer helpers take
`Writer^`/`ProtobufPrinter^` (capability wrapper classes over their producers);
consume-to-consume argument forwarding is NOT admitted (neutral-carrier hop);
`lazyList` seals INSIDE its definition (LazyList is pure — cannot carry the consumed
stream's capture; `^` on LazyList is a case-2 error); enum payloads holding stream
thunks type them `() => (Stream[...])^`.

## Spring: fresh scoped results must come from methods, not lambdas (2026-07-11)

Root cause of the telekinesis tail (P12, `p12-thunk-fresh-*.scala`): `Stream` is a
SCOPED exclusive capability (ExclusiveCapability + Stateful, deliberately not
Unscoped), and a lambda may not mint a fresh scoped capability as its result — the
closure's per-call fresh is level-bound to the closure and "not visible from" the
function type's existential result capture at the binder. So the thunk type
`() => (Stream[Data] over Credit)^` is UNCONSTRUCTIBLE from any lambda that creates
a stream (worked for Cursor earlier only because Cursor extends Mutable = Unscoped,
which waives the level check). This is the level discipline working as designed —
the same rule that rejects a `Stream^` escaping its scope — NOT a compiler bug.

The legitimate fix: a named SAM trait whose METHOD returns the fresh stream — method
results are re-leveled at each call site. `zephyrine.Spring[medium]`
(`def apply(): (Stream[medium] over Credit)^`) replaced the thunk type everywhere
(telekinesis Request.body / Body.Flowing / Http.Backend / HttpClient, galilei
Handle.source, apoplexy, obligatory); `Postable.Streamer[content]` is the 1-arg
analogue (`def stream(content): (Stream[Data] over Credit)^`) for Postable.apply's
payload parameter. SAM conversion keeps every `() => Stream(...)` construction site
compiling unchanged; `request.body()` call syntax unchanged via `apply`. In non-CC
units (telekinesis.jvm/.wasi, like honeycomb.core) write bare `Spring[Data]`.

Also fixed alongside: `Postable.stream`'s result was bare (= read-only) — now `^`;
the `Showable` given hoists `val stream = request.body()` before `.lazyList`;
`Http.emptyBody(): (Stream[Data] over Credit)^`. Ascribe vals holding SAM lambdas
(`val body: Spring[Data] = () => ...`) or the val infers the raw function type
and fails at use (obligatory.GrpcChannel).

## LazyList-bridge removal: stage map (2026-07-11, in progress)

DONE (committed 72ecfb4aaa, 34aac9e368): all whole-body `.lazyList.read[...]`
reads → `memoize` (Http Showable/query, synesthesia dispatch, cordillera h2
payload, wasi payload, telekinesis/scintillate/apoplexy tests); Postable.preview
= one bounded refill + materialize (no full drain); apoplexy test Recorder takes
`Spring[Data]^`; Spring/memoize/foreachWindow added to soundness umbrella exports
(consume-extension export forwarders work — flowTo precedent; only dependent-
typed ones need hand-written forwarders).

REMAINING (2026-07-11 end of leg; items 3,4,5 of the original list DONE —
inputStream adapter committed 71aa56e032, websocket Reader + Multipart interim
committed 1157194e4b):
1. The Http wire-form cluster (the finale; single refactor): `Request.serialize`
   (Http.scala ~275/289) and the Response wire form (~674) build LazyList[Data]
   from `body().lazyList`; `Body.stream` (~485) is the LazyList accessor. The
   Content-Length-vs-chunked probe pattern-matches the LazyList (forces <=2
   cells); a kernel-native version pulls one block: stream ended -> fixed
   length, else chunked with pulled block + remainder. But serialize RETURNING
   LazyList inherently needs the seal - the honest fix changes serialize to
   return (Stream[Data] over Credit)^ (or write to an Intake), which changes
   coaxial Transmissible + scintillate/servlet/cordillera Body.stream callers,
   and removes the Body.Streaming(LazyList) arm. Possibly worth Jon input on
   the Transmissible shape.
2. Multipart.parse cursor conversion (drops the interim memoize in
   scintillate.Acceptable) - part of the Streamable tail.
3. Source2.streamableData/Text + Sink2.writableData/Text transitional givens:
   delete once modules summon native instances (the 44-file Streamable tail).
4. Delete both `lazyList` defs in turbulence_core + bridge tests
   (turbulence_test:538 + "Streamable instance is a Source through the bridge").
Then dual gates: make attest (3.9) + 3.10 clean gate.

## Jon's design decisions for the wire-form finale (2026-07-11)

Verbatim intent: the websocket Channel SHOULD be Conduit-backed, and
Transmissible.serialize SHOULD return a `Stream^`. "Coaxial's design should be
adapted to take full advantage of our new mutable streams and separation
checking." Execution order (bottom-up, compiling commits): coaxial
Transmissible/transmit layer -> Http wire form (serialize/Response/Body) ->
perihelion Channel -> scintillate/servlet/cordillera knock-ons -> delete
lazyList defs + Source2/Sink2 + bridge tests -> dual gates.

## Coaxial kernel-stream redesign executed (2026-07-11, commits c7c25a1903..4f22574f93)

Jon's decisions delivered: Transmissible.serialize returns `(Stream[Data] over
Credit)^` (one call = one message's wire form; framed transports memoize to one
unit — UDP datagram, WS frame — byte transports foreachWindow zero-copy);
Duplex.send takes a kernel stream; Http wire form kernel-native (Request
probe-one-block for Content-Length vs chunked, empty chunks RETRIED never
framed; Response framed via chunk iterators; Body.Streaming arm DELETED —
Flowing(Spring) is the only streaming arm; Body.stream mints a kernel stream);
websocket Channel is Conduit-backed (bounded => real backpressure; enqueue is
synchronized multi-producer and FLUSHES per frame — the conduit otherwise
buffers a block and interactive protocols deadlock; found via jcmd thread-dump);
Reader.messages defers cursor construction (stream-backed Cursor refills
EAGERLY at <init> — blocks on live sockets before the 101 goes out; the
documented cursor-eager-refill gotcha). Stream.apply(iterator) now takes
`Iterator[medium]^` returning `^{iterator, caps.any}` (iterator-backed streams
retain their iterator's captures). Response keeps a PURE `body: Body` field —
a Body^ field cascades ^ through copy/updateDynamic/read(this); the one
capturing constructor (Response.parse's cursor spring) is sealed with the
single-owner justification. BRIDGES DELETED: both lazyList views + Source2/
Sink2; native Source instances added for hellenism Resource + classpath Path,
Http.Response (raises HttpError on non-2xx), zeppelin Entry/Zipfile,
hallucination Raster; generic Streamable read-sites route via stream[Data] +
the native LazyList Source. Receivable/successBody still LazyList-shaped via
memoize — the remaining Streamable-tail (with Multipart cursor parsing and
Duplex.stream receive side) is follow-up work, not bridge-blocking.

## DUAL GATES GREEN (2026-07-11, @635fdc5546)

attest (3.9 row): 7905 passed / 0 failed; attestation note pushed
(refs/notes/ci-attestation @b2811a90f3). 3.10 row: clean-gate compile in
cc-review (mill clean first — zinc false-greens bit three times today), 10457
tasks green, only the benign aggregate finalMainClass non-task. Attest caught
what per-module AND batched clean sweeps missed (monotonous read-only params,
xylophone/graffiti Document reads, cacophony/gesticulate missing native Source,
embarcadero duplex fixture) — per-module clean compile loops are the only
locally trustworthy approximation, and even they missed embarcadero once.
escritoire.test is pre-existing broken on main and outside the attest suite.
PR next: title/body awaiting Jon.

## Pure errors: Hazard = Exception & caps.Pure (2026-07-11, branch pure-errors)

Jon's directive: values passed to record/raise MUST be pure, so errors can never
smuggle capabilities out of scopes through `throw` — the one channel capture
checking cannot see. P13 probes (both rows green) established that `caps.Pure`
enforcement is REAL: a Pure subclass with a capability field is rejected with
E223 ("not included in the allowed capture set {} of the self type").

Design: `fulminate.Error extends caps.Pure` (every Soundness error is pure by
inheritance), and `fulminate.Hazard = Exception & caps.Pure` names the raisable
domain — the bound on Tactic/Emit/raise/abort/lest/Attempt/raises and every
tactic class ("Fault" was taken by parasite's uncaught-task pair). JDK
exceptions must be wrapped (`Error(throwable)`) to be raised. Macro internals:
caseDefs/mapping (handler ANALYSIS on PartialFunction[Exception, _]) keep
Exception bounds; tactic-CONSTRUCTING sites use Hazard. Recovery.Escape (the
recover-value briefcase) is pure via an AnyRef rim — its payload never leaves a
scope inside the exception; record unwraps it and escapes through the
capture-checked boundary.break. throwUnsafely: ThrowTactic[Hazard, success].
Sweep fallout was small: 13 bounds outside contingency (parasite/zephyrine/
obligatory), 7 Tactic[Exception]→Tactic[Hazard] sites, one raw test exception
(zephyrine Mismatch → Error). Suites green incl. contingency 91/parasite 148.

## Sepcheck rollout (2026-07-11, branch sepcheck-rollout)

`settings.sep` added to build.mill (cc + separationChecking, module-level).
MODULE-WIDE SEP ON ZEPHYRINE IS BLOCKED BY P5: flagging the module pulls
Addressable.scala (deliberately the unchecked interior) into sepcheck. New P5
data from the attempt: ANNOTATED abstract members DO work — `def allocate(size:
Int): Storage^` and `storage: Storage^`/`Storage^{caps.any.rd}` params override
concrete Array signatures cleanly (the probe only tried bare members). What
remains blocked is the FIELD layer: honest fresh `allocate` means kernel classes
need `Storage^` fields, and abstract exclusive fields cannot be reassigned
(Conduit.publish's `current = allocate(block)`). Fix requires per-medium Storage
concretization or an upstream/fork primitive. Until then zephyrine/turbulence
keep per-file separationChecking imports; the rollout targets CONSUMER modules
(which hold capabilities but never implement storage). Also: IArray fresh-ness
under sepcheck is an opacity artifact (`caps.freeze` accepts `Mutable | Array[?]`
and cannot see through the opaque type) — upstream stdlib-annotation gap.

honeycomb.core's missing settings.cc is DELIBERATE, now documented in build.mill:
flipping it yields 12 errors, all in the macro-quote/CC unification family
(quoted type patterns `'{$renderable: Renderable}` and `'[Map[Text, ...]]`
against capture-decorated Expr types, plus Aggregable given results capturing
anonymous evidence). Needs a dedicated leg (possibly fork work on quote-pattern
capture unification); parked with a pointer.

## Sepcheck rollout leg 2 (2026-07-11, branch sepcheck-rollout-2)

Flipped to settings.sep: jacinta.core, hieroglyph.core, caesura.core,
perihelion.core, cordillera.core (which had NO capture checking at all —
another silent exclusion, now checked AND sepchecked). jacinta.time/http/schema
reverted to cc: schema hits derived-given separation failures (recursive codec
derivation) — satellite modules parked like honeycomb.

CRITICAL LESSON (caught by jacinta tests as a StackOverflow): derived-codec
shape parameters are by-name BECAUSE recursive derivation depends on deferral —
"hoist the by-name to a val" is WRONG there. The correct recipe is a sealed
lazy thunk: `val shape: () -> Morphology = unsafeAssumePure(() => ...)` passed
as `shape()` — lazy AND pure-captured. Only tests catch this class; sweeps that
stop at compilation would have shipped it.

Other recipes this leg: CharDecoder keeps its stream as pure Data and takes the
mutable view per-read (mapping to Array up front gives every element a reach
capability); GraphemeBreak pre-sizes an exclusive Array (stdlib ArrayBuilder
reads count as object-level uses — `uses caps.any.rd` clauses cascade
capability-ness and are disproportionate; caps.freeze on the trimmed copy);
DSV Parser classified ExclusiveCapability+Stateful with the update fixpoint;
class-under-construction may not be captured by its own spawned fiber
(Websocket.task binds locals/rims before async; class-level givens like
Masking must be re-provided locally); tuple bindings of two exclusive endpoints
are rejected — cast the pair whole to (AnyRef, AnyRef). ~20 IArray-opacity
seals added: FORK-FIX CANDIDATE — stdlib IArray ops (from/slice/take/drop/
++/zipWithIndex/tabulate/updated) should return pure results, eliminating this
entire seal class.

## Typeclass purity campaign, leg 1 (2026-07-12, branch typeclass-purity)

Jon's 2026-07-06 decision STANDS: Typeclass in general stays a plain tracked
class (Decodable has 61 honestly-tracked `^{tactic}` instances, Instantiable 36,
Aggregable 24, Writable 19 — flipping those to Pure would convert honest
tracking into assertions). The campaign is the SPLIT: `Typeclass.Pure`
(prepositional) = the checked-pure subset, enforced by the compiler (P14
probes, both rows: capability capture in a Pure instance = E223 at definition).

FLIPPED (zero capturing instances, purity now compiler-verified everywhere):
Transcribable → Communicable → Showable; Inspectable; Addressable; Ductile;
Regulation; Textual; Nominable; Teletypeable; Media; Digestible; Renderable;
Measurable. Total fallout: FIVE contramap signatures purified
(`self2 => Self` → `self2 -> Self`, capture-set results dropped) — nothing
else in 127 modules. Every Showable/Textual/Addressable/... given is now a
verified-pure value; a future capability-capturing instance is a compile error.

PATTERN for pure typeclasses that must hold a resolution-scoped capability
(P14 pos probe): a single `@caps.unsafe.untrackedCaptures` field — narrower and
greppable vs sealing the whole instance. NOTE (P14): a SEALED capability-class
value still cannot sit in a Pure class (the monotonous finding); the untracked
field is the pattern.

FUTURE LEGS: Postable/Transmissible (sealed constructors — need untracked-field
conversion), Loadable/Computable/near-1-capture audits, converting codec-thunk
whole-instance seals to untracked fields where traits stay tracked.

## Typeclass purity campaign, leg 2 (2026-07-12, branch typeclass-purity-2)

FLIPPED (zero capturing instances remained after the sepcheck rollout):
Encodable, Abstractable, Transmissible. Contramaps purified as in leg 1.
Fallout beyond contramaps, all mechanical:
- `CharEncoder extends Encodable` → CharEncoder is now a PURE TYPE. The
  zephyrine `Ductile.charEncoder` stage signature drops its `^` (`consume
  stage: CharEncoder` — a pure stage carries nothing to consume; the duct
  builds its own jnc encoder from the named encoding). Overriding
  `duct(consume stage: Self^)` with a pure `Self` collapses `Self^` fine.
- `nomenclature.Moniker.encodable` was the one remaining honestly-tracked
  `^{tactic}` Encodable given → converted to the untracked-field pattern.
- `Json.Encodable.apply` returned `(value is Json.Encodable)^{lambda}` —
  illegal on a Pure trait. Converted to sealing exactly the payload lambda
  (`val lambda1: value -> Json = unsafeAssumePure(lambda)`) once in the
  factory, for every codec built through it.

POSTABLE (untracked-field conversion done): the two whole-value seals in
`telekinesis.Postable` are gone. `Postable.Streamer` is now
`caps.SharedCapability` — a value constructed from capabilities is a
capability (Jon, 2026-07-06) — which is what lets a bare-typed
`@untrackedCaptures` field hold it under sepcheck. Two field-typing findings
under SEP modules (telekinesis.core):
- `@untrackedCaptures` field typed `T^{outerParam}` still fails CC ("cannot
  flow into {}"): naming the capability in the field TYPE re-introduces the
  dependency. The field must be typed BARE.
- A bare field of a NON-capability type cannot take a `^`-typed value (root
  `any` cannot flow), and typing the field `T^` trips the sep hiding rule
  ("hides non-local parameter"). So the untracked-field pattern only types
  under sepcheck when the payload is a CAPABILITY CLASS (bare type carries
  the implicit capture). Function-typed payloads need a payload seal (or an
  AnyRef rim) instead.

AUDITED, STAY TRACKED (flipping would convert honest tracking to assertion):
Servable (`^{mediaType, lambda}` constructor), Sendable (`^{monitor}` given),
Openable (`FileOpenable^` capturing six filesystem givens), Computable (7),
Receivable (6), Serviceable (4), and the 1-capture tail (Loggable, Printable,
Randomizable, ... — each capture is genuine).

SEAL NARROWING: assessed — the remaining codec-thunk seals on tracked traits
(jacinta/ypsiloid/breviloquence/locomotion `optional`/`list*` givens) are
lambda-SAM seals: the assertion already lands on exactly the closure, so
there is no narrower untracked-field form for them. Making those givens
honestly tracked (`^{tactic, caps.any}` results) is the remaining design
question, deferred (resolution ripple; needs its own probe).

## Sepcheck rollout leg 3: jacinta satellites (2026-07-12, branch jacinta-satellites-sepcheck)

jacinta.time and jacinta.http flipped to `settings.sep` with NO source changes —
the derived-given separation failures that parked them have evaporated (the
typeclass-purity flips and Json.Encodable payload-seal conversion removed the
tracked instances they tripped on).

jacinta.schema needed one file (JsonSchema.scala):
- Two `IArray(...)` seals (the opacity artifact) in the `$ref` encoder.
- THE REAL FINDING — collection-codec aliasing at use sites: `field[List[Text]]`/
  `field[Map[Text, JsonSchema]]` applications of the `array`/`map` givens fail
  separation: the capture-polymorphic `Tactic^` formal hides the passed tactic,
  and the SYNTHESIZED by-name element-codec thunk *re-evaluates* tactic-applying
  given expansions inside the thunk (even `unsafeAssumePure`-sealed ones — the
  seal launders the capture set, not the hidden set), overlapping the same
  tactic. TWO sub-findings:
  * A local `given x: T = tacticTakingExpr` ALIAS also re-evaluates its RHS
    inside the thunk (def semantics) — the thunk captures the tactic even when
    the alias is annotated pure. Bind a plain `val` instead.
  * References to pure local VALS carry no hidden set, so the recipe is: bind
    every element codec (including the recursive self-codec) as a sealed-pure
    local val and pass it EXPLICITLY (`field[...](...)(using theVal)`), which
    both bypasses resolution and empties the thunk's captures.
- The decode body moved from the given's lambda to a named private
  `decodeSchema` so the self-codec can be rebuilt explicitly for recursion.
- `field[List[Json]](t"enum")` never failed — its element codec is the pure
  identity — which is what isolated the diagnosis.

Laundering the tactic (`given Tactic = unsafeAssumePure(tactic)`) does NOT fix
the aliasing: the local is still a capability value passed through two channels.

## Coaxial receive side + cordillera sepcheck (2026-07-12, branch coaxial-receive)

Branch merges Jon's `coaxial-react-exchange` rename (react/exchange), then converts
the RECEIVE side to kernel pull endpoints:
- `Duplex.stream: LazyList[Data]` DELETED; `source(using Buffering): (Stream[Data]
  over Credit)^` is the sole read endpoint (`^` LOAD-BEARING: a bare stateful result
  reads as `.rd` at sep use sites — silently poisons downstream).
- `Serviceable.receive` returns `(Stream[Data] over Credit)^{this, caps.any}` —
  INSTANCE-RELATIVE, not fresh: overriding a `^` (fresh) trait result with
  `^{tactic, caps.any}` is an override error; `{this, caps.any}` admits
  instance-retained capabilities in both trait and impls.
- `react`/`exchange`: while-loops over refill windows; ONE WINDOW = ONE MESSAGE
  (chunk-boundary framing preserved: pair() memoizes each send to one window;
  perihelion's Duplexable receive wraps reassembled messages one-per-window).
- Websocket handshake (`readHandshake`) reads the endpoint directly, consuming
  EXACTLY through CRLFCRLF — trailing bytes stay in the window; no leftover-prepend.
- `Http.Response.parse` gains an endpoint overload; body refactored to
  `parseCursor(consume cursor)`. Overload pairs (transmit×2, parse×2) can turn
  formerly-inferred call sites AMBIGUOUS — disambiguate with a typed binding.
- cordillera.core: NEVER ACTUALLY CC'd (leg-2 note overstated; even #1498 left it
  bare) — now sep module-wide. New recipes:
  * `scm.ArrayBuilder` mutation under sep demands `uses any.rd` at ANY enclosing
    scope (object-level too) → `cordillera.ByteBuf`: a private exclusive+stateful
    growable buffer (untracked storage + exclusive-cast write view).
  * A daemon body must be a PURE context function: bind fields to locals and `this`
    to an AnyRef rim before `daemon:`; a method called as
    `ref.asInstanceOf[C].method(...)` still charges `C.this` when the method is
    CLASS-private — relocate it to the COMPANION taking the instance as a plain
    parameter (companion sees privates; no this-charge).
  * `consume` params are METHOD-only: a consuming class constructor = private ctor
    (AnyRef carrier) + companion `apply(consume ...)` factory (FrameReader).
- GrpcChannel/Containerd become honestly tracked (`^{monitor, caps.any}` results,
  `GrpcChannel^`/`Http2Connection^` ctor params): a client retaining a connection
  retaining a Monitor is a capability.
- Tests: h2c fake servers skip the preface by consuming exactly 24 bytes off the
  endpoint; FrameReader then owns it. Suites green: coaxial, cordillera,
  obligatory, perihelion, scintillate.

## Honeycomb capture checking (2026-07-12, branch honeycomb-cc)

honeycomb.core — the last cc-excluded module — is now capture-checked. The "12
macro-quote errors" that parked it decomposed into only SIX quote-family errors
plus ordinary conversion work:

Quote-family fixes (no compiler change needed):
- `case Some('{$renderable: Renderable}) => '{$renderable.render($expr)}` — the
  BRANCH JOIN decorates the summoned evidence's skolem with capture variables
  (`Expr[Html{Topic = ?1.Form^'s}^'s]^'s`) which then fails to unify. FIX: widen
  each branch eagerly (`('{...}: Expr[Any])`) so the join never sees the skolem —
  the macro only needs `Expr[Any]`. (4 sites.)
- `Type.of[value] match { case '[Map[Text, Optional[Text]]] => ... }` — a
  BINDINGLESS type-quote pattern fails against the capture-decorated scrutinee
  (`Expr[value^{}]^{}` mismatch). FIX: reflection-level
  `TypeRepr.of[value] <:< TypeRepr.of[...]`. (2 sites.) A type pattern WITH
  bindings would still be blocked — none needed here.

Ordinary-CC recipes applied:
- Tracked given results named their evidence (`^{tactic, caps.any}`) for the
  Aggregable/Loadable/Streamable instances; `accept` override params need
  explicit `^` (bare stateful param reads `.rd`).
- HtmlParser holds its cursor via the perihelion-Reader AnyRef-carrier +
  inline-accessor pattern; the macro callback var is `@untrackedCaptures` with
  sealed assignment. NOTE: an inline accessor is NOT a valid prefix for
  path-dependent types (`cursor.addressable.Target`) — bind a stable local.
- IArray-opacity seals in `Attributes.empty/apply/from` — sealing at the OPAQUE
  CONSTRUCTOR removes the artifact for every consumer, including `Tag`'s extends
  clause (a fresh ctor argument decorates the subclass's SELF TYPE, breaking
  "pure base class" conformance). An abstract class extending a pure class ALSO
  needs explicit `caps.Pure` — its default self type is `{any}`.
- Two `@tailrec` loops over inline `let`/`lay` combinators: CC's beta-reduction
  leaves the recursive call non-tail → while-loops.
- The `nil` inline extension on the opaque fails to dealias through a
  capture-decorated pattern proxy — dropped a redundant emptiness guard.

321 tests pass. Sepcheck for honeycomb.core NOT attempted (separate leg).

## Honeycomb separation checking (2026-07-12, branch honeycomb-sep)

honeycomb.core flipped to `settings.sep` the day its CC landed. HtmlParser takes
the caesura treatment: `extends caps.ExclusiveCapability, caps.Stateful`, a
CONSUMED cursor (`consume cursor1: Cursor[Text, ?]^` — consume DOES parse on a
class constructor in a capability class), update-classified methods (fixpoint via
/tmp/classify3.py), exclusive factories (`HtmlParser^`).

★ NEW CHECKER ARTIFACT (upstream-report candidate): a FIELD ASSIGNMENT expanded
from an INLINE method falsely trips the provenance rule — "the value assigned to
val X refers to parameter x$0" — where x$0 is the lifted expansion binding, NOT
any real parameter. Immune to seals/casts/consume at the call; reproducible
minimally (inline def assigning an Array-typed var in a Stateful class). FIX:
de-inline the assigning method. Cost here: none (syncFrom is slow-path).

★ PERF GUARD: the first working fix replaced HtmlParser's register-resident
buffer-snapshot field with an inline accessor — benchmarks showed a CONSISTENT
3–8% parse regression (worst on the heaviest example). Restoring the cached
field via the de-inlined syncFrom recovered it to noise. LESSON: benchmark
sep conversions that touch documented hot-path invariants; the bench module
exists for this.

Other recipes:
- Method-local growable arrays under local defs: bare-typed locals (an
  exclusive-typed binding is hidden from capturing local defs by the statement
  rule) + `writable(x)(i) = v` / `x = confined(grown)` inline cast views.
- Ownership transfer where a trait signature cannot say `consume`
  (Aggregable.accept): neutral-carrier hop inside the factory, documented.
- Pure-typed callback field (`(Ordinal, Hole) -> Unit`) collapses a large
  Optionality-mismatch error family; install sites seal.
- `let`-style extensions returning iterators over shared storage: seal the
  iterator (reads immutable storage through a read-only view).
- RUNTIME LESSON (tests caught it): `.asInstanceOf[List[...]]` on a fresh
  IArray-backed flatMap result CRASHES at macro expansion — cast to the true
  erased shape (`IArray[Expr[Node]]`) and `.to(List)` after.

## Scala.js pipeline: pure-typeclass SAM launders (2026-07-12, branch pure-typeclass-js-launder)

`soundness.js` compiles fully for the first time since the Typeclass.Pure flips.
Root cause (per issue #1520): under `-scalajs`, ExpandSAMs runs BEFORE capture
checking and SJSPlatform.isSam rejects arbitrary traits, so SAM givens become
anonymous classes whose PURE self-types (Typeclass.Pure) may not capture what the
JVM pipeline's closures may. Three recurring shapes, all laundered:

1. BY-NAME element codecs in collection givens → bind a PURE THUNK before the SAM
   body: `val enc: () -> (element is Encodable in X) = unsafeAssumePure(() => encodable)`
   then `enc().…` inside. Keeps laziness (recursive derivation!); the anon class
   captures a pure value. Applied: spectacular.Inspectable (10 givens), locomotion
   (2), breviloquence (3), ypsiloid (1). [Pattern verified by the handover session.]
2. `Filter[X] is Optical` givens → `val predicate: X -> Boolean =
   unsafeAssumePure(filter.predicate)` before the Optic. Applied: jacinta,
   breviloquence, ypsiloid (mirrors caesura's rowFilter and panopticon).
3. DERIVED Inspectable instances whose anon-class `text` param acquires a fresh
   capture var → hand-written explicit given (chiaroscuro.Decomposition, mirrors
   yossarian.Chroma).

Also cherry-picked the (previously unpushed) caesura+yossarian launder commit.
The clean long-term fix is compiler #1520 (run ExpandSAMs after CC), which
deletes ALL of this; soundness.js is still not CI-gated, so main can regress
silently until then.

## IArray-purity fork fix (2026-07-12, branch iarray-purity + fork feature/3.9/iarraypure)

The opaque-Array artifact is fixed AT THE ROOT: the fork's capture checker now
treats `IArray` as pure. `derivesFromCapTrait` stops at the IArray head (new
`defn.IArrayAlias`) instead of dealiasing to (Mutable-classified) `Array` —
IArray's interface exposes no mutation, so a fresh IArray is immutable from
birth; construction is semantically `caps.freeze`. The pre-existing unsafe
aliasing holes (`unsafeFromArray`, covariance) are unchanged in trust level.

- Fork commits: feature/3.9/iarraypure (48f6581dae: Definitions + CaptureOps +
  pos test), merged into the 3.9 composite (af765df0f6, artifacts 24407a2f49);
  cherry-picked onto all-main (3.10 row) and rebuilt.
- Fork captures suite: ZERO new failures (4 pre-existing release-tag failures
  confirmed by true baseline — mut-iterator4-global, outerRefsUses-global,
  filevar-expanded-global, fill-cbn; iarray-pure passes only with the fix).
- Soundness: all ~33 opacity seals DELETED (27 comment-marked + 6 unmarked,
  incl. caesura.Spannable's -scalajs launder and honeycomb Tag's extends-clause
  seal). JVM sweep, JS pipeline both green from clean.
- LESSON: mill does not detect toolchain changes (same version string) — full
  `mill clean` before trusting anything after a fork rebuild.
- Upstream-report candidate #3: propose IArray purity upstream alongside the
  quote-pattern and inline-assignment-provenance reports.

## Kernel module-wide separation checking — P5 resolved (2026-07-12, branch kernel-module-sep)

zephyrine.core and turbulence.core flipped from per-file sep imports to
`settings.sep` MODULE-WIDE. THE P5 WALL IS BROKEN SOURCE-SIDE — no compiler
primitive needed. What changed since the wall was formulated: the recipes from
later legs compose to cover it.

- `Addressable`'s storage protocol is now HONESTLY typed and compiler-checked:
  `allocate(size): Storage^`, writers take `Storage^`
  (storageUpdate/copyChunk-dest/transfer-dest), readers take
  `Storage^{caps.any.rd}`; `backing` returns a read-only view.
- The abstract-exclusive-field reassignment (`current = allocate(block)` in
  Conduit et al.) takes the untracked-field + cast-erased-assignment +
  exclusive-cast-write-view treatment (ByteBuf recipe, generalized to the
  ABSTRACT `Storage` — casts on abstract types mint/erase fine). Eight kernel
  sites + Confluence + Sink + two test helpers (cc modules see `allocate`'s
  fresh `^` and need the same cast-erase).
- turbulence tail: pre-read-before-raise/abort (7 sites), buffer0/window0
  AnyRef rims, Confluence loop de-recursion, Pulsar untracked flag.
- ★ NEW FINDING (extends the cordillera companion-relocation finding): inside a
  fiber closure, even a CAST to a generic class type re-charges `this` through
  the class type parameters' prefix (`Multiplexer[key, element]` =
  `Multiplexer.this.key`…). FIX: build the entire body as a lambda BEFORE the
  spawn and cross it as an `AnyRef` thunk (`AnyRef => Unit` taking the Worker
  as `AnyRef` too — capability-typed function types re-hide).
- ★ WRONG TURN, documented: re-typing `Source.stream`/`Sink.intake` results as
  instance-relative `^{this, caps.any}` fixed the module-sep given errors but
  BROKE every downstream SAM given under `-scalajs` (the anon class's inherited
  instance-relative member produces an illegal capture bound — #1520 family) —
  a viral trait change requiring explicit instances everywhere. REVERTED to
  fresh `^` members; the module-sep errors were instead fixed locally: the four
  evidence-carrying Source/Sink givens launder their `Emit`/`Tactic` through
  NEUTRAL `() -> AnyRef` thunks (a capability-typed thunk result still trips
  the sep hiding rule — must be AnyRef under sep, unlike the cc-only JS
  launders of #1528).
- Per-file `import language.experimental.separationChecking` lines deleted
  (14 files); the module flag covers them.

## Honest codec capabilities, phase 1: jacinta decode side (2026-07-12, branch honest-codec-capabilities)

RULING (Jon, 2026-07-12): every given that includes a tactic must honestly be a
capability — supersedes the 2026-07-06 design-pure position for tactic-retaining
instances. This phase converts jacinta's decode side and MAPS THE BLOCKAGES.

CONVERTED HONEST (compiler-verified `^{tactic, caps.any}`):
- All ten primitive Json.Decodable givens (bytes/boolean/double/float/long/int/
  ordinal/text/string/unit) — seals deleted.
- The `as` chain: capability-polymorphic evidence param, de-sugared from
  `raises`/`tracks` (ctx result may not hide capability evidence).
- `decodableAtFocus` adapter: `(inner)^` param, `^{inner, caps.any}` result.
- JsonSchema `field` helper param; various re-binds.
- The QUOTE WALL DID NOT BITE: superlunary + sedentary compile against honest
  primitives (wisteria's capture handling absorbs derivation).

BLOCKED BY THE CHECKER (sealed with truthful comments; upstream candidate #5):
- BY-NAME-RECURSIVE givens under SEP (`optional`/`array`/`map`): a by-name param
  cannot be NAMED in a capture set, so an honest result must illegally hide it
  ("needs consume"), and the synthesized shape thunk aliases the tactic argument.
  Their by-name PARAMS are `^` (accept honest evidence); results stay sealed.
- STATEMENT-RULE LOCALS: a `^{tactic, caps.any}` local hides the tactic from all
  later statements — locals inside already-sealed deciders stay sealed-pure.
- DERIVATION-BOUNDARY SUMMONS (caduceus.resend site): wisteria field summons in
  some contexts expect PURE evidence; one site-local seal, needs a wisteria-level
  look (why jacinta's own test derivations pass but caduceus's fails is unmapped).

REMAINING for later phases: ypsiloid/breviloquence/locomotion/stratiform (cc-only
— the sep hiding rules don't apply, so their by-name givens may convert fully);
distillate's own tactic-taking primitives; DecodableDerivation.conjunction; the
Pure-Encodable collision (question pending with Jon); gates + PR.

## Honest codec capabilities, phase 2: cc-only siblings (2026-07-12)

- ypsiloid + breviloquence decode sides FULLY honest — including the by-name
  recursive givens (optional/iterable/collection/map): the sep hiding rules that
  block jacinta.core do NOT apply under cc-only, confirming blockage #1 is
  sep-specific.
- ★ THE DERIVATION BOUNDARY MAPPED (blockage #3 root cause): wisteria's
  `fieldInstance` searches implicits against a BARE `typeclass[elem]`, so honest
  capability-typed primitives fail resolution inside every wisteria-derived
  product. jacinta and ypsiloid ESCAPE it because their own derivations thread
  tactics explicitly; locomotion (plain wisteria) does not — its conversion
  produced unbounded site-seals in tests and is REVERTED to sealed with a
  truthful comment. THE KEY NEXT UNIT: make wisteria's field search
  capability-polymorphic (search `typeclass[elem]^` — likely an
  AnnotatedType(retains) at the reflection level), then re-land locomotion and
  delete the caduceus site seal.

## Honest codec capabilities, phase 3: the derivation boundary opens (2026-07-12)

wisteria's `fieldInstance` now crosses honest capability-typed codecs through a
SINGLE erasing cast at the engine: resolution readily FINDS `^{tactic, …}`-typed
instances against bare expected types — only result conformance failed — so no
capability-decorated retry is needed; the found tree is wrapped
`asInstanceOf[typeclass[elem]]` unconditionally (identity for pure instances).
The engine narrows once, documented, instead of N per-site seals. The caduceus
site seal is DELETED (compiles clean); wisteria tests pass.

REMAINING: a SECOND summon path (`summonInline`-based, hit by locomotion's
`read[Numbers in Protobuf]` — synthesized tree applied directly at the call
site) is still bare — locomotion stays sealed (comment updated) until it is
patched the same way. Then: distillate primitives, jacinta conjunction,
stratiform, the Pure-Encodable question (open with Jon), gates + PR.

## Honest codec capabilities, phase 4: Encodable is tracked (2026-07-13)

RULING (Jon, 2026-07-13): a tactic-requiring `Encodable` is a tracked capability
— strict reading. `anticipation.Encodable` REVERTS from `Typeclass.Pure` to plain
`Typeclass` (partially undoing #1517; Abstractable/Transmissible stay Pure — their
instances capture nothing), with the tracked contramap restored. Repo fallout:
ONE line (zephyrine's charEncoder duct stage back to `consume stage: CharEncoder^`).

`Json.Encodable.apply` is honest: result `^{shape0, lambda}`. KEY DESIGN MOVE: the
shape parameter became an EXPLICIT `() => Morphology` thunk — nameable in the
capture set, unlike a by-name — so pure call sites yield pure instances, capability
call sites yield tracked ones, and deferral (recursive derivation) is the caller's
one-liner (`Json.Encodable(() => shape)`). ~25 call sites thunked mechanically
across jacinta/synesthesia/exegesis/tests. The payload and shape-thunk seals are
DELETED.

REMAINING (phase 5): Moniker/Postable untracked fields → honest results;
stratiform Tel factories (same explicit-thunk move); encode-side by-name givens
(jacinta sep-blocked, cc siblings convertible); #1528 JS launders on the
Encodable family may be removable now the anon-class self-types aren't pure;
the second wisteria summonInline path; distillate primitives; then gates + PR.

## Honest codec capabilities, phase 5: Moniker/Postable/Tel (2026-07-13)

Three more untracked/laundered sites converted to honest capability results:

- **nomenclature.Moniker.encodable**: the untracked-field pattern (a
  `@caps.unsafe.untrackedCaptures` vocabulary/tactic field) becomes an honest
  `^{tactic, caps.any}` given result.
- **telekinesis.Postable**: BOTH untracked fields deleted. `Postable.apply`
  returns `^{stream0}` — exactly what the instance retains — so the pure
  primitive givens (text/unit/data/query...) stay bare and `dataStream`
  (tactic-taking) is honestly `^{tactic, caps.any}`. Two enabling moves:
  (1) `Streamer` is no longer a `SharedCapability` class (a leg-2 artifact for
  the untracked-field pattern): as a capability class every SAM conversion
  minted a fresh `any`, making even pure lambdas produce tracked Postables.
  Plain trait = tracked by what it captures. (2) `submit`/`fetch` accept
  `(payload is Postable)^` evidence, SEALED AT THE STAGING BOUNDARY inside the
  `internal.submit` macro (`given postable0 = unsafeAssumePure($postable)`)
  because quoted types must stay pure (established rule). The capability is
  fully applied within the generated request expression. `applyDynamic`'s
  context bound became an explicit using param to widen it.
- **stratiform Tel.Encodable/Tel.Decodable**: same explicit-thunk move as
  jacinta — `shape0: () => Morphology` nameable in the result
  (`^{shape0, lambda}` / `^{shape0, decoder}`); shape-thunk launders DELETED;
  ~62 call sites thunked mechanically (incl. nested `Morphology.Opt(...)` args).

Gate: full JVM sweep clean, soundness.js green, stratiform 1066/1066,
jacinta/telekinesis/nomenclature tests pass (telekinesis's 5 Query failures
pre-exist on origin/main — issue #1500 territory, unrelated).

REMAINING: second wisteria summonInline path (then locomotion re-lands);
distillate primitives; jacinta conjunction; #1528 JS launder removability;
then gates + PR.

## Honest codec capabilities, phase 6: locomotion re-lands (2026-07-13)

The "second summonInline path" turned out NOT to be a wisteria engine path at
all: with phase 3's erasing cast in place, locomotion.core compiled honest
first try. The remaining failure (test module, `read[Numbers in Protobuf]`)
was the compiler synthesizing by-name ARGUMENT thunks `() => intDecodable(...)`
against the collection givens' bare `=> element is Decodable in Protobuf`
parameters — fixed by the established move: by-name codec params become
`=> (X is Decodable in Protobuf)^`. All 11 tactic-taking primitives, the
collection/optional/packed/map givens and both encode/decode sides are now
honest (`^{tactic, caps.any}` where a tactic is retained, `^` where only the
by-name codec is, `^{param,…}` for strict params); ALL codec-thunk launders in
the module are deleted except the two derivation `conjunction`/`disjunction`
seals, whose bare result type is fixed by wisteria's `Derivable` signature
(same state as jacinta's derivation — the one remaining boundary). 38/38
tests; full sweep and soundness.js green.

## Honest codec capabilities, phase 7: distillate primitives + encode sides (2026-07-13)

The deepest layer went honest with astonishingly small fallout: distillate's
tactic-taking `Decodable in Text` primitives (int/byte/short/long/double/
float/fqcn/uuid/enumeration) are `^{tactic, caps.any}` and ALL their launders
are deleted. Repo-wide fallout was ONE given: ambience's `Variable["columns",
Int]` summoned bare evidence (fix: `^` param, honest `^{decodable}` result).
Everything else already flowed: `decode` takes `^` evidence, derivations cross
wisteria's single cast.

Encode sides of the cc-only Yaml/Cbor modules converted too: breviloquence's
list/set/series Encodable givens and ypsiloid's option/iterable/map Encodable
givens are honest (`^` results; strict params named in `^{...}`), deleting the
#1528 -scalajs pure-thunk launders AND the IArray seal they carried — possible
now that `anticipation.Encodable` is no longer `Typeclass.Pure` (phase 4), so
the SAM anon-class self-types may capture.

Gate: full sweep clean, soundness.js green; distillate 5/5, jacinta 298/298,
breviloquence 67/67, ypsiloid 623 passed (14 aspire-failures pre-existing).

REMAINING: jacinta's sep-blocked encode-side by-name givens (truthful comments
in place); the Derivable-signature-bare conjunction/disjunction seals (jacinta,
locomotion — one remaining boundary); then dual gates + PR.

## Honest codec capabilities, phase 8: caesura bridge evidence (2026-07-13)

Attest (which compiles every test module — per-module sweeps do not) caught
the one remaining consumer of bare `Decodable in Text` evidence: caesura.
`Dsv2.decoder` and `Spannable.decoder` context bounds, and `Dsv.selectDynamic`/
`Dsv.apply`, widened to `(value is Decodable in Text)^` (decoder result
honestly `^{decodable}`). caesura.test compiles; a full `mill __.test.compile`
shows only the pre-existing-broken escritoire.test (outside the attest suite).

Operational note: the cc-review 3.10 gate needs `mill clean` after any fork
rebuild AND for env toggles to take effect — `SOUNDNESS_SCALA_VERSION` was
silently stale (cached tasks) through daemon shutdowns, --no-daemon and
build.mill touches; only clean reset it. The 3.10 toolchain moved to
worktrees/scala/all-main/release/trunk/3.10 (Jon's release-layout work; the
sibling dist/ carries the new 3.10.0-dev-p1 versioning).

## Honest codec capabilities: distillate primitives DEFERRED (2026-07-13)

Rebased the 8-phase campaign onto origin/main (#1534, encode/decode→in/as).
Then `make attest` surfaced a genuine compiler blocker: phase 7's honest
`Int is Decodable in Text` (`^{tactic, caps.any}`) leaks `caps.any` into a
capture inference variable (`Illegal capture reference: (?1 : Any)`) at ANY
`summon[Product is Decodable in Query].decoded(...)` — legerdemain's inline
`Decodable in Query` given reduces a product derivation whose field decoder
reaches the honest leaf via `contingency.provide`, and the leak surfaces at the
use-site inference (NOT the given body — sealing the Text branch, the Product
branch, both, or adding explicit concrete primitive givens all fail; none relax
honesty). This breaks legitimate Query product-decoding, not just the broken
#1500 `query.second` test.

DECISION (Jon, 2026-07-13): option B — defer ONLY distillate's primitive
honesty. `distillate.Decodable.scala` restored to its laundered form (the
`unsafeAssumePure` seals on int/byte/short/long/double/float/fqcn/uuid/
enumeration), pending a compiler fix for the honest-leaf / inline-summonFrom-
derivation / use-site-inference leak. Every OTHER phase stands: jacinta,
ypsiloid, breviloquence, locomotion (own primitives), Moniker, Postable,
stratiform Tel, Yaml/Cbor encode sides, and the caesura/ambience `^`-widenings
(which harmlessly accept bare evidence too). The compiler fix + re-honest of
distillate primitives is tracked as follow-up.

## Honest codec capabilities: distillate re-landed via `dictcaps` compiler fix (2026-07-13)

The `dictcaps` compiler fix (recursive-implicit dictionary instances get an
inferred capture set — proscala feature/{3.8,3.9,3.10}/dictcaps, release PRs
proscala#1/#2/#3) resolves the `$_lazy_implicit^{any}` leak that forced the
distillate deferral. Distillate's primitive `Decodable in Text` givens are
HONEST again (undoing d775285a07). With the fixed toolchain: embarcadero.test
and all jacinta/distillate product decodes compile.

The SEPARATE `?1` capture-inference-variable leak in legerdemain's Query product
decoder is NOT covered by dictcaps and resisted a jacinta-style restructure (it
persisted and crashed rechecking). The two telekinesis Query-decode tests that
hit it (`Dereference a query` — also broken #1500 — and `Decode a query`) are
disabled with a comment, to revisit. See [[reference_dictcaps_compiler_fix]].

## Capture-honesty Phase 2: effect channels + Cli are capabilities (2026-07-15, branch capture-honesty)

`capricious.Random`, `urticose.Internet`/`Online` → `caps.Unscoped`; `polaris.Buffer` →
`caps.ExclusiveCapability`; `exoskeleton.Cli` → `caps.ExclusiveCapability`. The scope methods
(`stochastic`, `internet`, `require`/`appropriate`, `buffer`, `Executive.process`) keep their
`Ctx ?=> result` shape — with the context types now capability classes, the bare name is
auto-tracked (the `supervise` form). Gates: JVM 10301/10301, JS 8006/8006; suites green
(telekinesis's 4 per-module Query failures reproduce exactly at the attested base — the known
umbrella/per-module implicit-scope artifact).

Recipes this leg (all compiler-forced, reusable):
- Classifier lattice: `Unscoped extends ExclusiveCapability` — it cannot combine with
  `SharedCapability`. Ambient-storable tracked types therefore go on the exclusive line.
- A capability-typed FIELD forces its owner to extend Capability: `Random.global` now stores
  the untracked JDK generator and mints a fresh `Random` wrapper per call; urticose's
  `internetAccess.online` given became `inline given` (a fresh `Online` per summon site, no
  static field); `Internet.require`/`appropriate` mint `Online()` per block instead of
  referencing the singleton (a capability object referenced from a class body charges the
  class's capture set).
- polaris `Unpackable.iarray`: the curried continuation no longer captures the caller's
  `Buffer` — it records the (pure) backing `Data` + start offset and mints its own buffer per
  invocation. This keeps the trait signature pure for every other instance; the earlier
  attempts (trait-level `Wrap[Self]^{buffer}`, transparent-inline unpackFrom with fresh `^`)
  failed because hypotenuse's opaques (`U16 = Short` etc.) have no pure bounds, so nothing
  downstream is statically pure and fresh `^` never collapses. FUTURE OPTION: pure upper
  bounds on hypotenuse opaques (the zephyrine Credit<:Long precedent) would unlock
  static-purity-based collapse tree-wide; needs Jon (exposes `U16 <: Short` subtyping).
- exoskeleton `Executive.process` block param narrowed `Interface ?=> Return` → `Cli ?=>
  Return`: adapting a `Cli ?=>` context function to an abstract-`Interface ?=>` one trips
  capture-root unification ("any² cannot flow into {any}"), and every entry point routes a
  `Cli ?=>` block anyway.
- telekinesis staged fetch/submit: the `given online0: Online = $online` bindings inside
  quotes DELETED — nothing in the generated code summons `Online` (it gates the extension
  method's summonability), and a capability-typed local given inside a quote violates the
  quote wall and (under sep) the statement rule.
- Givens gated on `Online` evidence become honest capabilities: coaxial
  `Connectable.tcpEndpoint` + `SecureEndpoint.connectable` (named params, `^{online,
  caps.any}` results, named-class/new-instance form), perihelion `wsClient` and jacinta
  `fetchingRegistry` (added `online` to their existing capture sets).

## Capture-honesty Phase 3a: profanity/tarantula/surveillance capture-checked (2026-07-15)

`settings.cc` flipped on profanity.core, tarantula.core, surveillance.core (branch
capture-honesty). The Terminal/Server capability classifications planned for Phase 4a/4b were
pulled forward — the modules do not compile under CC without them. Gates: JVM 10301/10301,
JS 8006/8006; suites profanity 51/0, surveillance 4/0, ultimatum 66/0, exoskeleton 67/0
(tarantula has no runnable suite).

profanity recipes:
- `Terminal extends Interactivity[TerminalEvent], caps.ExclusiveCapability` (holds Monitor/
  Probate, spawns the pump daemon, torn down by `interactive`'s finally). Field typings:
  `keyboard: Keyboard.Standard^{monitor}` (Probate is a plain trait — NOT nameable in capture
  sets); mutable size/brightness state hoisted to a plain `Terminal.Metrics` holder so `cap`
  (Termcap) and the `stdio` given stay PURE (`Stdio.termcap` requires a pure member) and the
  pump daemon body needs no `this` rim at all. Public `var` API preserved via def accessors.
- Pump daemon: block-local bindings + `AnyRef` cast-rim for the capability-typed keyboard
  (cordillera recipe); the stdin LazyList crosses as a plain value (LazyList is not
  capture-tracked). `dark` relocated to the companion (a class-private helper call charges
  `this` in a pure closure). Signal-trap handler bound over `locally:` block locals.
- Keyboard `As[Int]` extractor in a nested pattern: evidence summons against a skolem-typed
  scrutinee fail under CC → explicit `safely(x.as[Int])` decoding. Enum-case unapply of
  union-typed fields (`case Shift(inner)`) fails against the capture-decorated scrutinee →
  typed patterns + field access; GADT-narrowed Char-literal unions widened to a clean
  `Keypress | Char` binding first.
- `Interaction` givens (`selectMenu`/`lineEditor`) take `(surface: Canvas^)` and return
  `^{surface}`-annotated instances in `new`-instance form (the colon-body given's synthesized
  class does not admit the result annotation).
- `TerminalCanvas(terminal)`/`InlineRoot(terminal)` return `^{terminal}` (live size thunks);
  ultimatum `Form(root: Canvas^)`, `paint(root: Canvas^)`, `FlowExtent(parent: Canvas^)`,
  `Pane.Leaf(content: Extent^ -> Unit)`, `panel(content: (Extent^) ?-> Unit)`.
- turbulence `Out`/`Err` print/write/println now take `(using Stdio^)` — honest acceptance of
  capturing stdio evidence (an `Extent` is an `Stdio` and now captures its canvas).

tarantula recipes:
- SUPERSEDED (2026-08, the `Sessional` rewrite). The `uses Navigator.this` clause is gone with
  `Navigator`, so the fork feature now has NO use anywhere in the repository — worth knowing
  before anyone assumes it is exercised. The `launch` recipe (value param last, to keep a fresh
  result visible outside a trailing using clause) went with it. What follows replaces the rest.
- The RESOLUTION of the reverted capability-classing: the session IS capability-classed, and the
  elements are NOT. `WebDriver.Session` is TOP-LEVEL, so it has no outer reference and needs no
  `uses` clause, and it extends `caps.ExclusiveCapability`; `WebDriver.Element` stays a pure case class,
  because elements are built inside `map` lambdas where a fresh capability per construction
  cannot be collected into a `List` ("any² not visible from any"). Nothing is lost: every
  operation on an element takes the session as a `using` param, so it is inert without it.
- NOT `caps.Stateful`, and no `update def`: `update` only buys a guarantee when a method returns
  a value BORROWING the receiver (`HttpSession#fetch`, `ScalacSession#compile`). Every WebDriver
  command is a complete round trip yielding pure data, so `update` would serialize nothing while
  breaking `session.elements(sel).each(_.click())`. Revisit only if a genuinely borrowing
  sub-handle (a live Window/Frame) is added.
- The fresh `Job` is a LOCAL of `Sessional#session` — forked there, aborted in the `finally`
  there — and never a field of the handle, so no freshly-minted capability crosses a constructor
  boundary. (guillotine `Job` is now `caps.ExclusiveCapability`, so the D3/8b gate is cleared;
  the design simply does not need to track it.)
- ★★ `Json#as` UNDER SEPARATION CHECKING. `as` takes the `Tactic[JsonError]` both directly and
  inside the capture set of the decodable it summons, so a CAPABILITY tactic — which is what
  `raises` and `Tactic#contramap` produce — reads as two overlapping uses (the Foci/tracks
  cluster). This is why the module previously imported `strategies.throwUnsafely`, whose tactic
  is PURE and so never overlaps. The fix is one sealed one-liner per reply shape in the
  companion (`text`, `boolean`, `rect`, `texts`, `cookie`, `cookies`, `timeouts`, `failure`),
  each `raises JsonError` and each wrapped in `caps.unsafe.unsafeAssumeSeparate`. A GENERIC
  `decode[value]` does NOT work: taking the decodable as a parameter moves its summon to the
  call site, where the tactic is a field of the session again and the overlap returns.
- Sub-protocol errors (connect, JSON, media type, Base64, UTF-8) are `Tactic#contramap`ped onto
  `WebDriver.Error` in the session body, so the module raises ONE error type. Each lambda must
  read `diagnostics` through a LOCAL val, never the field: reading the field puts the whole
  session in the lambda's hidden set, which overlaps the `tactic` it is applied to. For the same
  reason `malformed` is a free function of the COMPANION, not a method.
- A translating tactic must not be a FIELD of a class that is not itself a capability: it puts
  `any` in the instance's own type ("needs to extend Capability"). In `WebDriver.Local.Sessional`
  the `Tactic[ExecError]` is a local of `session`.
- A `Sessional` instance's `Self` is INVARIANT, and a case class's synthetic `apply` returns a
  type refined with each argument's singleton — so `WebDriver(…).session` would never resolve.
  `WebDriver` is therefore a plain class with a companion `apply` ascribing `: WebDriver`.
- Both `Sessional` givens are anchored in the companions (`WebDriver.sessional`,
  `WebDriver.Local.sessional`) rather than exported, so implicit scope finds them with no import
  and the module adds exactly one type name to the `soundness` package.
- ★ TYPECLASS `Self` INVARIANCE bit `Focusable` twice, silently: `Tag is Focusable` matched no
  actual tag (`H1` is a `Tag.Container of "h1" over Phrasing in Whatwg`) and `ClassList is
  Focusable` matched no actual class list (`ClassList["x"]()` is `ClassList of "x"`). Both are
  now polymorphic in the refined type. The same invariance made `navigateTo` reject the `url"…"`
  interpolator's own result (`Url["http"]` vs the instance's `HttpUrl`), fixed by an overload.
- `Focusable.apply` takes a pure (`->`) focus lambda (all instances are pure selector
  renderers). A test `Http.Backend` must likewise be PURE — over a `->` route — because
  `Http.Backend` is required unadorned by everything that summons one. (To let a pure route model
  a driver whose answer changes, the fake passes the request ordinal into the route.)
- ★ WAITS CANNOT CATCH-AND-RETRY. A session's `Tactic[Error]` is a CONSTRUCTOR field, so a
  failure raised inside a caller's block goes to the caller's handler and no inner `safely`
  intercepts it — it happens to work under `strategies.throwUnsafely`, whose tactic throws, which
  would make waits behave differently per error strategy. `awaitElement`/`awaitElements`
  therefore poll `POST /elements`, which reports absence as an EMPTY LIST where `POST /element`
  raises; `awaitUntil` takes a caller-computed `Boolean`. The schedule is `parasite.Tenacity` via
  `parasite.retry` — tarantula is that machinery's first user outside parasite.
- ★ `clavichord` (NEW MODULE) holds the `Keypress` ADT, moved out of profanity so that a browser
  driver can name a keypress without depending on a terminal library. Extracting it forced
  profanity's `TerminalEvent` from a `sealed trait` to a UNION TYPE (`Keypress | TerminalInfo |
  Interrupt | WindowsSignal`) — a type in another module cannot extend a sealed one. Matching is
  unaffected (unions of enums are still exhaustivity-checked) and `Interactivity[event]` /
  `Relay[record]` are unbounded, so the 71 use sites across profanity+ultimatum needed only an
  import. NOTE: an `export` forwarder WIDENS an enum case's singleton type, so
  `Keypress.Shift(Keypress.Enter)` must be written fully qualified rather than through
  `soundness.*` — profanity's own tests already did this, so the limitation predates the move.
- Print lengths are `Quantity[Metres[1]]` but the wire wants CENTIMETRES, so the encoder is
  hand-written (`Session.encode`) and applies the factor of 100; a derivation would serialize
  metres and silently print a page 100× too small. The defaults use a local `cm(...)` helper
  rather than `21.59*Centi(Metre)`, because that operator comes from `symbolism`, whose
  extensions collide with `proscenium.compat`'s at file scope in this 900-line file.

surveillance recipes:
- `Watcher.watch` filters are pure (`Text -> Boolean`) end-to-end — they are built by
  `Watch.apply` from path names only, and registrations live in backend-global state which
  must not capture. The filename is pre-read outside the lambda (`val filename = ...`).
- Inside inline `Mutex.apply` blocks, the object-field `watches` HashMap is bound to a local
  first: the `at` extension's evidence summon against the object-field singleton path fails
  to unify under CC.

## Capture-honesty Phase 3b: scintillate.server + exoskeleton.rig capture-checked (2026-07-15)

`settings.cc` flipped on scintillate.server and exoskeleton.rig (branch capture-honesty).
The `HttpConnection` capability classification planned for Phase 4d was pulled forward — the
module does not compile under CC without it. Gates: JVM 10301/10301, JS 8006/8006; suites
scintillate 19/0, exoskeleton 67/0, profanity 51/0, ethereal 49/0.

scintillate recipes:
- `HttpConnection extends ..., caps.ExclusiveCapability` (one live exchange, single owner,
  respond-once); ctor takes `request: Http.Request^` and the response-first respond sink
  `Http.Response => Tactic[StreamError] ?=> Unit` — the tactic-first nesting would need the
  inner arrow to capture the outer ?=>-bound tactic (the ⚑7 dependent-capture restriction).
- The four `Protocolic` server givens are honest capabilities (`^{tactic, monitor, caps.any}`)
  over ONE named `HttpProtocolic` class (anonymous instances freshen inferred type members —
  the galilei finding); `type Request = HttpConnection^` (a BARE capability-class alias
  decorates the trait's `Request ?=>` param on only one side of the override);
  `Protocolic.server` and the `serve` extension return `Server^`. The soundness bundle's
  exports became hand-written forwarder givens (synthesized forwarders lose the annotated
  refinement) with ONE erasing cast each (capture roots do not re-root through a second
  given; the wisteria fieldInstance pattern).
- `handle`/`HttpConnection.apply` de-sugared (`logs`/`raises` → explicit using). SocketServer's
  accept/connection daemons take the full AnyRef-rim treatment, with the handler crossing as a
  capture-neutral eta-wrapped `AnyRef => AnyRef` (a context-function value applies itself in
  any non-CFT position). Cursor params follow the `Cursor[Data, {}]^` convention; `writeAll`
  takes `(Stream[Data] over Credit)^`.
- servlet (SEP module): `JavaServlet` now takes a PLAIN `HttpConnection => Http.Response`
  (a CFT class param cannot be applied from a subclass's synthesized superArg);
  `makeConnection` returns fresh `HttpConnection^` with rims for everything the connection
  retains (a fresh capability result may not hide the method's parameters — and the
  parameter-relative `^{streamError, ...}` alternative cannot absorb the ctor's fresh).
  The `@servlet` macro types its hole `Any` and casts inside the quote (capability-typed
  quote holes fail capture-root unification).
- `request` accessor returns `Http.Request^`. (The ws-upgrade seal was retired — see the
  `Response^{connection}` leg below.)

exoskeleton.rig: one real fix — `Fqcn.apply` instead of the `fqcn""` interpolator (the
macro's synthesized tree fails capture-variable unification when expanded in a CC module;
same family as the harlequin/honeycomb quote shapes; possible fork follow-up).

REMAINING un-CC'd (per-class deferral list unchanged): ethereal.core (Phase 5),
quantitative.core, cataclysm.core, synesthesia.core, apoplexy.core, zeppelin.core (⚑5),
burdock.core, exegesis.*, aviation.core, superlunary.core, anthology.bundle + platform
variants.

## Capture-honesty follow-up: honest `Response^{connection}` for streamed bodies (2026-07-16)

Retired the last scintillate seal (the ws-upgrade test's `unsafeAssumePure` flowing-body
thunk) by making the handler result type capture-honest end-to-end. A streamed response
body — a chunked response, SSE, or an upgraded protocol's raw stream — legitimately reads
the live request stream for the rest of the exchange; the handler shape now expresses that.

- Handler result type across the whole server API: `(connection: HttpConnection) ?=>
  Http.Response^{connection}` (a **dependent context function** whose result captures its own
  context parameter). Threaded through `RequestServable.handle`, `HttpServer.handle`,
  `SocketServer.{handle, serveConnection}`, `scintillate_core`'s `HttpProtocolic.server`, and
  `urticose`'s `Protocolic.server` + the `serve` extension.
- `urticose.Protocolic#Request` gained a `<: caps.Capability` bound: an abstract type member
  cannot appear in a dependent-result capture set unless it is known to be trackable (`cannot
  be tracked since its capture set is empty` otherwise). `Any^` did NOT suffice — the fork
  requires a `Capability` bound for the `{request}` capture to be admitted.
- `Http.Response#body` widened to `Body^`; `Response` constructors/derivations
  (`Status.apply`, `Protoresponse.apply`, `response`, `updateDynamic`, `+`) return
  `Response^{body}` / `Response^{this}`. Two internal constructions that hand a **pure** body
  to `copy` keep a one-line `unsafeAssumePure` (Cookie `addable`, `Protoresponse.apply` over a
  `Servable`) — the seal only discharges the field's now capture-polymorphic declared type, it
  hides nothing live. `updateDynamic`/`+` had to drop `copy` for explicit `new Response(...)`:
  the synthesized `copy`'s fresh capture-polymorphic `body` formal separation-clashes with the
  prefix's `this.body`.
- `HttpConnection#respond` became a **named SAM** `HttpConnection.Respond` with
  `def apply(response: Http.Response^)(using Tactic[StreamError]): Unit`, replacing the curried
  `Http.Response => Tactic[StreamError] ?=> Unit` function field. Two reasons: a function type
  cannot take a `^` parameter (the `Spring` precedent), and a **value** of curried dependent
  context-function type — `(r: Http.Response^) => (Tactic ?=> Unit)^{r}` — is "not yet
  supported" by the fork. The using-parameter form keeps the response consumed inside `apply`,
  so nothing escapes; call sites (`connection.respond(response)`) are unchanged.
- `Receivable.read` widened to `Http.Response^` (a reader may consume a response whose streamed
  body retains its connection). Client-facing `Response.parse` stays pure (the client seal is
  unchanged) — the honest capturing form is reserved for the server's handler result.
- New negative CaptureTest: a handler returning `Http.Body.Flowing(() => foreign)` over a
  **foreign** `(Stream[Data] over Credit)^` param must not compile — `Response^{connection}`
  admits the connection only, not arbitrary scoped capabilities. The ws-upgrade positive test
  (real streamed body reading `request.body()`) now compiles seal-free and passes.

## Capture-honesty Phase 4 remainder: Tool/Tmux + confinement regression tests (2026-07-15)

Most of Phase 4 (the scope-method honesty conversions) was pulled forward into the Phase 3
enablement legs, since the modules would not compile under CC without them. The remainder:

- `Enclave.Tool` and `Tmux` → `caps.ExclusiveCapability` (live spawned process / tmux session,
  torn down after their `sandbox`/`tmux` blocks). exoskeleton.rig compiled clean immediately.
- CaptureTests-style negative regression suites (the enigmatic pattern: `demilitarize` blocks
  asserting compile errors) added for profanity (Terminal × 3), exoskeleton.rig (Tool × 2) and
  scintillate (HttpConnection stash × 1), wired into each module's Tests.
- ★ FINDING (documented in profanity.CaptureTests): selecting a PURE field from a capability
  path DISCHARGES the path under CC — `() => terminal.events.stop()` escapes `interactive`
  legally because `events` is a plain `Spool`. Negative tests must charge the capability
  itself (a method call); and pure-field escape is a real, if benign, hole to remember when
  classifying: state that must not escape a scope must live in capability-typed (or
  method-mediated) members, not pure public fields.
- Random/Internet get NO confinement tests: they are `caps.Unscoped` (deliberately
  ambient-storable), so blocks may legally leak them; the tracking is effect-visibility, not
  scoping.

Suites: profanity 54/0, exoskeleton 69/0, scintillate 20/0.

## Capture-honesty Phase 5: coaxial listen is a loan; ethereal.core capture-checked (2026-07-15)

CLOSES open decision ⚑4 (`port.listen` fresh-escape). Gates: JVM 10301/10301, JS 8006/8006;
suites coaxial 36/0, ethereal 49/0, exoskeleton 69/0, cordillera 30/0, obligatory 22/0,
perihelion 28/0, scintillate 20/0.

- `Bindable.listen` and `DomainServer.listenConnections` are now LOANS: they bind, lend the
  running server to a block as a `SocketService` capability, and always stop it in `finally`.
  The interface variant is `listenOn(interface)(lambda)(block)` — overloading on the interface
  clause is ambiguous against the trailing block. Ethereal's process-lifetime daemon nests its
  readiness files, pid-watcher and park inside the block (it only leaves via `System.exit`).
- `DaemonService` → `caps.ExclusiveCapability` (the 2026-07-06 service-class ruling);
  `Executive.invocation`'s `entrypoint` param and `Completions.ensure/install` evidence are
  `Entrypoint^`.
- `ambience.Directories` converted to the honest capturing-evidence form `Xdg` already used
  (`(path is Instantiable across Paths from Text)^` instead of a pure context bound) — it had
  simply never had a CC-enabled caller before.
- galilei's `Eof` `Openable` given takes named capturing evidence with an honest
  `^{openable, caps.any}` result and a `{ type Result = openable.Result }` refinement (the
  pure context bound could not accept `FileOpenable^` instances).
- ethereal recipes: the `Client.invocation` promise is an `AnyRef` rim (a `Cli` capability
  crossing fibers; cast at both ends); `Assembler.assemble` de-sugared (stacked `raises` →
  explicit using) and its jar-append restructured as TWO SEQUENTIAL opens with a strict
  read between (nested handle-loan lambdas mint fresh roots that cannot unify; the `Eof`
  two-evidence dependent-`Result` chain has the same problem, so the append uses a direct
  `open(..., List(OpenFlag.Append))`).

## Capture-honesty Phase 6: seal audits on the Pure traits (2026-07-16)

- `spectacular.Inspectable`'s 11 seals AUDITED, UNCHANGED: they are already the narrowest
  form — a pure-thunk binding of the by-name element instance (unnameable in capture sets;
  upstream candidate #5), yielding a compiler-verified-pure instance. Not the
  `@untrackedCaptures`-field idiom, but narrower than a whole-instance seal, and truthfully
  commented in place.
- `gastronomy.Digestible`'s 7 WHOLE-INSTANCE seals NARROWED to the same thunk form: the seal
  now covers only the by-name thunk, and each SAM instance is itself compiler-checked pure.
  gastronomy suite 114/0; gates green.

## Capture-honesty Phase 7: capture-polymorphic derivation — the seal class is deleted (2026-07-16)

RESOLVES the deferred design question from typeclass-purity leg 2 ("making those givens
honestly tracked is the remaining design question") and the ⚑1 open sub-question, for the
DERIVATION-level seals. Design (probe-gated per plan; all three stages ran GREEN against the
p2 toolchain):

- `ProductDerivation.Methods.conjunction` and `SumDerivation.Methods.disjunction` return
  FRESH (`typeclass[derivation]^`) instances: a derived codec may honestly capture its
  resolution-scoped capabilities. Pure implementations are unaffected (narrowing a fresh
  result is a legal override), so only the six sealed implementations changed.
- `derivedOne`'s existing GADT re-typing match is now documented as the ONE engine-level
  erasure of the derivation boundary: `deriveGraph`'s quoted trees cannot carry `^` types
  (the quote wall), so the honest type narrows there, once — the `fieldInstance` erasing
  cast's counterpart in the other direction. `derived` (the macro given) is unchanged.
- SEALS DELETED (6): jacinta `DecodableDerivation.conjunction`, `Json.Field` conjunction +
  disjunction; locomotion `DecodableDerivation` conjunction + disjunction; caesura Dsv
  `DecodableDerivation.conjunction` (its `DsvProductDecoder` lambda param widened to `=>`).
- Stage sentinels all green: (i) jacinta 366/0 + embarcadero.test compiles (the dictcaps
  sentinel); (ii) locomotion 38/0 (the summonInline+`aka`-Tagged path — the misdiagnosed
  "second summon path" needed nothing); (iii) ethereal 49/0, profanity 54/0, exoskeleton
  69/0 (`Enclave.dispatch` staged quotes reach the honest derivations — THE QUOTE WALL DID
  NOT BITE), embarcadero 30/0, austronesian 8/0, caesura 70/0. Gates: JVM 10301/10301,
  JS 8006/8006. telekinesis's 4 per-module failures and superlunary's "no main class"
  runner artifact reproduce identically at the attested base (pre-existing).
- REMAINING seals (out of scope, unchanged): the by-name element-codec seals (jacinta
  optional/list primitives — sep-blocked, upstream candidate #5) and the pure-thunk seals
  on the Pure traits (Phase 6 form).

## Capture-honesty Phase 8, legs 1+2: process handles and logging are honest (2026-07-16)

D3 and D4 RESOLVED per Jon's rulings (tracked fresh handles; Unscoped logging). Gates: JVM
10301/10301, JS 8006/8006; suites guillotine 88/0, eucalyptus 5/0, ethereal 49/0,
exoskeleton 69/0, scintillate 20/0, coaxial 36/0, hellenism 6/0.

D3 — guillotine:
- `Job` and `Process` → `caps.ExclusiveCapability` (live process handles, one owner);
  `fork()` de-sugared with a fresh `Job[Exec, result]^` result (only `fork` — de-sugaring
  `exec`/`apply` too broke UNRELATED overload resolution of `Pipeline(...)` patterns with a
  phantom "(intelligible: Nothing & Any).Result" error; the sugar on delegating methods is
  harmless since their results are not fresh). `Computable.compute` takes `Subprocess^`
  (SAM instances adapt; `Subprocess` itself stays a plain callback-scoped trait).
- Recipes: the JDK `start()` runs inside the `try`, the `Job` is minted OUTSIDE it (a fresh
  may not be created within a `try` expression); `Process.all`/`roots`/`children` build
  their lists in while-loops in a helper METHOD (fresh may not be minted in `map` lambdas;
  the elements box); `Job`'s `Writable` givens are capability-polymorphic
  (`job <: Job[…]^`, the galilei Handle recipe); eucalyptus.syslog binds the fresh Job
  before `writeTo`.

D4 — logging:
- `anticipation.LogSink extends caps.Unscoped`: sinks are deliberately ambient (importable
  package givens, application-lifetime registries) — the tracking is effect-visibility, not
  scope-confinement. `Logger` inherits it; its `enqueue` field is pure-typed (`->`, already
  sealed at construction with the registry-lifetime justification).
- `logs` now MIRRORS `raises`: `((event is Loggable)^) ?=> result`. `Loggable`'s self type
  is `Loggable^` (a bare self type pinned every instance pure); `contramap` result adds
  `{this}`. `Loggable.fanOut` is capture-polymorphic over the sinks (`cap^`, the Cursor
  pattern — the compiler's own suggestion for the reach-capability leak):
  `sinks: Every[LogSink[event, carrier]^{cap}]` → `(event is Loggable)^{cap, caps.any}`.
- `Log.fine/info/warn/fail` take explicit `(loggable is Loggable)^` evidence; ~20 bare
  `X is Loggable` using-params widened tree-wide (telekinesis.jvm excepted — a NON-CC unit
  cannot parse `^`; mixed-mode overrides use the bare form). The telekinesis fetch/submit
  macros seal the evidence at the staging boundary like `postable0` (quote wall); the
  scintillate connection daemon rims it as `AnyRef`.

## Capture-honesty Phase 8, leg 3: Task is an honest capability with a pure façade (2026-07-16)

D6 RESOLVED per Jon's ruling (option c: "Task wants to be a capability, and it's not pure").
Gates: JVM 10301/10301, JS 8006/8006; suites parasite 148/0, turbulence 73/0, zephyrine
252/0, coaxial 36/0, surveillance 4/0, ethereal 49/0, exoskeleton 69/0, profanity 54/0.

- `Task.apply`, `async` and `task` return FRESH handles (`(Task[result] emits …)^`); the
  handle-and-body seals in `Task.apply` are DELETED (a `Task` IS a `Worker`, a capability —
  the fresh result admits the body closure's captures honestly). `Task.map`/`bind` (trait
  and `Worker` impl) return `^` likewise.
- THE PURE FAÇADE: `Task.monad` (the mercator instance, which must abstract over `Task` as a
  pure constructor) and the `Seq[Task].sequence` extension keep their seals, now documented
  as the single composition boundary where fresh handles are deliberately narrowed. `daemon`
  is unchanged (a `Daemon` handle was already this shape).
- Storage/collection fallout, each resolved by the matching recipe: surveillance's poll-task
  registry handles seal inside their `supervise` blocks (registry-lifetime, the façade
  convention); coaxial's per-connection fire-and-forget `async` calls discard the handle
  explicitly (`()` — a lambda result may not carry a fresh); the turbulence manifold test
  seals its collected handles (the `sequence` shape).

## The queue runs on the pinned toolchain; tactics can be shared (2026-10-07)

The capabilities roadmap (`doc/roadmap/safety.md`, items safety-8 … safety-12) was rewritten
from a census of the residue — 1485 visible hatches in `lib/` plus the named wrappers, 93 of
464 modules unchecked — and the blocker queue was brought back into service:

- `rep/toolchain.sh` runs `dotc` from the release `build.mill` pins (cached under
  `~/.cache/soundness/proscala/<tag>/lib`; the sbt interfaces and ASM resolved with coursier per
  stream, as `trait Toolchain` does) with the fork's `-Z` repairs read from `build.mill`.
  `compile.sh`, the probe scripts and every calibrated `check.sh` default to it; `REP_STOCK=1`
  drops the `-Z` flags, `SOUNDNESS_SCALA_RELEASE` selects the other stream. `enable_cc.py` and
  its `git checkout build.mill` trap are gone (every module is capture-checked). Verdicts are
  in `rep/STATUS.md`.
- Re-run on `3.9.1-dev-p17`: every self-contained and calibrated case GREEN; case-2 and
  handler-raises are flag-gated (`-Zunboxed-pure-types`, `-Zalias-captures`), the rest are
  unconditional. Probe suite 33/33.
- **P15** (`sepcheck-probes`): a `SharedCapability` tactic may be captured by a summoned codec
  AND passed as a using-argument to one call; the identical program with
  `ExclusiveCapability` is a separation failure. This is the `Json#as` shape behind every
  `unsafeAssumeSeparate(json.as[…])` — ~60 sites in main code — and, inside the derivation,
  the reason the 103 JSON-RPC derivation anchors abandoned the honest form. Jon (2026-10-07):
  tactics "can be shared"; correctness and honesty first; separation on a tactic's own
  methods may still be appropriate (a mutating tactic must be internally sequential).
- **P16**: Shared and Unscoped are unrelated classifiers and the compiler now says so
  ("inherits two unrelated classifier traits") — the 2026-07-15 lattice note stands, with a
  diagnostic instead of a silent `Nothing` classifier.
- **`rep/shared-unscoped`** (three single-file variants): the Shared-only ambient strategy with
  a polymorphic given and a `raises` result is GREEN on p17 — the level wall that forced
  `Unscoped` on 2026-07-06 no longer bites the minimal shape (the result-capability rule admits
  Shared). So safety-8 is first a SOURCE flip: `Emit extends caps.SharedCapability`, the
  ambient strategies drop `Unscoped`, gated by the Soundness-backed `capturing-raises` case
  and the contingency/zeppelin/burdock cones. Only if that full shape is red does the fork
  grow a shared-and-level-exempt classifier (`SharedUnscoped`; `isUnscopedClassifier` in
  cc/Capability, SepCheck, CheckCaptures) — the case is already calibrated for it.
- Corrections to the record: the pinned compiler is `3.9.1-dev-p17` (the "Toolchain
  (CURRENT)" section above says RC1-p1); `rudiments.unsafeMutable`'s "three call sites remain"
  comment undercounts by an order of magnitude (~40); `build.mill`'s nativelink.suite comment
  says `settings.cc` where the module uses `sep`.

## safety-8: `Emit` is a `SharedCapability`; the ambient strategies drop `Unscoped` (2026-10-07)

Source-side, no fork change. `contingency.Emit extends Findable, caps.SharedCapability`;
`ThrowTactic`, `UncheckedTactic`, `FatalTactic` are plain `Tactic` subclasses. Consequences,
each forced by the classifier (a shared instance may retain only shared capabilities and pure
values; rep/sepcheck-probes/p15, p16):

- `Emit#contramap`/`Tactic#contramap` take a PURE `error2 -> error` and return `^{this}`
  (every caller's lambda was an error constructor already). `Accrual.AccrueTactic`'s `combine`
  (and `accrue`'s) is `(accrual, Exception) -> accrual` — its contract said pure.
- `Emit.apply(consume handler: error ->{caps.any.only[caps.SharedCapability]} Unit)`: a
  `handle` case body may raise into outer tactics but may not use an exclusive capability.
  Probe (/tmp/p17 at the time): the variant with explicit `^{this, lambda}` and an impure
  lambda is rejected; the shared-only arrow with a fresh `^` result accepts an outer emitter
  and rejects an exclusive one.
- The three seals in contingency (`Emit.contramap`, `Tactic.contramap`, `strategies.mitigation`)
  are gone, and 69 `unsafeAssumeSeparate` sites in sibylline, tarantula, exegesis, espionage,
  orthodoxy, archimedes, breviloquence, ambience and ethereal unwrapped cleanly (419 → 350 in
  `lib/`). Two seals the sweep touched were NOT tactic overlaps and went back: sibylline
  `Session.stream` (the session self-aliases its dialect's iterator) and ethereal's
  `cli`/`resident`/`executive` rims (Cli/Interface exclusives).
- `Json#as` KEEPS its `(using Tactic[Json.Error])` even though it never uses it: the explicit
  demand anchors `safely`/`capture`'s error-type inference before the derivation summons its
  list codec (dropping it broke burdock `DepsDev` with "cannot reduce summonFrom"). It is the
  declared effect, not a seal.
- The level wall came back in ONE shape: `import strategies.throwUnsafely` inside a derivation
  whose fields are `Optional`/collections — the polymorphic given mints a fresh tactic INSIDE the
  synthesised field thunk, which cannot flow into the by-name's root ("not visible from any² in
  value wisteria$field$0"); 29 sites in exegesis, espionage, vivisection, embarcadero.oci. Fix at
  source: a local `given tactic: Tactic[Json.Error] = ThrowTactic()` in the enclosing given/
  block, so the thunk captures a stable local one level up. The fork `SharedUnscoped` classifier
  (rep/shared-unscoped) is therefore NOT needed; the case stays as calibration.
- Gates: `rep/compile.sh capturing-raises` GREEN; `rep/compile.sh capability-escape` keeps only
  its by-design "needs to extend Capability" error — the P15 overlap inside `JsonRpc.serve` is
  gone; `./mill -k soundness.all` clean; contingency 122/0.

## safety-8, continued: the full shape needs the fork after all (2026-10-07, later)

The minimal `raises` shape was green with a Shared-only strategy, but two things surfaced once
the whole tree and its tests compiled:

- **The level wall, in one shape.** `import strategies.throwUnsafely` + a derived codec with an
  `Optional`/collection field: the polymorphic given mints its fresh tactic INSIDE the thunk
  given resolution synthesises for the by-name element codec, and that root cannot flow into
  the by-name's own (`rep/sepcheck-probes/p17`: Unscoped control PASS, Shared FAIL — on 3.9
  AND 3.10). 29 library sites (hoisted to a local `given tactic = ThrowTactic()`, which is
  fine for library code) and 17 test sites, but it is user-facing, so a source-side fix is not
  enough. Jon's two checks before touching the compiler: **3.10 does not help** (p17 fails
  identically on 3.10.1-dev-p16); **`uses` cannot help** — `CaptureOps.useSet` gives a
  non-local class an EMPTY use set unless declared, so any class body referencing a global
  strategy value would need its own `uses` clause (the cascade of 2026-07-06).
- **A compiler crash**: `assertion failed: attempting to add any to {any} of value
  sessional$proxyN` (CaptureSet.VarInTypeTree.hideIn) in sibylline, tarantula, telekinesis and
  vivisection tests — `normalizeLocalCaps` asserts that every fresh capability in an inferred
  val type can be classified like the declaration root; a Shared strategy beside an Unscoped
  log sink in one inlined `Sessional` proxy cannot. Reduced to 14 lines (an inline given of one
  classifier + a polymorphic given of another, summoned into one proxy). Same assertion on
  upstream main.

Fork patches (proscala, 3.9 stream; worktree `scratch/sharedunscoped`, features
`feature/3.9/sharedunscoped` + `feature/3.9/rootclassify`, docs on `main`):
- `sharedunscoped`: `caps.SharedUnscoped extends SharedCapability, Classifier`; one
  `isUnscopedClassifier` predicate at the five `Unscoped` sites (Capability ×3, SepCheck,
  CheckCaptures). `ThrowTactic`/`UncheckedTactic`/`FatalTactic` extend it.
- `rootclassify`: `hideIn`'s assertion becomes "cannot hide here → own root" (always on).
- GOTCHA that cost a build: a fewer-braces lambda in an `&& … exists: elem => …` chain swallows
  the following `&&` clauses — 133 stdlib type mismatches with no mention of my change.
  Parenthesise. Attribute by re-running the exact `.args` file with the released jars.
- GOTCHA: a mill daemon freezes `sys.env`; after switching `SOUNDNESS_SCALA_HOME`/
  `SOUNDNESS_SCALA_VERSION` run `./mill shutdown` (and `rm -rf out` in a throwaway), or it
  silently keeps the previous toolchain (two "clean" rebuilds here used the 3.10 jar).
Verification: probes 36/36 as expected (p17 Shared-only FAIL by design), telekinesis test
GREEN under the patched compiler, both repros compile; full tree + tests and the upstream
captures corpus before/after running at the time of writing.
- Shipped: proscala PR #57 (`trunk/3.9` → `release/3.9`) published `3.9.1-dev-p18`; build.mill
  pins it. Corpus gate: identical pass/fail (268/4/361/0) and byte-identical neg diagnostics
  against p17. Full tree + every test module compile on p18; probes 36/36 with P17's Shared-only
  variant as a `.neg`.
- Considered and REJECTED (Jon's question, 2026-10-07): a single shared global strategy value
  instead of the `SharedUnscoped` classifier. It compiles when the value and its users sit in
  one package, but: a package-level definition (a given, a method-shaped given, an export
  forwarder) may not reference a global capability at all ("should be wrapped in an object with
  a uses clause"), so a package `strategies` cannot export it; held in an `object strategies`,
  every use-site object in another package must declare `uses soundness.strategies` (the July
  cascade, reproduced on p18 and 3.10.1-dev-p16); `uses … initially` covers initialisation
  only, not a method's summon; and a capability-class instance cannot be typed pure
  (`ThrowTactic^{}`: "any cannot flow into {}"), so the only seal-free way to reach an ambient
  tactic from any level is an Unscoped-style classifier. Probes in /tmp/p20 at the time
  (V1–V10); conclusions in doc/roadmap/safety.md safety-8. Fork follow-up: move
  `caps.SharedUnscoped` from `scala/caps/package.scala` into `library-proscala` (beside
  `Spreadable`, which Soundness already references), keeping `scala-library` byte-identical to
  upstream.

## Mechanical leg 1: benches checked by default; the `untrackedCaptures` primitives (2026-10-07)

- `trait Benchmarks` routes through `settings.sep` like `Component`/`Tests`, with a `checking`
  hook a bench overrides to opt down (`identity` or `settings.cc`) with its reason. Of 23
  benches, 12 compile under separation checking unchanged; `breviloquence` and `zephyrine` are
  capture-checked only (their suite objects' exclusive payload fields / a read-only `Cursor`
  prefix); nine (gesticulate, jacinta, locomotion, murmuration, pneumatic, scintillate,
  stratiform, turbulence, ulysses) stay unchecked for one shape — the suite `object` holds its
  exclusive payload arrays as fields ("needs to extend Capability since it has fields … with
  `any`"). The fix is breviloquence.bench's frozen `^{}` payloads, per bench; recorded under
  `safety-6`.
- The `@untrackedCaptures` sweep's first probe: stripping the annotation from every
  primitive-typed `var`/`val` tree-wide (140 sites) and letting the compiler say which it still
  needs. Only TWO were unnecessary (ultimatum.gauges, classes already `Stateful`); eight
  more looked removable until the TEST modules compiled — they were locals captured by
  closures, which the library-only rounds never checked (compile `test.assembly` in every
  round). The other 130 guard `var`s in classes that are NOT `Stateful`, and adding `Stateful`
  brings the whole read-only/`update def` discipline (xylophone's `XmlParser`: callers get
  `^{any.rd}`, ~30 mutators to convert) — the real `safety-1` recipe, one class per PR, not a
  sweep. `untrackedCaptures` 509 → 507.
- Proscala pinned at 3.9.1-dev-p19 (`caps.SharedUnscoped` relocated to proscala-library,
  lenient lookup); the tree, every bench and every test module compile on it.
- GOTCHA: a long multi-round `-k` build on one `out/` produced a false "Found:
  Addressable.bytes / Required: Array[Byte]^{data} is Addressable" error in galilei after an
  unrelated round; `./mill clean galilei.core` cleared it (stale zinc under cc, again).

## Test runs no longer leak scratch directories (2026-10-08)

Five days of attests and `make test` runs had left 6,859 UUID-named directories (56 GiB) in the
user's temp directory — the suites create `temporaryDirectory / Uuid()` scratch directories
(anthology's native-linker tests alone leave ~345 MiB each) and never delete them. A full disk
then shows up as the beneficence suite-index rename flake, fume's "no test suites were found on
the classpath", and random test failures. Two fixes:

- At the source: galilei already had the loan — `parent.open[Scratch](Read & Write): handle ?=>`
  creates a uniquely-named directory, lends a handle, and deletes it when the scope ends — so
  the 15 sites in anthology, delicious and degustation use it
  (`temporaryDirectory[Path on Linux].open[Scratch](Read & Write): handle ?=> val out = handle.stem`;
  the suites need `import filesystemBackends.javaBaseFilesystem` for the openable). No new API.
- At the harness: every fume invocation in the Makefile (`test`, `test.%`, `ci`, `bench`,
  `bench.%` — and so `make attest`) goes through `etc/ci/fume-run.sh`, which gives the run a
  private daemon (`XDG_RUNTIME_DIR`; the recipe formerly applied by hand) and a private
  temporary directory (`-Djava.io.tmpdir` through `JAVA_TOOL_OPTIONS`, which is what
  `systemTemporaryDirectory` resolves — the JVM ignores `TMPDIR` on macOS — plus `TMPDIR` for
  subprocesses), runs `fume quit` and removes both when the run ends, however it ends. Nothing
  a suite forgets can outlive the run, and no daemon is left behind.

## safety-1, class 1: `Board` (profanity) and its surfaces are stateful (2026-10-08)

The first per-class conversion, chosen for its size (one trait, seven mutators, six
implementations across profanity and ultimatum). Recipe as it actually went:

- `trait Board extends caps.ExclusiveCapability, caps.Stateful` — not `Mutable`: a board captures
  its `Stdio`/`Terminal`, which `Mutable` (Unscoped) forbids (P4). The seven drawing operations
  are `update def`s; every implementation marks its overrides and state-changing helpers
  likewise (`GridSurface` 15, `InlineRoot` 11, `ScreenRoot` 5, the two profanity boards 8 each);
  their 22 `untrackedCaptures` go.
- **A read-only method may not use a captured impure thunk.** `TerminalBoard.width = widthFn()`
  with `widthFn: () => Int` is "accesses exclusive capability". The size thunks only read the
  terminal, so they are typed `() ->{caps.any.rd} Int` — which needs `Terminal` itself to be
  `Stateful` (its three setters become `update def`s) so that `() => terminal.knownColumns`
  captures `terminal.rd`. Terminal's own state stays in the untracked `Metrics` holder (written
  from the signal thread and the pump daemon: the concurrency idiom, unchanged).
- **Factories return fresh instances.** `TerminalBoard.apply(terminal)` is
  `TerminalBoard^{terminal.rd, caps.any}` (the honest set, no seal — three
  `unsafeAssumeSeparate` deleted); the size-taking factories return `X^`. A plain result type
  makes every holder a read-only alias ("Cannot call update method … capture set is read-only"),
  which was 170 of the 174 test errors.
- **Bind a fresh root to a `val` before passing it** where the callee's parameter is a fresh
  `Board^` (`Form(InlineRoot(terminal), …)` → `val root = …; Form(root, …)`).
- **`Stdio.print` is read-only by interface** but `FlowExtent` (a `Board` and a `Stdio`) draws
  in it; a read-only method of a stateful class can call no update method, through no alias.
  The write is delegated to a plain `Writer(board: Board^)` held as a pure field
  (`unsafeAssumePure`, tag `[stdio-readonly]`): one seal for 22 annotations, until `Stdio` is
  itself stateful.
- Tests: a helper returning a surface returns `X^`; a `given Stdio = flow` becomes
  `given (Stdio^{flow}) = flow`; the resize test's iterator shrank the root it does not own
  (`Form` holds it exclusively) — the size now lives in a plain cell the iterator writes.
- Net: `untrackedCaptures` 506 → 484, `unsafeAssumeSeparate` 350 → 347, `unsafeAssumePure` +1.
## xylophone `XmlParser` becomes `Stateful` (2026-10-08)

The second per-class `safety-1` conversion after profanity's `Board`: `Xml.XmlParser` (the
byte parser, ~2,000 lines) goes from `caps.ExclusiveCapability` with 25 `@untrackedCaptures`
fields to `caps.ExclusiveCapability, caps.Stateful` with one — the cursor-buffer snapshot
`bytes0: AnyRef`, the same residue stratiform's `Tel.Parser` keeps (a typed array field
holding the cursor's buffer trips the classifier and the consume checks). The recipe held:

- Primitive, `Optional`, `Scope`, `Attributes` and `BaseText` `var`s: annotation dropped, no
  other change. The scratch arrays (`attrBuf`, `tagCache*`) become `scala.Array[T]^` fields
  (hallucination's `Vp8Decoder` shape), which retires the four `…Target` cast views.
- Mutators become `update def`: 66 of 81 methods, found by a transitive write analysis
  (writes a `var`, or calls a method that does) plus three compiler rounds for the methods
  whose only mutation is a *cursor* call (`syncTo`, `cursor.mark`, `cursor.hold`): the
  analysis sees no field write there, the checker does.
- Factories return a fresh `XmlParser^`, and the two `loadable` holders are declared
  `val parser: XmlParser^ = …` (a plain `val` is a read-only alias).
- The constructor's `callback: (Ordinal, Hole) => Unit` field is typed
  `->{caps.any} Unit` — Board's `widthFn: () ->{caps.any.rd} Int` move, exclusive here because
  update methods call it.
- `Mutable` vs `Stateful`: the first attempt used `caps.Mutable` and every error mentioned
  "`any` classified as Unscoped in the type of class XmlParser"; `Stateful` (jacinta's `Parser`,
  `Board`) is the right classifier for a parser that is created and consumed in one scope.

Three traps, all new:

- **A nested inline update is bound read-only.** `position` (`inline`, calls `syncTo`, itself
  `inline update`) fails at its first expansion with "capture set {} of value `XmlParser_this`
  … is read-only": the outer expansion binds `this` as a proxy `val` and the inner update
  through it is rejected. The error is reported ONCE (at the first expansion in file order),
  which made it look site-specific. One inline level is fine; `position` is now a plain
  `update def`. Candidate fork patch (`inlineupdate` covers accessors, not `this` proxies).
- **Inline update forwarders over a cast receiver.** `Reader`'s two `inline update def`s
  (`nextChild`, `element`) over `parser0.asInstanceOf[XmlParser^]` fail with "update method
  … of x$0 since its capture set {x$0} is read-only" once the target is an update method;
  jacinta's identical forwarders compile, so the difference is not yet understood. Both are
  now non-inline like the rest of `Reader`'s forwarders. Follow-up: a probe (`p18`) and, if it
  is the same proxy issue as above, the same fork leg.
- **`parseWith`'s seal stays** (`[by-name-receiver]`): the session body captures the parser
  that is also `directSession`'s receiver; the companion-helper restructuring only moves the
  same overlap down to `cursor.hold`. The by-name capture leg (`safety-10`) is what retires it.

Verified: clean rebuild, 566/566 tests, bench compiles. `untrackedCaptures` in
`xylophone.Xml.scala` 25 → 1; `unsafeAssumePure` 16 (derivation anchors, untouched).

## sibylline `Llm`: the helper classes become `Stateful` (2026-10-08)

`untrackedCaptures` 14 → 1 in `sibylline.Llm.scala`. `Session` was already `Stateful` and its
two annotations simply dropped (the sweep's "already Stateful" case). `Accumulator` and
`Progress` become `caps.Stateful` with `update def absorb`/`next`; `Accumulator.Block` loses
its `var`s instead (its `content` was never reassigned, and "open" is now a `closed` index set
on the accumulator). Holders are declared exclusive (`val progress: Llm.Progress^`, parameters
`Llm.Progress^`), which the streaming `flatMap` closures capture, so `Dialect.stream`'s result
widens from `Iterator[Event]^{this}` to `^{this, caps.any}` in the trait and every dialect.

Two things did not go:

- **`Response` stays a plain `ExclusiveCapability`** (one annotation, `reply0`). As a `Stateful`,
  `new Response(session, …)` inside `Session.stream` is typed by its arguments' *read-only*
  captures, `{any.rd, Session.this.rd, any.rd}`, and the declared `Response^{this, caps.any}`
  — the type the confinement tests rely on to forbid a new turn while a stream is undrained —
  "cannot subsume a read-only capture set of a stateful type". Binding it first
  (`val response: Response^ = new …; response`) reads back as `{any.rd}` (a `val` alias is
  read-only), and a bare `Response^` compiles but LOSES the guarantee: the test "a streamed
  response cannot be stashed" went red. So: a stateful instance that must be typed as
  borrowing an enclosing `this` cannot be minted from `new` in the current checker. Probe
  worth writing (`p19`); until then this is the `[borrowing-stateful]` tag.
- **`Accumulator.reply`'s `raises Error`** became `(using Diagnostics, Tactic[Error])`: a
  context-function result "hides non-local this of class Accumulator", which only a `consume`
  method may do. Same lesson as `reference_contextual_default_summon_site`: on a stateful
  class, take the tactic as a parameter.

## stratiform `Tel.Parser`: scratch arrays as `Array[T]^` fields (2026-10-08)

`untrackedCaptures` 13 → 6 in `stratiform.Tel.scala`. The parser was already `Mutable`; its
four scratch stacks (`scratchAtoms0: AnyRef` + an `inline` cast view each) and the three
`keyCache*` arrays (+ three `…Target` views) become plain `scala.Array[T]^` fields, as in
xylophone. One trap: a **private** `Array[T]^` field read from an `inline` method gets a
synthesized `inline$field` accessor whose fresh result "hides `Parser.this`", and every later
field definition then fails with "Illegal access to {Parser.this} which is hidden by the
previous definition". The fields are non-private (`var scratchAtoms`), like the parser's other
state, and no accessor is synthesized. What stays: `cursor0`/`bytes0` (the cursor snapshot),
`Inline._text` (a lazily-filled cache on a plain atom class), and the serializer's `first`.

## Exclusive array fields in already-stateful classes (2026-10-08)

A census pass over the 21 `@untrackedCaptures` whose enclosing class is already `Stateful`
or `Mutable`. Seven retired, by the xylophone move (field typed `scala.Array[T]^`, cast views
deleted): zephyrine `Producer` (`current`, `scratch`), telekinesis `ByteBuf.storage` and
`FrameReader.buffer`, ypsiloid `Yaml.Parser` (`chars`, `rootIndex: Array[Int]^{} | Null`),
scintillate `Reactor.gather`. Three more shapes learned:

- **Growth inside an inline method or a loop**: "`newArr` appears in a loop, therefore it
  cannot be consumed in an assignment to variable `chars`" — the fresh array is minted in a
  loop (`FrameReader.ensure`) or in an `inline` method that expands into its callers' loops
  (`Yaml.appendChar`/`ensureSpace`). Put the mint-copy-assign in one non-inline
  `private update def grow…()`; the hot path keeps its inline bounds check.
- **Alias of an exclusive field**: `val slots = gather` then `channel.write(gather, …)` fails
  with "Illegal access to {any of value gather} which is hidden by the previous definition";
  use the field directly (the Java callee's parameter is pure, so passing it is fine).
- **`private`/`protected` exclusive fields read from inline methods** get an `inline$field`
  accessor whose fresh result hides `this` (stratiform, ypsiloid): plain `var`.

What stays, and why (the `[cursor-snapshot]` and `[aliased-read]` tags): the cursor-buffer
snapshots (`bytes0`/`bytes1`/`cursor0`/`cursor1` in Tel, Yaml, Xml; honeycomb `HtmlParser.bytes`
is the same thing by another name — `cursor.unsafeTextBuffer` returns `^{any.rd}`),
hallucination `Vp8Decoder.segmentProbs`/`tokenProbs` (read by `bool.tree` while `bool`, held
by `this`, is the exclusive receiver), zephyrine's reader-side `Iterator.ready` (stdlib
`Iterator` methods cannot be `update`), gesticulate `Multipart.stream` and anthology's
compiler objects (cast-erased handles), honeycomb's macro callback.

## Small single-owner parsers and the dendrology cells (2026-10-08)

`untrackedCaptures` −17: dendrology's two `Cell` classes (12) are gone — a cell is six bit
flags in an `Int`, so a diagram row is a plain `Array[Int]` built in place and there is no
mutable object to classify; archimedes `Ergo.Parser` (3) and stratiform `BintelParser` (2)
become `Stateful` by the compiler-driven loop (`/tmp/loop.py`: add the trait, drop the
annotations, mark whichever methods the next compile names, repeat; four to six rounds each).
Two more rules, both already met once:

- **`raises` on a stateful class's methods** → `(using Tactic[E])`: the context-function result
  "hides non-local this", which only a `consume` method may do.
- **A constructor proxy mints a read-only instance** (`ProtobufParser(x).fields()` cannot call
  an update method on `^{any.rd}`): give the class a companion `apply(…): C^ = new C(…)`.
  The `Reader` wrappers (locomotion, stratiform) take `C^` and cast to their `AnyRef` carrier
  exactly as xylophone's `Reader.apply` does, their `inline def parser` reads back as `C^`, and
  the staged splices bind `val parser: C^ = reader.rawParser.asInstanceOf[C^]`.
- `BintelParser` additionally needs `ExclusiveCapability`: "needs to extend Capability since
  it has a field `data` with `any` in its type" — the cached raw `scala.Array[Byte]` view of its
  frozen input (the same cast `Cbor.Parser` uses; that one is the next of this shape).
- **REVERTED: locomotion `ProtobufParser`.** The same conversion compiles (core and the staged
  module) but every user of a staged `Protobuf.Parsable` then fails with "Cannot call update
  method directLong of parser since its capture set {parser} is read-only": the generated
  record loop is assembled by reflection (`Symbol.newVal(owner, …)`, `Block`/`Match` terms
  under `Symbol.spliceOwner`), and the `val parser = reader.rawParser.asInstanceOf[ProtobufParser]`
  bound by the quote reads back as a read-only alias inside it, where jacinta's and stratiform's
  quote-built bodies read it as exclusive. A staged-parser (`project_staged_parsers`) question:
  either emit the loop as a quote, or hand the generated body `reader` and let it call the
  `update` forwarders. Also learned: a bare `C` in a quote is `C^` only if `C` is a `Capability`
  class — a `Stateful`-only class is pure there, so parsers spliced by name need
  `ExclusiveCapability` too (which `BintelParser` now has).

## telekinesis `Hpack` and its dynamic table (2026-10-08)

`untrackedCaptures` −3. `Hpack.Table` becomes `Stateful` (`resize`/`evict`/`add` update) and
`Hpack` an exclusive stateful capability holding `table: Table^`; `encode`/`decode` are update
methods, `decode`'s `raises` is a tactic parameter, the companion mints `Hpack^`, and
`Http2.dispatch` takes `Hpack^`. The daemons already held their codec in a local and passed it
down, so the library side was mechanical; the test side was not: `Http2Tests` built a codec in
a suite body and fed it from a local `def fields` called inside `test` closures, and a
closure-captured exclusive is read-only ("Cannot call update method decode of hpack since its
capture set {hpack} is read-only"). The two RFC-appendix suites now decode their blocks in
sequence in the suite body and the tests assert on the pure results — the shape every
stateful-under-test needs, and the same reason facsimile's `DataBuilder` (held by local
`def out`/`string`/`name` helpers in `ContentWriter`) was tried and reverted: the
`[closure-capture]` tag, next to `[cursor-snapshot]` and `[aliased-read]`.

## The derivation anchors were already honest (2026-10-08)

Cluster B2 — `given x: T is Json.Encodable = caps.unsafe.unsafeAssumePure(Json.EncodableDerivation.derived)`
and the `Decodable` twin under a local `ThrowTactic` — was 148 seals in exegesis (76), vivisection
(45) and espionage (27). The plan's suspicion (`wisteria.Derivation.derived` is declared bare and
`derivedOne` narrows once) was right: removing every one of them compiles clean from scratch on
3.9.1-dev-p19, with all three suites green. The seals dated from the fresh-`conjunction` /
Unscoped-`ThrowTactic` era (`DECISIONS.md` "a fresh-capturing object field forces the owner to
extend Capability"); with `Emit` shared and the tactics `SharedUnscoped` (#2195) and the
derivation's result typed by `derivedOne`, a companion `given` of a derived codec is a plain
pure value. `unsafeAssumePure` 509 → 361. The `[field-purity]` tag is retired before it was
ever applied; the remaining `unsafeAssumePure` in these files are the RPC proxies
(`channel.proxy[T]`), `this`-launders and the `JsonRpc` dispatch — cluster G.

The registries themselves stay erased. `rep/sepcheck-probes/p18-registry-slot.neg.scala` tests
the comment on `Lsp.Registry` ("a union mentioning a context-function type freshens its
capture sets at every adaptation") with a typed slot, `var ready: Slot[Handler] | Null` on a
stateful registry where `Handler = (workspace: Workspace^) ?=> Unit`: the `^` on the handler's
*parameter* becomes a per-instance `registry.any` once the type sits in a field, so no handler
can be assigned ("capability `any` cannot flow into capture set {registry.any}") and no
workspace can be passed to one read back. Not a leftover from an older checker, and not a
`Stateful` question: a field whose type mentions a fresh parameter capability has no
expressible type. Tag `[field-fresh-param]`; 69 + 6 + 7 sites (exegesis `Registry`,
espionage `Registry`, `LspSession`'s initialisation record is the same shape one level up).

## State inside anonymous instances (2026-10-08)

The 40 `@untrackedCaptures` inside `new Iterator`/`new Stream`/`new Intake`/`new Cursor`
bodies, by what blocks them:

- **`[stdlib-iterator]` (19 + bitumen's `Lookahead` 3):** a `scala.Iterator`'s `hasNext`/`next`
  cannot be `update`, so an iterator that advances a buffer or a lookahead has nowhere honest
  to put the write. Retiring these means a Soundness iterator trait (or the `Stream`
  interface everywhere a stdlib iterator is returned today) — a design leg, not a sweep.
- **`[abstract-storage]` (`p5-abstract-storage.neg`, 9):** `storage: addressable0.Storage`
  fields in `Stream`/`Intake` instances — an abstract storage type cannot carry `^`.
- **`[anon-fresh-field]` (2, new):** a *concrete* `val carry: scala.Array[Byte]^` in an
  anonymous `new Stream[Data]` body fails where the same field in a named class passes:
  "Illegal access to {`any` of value joined} which is hidden by the previous definition of
  value joined" from every later method that touches it — the anonymous template's fields are
  checked like the vals of the enclosing block, so a fresh-typed one hides its capability from
  what follows. `zephyrine.streamOf`'s `carry`/`joined` stay annotated; turbulence `Relay`'s
  `storage: scala.Array[AnyRef]^` (touched only in `refill`) passes, −1.

## ultimatum after `Board` (2026-10-08, with #2206 merged in)

`Form` (11) becomes an exclusive stateful capability: the loop marked eight mutators, plus
`paint` by hand (its symptom was not an "update" message but "`Board^{Form.this.root.rd}` cannot
subsume `Board^{any}`" when passing the root to `FlowExtent` from a read-only method). The
companion `apply` mints `Form^`; `run` is update. 181/181.

Not done, and why: `Terminal.Metrics` (3) — `Terminal` builds live `Termcap` views over an alias
of its metrics (`val metrics0 = metrics; new Termcap { … metrics0.rows … }`), and once the
metrics are stateful the view captures `metrics0.rd` where a pure `Termcap` is required: a
`[live-view]`, retired only by a capability-typed `Termcap`. The fixtures (`ScrollFixture`,
`TableFixture`, `Reading`, `Inlay`, `EditorField`, `Panes`, 17) are user-held model objects
the form drives through `wakeForm`/`onChange` callbacks and that user code mutates from event
handlers — `[closure-capture]` by design. The test file's 13 are closure-captured locals.

## P3: the harness seals are the Monitor overlap (2026-10-08)

The 236 test-harness `unsafeAssumeSeparate` were planned as "one loan helper per harness". The
probes say otherwise: `rep/sepcheck-probes/p19-*` reduce zephyrine's `task.await()` seals and
exoskeleton's `Shell.tmux()(Tmux.completions(…))` seals to one shape — a handle (the task; the
loan's context-function action) captures the `Monitor` it was spawned under, and the join
(`await`; `completions`/`attend`) takes the same monitor as a using-argument. `Monitor` is an
`ExclusiveCapability`, so that is the P15 Tactic overlap for the supervisor, and the same
lever applies: classified `SharedCapability`, the join passes
(`p19-shared-monitor.pos`) and the handle still cannot leave `supervise`
(`p19-shared-monitor-escape.neg`: "Capability `monitor` outlives its scope"). A grep for seals
naming `await`/`tmux`/`attend`/`async`/`pump`/`Monitor` on the same line finds 94 of the 347
(exoskeleton 54, zephyrine 16 — its `recur()`/`gather`/`writer` seals are the same overlap one
expression up — turbulence 7, telekinesis 5, syndesis `Mdns` 4, the `Tmux` rig 3, parasite 2,
coaxial 2). The decision is Jon's, as `Emit`'s was: a `Monitor` is used from many tasks at
once by design and is internally synchronised; sharing it removes only the overlap check
between two aliases, not its tracking.

## The parasite task model under a shared `Monitor` (2026-10-08, Jon's go-ahead)

Flipping `Monitor` to `SharedCapability` is not a one-line change, because a `Worker` (every
task handle IS a `Monitor`) retains its body and its probate, and the checker requires that
everything a shared object retains be shared itself ("value probate's type `Probate^` is
unclassified, but it is a field of class Worker which is classified as SharedCapability"). The
consequences, checked one by one:

- **Task bodies** (`async`, `task`, `Task.apply`, `Task#map`/`bind`, `Timeout`'s action,
  `concurrently`'s job) are typed `->{caps.any.only[caps.SharedCapability]}`: a body may close
  over shared capabilities — a `Monitor`, another task handle, a `Tactic`/`Emit` — and over
  plain values, but NOT over an exclusive capability (a `Producer^`, a stateful parser, a
  file handle). That is the honest rule: an exclusive capability belongs to one thread, and
  the seals in zephyrine's tests (`async(producer.iterator…)` beside `producer.put` on the main
  thread) were hiding exactly this. Jon's tactic concern — a body must not let a stack-confined
  tactic escape — is met by lifetime: a task completes or is cancelled before its `supervise`
  block closes, so a captured tactic outlives nothing. (Cross-thread `abort` through a captured
  outer tactic throws on the worker's thread and fails the task; the body's own errors go
  through its `AsyncTactic`, as before.)
- **Daemon bodies** were already pure (`?->{} Unit`, enforced at `daemon`): a daemon lives
  until cancelled, so it may capture no outer capability at all, tactics included. Unchanged;
  `Daemon.apply`'s laundered `evaluate0: Worker -> Unit` is pure and conforms. Probe
  `p20-durable-classifier.neg` shows a finer classifier (`Durable extends SharedCapability,
  Classifier`) would exclude tactics from a shared-only arrow if that were ever needed; it is
  not, today.
- **Probates**: `type SharedProbate = Probate^{caps.any.only[caps.SharedCapability]}` is what a
  worker retains and what every `(using Monitor^, Probate^)` becomes (parasite, syndesis).
  Pure probates conform; `failProbate` captures a tactic (shared); `Containment`'s handler is
  shared-only too.
- **`concurrently`**: its output was an exclusive `Array[result]^` written from every worker —
  the rule's textbook violation. Now a `java.util.concurrent.atomic.AtomicReferenceArray`, which
  the checker sees as a plain value and which is thread-safe by construction; the per-task
  `unsafeAssumePure` on the handles (the `sequence` façade pattern) stays.
- **`Task.monad`** (mercator's façade): `Monad`'s lambdas are unrestricted, so the façade now
  asserts shared-only of the lambda as it already asserted purity of the handle (+2
  `unsafeAssumePure`, in the one place that was already a declared lie).
- **`Promise`/`Producer`** need no classification: they are plain (non-capability) classes, so a
  body capturing one captures nothing in the checker's eyes — their thread-safety is their own
  contract, as the `Handoff` comment says.

### `transfer`: moving an exclusive resource into a task (2026-10-08)

The tree compile under the shared-only body rule failed in nine libraries, all the same shape:
a task body closing over an exclusive resource it is the sole user of — a `Producer^` to feed
(honeycomb, jacinta, xylophone, stratiform, locomotion `emit`), a `Stream^` to pump
(turbulence `Divergence`), a compiler context (anthology), a `Loop` to run (coaxial,
syndesis). The honest construct is ownership transfer: `resource.transfer(body)` CONSUMES
the resource from the spawner, which can no longer touch it, and hands it to the body as its
first context parameter, a pure carrier `Task.Owned[resource]` whose `apply()` yields the
exclusive reference afresh: `producer.transfer: (producer, _, _) ?=> producer().put(…)`.
The worker's retention of the resource is asserted inside `transfer`, once — the one place a
`[transfer]` launder belongs. The reader side of a `Producer` (`iterator`, already typed pure
as "the reader-side view") is taken BEFORE the transfer.

Four shapes were tried before the carrier, each dead for a reason worth keeping:
- `object async { def apply; def owning }` (the first shape) — `async$.class` and `Async$.class` collide on the
  case-insensitive filesystem ("Not found: Async" everywhere). Objects may not differ from a
  sibling class by case alone; hence `resource.transfer`, an extension on a consumed receiver (the static `Task.transferring` behind it).
- A function of the resource, `resource^ -> ((Worker, Tactic) ?->{resource} result)` — a
  curried dependent context function type: "Implementation restriction" (⚑7).
- A body parameter typed `resource^` (function or context parameter) — the `^` on an abstract
  type references the root capability and the uses check rejects it ("External uses should be
  declared explicitly with a uses clause"); typed `resource` instead, inference names the
  consumed term in the type and the checker counts it as a capture of the lambda.
- The carrier, invariant — with an ascribed argument (`context: Context^`) the type argument's
  fresh differs from the method's and the lambda "leaks" it; `Owned[+resource]` resolves it.

Alongside: `rudiments.Loop` is a `SharedCapability` (run on one task, stopped from another,
`stop` synchronised), so `loop`'s block is shared-only and `loop` returns `Loop^{block, any}`;
a `@volatile var` or a mutated local captured by a body becomes an `Atomic` cell (turbulence
`error`, syndesis `interval`); `coaxial.listenConnections`'s per-connection handler is
shared-only, since it runs on a task; anthology's compile task owns its `Context` (which
retains the reporter, which retains the logger) and asserts purity once for dotty's
pure-typed `using Context` API.

### The second and third passes: what else the rule found (2026-10-08)

- **guillotine `Process` and `Job` are `SharedCapability`**: a job's stdout and stderr are each
  drained by a task while a third awaits its exit and the caller may abort it (vivisection's
  debuggee session), and `java.lang.Process`/`ProcessHandle` are thread-safe. Same reasoning as
  `Monitor`; previously `ExclusiveCapability`, which three concurrent drains contradicted.
- **vivisection `Jdwp.Connection` is `SharedCapability`**: driven by its writer, reader and
  dispatcher tasks and the session's thread at once; its state is a counter, a `TrieMap` and
  relays. (Its `unsafeAssumePure` at construction was a no-op: a bare capability-class type is
  `^`.)
- **`rudiments.loop` launders the instance's fresh** at construction, as `Task.apply` does:
  `Loop^{block}`, so a loop over pure state (surveillance's poll loop, stored in an
  `Optional`) is a pure value; a `Loop` typed bare is `Loop^`, so a field or result that
  means "pure loop" says `Loop^{}`.
- **telekinesis `ServerConnection`'s containment handler** closes over the pure-typed state it
  tears down (`started`, `streams`, `outbound`, `accepted`) rather than over `this`, which
  retains the duplex.
- **`[logger-capture]`** (1, vivisection): a task body may not capture a logger — a `Loggable`
  instance is unclassified and captures its sink — yet `job.exitStatus()` logs. Loggers are
  shared by nature; classifying `Loggable` is a migration of its own, so this one task asserts
  its logger pure. The follow-up: `Loggable extends SharedCapability`?
- **`[pump-overlap]`** (zephyrine/turbulence tests): `stream.pump(gather)` consumes the intake
  and pumps a fresh stream into it; the reads of `gather.data` after, and the recursive
  `recur()` pumps, were sealed before and stay sealed — they are not Monitor overlaps. The
  test's task now OWNS the stream (`stream.transfer`), and only the pump itself is sealed.

### Ambient capabilities under the task rule: loggers, sinks, the network, timeouts (2026-10-08)

The fourth pass left three sites capturing a *logger* in a task body (scintillate's containment
handler, obligatory's JSON-RPC request, vivisection's exit watch) and one capturing `Online`.
Jon's ruling: classify honestly. A `LogSink` was `caps.Unscoped` (the D4 ambient-strategy
classification), which is exclusive-classified — so a logger, which captures its sinks, read
as an exclusive resource although servers log from every daemon at once. Now:
- `LogSink extends caps.SharedUnscoped` (ambient AND shared, as the tactics since #2195), and
  `Loggable extends Typeclass, caps.SharedCapability`: a logger is a shared capability whose
  instance captures shared sinks. The `[logger-capture]` assertion in vivisection goes.
- `urticose.Internet` (`Online`) `extends caps.SharedUnscoped` for the same reason: ambient,
  stateless, used from any task.
- `parasite.Timeout extends caps.SharedCapability`: nudged from whichever task sees activity
  (every connection handler of ethereal's daemon), state an atomic deadline.
The vivisection DAP: the writer task owns the standard streams (`consume stdio` on `listen`,
`stdio.transfer`), the observer callback is shared-only, and the laundered thunks
(`out`/`err`/`exit`, `body`) are typed as the pure functions their launder makes them.

### The servers, and what `shared` means at the edges (2026-10-08, passes 7–8)

With loggers shared, exegesis's and espionage's JSON-RPC servers compiled far enough to show
their task bodies, and the rule drew the same lines there:
- Objects driven by the writer task, the reader task and the caller's thread at once are
  shared: `Lsp.Connection`/`Acp.Connection` (a `Relay` and a `ConcurrentHashMap` of promises),
  the `Registry`s (filled before serving, read after), `Acp.Service`, the `Observer`s (called
  from both tasks), `Stdio` (a daemon's streams are written to from every connection task; the
  JVM's streams are synchronised), `Timeout` (nudged from every handler).
- The single-owner resources at the edges are TRANSFERRED: the output sink to the writer task
  and the read loop to the reader task (`consume sink`, `consume read` on `exchange`,
  `transfer` inside), and the sink is finished by its owner (`try … finally sink().finish()`
  in the writer) rather than by the caller after the exchange. A relay taken off a session
  before the task (`val outgoing = session.outgoing`) lets the task capture the relay (plain)
  rather than the session.
- Functions that run on a task are shared-only: `JsonRpc.serve`'s dispatcher, the registries'
  `adjust0`, `ethereal.cli`'s per-connection block.
- Pure instances of capability classes are minted by one laundering factory each
  (`Loggable.silent`, `Stdio.apply`, `Observer.Silent`), never by `new` at a package-level
  `given`: "a field with `any` in its type need to be put in an object that extends Capability".
- `Acp.connect`'s `capture^` parameter — there so the block could capture the monitor — is
  gone: a shared monitor needs no such threading. (`Lsp.proxy` keeps its own `capture^` for
  now; it compiled.)

- **`Stdio` is NOT a capability trait** (tried and reverted in pass 8): it is mixed into
  exclusive types as an interface (`ultimatum.Extent extends Board, Stdio`,
  `exoskeleton.Invocation extends Cli, Stdio`), and a shared classifier there collides with
  `Board`'s exclusive one. A standard-streams value built from the JVM's own, thread-safe
  streams captures nothing and is a plain value; one that retains a terminal or a flow is typed
  `Stdio^{…}` and stays single-owner. `Lsp.listen` therefore takes `using Stdio` (the process's
  own), and the DAP's `consume stdio: Stdio^` + `stdio.transfer` is the shape for a server
  handed a capturing one.
- **`Observer` is `SharedUnscoped`, not merely shared**: a default argument of a shared
  capability type (`observer: Observer^ = Observer.Silent`) is a method whose result mints a
  fresh root, and a call inside any lambda then fails the level check ("`any` in method
  `proxy$default$2` is not visible from `any²` in an enclosing function"); level exemption is
  exactly what the ambient tactics needed, for the same reason.
- **exoskeleton's `Tmux` rig keeps its three `attend(enter(…))` seals**: `attend(using tmux)(block)`
  takes the `Tmux` record as its receiver while the by-name block captures the same record —
  the `[by-name-receiver]` overlap on a plain class, not a Monitor overlap; the unwrapping of
  pass 1 was wrong there and is reverted. The 57 test sites, though, were a second overlap
  behind the Monitor one: `Enclave.Tool` (the built tool's path and pid, driven by every tmux
  session of a suite) was `ExclusiveCapability`, captured by each `completions` action AND
  passed to the `tmux` loan as a using-argument. It is `SharedCapability` now.


The name: `Task.owning(resource)(body)` became `resource.transfer(body)` — an extension on a
consumed receiver — at Jon's suggestion: the resource is the subject, and "transfer" says what
happens to it. `loan`/`lend` were considered and rejected for this construct: a loan is the
*temporary* shape (`open[Scratch]`, `Stream#lend`, the tmux loan), where the lender has the
value back after the block; here the caller consumes it. A real lend-to-a-task — the task
borrows the resource and surrenders it at the join — would be a separate construct, if the
pumps ever want it. (Delegating the extension to a static with the same signature failed on
inference — `Owned[resource^{resource}]` named the receiver — so the extension IS the
implementation, duplicated for the named form.)

## `ingest`: an intake takes in a whole stream and is kept (2026-10-09)

`stream.pump(intake)` consumes the intake, so a test that gathered a stream into an intake and
then read what it gathered (`gather.data`) needed a separation seal on the read — 33 of them in
zephyrine, turbulence and pneumatic. `intake.ingest(stream)` takes in the whole stream and hands
the intake back, typed as the caller's own class (`extension [medium, transport, target <:
Intake[medium] over transport](consume intake: target^) def ingest(consume stream: (Stream[medium]
over transport)^): target^`), so the read goes through the one returned reference:
`Gather().ingest(bytes.stream).data`. The intake leads because it is what the caller keeps;
`pumpInto`, `pour` and `decant` (stream-first) were considered, and `absorb`/`accept`/`receive`
are taken. It cannot be written as `pump` followed by a return — `pump` consumes the intake — so
it repeats `pump`'s loop. Two inference notes: the transport is a type parameter inferred from
the intake's refinement, not `intake.Transport` (a path-dependent type on a consumed receiver
breaks the umbrella's export forwarder); and the medium is inferred from `target <:
Intake[medium]`. Seals 40 → 26 (zephyrine), 14 → 3 (turbulence), 8 → 3 (pneumatic). The residue
in those suites is now tagged: local-def recursions over a fresh stream that the tests need for
their exact refill sizes (`[closure-capture]`), reads after `acceptingDuct`/`streamOf`/a
recorder's pump (`[pump-overlap]`), a raw writer thread (`[test-harness]`), and a Java
`GZIPInputStream` over the gathered bytes (`[java-boundary]`).

## Task bodies capture only durable capabilities (2026-10-09, Jon's concern)

#2212 let a task body capture any *shared* capability, which includes a `Tactic`. Jon's
concern: a tactic belongs to the stack of the code that installed it, and raising through it
from a worker thread unwinds a stack that is not the task's own (for a boundary-based tactic,
the break is thrown on the wrong thread). Daemons were already pure; tasks needed a finer
classifier. Now:

- `anticipation.Durable extends caps.SharedCapability, caps.Classifier` — a shared capability
  safe to retain across a thread boundary — and `anticipation.DurableUnscoped extends Durable,
  caps.SharedUnscoped, caps.Classifier` for the ambient, level-exempt ones. Task bodies,
  probates (`SharedProbate`), `Task#map`/`bind`, `Timeout`'s action, `concurrently`'s job,
  `loop`'s block, `JsonRpc.serve`'s dispatcher, `listenConnections`' handler, `ethereal.cli`'s
  block and the DAP observer are `->{caps.any.only[Durable]}`. A tactic is shared but not
  durable, so a task raises only through its own `AsyncTactic`.
- `Durable`: `Monitor`, `Timeout`, `Loop`, `Loggable`, `Process`, `Job`, the JDWP, LSP and ACP
  connections, `Lsp.Client`, the registries, `Acp.Service`, `Enclave.Tool`, zephyrine's
  `Handoff`, `Freelist` and conduit core. `DurableUnscoped`: `LogSink`, `Internet`, the LSP/ACP
  `Observer`s.
- The meet needs the fork: `DurableUnscoped` derives from two unrelated classifiers, which
  `Setup.checkClassifiedInheritance` rejected outright although `CaptureOps.classifier` (the
  `leastClassifier` fold) already picks the meet. proscala `classifiermeet` accepts an unrelated
  pair when a classifier among the base classes derives from both (`rep/classifier-meet/`;
  probes P21). Two user-level routes were tried first and are dead: separate `Durable` and
  `DurableUnscoped` classifiers admitted together (`only[Durable], only[DurableUnscoped]`) pass
  the probe but a durable *holder* (`Loop`, a logger) cannot retain an unrelated-classified one
  ("Reference `Loop.this.iteration` is not included in the allowed capture set {any} of the
  self type"); and making `Durable` itself level-exempt would exempt monitors from the level
  check that keeps a task handle inside `supervise`.
- `Lsp.proxy` loses its `capture^` type parameter, as `Acp.connect` did in #2212: it existed to
  let the registration block capture an exclusive monitor, and its `Monitor^{capture}` now
  classified the variable `Durable` and rejected the block's capture of its own task's tactic.
- Verified against the scratch fork build before release: the whole tree and every test suite
  compile, the 635-file upstream captures corpus is unchanged, and the probes pass.

## Inline traits: `Cursor.Snapshot` and what the feature does under cc (2026-10-17)

Scala 3.10's inline traits (`-language:experimental.inlineTraits`, Pre-SIP scala/scala3#26156)
are in the pinned proscala. Assessed against the tree; the one genuine job for them is the
parser-local cursor snapshot — the `bytes`/`pos`/`bufEnd` + `syncTo`/`syncFrom`/`more`/
`moreSlow`/`peek`/`advance` block that jacinta, honeycomb, xylophone, stratiform, ypsiloid,
locomotion and breviloquence each wrote out by hand (40–80 lines apiece, in four textual
styles) because an ordinary trait's `Array[operand]` field erases to `Object`. It is now
`zephyrine.Cursor.Snapshot[medium, operand]`, copied into each parser: jacinta's `Parser` has a
`private byte[] cells` and 194 `baload`s, honeycomb's a `char[]` and `caload`s (`javap`).

What the spike (eight probes under zephyrine's exact flags, `-Ycc-new` + separation checking,
`-Yno-predef -Yimports:java.lang,proscenium`) established, and what the tree now relies on:

- An inline trait extended by a **named** class compiles under capture and separation
  checking, with `update def` members (the trait must `extends caps.Stateful`),
  `@caps.unsafe.untrackedCaptures` on a copied field, `inline update def` members calling a
  `private` non-inline slow path, and `inline erasedValue[operand] match` inside its inline
  members. The body is copied from TASTy: a consumer module needs no language flag.
- `T: Specialized` works in the same setting and the call through the trait type goes
  through the `$sp$` interface unboxed (`Cell$$sp$scala$Int.get:()I` + `iadd`) — but only for
  named receivers. The anonymous form `new Cell[T](x) {}` (the `$impl$` class) fails under
  `-language:experimental.captureChecking` with "object creation impossible, since def get is
  not defined"; it is fine without cc. Nothing in the tree uses it.
- ★ **An inline trait's own calls to a member the receiver overrides bind to the trait's copy,
  not to the override.** An overridden member is inlined under a mangled name
  (`zephyrine$Cursor$Snapshot$$syncFrom`) and the copied body's calls follow it there
  (`invokespecial`), while calls to non-overridden members dispatch normally. So the
  "overridable hook with a default body" pattern is silently dead: jacinta's `reconcile`
  override was never reached from the copied `moreSlow` (its tests passed because capture
  points reconcile too; locomotion's `syncFrom` override lost `relimit()` on the refill path
  and three chunk-straddling reads failed). Overriding `moreSlow` instead does not help
  either: the trait's `inline update def more` expands at the parser's call sites to a call
  of the trait's *copy* of `moreSlow` (through an `inline$` accessor), so the override is
  reached only from the parser's own direct calls. The hooks are therefore **abstract**
  (`reconcile()` before a refill, `resynced()` after every `syncFrom()`) — nothing to bind
  to, and the compiler makes every parser implement them — and no parser overrides any other
  member. Any future member of `Snapshot` that a parser might vary must be abstract, or the
  parser must accept that the trait will not see the override.
- A wildcard capture set as a type argument to an inline trait (`Snapshot[Data, Byte, ?]`,
  honeycomb's and xylophone's `Cursor[…, ?]^`) crashes `SepCheck` (`assertion failed: NoType`
  in `TypeBounds`). The trait took no capture parameter in the end: every parser reaches its
  cursor through the untracked `AnyRef` carrier, which has already erased the loader's
  capture from the checker's view, so the view is `Cursor[medium, {}]^` for all of them.
- `tracked val` parameters do not survive the copy usefully: the receiver's argument is
  reported as "needs `override`", and the copied body's `addressable.Storage` is a different
  path from the receiver's. This, with the fact that inline members are *deleted from the
  interface* (every `Cursor[Data, {}]^`-typed consumer would lose `more`/`advance`/`seek`),
  is why `Cursor` itself is not an inline trait, and why specialising it would need
  `Operand` as a type parameter and a factory redesign — deferred.
- `protected` members of the trait are not reachable from the receiver's companion object
  (`CborParser`'s driver reads `parser.more`/`parser.position`), so those two are public.
- An inline match on the *medium* type cannot see an opaque `Text` argument
  (`erasedValue[data] match case _: Text` falls through, even past `_: AnyRef`); dispatch on
  `addressable.Operand` (`Byte`/`Char`) instead — which is how a single `peek` can serve
  both media.
- Name shadowing: an explicit `import zephyrine.*` outranks a same-package definition in
  another file, so a trait named `Substrate` in a spike package was silently the zephyrine
  enum. The snapshot's array is `cells` (not `bytes`, since honeycomb's are chars, and not
  `buffer`, which every parser already uses for locals that would have captured the rename).

Where else the feature would pay, assessed and left for their own tasks: symbolism's
runtime-dispatched arithmetic and `Comparable` instances behind mosquito's `Vector`/`Matrix`
and `rudiments.sorting`/`SortAlgorithm` (the documented `Vec[T: {Specialized, Numeric}]`
case); one growable primitive array behind pneumatic `ByteSink`, the remaining
`ArrayBuffer[Byte|Int|Long|Boolean]` uses and concordance `Scribe`; hypotenuse's 24 hand-
expanded `CheckOverflow` objects (a template, not a speed win — and `Widening`'s nested
objects cannot move, inline traits forbid inner classes). Not a job for it: the `@targetName`
`peek`/`expect` pairs, the `Lineation` pairs and the three boxed `Addressable` instances,
which are ordinary refactors.

PERF GUARD check (the one DECISIONS asks for when the snapshot's shape changes): `make
bench.jacinta` on this branch twice against `origin/main` once, same machine. The copied body
reads `cells`/`pos` through the receiver's trivial `inline$` accessors rather than `getfield`;
the JIT inlines them, and the numbers say so — no Merino row is consistently worse. Run-to-run
noise here is ±10–25% (rival rows that touch none of our code swing that much between the two
branch runs), so only the consistent deltas mean anything: "Scan all tokens" 10.2/10.5 µs vs
12.7, "Parse example 6 (Full / Bcd)" 35.9/36.2 µs vs 48.5, the tracked parse 65.4/65.3 µs vs
64.1 (+2%, the one row that now reconciles lineation through the trait's `reconcile`).

## Inline traits: why the arithmetic templates are not possible (2026-10-17)

Follow-up to the `Cursor.Snapshot` entry, after #2279 merged. The remaining candidates from
that assessment — hypotenuse's F64/F32, U64…S8 and Q64/Q32 companions, the per-width
`extension` blocks, `CheckOverflow`'s 24 objects, and `Specialized` arithmetic behind mosquito
and sorting — were probed under the same flags and all fail, each on a compiler error:

- `Inline traits may not define inner classes or traits.` A nested `object` in an inline
  trait is rejected. Every hypotenuse companion is built from nested singleton instance
  objects (`object Addition extends Arithmetic.Addition[F64, …]`, the `Widening` objects),
  which is what makes `a + b` inline to one instruction, so no companion can be a template.
- An `extension` method copied from an inline trait into a receiver companion is not found
  through the companion's implicit scope ("could be made available as an extension method:
  import N32.doubled"). The ~800 lines of `extension (s32: S32) …` blocks cannot be templated.
- `Deferred inline method wrap in trait Numeric cannot be invoked`: a template cannot be
  parameterised by abstract inline operations, neither as its own abstract inline members nor
  through an inline-ops typeclass taken as a trait parameter. So "one body over `repr`,
  instantiated at `Int` and `Long`" has no way to write `+` on `repr` that still compiles to
  `iadd`/`ladd`.
- With the earlier finding that anonymous `Specialized` instances (`new Vec[T](…) {}`) fail
  under capture checking, interface specialisation of symbolism's typeclasses would need both
  named receivers and a rewrite of the `is … by … to …` type-member vocabulary into type
  parameters — a repo-wide API change, not an optimisation.

What inline traits are good for here, then, is exactly the `Snapshot` shape: a body of
*methods and fields* over a type parameter, copied into named classes, with the receiver's
varying behaviour behind abstract hooks. The growable primitive array needs no new type:
`rudiments.Scribe` (concordance) already holds an untyped buffer behind inline-cast accessors,
so a concrete element type gets primitive array access; the remaining
`scm.ArrayBuffer[Int|Long|Byte|Boolean]` uses (ypsiloid, jacinta and xylophone index buffers,
gossamer, turbulence, escapade, hieroglyph, praxinoscope, exegesis, facsimile) are an adoption
task for it, not an inline-trait one.
## Inline givens, inline members and allocation: the three forms, measured (2026-10-17)

Why symbolism's primitive arithmetic instances became `object`s with singleton-typed `inline
given`s rather than structural givens with an `inline def`. Same `add`, three forms, consumer
`x + y` (symbolism's inline `+`) compiled in a *separate unit* from the instance, as every
symbolism user is:

| form | bytecode of `x + y` |
|---|---|
| `given a: (A is Addable by A to A) = new Addable: … inline def add` | `invokeinterface Addable.add(Object,Object)Object` + `boxToDouble`×2 + `unboxToDouble`: not inlined. The declared type is the trait refinement; across units the inliner has only that. In a single unit it *does* give `dadd` (the inliner sees the `new`), which makes this form a trap: a local test passes, a downstream module boxes. |
| `inline given a: Addable:` + `type Self = B …` + `inline def add` | `dadd`, but `new B$addable` + `<init>` per operation — the inline given's body is an instantiation, inlined per use (`CheckOverflow`'s note). hypotenuse's `Orderable`/`Commensurable` instances are this form. |
| `object Addition extends Addable { inline def add }` + `inline given a: Addition.type` | `getstatic` of the module, `dadd`: inlined, nothing allocated. |

Also: `inline given … = new Addable { inline def add }` is rejected ("nested inline methods
are not supported"), and the structural head cannot take the `is … by … to …` chain ("not a
class type"); the type members go in the body. For the containers (mosquito, baroque) the
instance form is necessary but not sufficient: a given that takes the element typeclass as a
*parameter* and calls `addable.add` on it boxes regardless — the element instance must be
`summonInline`d inside an inline body — and the container's storage must be primitive
(`Matrix` is; `Vector`'s `Array[Any]` and `Complex`'s erased fields are not).

## Inline arithmetic instances for containers: mosquito and baroque (2026-10-18)

Follow-up to the symbolism instances (#2282). `Vector`/`Matrix` (mosquito) and `Complex`
(baroque) now have inline arithmetic instances whose operations resolve the element's
arithmetic at the expansion site, so `v + w`, `m*n`, `c*d` on doubles compile to primitive
loops with no boxing (`javap` on probes: `daload`/`dadd`/`dmul`/`dastore` only; `Complex`'s
product is four `dmul`, `dsub`, `dadd`, one allocation). What it took, each found the hard way:

- **The element instance must be resolved inside the inline body, not taken as a parameter.**
  A parameter has the trait's type, through which `add` is an erased interface call that boxes.
  And it cannot be `summonInline`d with the result pinned (`value is Addable by value2 to
  result`): quantitative's instance is a transparent inline given whose `Result` the macro
  computes, so it is only summonable with the result open — and it is a boxing `Function2`
  anyway; quantities' unboxed arithmetic is their macro-generated `AddOp`. So the bodies
  dispatch exactly as symbolism's operators do (`internal.plus`/`minus`/`times`/`over` in
  mosquito, the same four private to `Complex`): `summonFrom { case op: (`a` is AddOp by `b`)
  => … case addable: (`a` is Addable by `b`) => … }` with the result cast — and the pattern's
  type parameters **must be backticked**, or they become fresh pattern variables and the
  `summonFrom` cannot reduce.
- **An inline given's result types must be type parameters, inferred through its `using`
  clause**, not the parameters' `Result` members: `type Result = Complex[addition.Result]` in a
  given's body or head is a projection from the given's instance (or from a constructor
  parameter, invisible in the class type), and an inline given mints a fresh instance per use,
  so two uses' results never unify (`Complex[?1.Quotient]` vs `Complex[?2.Quotient]`). Hence
  `multiplicable: [component, component2, product, sum, difference] => (… to product, … to
  sum, … to difference) => (Multiplicable { type Result = Complex[sum | difference] })`. Inside
  the inline member, the parameters are reached through synthesized accessors that are "not a
  legal path", so class-level aliases of the type parameters serve the body.
- **Structural inline givens take a bare class head with a refinement**, `(Multiplicable {
  type Self = …; type Operand = …; type Result = … }):`; the `is … by … to …` chain is "not a
  class type" there, with or without a refinement.
- **An opaque type's inline members cannot be expanded outside its scope under cc.** The first
  `Complex` was `opaque type Complex[c] = Representation`; its inline bodies, typed where the
  alias is transparent, failed at every call site with `Found: Complex[Sum]; Required:
  Representation^{}` — the capture checker re-checks the expansion where alias and
  representation are unrelated, and no placement of casts cured it. `Complex` is therefore a
  `sealed abstract class` with `Doubles[component]`/`Boxed[component]` subclasses, which also
  keeps `<: AnyRef` and pattern matching.
- **An `indices.each` closure inside an inline body leaks its fresh capability at the
  expansion site** ("Capability `fresh` outlives its scope"); the scalar loops are `while`s.
- **Reads must go through the typed array**, not a generic accessor: `Matrix.apply(row, column):
  element` returns a boxed `Object` from a generic class, so the multiplication kernels index
  `elements` directly. `Vector`'s storage became `Array[value]` (a `ClassTag` at construction;
  `ClassTag[Quantity[…]]` synthesises to `ClassTag.Double`, so quantities get a `double[]`).
- `@unchecked` under `-Yno-predef` is the *package* `scala.annotation.unchecked`; write
  `@scala.unchecked`.

## Q64/Q32 inline instances, and a cast to `Nothing` that erasure had been hiding (2026-10-19)

The rationals' arithmetic instances are inline (as symbolism's primitives, #2282), so
`Vector[Q64]` and `Complex[Q64]` arithmetic is box-free: `laload`, the `Long` kernel through an
`inline$` accessor, `lastore`. Two things it took:

- `refine[self](value: Q64): self = value.asInstanceOf[self]`, the private cast from the
  representation to the instance's `self`, had to be inline as well: a non-inline generic
  `refine` returns its result erased, and every inline operation then unboxed it.
- Once inline, four baroque tests and then twenty hypotenuse tests threw `Cannot cast to
  scala.Nothing`: the bare `refine(sum(a, b))` in the instances' bodies had *always* inferred its
  result-only type variable as `Nothing` (expected type `self`, a type parameter of the given,
  gives the constraint `? <: self`, which the typer solves with the lower bound), and the
  non-inline form's erased cast had swallowed it for years. The inline cast is real. Every call
  is now `refine[self](…)`. Bounding `self` as `[self >: Q64 <: Q64]` (the trick `zeroic` uses
  against a different `Nothing`) did not help and widened the failure to twenty tests; the
  bounds are as they were. Lesson: a generic erased cast is a latent `Nothing` whenever the
  type argument is left to inference under a type-parameter expected type — making it inline
  is how you find out.

## Tactics are `caps.Control`; the ambient strategies are pure; `DurableUnscoped` is gone (2026-10-31, #2328)

The exploration asked whether classifier exclusion (`->{any.except[Control]}`, Scala 3.10) could
replace the `Durable` allow-list and, with it, Proscala's `sharedunscoped` and `classifiermeet`.
The scratch results (`rep/sepcheck-probes/p17`, `p21`, `p22`):

- **Exclusion is strict, not fail-open.** `except[Control]` admits only what is *known* unrelated
  to `Control`: a sibling classifier, an exclusive capability, or a lambda capturing those. A bare
  `SharedCapability` (Control's ancestor), an unclassified function and an outer `CanThrow` are
  rejected. So a sibling classifier for the shared, thread-crossing capabilities is unavoidable:
  `Durable` stays.
- **Exclusion is not a classification.** A body a `Durable` worker, loop or timeout *retains*
  is a field of a classified class, and "field classifiers have to conform to the classifier of
  the containing class" — an `except`-typed field is "unclassified" and rejected, and an
  `except`-typed probate cannot flow into the `only[Durable]` one the worker holds (the
  `Containment` chain failed first). Every one of the 29 `only[Durable]` sites retains its body,
  so **`only[Durable]` on retained bodies is upstream's own rule, not an allow-list**; the
  exclusion form is right only for a body that is merely run on another thread, which Soundness
  does not have. The sites are unchanged.
- **Why the ambient tactics needed `SharedUnscoped`, precisely:** the strategy givens were
  polymorphic *methods* minting a fresh tactic per summon, and a fresh capability minted inside a
  derivation's synthesised by-name thunk cannot flow out (p17). A given that is a *value* is a
  static capability, visible from every level — which is why every other `DurableUnscoped`
  (sinks, supervisors, watchers, `Internet`) is plain `Durable` now with nothing else changed. A
  static *tracked* tactic object was tried and rejected again (the roadmap records the earlier
  attempt): a top-level field of capability type forces `object strategies … uses …`, and every
  lambda raising through the tactic then captures `strategies` — distillate's
  `safely(decodable(using strategies.throwUnsafely)…)` lambdas were the first to fail. The
  resolution is upstream's own for the same problem: `unsafeExceptions.canThrowAny` is an
  `inline given … = caps.unsafe.unsafeErasedValue`, a deliberately untracked ambient throw
  permission, while a `try`'s `CanThrow` is tracked `Control`. So `ThrowTactic.ambient`,
  `UncheckedTactic.ambient` and `fatalErrors` are sealed pure (tag `ambient-strategy`; an
  unscoped throw or a process exit retains no return point), and `throwSafely` carries
  `^{canThrow}`, the scoped evidence it throws under.
- **`Emit` is `caps.Control`.** The correct label: a tactic captures a return point on the stack
  that installed it. Consequence: a `Control` capability may retain only `Control` capabilities,
  so `Emit.apply`'s handler bound is `only[caps.Control]` (a `handle` case body may raise into an
  outer emitter but not log through a `Durable` logger — log outside the handler).
- `ThrowTactic[-error]` lost its phantom `success` parameter and is contravariant, so the one
  ambient `ThrowTactic[Hazard]` satisfies every `Tactic[error]`.

Mainline residue: none of `SharedUnscoped`, `classifiermeet` or part 3 of classifier exclusion
(scala/scala3#26409) is used; Scala 3.9 no longer compiles the capture-checked modules.

## The ambient strategies are for entry points; library code says what it does (2026-11-01, #2328 follow-up)

An audit of every `strategies.throwUnsafely` in non-test library sources (107 uses in 54 files)
sorted them into: *infallible* (19 — a literal or library-built value re-read), *codec seal*
(14 — a label-free tactic so a derived instance stays pure), *caught right there* (36),
*should propagate* (18), *entry points and demos* (14) and *macro-time* (6). Only the entry
points are what the ambient tactic is for. Rulings and findings:

- **Honest forms, in order of preference.** A total API that carries the proof in the type
  (`Relative(0, …)`, `Json.make`, an `Unsafe`-gated helper such as `Ergo.unsafeInterpolate` or
  apoplexy's `unsafeMediaType`); otherwise a scoped `unsafely(…)` with the reason beside it —
  repeating a check is fine where performance is not critical. A caught error goes through the
  handler Contingency has for it (`safely`, `mitigate`, `recover`, a positioned `HaltTactic` at
  macro time), never a new `try`/`catch`.
- **The shadowing rule.** A method-local `import strategies.throwUnsafely` is nested deeper than
  the method's own `raises` tactic and so wins implicit resolution for every `abort` below it:
  the abort throws a raw exception instead of reporting through the caller. `Acp.connect`'s
  `initialize` (`Incompatible`) was escaping this way; `EmailAddress.parse`'s was unreachable
  in practice. Never import the ambient tactic above a `raises` method's own aborts.
- **`mitigate` handlers build errors outside any `Diagnostics` context**: pass the inner
  error's, `Y.Error(…)(using error.diagnostics)`, as jacinta's `unparsable` does.
- **A context function cannot be spliced into a quote** with a matching capture set
  (`'{unsafely(…)}` fails where seven older macros apparently succeed only because they are
  not capture-checked); a gated helper called from the quote is the shape.
- **`unsafely`'s `success` type variable widens a refined path type** (superlunary's
  `(temporaryDirectory / uuid).on[Linux]`), so a scoped check belongs inside the API (`Path.on`
  now carries its own), not around the call.
- **What is structural, and why (the follow-ups).** A `->{any.only[Durable]}` dispatcher, a
  registry slot, a proxy held by a `Durable` connection, a per-stream daemon body and a
  `StreamDuplex` read on another daemon can retain no *tracked* tactic, so where their decoders
  are summoned at expansion (`JsonRpc.proxy`'s result decoders, `DapSession`'s callbacks) or
  their tactic is retained (the framing pumps' loops, `Http2Serve`, the child-process streams
  in `Acp.connect` and `LspSessional.session`) the ambient tactic is the only one that can be
  there today. The ratchet's `ambientStrategy` column holds them at 16 beside the 11 entry
  points. The follow-ups: (1) `Explorable.children(path)(using Tactic[Io.Error])`; (2)
  `raises Framing.Error` on the pumps, run under the reader task's own tactic, and
  `Sessional`/`Acp.connect` launch failures through the caller's tactic; (3) decoders summoned
  per call in the `serve`/`proxy` macros (`summonInline`; upstream #26547) and a slot type of
  `Json -> (Tactic[…]) ?=> Json`; (4) `StreamDuplex` taking its truncation tactic at read time.

### The four follow-ups, done (2026-11-01)

All four landed in the next PR, and the ratchet's `ambientStrategy` column is at the eleven
entry points. What each took, and the traps:

- **Pumps and exchanges.** `LspTransport.pump`/`DapTransport.pump` take `using
  Tactic[Framing.Error]`; the exchanges take a `Writing`/`Reading` pair — *traits with a
  `using`-tactic method*, whose anonymous instances capture only the observer and a stream or
  job (all `Durable`) — and mint the sink and channel inside the writer and reader tasks under
  each task's own tactic. The function-typed forms were tried first and are not available: a
  `(receive: Text => Unit) ->{…} (Tactic[…] ?->{receive} Unit)` is a *curried dependent context
  function type* ("not yet supported"), and a context function in any container (an
  `Optional`, a `Slot`) freshens its capture set at each adaptation, so the task's tactic
  "cannot flow into {any}". A trait method has neither problem.
- **Rewriters** are `Lsp.Proxy.Rewriter` instances for the same reason; `rewrite.result`/
  `notification` take `inline lambda: Tactic[Json.Error] ?=> Json => Json`, which is inlined
  into the instance's method, never stored as a value.
- **Macros.** `summonFrom` is an inline-only intrinsic and cannot appear in a quote spliced by
  a non-inline macro; `summonInline` can. Both `serve` and `proxy` now summon decoders inside
  the generated code, so the expansion site needs no tactic and `Lsp.Connection` holds none.
- **`DapSession`.** Every decode is in `dispatch`, which takes `using Tactic[Hazard]`: one
  tactic per request, minted in `handle` ("every error a request raises fails that request"),
  thrown into the existing catch. `parseValue`'s `try … catch … => Unset` is `safely`.
- **`StreamDuplex`** was a copy of coaxial's `streamsDuplex` (now public), whose read side ends
  at EOF and retains no tactic; `Http2Serve.open` builds the connection over it, `start()`'s
  `Tactic[Async.Error]` is threaded from the accept daemon (`daemon[Async.Error]`), and each
  stream's daemon is `daemon[Http2.Error | Truncation.Error | Async.Error]`.
- **`Explorable.children(path)(using Tactic[Io.Error])`**: every caller already had one.
- **hellenism** `Streamable` givens declare `^{classpath, truncation}` and lose both seals; the
  bundled-resource readers (`scintillate` error pages, ethereal's schema) use `unsafely`.


## `unsafely` is a last resort: 210 sites audited, 60 remain (2026-11-01)

After the ambient strategies were confined to entry points, 210 `unsafely` sites remained in
library sources. Each was classified by what makes the operation safe, and the ruling is that
the proof should be carried by the code rather than asserted: a total API or a type-level
proof first, a `mitigate` into a named error second, and a scoped `unsafely` with its proof in
a comment only where neither applies.

- **Macro-checked literals** (`media"…"`, `jp"…"`, YAML paths, `telp"…"`, `fqcn"…"`, `css"…"`
  selectors, `ClassList[…]()`): the expansion validates the literal under `recover { case
  error => halt(error.message, position) }.protect(parse)`, and the generated code calls an
  `Unsafe`-gated constructor (`Media.unsafeParse(text)(using Unsafe)`) whose body is the one
  `unsafely`, rather than splicing `unsafely` into every expansion. The gate names the
  assertion; the macro supplies the token. `ClassList`'s labels are checked at expansion with
  nomenclature's own rules, so a class name that is not a CSS identifier is a compile error.
- **Valid by construction**: a constructor that validates and builds is split into the check
  and a private unchecked builder (`Permutation.apply`/`unchecked`, `Factoradic`, `permute`),
  so a value the code itself produced is built without repeating the check.
- **Defects** (key material the module generated, a media type an `Abstractable` instance
  states) are `safely(…).or(panic(…))`: named, not asserted.
- **Honest signatures**, where the throw was the only thing hiding an error from a caller:
  `Socket.Backend`'s listen methods raise `Bind.Error` and its dial/duplex methods
  `Socket.Error`, classified from the JDK's exceptions in the backend once, so the HTTP, SSH,
  gRPC and debugger consumers map a *reason* rather than an exception message (and
  `listen`'s long-declared `Bind.Error` is finally raised); `Rig.stage`/`invoke` and
  `Computable.compute` take the tactic they needed; a non-literal `Monthstamp - day` needs a
  `Tactic[Moment.Error]` at the expression.
- **Left, with the proof written beside each**: bundled resources and schemas (a packaging
  error), macro-time schema readers (`Specification.fields` throws at expansion; making it
  lazy under a tactic is a trait change for another PR), thunks that run after the call
  returns (`Spring`/`Handle` endpoints, the JVM HTTP body), the JSON-RPC dispatcher's service
  methods (call-time tactics are the follow-up), the pure `Subtractable` witness, and
  `kaleidoscope`'s cache.

Traps: a method with a `using` clause or a context-function result is not a SAM, so the
typeclasses that gained a tactic (`Computable`, `Connectable`) got factories for lambda-shaped
instances; `mitigate` inside an `inline def` cannot supply the protected call's tactic
(delegate to a non-inline method); and `daemon[E]:` demands a pure body, so a daemon that
also uses a tactic carries the error out through a promise.

## Specialized traits cannot be capabilities (2026-12-07)

`proscenium.Unboxed.Filler[key: Specialized, value: Specialized]`, the builder of an unboxed
hash table, holds exclusive arrays and counters, and so wants to be `caps.Mutable` with
`update` methods, as `Map.Builder` is. It cannot be: a class which extends the trait at
particular types is rejected with "Reference `any` is not included in the allowed capture set
{} of the self type of trait `Unboxed$$Filler$$sp$scala$Int$scala$Int`". The interface the
compiler generates for each specialization has an empty capture set, whatever the trait it is
generated from declares. Without `Mutable`, each `var` is then rejected unless it is
`@untrackedCaptures`.

Tag `[specialized-interface]`; 9 sites, all the state of `Unboxed.Filler` (5) and of
`Unboxed.Gatherer` (4), its counterpart for a set. The proof beside them: a filler is
constructed only by a `Map.Shape`, handed straight to a `Map.Builder` or a `Set.Builder`, and
reached only through it, and the builder is the tracked, exclusive capability that `build`
lends to its block. Retiring them needs generated specialization interfaces to carry their
trait's capture set, a compiler change.

Two neighbours, found in the same work and not hatches. A specialized trait cannot extend a
class: `inline trait Table[…] extends sci.AbstractMap[…]` crashes the JVM backend ("Invalid
interfaces in …$sp$…"), so `Table` extends the `sci.Map` trait and each concrete class names
`AbstractMap` first. And an `inline def build` which passes its block on to an ordinary method
loses the check that the block's exclusive parameter does not escape: `Map.build` therefore
stays an ordinary method, and the choice of table is a `Map.Shape` found at the call.
