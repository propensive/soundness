# Escapes from the Checker

Capture checking and separation checking are only as good as the places where they are
overruled. Every such place is an *escape*: a `caps.unsafe` hatch, an array wrapper or a cast
which gives a value a capture set other than the one it was made with. This document says how
an escape is recorded, what each recorded reason means, and what is to be done about it. The
roadmap's end state is none ([safety](../roadmap/safety.md), `safety-4`).

`etc/check-escape-count.py`, run by `make build`, holds the line: no file may gain an escape
beyond what `etc/escape-baseline.tsv` records. `--totals` prints the gauge, `--tags` the
`caps.unsafe` hatches by reason, and `--categories` every escape by what is to be done about
it.

## Recording a reason

An escape carries a *reason tag*: a bracketed name from the closed vocabulary below, in a
comment on the escape's own line or on one of the three lines above it, followed by what
makes this one safe.

```
// [synchronized] the queue is only touched under `lock`
```

A tag belongs to a *category*, which is its default. Where one site differs from its tag's
default, it says so after a colon:

```
// [live-view:3] the raster is written while a holder of the value reads it (#2921)
```

A `caps.unsafe` hatch without a tag fails the build. The casts and the array wrappers take the
same tags; those which have none yet are counted as `untaggedCast` and `untaggedWrapper`,
which may only fall, and are category 0. In the sources of a test or a benchmark a cast or a
wrapper needs no tag: it is scaffolding by where it is, and is category 9.
Four shapes need none either. An `AnyRef` cast which is an operand of `Universal.eq` is
`identity`. An `Array.unsafeFrozen` whose argument ends in `.nn` is `java-boundary`: under
explicit nulls that is the result of a Java method, the fresh array it returned, as in
`Array.unsafeFrozen(digest.digest().nn)`. And `!!` is `erased-evidence`: it stands for a value
which is never made, and the compiler rejects every place which would read one, with "declared
as `erased`, but is in fact used". An inline match on a type needs no hatch at all: its
scrutinee is `scala.compiletime.erasedValue`. And an `Array.unsafeJvm` or an array cast which is
an argument of a call into the JDK is `java-boundary`, as in
`String(Array.unsafeJvm(bytes), StandardCharsets.UTF_8)`: the callee is `String`,
`System.arraycopy`, or a name beginning with one the file imports a Java package under (`java`,
`ji`, `jnf`). The shape says where the array goes, not what is done with it there: a method
which writes to its argument, such as `java.util.Arrays.fill`, must still be given an array
which is the caller's to write.

## Categories

The category is the question to settle first, since it decides the remedy.

```tabular
column  Category
column  What it is
column  What is done
row  0  unclassified: no reason is recorded  triage it; this category must reach zero
row  1  a compiler deficiency: the compiler has what it needs and does not use it, or uses it wrongly  a reproduction in `rep/` with a verdict in `rep/STATUS.md`; the escape waits on Proscala
row  2  low-level unsafety, reasoned about, behind an API which is safe  keep it, and fold a repeated shape into one gateway
row  3  unsound: the escape hides something a caller can get wrong  a bug: an issue, a failing test, and a fix before anything else
row  4  a flaw in the design of an API  change the API, with a migration entry
row  5  a seam with unsafe code which is not ours: the JDK, the standard library  keep it, behind one gateway for each seam
row  6  a gap in the language: the checker is right by its rules, and no type can say what is true  a reproduction, and a description of the feature which would close it
row  7  stale: the code compiles without it  delete it
row  8  not unsafe: it is counted, and nothing is overruled  one audited gateway, which the census then counts once
row  9  test scaffolding: a test builds an unsafe state on purpose, or works around its harness  a shared test helper, or keep it with its reason
row  10  mislabelled purity: a declaration somewhere else says pure where it captures, or capturing where it is pure  correct the declaration; the escapes downstream of it then go
```

Categories 1 and 6 differ in the remedy: the first is a defect to be fixed, the second a
feature to be designed. Both stay as escapes until the compiler changes, and both are counted
against the reproduction which stands for them, so that the queue for work on Proscala is
ordered by how many escapes each entry would remove.

Category 10 is a flaw in an API, and is kept apart from category 4 because its escapes are not
where its cause is. One wrong declaration is paid for at every use, so the sites are counted
against the declaration, and it is the declaration which is fixed. "Mislabelled purity", below,
has the shapes and how they are found.

A *gateway* is a single definition which contains the escape and is safe to call: either it
takes `(using Unsafe)` and is named `unsafe…` ([naming](naming.md)), or its signature admits
only safe uses and a comment gives the proof. Folding fifty sites into one gateway is progress
only if the gateway is one of these.

## Tags

```tabular
column  Tag
column  Category
column  Meaning
row  `abstract-storage`  6  an abstract `Storage` type cannot carry `^`
row  `aliased-graph`  2  mutable nodes reachable from several references: a linked or shared graph
row  `aliased-read`  4  an array read while another exclusive receiver holds its owner
row  `ambient-strategy`  8  an ambient error strategy, pure by design
row  `anon-fresh-field`  1  a fresh-typed field in an anonymous template hides its capability
row  `borrowing-stateful`  1  a stateful instance minted by `new` cannot borrow an enclosing `this`
row  `by-name-capture`  6  a by-name parameter cannot be named in a capture set (`safety-10`)
row  `by-name-receiver`  1  a by-name argument captures the receiver of the call it is passed to
row  `chain-bridge`  4  a lazy `Chain` made from a stream, an iterator or a cursor, whose type is a pure chain
row  `chain-cell`  2  the memo of a lazy `Chain` cell
row  `closure-capture`  1  an exclusive captured by a closure or a local `def` reads back read-only
row  `construction-fresh`  1  the fresh capability an instance constitutes, laundered at its factory
row  `cursor-snapshot`  2  a parser's snapshot of its cursor's buffer
row  `erased-evidence`  8  compile-time evidence with no runtime content, built with an erased value
row  `field-fresh-param`  1  a field whose type mentions a fresh parameter capability
row  `fresh-in-lambda`  1  a fresh result minted inside a lambda or a `try`
row  `hidden-state`  10  mutable state in a class which is not declared `Mutable` or `Stateful`: its type says it has none (`safety-1`)
row  `identity`  8  a reference compared by identity: the cast only gives `Universal.eq` its operand
row  `iterator-inner`  6  the inner iterator of `Iterator.flatMap`: no field may hold a fresh capability
row  `java-boundary`  5  an array crossing to or from a Java API which takes or returns raw arrays
row  `live-view`  4  a pure-typed view over live, capturing state
row  `memo`  2  a value computed once and kept: the write changes nothing a caller can observe
row  `pump-overlap`  4  a pump consumes its target, which is read again afterwards
row  `quote-wall`  6  a capture crossing a quote or a splice
row  `registry-lifetime`  4  a handle held in a registry which lives as long as the application
row  `sealed-capture`  10  a value which captures a capability, given a pure type so that a holder of pure type may keep it
row  `specialized-interface`  6  a specialized trait cannot be `Mutable`
row  `stdio-readonly`  4  a writer held through a read-only reference to the standard streams
row  `stdlib-boundary`  5  the standard library's iterator, made for a standard-library or JDK API
row  `synchronized`  2  state shared across threads under a lock, an atomic or a volatile
row  `test-harness`  9  scaffolding in a test, and not the behaviour of a library
row  `transfer`  4  a resource moved into a task, whose previous owner consumed it
row  `type-identity`  8  a cast between types which a test has shown to be one: no capture set changes
```

The categories here are where triage starts and not where it ends: a `sealed-capture` site whose
holder can use the value after what it captured has gone is category 3, and says so at the site.
A `hidden-state` field in a class which extends one of the JDK's, and so cannot be declared
stateful, is category 5.

## Mislabelled purity

A declaration states what a value may capture, and every use is checked against that
statement. Where the statement is wrong the uses are still checked, against the wrong thing,
and each one that is right in fact has to overrule the checker. The declaration itself has no
escape on it, so a census of escapes does not find it.

```tabular
column  The declaration says
column  The truth
column  What it costs downstream
row  a parameter or field of a pure function type, `A -> B`  callers pass closures which capture  an `unsafeAssumePure` at each call
row  a parameter of a pure type, `T`  the body is indifferent to what it captures  the same, or a cast, at each call
row  a trait or class extends `caps.Pure`, or is used at a pure type  an instance holds a capability or a mutable field  a seal at each construction, and a use after the capability has gone is not caught: category 3
row  a result of a pure type  the value reads something live  a cast where it is made (`live-view`)
row  a parameter of a capturing type, `T^`  every argument is pure, and the body then needs a pure value  an `unsafeAssumePure` in the body (`anticipation.Paths.Resolver`, #2893)
row  a capability class (`caps.Mutable`, `SharedCapability`)  its instances are immutable values  exclusivity and `consume` at uses which share it harmlessly; `unsafeAssumeSeparate`
row  a `consume` parameter or method  the argument is only read  a copy, or a separation escape, at each call
row  a read-only method  it writes  no error anywhere, and a data race: category 3
```

A declaration which is too pure and one which is too capturing fail differently. Too pure is
loud where the value is made and silent where it matters: the escape at the construction is
the only sign, and the unsoundness is whatever the pure type then permits. Too capturing is
sound, and is paid for in escapes by code which has done nothing wrong.

Three ways of finding them, none of which waits for a site to be read by hand:

- **Group the escapes by what they feed.** Several `unsafeAssumePure` arguments to the same
  parameter, or stored in the same field, point at that declaration and not at the callers.
- **Try the other label.** Change the declaration in a scratch copy and count the escapes the
  dependents then compile without (`etc/sweep-escapes.py` measures exactly that); a label
  whose correction frees many is mislabelled.
- **Audit the claims of purity directly.** Every `extends caps.Pure`, every pure arrow in a
  public signature and every capability class is a claim; check it against the fields and the
  bodies, whether or not an escape is near.

## Remedies which need no escape

Shapes that have replaced an escape, each with the place it was first used:

```tabular
column  Rejected shape
column  What compiles
column  Example
row  an argument derived from the exclusive receiver of the call  name the receiver in the parameter's capture set: `page: Pdf.Page^{pdf}`  `facsimile_editing.scala`
row  a mutation which reads from the object it writes  read first, into values, then write  `facsimile_editing.scala`
row  a mutable map in a public field  a private `proscenium.Registry`, written through `update` methods, read with `snapshot()`  `exegesis.Lsp.Proxy`
row  a resource handed to a task  lend it as a capability the task's block receives  `parasite.Task.Owned`
row  a writer kept past the array it fills  lend the writer as a capability for a block: `Array.collect`  `rudiments.Scribe`
row  an object whose state is spent by one call  make the call `consume`  `locomotion.ProtobufPrinter#data`
row  a value which reads a connection, typed as pure  make it a capability capturing the connection  `telekinesis.Http.Response`
row  several open resources held together  a `Manager`, which lends each for a scope  `aperture.Manager`
row  a hidden mutable field  the class extends `caps.Mutable` (or `caps.Stateful`, where it captures something scoped), its mutators are `update` methods, its holders have it exclusively  `profanity.Board`
```

Three limits are worth knowing before reaching for one of these. A by-name block, and so
`protect`, `safely`, `capture` and `lay`, cannot return a fresh capability. A function type
cannot declare a `consume` parameter. A `caps.Mutable` class with exclusive array fields cannot
be held at a pure type, even frozen: `caps.freeze` is pure only for arrays.

## Working an escape down

1. Find its category. Read the site: a tag is a claim about the site, and may be wrong.
2. Category 3 is fixed first, with an issue and a test which fails without the fix.
3. Categories 1 and 6 get a case in `rep/`, compiled single-shot with the pinned compiler
   (`rep/README.md`: an incremental build gives false results under capture checking).
4. Otherwise change the code once for the whole shape, wherever it occurs.
5. Add a test that the unsafe use is rejected, and one that the safe use compiles.
6. Lower the baseline: `python3 etc/check-escape-count.py --update`.
