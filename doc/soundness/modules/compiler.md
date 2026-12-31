## Compilation

### About

The Scala compiler is invoked as a typed API. Sources are supplied as values. Options are typed
flags, valid only for the compiler versions which support them. Results, which are diagnostics
with their positions, progress, and success or failure, are [streams](streams.md) and values,
not console output.

This is the machinery beneath [staged execution](staging.md) and the compiletime
[benchmarks](../../standards/benchmarking.md), and it serves any tool which compiles Scala on a
user's behalf.

Compilation is half the job. The output is then *linked* into an artifact: an executable JAR,
JavaScript, a WebAssembly component, a native binary or an Android package. The intermediate
representation which a compilation emits, and the artifact which a linker produces, are both
types. A mismatch between them is a compile error in the tool, and not a failure at link time.

### On driving the compiler

The command line of the compiler is stringly typed twice over. Options are strings whose
validity depends on the version of the compiler, and diagnostics come back as formatted text to
parse again. A build tool, a notebook or a code runner wants the inverse: typed options, checked
against the version in use, and structured diagnostics.

`Scalac` provides that. It invokes the compiler in the same process, over sources in memory. A
compilation described as a value and run by a toolchain is
[direct style](../../philosophy/direct-style.md): the build is code, checked like any other code.

Everything comes from the `soundness` package:

```scala
import soundness.*

import environments.javaBaseEnvironment
import probates.awaitProbate
import strategies.throwUnsafely
import systems.javaBaseSystem
import threads.virtualThreads
import workingDirectories.javaBaseWorkingDirectory
```

The samples on this page run compilers and linkers, so they are compiled but not run.

### Configuring a compiler

A `Scalac` is parameterized by its language version, and carries its options. Each option is a
typed value, usable only at the versions which accept it:

```scala
val compiler = Scalac[3.8](List(scalacOptions.experimental, scalacOptions.newSyntax))
```

The options mirror the compiler's own, for warnings, language features and internal flags, under
`scalacOptions`. An option which does not exist at the chosen version is a compile error in the
tool, not a complaint from the compiler at [runtime].

### Compiling

Sources are a map from names to content. They are compiled against a [classpath](classpath.md)
into an output directory. The returned process exposes its diagnostics and progress as streams,
and completes with a result:

```scala
supervise:
  val process = compiler(classpath)(Map(t"hello.scala" -> source), outputPath)
  val result = process.complete()

  process.notices.each: notice =>
    report(notice.importance, notice.file, notice.message)

  result
```

`complete()` gives a `Compiler.Result`, which is `Success`, `Failure` or `Crash`. Each
`Compiler.Notice` carries its importance, which is info, warning or error, its file and its
span, and, under `scalacOptions.boltCodes`, the bolt code Proscala gives an error or a warning,
such as `↯/p.1.7`. Where the Scala compiler says which other places a diagnostic concerns, or which
edits would mend it, they are the notice's `related` and its `fixes`. A tool can underline the offending code, and need not echo the compiler's output. A crash
arrives as a value too, with its [stack trace](stack-traces.md), and the process can be aborted
before the compilation ends.

A compiler recurses as deeply as the code it compiles is nested, and code which is not unusual
can exhaust the stack of an ordinary thread. That is a `Crash` like any other, whose stack
trace is a `StackOverflowError`'s. A tool which compiles code it did not write should run its
compilations on threads with deep stacks: `threads.stackThreads`, described under
[Concurrency](concurrency.md), is the thread model which gives every task one, and sixteen
megabytes or more is usual for a compiler.

### Semantic diagnostics

A compiler error message is usually a sentence with types spliced into it. By the time it
reaches a tool, those types are just words. Asked for semantic diagnostics, the compiler instead
marks each interpolated argument in band, with pickled TASTy for the types among them, and a
`Compiler.Notice` keeps that marked-up form beside the plain one.

The markup parses into a `SemanticMessage`: a typed tree of styled spans, placeholders and types.
Each type is unpickled from its TASTy and rendered again through the same machinery which
renders types elsewhere, so a type reads as it would in the code, abbreviated against what is
imported. A "found `A`, required `B`" message therefore arrives as two types to render, link and
compare, and not as a string to parse again.

### The compiler's classloader

The compiler finds the macros it expands, and the plugins it is given, through a classloader
whose parent is its own. A class which is both in the compiler's classloader and on the
classpath being compiled is therefore taken from the former. A tool which is built from the
libraries it compiles would run its own copy of a macro, and not the one it compiled a moment
ago.

So `Scalac` runs the compiler in a classloader of its own, which holds the compiler and the
Scala library and nothing else of the tool. Nothing need be imported for that. Options,
notices with their semantic markup, progress and warm sessions are the same wherever the
compiler runs.

The choice is a contextual `Scalac.Loading`. A tool which has the compiler's jars can give
the compiler a classloader made from them, once, and keep it:

```scala
val loading: Scalac.Loading =
  Scalac.Loading(compilerJars.classloader(Classloader.Delegation.Deferential))

supervise:
  given Scalac.Loading = loading
  compiler(classpath)(Map(t"hello.scala" -> source), outputPath).complete()
```

`Scalac.Loading.Shared` is the compiler in the tool's own classloader, for a tool which works
with the compiler's own values, as [typechecked highlighting](syntax-highlighting.md) does
with a session's front end.

### An interactive session

An editor wants a source typed again at every edit, and wants nothing emitted. An interactive
session keeps a compiler for a module which is being edited: it types one source at a time,
keeps the typed tree of each, and finds a source it has not typed when another refers to what
it defines. The module's sources are named when the session is opened, each with its text if
it is open in the editor, and otherwise read from disk.

```scala
val lear = t"class Lear:\n  def daughters: Int = 3\n"
val fool = t"object Fool:\n  def counts: Int = Lear().daughters\n"
val play: Map[Text, Optional[Text]] = Map(t"lear.scala" -> lear, t"fool.scala" -> fool)

compiler.on(classpath).interactive(play).session:
  interaction.typecheck(t"fool.scala", fool)
```

`typecheck` gives a `Scalac.Interactive.Outcome`: `Finished`, with the compiler's notices of
the source; `Cancelled`; or `Failed`. The compiler has a thread of its own, and a run is
stopped from another through the session's `canceller`, as an editor does when the next edit
arrives before the last was typed. A run which did not finish keeps nothing, so the session
still has the source as it last typed it. `parse` reports a text's syntax errors without
typing it, and does not wait for a run.

What reads the typed trees is the tool's analysis, where the compiler is loaded in layers,
which `interaction.analyse` asks in bytes; or the tool itself, under `Scalac.Loading.Shared`,
through `interaction.driver`.

`analyse` waits for the session's thread, and so for a run which is in progress. An analysis
also has things to say which nobody asked: that a run has finished, or the answer to a request
which had to wait behind one. A session which is opened with something to hear them,
`interactive(play, heard)`, gives each to `heard`, as bytes. It is a pure function, called on
whichever thread the analysis speaks from, so it does no more than put what it hears where
another thread reads it. A request which is not to be waited for is sent through the session's
`poster`, which like the `canceller` may be held by another thread: `post` returns at once,
and what the analysis makes of the request, it tells `heard`.

A run of a session ends when the source is typed. A session which is opened `pickled` goes on,
as a compilation does, as far as the TASTy of what it typed, which is then had for a source by
the binary name of each top-level class it defines:

```scala
compiler.on(classpath).interactive(play).pickled.session:
  interaction.typecheck(t"fool.scala", fool)
  interaction.tasty(t"fool.scala").let(_.at(t"Fool"))
```

It is what a compilation of the module would write to `Fool.tasty`, so what a source defines
can be read from it, and compared with what it defined before the edit, without the compiler.
There is nothing for a source which no run has finished for, and no class for one whose run
reported an error. A class which extends an inline trait of the same module has the trait's
members only once the session has typed the trait's source too.

### Universes

A compilation emits one intermediate representation, and that choice decides which library
artifacts it can link against. The universe is a type parameter of the `Compilation`, so a
Scala.js compilation cannot be mistaken for a native one. The compiler flags which each universe
needs follow from it, and are not supplied by hand:

```tabular
column  Universe
column  Emits
column  Compiler flag
column  Runtime libraries on the classpath
row  `Toolchain.Universe.Classfile`  JVM classfiles
row  `Toolchain.Universe.Sjsir`  Scala.js IR  `-scalajs`  `scalajs-javalib`, `scalajs-library_2.13`, `scalajs-scalalib_2.13`, `scala3-library_sjs1`
row  `Toolchain.Universe.Nir`  Scala Native IR  `-Xplugin:` with the `NirPlugin` jar  `scalalib`, `scala3lib`, `javalib`, `auxlib`, `clib`, `posixlib`, `nativelib`
```

The form with a single type argument targets the classfile universe. `targeting` selects another
explicitly:

```scala
val forJs = compiler.targeting[Toolchain.Universe.Sjsir]
```

The runtime libraries are supplied on the classpath like any other. Their absence appears as
ordinary compiler diagnostics, and not as a distinct kind of failure. `Toolchain.Universe.Nir`
also needs a `NirPlugin` in scope, which is evidence of where the Scala Native compiler plugin
lives, since NIR is emitted by a plugin and not by a backend built into the compiler.

### Producing artifacts

Universes and application formats are the nodes of a `Toolchain`, a
[directed acyclic graph](graphs.md) whose edges are tools. Producing an artifact is a search for
a path. `produce` takes what you have, the format you want, and an output location, and runs
each tool on the path between them:

```scala
supervise:
  Toolchain(jarEdges()).produce
    ( Deliverable.Emission(outputPath, classpath),
      Toolchain.Universe.Classfile,
      Artifact.Jar,
      destination,
      List(jarOptions.name(t"app.jar")),
      List(EntryPoint(fqcn"com.example.Main")) )
```

Each universe reaches its own set of application formats:

```tabular
column  From
column  Format
column  Artifact
row  any universe  `Library`  unlinked output, packaged for downstream assembly
row  `Toolchain.Universe.Classfile`  `Artifact.Jar`  an executable JAR
row  `Toolchain.Universe.Classfile`  `Shrunk.Jar`  an executable JAR of only what its entry point reaches
row  `Toolchain.Universe.Classfile`  `Dex`  an archive of Dalvik bytecode
row  `Toolchain.Universe.Classfile`  `Apk`  a complete, signed and aligned Android package
row  `Toolchain.Universe.Classfile`  `Xeq`  a bundle runnable straight from a shell
row  `Toolchain.Universe.Sjsir`  `Js`  an ECMAScript module, a CommonJS module or a plain script
row  `Toolchain.Universe.Sjsir`  `Wasm`  a WebAssembly module with JavaScript glue
row  `Toolchain.Universe.Sjsir`  `Wasi`  a standalone component at a stated WASI generation
row  `Toolchain.Universe.Sjsir`  `OciImage`  that component, wrapped as an OCI artifact
row  `Toolchain.Universe.Nir`  `Artifact.Binary`  a native executable for one target triple
```

The module system of a `Js` node is part of its identity, as the target triple is part of a
binary's.

A format several edges away needs no special handling. An `Apk` runs dexing and then packaging,
and an `OciImage` links the component and then wraps it, because those are the paths. A build
which cannot reach a format says so, with a `NoPath` naming the two formats, and does not fail
part of the way through. A setting which configures nothing on the path is rejected before any
tool runs.

An edge whose tool has prerequisites comes from a provider which demands evidence of them, so an
edge whose tooling is absent cannot be built. `sjsEdges.wasi()` needs a probed `WasiToolchain`
and a `Wasi.World`, and `nativeEdges()` probes for `clang`.

The identity of a format is its kind, which is a source, an intermediate representation or an
application, and its `id`. Wherever a parameter changes what a user receives, it is part of the
`id`, and each parameterization is a distinct node: the module system a JavaScript host imports
through, the WASI generation an artifact's ABI follows, the target triple a binary runs on, the
delivery mode of a bundle. A binary for `Triple.Arm64MacOs` is as distinct from one for
`Triple.X64Linux` as a JAR is from a JavaScript bundle. That they share a linker does not make
them interchangeable.

The set of nodes is open. `Artifact`, `Toolchain.Tool` and `Toolchain.Edge` are ordinary public
types, so an edge registered for a format which these libraries have never heard of extends the
graph. A format can be declared as data, by its kind and name, which is how a registry read at
runtime declares one:

```scala fuel
typecheck
##
val proto = Artifact.source(t"proto")
val descriptor = Artifact(Artifact.Kind.Ir, t"descriptor")
```

A declared format is the same node as the built-in format of its kind and name, so
`Artifact.ir(t"classfile")` reaches every edge registered for `Toolchain.Universe.Classfile`.

### Deliverables and paths

The value which flows along a path is a `Deliverable`, and its case says where in the graph it
belongs:

```tabular
column  Case
column  Holds
column  Belongs at
row  `Deliverable.Sources`  sources  a source node
row  `Deliverable.Emission`  an output directory and the classpath it was compiled against  an intermediate representation
row  `Deliverable.Product`  a linked or packaged file  an application format
```

The path itself can be asked for directly, which is how a tool reports what it is about to run:

```scala
val steps = Toolchain(jarEdges(), dexEdges(), apkEdges()).path(Toolchain.Universe.Classfile, Apk).map(_.target.id)
```

Here `steps` is `List(t"dex", t"apk")`. The path is the *unique shortest* one. Where none
exists, `path` raises `NoPath`. Where two are equally short, it raises `AmbiguousPath`, which is
resolved by producing an intermediate format explicitly in a separate step, and not by a
tie-break the caller cannot see. Assembly is checked as strictly. `Toolchain` rejects a
duplicate edge between the same pair of formats, and rejects a cycle.

Each intermediate product on a path of several stages is written below the destination, under
the `id` of its format, and the final product is written to the destination itself. An APK,
whose path runs `Classfile → Dex → Apk`, therefore dexes into `dex/` and packages from there.
Nothing about that sequence is written into the APK tool.

A staging rig must fold its own running classpath into the JARs it produces. It pairs
`Bundler.applicationClasspath`, which is the classpath of the running application, introspected
from the classloader which loaded it, with its compiled output:

```scala
def stage(out: Path on Local, uuid: Uuid, executor: Fqcn)(using Monitor): Path on Local =
  Toolchain(jarEdges()).produce
    ( Deliverable.Emission(out, Bundler.applicationClasspath),
      Toolchain.Universe.Classfile,
      Artifact.Jar,
      out,
      List(jarOptions.name(t"$uuid.jar")),
      List(EntryPoint(executor)) )
```

### Settings

A tool is configured by `Setting`s. A setting is addressed to the formats whose production it
configures, and not to a tool directly. `produce` applies each setting, in order, to every edge
on the path whose target it applies to. A setting which matches no format on the path raises
`InapplicableSetting` before any tool runs.

Addressing settings to formats lets one setting configure several stages. An Android API level
is a property of the application, but it governs both how D8 desugars and what the manifest
declares. So `apkOptions.minApi` applies to `Dex` and `Apk` alike, and dispatches to the
configuration type of each node. The other groups of settings are:

```tabular
column  Settings
column  Configure
column  Apply to
row  `linkerOptions.checkIr`, `sourceMaps`, `esVersion.*`, `optimize.*`  the Scala.js linker  every format the Scala.js linker produces
row  `nativeOptions.gc.*`  the garbage collector  native binaries
row  `nativeOptions.mode.*`  the build mode  native binaries
row  `nativeOptions.lto.*`  link-time optimization  native binaries
```

Entry points are ambient along the whole path in the same way, and each tool applies or ignores
them as its format demands:

```tabular
column  Format
column  Entry points
row  `Artifact.Jar`  at most one, recorded as its `Main-Class`
row  `Shrunk`  any number, each a root of what is kept
row  `Shrunk.Jar`  at most one, recorded as its `Main-Class`
row  `Artifact.Binary`  exactly one
row  `Apk`  exactly one
row  `Js`, `Wasm`, `Wasi`  any number, each run as a module initializer
row  `Library`, `Dex`  ignored, since neither records an entry point
```

### Shrinking

An executable JAR made through `jarEdges` holds the whole classpath: every class of every
library, whether or not the application can reach it. `shrinkEdges` adds a path which holds only
what it can. `Shrunk` is a closed world of classfiles, the classes which the entry points reach
and no others, and `Shrunk.Jar` is an executable JAR of one:

```scala
supervise:
  Toolchain(shrinkEdges(compiler)).produce
    ( Deliverable.Emission(outputPath, classpath),
      Toolchain.Universe.Classfile,
      Shrunk.Jar,
      destination,
      List(shrinkOptions.name(t"app.jar")),
      List(EntryPoint(fqcn"com.example.Main")) )
```

The path is `Classfile → Shrunk → Shrunk.Jar`, so the closed world is written below the
destination, under `shrunk/`, and the JAR is packaged from there. `shrinkEdges` takes the
`Scalac` which compiled the classes, because it compiles them again.

A tool which shrinks bytecode must be told about everything the compiler generated: the
forwarders a class has for a trait's methods, the bridges, the fields behind a lazy value, the
static side of an object. Shrinking here is done earlier, on the TASTy which the compiler wrote
beside each class. The classes this compiler compiled are recompiled from it, and the members
nothing reaches are taken out after inlining and before the phases which generate any of that,
so none of it is generated for a member which is not kept. A unit which nothing reaches is
never read, and the macros in it never run.

Three kinds of class make up the closed world:

```tabular
column  Class
column  Treatment
row  compiled by this compiler, and reached  recompiled from its TASTy, with only the members which are reached
row  compiled by this compiler, and named only as a type  written as a shell: a name, its flags and its parents
row  any other: Java, Kotlin, the standard library  copied as it is, if bytecode which is kept refers to it
```

The standard library, and any other library of Scala, is taken a class at a time. A library
with no TASTy is taken whole as soon as one class of it is reached, since such a library may
load its own classes by name, which no reference in bytecode shows.

What the analysis cannot see is what is reached by reflection, and it is told with settings:

```tabular
column  Setting
column  Effect
row  `shrinkOptions.keep(pattern)`  a class which matches is kept with every member
row  `shrinkOptions.pin(pattern)`  a unit whose top-level class matches is copied as it is, with all it refers to
row  `shrinkOptions.services(false)`  the implementations which `META-INF/services` files name are no longer entry points
row  `shrinkOptions.fine(true)`  a library with no TASTy is taken a class at a time too
row  `shrinkOptions.name(name)`  the filename of the JAR
```

In a pattern, `*` stands for part of a name and `**` for any number of packages, so
`com.example.plugins.**` matches every class beneath that package. A class named in a literal
`Class.forName` call which is reached is kept without being asked for, and so is a member
called through a structural type, by its name.

Outside a toolchain, a `Shrink` does the same to any classpath, and reports what it did:

```scala
val report = Shrink(keep = List(t"com.example.plugins.**"))(classpath, List(fqcn"com.example.Main"), destination)
```

Here `report.kept` is the number of classes in the closed world and `report.classes` the number
on the classpath, `report.read` is the number of units which were recompiled of the
`report.units` which could have been, and `report.why(fqcn"scala.Option")` is the chain of
classes, each referring to the one before, which led to a class being kept.

A closed world is checked before it is written. A reference from anything kept to a member
which was removed is found twice over, in the compiler's trees before any bytecode is generated
and in the bytecode afterwards, and raises a `Shrink.Error` naming both ends; what would have
been a `NoSuchMethodError` when the application ran is an error when it is built. A unit which
cannot be recompiled is pinned, and `report.notes` says why.

What reflection sees of a class is changed by shrinking it, as it must be. A class which has
lost members has another default `serialVersionUID`, so a class whose instances one build
writes and another reads should be given one with `@SerialVersionUID`; within one closed world,
serialization is unaffected. The classes and methods which reflection lists are those which
were kept, and a generic signature may name a class which was not.

Two things are beyond it. Code which is compiled at runtime, by a staging compiler, needs the
TASTy of everything it refers to, which a closed world does not hold, so the classes it uses
must be pinned and their TASTy supplied apart. And the recompilation runs with one set of
options for the whole classpath: Soundness's own, with those of the `Scalac` added, though
whether each unit was capture-checked is read from its TASTy.

### WASI components

A WASI component is a `Wasi(Wasi.Version.Wasip2)`: a component-model `*.wasm` whose imports and
exports are described by WIT. It has two prerequisites beyond the linker, and the provider of
the edge demands both, so an edge without them cannot be constructed. A `WasiToolchain` is
evidence that the native tools which the link shells out to, `wasm-tools` and the scala-wasm
fork of `wit-bindgen`, are present, and is obtained only through the probing constructor
`WasiToolchain()`. A `Wasi.World` names the directory of WIT packages and the world to link
against:

```scala
def component(witDirectory: Path on Local, emission: Deliverable, destination: Path on Local)
:   Path on Local =
  given WasiToolchain = WasiToolchain()
  given Wasi.World = Wasi.World(witDirectory, t"my-world")

  supervise:
    Toolchain(sjsEdges(), List(sjsEdges.wasi()), ociEdges())
    . produce(emission, Toolchain.Universe.Sjsir, OciImage, destination)
```

WASI generations are separate nodes, because they determine the ABI of an artifact:

```tabular
column  Generation
column  Interface
column  Producible
row  `Wasi.Version.Wasip1`  a flat, libc-style syscall interface on core modules  no
row  `Wasi.Version.Wasip2`  the component model  yes
row  `Wasi.Version.Wasip3`  the component model with native asynchrony  no
```

Asking for a generation with no edge which produces it raises `NoPath`, and does not silently
produce something else.

Wrapping a component as an OCI artifact is a further edge, `Wasi(Wasip2) → OciImage`, and not
something the component link knows about. The path composes the two. `Js(module)` and `Wasm`
need no native tooling at all, since the linker is an ordinary JVM library.

### Native binaries

The native edges shell out to `clang` and `clang++`. `nativeEdges` probes for them once, and
raises `Toolchain.Error` if either is missing. It takes the triples to target, and defaults to
the build host's own:

```scala
def binary(emission: Deliverable, destination: Path on Local): Path on Local = supervise:
  Toolchain(nativeEdges(Toolchain.Triple.Arm64MacOs, Toolchain.Triple.X64Linux)).produce
    ( emission,
      Toolchain.Universe.Nir,
      Artifact.Binary(Toolchain.Triple.X64Linux),
      destination,
      List(nativeOptions.mode.releaseFast, nativeOptions.gc.commix),
      List(EntryPoint(fqcn"com.example.Main")) )
```

Each triple is its own node, rendered as an LLVM target triple such as `aarch64-apple-darwin` or
`x86_64-unknown-linux-gnu`. A target other than the build host needs a C toolchain which can
cross-compile to it.

### Other languages

`Javac` compiles Java sources through the same shape of API. A tool which orchestrates
compilation does not change idiom from one language to another, and a mixed Scala and Java
application links into one artifact.

`Kotlinc` does the same for Kotlin. It is parameterized by the language version it targets, and
its options, such as `-Werror`, `-jvm-target` and explicit API mode, are under `kotlincOptions`
and checked against the version in the same way:

```scala
def kotlin(kotlinSource: Text, out: Path on Local): Compiler.Result = supervise:
  val kotlinc = Kotlinc[2.4](List(kotlincOptions.warnings.asErrors, kotlincOptions.jvmTarget(17)))
  val process = kotlinc(classpath)(Map(t"demo/Greeting.kt" -> kotlinSource), out)
  process.complete()
```

The Kotlin compiler reads its sources from disk, so they are written to a scratch directory,
which is removed when the compilation ends. A diagnostic still names the source as it was given,
not the file it was written to. The Kotlin standard library is never implied. Like every other
classpath entry, it is supplied explicitly. The output is classfiles, linkable as any classfile
artifact, including a `Dex` or an `Apk`.

As with the Scala compiler behind `Scalac`, the Kotlin compiler itself is a compile-only
dependency. A tool which drives it puts `kotlin-compiler-embeddable` on its own runtime
classpath, and chooses the version it wants to drive rather than inheriting one.

Calling *into* a compiled Kotlin library needs no compilation at all. Its declarations are read
from its classfiles, as [foreign interoperability](foreign-interop.md) describes.

### Related

- [Staging](staging.md) compiles quoted code with a `Scalac` and runs it elsewhere.
- [Classpath](classpath.md) describes the classpaths which a compilation reads and produces.
- [Packaging](packaging.md) describes the JAR files and other archives which a toolchain writes.
- [Graphs](graphs.md) describes the `Dag` which a `Toolchain` is.
- [Foreign interoperability](foreign-interop.md) calls into compiled Kotlin and other
  languages.
- [Concurrency](concurrency.md) describes `supervise`, which a compilation runs inside.
- [Containers](docker.md), [metaprogramming](metaprogramming.md) and [syntax highlighting](syntax-highlighting.md) use the compiler's output and model.
