# Capabilities, Effects and the Compiler

A signature is only as honest as its enforcement. Three mechanisms make Soundness signatures
honest. Capture checking tracks what a value can reach, so a resource cannot outlive the scope
that opened it. Separation checking permits mutation only where no other reference can observe
it. Declared errors put every way an operation can fail into its type. A program that compiles
under all three has no use-after-close, no data race on shared state, and no unexpected
exception.

These checks are recent additions to Scala, and they are demanding. Where the checker cannot yet
follow a correct program, the code overrules it by hand with an escape, and every escape is a
place where the guarantee rests on a person and not on a proof. The count of escapes is this
theme's measure, and its end state is zero.

## Proscala

The compiler is part of the platform. Proscala is Scala 3 with about a hundred patches, kept as
patches so that they can be applied to each new version of Scala as it appears. Most of them fix
defects and crashes in capture checking, found by compiling Soundness. Others add what a
platform for correct software needs: output that is identical whatever the order of compilation
or the directory it runs in, error messages with stable codes, diagnostics in a structured form
that tools can read, and support for the WebAssembly component model. Anything that changes
behavior is opt-in.

Proscala follows Scala closely. It is released for every Scala version from 3.9, and Soundness
builds on the newest line. The freedom to fix the checker when a correct program is rejected is
what makes an end state of zero escapes reachable. One constraint bounds it: a library compiled
with Proscala stays usable from a project compiled with mainline Scala.

## Where it stands

Every library is separation-checked, and about thirty tests and benchmarks opt out, each with a stated
reason. Every escape in the libraries carries a tag naming its cause, and the build refuses a
new one in any file. Error handlers are shared capabilities, which removed the largest single
cause of escapes, and no test suite needs one to drive its harness. Flare counts every unsafe
construct in the sources and records the count with each commit, so the trend is part of the
repository's history.

## What comes next

The most numerous escape hides a mutable field from the checker (`safety-1`). The remedy is known
and mostly mechanical: the class declares itself mutable, its mutating methods say so, and its
users hold it exclusively. It is applied one class at a time, because each change reaches the
class's callers.

Other escapes wait on the compiler. Each known limitation has a small reproduction, run against
the current compiler, with a recorded verdict (`safety-3`), and this list is the queue for work
on Proscala. The largest entry is a by-name parameter that cannot be named in a capture set
(`safety-10`), which forces a seal wherever a codec is derived recursively.

The recipes for writing checked code are scattered through a long log of decisions. They become
a published standard (`safety-12`): which kind of capability a type should be, how to write a
contextual instance that captures honestly, and what a test may do. The census of unsafe
constructs is recorded at each release and replaces the separate counts kept today
(`safety-7`).

With those done, the remaining escapes are removed (`safety-4`), and no component opts out of
separation checking (`safety-6`). The compatibility of published libraries with mainline Scala
becomes a continuous test, and the cost of moving the patches to each new Scala release is
measured and published (`safety-5`).
