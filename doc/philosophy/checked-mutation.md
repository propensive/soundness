# Checked Mutation

Changing a value in place is safe when only one reference can do it. Every hazard of
mutable state — a collection altered while it is being read, a buffer written by two
threads, a result that changes after it was returned — needs a second party who can see
the change. Separation checking lets the compiler prove that there is none, so a mutable
array, map builder or parser state is an ordinary, checked part of an API, and is the
structure of choice wherever it is faster than rebuilding.

The rule is mutation or sharing, and never both at once. A value with one writer may
change. A value with many holders may not, and is [immutable](immutability.md). Freezing
turns the first into the second.

## One writer

A reference to a mutable value is either *exclusive* or not. Any reference may read. Only
an exclusive one may write, and there is at most one of those at a time:

```scala fuel
parse
##
val ages = Array.allocate[Int](3)
ages(0) = 80
ages(1) = 48
ages(2) = 60
```

`Array.allocate` gives the array to the code which asked for it, and that code writes
through it directly, with no wrapper and no copy. What it may not do is let a second
writer exist. Handing the array to two tasks which both write to it is a compile error,
because each would see changes that the other made.

The same holds for every mutable type in the collection. A method which changes its
receiver is declared as an `update` method, and can be called only through an exclusive
reference. A `Topology` adds an edge that way, a Bloom filter an element, and a parser's
`Cursor` advances that way. A caller holding an ordinary reference can read all three and
alter none.

## Freezing

A value which has been filled is usually wanted by more than one party. `freeze` takes
the exclusive reference and gives back an immutable one to the same object:

```scala fuel
parse
##
val frozen = Array.freeze(ages)
ages(0) = 81    // does not compile: `ages` was consumed on the line above
```

Nothing is copied. The array in `frozen` is the array that was filled, and it is immutable
because the only reference that could write to it has been given up. A frozen array is
therefore the same type with no writer, and a `Data` is exactly that for bytes.

Larger structures follow the same course. A `Topology` is edited in place while a graph
is assembled, and `Dag(topology)` consumes it to give an immutable graph which can never be
edited behind its holder's back. A Bloom filter is filled with `add` and frozen before it
is shared. The way back is `thaw`, which gives an exclusive *copy*, since the frozen
original may have other readers who must go on seeing it unchanged.

## Lending a builder

Often the mutable stage has no life of its own, and a block is enough to contain it:

```scala fuel
parse
##
val court = Map.build[Text, Int]: map =>
  map(t"Lear") = 80
  map(t"Kent") = 48
  map(t"Gloucester") = 60
```

`Map.build` lends the block a builder, and the builder cannot leave. Keeping a reference
to it for later does not compile. So when the block returns, its only writer is gone, and
`court` is an ordinary immutable `Map`, equal to any other with the same entries.
`Array.scribe`, `Text.build` and `Data.build` lend a writer in the same way, and most
values that are assembled from many parts are made by one of them.

## Why mutate

Because it is faster, often by a large factor, and no longer costs any safety.

```tabular
column  Work
column  Without mutation
column  With it
row  filling a map  a new tree for each entry  a flat table written in place
row  staging output bytes  a boxed element for each byte  a flat array of bytes
row  stepping through a source  a new cell for each element  an iterator which allocates nothing
row  reading input  a copy of each block  a window into the buffer itself
```

A map of five entries or more that is filled through `Map.build` is a flat hash table. It
builds between two and a half and seven times as fast as the persistent tree it replaced,
and reads five to six times as fast. The compression codecs stage their output in flat arrays of bytes
which their owner grows. The streaming kernel hands a parser a window into its buffer and
copies nothing, which is sound only because a `Stream` is exclusive, with one consumer.

Each of these was once written with immutable structures, or with mutable ones that the
compiler could not see. The first was slow and the second was a promise in a comment. The
design rule now is to choose the structure for the work. A value that is being built,
streamed or accumulated is mutable and has one owner. A value that is published is frozen.

## Scopes and shared cells

Two kinds of mutation are kept safe by something other than a single owner.

A **`Canvas`**, obtained by opening a [raster](/doc/soundness/modules/images.md) for writing, changes
pixels in place, because generating a large image one pixel-function call at a time is the
wrong shape for a drawing algorithm. The mutation is confined to the `open` block and
gated on the `Write` grant, and `snapshot` takes an independent copy for anything that
must outlive the block.

An **atomic cell** is the deliberate exception. The whole purpose of an `Atomic[Int]` or
an `Atomic.Ref[State]` is that two threads see one location, so no analysis of aliasing can
help and none is attempted. What replaces it is a different guarantee. The location is a
single machine word, and every operation on it is indivisible, so there is no intermediate
state for another thread to observe. The type does not promise that the mutation is
invisible. It promises that it cannot be caught half-done.

That is why the operations are named for the value they hand back. `count.ere(_ + 1)`
yields the value it displaced and `count.since(_ + 1)` the value it installed, so a caller
can tell whether it, and not somebody else, made the transition:

```scala fuel
parse
##
if !closed.ere(true) then shutdown()    // true only for the call that closed it
```

Shared cells are a low-level tool, used where concurrency is the subject: supervising
tasks, accumulating errors across a scope, and the hand-off rings beneath the streaming
kernel. They are not how a value is modeled.

## What it costs

**Ownership appears in signatures.** An exclusive array is an `Array[Int]^` and a frozen
one an `Array[Int]^{}`. A parameter that takes ownership is marked `consume`, and a method
that writes is an `update` method. This is syntax a reader must learn, and it spreads to
every signature the value passes through.

**Some familiar shapes are refused.** A `var` cannot hold an exclusive buffer, a closure
which captures one becomes exclusive itself, and two views of one mutable structure cannot
both write. Code that is correct but leans on aliasing must be reshaped before it
compiles, and about thirty test and benchmark modules are not yet separation-checked for that reason.

**The proof has a trusted core.** `freeze` is itself written with an escape from the
checker. It is sound because `consume` retires the writer, but that argument is made by
its author. Every such escape carries a tag naming its justification, and the number of
them in each file is counted and may only fall. The
[safety roadmap](../roadmap/safety.md) tracks them to zero.

The trade against immutability everywhere is a favorable one. The annotations are paid
once, by whoever writes the structure. The speed is had by every caller, and the
guarantee that no reference sees a change it did not make is the one immutability gave.

See [capture checking](capture-checking.md) for the analysis that proves a writer is
alone, [immutability](immutability.md) for the values that result, and
[zero cost](zero-cost.md) for why the proof leaves nothing behind at runtime.
