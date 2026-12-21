# Total Foundations

Soundness promises that code does not fail surprisingly at runtime. The Java and Scala standard
libraries make no such promise. Their collections throw an exception for the head of an empty
list or a key that is missing, their input and output fail without saying so in a type, and any
of their values may be null. A library that reaches into them brings that behavior back, and one
such library is enough to spoil the promise for all the others, because a user cannot tell which
surfaces are sealed.

The standard libraries are therefore kept behind a single boundary. One library provides the
data structures, with total APIs, makes the mutation of an array something the compiler checks,
and puts that curated surface in scope everywhere, in place of the usual defaults. Every other
library is written against it. The theme is complete when the standard libraries are out of
sight everywhere else: in signatures, in stack traces, and in printed values.

## Collections of the platform's own

Soundness does not rely on a collection of the Java or Scala standard libraries, except at a
boundary. A boundary is a place where a value is handed to code that Soundness does not own, or
is received from it: an API of the JDK or of the compiler, a third-party library, a rival in a
benchmark. A collection crosses there through one bridge, which can be found by its name, and
nowhere else does a library hold, build or return a standard collection, in its signatures or in
its working storage.

Three conditions follow, and each is a commitment of this theme.

- **Every use is covered.** A library that needs a structure the platform lacks has nothing to
  use but a standard one, so the platform provides every kind its libraries need: linked and
  lazy lists, indexed sequences, growable buffers, maps and sets that are hashed, ordered by
  insertion or sorted, queues, and the specialized tables beneath them.
- **Nothing is lost in speed.** A collection of the platform's own is at least as fast as the
  standard collection it replaces, in each operation a library relies on, and a benchmark
  against that collection shows it. A structure that is slower is not finished, and it does not
  replace anything until it is not.
- **The highest standard of safety, in concurrent code above all.** An immutable collection is a
  pure value, which any number of threads may read. A mutable one is held exclusively, and the
  compiler checks that: it is filled by one owner, handed over whole, or frozen, without a copy,
  into its immutable form. A collection that several threads write to is not a different
  collection. It is the same exclusive one, inside a cell that lends it to one thread at a
  time, and capture checking keeps it from leaving the block it was lent to. The platform
  therefore needs no concurrent variant of each structure, and no library can be handed a
  mutable collection that another thread is still writing.

## Where it stands

The boundary exists, and every library compiles against it. The layer of forwarding methods
that let old code keep compiling during the move has been emptied and deleted.

The linked list, the lazy list, the indexed sequence, the map, the set and the map ordered by
insertion are the platform's own structures, and so are the mutable map, set and ordered map
that each of the last three is frozen from. A map made in one step is a flat table, with unboxed forms for
primitive keys and values, and a map whose keys are known in advance is read through a perfect
hash. A mutable map or set can be shared between threads in a cell which lends it under a lock.
The indexed sequence is a relaxed-radix vector, which keeps primitive elements unboxed. Its
mutable form, held exclusively, writes in place at either end and at any position, and is
frozen into the immutable one, or thawed from it, in constant time. None of the platform's
collections is a standard one underneath.

Inside the libraries the standard collections are still common as working storage. About two
hundred source files import a Scala collection directly, about a hundred and fifty use a
growable buffer of the Scala or Java libraries, some fifty name a Java collection, and nearly
forty a concurrent one. Loops that count an integer index are still common in the lowest
layers, where speed matters most.

## What comes next

The structures that are missing come first, because each new library that needs one adds to the
debt. The mutable form of the indexed sequence is the growable buffer, and it replaces the
standard buffers, which are the most numerous of the remaining uses (`core-7`). The sorted map and set
follow (`core-1`), and then the queue, the heap, the set of bits and the table held weakly
(`core-8`). A table keyed by identity is not among them: a `Registry` or a `Pool` is one when it
is given `identityEquality`. The queue is there now: `Queue` is a ring of the elements' own kind,
so it has two ends for nothing more, though no library yet needs the second. An exclusive
class holds one in a field, as the HTTP/2 machine holds the ids of its streams, unboxed. The
queues which are left are shared between threads and wait for the channel (`core-9`), or are
in classes which are not exclusive.

Concurrent code is next (`core-9`). The cell which lends a mutable map or set to one thread at a
time becomes one cell for any exclusive collection, and a channel carries values between tasks
where a blocking queue does today. With those, the concurrent collections of the standard
libraries have nothing left to do, and a lock-free table of the platform's own is written only
where a benchmark shows the lock to be the limit.

Each replacement is measured as it is made (`core-10`): every collection has a benchmark against
the standard collection it replaces, kept with each commit, and none is slower. With the
structures in place and measured, the remaining uses are removed (`core-3`), until a standard
collection appears only at a boundary. The answer for the mutable ones is safe mutability,
checked by the compiler, and not a retreat to immutable structures at any cost.

Indexing is the larger change (`core-4`). A loop over `0` to `length` is as fast as code gets, and
its index is only an integer, with nothing to tie it to the collection it reads. In the design
being rolled out, an index carries the identity of its collection in its type, so it can exist
only in range, and reading with it needs no check and cannot fail. Iteration goes through
inlined combinators that supply such indices and compile to the same loop. A plain integer still
works as an index, and returns an optional value.

Two longer goals close the theme. A stack trace, a printed value and a reported type name never
show a Java encoding (`core-5`): traces are already rewritten in the platform's own terms, and
what is missing is the test that proves no encoding survives. Last, the claim that no exported
operation is partial becomes a result and not an assertion (`core-6`): an automated audit shows
that nothing throws an exception it did not declare, and nothing returns null.
