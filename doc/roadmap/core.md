# Total Foundations

Soundness promises that code does not fail surprisingly at runtime. The Java and Scala standard
libraries make no such promise. Their collections throw an exception for the head of an empty
list or a key that is missing, their input and output fail without saying so in a type, and any
of their values may be null. A library that reaches into them brings that behavior back, and one
such library is enough to spoil the promise for all the others, because a user cannot tell which
surfaces are sealed.

The standard libraries are therefore kept behind a single boundary. One library wraps their data
structures in total APIs, makes the mutation of an array something the compiler checks, and puts
that curated surface in scope everywhere, in place of the usual defaults. Every other library is
written against it. The theme is complete when the standard libraries are out of sight
everywhere else: in signatures, in stack traces, and in printed values.

## Where it stands

The boundary exists, and every library compiles against it. The layer of forwarding methods
that let old code keep compiling during the move has been emptied and deleted. About two hundred
source files still import a Scala collection directly, and half of those want a mutable one.
Loops that count an integer index are still common in the lowest layers, where speed matters
most.

## What comes next

The sorted and ordered collections come first (`core-1`). A library that needs a sorted map has
nothing to use but the standard one, and each new library that does so adds to the debt. With
those in place, the remaining direct imports can be removed (`core-3`). The answer for the
mutable ones is safe mutability, checked by the compiler, and not a retreat to immutable
structures at any cost.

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
