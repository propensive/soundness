# Immutability

A value which is shared does not change. Once it is constructed, an immutable value stays
as it was, and any operation that would alter it returns a new value instead. That removes
whole categories of bug — aliasing surprises, data races, and changes felt at a distance —
and it makes the value safe to hand to any thread or scope without a defensive copy. Its
meaning is fixed at the moment it is created, and code running somewhere else cannot
invalidate it.

The guarantee underneath is that no reference observes a change it did not make.
Immutability is one of two ways to keep it. The other is to let a value change while the
compiler proves that it has a single writer, which is
[checked mutation](checked-mutation.md). The two do not compete. A value is built or
streamed under the second, and published under the first.

## Updating without mutating

The objection to immutability is always the same: changing one field deep inside a
structure means rebuilding every layer above it. That is true, and it is a problem of
syntax rather than of semantics — so Soundness solves it with syntax. A
[lens](/doc/soundness/modules/optics.md) takes the update written as an ordinary path assignment and
does the rebuilding:

```scala fuel
parse
##
case class Person(name: Text, age: Int)
case class Troupe(name: Text, players: List[Person])
case class Play(title: Text, troupe: Troupe)

play.lens(_.troupe.name = t"The Mechanicals")
```

The result is a new `Play`; the original is untouched and any other reference to it
still sees what it saw. Several updates apply together, and ones sharing a prefix
rebuild the shared structure once rather than once each:

```scala fuel
parse
##
play.lens
  ( _.troupe.players = Nil,
    _.troupe.name = t"The Mechanicals" )
```

The same syntax reaches through collections with `Each` and `Filter`, so "give every
player an age of thirty" is one expression rather than a rebuild written by hand.

## Sharing without copying

An immutable value needs no defensive copy, because there is nothing to defend against.
A `Data` handed to three threads is read by three threads; a parsed document held in a
cache cannot be altered by whoever fetched it; a configuration passed to a subsystem
cannot come back changed.

That is what makes structural sharing safe. A lens rebuilds only the spine it descends,
and every branch it did not touch is *the same object* in the old value and the new one.
Immutability is therefore what makes the rebuilding cheap: without it, sharing a
sub-structure between two values would be a bug.

Immutability is a fact about references, and needs no second family of types. A `Data` is
an array of bytes through which no reference can write, and the same holds for a frozen
array, a frozen Bloom filter and a `Dag`. Each was filled in place by its single owner and
then [frozen](checked-mutation.md), which gave up the right to write and copied nothing.

## Where a value should be immutable

The test is whether more than one party will hold the value.

**What crosses a boundary is immutable.** The result of a public method, a message sent to
another task, an entry in a cache and a field of a case class are all held by code which
the author cannot see. `Text`, `List`, `Map`, `Set`, `Data`, `Json` and every error are
immutable for that reason, and so is every collection a method returns.

**What is edited rarely is immutable.** A configuration that changes once an hour, or a
document with one field replaced, gains nothing from being written in place. A lens is
shorter, and the previous value remains available to whoever still holds it.

**What has a history is immutable.** An undo stack, a diff between two versions and a
terminal screen compared with the one before it all need the old value intact. With
immutable values, keeping it costs one reference.

## What it costs

Rebuilding is not free. A lens update allocates one object per level it descends, and a
collection grown one element at a time allocates at every step. For an occasional edit
that is negligible, because the allocations are young and short-lived. For a parser
filling a map of ten thousand entries, a codec staging its output or a loop accumulating a
result, it can be most of the running time.

Immutability was once the answer there too, because a mutable structure could not be made
safe, and the allocation was the price of safety. It no longer is. A structure that is
being filled has one owner, the compiler can prove that it does, and so it is filled in
place and frozen when it is complete. The immutable value is what the rest of the program
receives.

See [checked mutation](checked-mutation.md) for how a value is safely changed in place, and
[impossible states](impossible-states.md) for the related discipline on what a value may
be.
