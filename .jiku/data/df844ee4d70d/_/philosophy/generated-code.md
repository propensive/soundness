# Generated Code

A language model writes code faster than anyone can read it. What can be trusted about
that code is what the compiler has checked, and so the more a compiler checks, the more
of a program can be accepted without being read. The principles in these essays were
chosen to make programs correct. They also make a program which compiles a known
quantity, whoever wrote it.

## The problem with plausible code

A model produces what is likely, given what it has seen. Most of the time what is likely
is right. When it is wrong, it is wrong in a way that looks right: the code has the usual
shape, uses the usual names, and handles the usual case.

The mistakes are familiar ones. The failure that was not handled, because the example it
resembles did not handle it. The case that was not considered. The value assumed to be
present. The resource used after its scope ended. The loop that is quadratic because each
step calls something linear. A person makes these mistakes too, but a person makes them
slowly, and a reviewer has time to look.

Review does not scale to code produced at this rate, and tests check only the cases
somebody thought of. What scales is a check that is applied to every line, by something
that does not get tired or assume the code is probably fine.

## What a program that compiles is known to be

Each of these is a mistake a model makes readily, and none of them compiles:

```scala fuel
parse
##
val port = input.as[Int]             // nothing here handles a `Number.Error`
val first = players.head.name        // the head of a list may be absent
val count = players.size             // counting a `List` walks all of it
val lines = file.open[File]()(file.source[Text])   // the stream outlives the file
```

So a program that does compile carries guarantees which hold of all of it:

```tabular
column  Known of every line
column  Because
row  every failure is handled, or declared by the method that can cause it  [error handling](error-handling.md)
row  no value is used before its absence is dealt with  [optionality](optionality.md)
row  no literal URL, path, date or pattern is malformed  [safety by construction](safety-by-construction.md)
row  no resource is used outside the block that opened it  [capture checking](capture-checking.md)
row  no value is changed by two writers  [checked mutation](checked-mutation.md)
row  no task is left running when its scope ends  [structured concurrency](structured-concurrency.md)
row  no signature hides a requirement  [honest signatures](honest-signatures.md)
```

## Every case, and every input

Two guarantees matter most for generated code, because they concern what was left out,
and what was left out is what a reader is least likely to notice.

**Totality.** An operation is defined for every input it accepts. The `head` of a list
does not throw when the list is empty, and a lookup does not throw when the key is
missing: each returns a value which may be absent, or takes an input for which the answer
always exists. A model cannot call a partial operation by accident where none is offered.
See [total transitions](total-transitions.md).

**Exhaustivity.** A `match` on an enumeration or a sealed type is checked against all of
its cases, and one that omits a case is reported. This holds when the code is written and,
more usefully, when the type later gains a case: every `match` that has not considered it
is listed. A model which adds a state to a state machine is told each place that must now
handle it, including the places it never read.

Where partiality is meant, it is written down. A match which deliberately ignores cases
says `absolve`, and a call whose failure is deliberately left unhandled says `unsafely`.

## Slow by accident

Code can be correct and still be wrong for its purpose, by taking time that grows faster
than its author intended. Counting a linked list inside a loop over it is quadratic. So is
reading it by position. Such code is easy to write, passes its tests on small inputs, and
fails in production on large ones. A model writes it readily, since the slow form and the
fast form look alike.

An operation whose cost is worse than its name suggests is therefore not available until
the cost has been acknowledged:

```scala fuel
parse
##
import dysasymptotics.linearSize

val count = players.size
```

`size` on a `List` walks the whole list, and does not compile without the import, which
states in the source that the cost is known and accepted. Reading a list by position is
gated by `linearAccess`, and counting a lazy sequence which may never end by
`unboundedSize`. The fast operations need no acknowledgment, so the direct way to write
something is also the efficient way.

## What is left to read

A reviewer of generated code still has work to do, and it is a different and smaller
job.

**The places where a check was set aside.** Each has a name, and a search finds them all:
`unsafely`, `absolve`, an import from `dysasymptotics`, an import of
`strategies.throwUnsafely`. A change which adds none of these has added no unchecked
failure, no partial match and no unacknowledged cost. A change which adds one has said
where to look.

**The signatures.** Since a signature is honest about what an operation needs and how it
can fail, reading the signatures of what was added is reading its contract. The bodies
are checked against them.

**The intent.** No compiler knows what the program was for. Code can be total, safe and
fast, and compute the wrong thing: the wrong formula with the right units, the right
query against the wrong table. This is what a person must still judge, and what tests
are still for. With the mechanical errors removed, it is where the attention can go.

## Why this suits a model

A model corrects its work when it is told precisely what is wrong. A compile error does
that, at the line, in terms of the mistake: an error type with no handler, a case not
covered, a capability that would escape. Many [errors](expressive-errors.md) carry a
code, and the code has a page that explains the cause and the usual remedy. The model
reads it, changes the code and tries again, and the cycle needs nobody to supervise it.

A model also generalizes from what it has seen, so a library helps or hinders it by how
regular it is. One verb for one operation, the same preposition meaning the same thing in
every type, and one name for each concept mean that a correct guess in one library is a
correct guess in the next. See [small APIs](small-apis.md) and [naming](naming.md).

## What it costs

**The compiler is strict with a model as with a person.** A first attempt often fails to
compile, and several rounds may pass before it does. That is the check working, and it
costs time and tokens.

**A model has seen little of this code.** There is far more ordinary Scala in the world
than code written this way, so a model's first instinct is often the ordinary form, which
is rejected. The documentation is written to be read by models as well as people, and the
gap narrows only as it is read.

**A compiling program is not a correct one.** The guarantees above are about a class of
errors, and a large one. They say nothing about whether the program does what was wanted,
and the temptation to treat a green build as a finished review should be resisted.

See [correctness](correctness.md) for the conviction underneath, [scale](scale.md) for
why the compiler sees what a model cannot, and
[continuous migration](continuous-migration.md) for the upgrades this makes routine.
