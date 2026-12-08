# Why Soundness

Software should do what its author meant, stay easy to change, grow without coming apart,
run fast, and remain trustworthy when much of it is written by a machine. Each of these is
usually a matter of discipline: of careful authors, careful reviewers and a great many
tests. Here each is made the compiler's responsibility, so that it is a property of any
program that compiles, whoever or whatever wrote it.

These essays explain how. Each takes one principle of the design, shows what it rules
out, and says what it costs. They can be read in any order, and this page arranges them by
what a reader may want from their software.

## Reliable

A program that compiles is already right about a great deal.
[Correctness](correctness.md) is the end that every other principle serves, and it rests
on two rules. A type admits only valid values, so that an
[impossible state](impossible-states.md) cannot be written down. And every operation is
defined for every input it accepts, so that a [total transition](total-transitions.md)
never leaves a valid state for an invalid one.

The rest follows from holding to those two:

```tabular
column  What cannot happen
column  Because
row  a malformed URL, date or path in the source  literals are checked as the code compiles: [safety by construction](safety-by-construction.md)
row  a null, or a forgotten check for absence  absence is in the type: [optionality](optionality.md)
row  a failure that no signature admitted  errors are declared, and the caller chooses the response: [error handling](error-handling.md)
row  an error that says only that something went wrong  an error is a value which carries its cause: [expressive errors](expressive-errors.md)
row  a file read after it was closed  a capability cannot leave its block: [delimited scopes](delimited-scopes.md) and [capture checking](capture-checking.md)
row  a task that outlives the work that needed it  a scope owns its tasks: [structured concurrency](structured-concurrency.md)
row  a value changed behind its holder's back  what is shared is [immutable](immutability.md), and what changes has one writer: [checked mutation](checked-mutation.md)
```

## Maintainable

Code is read far more often than it is written, and changed by people who did not write
it. Four principles make it say what it does. A signature states everything an operation
needs and nothing it does not, which is an [honest signature](honest-signatures.md).
[Names](naming.md) are chosen to be read in place, and each means one thing everywhere.
One operation has one name, whatever type it applies to, which keeps an
[API small](small-apis.md). [Infix types](infix-types.md) let a type read as a phrase. The
aim of all four is that code reads as [elegant prose](elegant-prose.md) about its subject.

Five more govern how code is put together. [Direct style](direct-style.md) keeps a
program a sequence of ordinary steps, with its effects in the types and no wrappers around
its values. A [delimited scope](delimited-scopes.md) shows in the shape of the code where
a capability applies. [Declarative context](declarative-context.md) makes a choice of
behavior, such as a format or an error strategy, a matter of what is in scope.
[Composability](composability.md) means that parts combine without special cases, and
[decoupling](decoupling.md) that libraries cooperate without depending on one another.

## Scalable

A property that holds in one file is easy. The properties above hold across a whole
project, because the compiler checks every use of every definition on every build, however
many there are and however far apart. [Scale](scale.md) explains why that matters more as
a codebase, a team or a load grows, and why it is exactly the help that a language model
needs.

## Fast

Safety is paid for as the code compiles. The types that carry a guarantee are erased to
the bare values they describe, so checked code runs as fast as unchecked code would, which
is the principle of [zero cost](zero-cost.md). Where changing a value in place is faster
than rebuilding it, [checked mutation](checked-mutation.md) makes the fast structure the
safe one too.

## Free of legacy

A design that turns out to be wrong is replaced, in the next release, and nothing more is
built on it. That is affordable because every release carries instructions, written for a
language model, for moving a codebase onto it. Upgrading becomes routine, and
[continuous migration](continuous-migration.md) takes the place of compatibility kept for
its own sake.

## Trustworthy when a machine writes it

A language model writes plausible code quickly, and nobody can read all of it with care.
What can be relied upon is whatever the compiler has ruled out, and here that is most of
what goes wrong: an unhandled failure, a missed case, an absent value, an escaped
resource, an operation that is slow in a way its author did not intend.
[Generated code](generated-code.md) describes what a program which compiles is known to
be, and what is left for a person to check.

## What it costs

Every essay ends with its own account, and three costs are common to most of them.
Compiling takes longer, because the compiler is doing work that would otherwise be done by
tests, by review, or by users. There is a vocabulary to learn, and it is not the
vocabulary of the libraries a Scala programmer already knows. And the design depends on
features of the compiler which are new, some of them in a fork of it. The
[roadmap](../roadmap/index.md) says how far each of these has to go.
