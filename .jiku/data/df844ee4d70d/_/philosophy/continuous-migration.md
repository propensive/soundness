# Continuous Migration

A design that proves to be wrong is replaced at once, and the code that used it is moved
to its replacement. Nothing is kept because changing it would be expensive, since
changing it is not expensive: every release carries instructions, written for a language
model to apply, for bringing a codebase up to date. Upgrading becomes routine, continuous,
cheap and familiar, and that removes the reason legacy exists.

## What legacy is

Legacy is a design that is known to be wrong and is kept anyway. It is kept because code
depends on it, and rewriting that code by hand costs more than living with the mistake.
The usual answers are all ways of living with it: a deprecated method beside its
replacement, a compatibility layer, a major version that users put off adopting for
years.

The cost compounds. While the old design stands, new code is written against it, and each
line raises the price of ever removing it. A project in this position is investing in
something it has already decided against. The mistake is small on the day it is noticed,
and it is the years of building on top of it that make it permanent.

Stability is the name given to this arrangement, and it has a real purpose: it protects
users from work. But it protects them by fixing every decision at the moment it was made,
including the ones that were wrong.

## What changed

The work of an upgrade is mostly mechanical. A name moved, a parameter was added, a
method now declares an error, two types were merged. A person finds this tedious and does
it slowly, which is why upgrades were expensive. A language model does it quickly and
does not find it tedious, provided that it is told exactly what changed.

So each release says exactly what changed. Every change that a user of a library could
observe has an entry in that release's migration notes: a rename with the old and new
names in full, a moved definition, a changed signature, a removed method, a default or a
behavior which is now different. The notes are written for a model and not for a person.
They are dense, precise and complete, and they say what changed while leaving the model
to work out how a particular codebase should adapt.

An upgrade is then one instruction. To move a project from one release to a later one, a
model reads the notes of each release between them, in order, and applies them. The
compiler checks the result, since a rename which was missed does not compile, and what
the compiler reports goes back to the model.

## What it makes possible

**A wrong design does not accumulate.** When a better or safer design is found, it
replaces the old one in the next release, and the old one is deleted. Nobody writes new
code against a design that has been superseded, because it is no longer there.

**Small steps, taken often.** Releases are frequent, so each brings a few changes, and
applying a few changes is easy to do and easy to review. The long-postponed upgrade,
which is dangerous because it is large, does not arise.

**One way to do each thing.** A library which never removes anything gathers several ways
to do each task, and its users must learn which is current. Here the superseded way is
gone, which is part of what keeps an [API small](small-apis.md) and its
[names](naming.md) unique.

**Corrections reach users.** A fix to a signature that was not
[honest](honest-signatures.md), or to an operation that was not
[total](total-transitions.md), is a breaking change. In a project that cannot break its
users, such a fix waits, sometimes forever. Here it ships.

## The discipline it requires

The arrangement holds only if the notes are complete, so completeness is enforced where
it can be. By rule, a change that a user could observe is merged with its entry. A release
cannot be made without its notes, and the notes of one release cannot be left under
another's name. A released file is corrected if it is found to be wrong, and otherwise
left alone.

The notes are also only as good as their precision. "The parser API was reworked" is of
no use to a model. An entry names the old definition and the new one in full, states the
change in meaning where there is one, and gives the adaptation where it cannot be worked
out from the change itself.

## What it costs

**Users must upgrade, and keep upgrading.** There is no long-lived old version to stay
on. A project that falls many releases behind has many sets of notes to apply, and
although each is mechanical, the total is not nothing.

**It depends on a capable model.** The notes assume a reader which can understand a
precise description and apply it across a codebase. A team that upgrades by hand gets the
same information, and less benefit from it.

**The compiler finds what breaks, and not what silently changes.** A rename that was
missed fails to compile. A changed default does not. Such changes are the ones the notes
must describe most carefully, and the ones a reviewer should read.

**Published examples go stale.** A blog post or an answer written against an old release
may no longer compile. The documentation is rebuilt and checked at every release; the
rest of the internet is not.

See [scale](scale.md) for why the compiler makes a mechanical change safe to apply
everywhere, and [generated code](generated-code.md) for the trust this places in a model.
