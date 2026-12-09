# Scale

A guarantee is worth having in proportion to how much code it covers. A rule that a
careful author can keep in one file is lost in a hundred, among ten authors, over five
years. Scala's types can state a constraint once and have it checked at every use,
throughout a project and across every library the project depends on, each time it is
built. That is what lets correctness survive growth: of a codebase, of a team, of a load,
and of the share of the code that a language model wrote.

## A constraint stated once is checked everywhere

Most of what makes a large program wrong is a disagreement between two places. A method
starts to fail in a new way, and its callers do not know. A case is added to an
enumeration, and a `match` in another module does not consider it. A value that was always
present becomes optional, and code three calls away still assumes it is there.

Each of these is a fact about one definition which must be respected at every use, and
here each is in a type:

```scala fuel
parse
##
enum Mood:
  case Merry, Melancholy, Jealous

def soliloquy(mood: Mood): Text raises Stage.Error
def understudy(player: Player): Optional[Player]
```

Adding a fourth `Mood` is reported at every `match` which does not handle it. Declaring a
second error on `soliloquy` stops every caller compiling until it has a response.
`understudy` cannot be used as a `Player` anywhere until its absence has been dealt with.
The author of the change does not need to know where those places are, or that they
exist.

## The compiler reads everything, every time

A person holds a small part of a program in mind, and reasons well about that part. The
compiler holds all of it. To check one line, it may consult a type defined in another
library, a contextual value declared in a companion object far away, the errors raised by
a method four calls down, and the capabilities captured by a function that was passed in.
None of these need be visible where the line is written.

It does this for the whole of a project on every build, and it does not tire as the
project grows. The 148 libraries of Soundness share one namespace in which every public
name means one thing, and every [signature is honest](honest-signatures.md) about what it
needs. Those are properties of the whole, and only something that reads the whole can
maintain them.

## What a language model cannot see

A language model reasons about the text in front of it. It is good at that: it will
write a plausible method, in the idiom of the code around it, faster than a person. What
it does not have is the rest of the program. It has not read the module that defines the
type it is using. It does not know that a method it calls gained an error last week, or
that a name it has chosen is taken elsewhere, or that the value it was handed may be
absent. It fills those gaps with what is usual, and what is usual is sometimes wrong.

These are exactly the facts a compiler has. It brings into scope the scattered details
which decide whether a line is right, and reports a disagreement where it occurs, in terms
of the [error](expressive-errors.md) and the place. The division of work is a natural one.
The model proposes code from what it can see, the compiler checks it against everything
else, and the model corrects what is reported. Neither is asked to do what the other does
better.

The more of a program's meaning is in its types, the more of it this loop can check. A
codebase in which failure, absence, ownership and cost are all stated in signatures is one
that a model can extend without having read it all.

## Other kinds of growth

**More people.** A convention has to be taught, remembered and enforced in review. A type
is enforced without anybody being asked, so a team can grow without its rules eroding.

**More time.** Code outlives the memory of why it was written. What was in its author's
head is lost; what is in a signature is still checked ten years later.

**More load.** [Structured concurrency](structured-concurrency.md) keeps a thousand tasks
as orderly as one, and [checked mutation](checked-mutation.md) lets the fast structure be
used without a data race.

**More libraries.** [Decoupling](decoupling.md) means that adopting one library does not
bring the others with it, and unique [names](naming.md) mean that adopting all of them
causes no clash.

## What it costs

**Compile time grows with the program.** Checking everything takes longer than checking
nothing, and a large project waits for it. Incremental builds limit the cost, and do not
remove it.

**A change propagates.** A signature that gains an error, or a parameter that becomes
optional, must be answered wherever it is used. That is the purpose, and it still means
that a small change to a widely-used definition is a large edit. It is the kind of edit a
language model does well, given the list of places the compiler provides.

**Only what is stated is checked.** A constraint which lives in a comment, or in the
order in which methods happen to be called, scales no better here than anywhere else. The
discipline is to move such things into types, and that is work.

See [correctness](correctness.md) for what the checking establishes, and
[generated code](generated-code.md) for what it means when the author is a machine.
