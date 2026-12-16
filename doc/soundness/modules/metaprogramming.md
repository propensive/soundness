## Metaprogramming

### About

Much of the machinery which runs at [compiletime] here rests on a small set of tools for writing
and debugging macros. They are available to any project which does the same:

```tabular
column  Tool
column  Does
row  `Term`, `Type`, `Symbol`  the terms, types and definitions of a program, as a macro reads and builds them
row  `every`  collects *all* the given instances of a type visible at a call site
row  `reify`  turns a type-level collection into a runtime value
row  `Syntax.name`  renders a type as it would be written under the caller's imports
row  `Introspect`  displays a macro expansion as an inspectable tree
row  `Classfile`  reads compiled bytecode back, for the rare work that must see what the compiler produced
```

Collecting every given is the mechanism behind pluggable configuration throughout these
libraries.

### On metaprogramming

Scala 3's macros are principled, and short of tools. They give a macro two views of a program: a
typed one, `Expr[Int]`, which can be spliced and not taken apart, and a structural one, a
`quotes.reflect.Term`, which can be taken apart and not spliced. Its author converts between them
by hand, stares at expansions with `println`, renders types with a `show` which ignores the
caller's imports, and cannot ask an innocent question, "which givens of this type are in scope?",
because implicit search answers with one given, or with an ambiguity. These gaps are generic, and
every macro project fills them again.

Here they are filled once. Macros which check code as it compiles are how much of
[safety by construction](../../philosophy/safety-by-construction.md) is achieved elsewhere.

Everything comes from the `soundness` package, and the second import lets the samples print
their results:

```scala
import soundness.*
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap
```

### Writing a macro

A macro is an inline method whose body splices a call to an ordinary method, its
*implementation*, which the compiler runs where the macro is called. The implementation takes
each argument as a `Term` and returns the `Term` to put in place of the call. A Shakespearean
sonnet is three quatrains and a couplet:

```scala fuel
typecheck
##
import scala.quoted.Quotes

def sonnetLines(quatrains: Term of Int): Macro[Int] = '{$quatrains*4 + 2}
```

A `Term of Int` is a term whose static type is `Int`. A quote, `'{…}`, is a `Term` wherever one
is expected, and inside it `$quatrains` splices the term as the `Int` it is. `Macro[Int]` is
what a macro gives: a term whose type is `Int` or narrower, made where the compiler's `Quotes`,
its context for the expansion, are at hand. An implementation declared with it needs no `using` clause: the
`Quotes` are in scope in its body, pass on to another implementation it calls, and are supplied
by the splice. The macro itself is written as Scala has it, and a quoted argument,
`'quatrains`, is a `Term`:

```scala fuel
parse
##
inline def sonnet(inline quatrains: Int): Int = ${sonnetLines('quatrains)}
```

A macro cannot be called in the source file which defines its implementation, so the samples
here define implementations, and are compiled without being expanded.

An implementation is ordinary code, and may do at compiletime what would otherwise wait for
runtime. `value` is the value of a term which is a constant, as an
[`Optional`](optional-values.md), and `Term(value)` is the term for a value the macro already
has:

```scala fuel
typecheck
##
def sonnetLength(quatrains: Term of Int): Macro[Int] =
  val general: Term of Int = '{$quatrains*4 + 2}
  quatrains.value.let(count => Term(count*4 + 2)).or(general)

def textTerm(text: Text)(using Quotes): Term of Text = '{${Term(text.s)}.tt}
```

`sonnet(3)` would then expand to the literal `14`, and `sonnet(stanzas)` to the arithmetic.
`textTerm` makes the term for a `Text` the macro has computed, and the samples below return
their findings with it. It is a helper, and not an implementation which a splice calls, so it
takes the `Quotes` in a `using` clause, as any method may.

### What `of` says

`of` is the infix type which says what a term is a term *of*: `Term of Int` is `Term` with its
type member `Topic` fixed as `Int`. How much a macro knows of a term's type is in its type:

```tabular
column  Type
column  Says
column  Spliced as
row  `Term of Int`  the term's static type is `Int`  an `Int`
row  `Term of (? <: Matchable)`  the term's static type is `Matchable`, or narrower  a `Matchable`
row  `Term`
  cell  nothing: the term need not even be a value
  cell
```

A term known by a bound is what a macro asks for when any subtype will do, and a term of a
narrower type is passed as one with no conversion:

```scala fuel
typecheck
##
def billed(player: Term of (? <: Matchable)): Macro[String] = '{Universal.toString($player)}
def billedNumber(number: Term of Int): Macro[String] = billed(number)
```

It is also how a macro takes a capability, a function or an array, since the type of each
carries a capture set, which the bound of a topic may have and a topic may not. What a
`Macro[String]` gives is known by a bound too: its body may give a term of a narrower type than
it declares, and a `Macro[String]` is a `Macro[Matchable]`. A parameter which takes another
macro's result is therefore declared `Term of (? <: String)`, and not `Term of String`. A
`(using Quotes)` clause remains for a helper, and for a method whose result is exactly a `Term
of String`.

A term which a macro builds from parts, not from a quote, is a bare `Term`. `narrow` gives it a
static type, which is checked: a term which does not have the type is an error in the macro,
reported where it is expanded.

```scala fuel
typecheck
##
def cueLength(cue: Term of String): Macro[Int] =
  Term.Apply(cue.select(t"length")).narrow[Int]
```

### Shapes and patterns

A term whose syntactic shape is known has a subtype of `Term`, and each shape is a pattern. The
argument of an inline method arrives wrapped in the `Term.Inlined` which inlining leaves, so
`uninlined` is applied to a term before it is matched. The import acknowledges that counting the
arguments walks a `List`:

```scala fuel
typecheck
##
import dysasymptotics.linearSize

def anatomy(term: Term of Int): Macro[Text] =
  val description: Text = term.uninlined match
    case Term.Apply(Term.Select(_, name), arguments*) => t"$name of ${arguments.size}"
    case Term.Select(_, name)                         => t"the member $name"
    case Term.Ident(name)                             => t"the name $name"
    case Term.Literal(value: Int)                     => t"the number $value"
    case _                                            => t"something else"

  textTerm(description)
```

The first case binds every argument at once, and `Term.Apply(function, argument)` matches an
application to exactly one. The same expressions construct a term: `Term.Apply(function,
arguments*)` is an application. The shapes met most often are these:

```tabular
column  Shape
column  Is
row  `Term.Apply(function, arguments*)`  a function applied to one clause of arguments
row  `Term.TypeApply(function, types*)`  a function applied to types
row  `Term.Select(qualifier, name)`  a member selected from a qualifier
row  `Term.Ident(name)`  a bare identifier
row  `Term.Literal(value)`  a literal constant
row  `Term.Typed(term, tpe)`  a term ascribed a type
row  `Term.Block(statements, result)`  a block
row  `Term.Lambda(parameters, body)`  a function literal
row  `Term.Match(scrutinee, cases)`  a `match`
row  `Term.If(condition, affirmative, negative)`  a conditional
```

A quote is a pattern too, as it is in Scala, and matches a `Term` directly: `case '{($left:
Int) + ($right: Int)} => '{$right + $left}`.

A `Type` works the same way. `Type[title]` is the type of a type parameter as a value, and its
shapes are `Type.Applied`, `Type.Constant`, `Type.Union`, `Type.Refinement`, `Type.Method` and
others:

```scala fuel
typecheck
##
def heading[title: Lucid]: Macro[Text] =
  val text: Text = Type[title].dealias match
    case Type.Constant(name: String)      => name.tt
    case Type.Applied(Type.Ref(name), _*) => name
    case Type.Ref(name)                   => name
    case other                            => halt(m"${other.show} has no name")

  textTerm(text)
```

For the [singleton type] `"Macbeth"`, the result is the title the type holds, and for
`List[Text]` it is `List`. Two types are compared with `<:<` and `=:=`, and `show` writes a type
with every name in full.

### The kind of a type

A type which has values, such as `Text`, differs from one which must be given arguments first,
such as `List`, in its _kind_. A `Type` may be of any kind, and `kind` says which, as a
`Kind`, whose shapes are patterns as a type's are:

```scala fuel
typecheck
##
def anatomy[topic <: AnyKind: Lucid]: Macro[Text] =
  val description: Text = Type[topic].kind match
    case kind@Kind.Constructor(_, _) => t"takes ${kind.arity} of ${kind.show}"
    case Kind.Proper(_, _)           => t"has values"
    case _                           => t"is not known"

  textTerm(description)
```

A `Kind.Proper` is the kind of a type which has values, written `*`. A
`Kind.Constructor` has `parameters` and a `result`, the kind of its application, and each
`Kind.Parameter` has a `name`, a `variance` and a `kind` of its own, the kind an argument
for it must be of: so `List` is shown as `[+A] =>> *`, `Function1` as `[-T1, +R] =>> *`, and
`trait Chorus[stage[_]]` as `[stage[_]] =>> *`. A `Kind.Indefinite` is the kind of a type
which is known only to be bounded by `AnyKind`.

`Type.Applied` makes an application without checking it. Whether it would be one which could be
written is asked first, with `applicable`: `Type[List].applicable(Type[Text])` is true, and
`Type[List].applicable(Type[Option])` is not, since `Option` has no values to be the elements of
a list. A kind `admits` a type which is of it, and one kind is `<:<` another when every type of
the first is of the second, as the kind of a covariant constructor is of an invariant one's.

### Symbols

A `Symbol` is a definition: a class, an object, a method, a field. A term or a type has one where
it refers to a definition, and not otherwise, so `symbol` gives an `Optional[Symbol]`. There is
no "no symbol" to test for, and a `Symbol` in hand always stands for something. What kind of
definition it is, is a subtype, matched as a pattern, and the pattern is tested of the
`Optional` directly:

```scala fuel
typecheck
##
def billing[role: Lucid]: Macro[Text] =
  val description: Text = Type[role].symbol.lay(t"nothing"):
    case Symbol.Class(symbol) => t"the class ${symbol.name}"
    case Symbol.Alias(symbol) => t"the alias ${symbol.name}"
    case symbol               => t"the definition ${symbol.name}"

  textTerm(description)
```

The kinds are `Symbol.Class`, `Symbol.Module` (an object), `Symbol.Method`, `Symbol.Field`,
`Symbol.Package`, `Symbol.Alias` and `Symbol.Abstract`, and each has the operations which make
sense of it. Only a class has `fields`:

```scala fuel
typecheck
##
def dramatisPersonae[company: Lucid]: Macro[List[Text]] =
  val symbol = Type[company].classSymbol.or(halt(m"${Type[company].show} is not a class"))
  if !symbol.caseClass then halt(m"${symbol.name} is not a case class")
  Term.list[Text](symbol.fields.map(field => textTerm(field.name)))
```

For a `case class Duel(challenger: Person, opponent: Person)`, the macro expands to the list of
`challenger` and `opponent`. What else a definition was declared to be is asked with an
adjective, such as `mutable`, `contextual`, `synthetic` or `deferred`, each a `Boolean`.

### Definitions and traversal

An inline argument which is spliced twice is evaluated twice. A macro which wants it evaluated
once defines a local `val`, and returns a block of the definition and the term which uses it.
`Definition` is not among the names `soundness` exports, so it is imported:

```scala fuel
typecheck
##
import gigantism.Definition

def reprise(verse: Term of Int): Macro[Int] =
  val once = Definition.Val(t"once", Type[Int], verse)
  val value: Term of Int = once.ref.narrow[Int]
  Term.Block(List(once), '{$value + $value}).narrow[Int]
```

`Definition.Val` takes a name, a type and a body, and its `ref` is the term which refers to the
new value. `Definition.Var`, `Definition.Given` and `Definition.Method` make the other kinds of
local definition. A new definition belongs to the place the macro is expanded, and whatever its
body defines becomes its own: there is no owner to pass.

Every term is a tree of smaller parts, and three operations look through one. `sweep` collects
what a partial function makes of each part it is defined for, `fold` carries a result through
every part, and `rewrite` replaces terms:

```scala fuel
typecheck
##
def quotations(term: Term of Any): Macro[List[Text]] =
  val found: List[Text] = term.sweep { case Term.Literal(text: String) => text.tt }
  Term.list[Text](found.map(textTerm(_)))

def entrances(term: Term of Any): Macro[Int] =
  val count = term.fold(0): (count, next) =>
    next match
      case Term.Ident(_) => count + 1
      case _             => count

  Term(count)

def louder(term: Term of Int): Macro[Int] =
  term.rewrite { case Term.Literal(value: Int) => Term(value + 1) }
```

Each visits a part before the parts it is made of, in the order they are written. A term which
`rewrite` replaces is not looked into, nor is its replacement. `children` gives the parts a term
is directly made of.

### Summoning

`Term.summon` finds the [given] instance of a type which is in scope where the macro is
expanded, and gives `Unset` where there is none:

```scala
case class Prompter(cue: Text)
```

```scala fuel
typecheck
##
def prompt: Macro[Text] =
  val prompter = Term.summon[Prompter].or(halt(m"there is no prompter in scope"))
  '{$prompter.cue}

def prompters: Macro[Int] = Term(List.size(Term.summonAll[Prompter]))
```

What is found is a `Term of (? <: Prompter)`: an instance of the type, whose own type is often
narrower. `Term.summonAll` finds every instance, in the order the compiler prefers them,
including those which are ambiguous with each other. It is what `every`, below, is made of.

A macro which wants to say *why* nothing was found uses `Term.search`, which takes the type as a
value. Where the search fails it leaves a `Term.Failure`, which carries the compiler's own
account:

```scala fuel
typecheck
##
def casting[role: Lucid]: Macro[Text] =
  val account: Text = Term.search(Type[role]) match
    case failure: Term.Failure => failure.explanation
    case found                 => found.show

  textTerm(account)
```

### Reporting errors

A macro which must fail does so with `halt`, which takes a `Message`. The compile errors of a
macro are therefore built from the same structured messages as [runtime errors](errors.md),
with their substitutions highlighted where the compiler's output supports it. `halt` has the
type `Nothing`, so it stands as the alternative to a value which is absent:

```scala fuel
typecheck
##
def acts(count: Term of Int): Macro[Int] =
  val number: Int = count.value.or(halt(m"the number of acts must be a literal", count.position))

  if number < 1 || number > 5
  then halt(m"a play has from one to five acts, not $number", count.position)
  else count
```

With a message alone, the error is reported at the call of the macro. The second argument is a
`Position`, a place in a source file, and the error is then underlined there: here, at the
argument. A term has a `position`, a symbol may have one, and `span` gives another range of the
same file by its offsets, which is how an [interpolator](interpolation.md) reports an error at
one character of its literal. `warn` takes the same arguments, and lets the expansion continue.

### Lucid types

A macro's type parameter is declared `[role: Lucid]`. A type is *lucid* where the macro can see
what it is: it exists as a value as the macro runs, so `Type[role]` gives it, and a quote may
mention it:

```scala fuel
typecheck
##
def vacancy[role: Lucid]: Macro[Option[role]] = '{Option.empty[role]}
```

The macro passes its own type parameter on, as `inline def understudy[role]: Option[role] =
${vacancy[role]}`. `Lucid[role]` is the compiler's own evidence, `scala.quoted.Type[role]`,
under a name which says what it means. A macro does not handle it: where it wants the type as a
value, it has `Type[role]`.

Code written against Scala's own API meets this vocabulary at its edges. An `Expr[Int]` is a
`Term of Int` by itself, or with `term`, and a `Term of Int` is an `Expr[Int]` with `expr`.
`Type(repr)` is the `Type` of a `quotes.reflect.TypeRepr`, and `repr` is the reverse. A file
which imports both `soundness.*` and `scala.quoted.*` cannot name `Type`, which is then
ambiguous, so macro code imports `scala.quoted.Quotes` alone.

### Every given in scope

Implicit search finds *the* [given]. `every` finds *all of them*. It is a compiletime search
which returns their list, and it includes instances which would be ambiguous against each
other:

```scala
case class Plugin(name: Text)

given alpha: Plugin = Plugin(t"alpha")
given beta: Plugin = Plugin(t"beta")
```

```scala fuel
run
##
every[Plugin].values.each(plugin => Out.println(plugin.name))
```

This inverts the usual flow of configuration. Instead of one value which names all the options,
each option is declared as a given where it applies, and the consumer collects whatever is in
scope. It is how [socket options](sockets.md) accumulate, how every [log sink](logging.md)
receives events, and how [terminal features](terminal.md) are switched on.

### Type-level values

A type parameter is to typechecking what an ordinary parameter is to execution: a way of passing
information to the place which will use it. Types are the poorer medium. Type-level operations
are far less expressive than those on values, and code written in them is harder to write and to
read. Macros close the gap. The logic is written as ordinary code over values, which happens to
*run* at compiletime. One thing is then missing: a way to carry a collection between the two
worlds.

The type-level collections do that. A macro which is parameterized by static data, such as a
list of names or a mapping, carries the data in a type, and *reifies* it to a runtime value:

```scala fuel
run
##
Out.println(reify[TypeList[("one", "two", "three")]].inspect)
Out.println(reify[TypeSet["yes" | "no" | "maybe"]].inspect)
```

Each runtime value has a type-level form:

```tabular
column  Value
column  Type-level form
row  an `Int`, `String`, `Double` or `Boolean`  its singleton type
row  a `List`  a `Tuple`, under `TypeList`
row  a `Set`  a union, under `TypeSet`
row  a `Map`  a tuple of pairs, under `TypeMap`
```

`reify` has a second form, which takes the `Lucid` evidence of a type rather than a static type
parameter, for use inside a macro implementation where the type is known only abstractly.
`reifyAs` fixes the type of the result where inference needs the help.

The data stays in the type system, where macros can inspect it, until the moment a value is
needed.

### Abstracting over containers

Many types are *containers* in the same sense. An [`Optional`](optional-values.md), an
`Attempt`, a [`Task`](concurrency.md) and a [collection](collections.md) all allow a value to be
put in, mapped over, and flat-mapped through. Writing an operation once over all of them needs
those capabilities as values, and not as methods which happen to share names.

`Functor` supplies `point`, which lifts a value into the container, and mapping. `Monad` adds
`bind`, which is `flatMap` under a name which does not collide with the method the container
already has. Instances are constructed for any type which provides the needed methods, so a
container written without any of this in mind takes part anyway.

Two operations follow at once, and are the reason this is worth having. `sequence` turns a
collection of containers inside out:

```scala fuel
run
##
Out.println(List[Option[Int]](Some(1), Some(2), Some(3)).sequence.inspect)
Out.println(List[Option[Int]](Some(1), None, Some(3)).sequence.inspect)
```

`traverse` maps a function which may fail over a collection, and gathers the results in one
container, not in a collection of containers. This is the shape of "parse all of these, and fail
if any of them fails":

```scala
def parseNumber(text: Text): Option[Int] = safely(text.as[Int]).let(Some(_)).or(None)
```

```scala fuel
run
##
Out.println(List(t"1", t"2", t"3").traverse(parseNumber).inspect)
Out.println(List(t"1", t"2", t"x").traverse(parseNumber).inspect)
```

Both work on any collection, and the result keeps the shape of the collection. A `List` of
`Option`s sequences to an `Option` of a `List`, and a `Set` to an `Option` of a `Set`.

### Types as source text

A type rendered in an error message or in generated code should read as the *user* would write
it, with their imports respected and infix syntax used where the type is infix. `Syntax.name`
does that, and covers the full grammar of types:

```scala fuel
run
##
Out.println(Syntax.name[Int | String & Double])
Out.println(Syntax.name[(text: Text) => text.type])
Out.println(Syntax.name[Addable by Int to Double])
```

Error messages from a macro built with it read as Scala, not as compiler internals.

### Inspecting expansions

`Introspect.syntax` captures the tree of an expression, as the compiler sees it, with its tags,
nodes and types. The result is a value which renders as a navigable diagram.
`Introspect.semantics` does the same for the flags and members of a symbol:

```scala
val x = 5

val tree = Introspect.syntax(true):
  1 + x
```

For a macro author, this replaces archaeology with `println` by a structured view of what an
expansion actually produced. Both work from *outside* a macro too, on any expression in ordinary
code, which makes them useful for answering questions about the language itself. Introspecting
`1 + x`, as above, shows an `Apply` of a `Select` over a `Literal` and an `Ident`. Doing the
same for a `val y: 5 = 5` shows a single `Literal`, because the [singleton type] let the
compiler fold the addition away.

Inside a macro, where a `Quotes` is available, the `syntax` and `semantics` extension methods do
the same for an `Expr`, which a `Term of Int` gives as its `expr`, or for a
`quotes.reflect.Symbol`. The result is colored through a `TastyPalette`, so it reads well at a
terminal.

### Down to bytecode

Occasionally the question is not what the compiler *typed*, but what it *emitted*: whether a
combinator inlines away, or what a hot path compiles to. A classfile parses into typed methods
and instructions, and each instruction carries the state of the operand stack, reconstructed.
Bytes which are not a classfile raise a `Classfile.Error`:

```scala
import classloaders.threadContextClassloader

val methods = safely(Classfile[Exit]).let(_.methods.map(_.name))
```

The `bytecode` of each method is its JVM instructions, with their stack states, ready to render.
A quoted expression can also be compiled and disassembled in one step. This is the foundation
for performance work which must verify what the optimizer did, and not assume it.

### Related

- [Staging](staging.md) runs quoted code in another environment.
- [Derivation](derivation.md) generates typeclass instances from the structure of a type.
- [Annotations](annotations.md) reads annotations without a macro.
- [Compiler](compiler.md) runs the Scala compiler as a library.
- [Classpath](classpath.md) describes the classloaders which a classfile is read through.
- [Interpolation](interpolation.md) and [records](records.md) are built with these tools.
