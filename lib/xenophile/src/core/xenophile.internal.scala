                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                                   ╭───╮                                          ┃
┃                                                   │   │                                          ┃
┃                                                   │   │                                          ┃
┃   ╭───────╮╭─────────╮╭───╮ ╭───╮╭───╮╌────╮╭────╌┤   │╭───╮╌────╮╭────────╮╭───────╮╭───────╮   ┃
┃   │   ╭───╯│   ╭─╮   ││   │ │   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮  ││   ╭───╯│   ╭───╯   ┃
┃   │   ╰───╮│   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╰─╯  ││   ╰───╮│   ╰───╮   ┃
┃   ╰───╮   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╭────╯╰───╮   │╰───╮   │   ┃
┃   ╭───╯   ││   ╰─╯   ││   ╰─╯   ││   │ │   ││   ╰─╯   ││   │ │   ││   ╰────╮╭───╯   │╭───╯   │   ┃
┃   ╰───────╯╰─────────╯╰────╌╰───╯╰───╯ ╰───╯╰────╌╰───╯╰───╯ ╰───╯╰────────╯╰───────╯╰───────╯   ┃
┃                                                                                                  ┃
┃    Soundness, version 0.64.0.                                                                    ┃
┃    © Copyright 2021-25 Jon Pretty, Propensive OÜ.                                                ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://soundness.dev/                                                                    ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package xenophile

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

object Xenophile:

  // What a type member of an ecosystem is declared as: the type it is an alias of, or its upper
  // bound.
  private def declared(origin: Type, name: Text)(using Quotes): Optional[Type] =
    origin.symbol.let(_.typeMember(name)).let: member =>
      origin.memberType(member) match
        case Type.Bounds(_, upper) => upper
        case other                 => other

  // Resolves the grammar for a source language by reading the `Grammar` type member of its
  // `Ecosystem` — the singleton type of a `Dialect` object — and loading that object reflectively
  // at compile time. This keeps `core` free of any dependency on the ecosystems (sibling modules).
  private def dialectFor(origin: Type)(using Quotes): Dialect =
    val dialectType = declared(origin, t"Grammar").or:
      halt(m"the source language does not define a `Grammar`")

    // The symbol's full name is `$`-suffixed for a module, but dots separate owners, so a *nested*
    // grammar object reads `Outer$.Inner$` where the JVM binary name is `Outer$Inner$`; the
    // singleton is the static `MODULE$` field. `Class.forName/1` uses the macro's own classloader.
    val className =
      dialectType.symbol.lay("")(_.fullName.s).replaceAll("\\$\\.", "\\$").nn

    harmlessly
      ( Universal.cast[Dialect](Class.forName(className).nn.getField("MODULE$").nn.get(null).nn) )

    . or(halt(m"could not load the grammar for the foreign source language"))

  // Resolves the emission backend for a source language by reading the `Emission` member of its
  // `Ecosystem` — the fully-qualified names of `Materializer` objects — and loading the first that
  // is on the classpath. The reflective step is `dialectFor`'s, and for the same reason: `core`
  // must reach a backend it cannot depend on. Only the name differs, because a *type* would make
  // the ecosystem depend on the backend, and `xenophile.wasm` already depends on `xenophile.wit`.
  //
  // "The first that is on the classpath" is what makes the choice the build's. The C ecosystem
  // names two — Panama for the JVM, `CFuncPtr` for Scala Native — and no real classpath carries
  // both: `enigmatic.openssl` compiles one unchanged source both ways purely by swapping
  // `xenophile.native` for `xenophile.scalanative` in its `nativeModuleDeps`.
  private def materializerFor(origin: Type)(using Quotes): Materializer =
    // A union of candidates flattens to a list; a single candidate is a list of one.
    def candidates(tpe: Type): Seq[Text] = tpe.dealias match
      case Type.Union(left, right)     => candidates(left) ++ candidates(right)
      case Type.Constant(name: String) => Seq(name.tt)

      case _ =>
        halt(m"the source language's `Emission` is not a materializer's name")

    val names = candidates:
      declared(origin, t"Emission").or:
        halt(m"the source language names no materializer (it defines no `Emission`)")

    // The singleton of a named object is the static `MODULE$` field of its `$`-suffixed module
    // class. A candidate that is simply absent is skipped — that is the other platform's backend,
    // which this build did not depend on.
    def load(name: Text): Optional[Materializer] =
      harmlessly:
        val module = Class.forName(name.s+"$").nn
        Universal.cast[Materializer](module.getField("MODULE$").nn.get(null).nn)

    var found: Optional[Materializer] = Unset

    names.foreach: name => if found.absent then found = load(name)

    found.or:
      halt(m"no materializer for this foreign source language is on the classpath")

  // The single terminal for every ecosystem: let the backend the build selected emit the call.
  def invoke[result: Lucid](self: Term of Foreign): Macro[result] =
    // A `call()` written without its type argument has `Nothing` inferred for it, whatever type
    // is expected of it: a value would then be read as a type which has none, and the mistake
    // would be found only when the code ran, as a `ClassCastException` (#2847).
    if Type[result] <:< Type[Nothing] then
      val advice = m"say what it is, as in `call[Text]()`, or `call[Unit]()` for its effect alone"
      halt(m"the type of what `call` yields is not known here; $advice")

    val (_, origin) = receiver(self)
    materializerFor(origin).materialize[result](self)

  // Peels a navigation apart into the foreign type it selected from, the member it reached, the
  // receiver's own tree (which WIT resource methods thread as a handle) and the operand trees.
  //
  // Until the five backends were unified this was copied verbatim into each of them, and three
  // divergences had already crept in: Kotlin rejected the bare selection the others accepted, and
  // Wasm lacked the others' plain string-literal fallback. This takes the lenient reading of each.
  private[xenophile] def navigation(self: Term of Foreign)(using Quotes)
  :   (Text, Text, Term, Seq[Term]) =

    // The navigation expands to `Foreign.make(<AST>).asInstanceOf[…]`, and reaching a materializer
    // through further `inline` definitions (an inline given publishing a deferred import, say)
    // nests it in `Inlined`/`Typed` layers that `underlying` cannot fold away. So the AST is
    // recovered by term-level stripping rather than by quote-pattern matching.
    def strip(term: Term): Term = term match
      case Term.Inlined(_, body)                                  => strip(body)
      case Term.Typed(body, _)                                    => strip(body)
      case Term.Block(statements, body) if statements.nil         => strip(body)

      case Term.TypeApply(Term.Select(body, name), _*) if name.contains(t"asInstanceOf") =>
        strip(body)

      case _                                                      => term

    def stringOf(term: Term): Text = strip(term).absolve match
      case Term.Literal(string: String) => string.tt

    // `.tt` desugars to `tt("…")`; recover the string from the operand, or from a bare literal.
    def literal(term: Term): Text = strip(term) match
      case Term.Apply(Term.Ident(t"tt"), argument) => stringOf(argument)
      case other                                   => stringOf(other)

    def notCall: Nothing =
      halt(m"`call` expects a foreign function invocation, `interface.function(…)`")

    val expression = strip(self.underlying) match
      case Term.Apply(Term.Select(_, t"make"), argument) => strip(argument)
      case _                                             => notCall

    // The elements of the argument list of an `Expression.Apply`.
    def argumentList(term: Term): Seq[Term] = strip(term) match
      case Term.Apply(_, varargs) => strip(varargs) match
        case Term.Repeated(elements*) => elements.map(strip)
        case _                        => Seq()

      case _ =>
        Seq()

    // Either an applied call — `Expression.Apply(select, arguments)`, whose companion `apply`
    // takes two arguments — or the bare selection of a zero-parameter function
    // (`Expression.Select`, whose companion `apply` takes three): `interface.function.call[R]()`.
    // The latter is preferred inside `inline` definitions, where re-inlining an empty-varargs
    // application trips path-dependent type avoidance.
    val (selectNode, argumentTerms) = expression match
      case Term.Apply(Term.Select(_, t"apply"), node, arguments) =>
        (strip(node), argumentList(arguments))

      case _ =>
        (expression, Seq())

    selectNode match
      case Term.Apply(Term.Select(_, t"apply"), receiver, member, owner) =>
        (literal(owner), literal(member), strip(receiver), argumentTerms)

      case _ =>
        notCall

  // The Scala value wrapped by the `Foreign.converter` `Conversion` in a navigation operand: a
  // converted argument, or (for WIT) a resource-handle receiver: the first, outermost one.
  private[xenophile] def convertedValue(term: Term)(using Quotes): Term =
    val converted = term.sweep:
      case Term.Apply(Term.Select(qualifier, t"apply"), value)
      if qualifier.tpe <:< Type[Conversion[Nothing, Foreign]] =>
        value

    converted match
      case value :: _ => value

      case _ =>
        halt(m"a foreign operand must be a Scala value with an `Interoperable` instance")

  // Reads the definitions resource at `path` and parses it with the grammar for `origin`.
  // Parsed definitions are cached by resource path for the lifetime of a compilation run, so that
  // navigating a chain like `play.scene.play` parses each resource once instead of per access.
  // A resource is parsed outside the cache's block, so two threads may both parse one which is
  // new; each stores the same definitions.
  private val parsed: Registry.Shared[Text, Map[Text, Map[Text, Prototype]]] = Registry.Shared()

  def definitions(origin: Type, path: Text)(using Quotes): Map[Text, Map[Text, Prototype]] =
    parsed(_.at(path)).or:
      val stream = Optional(runtimeClass(this).getResourceAsStream(path.s)).or:
        halt(m"could not read foreign definitions at $path on the classpath")

      val content = scala.io.Source.fromInputStream(stream).mkString.tt
      val result = dialectFor(origin).parse(content)
      parsed(_(path) = result)

      result

  // The types each type of the definitions resource at `path` inherits from, cached as the
  // definitions are.
  private val inherited: Registry.Shared[Text, Map[Text, List[Text]]] = Registry.Shared()

  def ancestors(origin: Type, path: Text)(using Quotes): Map[Text, List[Text]] =
    inherited(_.at(path)).or:
      val stream = Optional(runtimeClass(this).getResourceAsStream(path.s)).or:
        halt(m"could not read foreign definitions at $path on the classpath")

      val content = scala.io.Source.fromInputStream(stream).mkString.tt
      val result = dialectFor(origin).ancestors(content)
      inherited(_(path) = result)

      result

  // The function types of the definitions resource at `path`, cached as the definitions are.
  private val functions: Registry.Shared[Text, Map[Text, Prototype]] = Registry.Shared()

  def callbacks(origin: Type, path: Text)(using Quotes): Map[Text, Prototype] =
    functions(_.at(path)).or:
      val stream = Optional(runtimeClass(this).getResourceAsStream(path.s)).or:
        halt(m"could not read foreign definitions at $path on the classpath")

      val content = scala.io.Source.fromInputStream(stream).mkString.tt
      val result = dialectFor(origin).callbacks(content)
      functions(_(path) = result)

      result

  private def source(path: Text)(using Quotes): Text =
    val stream = Optional(runtimeClass(this).getResourceAsStream(path.s)).or:
      halt(m"could not read foreign definitions at $path on the classpath")

    scala.io.Source.fromInputStream(stream).mkString.tt

  // The types of the definitions resource at `path` which a new value can be made of, cached
  // as the definitions are.
  private val makers: Registry.Shared[Text, Map[Text, Prototype]] = Registry.Shared()

  def constructors(origin: Type, path: Text)(using Quotes): Map[Text, Prototype] =
    makers(_.at(path)).or:
      val result = dialectFor(origin).constructors(source(path))
      makers(_(path) = result)

      result

  // The record types of the definitions resource at `path`, cached as the definitions are.
  private val recorded: Registry.Shared[Text, Map[Text, List[Text]]] = Registry.Shared()

  def records(origin: Type, path: Text)(using Quotes): Map[Text, List[Text]] =
    recorded(_.at(path)).or:
      val result = dialectFor(origin).records(source(path))
      recorded(_(path) = result)

      result

  // The scopes each type of the definitions resource at `path` is found in, cached as the
  // definitions are.
  private val scopes: Registry.Shared[Text, Map[Text, List[Text]]] = Registry.Shared()

  def exposure(origin: Type, path: Text)(using Quotes): Map[Text, List[Text]] =
    scopes(_.at(path)).or:
      val result = dialectFor(origin).exposure(source(path))
      scopes(_(path) = result)

      result

  // The kind of program which is being compiled, where the build says which it is, with
  // `-Xmacro-settings:xenophile.scope=…`.
  private def scope(using Quotes): Optional[Text] =
    val settings: scala.collection.immutable.List[String] =
      summon[Quotes].reflect.CompilationInfo.XmacroSettings

    var found: Optional[Text] = Unset

    settings.foreach: setting =>
      if setting.startsWith("xenophile.scope=") then found = setting.substring(16).nn.tt

    found

  // Halts unless a foreign type is found in the kind of program which is being compiled. A
  // type found in every kind of worker is found in each.
  private def available(topic: Text, origin: Type, locus: Optional[Type])(using Quotes): Unit =
    scope.let: scope =>
      locus.let: locus =>
        exposure(origin, locusText(locus)).at(topic).let: found =>
          val shared: Boolean = scope.ends(t"Worker") && found.has(t"Worker")

          if !(found.has(t"*") || found.has(scope) || shared)
          then halt(m"the foreign type $topic is not found in a $scope")

  // What an argument is checked against, beside the type of the parameter it is given to:
  // the members of each type, the types each inherits from, the function types, and the
  // record types. A language whose definitions are not read from a resource has none.
  private case class Lexicon
    ( members:   Map[Text, Map[Text, Prototype]] = Map(),
      ancestry:  Map[Text, List[Text]]           = Map(),
      functions: Map[Text, Prototype]            = Map(),
      records:   Map[Text, List[Text]]           = Map() )

  private def lexicon(origin: Type, locus: Optional[Type])(using Quotes): Lexicon =
    locus.lay(Lexicon()): locus =>
      val path = locusText(locus)

      Lexicon
        ( definitions(origin, path),
          ancestors(origin, path),
          callbacks(origin, path),
          records(origin, path) )

  // Collects every `type X = …` member from a (possibly nested) refinement type into a map.
  private[xenophile] def refinements(tpe: Type)(using Quotes)
  :   scala.collection.immutable.Map[Text, Type] =

    tpe.dealias match
      case Type.Refinement(parent, name, member) => refinements(parent).updated(name, member)
      case Type.Intersection(left, right)        => refinements(left) ++ refinements(right)
      case _                                     => scala.collection.immutable.Map()

  // Reads the `Topic` (foreign type) and `Origin` (source language) from a `Foreign` receiver. The
  // topic is returned as a type, since it may be compound (a union, say) rather than a single name.
  private[xenophile] def receiver(self: Term of Foreign)(using Quotes): (Type, Type) =
    val members = refinements(self.tpe.widen).to(Map)

    val topic = members(t"Topic").or:
      halt(m"the receiver is not a foreign type (it has no `Topic`)")

    val origin = members(t"Origin").or:
      halt(m"the receiver does not record its source language (it has no `Origin`)")

    (topic, origin)

  // The single foreign type name of a topic, for navigation; compound topics (e.g. unions) have no
  // members to select, so they are rejected here.
  private[xenophile] def topicName(topic: Type)(using Quotes): Text = topic match
    case Type.Constant(name: String) => name.tt

    case other =>
      mandatory(other).let: inner =>
        halt(m"this ${named(inner)} may be absent: use `let`, `lay` or `or` to reach its members")

      halt(m"a compound foreign type (such as a union) has no members to select")

  // The receiver's recorded definitions path: the `Locus` member of its refinement, if the
  // navigation began from a root that had an `Interface` in scope to record it.
  private[xenophile] def receiverLocus(self: Term of Foreign)(using Quotes): Optional[Type] =
    refinements(self.tpe.widen).to(Map)(t"Locus")

  // Summons the `Interface` given for a source language and reads its definitions path (`Locus`)
  // as the singleton path type, or `Unset` when no such `Interface` (or no path) is in scope.
  private[xenophile] def summonedLocus(origin: Type)(using Quotes): Optional[Type] =
    Type.Refinement(Type[Interface], t"Form", origin).absolve match
      case '[interface] => Term.summon[interface].let: found =>
        val members = (refinements(found.tpe) ++ refinements(found.tpe.widen)).to(Map)
        members(t"Locus")

  // The definitions path carried by a `Locus` singleton type.
  private[xenophile] def locusText(tpe: Type)(using Quotes): Text = tpe match
    case Type.Constant(path: String) => path.tt
    case _                           => halt(m"the definitions path is not a string literal type")

  // The definitions path for a source language, from the summoned `Interface`; halts if none is
  // available.
  private[xenophile] def locusOf(origin: Type)(using Quotes): Text =
    locusText:
      summonedLocus(origin).or:
        halt(m"no `Interface` with a definitions path is in scope")

  // Builds the type-level representation of a foreign type: a string-singleton for a named type, a
  // bare union for `Union`, and `constructor over (arguments…)` (the prepositional `over`, i.e.
  // `constructor { type Transport = (arguments…) }`) for a generic application.
  //
  // The foreign type `null` is the type of an absent `Optional`, so that a nullable type is
  // the `Optional` of the type it is when it is not null.
  private def reprOf(foreign: Foreign.Type)(using Quotes): Type = foreign match
    case Foreign.Type.Named(t"null") =>
      Type[Unset]

    case Foreign.Type.Named(name) =>
      Type.Constant(name.s)

    case Foreign.Type.Union(members) =>
      val types: List[Type] = members.map(reprOf)

      // `reduce` is total only on a `Populated` receiver; a parsed union always has members,
      // so the empty branch is unreachable.
      types.occupied.lay(Type.untyped[Nothing]): nonEmpty => nonEmpty.reduce(Type.Union(_, _))

    case Foreign.Type.Applied(constructor, arguments) =>
      // A single argument is left bare; multiple arguments are wrapped in a tuple.
      val argument = arguments.map(reprOf) match
        case List(single) =>
          single

        case types =>
          // A right fold, as a left fold over the reversed list: `fold` is left-associative.
          types.reverse.fold(Type.untyped[EmptyTuple]): (tail, head) =>
            head.absolve match
              case '[head] => tail.absolve match
                case '[type tail <: Tuple; tail] => Type.untyped[head *: tail]

      Type.Refinement(Type.Constant(constructor.s), t"Transport", argument)

  // Builds the refined type `Foreign of <topic> from <origin>`, recording the definitions path
  // as a third `Locus` member when it is known — so later navigation steps (and completion
  // engines, which cannot summon the `Interface`) can read it back from the type alone.
  private def located(parent: Type, topic: Type, origin: Type, locus: Optional[Type])
    ( using Quotes )
  :   Type =

    val base: Type =
      Type.Refinement(Type.Refinement(parent, t"Topic", topic), t"Origin", origin)

    locus.lay(base)(Type.Refinement(base, t"Locus", _))

  // A foreign expression, as the `Foreign` of the type it is known to have.
  private def typed(expression: Term of Foreign.Expression, tpe: Type): Macro[Foreign] =
    tpe.absolve match
      case '[type result <: Foreign; result] => '{Universal.cast[result](Foreign.make($expression))}

  // A method argument, as the `Expression` it is and the foreign type (`Topic`) it has. An
  // argument which is a `Foreign` already has both. Any other is a Scala value, and is converted
  // here, by the `Interoperable` instance its type has for the receiver's ecosystem, with the
  // same `converter` an implicit conversion would have applied.
  //
  // The conversion is made here, and not by the compiler at the call site, because that needs
  // the receiver's `Origin` in its type, which a navigation step refines only when it is
  // expanded: in a quote, where nothing is expanded until the quote is compiled again, the
  // result of an earlier step is no more than a `Foreign`.
  private def operand(arg: Term, origin: Type, method: Text)(using Quotes)
  :   (Term of Foreign.Expression, Type) =

    if arg.tpe <:< Type[Foreign] then
      val foreign: Term of Foreign = arg.narrow[Foreign]
      ('{$foreign.expr}, topicOf(arg.tpe, origin, method, arg.position))
    else
      (plain(arg.tpe), origin).absolve match
        case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
          // A type which is a foreign type is passed as it is, before one is made of it.
          def direct: (Term of Foreign.Expression, Type) =
            val interoperable = interoperableFor(arg.tpe, origin, method, arg.position)

            val instance: Term of (value is Interoperable in ecosystem) =
              interoperable.narrow[value is Interoperable in ecosystem]

            val typed: Term of value = arg.narrow[value]

            ( '{Foreign.converter[value, ecosystem](using $instance).apply($typed).expr},
              topicOf(arg.tpe, origin, method, arg.position) )

          if Term.summon[value is Interoperable in ecosystem].present then direct
          else built(arg, origin).or(direct)

  // The type a value is passed as: a list may be known to have elements, as one which is
  // written out is, which is no part of the foreign type it is. `Unset` is passed as itself,
  // and not as the type it is a value of, which is not the type an ecosystem has an instance
  // for.
  private def plain(tpe: Type)(using Quotes): Type =
    if tpe <:< Type[Unset.type] then Type[Unset.type] else tpe.widen match
      case Type.Refinement(parent, t"Occupied", _) =>
        plain(parent)

      case Type.Intersection(left, right) =>
        if right.show.ends(t"Populated") then plain(left) else tpe.widen

      case other =>
        other

  // The `Constructible` instance of a Scala type which a foreign value is made of.
  private def constructible(tpe: Type, origin: Type)(using Quotes): Optional[Term] =
    (plain(tpe), origin).absolve match
      case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
        Term.summon[value is Constructible in ecosystem]

  // The foreign type a `Constructible` instance makes.
  private def made(instance: Term)(using Quotes): Type =
    val members = (refinements(instance.tpe) ++ refinements(instance.tpe.widen)).to(Map)
    members(t"Topic").or(halt(m"a `Constructible` instance does not say what it makes"))

  // What a `Constructible` instance says a foreign value is made of.
  private def carrier(instance: Term)(using Quotes): Type =
    val members = (refinements(instance.tpe) ++ refinements(instance.tpe.widen)).to(Map)
    members(t"Operand").or(halt(m"a `Constructible` instance does not say what it makes one of"))

  // What a foreign value is made of, of a Scala value which has a `Constructible` instance:
  // the instance's `operand` of it.
  private def kernel(arg: Term, origin: Type)(using Quotes): Optional[Term of Any] =
    constructible(arg.tpe, origin).let: found =>
      (plain(arg.tpe), origin, carrier(found)).absolve match
        case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem], '[carrier]) =>
          val instance: Term of (value is Constructible in ecosystem by carrier) =
            found.narrow[value is Constructible in ecosystem by carrier]

          val typed: Term of value = arg.narrow[value]
          '{($instance.operand($typed): carrier)}.term.narrow[Any]

  // A Scala value which a foreign value is made of, as the construction of that value: its
  // `Constructible` instance says which foreign type it is, and what that type's constructor
  // is given, which is checked as an argument written out would be.
  private def built(arg: Term, origin: Type)(using Quotes)
  :   Optional[(Term of Foreign.Expression, Type)] =

    constructible(arg.tpe, origin).let: found =>
      val topic: Type = made(found)

      val name: Text = topic match
        case Type.Constant(name: String) => name.tt
        case _                           => halt(m"a `Constructible` instance makes a named type")

      val locus = summonedLocus(origin).or:
        halt(m"no `Interface` with a definitions path is in scope")

      val prototype: Prototype = constructors(origin, locusText(locus)).at(name).or:
        halt(m"the foreign type $name has no constructor", arg.position)

      available(name, origin, locus)

      val inner: Term of Any = kernel(arg, origin).or(halt(m"the value makes nothing"))
      val arguments: Term of Variadic[Any] = Term.variadic[Any](List(inner))
      val (operands, _) = passed(arguments, prototype, name, origin, lexicon(origin, locus))

      ('{Foreign.Expression.Construct(${Term(name.s)}.tt, scala.List($operands*))}, topic)

  // The `Interoperable` instance which says which foreign type a Scala type is in an ecosystem.
  private def interoperableFor(tpe: Type, origin: Type, method: Text, position: Position)
    ( using Quotes )
  :   Term =

    (plain(tpe), origin).absolve match
      case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
        Term.summon[value is Interoperable in ecosystem].or:
          halt
            ( m"""
                a value passed to or from $method is a ${tpe.widen.show}, which has no
                `Interoperable` instance to say which foreign type it is
              """,
              position )

  // The foreign type of a Scala type: the `Topic` of a `Foreign`, or of the `Interoperable`
  // instance of any other.
  private def topicOf(tpe: Type, origin: Type, method: Text, position: Position)(using Quotes)
  :   Type =

    def instance: Type =
      val direct: Optional[Term] = (plain(tpe), origin).absolve match
        case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
          Term.summon[value is Interoperable in ecosystem]

      direct.or(constructible(tpe, origin)).or(interoperableFor(tpe, origin, method, position))
      . tpe.widen

    val refined: Type = if tpe <:< Type[Foreign] then tpe.widen else instance

    refinements(refined).to(Map)(t"Topic").or:
      halt(m"the foreign type of a value passed to or from $method is not known", position)

  // The parameter types and the result type of a function type of up to three parameters, if
  // a type is one.
  private def function(tpe: Type)(using Quotes): Optional[(List[Type], Type)] =
    tpe.widen.dealias.absolve match
      case '[() => result]                    => (Nil, Type[result])
      case '[first => result]                 => (List(Type[first]), Type[result])
      case '[(first, second) => result]       => (List(Type[first], Type[second]), Type[result])

      case '[(first, second, third) => result] =>
        (List(Type[first], Type[second], Type[third]), Type[result])

      case _ =>
        Unset

  // Whether a value of one foreign type may be used as one of another: it is one, or it is a
  // type which inherits from it.
  private def conforms(topic: Type, wanted: Foreign.Type, ancestry: Map[Text, List[Text]])
    ( using Quotes )
  :   Boolean =

    fits(topic, wanted, ancestry)

  private val integers: Set[Text] =
    Set(t"s8", t"s16", t"s32", t"s64", t"u8", t"u16", t"u32", t"u64")

  private val fractions: Set[Text] = Set(t"f32", t"f64")

  // Whether a value of a foreign type is one the definitions accept as another. It is where
  // the two are the same, or the one is among the alternatives of the other; where the one
  // inherits from the other; where anything is accepted; where both are numbers, and the
  // one is not a fraction given as an integer; and where both are the same kind of
  // container, such as a promise, of types of which this holds.
  private def fits(topic: Type, wanted: Foreign.Type, ancestry: Map[Text, List[Text]])
    ( using Quotes )
  :   Boolean =

    def some(members: List[Foreign.Type]): Boolean =
      !members.filter(fits(topic, _, ancestry)).nil

    def structural: Boolean = topic.dealias match
      case Type.Union(left, right) =>
        fits(left, wanted, ancestry) && fits(right, wanted, ancestry)

      case Type.Constant(name: String) =>
        wanted match
          case Foreign.Type.Named(t"any") =>
            true

          case Foreign.Type.Named(base) =>
            val number: Boolean =
              if integers.has(name.tt) then integers.has(base) || fractions.has(base)
              else fractions.has(name.tt) && fractions.has(base)

            number || ancestry.at(name.tt).or(Nil).has(base)

          case Foreign.Type.Union(members) =>
            some(members)

          case _ =>
            false

      case Type.Refinement(parent, t"Transport", argument) =>
        wanted match
          case Foreign.Type.Named(t"any") =>
            true

          case Foreign.Type.Applied(constructor, inner :: Nil) =>
            parent.dealias match
              case Type.Constant(name: String) =>
                name.tt == constructor && fits(argument, inner, ancestry)

              case _ =>
                false

          case Foreign.Type.Union(members) =>
            some(members)

          case _ =>
            false

      case _ =>
        false

    topic <:< reprOf(wanted) || structural

  // The names of the types a parameter may be given a value of.
  private def alternatives(wanted: Foreign.Type): List[Text] = wanted match
    case Foreign.Type.Named(name)    => List(name)
    case Foreign.Type.Union(members) => members.bind(alternatives(_))
    case _                           => Nil

  // The foreign type of a Scala type, if it has one: the `Topic` of a `Foreign`, or of the
  // `Interoperable` instance of any other.
  private def topical(tpe: Type, origin: Type)(using Quotes): Optional[Type] =
    val refined: Optional[Type] =
      if tpe <:< Type[Foreign] then tpe.widen
      else
        (plain(tpe), origin).absolve match
          case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
            Term.summon[value is Interoperable in ecosystem].or(constructible(tpe, origin))
            . let(_.tpe.widen)

    refined.let(refinements(_).to(Map)(t"Topic"))

  // Whether an argument is one a parameter could be given, without saying why it is not:
  // this is asked of each prototype of an overloaded name, to find which is meant.
  private def suits(arg: Term, wanted: Foreign.Type, origin: Type, lexicon: Lexicon)
    ( using Quotes )
  :   Boolean =

    val names: List[Text] = alternatives(wanted)

    if shape(arg).present then !names.filter(lexicon.records.at(_).present).nil
    else if function(arg.tpe).present then !names.filter(lexicon.functions.at(_).present).nil
    else
      def direct: Boolean = topical(arg.tpe, origin).lay(false)(fits(_, wanted, lexicon.ancestry))

      def formed: Boolean =
        if arg.tpe <:< Type[Foreign] then false
        else constructible(arg.tpe, origin).lay(false): found =>
          def within: Boolean =
            topical(carrier(found), origin).lay(false)(fits(_, wanted, lexicon.ancestry))

          fits(made(found), wanted, lexicon.ancestry) || within

      direct || formed

  // A function passed where the definitions want one of their function types, as a literal
  // operand: the backend makes a foreign function of it. Each parameter the function declares
  // must be of the type the caller will give it, and it need not declare them all. A
  // parameter may also declare a type which inherits from that one, as a listener for one
  // kind of event does: the definitions cannot say which kind a name will bring, so this is
  // taken on trust. What the function yields is checked unless nothing is wanted of it.
  private def callbackTree
    ( arg:       Term,
      declared:  List[Type],
      result:    Type,
      origin:    Type,
      paramType: Foreign.Type,
      method:    Text,
      ancestry:  Map[Text, List[Text]],
      functions: Map[Text, Prototype] )
    ( using Quotes )
  :   Term of Foreign.Expression =

    val candidates: List[Text] = paramType match
      case Foreign.Type.Named(name) =>
        List(name)

      case Foreign.Type.Union(members) =>
        members.bind:
          case Foreign.Type.Named(name) => List(name)
          case _                        => Nil

      case _ =>
        Nil

    val named: Optional[Text] = candidates.filter(functions.at(_).present) match
      case name :: _ => name
      case _         => Unset

    val name: Text = named.or:
      halt
        ( m"$method expects a value of foreign type ${paramType.text}, and not a function",
          arg.position )

    val prototype: Prototype = functions.at(name).or(halt(m"$name is not a function type"))
    val supplied: List[Foreign.Type] = prototype.parameters.or(Nil)

    if declared.size > supplied.size then
      halt
        ( m"a function passed to $method takes ${declared.size} values, more than $name gives it",
          arg.position )

    declared.zip(supplied).each: (parameter, wanted) =>
      val topic = topicOf(parameter, origin, method, arg.position)

      val narrowed: Boolean = (topic, wanted) match
        case (Type.Constant(own: String), Foreign.Type.Named(base)) =>
          ancestry.at(own.tt).or(Nil).has(base)

        case _ =>
          false

      val fits: Boolean = reprOf(wanted) <:< topic || narrowed || wanted.match
        case Foreign.Type.Named(base) => topic match
          case Type.Constant(own: String) => ancestry.at(base).or(Nil).has(own.tt)
          case _                          => false

        case _ =>
          false

      if !fits then
        halt
          ( m"a function passed to $method cannot take the ${wanted.text} which $name gives it",
            arg.position )

    prototype.result match
      case Foreign.Type.Named(t"undefined") | Foreign.Type.Named(t"any") =>
        ()

      case wanted =>
        if !conforms(topicOf(result, origin, method, arg.position), wanted, ancestry) then
          halt
            ( m"a function passed to $method must yield a ${wanted.text}, as $name does",
              arg.position )

    val function: Term of Any = arg.narrow[Any]
    '{Foreign.Expression.Literal($function)}

  // Checks an argument's foreign type against the parameter's, and gives its `Expression`.
  private def argTree
    ( arg: Term, origin: Type, paramType: Foreign.Type, method: Text, lexicon: Lexicon )
    ( using Quotes )
  :   Term of Foreign.Expression =

    def value = valueTree(arg, origin, paramType, method, lexicon.ancestry)

    def other = function(arg.tpe).lay(value): (declared, result) =>
      callbackTree
        ( arg,
          declared,
          result,
          origin,
          paramType,
          method,
          lexicon.ancestry,
          lexicon.functions )

    shape(arg).lay(other): shape => recordTree(arg, shape, origin, paramType, method, lexicon)

  // The tuple of names and the tuple of the types of the values of a named tuple type, if a
  // type is one. It is read as it is written, and not matched as a type: the type a named
  // tuple is given where it is inlined is that of a name which inlining bound.
  private def labelled(tpe: Type)(using Quotes): Optional[(Type, Type)] = tpe match
    case Type.Annotated(inner) =>
      labelled(inner)

    case Type.Applied(constructor, names, values) =>
      val named: Boolean = constructor.symbol.lay(false)(_.fullName.s.endsWith(".NamedTuple"))
      if named then (names, values) else Unset

    case _ =>
      Unset

  // The names and types of a term which is a named tuple. One which is written out has that
  // type within the wrappers which inlining leaves around it.
  private def shape(term: Term)(using Quotes): Optional[(Type, Type)] =
    labelled(term.tpe.widen).or:
      term match
        case Term.Inlined(_, body)        => shape(body)
        case Term.Typed(body, ascription) => labelled(ascription).or(shape(body))
        case _                            => Unset

  // The types a tuple type is of.
  private def elements(tuple: Type)(using Quotes): List[Type] = tuple.dealias match
    case Type.Annotated(inner) =>
      elements(inner)

    case Type.Applied(constructor, arguments*) =>
      val cons: Boolean = constructor.symbol.lay(false)(_.fullName.s == "scala.*:")

      val types: List[Type] = arguments.to(List)

      types match
        case (head: Type) :: (tail: Type) :: Nil if cons => head :: elements(tail)
        case _                                           => types

    case _ =>
      Nil

  // The values of a tuple which is written out, in the terms they are written as.
  private def tupled(term: Term)(using Quotes): Optional[List[Term]] = term match
    case Term.Inlined(bindings, body) =>
      val bound: List[Term] = bindings.bind:
        case Definition.Val(_, value) => value.lay(Nil)(List(_))
        case _                        => Nil

      bound.fold(tupled(body)): (found, value) => found.or(tupled(value))

    case Term.Typed(body, _) =>
      tupled(body)

    case Term.Apply(Term.TypeApply(Term.Select(Term.Ident(name), t"apply"), _*), values*) =>
      if name.starts(t"Tuple") then values.to(List) else Unset

    // Before it is inlined, a named tuple is a tuple which is passed to the method that names
    // its values.
    case Term.Apply(_, tuple) =>
      tupled(tuple)

    case _ =>
      Unset

  // A named tuple passed where the definitions want one of their record types, as a record
  // of its values: each is checked against the member of its name, as an argument is against
  // a parameter, and a member the record type requires must be among them.
  private def recordTree
    ( arg:       Term,
      shape:     (Type, Type),
      origin:    Type,
      paramType: Foreign.Type,
      method:    Text,
      lexicon:   Lexicon )
    ( using Quotes )
  :   Term of Foreign.Expression =

    val candidates: List[Text] = paramType match
      case Foreign.Type.Named(name) =>
        List(name)

      case Foreign.Type.Union(members) =>
        members.bind:
          case Foreign.Type.Named(name) => List(name)
          case _                        => Nil

      case _ =>
        Nil

    val name: Text = candidates.filter(lexicon.records.at(_).present) match
      case name :: _ =>
        name

      case _ =>
        halt
          ( m"$method expects a value of foreign type ${paramType.text}, and not a record",
            arg.position )

    val members: Map[Text, Prototype] = lexicon.members.at(name).or(Map())

    val labels: List[Text] = elements(shape(0)).map: label =>
      label.absolve match
        case Type.Constant(label: String) => label.tt

    val types: List[Type] = elements(shape(1))

    // A record which is not written out is read from the value it is: a name, which can be
    // read once for each of its values.
    def read: List[Term] =
      def bare(term: Term): Term = term match
        case Term.Inlined(bindings, body) if bindings.nil => bare(body)
        case Term.Typed(body, _)                          => bare(body)
        case other                                        => other

      bare(arg) match
        case Term.Ident(_) =>
          val product: Term of Any = arg.narrow[Any]

          types.zip(List.range(0, types.size)).map: (tpe, index) =>
            tpe.absolve match
              case '[type value; value] =>
                ' {
                    Universal.cast[value]:
                      Universal.cast[Product]($product).productElement(${Term(index)})
                  }

                . term

        case _ =>
          halt
            ( m"a record passed to $method must be written out, or be a value with a name",
              arg.position )

    val terms: List[Term] = tupled(arg).or(read)

    if terms.size != labels.size
    then halt(m"a record passed to $method could not be read", arg.position)

    lexicon.records.at(name).or(Nil).each: required =>
      if !labels.has(required)
      then halt(m"a $name passed to $method must have a value for $required", arg.position)

    val values: List[Term of Foreign.Expression] = labels.zip(terms).map: (label, term) =>
      val member: Prototype = members.at(label).or:
        halt(m"the foreign type $name has no member $label", arg.position)

      argTree(term, origin, member.result, label, lexicon)

    val names: List[Term of Text] = labels.map: label => '{${Term(label.s)}.tt}

    ' {
        Foreign.Expression.Record
          ( scala.List(${Term.variadic[Text](names)}*),
            scala.List(${Term.variadic[Foreign.Expression](values)}*) )
      }

  private def valueTree
    ( arg:       Term,
      origin:    Type,
      paramType: Foreign.Type,
      method:    Text,
      ancestry:  Map[Text, List[Text]] )
    ( using Quotes )
  :   Term of Foreign.Expression =

    val paramTopic = reprOf(paramType)

    // A value which is not of the type the parameter wants, but which that type is made
    // of, is passed as the construction of one. Where the parameter wants instead what
    // that construction would be given, it is passed that: an address is a `URL` where one
    // is wanted, and its text where that is.
    def fitting(topic: Type): Boolean = fits(topic, paramType, ancestry)

    def formed: Optional[(Term of Foreign.Expression, Type)] =
      if arg.tpe <:< Type[Foreign] then Unset
      else constructible(arg.tpe, origin).let: found =>
        if fitting(made(found)) then built(arg, origin)
        else kernel(arg, origin).let: inner =>
          if topical(inner.tpe, origin).lay(false)(fitting(_)) then operand(inner, origin, method)
          else Unset

    val anew: Optional[(Term of Foreign.Expression, Type)] =
      if topical(arg.tpe, origin).lay(false)(fitting(_)) then Unset else formed

    val (expression, argTopic) = anew.or(operand(arg, origin, method))

    // The `ok` arm topic of a `result<ok, err>` parameter, if it is one — so a value of that arm's
    // foreign type satisfies the parameter (the terminal materializer wraps it as an `Ok`), used
    // for `wasi:http`'s `response-outparam.set(result<outgoing-response, error-code>)`.
    val okArm: Optional[Type] = paramType match
      case Foreign.Type.Applied(constructor, ok :: _) if constructor.s == "result" => reprOf(ok)
      case _                                                                       => Unset

    // A raw C `Address` argument (topic `pointer`) satisfies *any* pointer-typed parameter
    // (`ptr<T>`, of which `char*`'s `string` special case is not one) — the C dialect checks
    // pointerness, not pointee identity, exactly as C itself does.
    val pointerOk: Boolean = paramType match
      case Foreign.Type.Applied(constructor, _) if constructor.s == "ptr" =>
        argTopic <:< reprOf(Foreign.Type.Named(t"pointer"))

      case _ =>
        false

    // Subsumption, not equality: a `string` (or a bare `none`) argument satisfies an
    // `option<string>` (`string|none`) parameter, and an `ok`-arm value a `result<…>` parameter.
    // A value of a type which inherits from the parameter's type is one of that type.
    val accepted: Boolean =
      fits(argTopic, paramType, ancestry) || okArm.lay(false)(argTopic <:< _) || pointerOk

    if accepted then expression
    else halt(m"$method expects an argument of foreign type ${paramType.text}")

  // The member prototypes for `topic`: resolved on demand by a self-resolving dialect (which
  // records no `Locus`), or read from the definitions resource at the receiver's — or the
  // summoned `Interface`'s — locus.
  private[xenophile] def prototypes(self: Term of Foreign, origin: Type, topic: Text)
    ( using Quotes )
  :   (Map[Text, Prototype], Optional[Type]) =

    val dialect = dialectFor(origin)

    if dialect.resolves then
      val members = dialect.resolve(topic).or:
        halt(m"the foreign type $topic is not defined on the compile classpath")

      (members, Unset)
    else
      val locus = receiverLocus(self).or:
        summonedLocus(origin).or:
          halt(m"no `Interface` with a definitions path is in scope")

      val members = definitions(origin, locusText(locus))(topic).or:
        halt(m"the foreign type $topic is not defined")

      (members, locus)

  // The constructor of a topic which is an array of some element type: one of the
  // `arrayConstructors`, applied to one type.
  private[xenophile] def arrayConstructor(topic: Type)(using Quotes): Optional[Text] =
    topic.dealias match
      case Type.Refinement(parent, t"Transport", _) => parent.dealias match
        case Type.Constant(constructor: String) if arrayConstructors.has(constructor.tt) =>
          constructor.tt

        case _ =>
          Unset

      case _ =>
        Unset

  // An array has no definition among an ecosystem's, and one member which is read: its length,
  // whose type the dialect names. Its elements are reached by indexing it.
  private def measured(self: Term of Foreign, constructor: Text, fieldName: Text, origin: Type)
  :   Macro[Foreign] =

    if fieldName != t"length" then halt:
      m"a foreign $constructor has a `length`, and is indexed, but has no member $fieldName"

    val length = dialectFor(origin).length.or:
      halt(m"the length of a foreign $constructor cannot be read in this ecosystem")

    typed
      ( '{Foreign.Expression.Select($self.expr, "length".tt, ${Term(constructor.s)}.tt)},
        located(Type[Foreign], reprOf(length), origin, receiverLocus(self)) )

  def select(self: Term of Foreign, field: Term of String): Macro[Foreign] =
    val fieldName = field.value.or(halt(m"the name of a member must be a literal")).tt
    val (topicType, origin) = receiver(self)

    arrayConstructor(topicType).lay(member(self, fieldName, topicType, origin)): constructor =>
      measured(self, constructor, fieldName, origin)

  private def member(self: Term of Foreign, fieldName: Text, topicType: Type, origin: Type)
  :   Macro[Foreign] =

    val topic = topicName(topicType)
    val (typeMembers, locus) = prototypes(self, origin, topic)

    val signature = typeMembers(fieldName).or:
      halt(m"the foreign type $topic has no member $fieldName")

    available(topic, origin, locus)

    // A method with parameters cannot be bare-selected, but a zero-parameter method can: the
    // selection is typed by its result, so a terminal materializer (e.g. WIT `call`) can treat it
    // as a nullary call — avoiding an empty-varargs application, which trips path-dependent type
    // avoidance when the navigation is re-inlined from an enclosing `inline` definition.
    signature.parameters.let: parameters =>
      if !parameters.nil
      then halt(m"$fieldName is a method of $topic and must be called with arguments")

    typed
      ( '{Foreign.Expression.Select($self.expr, ${Term(fieldName.s)}.tt, ${Term(topic.s)}.tt)},
        located(Type[Foreign], reprOf(signature.result), origin, locus) )

  // The array constructors whose element type indexing yields: WebIDL/`sequence`, `FrozenArray`,
  // TypeScript `Array`/`ReadonlyArray`, and WIT `list`. All are encoded by `reprOf` as
  // `<constructor> { type Transport = <element> }` (the prepositional `over`).
  private[xenophile] val arrayConstructors: Set[Text] =
    Set(t"sequence", t"FrozenArray", t"Array", t"ReadonlyArray", t"list")

  // Indexes into an array-typed foreign value: checks the receiver's `Topic` is one of the
  // `arrayConstructors` applied to a single element type, and yields a `Foreign` of that element.
  def index(self: Term of Foreign, idx: Term of Int): Macro[Foreign] =
    val (topicType, origin) = receiver(self)

    def unindexable: Nothing = halt(m"this foreign type is not an indexable array type")

    val element = topicType.dealias match
      case Type.Refinement(parent, t"Transport", element) => parent.dealias match
        case Type.Constant(constructor: String) if arrayConstructors.has(constructor.tt) =>
          element

        case _ =>
          unindexable

      // A type which is not an array may say how it is indexed.
      case Type.Constant(name: String) =>
        val (members, _) = prototypes(self, origin, name.tt)
        members.at(Dialect.Index).lay(unindexable): getter => reprOf(getter.result)

      case _ =>
        unindexable

    typed
      ( '{Foreign.Expression.Index($self.expr, Foreign.Expression.Literal($idx))},
        located(Type[Foreign], element, origin, receiverLocus(self)) )

  def applied(self: Term of Foreign, field: Term of String, arguments: Term of Variadic[Any])
  :   Macro[Foreign] =

    val fieldName = field.value.or(halt(m"the name of a member must be a literal")).tt
    val (topicType, origin) = receiver(self)
    val topic = topicName(topicType)
    val (typeMembers, locus) = prototypes(self, origin, topic)

    val signature = typeMembers(fieldName).or:
      halt(m"the foreign type $topic has no member $fieldName")

    if signature.parameters.absent then halt(m"$fieldName is not a method of $topic")
    available(topic, origin, locus)

    val target: Term of Foreign.Expression =
      '{Foreign.Expression.Select($self.expr, ${Term(fieldName.s)}.tt, ${Term(topic.s)}.tt)}

    // `Expression.Apply` takes a stdlib `List`, which `navigation` reads back as a tree.
    val (operands, chosen) =
      passed(arguments, signature, fieldName, origin, lexicon(origin, locus))

    typed
      ( '{Foreign.Expression.Apply($target, scala.List($operands*))},
        located(Type[Foreign], reprOf(chosen.result), origin, locus) )

  // The arguments of a call, each checked against the parameter it is given to, with the
  // prototype they were checked against. As many of the last parameters as are `optional`
  // may be left without one. Where a name has several prototypes, the call is made by the
  // one which takes as many arguments as are given, or, of several which do, the first
  // which each argument suits.
  private def passed
    ( arguments: Term of Variadic[Any],
      prototype: Prototype,
      method:    Text,
      origin:    Type,
      lexicon:   Lexicon )
    ( using Quotes )
  :   (Term of Variadic[Foreign.Expression], Prototype) =

    val args = arguments match
      case Term.Variadic(terms) => terms

      case _ =>
        halt(m"the arguments to $method must be passed directly")

    def takes(candidate: Prototype): Boolean =
      val most: Int = candidate.parameters.or(Nil).size
      args.size <= most && args.size >= most - candidate.optional

    def suited(candidate: Prototype): Boolean =
      args.zip(candidate.parameters.or(Nil)).all: (arg, paramType) =>
        suits(arg, paramType, origin, lexicon)

    val most: Int = prototype.parameters.or(Nil).size
    val least: Int = most - prototype.optional

    val chosen: Prototype = (prototype :: prototype.alternatives).filter(takes(_)) match
      case only :: Nil =>
        only

      case first :: others =>
        (first :: others).filter(suited(_)) match
          case suited :: _ => suited
          case _           => first

      case _ =>
        if !prototype.alternatives.nil
        then halt(m"$method is not given ${args.size} arguments by any of its definitions")
        else if prototype.optional == 0
        then halt(m"$method expects $most arguments, not ${args.size}")
        else halt(m"$method expects from $least to $most arguments, not ${args.size}")

    val argTrees: List[Term of Foreign.Expression] =
      args.zip(chosen.parameters.or(Nil)).map: (arg, paramType) =>
        argTree(arg, origin, paramType, method, lexicon)

    (Term.variadic[Foreign.Expression](argTrees), chosen)

  // A foreign value, as one of a type which its own type allows it to be.
  def narrowed[name <: Label: Lucid](self: Term of Foreign): Macro[Foreign] =
    val target: Text = Type[name] match
      case Type.Constant(name: String) => name.tt
      case _                           => halt(m"the foreign type must be a string literal type")

    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    val ancestry: Map[Text, List[Text]] = lexicon(origin, locus).ancestry

    val held: List[Text] = parts(topic).bind:
      case Type.Constant(name: String) => List(name.tt)
      case _                           => Nil

    val above: List[Text] = ancestry.at(target).or(Nil)

    val possible: Boolean =
      held.has(t"any") || held.has(t"object") || held.has(target) || !held.filter(above.has(_)).nil

    if !possible then halt(m"a ${named(topic)} cannot be a $target")

    // A value which may be absent is no more certain to be present for being narrowed.
    val narrowed: Type =
      if mandatory(topic).present then optional(Type.Constant(target.s))
      else Type.Constant(target.s)

    typed('{$self.expr}, located(Type[Foreign], narrowed, origin, locus))

  // The object of a foreign type's name, whose members are those the type itself has, and
  // not those a value of it has.
  def statics[origin: Lucid](name: Term of String): Macro[Foreign] =
    val origin: Type = Type[origin]
    val topic = name.value.or(halt(m"the name of a foreign type must be a literal")).tt

    val locus = summonedLocus(origin).or:
      halt(m"no `Interface` with a definitions path is in scope")

    val path = locusText(locus)
    val shared: Text = dialectFor(origin).statics(topic)

    if definitions(origin, path).at(shared).absent then
      if definitions(origin, path).at(topic).absent
      then halt(m"the foreign type $topic is not defined")
      else halt(m"the foreign type $topic has no members of its own")

    available(topic, origin, locus)

    typed
      ( '{Foreign.Expression.Reference(${Term(topic.s)}.tt)},
        located(Type[Foreign], Type.Constant(shared.s), origin, locus) )

  // A new value of a foreign type, made by the constructor the definitions give that type.
  def constructed[origin: Lucid](name: Term of String, arguments: Term of Variadic[Any])
  :   Macro[Foreign] =

    val origin: Type = Type[origin]
    val topic = name.value.or(halt(m"the name of a foreign type must be a literal")).tt

    val locus = summonedLocus(origin).or:
      halt(m"no `Interface` with a definitions path is in scope")

    val path = locusText(locus)

    val prototype: Prototype = constructors(origin, path).at(topic).or:
      if definitions(origin, path).at(topic).absent
      then halt(m"the foreign type $topic is not defined")
      else halt(m"the foreign type $topic has no constructor")

    available(topic, origin, locus)
    val (operands, _) = passed(arguments, prototype, topic, origin, lexicon(origin, locus))

    typed
      ( '{Foreign.Expression.Construct(${Term(topic.s)}.tt, scala.List($operands*))},
        located(Type[Foreign], Type.Constant(topic.s), origin, locus) )

  // The alternatives of a foreign type.
  private def parts(topic: Type)(using Quotes): List[Type] = topic.dealias match
    case Type.Union(left, right) => List(left, right).bind(parts(_))
    case _                       => List(topic)

  // Whether a foreign type is that of an absent value: a null, or JavaScript's `undefined`
  // as one of the types a value may be. Where a call is inlined, the type of a null is seen
  // as what it is an opaque alias of.
  private def void(topic: Type)(using Quotes): Boolean =
    def undefined: Boolean = topic.dealias match
      case Type.Constant(name: String) => name == "undefined"
      case _                           => false

    topic =:= Type[Unset] || topic.dealias <:< Type[Null] || undefined

  // The foreign type a value is of when it is present, if a foreign type is of a value which
  // may be absent.
  private def mandatory(topic: Type)(using Quotes): Optional[Type] =
    val all: List[Type] = parts(topic)

    all.filter(!void(_)) match
      case first :: more if more.size + 1 < all.size => more.fold(first)(Type.Union(_, _))
      case _                                         => Unset

  private def optional(topic: Type)(using Quotes): Type = topic.absolve match
    case '[topic] => Type[Optional[topic]]

  // The type of a value which may be absent when it is present, or a halt for one which is
  // never absent.
  private def inner(self: Term of Foreign, topic: Type)(using Quotes): Type =
    mandatory(topic).or:
      halt(m"this is a ${named(topic)}, which is never absent", self.position)

  private def member(self: Term of Foreign, name: Text)(using Quotes)
  :   Term of Foreign.Expression =

    '{Foreign.Expression.Select($self.expr, ${Term(name.s)}.tt, "Optional".tt)}

  // Whether a value which may be absent is present, or is absent.
  def presence(self: Term of Foreign, negated: Boolean): Macro[Foreign] =
    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    inner(self, topic)

    typed
      ( member(self, if negated then t"absent" else t"present"),
        located(Type[Foreign], Type.Constant("boolean"), origin, locus) )

  // What is given in place of an absent value is part of the navigation, which is made whole
  // before any of it is done: a promise which is waited for there has been waited for by the
  // time the value is found present or absent, and so whether or not it is absent. That is
  // never what was meant, and it is rejected.
  private def unwaited(default: Term, method: Text)(using Quotes): Unit =
    val waits: List[Tree] = default.sweep:
      case waited @ Term.Select(_, t"await") => waited

    if !waits.nil then
      halt
        ( m"""
            a promise which is waited for in what $method gives in place of an absent value is
            waited for whether or not the value is absent: give the promise itself where a
            promise is what is wanted, as the value of a `promise` block is, or read the value
            with `call` and choose between the two in a conditional
          """,
          default.position )

  // A value which may be absent, or another in its place. The other is of a type the value
  // could be, or the result is of either type.
  def otherwise(self: Term of Foreign, default: Term of Any): Macro[Foreign] =
    unwaited(default, t"or")
    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    val present: Type = inner(self, topic)
    val (expression, other) = operand(default, origin, t"or")
    val ancestry: Map[Text, List[Text]] = lexicon(origin, locus).ancestry

    // A value of a type which inherits from the type of the value it stands for is one.
    val inherits: Boolean = (other, present) match
      case (Type.Constant(one: String), Type.Constant(base: String)) =>
        ancestry.at(one.tt).or(Nil).has(base.tt)

      case _ =>
        false

    val result: Type = if other <:< present || inherits then present else Type.Union(present, other)

    typed
      ( '{Foreign.Expression.Apply(${member(self, t"or")}, scala.List($expression))},
        located(Type[Foreign], result, origin, locus) )

  // What a function yields when it is given a value which may be absent, and is not. The
  // function must be able to take the value: it declares the value's type, or one that type
  // inherits from, or, on trust, one which inherits from it.
  private def handed[parameter: Lucid]
    ( self: Term of Foreign, lambda: Term of (parameter => Any) )
    ( using Quotes )
  :   Type =

    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    val present: Type = inner(self, topic)
    val taken: Type = topicOf(Type[parameter], origin, t"a function", lambda.position)
    val ancestry: Map[Text, List[Text]] = lexicon(origin, locus).ancestry

    val related: Boolean = (present, taken) match
      case (Type.Constant(one: String), Type.Constant(other: String)) =>
        ancestry.at(one.tt).or(Nil).has(other.tt) || ancestry.at(other.tt).or(Nil).has(one.tt)

      case _ =>
        false

    if !(present <:< taken || related) then
      halt(m"the function cannot take the ${named(present)} which this is", lambda.position)

    val applied: Term of Any = '{$lambda(???)}
    yielded(applied.betaReduce.tpe.widen, origin, lambda.position)

  def bound[parameter: Lucid](self: Term of Foreign, lambda: Term of (parameter => Any))
  :   Macro[Foreign] =

    val (_, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    val made: Type = handed[parameter](self, lambda)
    val function0: Term of Any = lambda.narrow[Any]
    val target = member(self, t"let")

    typed
      ( '{Foreign.Expression.Apply($target, scala.List(Foreign.Expression.Literal($function0)))},
        located(Type[Foreign], optional(mandatory(made).or(made)), origin, locus) )

  def laid[parameter: Lucid]
    ( self: Term of Foreign, default: Term of Any, lambda: Term of (parameter => Any) )
  :   Macro[Foreign] =

    unwaited(default, t"lay")
    val (_, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))
    val made: Type = handed[parameter](self, lambda)
    val (expression, other) = operand(default, origin, t"lay")
    val result: Type = if other <:< made then made else Type.Union(made, other)
    val function0: Term of Any = lambda.narrow[Any]
    val target = member(self, t"lay")

    val operands: Term of scala.collection.immutable.List[Foreign.Expression] =
      '{scala.List($expression, Foreign.Expression.Literal($function0))}

    typed
      ( '{Foreign.Expression.Apply($target, $operands)},
        located(Type[Foreign], result, origin, locus) )

  // The foreign type a promise settles as, if a foreign type is one of a promise.
  private def settled(topic: Type)(using Quotes): Optional[Type] = topic.dealias match
    case Type.Refinement(parent, t"Transport", inner) => parent.dealias match
      case Type.Constant("Promise") => inner
      case _                        => Unset

    case _ =>
      Unset

  // A foreign type, as it is named in a message.
  private def named(topic: Type)(using Quotes): Text = topic.dealias match
    case Type.Constant(name: String) => name.tt
    case other                       => other.show

  private def promised(inner: Type)(using Quotes): Type =
    Type.Refinement(Type.Constant("Promise"), t"Transport", inner)

  // What a promise of a value settles as. A promise which is given a promise settles as what
  // that one does, so a value which is either a value or a promise of one, as a value which
  // is taken from a cache or else fetched is, is a promise of the one type.
  private def flattened(topic: Type)(using Quotes): Type = topic.dealias match
    case Type.Union(left, right) =>
      val one: Type = flattened(left)
      val other: Type = flattened(right)
      if one =:= other then one else Type.Union(one, other)

    case other =>
      settled(other).lay(other)(flattened(_))

  // The foreign type of what a function yields: nothing, of one which yields no value.
  private def yielded(result: Type, origin: Type, position: Position)(using Quotes): Type =
    if result =:= Type[Unit] then Type.Constant("undefined")
    else topicOf(result, origin, t"a promise", position)

  // A promise waited for: what it settles as is held as a foreign value of the type the
  // definitions say it is.
  def await(self: Term of Foreign): Macro[Foreign] =
    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))

    val inner = settled(topic).or:
      halt(m"only a promise can be waited for, and this is a ${named(topic)}")

    located(Type[Foreign], inner, origin, locus).absolve match
      case '[type held <: Foreign; held] => materializerFor(origin).await[held](self)

  // A navigation, made, as a foreign value of its own type which holds what it yielded.
  def held(self: Term of Foreign): Macro[Foreign] =
    val (_, origin) = receiver(self)

    self.tpe.widen.absolve match
      case '[type result <: Foreign; result] => materializerFor(origin).materialize[result](self)

  def recalled(held: Term of Foreign, shape: Term of Foreign): Macro[Foreign] =
    shape.tpe.widen.absolve match
      case '[type result <: Foreign; result] => '{Universal.cast[result]($held)}

  // A block as a foreign promise of its value, in the ecosystem `origin`.
  def async[origin: Lucid, result: Lucid](body: Term of result): Macro[Foreign] =
    val origin: Type = Type[origin]
    // The block's own type is read, where it is a foreign value's: the type it was given
    // in a quote was settled before its navigations had foreign types.
    val made: Type = if body.tpe.widen <:< Type[Foreign] then body.tpe.widen else Type[result]
    val topic = promised(flattened(yielded(made, origin, body.position)))
    val promise: Term of Any = materializerFor(origin).async[result](body).narrow[Any]

    typed
      ( '{Foreign.Expression.Literal($promise)},
        located(Type[Foreign], topic, origin, summonedLocus(origin)) )

  // A promise chained to a function, by its `then` or, for one which handles a failure, its
  // `catch`. The function must be able to take what the promise settles as; one which handles
  // a failure is given a value of no known type.
  //
  // What the function yields is read from its body, and not from its type: in a quote, its
  // type was settled before the navigations in its body had the foreign types they have here.
  def chained[parameter: Lucid]
    ( self: Term of Foreign, lambda: Term of (parameter => Any), recovery: Boolean )
  :   Macro[Foreign] =

    val (topic, origin) = receiver(self)
    val locus = receiverLocus(self).or(summonedLocus(origin))

    val inner: Type = settled(topic).or:
      halt(m"only a promise can be chained to a function, and this is a ${named(topic)}")

    val declared: List[Type] = List(Type[parameter])
    val applied: Term of Any = '{$lambda(???)}
    val result: Type = applied.betaReduce.tpe.widen

    val ancestry: Map[Text, List[Text]] =
      locus.lay(Map[Text, List[Text]]()): locus => ancestors(origin, locusText(locus))

    def related(left: Type, right: Type): Boolean = (left, right) match
      case (Type.Constant(one: String), Type.Constant(other: String)) =>
        ancestry.at(one.tt).or(Nil).has(other.tt) || ancestry.at(other.tt).or(Nil).has(one.tt)

      case _ =>
        false

    declared.each: parameter =>
      val taken = topicOf(parameter, origin, t"a promise", lambda.position)

      if !recovery && !(inner <:< taken || related(inner, taken)) then
        halt
          ( m"the function cannot take the ${named(inner)} which the promise settles as",
            lambda.position )

    val made = yielded(result, origin, lambda.position)
    val flat = flattened(made)

    if recovery && !(flat <:< inner || related(flat, inner)) && !(result =:= Type[Unit]) then
      halt
        ( m"the function must yield the ${named(inner)} which the promise settles as",
          lambda.position )

    val member: Text = if recovery then t"catch" else t"then"
    val function0: Term of Any = lambda.narrow[Any]

    val target: Term of Foreign.Expression =
      '{Foreign.Expression.Select($self.expr, ${Term(member.s)}.tt, "Promise".tt)}

    typed
      ( '{Foreign.Expression.Apply($target, scala.List(Foreign.Expression.Literal($function0)))},
        located(Type[Foreign], if recovery then topic else promised(flat), origin, locus) )

  // An assignment to an attribute of a foreign value: the value is checked against the
  // attribute's type as an argument is against a parameter's, and the backend makes it.
  def update(self: Term of Foreign, field: Term of String, value: Term of Any): Macro[Unit] =
    val fieldName = field.value.or(halt(m"the name of a member must be a literal")).tt
    val (topicType, origin) = receiver(self)
    val topic = topicName(topicType)
    val (typeMembers, locus) = prototypes(self, origin, topic)

    val signature = typeMembers(fieldName).or:
      halt(m"the foreign type $topic has no member $fieldName")

    if signature.parameters.present
    then halt(m"$fieldName is a method of $topic, and cannot be assigned to")

    if !signature.writable then halt(m"$fieldName is a member of $topic which can only be read")
    available(topic, origin, locus)

    val tree = argTree(value, origin, signature.result, fieldName, lexicon(origin, locus))

    materializerFor(origin).assign(self, fieldName, tree)

  // Builds an `Interface { type Form = form; type Locus = <locus> }` value from the definitions
  // path's singleton type, shared by both `apply` overloads.
  private def interfaceOf[form: Lucid](locus: Type): Macro[Interface] =
    Type.Refinement(Type.Refinement(Type[Interface], t"Form", Type[form]), t"Locus", locus)
    . absolve match
      case '[type result <: Interface; result] =>
        '{Universal.cast[result](new Interface {})}

  // The `Locative` overload: read the `Locus` singleton path type from the argument (a hellenism
  // `Resource`, or any other value carrying a `Locus`).
  def interface[form: Lucid](resource: Term of Locative): Macro[Interface] =
    val members = (refinements(resource.tpe) ++ refinements(resource.tpe.widen)).to(Map)

    interfaceOf[form]:
      members(t"Locus").or:
        halt(m"the resource does not carry a singleton path type (it has no `Locus`)")

  // The `String` overload: the path is given directly as a string literal, needing no hellenism.
  def interfaceFromPath[form: Lucid](path: Term of String): Macro[Interface] =
    interfaceOf[form]:
      Type.Constant(path.value.or(halt(m"the definitions path must be a string literal")))

  def root[name <: Label: Lucid, origin: Lucid]: Macro[Foreign] =
    val name = Type[name] match
      case Type.Constant(name: String) =>
        name

      case _ =>
        halt(m"the foreign type name must be a string literal type")

    // Record the definitions path in the root's type when an `Interface` is in scope here; a
    // root without one still navigates (each step summons the `Interface` afresh), but offers
    // no dynamic completions.
    typed
      ( '{Foreign.Expression.Reference(${Term(name)}.tt)},
        located(Type[Foreign], Type.Constant(name), Type[origin], summonedLocus(Type[origin])) )
