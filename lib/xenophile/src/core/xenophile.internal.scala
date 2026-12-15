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

    harmlessly(Universal.cast[Dialect](Class.forName(className).nn.getField("MODULE$").nn.get(null).nn))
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
      case Term.TypeApply(Term.Select(body, t"asInstanceOf"), _*) => strip(body)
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

    case _ =>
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
  private def reprOf(foreign: Foreign.Type)(using Quotes): Type = foreign match
    case Foreign.Type.Named(name) =>
      Type.Constant(name.s)

    case Foreign.Type.Union(members) =>
      val types: List[Type] = members.map(reprOf)

      // `reduce` is total only on a `Populated` receiver; a parsed union always has members,
      // so the empty branch is unreachable.
      types.occupied.lay(Type.untyped[Nothing]): nonEmpty =>
        nonEmpty.reduce(Type.Union(_, _))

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
      (arg.tpe.widen, origin).absolve match
        case ('[type value; value], '[type ecosystem <: Ecosystem; ecosystem]) =>
          val interoperable = interoperableFor(arg.tpe, origin, method, arg.position)

          val instance: Term of (value is Interoperable in ecosystem) =
            interoperable.narrow[value is Interoperable in ecosystem]

          val typed: Term of value = arg.narrow[value]

          ( '{Foreign.converter[value, ecosystem](using $instance).apply($typed).expr},
            topicOf(arg.tpe, origin, method, arg.position) )

  // The `Interoperable` instance which says which foreign type a Scala type is in an ecosystem.
  private def interoperableFor(tpe: Type, origin: Type, method: Text, position: Position)
    ( using Quotes )
  :   Term =

    (tpe.widen, origin).absolve match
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

    val refined: Type =
      if tpe <:< Type[Foreign] then tpe.widen
      else interoperableFor(tpe, origin, method, position).tpe.widen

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

    val inherits: Boolean = (topic, wanted) match
      case (Type.Constant(name: String), Foreign.Type.Named(base)) =>
        ancestry.at(name.tt).or(Nil).has(base)

      case _ =>
        false

    topic <:< reprOf(wanted) || inherits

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
    val (expression, argTopic) = operand(arg, origin, method)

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
    val inherits: Boolean = (argTopic, paramType) match
      case (Type.Constant(name: String), Foreign.Type.Named(wanted)) =>
        ancestry.at(name.tt).or(Nil).has(wanted)

      case _ =>
        false

    val accepted: Boolean =
      argTopic <:< paramTopic || okArm.lay(false)(argTopic <:< _) || pointerOk || inherits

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

  def select(self: Term of Foreign, field: Term of String): Macro[Foreign] =
    val fieldName = field.value.or(halt(m"the name of a member must be a literal")).tt
    val (topicType, origin) = receiver(self)
    val topic = topicName(topicType)
    val (typeMembers, locus) = prototypes(self, origin, topic)

    val signature = typeMembers(fieldName).or:
      halt(m"the foreign type $topic has no member $fieldName")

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
  private val arrayConstructors: Set[Text] =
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

    val parameters = signature.parameters.or:
      halt(m"$fieldName is not a method of $topic")

    val target: Term of Foreign.Expression =
      '{Foreign.Expression.Select($self.expr, ${Term(fieldName.s)}.tt, ${Term(topic.s)}.tt)}

    // `Expression.Apply` takes a stdlib `List`, which `navigation` reads back as a tree.
    val operands =
      passed(arguments, parameters, signature.optional, fieldName, origin, lexicon(origin, locus))

    typed
      ( '{Foreign.Expression.Apply($target, scala.List($operands*))},
        located(Type[Foreign], reprOf(signature.result), origin, locus) )

  // The arguments of a call, each checked against the parameter it is given to. As many of
  // the last parameters as are `optional` may be left without one.
  private def passed
    ( arguments:  Term of Variadic[Any],
      parameters: List[Foreign.Type],
      optional:   Int,
      method:     Text,
      origin:     Type,
      lexicon:    Lexicon )
    ( using Quotes )
  :   Term of Variadic[Foreign.Expression] =

    val args = arguments match
      case Term.Variadic(terms) => terms

      case _ =>
        halt(m"the arguments to $method must be passed directly")

    val most: Int = parameters.size
    val least: Int = most - optional

    if args.size > most || args.size < least then
      if optional == 0 then halt(m"$method expects $most arguments, not ${args.size}")
      else halt(m"$method expects from $least to $most arguments, not ${args.size}")

    val argTrees: List[Term of Foreign.Expression] = args.zip(parameters).map: (arg, paramType) =>
      argTree(arg, origin, paramType, method, lexicon)

    Term.variadic[Foreign.Expression](argTrees)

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

    val operands =
      passed
        ( arguments,
          prototype.parameters.or(Nil),
          prototype.optional,
          topic,
          origin,
          lexicon(origin, locus) )

    typed
      ( '{Foreign.Expression.Construct(${Term(topic.s)}.tt, scala.List($operands*))},
        located(Type[Foreign], Type.Constant(topic.s), origin, locus) )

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
    val topic = promised(yielded(made, origin, body.position))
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
    val flat = settled(made).or(made)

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
