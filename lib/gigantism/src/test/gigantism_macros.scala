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
package gigantism

import scala.quoted.Quotes

import soundness.*
// These macros count the members a symbol has, a handful, to report the number to a test.
import dysasymptotics.linearSize

// What a term known by a bound is selected from: a plain class, a generic one, an exclusive
// capability and a shared one.
class Lantern(val wick: Int):
  def burn(hours: Int, dimly: Boolean): Int = if dimly then wick - hours else wick - 2*hours

extension (lantern: Lantern) def glow: Int = lantern.wick*10

class Casket[content](val content: content):
  def open(): content = content

final class Wand(private var charge: Int) extends scala.caps.ExclusiveCapability, scala.caps.Stateful:
  val length: Int = 13
  update def wave(times: Int): Int =
    charge -= times
    charge

  inline update def flick(): Int = wave(1)

trait Charm extends scala.caps.Control:
  def strength: Int
  def cast(victim: Text): Text

// Types of several kinds: one which takes a type constructor, one whose argument is bounded,
// and one whose argument is bounded by its own application.
trait Chorus[stage[_]]
trait Sonnet[line <: Text]
trait Rival[self <: Rival[self]]

object Macros:
  private def lift(text: Text): Macro[Text] = '{${Term(text.s)}.tt}

  // The kind of a type, as it is written.
  def kinded[topic <: AnyKind: Lucid]: Macro[Text] = lift(Type[topic].kind.show)

  // The kind of a type by its shape, with the names and the variances of its parameters.
  def shaped[topic <: AnyKind: Lucid]: Macro[Text] =
    val description: Text = Type[topic].kind match
      case Kind.Indefinite() =>
        t"indefinite"

      case Kind.Proper(_, _) =>
        t"proper"

      case kind@Kind.Constructor(parameters, Kind.Proper(_, _)) =>
        val variances = parameters.map: parameter =>
          parameter.variance match
            case Kind.Variance.Covariant     => t"+${parameter.name}"
            case Kind.Variance.Contravariant => t"-${parameter.name}"
            case Kind.Variance.Invariant     => parameter.name
            case Kind.Variance.Bivariant     => t"±${parameter.name}"

        t"${kind.arity}: ${variances.join(t", ")}"

      case _ =>
        t"other"

    lift(description)

  // Whether a type constructor may be applied to an argument.
  def applicable[constructor <: AnyKind: Lucid, argument <: AnyKind: Lucid]: Macro[Boolean] =
    Term(Type[constructor].applicable(Type[argument]))

  // Whether a type is of the kind of another.
  def admitted[model <: AnyKind: Lucid, topic <: AnyKind: Lucid]: Macro[Boolean] =
    Term(Type[model].kind.admits(Type[topic]))

  // Whether every type of the kind of one type is of the kind of another.
  def subkind[topic <: AnyKind: Lucid, model <: AnyKind: Lucid]: Macro[Boolean] =
    Term(Type[topic].kind <:< Type[model].kind)

  // Describes the shape of an expression, matching on the tree alone.
  def shape(term: Term of Int): Macro[Text] =
    val description: Text = term.uninlined match
      case term@Term.Apply(function@Term.Select(qualifier, name), _*) =>
        val application: Term.Apply of Int = term
        val selection: Term.Select = function
        t"apply ${qualifier.show} $name ${application.args.size}"

      case Term.Apply(_, _*)    => t"apply"
      case Term.Select(_, name) => t"select $name"
      case Term.Ident(name)     => t"ident $name"
      case Term.Literal(value)  => t"literal ${Universal.toString(value).tt}"
      case _                    => t"other"

    lift(description)

  // Swaps the operands of an addition, matching on a quote.
  def swap(term: Term of Int): Macro[Int] = term match
    case '{ ($left: Int) + ($right: Int) } => '{$right + $left}
    case _                                => term

  // Describes a type by its shape.
  def typeShape[topic <: AnyKind](tpe: Type of topic): Macro[Text] =
    val description: Text = tpe match
      case tpe@Type.Applied(Type.Ref(name), _*) =>
        val applied: Type.Applied = tpe
        t"applied $name ${applied.args.size}"

      case Type.Ref(name) => t"ref $name"
      case _             => t"other"

    lift(description)

  // Builds a value of a type which is known only as a `Type of topic`.
  def none[topic: Lucid]: Macro[Option[topic]] = '{Option.empty[topic]}

  // Describes the definition a type refers to, by its kind.
  def kind[topic <: AnyKind](tpe: Type of topic): Macro[Text] =
    val description: Text = tpe.symbol.lay(t"none"):
      case Symbol.Class(symbol) =>
        val owner = symbol.owner.lay(t"nothing")(_.name)
        val companion = symbol.companion.lay(t"no companion"):
          case Symbol.Module(module) => t"companion ${module.name}"
          case _                     => t"no companion"

        t"class ${symbol.name} in $owner, $companion, as ${symbol.tpe.show}"

      case Symbol.Alias(symbol) => t"alias ${symbol.name}"
      case symbol               => t"other ${symbol.name}"

    lift(description)

  // Describes the definition a term refers to, by its kind.
  // A term known by a bound on its type is passed, collected and returned with no conversion.
  private def describe(term: Term of (? <: Matchable)): Macro[String] =
    '{Universal.toString($term)}
  def described(term: Term of Int): Macro[String] = describe(term)

  def gathered(first: Term of Int, second: Term of String): Macro[List[Any]] =
    val terms: List[Term of (? <: Any)] = List(first, second)
    Term.list[Any](terms)

  def answer: Macro[Int] = '{42}

  def fallback(term: Term of Int): Macro[Optional[Int]] =
    val found: Optional[Term of Int] = term.value.let(_ => term)
    found.or('{Unset})

  def termKind(term: Term of Any): Macro[Text] =
    val description: Text = term.uninlined.symbol.lay(t"none"):
      case Symbol.Method(symbol) => t"method ${symbol.name}"
      case Symbol.Module(symbol) => t"module ${symbol.name}"
      case Symbol.Field(symbol)  => t"field ${symbol.name}, as ${symbol.ref.show}"
      case symbol                => t"other ${symbol.name}"

    lift(description)

  // Describes each case of a partial function by the shape of its pattern.
  def cases(function: Term of PartialFunction[Any, Any]): Macro[Text] =
    def describe(pattern: Pattern): Text = pattern match
      case Pattern.Wildcard()                 => t"wildcard"
      case Pattern.Sequence()                 => t"sequence"
      case Pattern.Bind(symbol, inner)        => t"bind ${symbol.name} (${describe(inner)})"
      case Pattern.Typed(inner, tpe)          => t"typed (${describe(inner)})"
      case Pattern.Gathered(inner)            => t"gathered (${describe(inner)})"
      case Pattern.Alternatives(patterns*)    => t"alternatives ${patterns.size}"

      case Pattern.Extractor(_, patterns*) =>
        t"extractor ${patterns.size} (${patterns.map(describe(_)).join(t", ")})"

      case Pattern.Value(Term.Literal(value)) => t"literal ${Universal.toString(value).tt}"
      case Pattern.Value(term)                => t"value ${term.show}"
      case _                                  => t"other"

    val description: Text = function.uninlined match
      case Term.Lambda(parameters, Term.Match(_, cases)) =>
        val shapes = cases.map: clause =>
          val guard = clause.guard.lay(t"")(_ => t" if")
          t"${describe(clause.pattern)}$guard"

        shapes.join(t"; ")

      case other =>
        t"not a partial function: ${other.show}"

    lift(description)

  // Builds a `match` of a number from cases which are made, not written.
  def numeral(number: Term of Int): Macro[Text] =
    val bind = Pattern.Bind("other".tt, Type[Int], Pattern.Wildcard())
    val other: Term of Int = bind.symbol.ref.narrow[Int]
    val large: Term of Boolean = '{$other > 100}
    val few = Pattern.Alternatives(Pattern.Value(Term(2)), Pattern.Value(Term(3)))

    val cases: List[Term.Case] =
      List
        ( Term.Case(Pattern.Value(Term(1)), lift(t"one")),
          Term.Case(few, lift(t"few")),
          Term.Case(bind, large, lift(t"many")),
          Term.Case(Pattern.Typed(Pattern.Wildcard(), Type[Int]), lift(t"some")) )

    Term.Match(number, cases).narrow[Text]

  // Builds a loop over two local variables: the sum of the numbers up to a limit.
  def triangle(limit: Term of Int): Macro[Int] =
    val total = Definition.Var("total".tt, Type[Int], Term(0))
    val index = Definition.Var("index".tt, Type[Int], Term(1))
    val sum: Term of Int = total.ref.narrow[Int]
    val next: Term of Int = index.ref.narrow[Int]
    val condition: Term of Boolean = '{$next <= $limit}
    val unit: Term of Unit = '{()}

    val add = Term.Assign(total.ref, '{$sum + $next})
    val advance = Term.Assign(index.ref, '{$next + 1})
    val step = Term.Block(List(add, advance), unit)

    Term.Block(List(total, index, Term.While(condition, step)), total.ref).narrow[Int]

  // Builds a local method, with a local value in its body, and calls it twice.
  def quadrupled(number: Term of Int): Macro[Int] =
    val double = Definition.Method("double".tt, List("value".tt -> Type[Int]), Type[Int]):
      arguments => arguments.absolve match
        case argument :: _ =>
          val value: Term of Int = argument.narrow[Int]
          val copy = Definition.Val("copy".tt, Type[Int], '{$value + 0})
          val second: Term of Int = copy.ref.narrow[Int]
          val small: Term of Boolean = '{$value == 0}
          Term.Block(List(copy), Term.If(small, Term(0), '{$value + $second}))

    val once = Term.Apply(double.ref, number)
    Term.Block(List(double), Term.Apply(double.ref, once)).narrow[Int]

  // Builds a function of three parameters, and applies it.
  def summed(first: Term of Int, second: Term of Int, third: Term of Int): Macro[Int] =
    val parameters = List("first".tt, "second".tt, "third".tt).map(_ -> Type[Int])

    val function = Term.Lambda(parameters, Type[Int]): arguments =>
      arguments.fold[Term of Int]('{0}): (sum, next) =>
        val addend: Term of Int = next.narrow[Int]
        '{$sum + $addend}

    Term.Apply(function.select("apply".tt), first, second, third).narrow[Int]

  // The names of the parameters of a function literal.
  def parameters(function: Term of Any): Macro[Text] =
    val description: Text = function.uninlined match
      case Term.Lambda(parameters, _) => parameters.map(_.name).join(t", ")
      case other                      => t"not a function literal"

    lift(description)

  // Every string literal in a term, wherever it is.
  def strings(term: Term of Any): Macro[List[Text]] =
    val found: List[Text] = term.sweep { case Term.Literal(text: String) => text.tt }
    Term.list[Text](found.map(lift(_)))

  // The number of names a term refers to, and the number of parts it is directly made of.
  def names(term: Term of Any): Macro[Int] =
    val count = term.fold(0): (count, next) =>
      next match
        case Term.Ident(_) => count + 1
        case _             => count

    Term(count)

  def parts(term: Term of Any): Macro[Int] =
    Term(term.uninlined.children.size)

  // The same term, with one added to each of its integer literals.
  def bumped(term: Term of Int): Macro[Int] =
    term.rewrite { case Term.Literal(value: Int) => Term(value + 1) }

  // The shapes which are found in a term, each once.
  def forms(term: Term of Any): Macro[Text] =
    val found: List[Text] = term.sweep:
      case Term.If(_, _, _)         => t"if"
      case Term.While(_, _)         => t"while"
      case Term.Assign(_, _)        => t"assign"
      case Term.Match(_, _)         => t"match"
      case Term.This(_)             => t"this"
      case Term.New(_)              => t"new"
      case Term.Closure(_)          => t"closure"
      case Term.Repeated(_*)        => t"repeated"
      case Definition.Method(_, _)  => t"def"
      case Definition.Val(_, _)     => t"val"

    lift(found.distinct.join(t" "))

  // Function types, and a type constructor, which are made from their parts.
  def arrows[first: Lucid, second: Lucid, result: Lucid]: Macro[Boolean] =
    val function = Type.function(List(Type[first], Type[second]), Type[result])
    val contextual = Type.contextual(List(Type[first]), Type[result])

    Term:
      function =:= Type[(first, second) -> result] && contextual =:= Type[first ?-> result]

  def constructed[topic: Lucid]: Macro[Boolean] =
    val lambda = Type.Lambda("element".tt): arguments =>
      arguments.absolve match
        case element :: _ => Type.Applied(Type[Option], Type.Applied(Type[Option], element))

    Term(Type.Applied(lambda, Type[topic]).dealias =:= Type[Option[Option[topic]]])

  def bounded[topic: Lucid]: Macro[Boolean] =
    val wildcard = Type.Applied(Type[Option], Type.Bounds(Type[Nothing], Type[topic]))

    val upper = wildcard match
      case Type.Applied(_, Type.Bounds(_, upper)) => upper =:= Type[topic]
      case _                                      => false

    Term(upper && Type[Option[topic]] <:< wildcard && !(Type[Option[Any]] <:< wildcard))

  // The signature of the method of a given name which a type's class declares.
  def signature[topic: Lucid](name: Term of String): Macro[Text] =
    val method = name.value.let: name =>
      Type[topic].classSymbol.let(_.method(name.tt))

    val description: Text = method.lay(t"no method"): method =>
      Type[topic].memberType(method) match
        case tpe@Type.Method(parameters, result) =>
          val text = if result =:= Type[Text] then t"Text" else t"another type"
          t"(${tpe.names.join(t", ")}) ${parameters.size} => $text"

        case _ =>
          t"not a method"

    lift(description)

  def prefixed[topic: Lucid]: Macro[Boolean] =
    val prefix: Boolean = Type[topic] match
      case ref: Type.Ref => ref.prefix.present
      case _             => false

    Term(prefix)

  // A definition which is found by its name in full.
  def lookup(name: Term of String): Macro[Text] =
    val text: Text = name.value.or(halt(m"the name must be a literal")).tt
    val found: Optional[Symbol] = Symbol.Class.named(text)
    val module: Optional[Symbol] = Symbol.Module.named(text)
    val method: Optional[Symbol] = Symbol.Method.named(text)

    val description: Text =
      found.let { symbol => t"class ${symbol.fullName}" }
      . or(module.let { symbol => t"object ${symbol.fullName}" })
      . or(method.let { symbol => t"method ${symbol.name}" })
      . or(t"nothing")

    lift(description)

  // What each value of a class was declared to be.
  def adjectives[topic: Lucid]: Macro[Text] =
    val symbol = Type[topic].classSymbol.or(halt(m"not a class"))

    val fields = symbol.values.map: field =>
      val words: List[Text] =
        List
          ( if field.mutable then t"mutable" else t"",
            if field.contextual then t"contextual" else t"",
            if field.restricted then t"restricted" else t"",
            if field.parameter then t"parameter" else t"",
            if field.synthetic then t"synthetic" else t"" )

      t"${field.name}:${words.filter(_ != t"").join(t"+")}"

    val kinds: List[Text] =
      List
        ( if symbol.sealedClass then t"sealed" else t"open",
          if symbol.interface then t"trait" else t"class",
          if symbol.enumeration then t"enumeration" else t"plain",
          t"types ${symbol.typeMembers.map(_.name).join(t",")}" )

    lift(t"${kinds.join(t" ")} ${fields.join(t" ")}")

  // The name of the definition the macro is expanded in.
  def enclosing: Macro[Text] = lift(Symbol.enclosing.name)

  // Whether there is a given instance of a type held as a value, and why not; and whether
  // there is another when the one which is found is ignored.
  def available[topic: Lucid]: Macro[Text] =
    val tpe: Type = Type[topic]

    val description: Text = Term.summon(tpe).lay(t"missing: ${Term.unavailable(tpe).or(t"")}"):
      instance =>
        val again = instance.underlying.symbol.let(Term.summon(tpe, _))
        if again.present then t"found twice" else t"found once"

    lift(description)

  // A term made from another: ascribed a type, selected from by name, beta-reduced, and put
  // in place of the body of an inlined argument.
  def ascribed(term: Term of Int): Macro[Text] =
    lift(Term.Typed(term, Type[AnyVal]).tpe.show)

  def lengthOf(text: Term of String): Macro[Int] =
    Term.Apply(text.select("length".tt)).narrow[Int]

  def reduced(number: Term of Int): Macro[Boolean] =
    val application: Term of Int = '{((value: Int) => value + 1)($number)}
    Term(application.betaReduce.sweep { case Term.Closure(_) => () } == List())

  def replaced(term: Term of Int): Macro[Int] = term match
    case inlined: Term.Inlined =>
      if inlined.call.present then Term(-2) else inlined.wrap(Term(7)).narrow[Int]

    case _ =>
      Term(-1)

  // The symbols of a Java class: how many methods of a name it has, and how many the object
  // of its statics has; how many constructors it declares; and what one of its methods gives.
  private def classOf[topic: Lucid](using Quotes): Symbol.Class =
    Type[topic].classSymbol.or(halt(m"the type is not a class"))

  private def literal(name: Term of String)(using Quotes): Text =
    name.value.or(halt(m"the name must be a literal")).tt

  def overloads[topic: Lucid](name: Term of String): Macro[Int] =
    Term(classOf[topic].methods(literal(name)).size)

  def statics[topic: Lucid](name: Term of String): Macro[Int] =
    Term(classOf[topic].companion.lay(-1) { module => module.methods(literal(name)).size })

  def constructors[topic: Lucid]: Macro[Int] =
    Term(classOf[topic].constructors.size)

  def packaged(name: Term of String): Macro[Int] =
    val found = Symbol.Package.named("gigantism".tt).lay(-1): scope =>
      scope.methods(literal(name)).size

    Term(found)

  def yielded[topic: Lucid](name: Term of String): Macro[Text] =
    val method = List.iterator(classOf[topic].methods(literal(name))).next()

    val description: Text = method.result match
      case Type.Flexible(underlying) => t"flexible ${underlying.show}"
      case Type.Union(left, right)   => t"either ${left.show} or ${right.show}"
      case other                     => t"definite ${other.show}"

    lift(description)

  // What restricts each of the methods a class declares, and whether the class is Java's.
  def access[topic: Lucid]: Macro[Text] =
    val symbol = classOf[topic]

    val methods = symbol.ownMethods.filter: method =>
      !method.synthetic && method.name != t"<init>"

    val described = methods.map: method =>
      val scope = method.within.lay(t"") { scope => t" within ${scope.name}" }

      val kind =
        if method.guarded then t"guarded" else if method.restricted then t"restricted" else t"open"

      t"${method.name}:$kind$scope"

    lift(t"${if symbol.foreign then t"foreign" else t"native"} ${described.join(t" ")}")

  // Terms which are made from a Java class's symbols: a static field read, an instance made by
  // one of several constructors, an overload chosen by its argument, and a repeated argument
  // whose element type is held as a value.
  def staticValue[topic: Lucid](name: Term of String): Macro[Int] =
    val module = classOf[topic].companion.or(halt(m"the class has no statics"))
    val field = module.value(literal(name)).or(halt(m"the class has no such static"))
    module.ref.select(field).narrow[Int]

  def built(text: Term of String): Macro[String] =
    val builder = Symbol.Class.named("java.lang.StringBuilder".tt).or(halt(m"no such class"))

    val textual = List.iterator(builder.constructors).find: constructor =>
      val parameters = List.iterator(constructor.parameters).flatMap(List.iterator(_)).toList
      parameters.length == 1 && Type[String] <:< parameters.head.info

    val constructor = textual.getOrElse(halt(m"no such constructor"))

    Term.Apply(Term.construct(builder.tpe, constructor, text).select("toString".tt))
    . narrow[String]

  def chosen(number: Term of Int): Macro[String] =
    val string = classOf[String].companion.or(halt(m"the class has no statics"))
    '{${string.ref.call("valueOf".tt)(number).narrow[String | Null]}.nn}

  def listed(first: Term of Int, second: Term of Int): Macro[Int] =
    val module = Symbol.Module.named("scala.collection.immutable.List".tt).or(halt(m"no list"))
    val constructor = Term.TypeApply(module.ref.select("apply".tt), Type[Int])
    val made = Term.Apply(constructor, Term.variadic(Type[Int], List[Term](first, second)))
    '{${made.narrow[scala.collection.immutable.List[Int]]}.sum}

  // A term known by a bound is selected from as a value of its bound.
  def burnt(lantern: Term of (? <: Lantern)): Macro[Int] =
    '{$lantern.burn(2, true)}

  def wick(lantern: Term of (? <: Lantern)): Macro[Int] = '{$lantern.wick}
  def glowing(lantern: Term of (? <: Lantern)): Macro[Int] = '{$lantern.glow}

  def opened[content: Lucid](casket: Term of (? <: Casket[content])): Macro[content] =
    '{$casket.open()}

  def tracked(lantern: Term of (? <: Lantern^)): Macro[Int] =
    '{$lantern.burn(1, false)}

  def waved(wand: Term of (? <: Wand)): Macro[Int] = '{$wand.wave(3)}
  def flicked(wand: Term of (? <: Wand)): Macro[Int] = '{$wand.flick()}
  def wandLength(wand: Term of (? <: Wand)): Macro[Int] = '{$wand.length}
  def strength(charm: Term of (? <: Charm)): Macro[Int] = '{$charm.strength}

  def cast(charm: Term of (? <: Charm), victim: Term of Text): Macro[Text] =
    '{$charm.cast($victim)}

  // A given instance is a term known by a bound, whatever kind of type it is sought as: a
  // plain class, a generic one, an exclusive capability, a shared one, a function.
  def givenBurn: Macro[Int] =
    Term.summon[Lantern].lay('{0})(lantern => '{$lantern.burn(2, true)})

  def givenCasket: Macro[Text] =
    val casket = Term.summon[Casket[Text]].or(halt(m"there is no casket"))
    '{$casket.open()}

  def givenWand: Macro[Int] =
    val wand = Term.summon[Wand].or(halt(m"there is no wand"))
    '{$wand.length}

  def givenCharm(victim: Term of Text): Macro[Text] =
    val charm = Term.summon[Charm].or(halt(m"there is no charm"))
    '{$charm.cast($victim)}

  def givenFunction: Macro[Int] =
    val function = Term.summon[Int => Lantern].or(halt(m"there is no function"))
    '{$function(7).wick}

  def givenCount: Macro[Int] = Term(Term.summonAll[Lantern].size)

  // A function and an array are terms known by a bound too: the type of each has a capture set,
  // which an exact topic cannot have.
  def applied(function: Term of (? <: Int => Lantern)): Macro[Int] =
    '{$function(4).wick}

  def first(array: Term of (? <: scala.Array[Int])): Macro[Int] = '{$array(0)}
  def size(data: Term of (? <: Data)): Macro[Int] = '{$data.length}

inline def burnt(inline lantern: Lantern): Int = ${Macros.burnt('lantern)}
inline def wick(inline lantern: Lantern): Int = ${Macros.wick('lantern)}
inline def glowing(inline lantern: Lantern): Int = ${Macros.glowing('lantern)}
inline def opened(inline casket: Casket[Text]): Text = ${Macros.opened[Text]('casket)}
inline def tracked(inline lantern: Lantern^): Int = ${Macros.tracked('lantern)}
inline def waved(inline wand: Wand): Int = ${Macros.waved('wand)}
inline def flicked(inline wand: Wand): Int = ${Macros.flicked('wand)}
inline def wandLength(inline wand: Wand): Int = ${Macros.wandLength('wand)}
inline def strength(inline charm: Charm): Int = ${Macros.strength('charm)}
inline def cast(inline charm: Charm, inline victim: Text): Text = ${Macros.cast('charm, 'victim)}
inline def givenBurn: Int = ${Macros.givenBurn}
inline def givenCasket: Text = ${Macros.givenCasket}
inline def givenWand: Int = ${Macros.givenWand}
inline def givenCharm(inline victim: Text): Text = ${Macros.givenCharm('victim)}
inline def givenFunction: Int = ${Macros.givenFunction}
inline def givenCount: Int = ${Macros.givenCount}
inline def applied(inline function: Int => Lantern): Int = ${Macros.applied('function)}
inline def first(inline array: scala.Array[Int]): Int = ${Macros.first('array)}
inline def size(inline data: Data): Int = ${Macros.size('data)}

inline def overloads[topic](inline name: String): Int = ${Macros.overloads[topic]('name)}
inline def statics[topic](inline name: String): Int = ${Macros.statics[topic]('name)}
inline def constructors[topic]: Int = ${Macros.constructors[topic]}
inline def packaged(inline name: String): Int = ${Macros.packaged('name)}
inline def yielded[topic](inline name: String): Text = ${Macros.yielded[topic]('name)}
inline def access[topic]: Text = ${Macros.access[topic]}
inline def staticValue[topic](inline name: String): Int = ${Macros.staticValue[topic]('name)}
inline def built(inline text: String): String = ${Macros.built('text)}
inline def chosen(inline number: Int): String = ${Macros.chosen('number)}
inline def listed(inline first: Int, inline second: Int): Int = ${Macros.listed('first, 'second)}
inline def cases(inline function: PartialFunction[Any, Any]): Text = ${Macros.cases('function)}
inline def numbered(inline number: Int): Text = ${Macros.numeral('number)}
inline def triangle(inline limit: Int): Int = ${Macros.triangle('limit)}
inline def quadrupled(inline number: Int): Int = ${Macros.quadrupled('number)}
inline def summed(inline first: Int, inline second: Int, inline third: Int): Int =
  ${Macros.summed('first, 'second, 'third)}

inline def parameters(inline function: Any): Text = ${Macros.parameters('function)}
inline def strings(inline value: Any): List[Text] = ${Macros.strings('value)}
inline def names(inline value: Any): Int = ${Macros.names('value)}
inline def parts(inline value: Any): Int = ${Macros.parts('value)}
inline def bumped(inline value: Int): Int = ${Macros.bumped('value)}
inline def forms(inline value: Any): Text = ${Macros.forms('value)}
inline def arrows[first, second, result]: Boolean = ${Macros.arrows[first, second, result]}
inline def constructed[topic]: Boolean = ${Macros.constructed[topic]}
inline def kinded[topic <: AnyKind]: Text = ${Macros.kinded[topic]}
inline def shaped[topic <: AnyKind]: Text = ${Macros.shaped[topic]}

inline def applicable[constructor <: AnyKind, argument <: AnyKind]: Boolean =
  ${Macros.applicable[constructor, argument]}

inline def admitted[model <: AnyKind, topic <: AnyKind]: Boolean =
  ${Macros.admitted[model, topic]}

inline def subkind[topic <: AnyKind, model <: AnyKind]: Boolean =
  ${Macros.subkind[topic, model]}
inline def bounded[topic]: Boolean = ${Macros.bounded[topic]}
inline def signature[topic](inline name: String): Text = ${Macros.signature[topic]('name)}
inline def prefixed[topic]: Boolean = ${Macros.prefixed[topic]}
inline def lookup(inline name: String): Text = ${Macros.lookup('name)}
inline def adjectives[topic]: Text = ${Macros.adjectives[topic]}
inline def enclosing: Text = ${Macros.enclosing}
inline def available[topic]: Text = ${Macros.available[topic]}
inline def ascribed(inline value: Int): Text = ${Macros.ascribed('value)}
inline def lengthOf(inline text: String): Int = ${Macros.lengthOf('text)}
inline def reduced(inline number: Int): Boolean = ${Macros.reduced('number)}
inline def replaced(inline value: Int): Int = ${Macros.replaced('value)}
inline def kind[topic <: AnyKind]: Text = ${Macros.kind(Type[topic])}
inline def described(inline value: Int): String = ${Macros.described('value)}
inline def gathered(inline first: Int, inline second: String): List[Any] =
  ${Macros.gathered('first, 'second)}

inline def answer: Int = ${Macros.answer}
inline def fallback(inline value: Int): Optional[Int] = ${Macros.fallback('value)}
inline def termKind(inline value: Any): Text = ${Macros.termKind('value)}
inline def shape(inline value: Int): Text = ${Macros.shape('value)}
inline def swap(inline value: Int): Int = ${Macros.swap('value)}
inline def typeShape[topic <: AnyKind]: Text = ${Macros.typeShape(Type[topic])}
inline def none[topic]: Option[topic] = ${Macros.none[topic]}

// Macros declared by what they give, with no clause for the `Quotes`.
object Declared:
  def twice(value: Term of (? <: Int)): Macro[Int] = value match
    case Term.Literal(number: Int) => Term(number*2)
    case _                         => '{$value*2}

  // One macro calls another, whose parameter is known by a bound, and the `Quotes` go with
  // the call.
  def fourfold(value: Term of Int): Macro[Int] = twice(twice(value))

  def titled[topic: Lucid]: Macro[Text] = Term(Type[topic].short)

  // The body gives a narrower term than the macro declares.
  def narrower(value: Term of Int): Macro[Matchable] = '{Universal.toString($value)}

  // A macro of a narrower result stands where one of a wider result is wanted.
  def wider(value: Term of Int): Macro[Any] = twice(value)

inline def twice(inline value: Int): Int = ${Declared.twice('value)}
inline def fourfold(inline value: Int): Int = ${Declared.fourfold('value)}
inline def titled[topic]: Text = ${Declared.titled[topic]}
inline def narrower(inline value: Int): Matchable = ${Declared.narrower('value)}
inline def wider(inline value: Int): Any = ${Declared.wider('value)}

// Values which a macro holds, written out as terms, and terms read back as values.
object Quoted:
  def sonnets: Macro[List[Int]] =
    val sonnets: List[Int] = List(14, 28, 42)
    Term(sonnets)

  def nothing: Macro[List[Text]] = Term(List.empty[Text])
  def acts: Macro[Sequence[Int]] =
    val acts: Sequence[Int] = Sequence(1, 2, 3, 4, 5)
    Term(acts)

  def fools: Macro[Set[Text]] = Term(Set(t"Feste", t"Touchstone"))
  def casts: Macro[Map[Text, Int]] = Term(Map(t"Hamlet" -> 30, t"Lear" -> 25))
  def procession: Macro[Ledger[Text, Int]] =
    Term(Ledger(t"Puck" -> 1, t"Ariel" -> 2))
  def pair: Macro[(Text, Int)] = Term((t"Macbeth", 5))

  def summed(numbers: Term of List[Int]): Macro[Int] =
    Term(numbers.value.let(_.fold(0)(_ + _)).or(-1))

  def greatest(numbers: Term of Set[Int]): Macro[Int] =
    Term(numbers.value.let(_.fold(0)(_.max(_))).or(-1))

  def speeches(parts: Term of Map[Int, Int]): Macro[Int] =
    Term(parts.value.let(_.at(3).or(0)).or(-1))

  def chosen(option: Term of Option[Int]): Macro[Int] =
    Term(option.value.let(_.getOrElse(0)).or(-1))

  def leading(pair: Term of (Int, Text)): Macro[Int] =
    Term(pair.value.let(_(0)).or(-1))

  // What is written out is read back as the same value.
  def echoedList: Macro[Boolean] =
    val sonnets: List[Int] = List(14, 28, 42)
    val term: Term of List[Int] = Term(sonnets)
    Term(term.value.let(_ == sonnets).or(false))

  def echoedSet: Macro[Boolean] =
    val primes = Set(2, 3, 5, 7)
    val term: Term of Set[Int] = Term(primes)
    Term(term.value.let(_ == primes).or(false))

  def echoedMap: Macro[Boolean] =
    val scenes = Map(1 -> 5, 2 -> 2, 3 -> 4)
    val term: Term of Map[Int, Int] = Term(scenes)
    Term(term.value.let(_ == scenes).or(false))

  def spread(using Quotes): Term of List[Int] =
    val arguments = Term.variadic[Int](List(Term[Int, Int](1), Term[Int, Int](2)))
    '{List[Int]($arguments*)}

// Types whose instances are derived: a class, an enumeration, a sealed type with an object
// among its variants, a class of collections of the others, and a class which takes a type.
case class Player(name: Text, lines: Int) derives Quotable, Spliceable, Discernible

enum Humour derives Quotable, Spliceable, Discernible:
  case Sanguine, Choleric, Melancholic, Phlegmatic

sealed trait Departure derives Quotable, Spliceable, Discernible
case object Pursued extends Departure
case class Slain(act: Int, by: Player) extends Departure derives Discernible

case class Troupe(patron: Text, players: List[Player], humours: Map[Text, Humour])
derives Quotable, Spliceable, Discernible

case class Brace[content](first: content, second: content) derives Spliceable

// Two classes of one name, each in an object of its own.
sealed trait Clown

object Globe:
  case class Fool(jests: Int) extends Clown derives Quotable, Spliceable

object Curtain:
  case class Fool(jests: Int) extends Clown derives Quotable, Spliceable

object Brace:
  given quotable: [content: {Lucid, Quotable}] => Brace[content] is Quotable = Quotable.derived


object Derived:
  private val burbage: Player = Player(t"Burbage", 1470)
  private val kempe: Player = Player(t"Kempe", 310)

  private val company: Troupe =
    Troupe
      ( t"Lord Chamberlain",
        List(burbage, kempe),
        Map(t"Burbage" -> Humour.Melancholic, t"Kempe" -> Humour.Sanguine) )

  def player: Macro[Player] = Term(burbage)
  def humour: Macro[Humour] = Term[Humour, Humour](Humour.Choleric)
  def pursued: Macro[Departure] = Term[Departure, Departure](Pursued)
  def slain: Macro[Departure] = Term[Departure, Departure](Slain(5, kempe))
  def chamberlains: Macro[Troupe] = Term(company)
  def brace: Macro[Brace[Int]] = Term(Brace(14, 154))

  def lines(player: Term of Player): Macro[Int] = Term(player.value.let(_.lines).or(-1))

  def act(departure: Term of Departure): Macro[Int] =
    val act: Optional[Int] = departure.value.let:
      case Pursued      => 3
      case Slain(act, _) => act

    Term(act.or(-1))

  def ordinal(humour: Term of Humour): Macro[Int] = Term(humour.value.let(_.ordinal).or(-1))
  def second(brace: Term of Brace[Int]): Macro[Int] = Term(brace.value.let(_.second).or(-1))

  // The jests of a fool of the Globe, and of no other fool.
  def jests(clown: Term of Clown): Macro[Int] =
    Term(Universal.cast[Term of Globe.Fool](clown).value.let(_.jests).or(-1))

  def echoedPlayer: Macro[Boolean] =
    val term: Term of Player = Term(burbage)
    Term(term.value.let(_ == burbage).or(false))

  def echoedHumour: Macro[Boolean] =
    val term: Term of Humour = Term[Humour, Humour](Humour.Phlegmatic)
    Term(term.value.let(_ == Humour.Phlegmatic).or(false))

  def echoedDeparture: Macro[Boolean] =
    val departure: Departure = Slain(5, kempe)
    val term: Term of Departure = Term(departure)
    Term(term.value.let(_ == departure).or(false))

  def echoedTroupe: Macro[Boolean] =
    val term: Term of Troupe = Term(company)
    Term(term.value.let(_ == company).or(false))

  def echoedBrace: Macro[Boolean] =
    val brace: Brace[Text] = Brace(t"Rosencrantz", t"Guildenstern")
    val term: Term of Brace[Text] = Term(brace)
    Term(term.value.let { value => value.first == brace.first && value.second == brace.second }.or(false))

inline def player: Player = ${Derived.player}
inline def humour: Humour = ${Derived.humour}
inline def pursued: Departure = ${Derived.pursued}
inline def slain: Departure = ${Derived.slain}
inline def company: Troupe = ${Derived.chamberlains}
inline def brace: Brace[Int] = ${Derived.brace}
inline def spoken(inline player: Player): Int = ${Derived.lines('player)}
inline def act(inline departure: Departure): Int = ${Derived.act('departure)}
inline def temper(inline humour: Humour): Int = ${Derived.ordinal('humour)}
inline def second(inline brace: Brace[Int]): Int = ${Derived.second('brace)}
inline def jests(inline clown: Clown): Int = ${Derived.jests('clown)}
inline def echoedPlayer: Boolean = ${Derived.echoedPlayer}
inline def echoedHumour: Boolean = ${Derived.echoedHumour}
inline def echoedDeparture: Boolean = ${Derived.echoedDeparture}
inline def echoedTroupe: Boolean = ${Derived.echoedTroupe}
inline def echoedBrace: Boolean = ${Derived.echoedBrace}

inline def sonnets: List[Int] = ${Quoted.sonnets}
inline def chosen(inline option: Option[Int]): Int = ${Quoted.chosen('option)}
inline def leading(inline pair: (Int, Text)): Int = ${Quoted.leading('pair)}
inline def nothing: List[Text] = ${Quoted.nothing}
inline def acts: Sequence[Int] = ${Quoted.acts}
inline def fools: Set[Text] = ${Quoted.fools}
inline def casts: Map[Text, Int] = ${Quoted.casts}
inline def procession: Ledger[Text, Int] = ${Quoted.procession}
inline def pair: (Text, Int) = ${Quoted.pair}
inline def summed(inline numbers: List[Int]): Int = ${Quoted.summed('numbers)}
inline def greatest(inline numbers: Set[Int]): Int = ${Quoted.greatest('numbers)}
inline def speeches(inline parts: Map[Int, Int]): Int = ${Quoted.speeches('parts)}
inline def spread: List[Int] = ${Quoted.spread}
inline def echoedList: Boolean = ${Quoted.echoedList}
inline def echoedSet: Boolean = ${Quoted.echoedSet}
inline def echoedMap: Boolean = ${Quoted.echoedMap}

