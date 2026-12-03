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
package nomenclature

import scala.collection.immutable.{List, Nil, ::}
import scala.compiletime.*
import scala.quoted.{Type, *}

import dotty.tools.dotc.*

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import rudiments.*

object protointernal:
  def build(using Quotes)(todo: List[quotes.reflect.TypeRepr]): quotes.reflect.TypeRepr =
    import quotes.reflect.*

    todo match
      case Nil => TypeRepr.of[Zero]

      case next :: todo =>
        next.asType.absolve match
          case '[next] => build(todo).asType.absolve match
            case '[type tupleType <: Tuple; tupleType] => TypeRepr.of[next *: tupleType]

  // The members of an intersection, each once, in the order in which they are written. A `List`,
  // not a `Set`: a `TypeRepr` is hashed by its identity, so the order of a set of five or more
  // differs from one compilation to the next, and what is made from it would differ too.
  def decompose(using Quotes)(repr: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] =
    import quotes.reflect.*

    def recur(repr: TypeRepr): List[TypeRepr] = repr.dealias.asMatchable match
      case AndType(left, right) => recur(left) ++ recur(right)
      case other                => List(other)

    recur(repr).distinct

  def disintersection[intersection: Type]: Macro[Tuple] =
    import quotes.reflect.*

    build(decompose(TypeRepr.of[intersection].dealias)).asType.absolve match
      case '[type tupleType <: Tuple; tupleType] => '{null.asInstanceOf[tupleType]}

  // Collects the reference trees of every `Nominative` given instance in scope at the macro
  // expansion point. Modelled on `frontier.internal.every`: it repeatedly runs an implicit search
  // that ignores the symbols already found, folding ambiguous candidate pairs in, so that all
  // matching givens are recovered rather than just the single best one.
  def everyNominative(using Quotes)(): List[quotes.reflect.Term] =
    import quotes.reflect.*

    given context: core.Contexts.Context = quotes.absolve match
      case quotes: runtime.impl.QuotesImpl => quotes.ctx

    def underlying(tree: Term): Symbol = tree match
      case Inlined(_, _, body) => underlying(body)
      case Apply(fun, _)       => underlying(fun)
      case TypeApply(fun, _)   => underlying(fun)
      case Block(_, expr)      => underlying(expr)
      case Typed(expr, _)      => underlying(expr)
      case other               => other.symbol

    def collect(ignored: List[Symbol], acc: List[Term]): List[Term] =
      Implicits.searchIgnoring(TypeRepr.of[Nominative])(ignored*).absolve match
        case success: ImplicitSearchSuccess =>
          val symbol = underlying(success.tree)

          if symbol.isNoSymbol || ignored.contains(symbol) then acc.reverse
          else collect(symbol :: ignored, success.tree :: acc)

        case failure: ImplicitSearchFailure =>
          failure.asInstanceOf[ast.tpd.Tree].tpe match
            case ambiguous: typer.Implicits.AmbiguousImplicits =>
              val tree1 = ambiguous.alt1.tree.asInstanceOf[Term]
              val tree2 = ambiguous.alt2.tree.asInstanceOf[Term]
              val symbol1 = underlying(tree1)
              val symbol2 = underlying(tree2)

              val unusable =
                symbol1.isNoSymbol || symbol2.isNoSymbol ||
                  ignored.contains(symbol1) || ignored.contains(symbol2)

              if unusable then acc.reverse
              else collect(symbol1 :: symbol2 :: ignored, tree2 :: tree1 :: acc)

            case _ =>
              acc.reverse

    collect(Nil, Nil)

  // The type which a `Nominative` instance gives to its member `name` (`Limit` or `Self`), read
  // from the instance's own type. A quoted pattern (`$n: Nominative { type Limit = limit }`)
  // finds it too, but by a subtype test of the whole instance type against the pattern, and
  // for a limit of dozens of rules that test costs seconds each time a name is checked: the
  // compiler takes the greatest lower bound of every pair of rules of the same kind (#2629).
  def member(using Quotes)(instance: quotes.reflect.Term, name: String)
  :   Option[quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    def refined(repr: TypeRepr): Option[TypeRepr] = repr.dealias.asMatchable match
      case Refinement(parent, label, info) =>
        if label != name then refined(parent) else info.asMatchable match
          case TypeBounds(lower, upper) if lower == upper => Some(upper)
          case _                                          => None

      case _ =>
        None

    val repr = instance.tpe.widen

    refined(repr).orElse:
      // An instance which defines the member in its body, not as a refinement of its type.
      val symbol = repr.typeSymbol.typeMember(name)

      if symbol.isNoSymbol then None else repr.memberType(symbol).asMatchable match
        case TypeBounds(lower, upper) if lower == upper => Some(upper)
        case _                                          => None

  def limit(using Quotes)(instance: Expr[Any]): Option[quotes.reflect.TypeRepr] =
    import quotes.reflect.*
    member(instance.asTerm, "Limit")

  // Tests `name` against every rule in the `limit` intersection, returning `true` only if all
  // rules accept it. A rule whose parameter is not a string literal (and so cannot be evaluated at
  // compile time) causes the plane to be excluded rather than failing compilation.
  def planeAccepts(using Quotes)(name: Text, limit: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*

    decompose(limit).forall: repr =>
      repr.asMatchable match
        case AppliedType(_, List(param)) =>
          param.asMatchable match
            case ConstantType(StringConstant(text)) =>
              companion[Rule](repr.typeSymbol).check(name, text.tt)

            case _ =>
              false

        case _ =>
          false

  // The first rule of the `limit` intersection which `name` breaks, in the rule's own words, or
  // nothing if it breaks none which can be evaluated as the code compiles.
  def planeFault(using Quotes)(name: Text, limit: quotes.reflect.TypeRepr): List[Message] =
    import quotes.reflect.*

    val faults: List[Message] = decompose(limit).flatMap: repr =>
      repr.asMatchable match
        case AppliedType(_, List(param)) => param.asMatchable match
          case ConstantType(StringConstant(text)) =>
            val rule = companion[Rule](repr.typeSymbol)
            if rule.check(name, text.tt) then Nil else List(rule.describe(text.tt))

          case _ =>
            Nil

        case _ =>
          Nil

    faults.take(1)

  def extractor(context: Expr[StringContext]): Macro[Any] =
    import quotes.reflect.*

    val string = context.valueOrAbort.parts.head

    ConstantType(StringConstant(string)).asType match
      case '[type stringType <: Label; stringType] => '{Name.Extractor[stringType]()}

      case _ =>
        panic(m"StringContext did not contains Strings")

  // Infers the most precise `Name` type for the literal `text`: the intersection of the `Self`
  // planes of every in-scope `Nominative` whose rules all accept it. If no plane in scope accepts
  // the identifier, compilation fails.
  def inferName[text <: Label: Type]: Macro[Any] =
    import quotes.reflect.*

    val name: Text = constant[text].tt

    val planes: List[TypeRepr] =
      everyNominative().flatMap: tree =>
        (member(tree, "Self"), member(tree, "Limit")) match
          case (Some(self), Some(limit)) => if planeAccepts(name, limit) then List(self) else Nil
          case _                         => Nil

      . foldLeft(List[TypeRepr]()): (acc, self) =>
          if acc.exists(_ =:= self) then acc else self :: acc

    // A name which no plane in scope accepts is reported with the rule it breaks in each, in
    // the words the same name gets when it is checked as the code runs.
    def faults: List[Message] =
      everyNominative().flatMap: tree =>
        (member(tree, "Self"), member(tree, "Limit")) match
          case (Some(self), Some(limit)) =>
            planeFault(name, limit).map: fault =>
              val plane = self.typeSymbol.name.tt
              m"as a $plane, it $fault"

          case _ =>
            Nil

    if planes.isEmpty then
      val reasons = faults

      val detail: Message =
        if reasons.isEmpty then m"" else reasons.tail.foldLeft(m": ${reasons.head}"): (all, next) =>
          m"$all; $next"

      halt(68, 8, m"the name $name is not a valid identifier in any namespace in scope$detail")
    else
      planes.reduce(AndType(_, _)).asType.absolve match
        case '[type plane; plane] => '{${Expr(name)}.asInstanceOf[Name[plane]]}

  def makeName[system: Type](name: Expr[Text]): Macro[Name[system]] =
    import quotes.reflect.*

    Expr.summon[system is Nominative].flatMap(limit(_)).absolve match
      case Some(limit) =>
        val checks =
          decompose(limit).map(_.asType).foldLeft('{()}): (expr, next) =>
            next.absolve match
              case '[type param <: String; type rule <: Check[param]; rule] =>
                anteprotointernal.staticCompanion[rule].absolve match
                  case '{$rule: Rule} =>
                    TypeRepr.of[param].absolve match
                      case ConstantType(StringConstant(string)) =>
                        ' {
                            if $rule.check($name, ${Expr(string)}.tt) then $expr
                            else provide[Tactic[Name.Error]]:
                              raise(Name.Error($name, $rule, ${Expr(string)}))
                          }

        '{$checks; $name.asInstanceOf[Name[system]]}

      case None =>
        halt(68, 3, m"Couldn't find a `Nominative` instance on ${TypeRepr.of[system].show}")


  // Whether a text satisfies every rule of the plane's names, with no error to raise: the
  // conjunction of the same checks `makeName` makes one by one.
  def admits[system: Type](name: Expr[Text]): Macro[Boolean] =
    import quotes.reflect.*

    Expr.summon[system is Nominative].flatMap(limit(_)).absolve match
      case Some(limit) =>
        decompose(limit).map(_.asType).foldLeft('{true}): (expr, next) =>
          next.absolve match
            case '[type param <: String; type rule <: Check[param]; rule] =>
              anteprotointernal.staticCompanion[rule].absolve match
                case '{$rule: Rule} =>
                  TypeRepr.of[param].absolve match
                    case ConstantType(StringConstant(string)) =>
                      '{$rule.check($name, ${Expr(string)}.tt) && $expr}

      case None =>
        halt(68, 3, m"Couldn't find a `Nominative` instance on ${TypeRepr.of[system].show}")


  // As `parse`, for a type which is not known to be a string's until the macro runs: the
  // element of a path's type, which an inline method has only as an unbounded parameter.
  def parseLiteral[plane: Type, name: Type]: Macro[Unit] =
    Type.of[name].absolve match
      case '[type literal <: String; literal] =>
        parse[plane, literal]
        '{()}


  def parse2[plane: Type, name <: String: Type](scrutinee: Expr[Name[plane]])
  :   Macro[Boolean] =

    parse[plane, name]
    '{${Expr(constant[name])}.tt == $scrutinee}


  def constant[text <: String: Type](using Quotes): text =
    import quotes.reflect.*

    // Capture checking can wrap a singleton string type in an `@caps.internal.inferred`
    // `AnnotatedType`; strip any such annotations before reading the constant.
    def strip(repr: TypeRepr): TypeRepr = repr.asMatchable match
      case AnnotatedType(underlying, _) => strip(underlying)
      case other                        => other

    strip(TypeRepr.of[text].dealias).asMatchable.absolve match
      case ConstantType(StringConstant(value)) => value.tt.asInstanceOf[text]

  def companion[companion: Typeable](using Quotes)(symbol: quotes.reflect.Symbol): companion =
    Class.forName(s"${symbol.companionModule.fullName}$$").nn.getField("MODULE$").nn.get(null) match
      case module: `companion` => module

      case _ =>
        halt(68, 6, m"The companion object did not have the expected type.")

  def parse[plane: Type, name <: String: Type]: Macro[Name[plane]] =
    import quotes.reflect.*

    val name: Text = constant[name].tt

    Expr.summon[plane is Nominative].flatMap(limit(_)) match
      case Some(limit) =>
        decompose(limit).each: repr =>
          val text = repr.asMatchable match
            case AppliedType(_, List(param)) =>
              param.asMatchable match
                case ConstantType(StringConstant(text)) => text.tt
                case _                                  => halt(68, 4, m"Bad type")

            case _ =>
              halt(68, 4, m"Bad type")

          val rule = companion[Rule](repr.typeSymbol)

          if !rule.check(name, text)
          then halt(68, 7, m"the name $name is not valid because it ${rule.describe(text)}")

      case _ =>
        halt(68, 5, m"Could not access constraint")

    '{${Expr(name)}.asInstanceOf[Name[plane]]}
