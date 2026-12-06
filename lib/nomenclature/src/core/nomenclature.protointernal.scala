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
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*

object protointernal:
  def build(todo: List[Type])(using Quotes): Type = todo match
    case next :: todo =>
      next.absolve match
        case '[next] => build(todo).absolve match
          case '[type tupleType <: Tuple; tupleType] => Type[next *: tupleType]

    case Nil =>
      Type[Zero]

  // The members of an intersection, each once, in the order in which they are written. A `List`,
  // not a `Set`: a type is hashed by its identity, so the order of a set of five or more
  // differs from one compilation to the next, and what is made from it would differ too.
  def decompose(tpe: Type)(using Quotes): List[Type] =
    def recur(tpe: Type): List[Type] = tpe.dealias match
      case Type.Intersection(left, right) => recur(left) ++ recur(right)
      case other                          => List(other)

    recur(tpe).distinct

  def disintersection[intersection: Lucid](using Quotes): Term of (? <: Tuple) =
    build(decompose(Type[intersection].dealias)).absolve match
      case '[type tupleType <: Tuple; tupleType] => '{null.asInstanceOf[tupleType]}

  // The terms of every `Nominative` given instance in scope at the macro expansion point,
  // those which are ambiguous with each other among them.
  def everyNominative(using Quotes): List[Term of (? <: Nominative)] =
    proscenium.List.iterator(Term.summonAll[Nominative]).toList

  // The parameter of a rule, where the rule is applied to a string literal: only such a rule
  // can be evaluated as the code compiles.
  private def parameter(rule: Type)(using Quotes): Optional[Text] = rule match
    case Type.Applied(_, Type.Constant(text: String)) => text.tt
    case _                                            => Unset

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
  def planeAccepts(name: Text, limit: Type)(using Quotes): Boolean =
    decompose(limit).forall: rule =>
      parameter(rule).lay(false)(companion[Rule](rule).check(name, _))

  // The first rule of the `limit` intersection which `name` breaks, in the rule's own words, or
  // nothing if it breaks none which can be evaluated as the code compiles.
  def planeFault(name: Text, limit: Type)(using Quotes): List[Message] =
    val faults: List[Message] = decompose(limit).flatMap: tpe =>
      parameter(tpe).lay(Nil): text =>
        val rule = companion[Rule](tpe)
        if rule.check(name, text) then Nil else List(rule.describe(text))

    faults.take(1)

  def extractor(context: Term of StringContext)(using Quotes): Term of (? <: Any) =
    val string: String =
      context.value.or(halt(m"the interpolated string is not a literal")).parts.head

    Type.Constant(string) match
      case '[type stringType <: Label; stringType] => '{Name.Extractor[stringType]()}

      case _ =>
        panic(m"StringContext did not contains Strings")

  // Infers the most precise `Name` type for the literal `text`: the intersection of the `Self`
  // planes of every in-scope `Nominative` whose rules all accept it. If no plane in scope accepts
  // the identifier, compilation fails.
  def inferName[text <: Label: Lucid](using Quotes): Term of (? <: Any) =
    val name: Text = constant[text].tt

    val planes: List[Type] =
      everyNominative.flatMap: term =>
        term match
          case '{ type self
                  type limit
                  type nominative <: Nominative { type Self = self; type Limit = limit }
                  $value: nominative } =>

            if planeAccepts(name, Type[limit]) then List(Type[self]) else Nil

          case _ =>
            Nil

      . foldLeft(List[Type]()): (acc, self) =>
          if acc.exists(_ =:= self) then acc else self :: acc

    // A name which no plane in scope accepts is reported with the rule it breaks in each, in
    // the words the same name gets when it is checked as the code runs.
    def faults: List[Message] =
      everyNominative.flatMap: term =>
        term match
          case '{ type self
                  type limit
                  type nominative <: Nominative { type Self = self; type Limit = limit }
                  $value: nominative } =>

            planeFault(name, Type[limit]).map: fault =>
              val plane = Type[self].symbol.lay(Type[self].show)(_.name)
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
      planes.reduce(Type.Intersection(_, _)).absolve match
        case '[type plane; plane] => '{${Term(name)}.asInstanceOf[Name[plane]]}

  // The plane's rules, as the types its `Nominative` instance gives as its `Limit`.
  private def rules[system: Lucid](using Quotes): List[Type] =
    val nominative = Term.summon[system is Nominative].or:
      halt(68, 3, m"Couldn't find a `Nominative` instance on ${Type[system].show}")

    nominative.absolve match
      case '{type limit; $nominative: (Nominative { type Limit = limit })} => decompose(Type[limit])

  def makeName[system: Lucid](name: Term of Text)(using Quotes): Term of Name[system] =
    val checks = rules[system].foldLeft[Term of Unit]('{()}): (term, next) =>
      next.absolve match
        case '[type param <: String; type rule <: Check[param]; rule] =>
          anteprotointernal.staticCompanion[rule].absolve match
            case '{$rule: Rule} =>
              Type[param].absolve match
                case Type.Constant(string: String) =>
                  ' {
                      if $rule.check($name, ${Term(string)}.tt) then $term
                      else provide[Tactic[Name.Error]]:
                        raise(Name.Error($name, $rule, ${Term(string)}.tt))
                    }

    '{$checks; $name.asInstanceOf[Name[system]]}


  // Whether a text satisfies every rule of the plane's names, with no error to raise: the
  // conjunction of the same checks `makeName` makes one by one.
  def admits[system: Lucid](name: Term of Text)(using Quotes): Term of Boolean =
    rules[system].foldLeft[Term of Boolean]('{true}): (term, next) =>
      next.absolve match
        case '[type param <: String; type rule <: Check[param]; rule] =>
          anteprotointernal.staticCompanion[rule].absolve match
            case '{$rule: Rule} =>
              Type[param].absolve match
                case Type.Constant(string: String) =>
                  '{$rule.check($name, ${Term(string)}.tt) && $term}


  // As `parse`, for a type which is not known to be a string's until the macro runs: the
  // element of a path's type, which an inline method has only as an unbounded parameter.
  def parseLiteral[plane: Lucid, name: Lucid](using Quotes): Term of Unit =
    Type[name].absolve match
      case '[type literal <: String; literal] =>
        parse[plane, literal]
        '{()}


  def parse2[plane: Lucid, name <: String: Lucid](scrutinee: Term of Name[plane])(using Quotes)
  :   Term of Boolean =

    parse[plane, name]
    val literal: Term of String = Term(constant[name])
    '{$literal.tt == $scrutinee}


  def constant[text <: String: Lucid](using Quotes): text =
    // Capture checking can wrap a singleton string type in an `@caps.internal.inferred`
    // `AnnotatedType`; strip any such annotations before reading the constant.
    def strip(tpe: Type): Type = tpe match
      case Type.Annotated(underlying) => strip(underlying)
      case other                      => other

    strip(Type[text].dealias).absolve match
      case Type.Constant(value: String) => value.tt.asInstanceOf[text]

  // The companion object of a type, as it is when the macro runs.
  def companion[companion: Typeable](tpe: Type)(using Quotes): companion =
    val name = tpe.companion.or(halt(68, 6, m"The type has no companion object.")).fullName

    Class.forName(s"$name$$").nn.getField("MODULE$").nn.get(null) match
      case module: `companion` => module

      case _ =>
        halt(68, 6, m"The companion object did not have the expected type.")

  def parse[plane: Lucid, name <: String: Lucid](using Quotes): Term of Name[plane] =
    val name: Text = constant[name].tt

    Term.summon[plane is Nominative].or(halt(68, 5, m"Could not access constraint")) match
      case ' {
               type limit
               type nominative <: Nominative { type Limit = limit }
               $value: nominative
             } =>

        decompose(Type[limit]).each: tpe =>
          val text = parameter(tpe).or(halt(68, 4, m"Bad type"))
          val rule = companion[Rule](tpe)

          if !rule.check(name, text)
          then halt(68, 7, m"the name $name is not valid because it ${rule.describe(text)}")

      case _ =>
        halt(68, 5, m"Could not access constraint")

    '{${Term(name)}.asInstanceOf[Name[plane]]}
