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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

import scala.quoted.*

// SPIKE: census instruments. Each reports a warning where it is expanded, so that one build
// counts the comparisons of floating-point numbers and the uses of the universal instance.
object Spike:
  // Set while a derivation looks for an instance it will not use if it is the universal one.
  val quiet: java.util.concurrent.atomic.AtomicBoolean = java.util.concurrent.atomic.AtomicBoolean(false)

  def float[value: Type](left: Expr[value], right: Expr[value])(using Quotes): Expr[Boolean] =
    import quotes.reflect.*
    report.warning("SPIKE-FLOAT "+TypeRepr.of[value].show)
    '{scala.Universal.equal($left, $right)}

  def unfloat[value: Type](left: Expr[value], right: Expr[value])(using Quotes): Expr[Boolean] =
    '{!${float(left, right)}}

  // The instance for a type which has none given: for a union of singletons (`Unset`, `null`,
  // an object) and at most one other type, one made from the instance of that other type;
  // for anything else, the universal one, reported.
  def universal[value: Type](using Quotes): Expr[value is Discernible] =
    import quotes.reflect.*

    def members(tpe: TypeRepr): scala.List[TypeRepr] = tpe.dealias match
      case OrType(left, right)      => members(left) ++ members(right)
      case AnnotatedType(parent, _) => members(parent)
      case other                    => scala.List(other)

    def absent(tpe: TypeRepr): Boolean =
      // SPIKE: `Unset` is an opaque type in a module above this one, whose one value is `null`
      tpe =:= TypeRepr.of[Null] || tpe.typeSymbol.fullName == "vacuous.Absence$.Unset"

    def single(tpe: TypeRepr): Option[Expr[AnyRef]] = tpe match
      case ref: TermRef if ref.termSymbol.flags.is(Flags.Module) || ref.termSymbol.flags.is(Flags.Enum) =>
        Some('{scala.Universal.cast[AnyRef](${Ref.term(ref).asExpr})})

      case tpe if tpe.typeSymbol.flags.is(Flags.Module) =>
        Some('{scala.Universal.cast[AnyRef](${Ref(tpe.typeSymbol.companionModule).asExpr})})

      case _ =>
        None

    val all = members(TypeRepr.of[value])
    val nullable = all.exists(absent(_))
    val singles = all.filter(!absent(_)).flatMap(single(_))
    val others = all.filter { tpe => !absent(tpe) && single(tpe).isEmpty }

    def fallback: Expr[value is Discernible] =
      if !quiet.get then report.warning("SPIKE-UNIVERSAL "+TypeRepr.of[value].widen.show)
      '{scala.Universal.cast[value is Discernible](Equatable.Universal)}

    if singles.isEmpty && !nullable then fallback else
      val array = '{scala.collection.immutable.Vector[AnyRef](${Varargs(singles)}*)}
      val nulls = Expr(nullable)

      if others.isEmpty then '{new Structures.Singular[value](null, $array, $nulls)}
      else others.reduce(OrType(_, _)).asType match
        case '[rest] =>
          Expr.summon[Discernible { type Self >: rest }] match
            case Some(instance) => '{new Structures.Singular[value]($instance, $array, $nulls)}
            case None           => fallback
