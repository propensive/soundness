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

object Macros:
  private def lift(text: Text)(using Quotes): Term of Text = '{${Term(text.s)}.tt}

  // Describes the shape of an expression, matching on the tree alone.
  def shape(term: Term of Int)(using Quotes): Term of Text =
    val description: Text = term.uninlined match
      case term@Term.Apply(function@Term.Select(qualifier, name), _*) =>
        val application: Term.Apply of Int = term
        val selection: Term.Select = function
        t"apply ${qualifier.show} $name ${List.size(application.args)}"

      case Term.Apply(_, _*)    => t"apply"
      case Term.Select(_, name) => t"select $name"
      case Term.Ident(name)     => t"ident $name"
      case Term.Literal(value)  => t"literal ${value.toString.tt}"
      case _                    => t"other"

    lift(description)

  // Swaps the operands of an addition, matching on a quote.
  def swap(term: Term of Int)(using Quotes): Term of Int = term match
    case '{ ($left: Int) + ($right: Int) } => '{$right + $left}
    case _                                => term

  // Describes a type by its shape.
  def typeShape[topic <: AnyKind](tpe: Type of topic)(using Quotes): Term of Text =
    val description: Text = tpe match
      case tpe@Type.Applied(Type.Ref(name), _*) =>
        val applied: Type.Applied = tpe
        t"applied $name ${List.size(applied.args)}"

      case Type.Ref(name) => t"ref $name"
      case _             => t"other"

    lift(description)

  // Builds a value of a type which is known only as a `Type of topic`.
  def none[topic: Lucid](using Quotes): Term of Option[topic] = '{Option.empty[topic]}

  // Describes the definition a type refers to, by its kind.
  def kind[topic <: AnyKind](tpe: Type of topic)(using Quotes): Term of Text =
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
  private def describe(term: Term of (? <: Matchable))(using Quotes): Term of String =
    '{$term.toString}
  def described(term: Term of Int)(using Quotes): Term of String = describe(term)

  def gathered(first: Term of Int, second: Term of String)(using Quotes): Term of List[Any] =
    val terms: List[Term of (? <: Any)] = List(first, second)
    Term.list[Any](terms.map(term => term: Term of Any))

  def answer(using Quotes): Term of (? <: Int) = '{42}

  def fallback(term: Term of Int)(using Quotes): Term of (? <: Optional[Int]) =
    val found: Optional[Term of Int] = term.value.let(_ => term)
    found.or('{Unset})

  def termKind(term: Term of Any)(using Quotes): Term of Text =
    val description: Text = term.uninlined.symbol.lay(t"none"):
      case Symbol.Method(symbol) => t"method ${symbol.name}"
      case Symbol.Module(symbol) => t"module ${symbol.name}"
      case Symbol.Field(symbol)  => t"field ${symbol.name}, as ${symbol.ref.show}"
      case symbol                => t"other ${symbol.name}"

    lift(description)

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
