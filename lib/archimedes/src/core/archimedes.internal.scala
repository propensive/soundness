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
package archimedes

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*
import Mathml.*

object internal:
  // The macro behind the `ergo""` interpolator. It recovers the literal parts and
  // converts each `$`-substitution (any value that is `Encodable in Math`) into a
  // single atom node, parses the whole expression *at compile time* so a malformed
  // literal fails compilation with the parser's own diagnostic, then emits runtime
  // code that re-parses with the substitutions woven in.
  def ergoInterpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions: Term of Variadic[Any] )
  :   Macro[Math] =

    def recur(tuple: Type, strings: List[String]): List[String] = tuple match
      case '[head *: tail] =>
        val part = Type[head] match
          case Type.Constant(part: String) => part
          case _                           => halt(m"an interpolator's parts are string-literal types")

        recur(Type[tail], part :: strings)

      case _ =>
        strings

    val parts = recur(Type[parts], Nil)

    val insertionTerms: List[Term of Any] = insertions.absolve match
      case Term.Variadic(terms) => terms

    val atoms: List[Term of Mathml] = insertionTerms.map: insertion =>
      insertion.absolve match
        case '{$value: valueType} =>
          val instance = Term.summon[(? >: valueType) is Encodable in Math].or:
            val kind = Type[valueType].widen.show
            val position = insertion.uninlined.position
            halt(m"a $kind cannot be embedded in ergo: it is not Encodable in Math", position)

          instance.absolve match
            case '{$encodable: Encodable} =>
              '{Mathml.atom($encodable.encoded($value))}

    locally:
      // An interpolation has few substitutions, so counting them is cheap.
      import proscenium.dysasymptotics.linearSize
      import errorDiagnostics.emptyDiagnostics

      // A positioned halt: the parser's offset refers to the parts joined with a one-character
      // hole sentinel per substitution; clamp end-of-input errors onto the last character.
      given Tactic.Halt[Ergo.Error, Math] = new Tactic.Halt[Ergo.Error, Math]:
        override def abort(error: Diagnostics ?=> Ergo.Error): Nothing =
          val error0: Ergo.Error = error
          val joinedLength = parts.map(_.length).total + atoms.size
          val offset = error0.offset.min(joinedLength - 1).max(0)

          halt
            ( m"the ergo expression could not be parsed because ${error0.reason}",
              Interpolation.sourcePosition
                ( parts, Interpolation.decodeOrigins[origins], 1, offset ) )

      Ergo.interpolate(parts.stdlib.map(_.tt), List.fill(atoms.size)(Mi(t"?")).stdlib)

    // Hoisted from the `map` below: a quote inside a combinator lambda in a macro risks the
    // `wildApprox` crash.
    def liftText(part: String): Term of Text = '{${Term(part)}.tt}

    val partTerms: Term of Variadic[Text] = Term.variadic(parts.map(liftText))

    val atomTerms: Term of Variadic[Mathml] = Term.variadic(atoms)

    // `Ergo.unsafeInterpolate` takes two sequences, so each repeated argument is spread into one.
    ' {
        Ergo.unsafeInterpolate
          ( scala.Seq(${partTerms.expr}*), scala.Seq(${atomTerms.expr}*) )
          ( using Unsafe )
      }
