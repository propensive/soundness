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
import scala.quoted.{Type, *}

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
  def ergoInterpolator[parts <: Tuple: Type, origins <: Tuple: Type](insertions: Expr[Seq[Any]])
  :   Macro[Math] =

    import quotes.reflect.*

    def recur[tuple: Type](strings: List[String]): List[String] = Type.of[tuple] match
      case '[head *: tail] =>
        recur[tail]
          ( TypeRepr.of[head]
            . literal[String]
            . or(halt(m"an interpolator's parts are string-literal types")) :: strings )
      case _               => strings

    val parts = recur[parts](Nil)

    val insertionExprs: List[Expr[Any]] = insertions.absolve match
      case Lifts.Varargs(exprs) => exprs

    val atoms: List[Expr[Mathml]] = insertionExprs.map: insertion =>
      insertion.absolve match
        case '{$value: valueType} => Expr.summon[(? >: valueType) is Encodable in Math] match
          case Some('{$encodable: Encodable}) =>
            '{Mathml.atom($encodable.encoded($value))}.asExprOf[Mathml]

          case _ =>
            val kind = TypeRepr.of[valueType].widen.show
            val position = insertion.asTerm.underlyingArgument.pos
            halt(m"a $kind cannot be embedded in ergo: it is not Encodable in Math", position)

    locally:
      // An interpolation has few substitutions, so counting them is cheap.
      import denominative.dysasymptotics.linearSize
      import errorDiagnostics.emptyDiagnostics

      // A positioned halt: the parser's offset refers to the parts joined with a one-character
      // hole sentinel per substitution; clamp end-of-input errors onto the last character.
      given HaltTactic[Ergo.Error, Math] = new HaltTactic[Ergo.Error, Math]:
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
    def liftText(part: String): Expr[Text] = '{${Expr(part)}.tt}

    val partExprs: Expr[Seq[Text]] = Lifts.varargs(parts.map(liftText))

    '{Ergo.unsafeInterpolate($partExprs, ${Lifts.varargs(atoms)})(using Unsafe)}
