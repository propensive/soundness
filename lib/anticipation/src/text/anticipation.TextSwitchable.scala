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
package anticipation

// How a `switch` reads a text: by its digest, as a string is read. A pattern is a constant if
// it is a literal, or an interpolated text with nothing interpolated — which is an extractor
// made from a `StringContext` of one part, and is recognised by where its `unapply` is
// defined, since the interpolator belongs to a library above this one.
//
// It is defined here, and not beside `Text`, so that the code it gives is written where a
// text is not a string, as it is not where that code is spliced.
@unexported
object TextSwitchable extends Switchable:
  type Self = Text

  def constant(using quotes: scala.quoted.Quotes)(pattern: quotes.reflect.Tree): Option[Long] =
    import quotes.reflect.*

    def parts(tree: Tree): scala.List[String] =
      val accumulator = new TreeAccumulator[scala.List[String]]:
        def foldTree(found: scala.List[String], tree: Tree)(owner: Symbol): scala.List[String] =
          tree match
            case Literal(StringConstant(part)) => part :: found
            case other                         => foldOverTree(found, other)(owner)

      accumulator.foldTree(scala.Nil, tree)(Symbol.spliceOwner)

    val text: Option[String] = pattern match
      case Unapply(function, scala.Nil, scala.Nil)
        if function.symbol.owner.fullName == "gossamer.SimpleTExtractor" =>

        parts(function) match
          case scala.List(part) => Some(part)
          case _                => None

      case other =>
        Switchable.literal(other).collect { case string: String => string }

    text.map(Discernible.Strings.digest(_))

  def word(value: scala.quoted.Expr[Text])(using scala.quoted.Quotes): scala.quoted.Expr[Long] =
    '{Discernible.Strings.digest($value.s)}

  // Six texts are worth a hash, and five are not. Measured by `gossamer.SwitchFew`: six are
  // chosen as quickly either way, four are matched in two thirds of the time, and eight are
  // switched in two thirds of it. A `match` on fewer is sometimes far slower, where the
  // extractor each `t"…"` pattern builds is not optimized away, but not predictably so.
  override def cost: Int = 6
