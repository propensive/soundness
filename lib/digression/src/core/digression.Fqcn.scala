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
package digression

import scala.caps

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import prepositional.*
import rudiments.*
import vacuous.*

object Fqcn:
  // Decoding a `Fqcn` from `Text`, in `Fqcn`'s own companion rather than distillate's
  // `Decodable`, so that distillate need not depend on digression.
  given decodable: (tactic: Tactic[Fqcn.Error]^)
  =>  ( (Fqcn is Decodable in Text)^{tactic, caps.any} ) =
    Fqcn(_)

  def valid(char: Char): Boolean =
    char >= 'A' && char <= 'Z' || char >= 'a' && char <= 'z' || char >= '0' && char <= '9' ||
      char == '_' || char == '$'

  // For the `fqcn"…"` interpolator, which has validated the name at expansion: the gate asserts
  // that, so the re-parse of the canonical form cannot fail.
  def unsafeFrom(name: Text)(using erased unsafe: Unsafe): Fqcn = unsafely(Fqcn(name))

  // The parts of a name between its dots, one more than it has dots: a part is empty where
  // the name starts or ends with a dot, or has two together. `String.split` is not used, since
  // it leaves out the empty parts at the end, and since a single call to it links the whole of
  // `java.util.regex` into a Scala.js or Scala Native program.
  private[digression] def parts(name: Text): List[Text] =
    val string = name

    def recur(end: Int, parts: List[Text]): List[Text] =
      val index = Primitive.lastIndexOf(string, '.', end - 1)
      val parts2 = Primitive.substring(string, index + 1, end) :: parts
      if index < 0 then parts2 else recur(index, parts2)

    recur(Primitive.length(string), Nil)

  def apply(name: Text): Fqcn raises Fqcn.Error =
    val parts = Fqcn.parts(name)

    parts.each: part =>
      if Primitive.length(part) == 0 then raise(Fqcn.Error(name, Fqcn.Error.Reason.EmptyName)) else
        if digression.internal.javaKeywords.has(part)
        then raise(Fqcn.Error(name, Fqcn.Error.Reason.JavaKeyword(part)))

        part.foreach: char =>
          if !valid(char) then raise(Fqcn.Error(name, Fqcn.Error.Reason.InvalidChar(char)))

        if Primitive.charAt(part, 0) >= '0' && Primitive.charAt(part, 0) <= '9'
        then raise(Fqcn.Error(name, Fqcn.Error.Reason.InvalidStart(Primitive.charAt(part, 0))))

    // A name has at least one part, if only an empty one, so this only guards the type; the
    // `Populated` proof it records is what makes `className` and `packageName` total.
    new Fqcn(parts.occupied.or(abort(Fqcn.Error(name, Fqcn.Error.Reason.EmptyName))))

  private[digression] def join(parts: List[Text]): Text =
    val builder = TextBuilder()

    parts.each: part =>
      if !builder.nil then builder.append('.')
      builder.append(part)

    builder()

  given encodable: Fqcn is Encodable in Text = _.text

  // FqcnError → Fqcn.Error
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case InvalidChar(char: Char)    extends Reason(1)
      case InvalidStart(char: Char)   extends Reason(2)
      case EmptyName                  extends Reason(3)
      case JavaKeyword(keyword: Text) extends Reason(4)

    given communicable: Reason is Communicable =
      case Reason.InvalidChar(char) =>
        m"a segment of the name may not contain the character $char"

      case Reason.InvalidStart(char) =>
        m"a segment of the name may not start with the character $char"

      case Reason.EmptyName =>
        m"a segment of the name cannot be empty"

      case Reason.JavaKeyword(keyword) =>
        m"a segment of the name cannot be the Java keyword, $keyword"

  case class Error(name: Text, reason: Fqcn.Error.Reason)(using Diagnostics)
  extends fulminate.Error(63, 1, reason.number)
    ( m"the class name $name is not valid because $reason" )

// A class name has at least one part, and the type says so; the linear-size and
// linear-edit gates are open because a name's parts are a handful.
class Fqcn(val parts: List[Text] & Populated):
  import proscenium.dysasymptotics.{linearSize, linearEdit}

  def text: Text = Fqcn.join(parts)
  def className: Text = parts.last
  def packageName: Text = Fqcn.join(parts.lead)
