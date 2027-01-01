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
package jacinta

import scala.annotation.*

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import serpentine.*
import spectacular.*
import symbolism.*
import vacuous.*

object JsonPointer extends Root(""):
  type Plane = JsonPointer

  given navigable: [ordinal <: Ordinal] => ordinal is Navigable on JsonPointer =
    ordinal => ordinal.n0.show

  given admissible: [ordinal <: Ordinal] => ordinal is Admissible on JsonPointer = _ => ()
  given admissible2: [text <: Text] => text is Admissible on JsonPointer = _ => ()

  given filesystem: JsonPointer is Filesystem:
    override def escape(text: Text): Text = text.sub("~", "~0").sub("/", "~1")
    override def unescape(text: Text): Text = text.sub("~1", "/").sub("~0", "~")

    val name: Text = "JSON"
    val parent: Text = ".."
    val self: Text = "#"
    val separator: Text = "/"

  given JsonPointer is Encodable in Text = pointer =>
    if pointer.path.descent.length == 0 then "#" else t"#/${pointer.path}"

  inline given interpolable: JsonPointer is Interpolable:
    transparent inline def interpolate[parts <: Tuple, origins <: Tuple]
      ( inline insertions: Any* )
    :   JsonPointer =

      ${jacinta.internal.jsonPointer[parts, origins]('insertions)}

  // Parses a same-document JSON reference (`#`, `#/`, `#/a/b`), reporting the
  // offset of any error. URL-bearing references begin with a non-`#` character
  // and so are rejected as `ExpectedHash`; same-document refs are all OpenAPI's
  // `$ref`s use, and are JSON Pointer fragments per RFC 6901.
  // For the pointer interpolator, which has parsed the literal at expansion: the gate asserts
  // that, so the runtime re-parse cannot fail.
  def unsafeParse(text: Text)(using erased unsafe: Unsafe): JsonPointer =
    unsafely(text.as[JsonPointer])

  given decodable: (tactic: Tactic[JsonPointer.Error])
  =>  ( (JsonPointer is Decodable in Text)^{tactic} ) = text =>
    val string = text

    if Primitive.isEmpty(string) || Primitive.charAt(string, 0) != '#'
    then abort(JsonPointer.Error(JsonPointer.Error.Reason.ExpectedHash, 0))
    else if string.length > 1 && Primitive.charAt(string, 1) != '/'
    then abort(JsonPointer.Error(JsonPointer.Error.Reason.ExpectedSlash, 1))
    else
      var index = 1

      while index < string.length do
        if Primitive.charAt(string, index) == '~' then
          val next = if index + 1 < string.length then Primitive.charAt(string, index + 1) else ' '

          if next != '0' && next != '1'
          then abort(JsonPointer.Error(JsonPointer.Error.Reason.BadEscape, index))

        index += 1

      text.skip(1).cut("/").filter(_ != "").fold(JsonPointer(): JsonPointer):
        (pointer, segment) => pointer(filesystem.unescape(segment))

  given divisible: JsonPointer is Divisible by Text to JsonPointer =
    Divisible: (pointer, segment) => JsonPointer(pointer.path / segment)

  given divisible2: JsonPointer is Divisible by Ordinal to JsonPointer =
    // An explicit anonymous class rather than the `Divisible:` factory: under capture checking
    // the factory's lambda parameter mints a fresh capture variable on the pure `Ordinal`
    // (a case-2 pure-value box, cf. scala/scala3#16978), and a plain SAM conversion crashes
    // genSJSIR for Scala.js. The explicit instance avoids both.
    new Divisible:
      type Self = JsonPointer
      type Result = JsonPointer
      type Operand = Ordinal

      def divide(pointer: JsonPointer, segment: Ordinal): JsonPointer =
        JsonPointer(pointer.path / segment)

  // JsonPointerError → JsonPointer.Error
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case ExpectedHash    extends Reason(2)
      case ExpectedSlash   extends Reason(3)
      case BadEscape       extends Reason(4)

    given communicable: Reason is Communicable =
      case Reason.ExpectedHash    => m"a JSON reference must begin with '#'"
      case Reason.ExpectedSlash   => m"a JSON reference fragment must begin with '/'"
      case Reason.BadEscape       => m"a '~' in a JSON reference must be followed by '0' or '1'"

  // `offset` is the character index, within the reference text, where the error
  // was detected; consumers (e.g. the `jp"…"` interpolator) use it to position a
  // compile-time error precisely.
  case class Error(reason: JsonPointer.Error.Reason, offset: Int)(using Diagnostics)
  extends fulminate.Error(106, 2, reason.number)
    ( m"the JSON reference was not valid because $reason" )

case class JsonPointer(path: Path on JsonPointer = JsonPointer) derives Discernible:
  def apply(ordinal: Ordinal): JsonPointer = JsonPointer(path / ordinal)
  def apply(text: Text): JsonPointer = JsonPointer(path / text)
