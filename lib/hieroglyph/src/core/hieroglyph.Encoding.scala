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
package hieroglyph

import java.nio as jn, jn.charset as jnc

import anticipation.*
import beneficence.*
import fulminate.*
import rudiments.*
import vacuous.*
import murmuration.to

object Encoding:
  // What a `Codepage` does with a character its encoding cannot represent: the encoding
  // counterpart of `TextSanitizer`. The default, in the companion, substitutes the encoding's own
  // replacement silently; `encodingSanitizers.strictEncodingSanitizer` raises `Codepage.Error`.
  object Sanitizer:
    given substitute: Encoding.Sanitizer:
      override def substitutes: Boolean = true
      def unmappable(char: Char, encoding: Encoding): Unit = ()

  trait Sanitizer extends Findable:
    // Whether unmappable characters are replaced without `unmappable` being told of them, which
    // lets a `Codepage` leave the replacement to the JDK's encoder.
    def substitutes: Boolean = false

    // Called for each character which cannot be encoded; if it returns, the encoding's
    // replacement is written in the character's place.
    def unmappable(char: Char, encoding: Encoding): Unit

  given textualizable: Encoding is Textualizable = _.name
  given communicable: Encoding is Communicable = encoding => Message(encoding.name)

  // By the character set's name, whichever of its aliases an encoding was made with.
  private val named: Encoding is Discernible = Discernible.by[Encoding](_.name)

  given discernible: [encoding <: Encoding] => (encoding is Discernible) =
    scala.Universal.cast[encoding is Discernible](named)

  // Every character set the platform has, and every name each goes by. These tables are made
  // only when an encoding is looked up by a name which is not known until the program runs: a
  // program which names its encodings, as most do, never makes them, and a Scala.js or Scala
  // Native program then links neither them nor the collections they would be made with (#2815).
  private def drain[element](iterator: java.util.Iterator[element], done: List[element])
  :   List[element] =

    if iterator.hasNext then drain(iterator, iterator.next.nn :: done) else done

  // Each name a character set goes by, in lower case, with the character set.
  private lazy val aliases: List[(Text, jnc.Charset)] =
    drain(jnc.Charset.availableCharsets.nn.values.nn.iterator.nn, Nil).bind: charset =>
      drain(charset.aliases.nn.iterator.nn, List(charset.displayName.nn)).map: name =>
        name.toLowerCase.nn.tt -> charset

  private[hieroglyph] lazy val codecs: Map[Text, Encoding { type CanEncode = true }] =
    aliases.filter(_(1).canEncode).map { (name, _) => name -> Encoding(name, true) }.to[Map]

  private[hieroglyph] lazy val decodeOnly: Map[Text, Encoding { type CanEncode = false }] =
    aliases.filter(!_(1).canEncode).map { (name, _) => name -> Encoding(name, false) }.to[Map]

  // For the `enc""` macro's expansion, where the name was already verified against the tables
  // above at compile time, so that the encoding can be made without them.
  private[hieroglyph] def codec(name: Text): Encoding { type CanEncode = true } =
    Encoding(name, true)

  private[hieroglyph] def decodeOnlyCodec(name: Text): Encoding { type CanEncode = false } =
    Encoding(name, false)

  def unapply(name: Text): Option[Encoding] =
    val key = name.s.toLowerCase.nn.tt
    codecs.at(key).option.orElse(decodeOnly.at(key).option)

  def apply(name: Text, canEncode: Boolean): Encoding { type CanEncode = canEncode.type } =
    new Encoding(name) { type CanEncode = canEncode.type }

  extension (encoding: Encoding { type CanEncode = true })
    def encoder: Codepage = Codepage(encoding)

  // An encoding which Java can read but not write has no encoder. Asking for one is refused
  // here, in words about the encoding: without this the compiler says only that `encoder` is
  // not a member of a refinement of `Encoding`, and suggests `decoder`.
  extension (encoding: Encoding { type CanEncode = false })
    @scala.annotation.targetName("encoderOfDecodeOnly")
    inline def encoder: Nothing =
      scala.compiletime.error:
        "this encoding can be decoded but not encoded, so it has no encoder; use its decoder"

class Encoding(name0: Text):
  def name: Text = charset.displayName.nn.tt

  type CanEncode <: Boolean

  def decoder(using TextSanitizer): Charset = Charset(this)
  lazy val charset: jnc.Charset = jnc.Charset.forName(name0.s).nn
