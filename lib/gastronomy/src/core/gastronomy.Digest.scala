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
package gastronomy

import java.util as ju

import scala.compiletime.*

import anticipation.*
import contingency.*
import corpuscular.*
import distillate.*
import gossamer.*
import monotonous.*
import prepositional.*
import spectacular.*

object Digest:
  // The bytes of the digest, whichever algorithm made it, as `equals` compares it.
  given discernible: Digest is Discernible = Discernible.by[Digest](_.data)

  def apply[hash <: Algorithm](data: Data): Digest in hash = new Digest(data):
    type Form = hash

  given showable: [digest <: Algorithm] => Alphabet[Base64] => Digest in digest is Showable =
    _.data.serialize[Base64]

  given encodable: [digest <: Algorithm] => Digest in digest is Encodable in Data = _.data

  // Hexadecimal text, as `serialize[Hex]` writes it; the alphabet in scope decides which case is
  // accepted. The algorithm is a phantom, so the text is not checked against its length.
  given decodable: [digest <: Algorithm]
  =>  ( deserializable: Deserializable in Hex, tactic: Tactic[Serialization.Error] )
  =>  ( ((Digest in digest) is Decodable in Text)^{tactic} ) =
    text => Digest[digest](deserializable.deserialize(text))

  // `showable` needs an `Alphabet[Base64]`, and a debug rendering must always be available, so
  // the bytes are rendered here as full-width lowercase hexadecimal instead — every byte shown,
  // in the order they are held. The `ᴰ` suffix distinguishes the digits from any other
  // hexadecimal rendering; the algorithm is a phantom type, so it cannot be shown at runtime.
  given inspectable: [digest <: Digest] => digest is Inspectable = digest =>
    val bytes = digest.data
    val builder: TextBuilder = TextBuilder()
    var index = 0

    while index < bytes.length do
      val byte = bytes.readUnchecked(index)
      builder.append(hexadecimal.charAt((byte & 0xf0) >>> 4))
      builder.append(hexadecimal.charAt(byte & 0x0f))
      index += 1

    builder.append('ᴰ')()

  private val hexadecimal: String = "0123456789abcdef"

class Digest(val data: Data):
  type Form <: Algorithm

  override def equals(that: Any) = that.asMatchable match
    case digest: Digest => Array.same(data, digest.data)
    case _              => false

  override def hashCode: Int = ju.Arrays.hashCode(Array.unsafeJvm(data))
