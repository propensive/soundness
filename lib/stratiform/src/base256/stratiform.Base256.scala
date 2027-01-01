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
package stratiform

import scala.language.unsafeNulls
import scala.sys

import anticipation.*
import contingency.*
import fulminate.*

// BASE-256 binary-to-text codec. The alphabet of §4 of the spec assigns
// each byte value `b` (0..255) a Unicode character `A[b]` whose code
// point is congruent to `b` mod 256. Encoding is a single array index;
// decoding is a single modulo operation per character.

object Base256:

  // §4 alphabet, in byte-value order. The 256 code points are drawn
  // from Basic Latin, Latin Supplements A/B, Greek, Cyrillic, Latin
  // Extended Additional, and Greek Extended — all in the BMP, so each
  // is one UTF-16 code unit. The defining property
  // `codepoint(alphabet(b)) ≡ b (mod 256)` is verified at module load
  // by `verifyAlphabet` below.
  val alphabetString: String =
    "ḀḁЂЃĄąĆćȈȉЊḋЌḍĎďȐȑĒГДȕЖЗĘęȚțĜĝḞḟḠḡḢḣḤĥȦȧШḩЪЫЬЭĮį" +
      "0123456789ĺĻļĽľĿŀABCDEFGHIJKLMNOPQRSTUVWXYZṛќѝŞşŠ" +
      "abcdefghijklmnopqrstuvwxyzŻżṽžſẀẁẂẃẄẅẆẇẈẉΊẋẌẍΎƏҐґƒẓΔƕƖẗẘẙҚқƜƝΞƟ" +
      "ƠơҢңƤƥΦƧƨΩΪΫάέήίưᾱβγδεζҷᾸικλμẽξοπӁӂÃτÅÆÇψωϊϋỌύώϏ" +
      "ÐǑǒǓÔϕӖϗῘÙῚӛӜӝÞӟàῡǢǣӤåæçǨῩӪӫìíӮӯðñỲỳôỵǶỷӸùῺûǼǽþǿ"

  val alphabet: Array[Char]^{} =
    val arr: Array[Char]^ = Array.allocate[Char](256)
    var i = 0

    while i < 256 do
      arr(i) = Primitive.charAt(alphabetString, i)
      i += 1

    Array.freeze(arr)

  private val membership: Array[Boolean]^{} =
    val table: Array[Boolean]^ = Array.allocate[Boolean](Char.MaxValue.toInt + 1)
    var i = 0

    while i < 256 do
      table(alphabet.readUnchecked(i).toInt) = true
      i += 1

    Array.freeze(table)

  // Exact alphabet membership, used by the pragma parser to classify a
  // phrase as a schema signature by form (§8: length and membership are
  // checked at parse time; palimpsest decodability at resolution time).
  def valid(char: Char): Boolean = membership.readUnchecked(char.toInt)

  // Self-check the alphabet's defining property — every implementation
  // MUST verify it per §4. We do it at module load so a transcription
  // error fails fast rather than surfacing as silent decode corruption.
  locally:
    if Primitive.length(alphabetString) != 256 then
      sys.error(s"BASE-256 alphabet has ${Primitive.length(alphabetString)} chars, expected 256")

    var i = 0

    while i < 256 do
      val c = alphabet.readUnchecked(i)

      if c.toInt % 256 != i then
        val hex = fourDigits(c.toInt)
        sys.error(s"BASE-256 alphabet[$i] = U+$hex (mod 256 = ${c.toInt % 256}, expected $i)")

      i += 1

    val seen = new scala.Array[Boolean](Char.MaxValue.toInt + 1)
    var j = 0

    while j < 256 do
      val ord = alphabet.readUnchecked(j).toInt
      if seen(ord) then sys.error(s"BASE-256 alphabet has duplicate char at index $j")
      seen(ord) = true
      j += 1

  // Encode a byte sequence to its BASE-256 textual form. Each byte
  // becomes one Unicode character; the result has the same length in
  // characters as the input has in bytes.
  def encode(data: Data): Text =
    val sb = TextBuilder(data.length * 2)
    var i = 0

    while i < data.length do
      sb.append(alphabet.readUnchecked(data.readUnchecked(i) & 0xff))
      i += 1

    sb()

  // Permissive decode (§9). Every input character — a code point, so a
  // supplementary character is one character and yields one byte — is
  // mapped to `codepoint(c) mod 256`. Characters outside the alphabet are
  // not rejected; their residue is taken as-is.
  def decode(text: Text): Data =
    val s = text

    val out: Array[Byte]^ =
      Array.allocate[Byte](Primitive.codePointCount(s, 0, Primitive.length(s)))

    var i = 0
    var n = 0

    while i < Primitive.length(s) do
      val c = Primitive.codePointAt(s, i)
      out(n) = (c % 256).toByte
      n += 1
      i += Character.charCount(c)

    Array.freeze(out)

  // Strict decode (§9). Verifies every input character is a member of the
  // alphabet; raises a `Base256.Error` naming every offending character by
  // its zero-based code-point index (not a byte or UTF-16 offset) and its
  // code point, so that an editor can locate each one. Successful decoding
  // behaves identically to `decode`.
  def decodeStrict(text: Text): Data raises Base256.Error =
    val s = text

    val out: Array[Byte]^ =
      Array.allocate[Byte](Primitive.codePointCount(s, 0, Primitive.length(s)))

    var offenders = scala.collection.immutable.List.empty[Base256.Offender]
    var i = 0
    var n = 0

    while i < Primitive.length(s) do
      val c = Primitive.codePointAt(s, i)

      if c > 0xffff || !membership.readUnchecked(c)
      then offenders = Base256.Offender(n, c) :: offenders

      out(n) = (c % 256).toByte
      n += 1
      i += Character.charCount(c)

    if !offenders.isEmpty
    then abort(Base256.Error(Base256.Error.Reason.NotInAlphabet(offenders.reverse)))

    Array.freeze(out)

  // A code point in hexadecimal, of four digits at least. `String.format` would link its
  // formatter into every Scala.js program which reads TEL (#2815).
  private def fourDigits(codepoint: Int): String =
    val digits = Primitive.toUpperCase(Integer.toHexString(codepoint).nn)
    Primitive.substring("0000", Primitive.length(digits).min(4))+digits

  // A character outside the alphabet: its zero-based code-point index in
  // the input, and its code point.
  case class Offender(position: Int, codepoint: Int):
    def render: Text =
      val cp = "U+"+fourDigits(codepoint)
      Text(s"`${new String(Character.toChars(codepoint))}` ($cp) at position $position")

  // Base256Error → Base256.Error
  object Error:

    object Reason:
      given communicable: Reason is Communicable =
        case NotInAlphabet(offenders) =>
          val listed = Text(offenders.map(_.render).mkString(", "))
          m"the characters $listed are not in the BASE-256 alphabet"

    enum Reason(val number: Int) extends Clarification:
      // §9: every offending character is reported, not only the first.
      case NotInAlphabet(offenders: scala.collection.immutable.List[Base256.Offender])
      extends Reason(1)

  case class Error(reason: Base256.Error.Reason)(using Diagnostics)
  extends fulminate.Error(118, 3, reason.number)(m"the BASE-256 string is invalid because $reason")
