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
package distillate

import scala.caps
import scala.reflect

import anticipation.*
import contingency.*
import gigantism.Every
import prepositional.*
import rudiments.*
import vacuous.*
import murmuration.to

trait Decodable2:
  given generic: [value] => value is Decodable in value = identity(_)

object Decodable extends Decodable2:
  // Why an integer failed to parse: well-formed digits can only have been out of range. Only
  // ASCII digits are well-formed, as in `Numerals`.
  private def reason(text: Text): Number.Error.Reason =
    val signed = Primitive.startsWith(text, "+") || Primitive.startsWith(text, "-")
    val digits = if signed then Primitive.substring(text, 1) else text

    val numeric =
      !Primitive.isEmpty(digits) && digits.stdlib.forall: char => char >= '0' && char <= '9'

    if numeric then Number.Error.Reason.OutOfRange else Number.Error.Reason.Unparseable

  // The SAM instances below raise through their resolution-scoped tactic, which shares each
  // instance's given-resolution lifetime: honest capabilities (every given that includes a
  // tactic is a capability; Jon, 2026-07-12). See rep/DECISIONS.md.
  given int: (number: Tactic[Number.Error]^) => ((Int is Decodable in Text)^{number, caps.any}) =
    text => Numerals.int(text)(abort(Number.Error(text, Int, reason(text))))

  given byte: (tactic: Tactic[Number.Error]^)
  =>  ( (Byte is Decodable in Text)^{tactic, caps.any} ) =
    text => Numerals.byte(text)(abort(Number.Error(text, Byte, reason(text))))

  given short: (tactic: Tactic[Number.Error]^)
  =>  ( (Short is Decodable in Text)^{tactic, caps.any} ) =
    text => Numerals.short(text)(abort(Number.Error(text, Short, reason(text))))

  given long: (tactic: Tactic[Number.Error]^)
  =>  ( (Long is Decodable in Text)^{tactic, caps.any} ) =
    text => Numerals.long(text)(abort(Number.Error(text, Long, reason(text))))

  // A number of bytes, written as a plain decimal number, as an HTTP `Content-Length` is. Here
  // rather than in `Memory`'s companion, which is in rudiments, below distillate. The error
  // names `Long`, the representation which the text failed to parse as.
  given memory: (tactic: Tactic[Number.Error]^)
  =>  ( (Memory is Decodable in Text)^{tactic, caps.any} ) =
    text => Memory(Numerals.long(text)(abort(Number.Error(text, Long, reason(text)))))

  given double: (tactic: Tactic[Number.Error]^)
  =>  ( (Double is Decodable in Text)^{tactic, caps.any} ) =
    text =>
      Numerals.double(text)(abort(Number.Error(text, Double, Number.Error.Reason.Unparseable)))

  given float: (tactic: Tactic[Number.Error]^)
  =>  ( (Float is Decodable in Text)^{tactic, caps.any} ) =
    text => Numerals.float(text)(abort(Number.Error(text, Float, Number.Error.Reason.Unparseable)))

  // Exactly one character: empty text, or more than one character, is not a `Char`
  given char: (tactic: Tactic[Character.Error]^)
  =>  ( (Char is Decodable in Text)^{tactic, caps.any} ) =
    text =>
      if Primitive.length(text) == 1 then Primitive.charAt(text, 0)
      else abort(Character.Error(text))

  // Every `Truth` in scope is consulted, lowercased and trimmed, so `true`/`false` is always
  // read and the spellings in `truths` join it by import.
  given boolean: (tactic: Tactic[Truth.Error]^, truths: Every[Truth])
  =>  ( (Boolean is Decodable in Text)^{tactic, caps.any} ) =
    text =>
      val normalized: Text = Primitive.toLowerCase(Primitive.trim(text))

      truths.values.iterator.map(_(normalized)).find(_.present).optional
      . or(abort(Truth.Error(text)))

  given enumeration: [enumeration <: reflect.Enum: {Enumerable, Identifiable as identifiable}]
  =>  ( tactic: Tactic[Enumerable.Error]^ )
  =>  ( (enumeration is Decodable in Text)^{tactic, caps.any} ) =
    value =>

      enumeration.value(identifiable.decode(value)).or:
        val names = enumeration.values.to[List].map(enumeration.name(_)).map(enumeration.encode(_))
        abort(Enumerable.Error(value, enumeration.name, names))

  // The three policies an `Optional` (or `Option`) decoder in a format consults, each indexed
  // by the format (`Decodable.Absence in Json`) so one format can be strict while another is
  // lenient in the same scope. The companion defaults are generic over the form; a format's
  // `optionalityOptions` given, imported by name, outranks them. They are traits with a factory
  // rather than enums because an enum case cannot carry a per-format `Form` member.

  object Absence:
    def apply[form](strict0: Boolean): Absence in form =
      new Absence:
        type Form = form
        def strict: Boolean = strict0

    given default: [form] => Absence in form = Absence(false)

  // How a key the document omits reads: lenient yields `Unset`/`None`, strict raises the
  // format's absence error
  trait Absence extends Formal:
    def strict: Boolean

  object Nullity:
    def apply[form](strict0: Boolean): Nullity in form =
      new Nullity:
        type Form = form
        def strict: Boolean = strict0

    given default: [form] => Nullity in form = Nullity(false)

  // How the format's explicit null reads; only formats with a null literal consult it
  trait Nullity extends Formal:
    def strict: Boolean

  object Fault:
    def apply[form](strict0: Boolean): Fault in form =
      new Fault:
        type Form = form
        def strict: Boolean = strict0

    given default: [form] => Fault in form = Fault(true)

  // How a value that is present but rejected by the inner decoder reads: strict (the default)
  // lets the error through, lenient yields `Unset`/`None`
  trait Fault extends Formal:
    def strict: Boolean

trait Decodable extends Typeclass, Formal, Locative:
  inline def decodable: this.type = this
  def decoded(value: Form): Self

  // Identity by default. Typeclass instances that track positional focus
  // values (see Jacinta's `JsonDecodable`) override this to enrich a focus
  // with information derivable from the `Form` after decoding. `Locus`
  // stays abstract so each instance specifies its own focus type.
  def position(value: Form, focus: Locus): Locus = focus

  def map[self2](lambda: Self => self2): (self2 is Decodable in Form)^{this, lambda} =
    value => lambda(decodable.decoded(value))
