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

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import distillate.*
import gigantism.*
import gossamer.*
import prepositional.*
import vacuous.*

object Inlinable:
  // Generates a monomorphic `Tel.Parsable` for a case class at compile
  // time, like `Tel.Parsable.staged`, but composed through `Inlinable`
  // instances: nested records, collection gathering and custom leaf parsers
  // all inline into one flat parser.
  inline def parsable[value]: value is Tel.Parsable =
    ${stratiform.stagedInternal.inlinableParsable[value]}

  // The structural instance for a case class: reflects `Self` when invoked
  // (no macro — `Type[Self]` arrives with the call).
  def derived[product]: product is Inlinable = ProductInlinable[product]()

  object ForTel:
    def derived[value]: ForTel[value] = ForTel(Inlinable.derived[value])

  // The `derives`-clause carrier: a `Self`-typed typeclass cannot appear in
  // a `derives` clause (it has no type parameters), so `case class Play(...)
  // derives Inlinable.ForTel` synthesizes this parameterized subtrait —
  // which *is* a `Play is Inlinable` — into `Play`'s companion, where the
  // staging summon finds it. The resolution ladder unwraps the delegate so
  // structural instances keep their generator identities.
  final class ForTel[value](delegate0: value is Inlinable) extends Inlinable:
    type Self = value
    private[stratiform] def delegate: value is Inlinable = delegate0

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[value])
    :   Term of value =

      delegate0.parse(reader, indent)

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      delegate0.absent(tactic)

  private[stratiform] final class ProductInlinable[product]() extends Inlinable:
    type Self = product

    // A record field's value is its children, one level deeper than its own
    // entry line — the derived engine's `parse(reader, indent)`.
    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[product])
    :   Term of product =

      ' {
          $reader.finishLine()
          val indent1 = $indent + 1
          ${stagedInternal.productFields[product](reader, 'indent1)}
        }

  // The structural instance for a sealed sum whose variants are all
  // inlinable case classes: the wire form is a single child compound keyed
  // by the variant's kebab-cased name (the AST disjunction's form), so the
  // generated code dispatches on that keyword and parses the chosen variant
  // in place — no document AST, no `delegate`.
  private[stratiform] final class SumInlinable[sum]() extends Inlinable:
    type Self = sum

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[sum])
    :   Term of sum =

      stagedInternal.sumBody[sum](reader, indent)

  private[stratiform] final class IterableInlinable[element](val element0: element is Inlinable)
  extends Inlinable:
    type Self = Iterable[element]

    // A single entry read as a collection: one element — the runtime
    // `Tel.Parsable.iterable`'s behavior when handed a lone compound. In
    // *field* position the deriving generator never calls this: it gathers
    // each occurrence of the keyword through the element's own generator.
    def parse
      ( reader: Term of (? <: Tel.Reader), indent: Term of Int )
      ( using Quotes, Lucid[Iterable[element]] )
    :   Term of Iterable[element] =

      stagedInternal.iterableBody[Iterable[element]](reader, indent, element0)

  // ── Instances ──────────────────────────────────────────────────────────
  // The leaf generators mirror the primitive `Tel.Parsable` instances
  // exactly — including the `Absent`/`NotScalar` fault split — so direct,
  // staged and inlined reads yield equal values and equal errors. `Double`
  // keeps the text path, like `doubleParsable`.

  given int: (Int is Inlinable) = new Inlinable:
    type Self = Int

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Int])
    :   Term of Int =

      '{$reader.int().lay(Tel.Parsable.scalarFault($reader, t"Int", 0)) { value => value}}

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Int])
    :   Term of Int =

      '{Tel.Parsable.missing[Int](0)(using $tactic)}

  given long: (Long is Inlinable) = new Inlinable:
    type Self = Long

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Long])
    :   Term of Long =

      '{$reader.long().lay(Tel.Parsable.scalarFault($reader, t"Long", 0L)) { value => value}}

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Long])
    :   Term of Long =

      '{Tel.Parsable.missing[Long](0L)(using $tactic)}

  given boolean: (Boolean is Inlinable) = new Inlinable:
    type Self = Boolean

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Boolean])
    :   Term of Boolean =

      ' {
          $reader.boolean().lay(Tel.Parsable.scalarFault($reader, t"Boolean", false)):
            value => value
        }

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Boolean])
    :   Term of Boolean =

      '{Tel.Parsable.missing[Boolean](false)(using $tactic)}

  given double: (Double is Inlinable) = new Inlinable:
    type Self = Double

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Double])
    :   Term of Double =

      ' {
          $reader.atom().lay({ $reader.fault(Tel.Error.Reason.Absent); 0.0 }): atom =>
            Numerals.double(atom):
              $reader.fault(Tel.Error.Reason.NotScalar(atom, t"Double"))
              0.0
        }

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Double])
    :   Term of Double =

      '{Tel.Parsable.missing[Double](0.0)(using $tactic)}

  given text: (Text is Inlinable) = new Inlinable:
    type Self = Text

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Text])
    :   Term of Text =

      '{$reader.atom().lay({ $reader.fault(Tel.Error.Reason.Absent); t"" }) { atom => atom}}

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Text])
    :   Term of Text =

      '{Tel.Parsable.missing[Text](t"")(using $tactic)}

  given string: (String is Inlinable) = new Inlinable:
    type Self = String

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[String])
    :   Term of String =

      '{$reader.atom().lay({ $reader.fault(Tel.Error.Reason.Absent); "" }) { atom => atom.s}}

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[String])
    :   Term of String =

      '{Tel.Parsable.missing[String]("")(using $tactic)}

  given iterable: [collection <: Iterable, element]
  =>  ( element0: element is Inlinable )
  =>  ( collection[element] is Inlinable ) =
    Universal.cast[collection[element] is Inlinable](IterableInlinable[element](element0))

// The term-level counterpart of `Tel.Parsable`: a typeclass whose methods
// are macro-time code generators, following jacinta's `Inlinable` exactly.
// An instance receives a `Term` of the reader (and, because a TEL value is
// an *entry* whose extent depends on its indent, a `Term` of the current
// indent) and returns a `Term` of the decoded value, which the deriving
// macro splices directly into its generated parser — so an instance
// contributes *inlined* code, with no runtime dispatch, no instance arrays
// and no adapter hops between composed parsers.
//
// Instances are ordinary runtime values: code generation is deferred to the
// `parse` call, which receives the `Quotes` and the `Type` of `Self`, so
// `derived` needs no macro of its own. At a `Inlinable.parsable[T]`
// expansion, the instance behind each summoned given is obtained *live* by
// running the implicit search inside an in-macro staging compiler (the
// prescience mechanism), which composes conditional instances — a collection
// of a custom element, for example — through ordinary given resolution. The
// constraint this inherits: an instance (and its type) must be compiled in
// an earlier run than the expansion; same-run instances degrade to a spliced
// runtime call through `Tel.Field`.
trait Inlinable extends Typeclass:
  def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[Self])
  :   Term of Self

  // What a field of this type yields when its keyword never arrives,
  // mirroring the runtime instances: an abort unless overridden (the
  // primitive instances raise and continue with a sentinel).
  def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[Self]): Term of Self =
    '{abort(Tel.Error(Tel.Error.Reason.Absent))(using $tactic)}
