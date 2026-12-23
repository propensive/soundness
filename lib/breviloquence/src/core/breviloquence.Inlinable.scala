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
package breviloquence

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import prepositional.*

@unexported
object Inlinable:
  // Generates a monomorphic `Cbor.Parsable` for a case class or a
  // key-discriminated sealed sum at compile time, composed through
  // `Inlinable` instances: nested records, collection loops, variant
  // dispatch and custom leaf parsers all inline into one flat parser.
  inline def parsable[value]: value is Cbor.Parsable =
    ${breviloquence.inlining.inlinableParsable[value]}

  // The writing counterpart: a monomorphic `Cbor.Printable` that writes a value straight into
  // a byte producer, composed through the same instances.
  inline def printable[value]: value is Cbor.Printable =
    ${breviloquence.inlining.inlinablePrintable[value]}

  // Evidence that the generator builds a type's codec structurally, as a record: the condition
  // on `import codecs.direct`'s generated instances. Its given fails for any other type, so the
  // search for a generated instance fails too, and the derived path resolves instead.
  object Generates:
    transparent inline given generates: [value] => Generates[value] =
      ${breviloquence.inlining.generates[value]}

  final class Generates[value]()

  // The expansion-time evaluation of a user-written instance, and of a sum's
  // `Discriminable in Cbor`. Both are ordinary runtime values, which the generator can
  // only consult by evaluating them inside the macro — which takes an in-macro staging
  // compiler, and with it the compiler jars that core does not depend on.
  // `breviloquence.staged` holds the implementation by name; without it on
  // the classpath, a field whose type has only a user-written instance takes the
  // runtime seam, and a sum is decoded through its `Decodable in Cbor`.
  object Stager:
    // `breviloquence.staged`, when it is on the macro classpath, holds the implementation as
    // a nested object, whose singleton is its static `MODULE$` field. `Class.forName/1`
    // searches this macro's own classloader, and unlike `ServiceLoader` it compiles for Scala
    // Native.
    private lazy val loaded: Option[Stager] =
      try
        val implementation = Class.forName("breviloquence.InlinableStager$Implementation$").nn
        Some(Universal.cast[Stager](implementation.getField("MODULE$").nn.get(null).nn))
      catch case _: ClassNotFoundException | _: LinkageError => None

    def summon[field: Lucid](using Quotes): Option[Inlinable] = loaded.flatMap(_.summon[field])

    def discriminantKey[sum: Lucid](using Quotes): Option[String] =
      loaded.flatMap(_.discriminantKey[sum])

  trait Stager:
    def summon[field: Lucid](using Quotes): Option[Inlinable]
    def discriminantKey[sum: Lucid](using Quotes): Option[String]

  // The structural instance for a case class: reflects `Self` when invoked
  // (no macro — `Type[Self]` arrives with the call).
  def derived[product]: product is Inlinable = ProductInlinable[product]()

  object ForCbor:
    def derived[value]: ForCbor[value] = ForCbor(Inlinable.derived[value])

  // The `derives`-clause carrier: a `Self`-typed typeclass cannot appear in
  // a `derives` clause (it has no type parameters), so `case class Play(...)
  // derives Inlinable.ForCbor` synthesizes this parameterized subtrait —
  // which *is* a `Play is Inlinable` — into `Play`'s companion, where the
  // staging summon finds it. The resolution ladder unwraps the delegate so
  // structural instances keep their generator identities.
  final class ForCbor[value](delegate0: value is Inlinable) extends Inlinable:
    type Self = value
    private[breviloquence] def delegate: value is Inlinable = delegate0

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[value]): Term of value =
      delegate0.parse(reader)

    override def absent(tactic: Term of (? <: Tactic[Cbor.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      delegate0.absent(tactic)

    override def prints: Boolean = delegate0.prints

    override def write(value: Term of value, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[value] )
    :   Term of Unit =

      delegate0.write(value, out)

  private[breviloquence] final class ProductInlinable[product]() extends Inlinable:
    type Self = product

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[product]): Term of product =
      inlining.productBody[product](reader)

    override def prints: Boolean = true

    override def write(value: Term of product, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[product] )
    :   Term of Unit =

      inlining.productWrite[product](value, out)

  private[breviloquence] final class IterableInlinable[element](element0: element is Inlinable)
  extends Inlinable:
    type Self = Iterable[element]

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Iterable[element]])
    :   Term of Iterable[element] =

      inlining.iterableBody[Iterable[element]](reader, element0)

    override def prints: Boolean = element0.prints

    override def write
      ( value: Term of Iterable[element],
        out:   Term of (? <: zephyrine.Producer.Bytes) )
      ( using Quotes, Lucid[Iterable[element]] )
    :   Term of Unit =

      inlining.iterableWrite[Iterable[element]](value, out, element0)

  // The structural instance for a sealed sum whose `Discriminable in Cbor`
  // is the key-discriminated shape (`Cbor.DiscriminantKey`): the variant is
  // chosen by a scan-ahead of the discriminant entry, then parsed from the
  // start of the map as its product, with the discriminant entry skipped as
  // an unknown key — exactly the AST disjunction's semantics.
  private[breviloquence] final class SumInlinable[sum](key: String, printing: Boolean)
  extends Inlinable:
    type Self = sum

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[sum]): Term of sum =
      inlining.sumBody[sum](reader, key)

    override def prints: Boolean = printing

    override def write(value: Term of sum, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[sum] )
    :   Term of Unit =

      inlining.sumWrite[sum](value, out, key)

  // ── Instances ──────────────────────────────────────────────────────────
  // The leaf generators mirror the AST accessors' coercions exactly; the
  // conditional collection instance composes through given resolution when
  // the graph is resolved inside the staging compiler.

  given int: (Int is Inlinable) = new Inlinable:
    type Self = Int

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Int]): Term of Int =
      '{$reader.int()}

    override def prints: Boolean = true

    override def write(value: Term of Int, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Int] )
    :   Term of Unit =

      '{Cbor.Printable.writeLong($out, $value.toLong)}

  given long: (Long is Inlinable) = new Inlinable:
    type Self = Long

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Long]): Term of Long =
      '{$reader.long()}

    override def prints: Boolean = true

    override def write(value: Term of Long, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Long] )
    :   Term of Unit =

      '{Cbor.Printable.writeLong($out, $value)}

  given double: (Double is Inlinable) = new Inlinable:
    type Self = Double

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Double]): Term of Double =
      '{$reader.double()}

    override def prints: Boolean = true

    override def write(value: Term of Double, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Double] )
    :   Term of Unit =

      '{Cbor.Printable.writeDouble($out, $value)}

  given float: (Float is Inlinable) = new Inlinable:
    type Self = Float

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Float]): Term of Float =
      '{$reader.double().toFloat}

    override def prints: Boolean = true

    override def write(value: Term of Float, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Float] )
    :   Term of Unit =

      '{Cbor.Printable.writeDouble($out, $value.toDouble)}

  given boolean: (Boolean is Inlinable) = new Inlinable:
    type Self = Boolean

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Boolean]): Term of Boolean =
      '{$reader.boolean()}

    override def prints: Boolean = true

    override def write(value: Term of Boolean, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Boolean] )
    :   Term of Unit =

      '{Cbor.Printable.writeBoolean($out, $value)}

  given text: (Text is Inlinable) = new Inlinable:
    type Self = Text

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Text]): Term of Text =
      '{$reader.text()}

    override def prints: Boolean = true

    override def write(value: Term of Text, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Text] )
    :   Term of Unit =

      '{Cbor.Printable.writeText($out, $value.s)}

  given string: (String is Inlinable) = new Inlinable:
    type Self = String

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[String]): Term of String =
      '{$reader.string()}

    override def prints: Boolean = true

    override def write(value: Term of String, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[String] )
    :   Term of Unit =

      '{Cbor.Printable.writeText($out, $value)}

  given byteString: ((Data) is Inlinable) = new Inlinable:
    type Self = Data

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Data]): Term of Data =
      Universal.cast[Term of Data]('{$reader.byteString()})

    override def prints: Boolean = true

    override def write(value: Term of Data, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Data] )
    :   Term of Unit =

      '{Cbor.Printable.writeBytes($out, $value)}

  given cbor: (Cbor is Inlinable) = new Inlinable:
    type Self = Cbor

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Cbor]): Term of Cbor =
      '{$reader.value()}

    override def prints: Boolean = true

    override def write(value: Term of Cbor, out: Term of (? <: zephyrine.Producer.Bytes))
      ( using Quotes, Lucid[Cbor] )
    :   Term of Unit =

      '{Cbor.Printable.writeAst($out, Cbor.unseal($value))}

  given iterable: [collection <: Iterable, element]
  =>  ( element0: element is Inlinable )
  =>  ( collection[element] is Inlinable ) =
    Universal.cast[collection[element] is Inlinable](IterableInlinable[element](element0))

// The term-level counterpart of `Cbor.Parsable`: a typeclass whose methods
// are macro-time code generators. An instance receives a `Term` of the
// reader and returns a `Term` of the decoded value, which the deriving
// macro splices directly into its generated parser — so an instance
// contributes *inlined* code, with no runtime dispatch, no instance arrays
// and no adapter hops between composed parsers.
//
// Instances are ordinary runtime values: code generation is deferred to the
// `parse` call, which receives the `Quotes` and the `Type` of `Self`, so
// `derived` needs no macro of its own. At a `Cbor.Inlinable.parsable[T]`
// expansion, the instance behind each summoned given is obtained *live* by
// running the implicit search inside an in-macro staging compiler (the
// prescience mechanism), which composes conditional instances — a collection
// of a custom element, for example — through ordinary given resolution. The
// constraint this inherits: an instance (and its type) must be compiled in
// an earlier run than the expansion; same-run instances degrade to a spliced
// runtime call through the `Decodable in Cbor` bridge.
trait Inlinable extends Typeclass:
  def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[Self]): Term of Self

  // The printing side, for `Inlinable.printable`: whether the instance generates a printer, and
  // if so the code that writes a value into the byte producer, which travels as a neutral
  // carrier (`Cbor.Printable`'s writers reassert it per use), since generated code is
  // capture-erased. An instance that does not print — the default, so a parse-only instance
  // stays honest — puts its field on the `Encodable in Cbor` seam.
  def prints: Boolean = false

  def write(value: Term of Self, out: Term of (? <: zephyrine.Producer.Bytes))
    ( using Quotes, Lucid[Self] )
  :   Term of Unit =

    halt(m"the Inlinable for ${Type[Self].show} generates no printer")

  // What a field of this type yields when its key is absent from the map,
  // mirroring the runtime instances: an abort unless overridden.
  def absent(tactic: Term of (? <: Tactic[Cbor.Error]))(using Quotes, Lucid[Self]): Term of Self =
    '{Cbor.Parsable.missing[Self]()(using $tactic)}
