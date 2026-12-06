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
package xylophone

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import vacuous.*

object Inlinable:
  // Generates a monomorphic `Xml.Parsable` for a case class at compile
  // time, like `Xml.Parsable.staged`, but composed through `Inlinable`
  // instances: nested records, collection gathering and custom leaf parsers
  // all inline into one flat parser.
  inline def parsable[value]: value is Xml.Parsable =
    ${xylophone.inlining.inlinableParsable[value]}

  // The writing counterpart: a monomorphic `Xml.Printable` that writes a record's compact XML
  // text straight into a writer.
  inline def printable[value]: value is Xml.Printable =
    ${xylophone.inlining.inlinablePrintable[value]}

  // Evidence that the generator builds a type's codec structurally, as a record: the condition
  // on `import codecs.direct`'s generated instances. Its given fails for any other type, so the
  // search for a generated instance fails too, and the derived path resolves instead.
  object Generates:
    transparent inline given generates: [value] => Generates[value] =
      ${xylophone.inlining.generates[value]}

  final class Generates[value]()

  // The expansion-time evaluation of a user-written instance, and of a sum's
  // `Discriminable in Xml`. An `Inlinable` given is an
  // ordinary runtime value, so the generator can only call its `parse` by evaluating the given
  // inside the macro — which takes an in-macro staging compiler, and with it the compiler jars
  // that core does not depend on. `xylophone.staged` holds the implementation by
  // name; without it on the classpath, a field whose type has only a user-written instance
  // takes the runtime seam.
  object Stager:
    // `xylophone.staged`, when it is on the macro classpath, holds the implementation as
    // a nested object, whose singleton is its static `MODULE$` field. `Class.forName/1`
    // searches this macro's own classloader, and unlike `ServiceLoader` it compiles for Scala
    // Native.
    private lazy val loaded: Option[Stager] =
      try
        val implementation = Class.forName("xylophone.InlinableStager$Implementation$").nn
        Some(implementation.getField("MODULE$").nn.get(null).nn.asInstanceOf[Stager])
      catch case _: ClassNotFoundException | _: LinkageError => None

    def summon[field: Lucid](using Quotes): Option[Inlinable] = loaded.flatMap(_.summon[field])

    def discriminantAttribute[sum: Lucid](using Quotes): Option[String] =
      loaded.flatMap(_.discriminantAttribute[sum])

  trait Stager:
    def summon[field: Lucid](using Quotes): Option[Inlinable]
    def discriminantAttribute[sum: Lucid](using Quotes): Option[String]

  // The structural instance for a case class: reflects `Self` when invoked
  // (no macro — `Type[Self]` arrives with the call).
  def derived[product]: product is Inlinable = ProductInlinable[product]()

  object ForXml:
    def derived[value]: ForXml[value] = ForXml(Inlinable.derived[value])

  // The `derives`-clause carrier: a `Self`-typed typeclass cannot appear in
  // a `derives` clause (it has no type parameters), so `case class Play(...)
  // derives Inlinable.ForXml` synthesizes this parameterized subtrait —
  // which *is* a `Play is Inlinable` — into `Play`'s companion, where the
  // staging summon finds it. The resolution ladder unwraps the delegate so
  // structural instances keep their generator identities.
  final class ForXml[value](delegate0: value is Inlinable) extends Inlinable:
    type Self = value
    private[xylophone] def delegate: value is Inlinable = delegate0

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[value]): Term of value =
      delegate0.parse(reader)

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[value] )
    :   Term of value =

      delegate0.absent(tactic, foci)

  private[xylophone] final class ProductInlinable[product]() extends Inlinable:
    type Self = product

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[product]): Term of product =
      inlining.productFields[product](reader)

    // A missing (or wrong-shape) record: one raise at the current focus,
    // then a user-supplied `Default` sentinel or a per-sub-field absent
    // build — the derived engine's `absent()` exactly.
    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[product] )
    :   Term of product =

      inlining.productAbsent[product](tactic, foci)

  // The structural instance for a sealed sum whose variants are all
  // inlinable case classes and whose `Discriminable in Xml` is an
  // `Xml.DiscriminantAttribute` (established live, through the staging
  // summon): the variant rides in an attribute of the open tag, so the
  // generated code dispatches on it straight off the reader and parses the
  // chosen variant's fields in place — no element AST, no `delegate`.
  private[xylophone] final class SumInlinable[sum](val attribute: String) extends Inlinable:
    type Self = sum

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[sum]): Term of sum =
      inlining.sumBody[sum](reader, attribute)

    // A missing sum field: the AST disjunction over the `Absent` sentinel —
    // no discriminator, so a raise-plus-`Default` or an abort.
    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[sum] )
    :   Term of sum =

      inlining.sumAbsent[sum](tactic)

  private[xylophone] final class IterableInlinable[element](val element0: element is Inlinable)
  extends Inlinable:
    type Self = Iterable[element]

    // A single element read as a collection: one element — the runtime
    // `Xml.Parsable.iterable`'s behavior when handed a lone element. In
    // *field* position the deriving generator never calls this: it gathers
    // each same-name occurrence through the element's own generator.
    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Iterable[element]])
    :   Term of Iterable[element] =

      inlining.iterableBody[Iterable[element]](reader, element0)

    // A missing collection field is the empty collection on both paths.
    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Iterable[element]] )
    :   Term of Iterable[element] =

      inlining.iterableAbsent[Iterable[element]](element0)

  // ── Instances ──────────────────────────────────────────────────────────
  // The leaf generators mirror the primitive `Xml.Parsable` instances (the
  // staged parser's builtin arms) exactly, so direct, staged and inlined
  // reads yield equal values and equal errors.

  given int: (Int is Inlinable) = new Inlinable:
    type Self = Int

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Int]): Term of Int =
      '{Xml.intParsable.parse($reader)}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Int] )
    :   Term of Int =

      '{Xml.Parsable.missing[Int](0)(using $tactic)}

  given long: (Long is Inlinable) = new Inlinable:
    type Self = Long

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Long]): Term of Long =
      '{Xml.longParsable.parse($reader)}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Long] )
    :   Term of Long =

      '{Xml.Parsable.missing[Long](0L)(using $tactic)}

  given double: (Double is Inlinable) = new Inlinable:
    type Self = Double

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Double]): Term of Double =
      '{Xml.doubleParsable.parse($reader)}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Double] )
    :   Term of Double =

      '{Xml.Parsable.missing[Double](0.0)(using $tactic)}

  given float: (Float is Inlinable) = new Inlinable:
    type Self = Float

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Float]): Term of Float =
      '{Xml.floatParsable.parse($reader)}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Float] )
    :   Term of Float =

      '{Xml.Parsable.missing[Float](0.0f)(using $tactic)}

  given boolean: (Boolean is Inlinable) = new Inlinable:
    type Self = Boolean

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Boolean]): Term of Boolean =
      '{Xml.booleanParsable.parse($reader)}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Boolean] )
    :   Term of Boolean =

      '{Xml.Parsable.missing[Boolean](false)(using $tactic)}

  given text: (Text is Inlinable) = new Inlinable:
    type Self = Text

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Text]): Term of Text =
      '{$reader.text().or { $reader.fault(Xml.Error.Reason.Untextual(t"Text")); t""}}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[Text] )
    :   Term of Text =

      '{Xml.Parsable.missing[Text](t"")(using $tactic)}

  given string: (String is Inlinable) = new Inlinable:
    type Self = String

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[String]): Term of String =
      '{($reader.text().or { $reader.fault(Xml.Error.Reason.Untextual(t"String")); t"" }).s}

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[String] )
    :   Term of String =

      '{Xml.Parsable.missing[String]("")(using $tactic)}

  given iterable: [collection <: Iterable, element]
  =>  ( element0: element is Inlinable )
  =>  ( collection[element] is Inlinable ) =
    IterableInlinable[element](element0).asInstanceOf[collection[element] is Inlinable]

// The term-level counterpart of `Xml.Parsable`: a typeclass whose methods
// are macro-time code generators, following jacinta's `Inlinable` exactly.
// An instance receives a `Term` of the reader (positioned with the current
// element just opened) and returns a `Term` of the decoded value, which
// the deriving macro splices directly into its generated parser — so an
// instance contributes *inlined* code, with no runtime dispatch, no
// instance arrays and no adapter hops between composed parsers.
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
// runtime call through `Xml.Field`.
trait Inlinable extends Typeclass:
  def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[Self]): Term of Self

  // What a field of this type yields when no child element carries its
  // name, mirroring the runtime instances: an abort unless overridden (the
  // primitive instances raise and continue with a sentinel).
  def absent(tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]))
    ( using Quotes, Lucid[Self] )
  :   Term of Self =

    '{abort(Xml.Error(Xml.Error.Reason.Missing))(using $tactic)}
