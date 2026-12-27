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
package caesura

import scala.caps
import scala.compiletime.*
import scala.language.dynamics

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import parasite.*
import prepositional.*
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import wisteria.*
import zephyrine.*
import murmuration.to

trait Dsv2:
  // Generic fallback: any `Decodable in Text` (custom types, enums, `Uuid`, …)
  // decodes from the row's first cell. Held at lower priority than the primitive
  // `Decodable in Dsv` givens in `object Dsv` (which accrue errors via raise+yet)
  // so those win for Int/Long/Double/… where a `Decodable in Text` also exists —
  // mirroring how distillate keeps its generic instance in `Decodable2`.
  given decoder: [decodable] => (decodable: (decodable is Decodable in Text)^)
  =>  ( (decodable is Decodable in Dsv)^{decodable} ) =
    // A row of no cells is read as one empty cell.
    value => decodable.decoded(value.data.at(Prim).or(t""))

  // The write-side mirror of `read[Play in Dsv]`: `play.in[Text over Dsv]` is the value as a
  // single DSV record, encoded to the row and rendered in the `Dsv.Format` in scope.
  given encodableOver: [value] => (encodable: (value is Encodable in Dsv)^)
  =>  ( format: Dsv.Format )
  =>  ( (value is Encodable in (Text over Dsv))^{encodable} ) =

    value => Universal.cast[Text over Dsv](encodable.encode(value).show)

  // `play.in[Data over Dsv]`: the same text, encoded in the `Codepage` in scope.
  given encodableOverData: [value]
  =>  ( text: (value is Encodable in (Text over Dsv))^, codepage: hieroglyph.Codepage )
  =>  ( (value is Encodable in (Data over Dsv))^{text} ) =

    value => Universal.cast[Data over Dsv](codepage.encoded(text.encode(value)))

  // `source.read[Play in Dsv]` shorthand: decodes a single DSV record (the first
  // row) into `Play` through the row AST. Held below `aggregableParsed` in
  // `Dsv1`, so a type with a `Dsv.Parsable` takes the direct (AST-free) path
  // instead. The `Form` type-tag is added by an `asInstanceOf`
  // cast — `value in Dsv` is just `value { type Form = Dsv }`, so the cast is a
  // no-op at runtime.
  given aggregableIn: [value: Decodable in Dsv] => (format: Dsv.Format)
  =>  ( tactic: Tactic[Dsv.Error], buffering: Buffering )
  =>  ( ((value in Dsv) is Aggregable by Text)^{tactic} ) =

    new Aggregable:
      type Self = value in Dsv
      type Operand = Text

      def aggregate(text: Chain[Text]): value in Dsv =
        Universal.cast[value in Dsv]:
          // A source of no records is read as one record of no cells, whose fields are
          // then each reported missing.
          val sheet = summon[(Sheet is Aggregable by Text)^].aggregate(text)
          sheet.rows.head.or(Dsv(Array[Text]())).as[value]

      // Only the first record is read from a stream, and only as far as it extends; a stream
      // of no records is, as above, one record of no cells.
      override def accept(consume stream: (Stream[Text] over Credit)^): value in Dsv =
        Universal.cast[value in Dsv]:
          Sheet.parseRows(stream)
          . seek(_ => true)(Dsv(Array[Text]()).as[value])(_.as[value])

trait Dsv1 extends Dsv2:
  this: Dsv.type =>

  // The direct-read entry, gated on a `Dsv.Parsable` (above the AST-based
  // `aggregableIn` in `Dsv2`, so an instance switches the path, and below
  // `object Dsv`, whose `codecs` modes override it). `read[Play in Dsv]`
  // parses the first row. Captures the tactic it raises through.
  given aggregableParsed: [value] => (parsable: value is Dsv.Parsable)
  =>  ( format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  =>  ( ((value in Dsv) is Aggregable by Text)^{tactic} ) =
    new Aggregable:
      type Self = value in Dsv
      type Operand = Text

      def aggregate(text: Chain[Text]): value in Dsv = accept(Stream(text))

      override def accept(consume stream: (Stream[Text] over Credit)^): value in Dsv =
        val reader =
          Sheet.directReader(stream)

        if reader.nextRow() then Universal.cast[value in Dsv](parsable.parse(reader, 0))
        else tactic.abort(Dsv.Error(format, Dsv.Error.Reason.Absent))

  // The failing halves of the `codecs.strict` pairs in `object Dsv`: above `Dsv2`'s derived
  // entries, which they shadow for every type under the mode, and below the pairs, which take
  // every type with a direct codec first. Inline, so the error is raised after selection, at
  // the use site, naming the type.
  inline given aggregableStrictFailure: [value]
  =>  ( strict: Codecs.Strict )
  =>  ( (value in Dsv) is Aggregable by Text ) =

    Codecs.strictFailure[value]("caesura")

object Dsv extends Dsv1:
  // A sheet which is a resource on the classpath of the compilation is embedded as the code
  // which constructs the list of its rows, in the contextual `Dsv.Format` (see `embedding`).
  given embeddable: Dsv is hellenism.Embeddable = caesura.embedding.embeddable

  // A row is its cells: the headings it was read under are no part of it.
  given discernible: Dsv is Discernible = Discernible.by[Dsv](_.data)

  def apply(iterable: Iterable[Text]): Dsv =
    new Dsv(Array.from(iterable))

  // Flattens the per-field cell arrays of a derived product row into one `Dsv`. A plain
  // method rather than part of the inline derivation body: the fresh `any.rd` of the
  // intermediate buffers must not be minted inside an inline expansion, where it leaks
  // into the expansion site's capture sets.
  private[caesura] def flatten(arrays: Array[Array[Text]^{}]^{caps.any.rd}): Dsv =
    val raw = arrays
    new Dsv
      ( Array.gather[Text]: builder =>
          var index = 0

          while index < raw.length do
            raw.stdlib(index).stdlib.foreach(builder.add(_))
            index += 1 )

  def apply(text: Text*): Dsv = new Dsv(text.to[Array])

  // An absent cell (a short positional row, or a header column missing from the row) decodes
  // to `Unset`; a present cell — even an empty one — decodes its inner value. The product
  // decoder hands an empty `Dsv` to a field whose cell is absent (see `conjunction`). Sits at
  // the same priority as the primitive cell decoders (above the generic `decoder` in `Dsv2`),
  // and short-circuits an absent cell to `Unset` before the inner decoder would `raise` Absent.
  given optionalDecodable: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( absence: Decodable.Absence in Dsv,
        fault:   Decodable.Fault in Dsv,
        format:  Dsv.Format,
        tactic:  Tactic[Dsv.Error] )
  =>  ( decodable: (inner is Decodable in Dsv)^ )
  =>  ( (value is Decodable in Dsv)^{tactic, decodable} ) =
    // Captures its tactic and inner decoder, like the cell decoders above. The inner decoder is
    // by value, not by name: a row's fields are flat
    // (a recursive product would have infinite width), so nothing needs deferring, and a
    // deferred thunk would alias the tactic it closes over with the `tactic` parameter — a
    // separation failure under a tracked tactic. The `optionalityOptions` policies vary
    // either side: a strict absence raises `Absent`, and lenient faults decode the cell under
    // `tactic.tolerate`.
    row =>
      if row.data.length == 0 then
        if absence.strict then abort(Dsv.Error(format, Dsv.Error.Reason.Absent)) else Unset
      else if fault.strict then
        decodable.decoded(row)
      else
        tactic.tolerate(decodable.decoded(row)).or(Unset)

  given encoder: [encodable: Encodable in Text] => encodable is Encodable in Dsv =
    value => Dsv(encodable.encode(value))

  // Primitive cell decoders. Unlike the generic `decoder` (which bottoms out in
  // distillate's `abort`ing text decoders), these register an error and continue
  // with a sentinel value (`raise … yet sentinel`), so that when a row is decoded
  // into a product under a `validate[Sheet.Cell]` boundary every malformed cell is
  // accrued rather than the first failure aborting the whole record. An absent
  // cell (short row / missing column) is distinguished from a present-but-
  // unparseable one. The real cell location is carried by the enclosing
  // `focus(Sheet.Cell(…))` in the product derivation, so `Dsv.Error` itself is built
  // through the position-free companion `apply`.
  private def decodeCell[value]
    ( dsv: Dsv, expected: Text, sentinel: value )
    ( parse: Text => Optional[value] )
    ( using format: Dsv.Format, tactic: Tactic[Dsv.Error] )
  :   value =

    dsv.data.head.lay(raise(Dsv.Error(format, Dsv.Error.Reason.Absent)) yet sentinel): cell =>
      parse(cell).or:
        raise(Dsv.Error(format, Dsv.Error.Reason.Unparseable(cell, expected))) yet sentinel

  // The primitive cell decoders capture the tactic they raise through.
  given int: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Int is Decodable in Dsv)^{tactic} ) = dsv =>
    decodeCell(dsv, t"Int", 0): cell => safely(cell.as[Int])

  given long: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Long is Decodable in Dsv)^{tactic} ) = dsv =>
    decodeCell(dsv, t"Long", 0L): cell => safely(cell.as[Long])

  given double: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Double is Decodable in Dsv)^{tactic} ) = dsv =>
    decodeCell(dsv, t"Double", 0.0): cell => safely(cell.as[Double])

  given float: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Float is Decodable in Dsv)^{tactic} ) = dsv =>
    decodeCell(dsv, t"Float", 0.0f): cell => safely(cell.as[Float])

  given boolean: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Boolean is Decodable in Dsv)^{tactic} ) = dsv =>
    decodeCell(dsv, t"Boolean", false): cell =>
      cell.s match
        case "true"  => true
        case "false" => false
        case _       => Unset

  given text: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (Text is Decodable in Dsv)^{tactic} ) = dsv => decodeCell(dsv, t"Text", t""): cell => cell

  given string: (format: Dsv.Format) => (tactic: Tactic[Dsv.Error])
  =>  ( (String is Decodable in Dsv)^{tactic} ) =

    dsv => decodeCell(dsv, t"String", ""): cell => cell.s

  inline given decodableDerivation: [value <: Product: ProductReflection]
  =>  value is Decodable in Dsv =

    DecodableDerivation.derived[value]

  inline given encodableDerivation: [value <: Product: ProductReflection]
  =>  value is Encodable in Dsv =

    EncodableDerivation.derived[value]

  given showable: (format: Dsv.Format) => Dsv is Showable = dsv =>
    val cells =
      dsv.data.remap: cell =>
        val safe = !cell.contains(format.Quote) && !cell.contains(format.Delimiter) &&
          !cell.contains('\n') && !cell.contains('\r')

        if safe then cell else
          Text.build:
            append(format.quote)

            cell.chars.each: char =>
              if char == format.quote then append(char)
              append(char)

            append(format.quote)

    cells.join(format.delimiter.show)

  // `import codecs.derived`: the row decoder, even for a type with a direct instance in
  // scope. Outranks `Dsv1`'s `aggregableParsed`, and applies only where that would.
  given aggregableDerived: [value: Decodable in Dsv]
  =>  ( derived: Codecs.Derived, parsable: value is Dsv.Parsable )
  =>  ( format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  =>  ( ((value in Dsv) is Aggregable by Text)^{tactic} ) =

    aggregableIn[value]

  // `import codecs.strict`: the direct path, or a compile error, as a pair with `Dsv1`'s
  // `…StrictFailure` givens. These take a direct codec wherever one resolves, outranking
  // `Dsv1`'s direct entries only so that they outrank the failures too; the failures, above
  // `Dsv2`'s derived entries, report a type with no direct codec rather than letting those
  // resolve, as `codecs.direct` does.
  given aggregableStrict: [value]
  =>  ( strict: Codecs.Strict, parsable: value is Dsv.Parsable )
  =>  ( format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  =>  ( ((value in Dsv) is Aggregable by Text)^{tactic} ) =

    aggregableParsed[value]

  // `read[List[Play] in Dsv]` parses every row. Direct only — a row decoder has no
  // sheet-level counterpart — so it is neither overridden by `codecs.derived` nor gated by
  // `codecs.strict`; at this level, it outranks `Dsv1`'s `aggregableStrictFailure`.
  given aggregableParsedList: [value] => (parsable: value is Dsv.Parsable)
  =>  ( format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  =>  ( ((List[value] in Dsv) is Aggregable by Text)^{tactic} ) =
    new Aggregable:
      type Self = List[value] in Dsv
      type Operand = Text

      def aggregate(text: Chain[Text]): List[value] in Dsv = accept(Stream(text))

      override def accept(consume stream: (Stream[Text] over Credit)^): List[value] in Dsv =
        val reader =
          Sheet.directReader(stream)

        val buffer: Buffer[value]^ = Buffer()
        while reader.nextRow() do buffer.add(parsable.parse(reader, 0))
        Universal.cast[List[value] in Dsv](Sequence.freeze(buffer).to[List])

  // ---- Direct (AST-free) parsing --------------------------------------------
  //
  // `Dsv.Parsable` reads a value straight off the `DsvReader` token reader:
  // no per-row `Dsv`, no per-field slice of the cell array. `Parsable` is the
  // OPT-IN surface (explicit instances, `derives Dsv.Parsable`, and the
  // `codecs.direct` mode), so `read[T in Dsv]` changes behavior only when a
  // type opts in; `Field` is the operational sibling that always resolves
  // (bridging any `Decodable in Text`), used in field position by the
  // derivation. Neither subtypes the other.
  trait Parsing extends distillate.Parsable:
    type Transport = Dsv
    type Reader = DsvReader

    // Cells this value occupies in positional mode.
    def width: Int = 1

    // Read a value from the current row, starting at cell `offset`.
    def parse(reader: DsvReader^, offset: Int): Self

    def parse(reader: DsvReader^): Self = parse(reader, 0)

  // `import codecs.direct`: a direct parser for every product, derived where it is needed.
  // A type that is not a product fails `ProductReflection`, and so takes the row decoder.
  // Below the companions' own instances, so a type with a `Dsv.Parsable` of its own uses it.
  // The derivation reads each field through `Dsv.Field`, so a product with a field that is
  // not `Decodable in Text` does not take the mode gracefully: it fails to derive.
  trait Parsable2:
    inline given generated: [value <: Product]
    =>  ( mode: Codecs.Direct, reflection: ProductReflection[value] )
    =>  ( value is Dsv.Parsable ) =

      Dsv.Parsable.derived[value]

  object Parsable extends Parsable2:
    inline def derived[value <: Product: ProductReflection]: value is Dsv.Parsable =
      fromField(ParsableDerivation.derived[value])

    // A `Field` as a `Parsable`. Not inline: a read of `Play in Dsv` infers `value` as the
    // refinement `Play { type Form = Dsv }`, and an anonymous class expanded with that type
    // substituted does not override `parse` under capture checking; here `value` stays
    // abstract.
    def fromField[value](field: value is Dsv.Field): value is Dsv.Parsable =
      new Parsable:
        type Self = value
        override def width: Int = field.width
        def parse(reader: DsvReader^, offset: Int): value = field.parse(reader, offset)

  trait Parsable extends Parsing

  object Field:
    // Rim call points for generated code: the derivation's lambda holds the
    // reader as a neutral `AnyRef` carrier (a function type may not take a
    // `^` parameter, and an inline lambda may not mint the capability); these
    // named methods reassert it.
    def parseField[value](field: value is Dsv.Field, carrier: AnyRef, offset: Int): value =
      field.parse(Universal.cast[DsvReader^](carrier), offset)

    def fieldColumn(carrier: AnyRef, name: Text): Optional[Int] =
      Universal.cast[DsvReader](carrier).column(name)

    // Bridge: any `Decodable in Text` reads a single cell. An absent cell (a
    // short positional row, or a header column missing here) aborts through
    // the reader's own tactic; `optional` below intercepts that for
    // `Optional` fields. Captures its decodable.
    given decodable: [value] => (decodable: (value is Decodable in Text)^)
    =>  ( (value is Dsv.Field)^{decodable} ) =
      new Field:
        type Self = value

        def parse(reader: DsvReader^, offset: Int): value =
          reader.cell(offset).lay(reader.absent()): cell => decodable.decoded(cell)

    given optional: [inner <: value, value >: Unset.type: Mandatable to inner]
    =>  ( absence: Decodable.Absence in Dsv, fault: Decodable.Fault in Dsv )
    =>  ( field: -> inner is Dsv.Field )
    =>  value is Dsv.Field =
      new Field:
        type Self = value
        override def width: Int = field.width

        // As the AST decoder's `optionalDecodable`; a cell is fixed-width, so a lenient
        // fault can be tolerated whole through the reader's tactic.
        def parse(reader: DsvReader^, offset: Int): value =
          if reader.cell(offset).absent then
            if absence.strict then reader.absent() else Unset
          else if fault.strict then
            field.parse(reader, offset)
          else
            reader.tactic.tolerate(field.parse(reader, offset)).or(Unset)

  trait Field extends Parsing

  object ParsableDerivation extends ProductDerivable[Dsv.Field]:
    // The generated parse lambda takes the reader as a neutral `AnyRef`
    // carrier (a function type may not take a `^` parameter); the capability
    // is reasserted at the rim inside. Nothing of the reader is retained.
    class DsvProductParser[derivation](width0: Int, lambda: (AnyRef, Int) => derivation)
    extends Field:
      type Self = derivation
      override def width: Int = width0

      def parse(reader: DsvReader^, offset: Int): derivation =
        lambda(Universal.cast[AnyRef](reader), offset)

    inline def conjunction[derivation <: Product: ProductReflection]
    :   (derivation is Dsv.Field)^ =

      val spans: Array[Int]^{} = Spannable.derived[derivation].spans()
      var total: Int = 0
      spans.foreach: span => total += span

      DsvProductParser[derivation](total, (carrier, offset) =>
        var count = offset

        build[derivation]:
          [field] => context =>
            // Header mode locates the field by column name; positional mode
            // reads the field's span starting at the running offset.
            val at = Dsv.Field.fieldColumn(carrier, label).or(count)
            count += spans.readUnchecked(index)
            Dsv.Field.parseField(contextual, carrier, at))

  object DecodableDerivation extends ProductDerivable[Decodable in Dsv]:
    // An impure (`=>`) lambda: a derived decoder legitimately captures the consumer's
    // resolution-scoped tactics, which the fresh (`^`) `conjunction` result honestly admits.
    class DsvProductDecoder[derivation](lambda: Dsv => derivation)
    extends Decodable:
      type Self = derivation
      type Form = Dsv
      def decoded(row: Dsv): derivation = lambda(row)

    // Scans the venture slots and constructs positionally through the threaded `Mirror` — a
    // plain method: the argument buffer must not be allocated inside an inline expansion,
    // where its fresh root capability leaks into the expansion site's capture sets (see
    // `Dsv.flatten`). Returns an unused null when any slot failed: the caller's accruing
    // scope is tainted, so the result is discarded.
    private final class ArrayProduct(values: Array[Any]^{}) extends Product:
      def canEqual(that: Any): Boolean = true
      def productArity: Int = values.length
      def productElement(index: Int): Any = values.readUnchecked(index)

    private def gate[derivation <: Product]
      ( reflection: ProductReflection[derivation],
        slots:      Array[Venture[Any]]^{},
        active:     Boolean )
    :   derivation =

      // `spot` stops at the first unready slot rather than scanning them all, and its index is
      // confined to `slots`, so the read needs no bounds check.
      val failed = active && slots.spot{ slot => !slots(slot).ready }.present
      var slot = 0

      if failed then Universal.cast[derivation](null)
      else
        val arguments = Array.allocate[Any](slots.length)
        slot = 0

        while slot < slots.length do
          arguments(slot) = slots.readUnchecked(slot).vouch
          slot += 1

        reflection.fromProduct(ArrayProduct(Array.freeze(arguments)))

    inline def conjunction[derivation <: Product: ProductReflection]
    :   (derivation is Decodable in Dsv)^ =

      val spans: Array[Int]^{} = Spannable.derived[derivation].spans()

      // `count` must be local to each decode call, not captured per instance: a derived
      // decoder for a type used in more than one field (e.g. two `Person` fields) is deduplicated
      // to a single shared instance, so per-instance mutable state would leak between
      // successive decodes.
      provide[Foci[Sheet.Cell]]:
        // The decode lambda may capture the consumer's `Tactic` (field decoders are
        // tactic-taking givens), with the same lifetime as the instance's given resolution;
        // the fresh (`^`) result honestly admits the capture — no seal.
        DsvProductDecoder[derivation]: (row: Dsv) =>
          val foci = infer[Foci[Sheet.Cell]]

          // Positional mode (`columns` Unset): read the field's span starting at `count`.
          // Header mode: locate the field by column name; an absent column hands the field
          // an empty `Dsv` so `Optional` fields decode to `Unset` rather than misreading by
          // position.
          def fieldRow(label: Text, count: Int): Dsv =
            row.columns.lay(Dsv(row.data.skip(count))): columns =>
              columns(label).lay(Dsv(Array[Text]())): i => Dsv(row.data.skip(i))

          // A SINGLE field traversal serving both modes, branching on `foci.active` per
          // field. One traversal is load-bearing: every wisteria traversal re-summons each
          // field's decoder (`summonInline`), recursively deriving nested types, so
          // traversals multiply EXPONENTIALLY with nesting depth at compile time.
          //
          // Accruing mode: each slot is marked failed if its decode registered any focus,
          // and the record is constructed only when every slot is clean — user constructor
          // code never sees a garbage fallback value. On failure the returned value is never
          // used (the caller's scope is tainted), and siblings keep accruing in the
          // meantime. Fail-fast mode: the first recorded error escapes through the tactic,
          // so no focus bookkeeping and no failure scan are needed.
          val active = foci.active
          var count = 0

          val slots: Array[Venture[Any]]^{} =
            contexts[derivation]()[Venture[Any]]:
              [field] => context =>
                val row2 = fieldRow(label, count)
                count += spans.readUnchecked(index)

                if !active then Venture(contextual.decoded(row2))
                else
                  focus(Sheet.Cell(Prim, label)):
                    val before = foci.length
                    val value: field = contextual.decoded(row2)
                    if foci.length > before then Venture.failed else Venture(value)

          gate[derivation](infer[ProductReflection[derivation]], slots, active)

  object EncodableDerivation extends ProductDerivable[Encodable in Dsv]:
    inline def conjunction[derivation <: Product: ProductReflection]
    :   derivation is Encodable in Dsv =

      value => Dsv.flatten(fields(value) { [field] => field => contextual.encode(field).data })

  // DsvError → Dsv.Error
  object Error:
    given communicable: Reason is Communicable =
      case Reason.MisplacedQuote =>
        m"a quote was found after the start of a cell"

      case Reason.Absent =>
        m"the cell was absent"

      case Reason.Unparseable(value, expected) =>
        m"the value $value could not be parsed as $expected"

    // `MisplacedQuote` is a parse-phase error; `Absent` and `Unparseable` are
    // decode-phase errors (a cell missing from, or unparseable in, a row being
    // decoded into a product). The latter accrue through a `Foci[Sheet.Cell]`, which
    // carries the real cell location, so they construct via the position-free
    // companion `apply` below.
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case MisplacedQuote                          extends Reason(1)
      case Absent                                  extends Reason(2)
      case Unparseable(value: Text, expected: Text) extends Reason(3)

    // Decode-phase constructor: the offending cell's position is carried by the
    // accrued `Sheet.Cell` focus, not by the `Dsv.Error` itself, so `row`/`column`/
    // `offset` are filled with placeholders.
    def apply(format: Dsv.Format, reason: Reason)(using Diagnostics): Dsv.Error =
      Dsv.Error(format, reason, Prim, Prim, 0)

  // `row` and `column` are the 1-based position of the offending cell, and `offset`
  // is the character (UTF-16 code-unit) offset into the input at which the failure
  // was detected. A byte offset is not available here because the parser operates on
  // already-decoded `Text`, the source bytes having been discarded upstream.
  case class Error
    ( format: Dsv.Format, reason: Dsv.Error.Reason, row: Ordinal, column: Ordinal, offset: Int )
    ( using Diagnostics )
  extends fulminate.Error(83, 1, reason.number)
    ( reason match
        case Dsv.Error.Reason.MisplacedQuote =>
          m"could not parse row data at row ${row.n1}, column ${column.n1} because $reason"

        case _ =>
          m"could not decode the cell because $reason" ) derives Discernible

  // DsvFormat → Dsv.Format
  case class Format(header: Boolean, delimiter: Char, quote: Char, escape: Char)
  derives Discernible:
    val Delimiter: Char = delimiter
    val Quote: Char = quote
    val Escape: Char = escape

    def doublingEscapes: Boolean = quote == escape

  // Whether a sheet may be read by several threads at once, as `read[Sheet]` reads one where
  // it may. The text, gathered first if it is not all in memory, is cut where rows seem to
  // begin (`Division.cut`), each part is read by a task of its own, which reads on until a
  // row of its own ends where a later part begins, and the rows of the parts which follow one
  // from another are the sheet: the rows one parser would have read, wherever the cuts fell.
  // A sheet with a row which is in error is read again, whole, for its errors. `Sequential`
  // is the default; `performanceTuning.parallelDsvParsing` divides a sheet among the
  // processors, within the `Monitor` it is imported under.
  object Parallelism:
    given default: Parallelism = Sequential

    // The least number of characters a part may have, unless another is asked for: a sheet
    // shorter than two of them is read whole. Dividing a sheet takes about fifteen
    // microseconds, in which one parser reads 6,000 characters of short cells, or 20,000 of
    // long quoted ones, which are read fastest; and a part must take longer to read than
    // that. So this is the least at which two parts were no slower than one parser for every
    // shape of sheet which was measured, though a sheet of short cells gains from a quarter
    // of it.
    val grain: Int = 32768

    object Sequential extends Parallelism:
      private[caesura] def divides: Boolean = false
      private[caesura] def attempt(text: Text, format: Format): Optional[Sheet] = Unset

    // A sheet of at least `2*grain` characters is read as `parts` parts, or as many of
    // `grain` as it has, if that is fewer.
    def apply
      ( parts: Int = Runtime.getRuntime.nn.availableProcessors,
        grain: Int = Parallelism.grain )
      ( using monitor: Monitor^, probate: Probate.Shared )
    :   Parallelism^{monitor, probate} =

      new Parallelism:
        private[caesura] def divides: Boolean = true

        private[caesura] def attempt(text: Text, format: Format): Optional[Sheet] =
          val count = (text.s.length/grain.max(1)).min(parts)

          if count < 2 then Unset else
            Division.prelude(text, format).let: prelude =>
              val origin = prelude.origin
              val columns = prelude.columns
              val cuts = Division.cuts(text, origin, count, format)

              val read: Optional[Array[Division.Part]^{}] =
                if cuts.isEmpty then Unset else
                  safely:
                    concurrently(cuts.length + 1, cuts.length + 1): index =>
                      Division.part(text, origin, cuts, index, columns, format)

              read.let: read =>
                val parts: Scroll[Division.Part] = Scroll(read.length)
                read.each(parts.append(_))
                Division.join(parts).let: joined => Sheet.assemble(joined.rows, format)

  abstract class Parallelism:
    // Whether any sheet would be read in parts: one which arrives as a stream is gathered,
    // all of it, only if so.
    private[caesura] def divides: Boolean

    // The sheet, read in parts; or `Unset`.
    private[caesura] def attempt(text: Text, format: Format): Optional[Sheet]

  // DsvRedesignation → Dsv.Redesignation
  trait Redesignation:
    def transform(name: Text): Text

// A row: its cells, and what it was read under, if that was a row of headings. `columns` is
// the column each heading names, and `headings` every heading in the order of its column. The
// two differ for a sheet in which a heading is repeated: `headings` has it as often as it was
// written, and `columns` has it once, naming the last column it heads.
case class Dsv
  ( data:     Array[Text]^{},
    columns:  Optional[Map[Text, Int]] = Unset,
    headings: Optional[Array[Text]^{}] = Unset )
extends Dynamic:
  // Capturing evidence: a decoder built from a `Tactic` captures it, which a context bound
  // cannot say.
  def as[cell](using decodable: (cell is Decodable in Dsv)^)
    ( using Tactic[Dsv.Error], Foci[Sheet.Cell] )
  :   cell =

    decodable.decoded(this)

  // The headings in the order of their columns: those the row was read under, or, for a row
  // which was made with `columns` alone, the name of each column which has one, and an empty
  // heading for each which has none.
  def header: Optional[Array[Text]^{}] = headings.or:
    columns.let: map =>
      val names = map.stdlib.map(_.swap)
      val width = names.keys.foldLeft(0) { (width, index) => width.max(index + 1) }
      Array.tabulate(width)(names.getOrElse(_, t""))


  def selectDynamic[value](field: String)(using erased dynamical: (? >: Dsv) is Dynamical)
    ( using value: (value is Decodable in Text)^ )
    ( using Dsv.Redesignation )
  :   Optional[value] =

    apply(summon[Dsv.Redesignation].transform(field.tt))


  def apply[value](using value: (value is Decodable in Text)^)(field: Text): Optional[value] =
    columns.let(_(field)).let { index => data.at(index.z) }.let(value.decoded(_))
