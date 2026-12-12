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

import java.nio.charset.StandardCharsets

import scala.caps
import scala.collection as sc
import scala.collection.immutable.Vector
import scala.collection.mutable as scm
import scala.compiletime.*
import scala.language.dynamics
import scala.language.experimental.pureFunctions

import adversaria.*
import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import panopticon.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import wisteria.*
import zephyrine.*
import Cbor.Error.{Primitive, Reason}
import murmuration.to

trait Cbor2:
  this: Cbor.type =>
  given optionalEncodable: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( encodable: inner is Encodable in Cbor )
  =>  value is Encodable in Cbor =

    new Encodable:
      type Self = value
      type Form = Cbor

      def encoded(value: value): Cbor =
        value.let(Universal.cast[inner](_)).let(encodable.encode(_)).or(ast(Ast(Unset)))

  // The `optionalityOptions` policies, captured at resolution: an absent key (or a wire
  // `undefined`, which is literally `Unset`) and a wire `null` read as `Unset` unless strict,
  // and a value the inner decoder rejects reads as `Unset` only under lenient faults, which
  // decode under `tactic.tolerate`. A strict null is handed to the inner decoder.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( absence: Decodable.Absence in Cbor,
        nullity: Decodable.Nullity in Cbor,
        fault:   Decodable.Fault in Cbor,
        tactic:  Tactic[Cbor.Error] )
  =>  ( decodable: => (inner is Decodable in Cbor)^ )
  =>  ( (value is Decodable in Cbor)^{tactic, decodable} ) =
    // An honest capability: the instance retains the resolution-scoped tactic and
    // the by-name inner codec (every given that includes a tactic is a capability;
    // Jon, 2026-07-12).
    cbor =>
      if cbor.root.unset then
        if absence.strict then abort(Cbor.Error(Reason.Absent)) else Unset
      else if cbor.root.nullary && !nullity.strict then
        Unset
      else if fault.strict then
        decodable.decoded(cbor)
      else
        tactic.tolerate(decodable.decoded(cbor)).or(Unset)

  inline given decodable: [value] => value is Decodable in Cbor = summonFrom:
    case given (`value` is Decodable in Text) =>
      provide[Tactic[Cbor.Error]](_.root.string.tt.as[value])

    case given Reflection[`value`] =>
      DecodableDerivation.derived

    case _ =>
      wisteria.internal.underivable[value is Decodable in Cbor]
        ( "a `Decodable in Text` instance would also serve" )

  // The AST-materializing read path: parse the whole input into a `Cbor`,
  // then decode. Lives at this priority so `object Cbor`'s direct-parsing
  // `aggregableParsed` wins whenever the value has a `Cbor.Parsable`; when
  // it does not, this resolves exactly as before. `source.read[Play in Cbor]`
  // is shorthand for `source.read[Cbor].as[Play]`; the `Form` type-tag is
  // added by an `asInstanceOf` cast — `value in Cbor` is just
  // `value { type Form = Cbor }` so the cast is a no-op at runtime.
  given aggregableIn: [value: Decodable in Cbor] => (tactic: Tactic[Cbor.Error])
  =>  ( ((value in Cbor) is Aggregable by Data)^{tactic} ) =
    Cbor.aggregable.map(element => Universal.cast[value in Cbor](element.as[value]))

  // The write-side mirror of `read[Play in Cbor]`: `play.in[Data over Cbor]` is the value's
  // CBOR bytes, encoded to the tree and serialized.
  given encodableOver: [value] => (encodable: (value is Encodable in Cbor)^)
  =>  ( (value is Encodable in (Data over Cbor))^{encodable} ) =

    value => Universal.cast[Data over Cbor]
      ( Cbor.Ast.encodable.encoded(encodable.encode(value).root) )

  inline given encodable: [value] => value is Encodable in Cbor = summonFrom:
    case given (`value` is Encodable in Text) => value => ast(Ast(value.encode.s))
    case given Reflection[`value`]            => EncodableDerivation.derived

    case _ =>
      wisteria.internal.underivable[value is Encodable in Cbor]
        ( "an `Encodable in Text` instance would also serve" )

  object DecodableDerivation extends Derivable[Decodable in Cbor]:
    // Each outer `focus` runs *after* the inner one (contingency's try/finally order), so a
    // nested record's error must be extended at the ROOT side, landing at `outer.inner` rather
    // than `inner.outer`.
    private def prepend(pointer: Pointer, root: Text): Pointer = pointer match
      case Pointer.Self                 => Pointer(root)
      case Pointer.Child(parent, label) => prepend(parent, root)(label)

    // Scans the venture slots and constructs positionally through the threaded `Mirror` — a
    // plain method: the argument buffer must not be allocated inside an inline expansion,
    // where its fresh root capability leaks into the expansion site's capture sets. Returns
    // an unused null when any slot failed: the caller's accruing scope is tainted, so the
    // result is discarded.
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
    :   derivation is Decodable in Cbor =

        // The `Tactic` and `Foci` are summoned at the derivation site and supplied explicitly
        // to `decodeRecord`, rather than re-summoned via a `provide` inside the decoder body:
        // that minted a distinct root capability that failed to unify with the polymorphic
        // per-field lambda (and a fresh `Foci` would silently discard pointers). A `Decodable`
        // is `Pure`, so the SAM closing over the summoned capabilities adds nothing to its
        // capture set.
      //
      // `@name[Cbor]` / bare `@name` renames: field name -> map key, read back the same way they
      // are written. A per-derivation constant, resolved once here and closed over by the
      // decoder rather than rebuilt on every decode call.
      val renames: Map[Text, Text] = relabelling[derivation, Cbor]

      cbor =>
        decodeRecord[derivation](cbor, renames)
          ( using infer[ProductReflection[derivation]],
                  infer[Foci[Pointer]],
                  infer[Tactic[Cbor.Error]] )

    // The map's entries by text key — a plain method, NOT part of the inline expansion, which is
    // repeated at every summon site of every derived type. Filled in place, and immutable once
    // filled: the per-field lambda is polymorphic and must be pure, so it may only close over
    // pure values — a map still being written would be a capability, and `Map.build` hands
    // back one that is not.
    private def entries(root: Cbor.Ast, count: Int)(using Tactic[Cbor.Error]): Map[String, Ast] =
      Map.build[String, Ast]: entries =>
        var index = 0

        while index < count do
          val key = root.key(index)
          if key.isTextString then entries(key.string) = root.value(index)
          index += 1

    private inline def decodeRecord[derivation <: Product]
      ( cbor: Cbor, renames: Map[Text, Text] )
      ( using reflection: ProductReflection[derivation],
              foci:       Foci[Pointer],
              tactic:     Tactic[Cbor.Error] )
    :   derivation =

      val root = cbor.root
      val count = if root.isMap then root.entries else 0

      val values: Map[String, Ast] = entries(root, count)

      // A SINGLE field traversal serving both modes, branching on `foci.active` per field
      // (each additional wisteria traversal re-summons every field's decoder, multiplying
      // inline expansion exponentially with nesting depth). Accruing mode marks a slot failed
      // if its decode registered any focus, and constructs only when every slot is clean —
      // user constructor code never sees a garbage fallback value.
      val active = foci.active

      val slots: Array[Venture[Any]]^{} =
        contexts[derivation]()[Venture[Any]]: [field] =>
          context =>
            val key: Text = renames(label).or(label)

            def decodeNow(): field =
              values.at(key.s).lay(default.or(context.decoded(new Cbor(Ast(Unset))))): value =>
                context.decoded(new Cbor(value))

            if !active then Venture(decodeNow())
            else
              // `focus`'s `Foci` is passed explicitly: an inline def's using parameter would
              // otherwise resolve at this DEFINITION site (to the inert default), not at the
              // expansion site where the validation scope's instance is in context.
              focus(using foci)(prior.lay(Pointer(key))(prepend(_, key))):
                val before = foci.length
                val value: field = decodeNow()
                if foci.length > before then Venture.failed else Venture(value)

      gate[derivation](reflection, slots, active)

    inline def disjunction[derivation: SumReflection]: derivation is Decodable in Cbor =
      // `@name[Cbor]` / bare `@name` variant renames: map the serialized discriminator back to
      // the variant name before delegating. A per-derivation constant, resolved once here.
      val variantNames: Map[Text, Text] =
        variantRelabelling[derivation, Cbor].remap: (variant, wire) => wire -> variant

      cbor =>
        provide[Tactic[Cbor.Error]]:
          provide[Tactic[Variant.Error]]:
            val discriminable = infer[derivation is Discriminable in Cbor]

            discriminable.discriminate(cbor).lay:
              // Under an accruing scope, a missing discriminator records ONE error and skips
              // the variant decode without killing the whole scope: the returned value is
              // never used (the caller sees the focus delta, or the tracking scope is
              // tainted), so siblings keep accruing. Fail-fast scopes abort as before.
              if infer[Foci[Pointer]].active then
                raise(Cbor.Error(Reason.Absent))
                Universal.cast[derivation](null)
              else
                abort(Cbor.Error(Reason.Absent))

            . apply: wire =>
                val discriminant: Text = variantNames(wire).or(wire)

                delegate(discriminant): [variant <: derivation] =>
                  context => context.decoded(cbor)

  object EncodableDerivation extends Derivable[Encodable in Cbor]:
    inline def conjunction[derivation <: Product: ProductReflection]
    :   derivation is Encodable in Cbor =

      // `@name[Cbor]` / bare `@name` renames: field name -> map key.
      val mapping: Map[Text, Text] = relabelling[derivation, Cbor]

      value =>
        val labels: scm.ArrayBuffer[Any] = scm.ArrayBuffer()
        val values: scm.ArrayBuffer[Any] = scm.ArrayBuffer()

        fields(value): [field] =>
          field =>
            val encoded = contextual.encode(field).root

            if !encoded.unset then
              labels += mapping(label).or(label).s
              values += encoded

        ast(Ast.map(Array.from(labels), Array.from(values)))

    inline def disjunction[derivation: SumReflection]: derivation is Encodable in Cbor =
      // `@name[Cbor]` / bare `@name` variant renames: variant name -> wire discriminator, read
      // back the same way by the decoder. A per-derivation constant, resolved once here.
      val variantNames: Map[Text, Text] = variantRelabelling[derivation, Cbor]

      value =>
        val discriminable = infer[derivation is Discriminable in Cbor]

        variant(value): [variant <: derivation] =>
          value => discriminable.rewrite(variantNames(label).or(label), contextual.encode(value))

// The direct path: the instances that drive a `Cbor.Parsable` or a `Cbor.Printable` whenever
// one exists. They sit above the derived path in `Cbor2`, and below `object Cbor`, where
// `import codecs.derived` overrides them.
trait Cbor1 extends Cbor2:
  this: Cbor.type =>

  // Direct-parsing counterpart of the `aggregable`/`aggregableIn` path:
  // drives a `Cbor.Parsable` instance over the input through a
  // `Cbor.Reader`, so no AST is built for the items the instance reads
  // directly. Trailing bytes are rejected exactly as `Parser.parse`.
  private def parseDirect[value]
    ( parser: CborParser^, parsable: (value is Cbor.Parsable)^ )
    ( using tactic: Tactic[Cbor.Error] )
  :   value =

    val result = parsable.parse(Cbor.Reader(parser, tactic))
    if parser.more then abort(Cbor.Error(Reason.Trailing(parser.position)))
    result

  // Direct parsing: when the value knows how to consume CBOR items itself,
  // the AST is never materialized. Declared here (above `Cbor2`, where the
  // `Decodable`-based `aggregableIn` lives) so it wins whenever a
  // `Cbor.Parsable` exists, and is otherwise inapplicable — existing code
  // resolves exactly as before. It captures
  // the parsable and the tactic it uses.
  given aggregableParsed: [value]
  =>  ( parsable: (value is Cbor.Parsable)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( ((value in Cbor) is Aggregable by Data)^{parsable, tactic} ) =

    new Aggregable:
      type Self = value in Cbor
      type Operand = Data

      def aggregate(bytes: Chain[Data]): value in Cbor =
        // A single in-memory block — the common case — is read in place; the general
        // path pulls the chain's cells as the parser needs them.
        bytes match
          case block #:: rest if rest.nil =>
            Universal.cast[value in Cbor](parseDirect(CborParser(block), parsable))

          case _ =>
            Universal.cast[value in Cbor](parseDirect(CborParser(bytes), parsable))

      // The stream crosses as a neutral reference (see `CborParser.aggregable`).
      override def accept(stream: (Stream[Data] over Credit)^): value in Cbor =
        val moved: AnyRef = Universal.cast[AnyRef](stream)
        Universal.cast[value in Cbor]:
          parseDirect(CborParser(Universal.cast[(Stream[Data] over Credit)^](moved)), parsable)

  // Whole-`Data` direct read: when the entire content is already in hand,
  // parse it in place rather than wrapping it in a one-element stream.
  // Concrete in `Data`, so it beats the composed pipeline by specificity.
  // Captures what it parses with, like `aggregableParsed` above.
  given readableParsed: [value]
  =>  ( parsable: (value is Cbor.Parsable)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( (Data is Readable to (value in Cbor))^{parsable, tactic} ) =

    data => Universal.cast[value in Cbor](parseDirect(CborParser(data), parsable))

  // `in[Data over Cbor]`, printed directly wherever a `Printable` exists: above `Cbor2`'s
  // `encodableOver`, which builds the tree and serializes it.
  given encodableOverPrinted: [value] => (printable: (value is Cbor.Printable)^)
  =>  ( (value is Encodable in (Data over Cbor))^{printable} ) =

    value => Universal.cast[Data over Cbor](Printable.print(value))

  // The failing halves of the `codecs.strict` pairs in `object Cbor`: above `Cbor2`'s derived
  // entries, which they shadow for every type under the mode, and below the pairs, which take
  // every type with a direct codec first. Inline, so the error is raised after selection, at
  // the use site, naming the type.
  inline given aggregableStrictFailure: [value]
  =>  ( strict: Codecs.Strict )
  =>  ( (value in Cbor) is Aggregable by Data ) =

    Codecs.strictFailure[value]("breviloquence")

  inline given encodableOverStrictFailure: [value]
  =>  ( strict: Codecs.Strict )
  =>  ( value is Encodable in (Data over Cbor) ) =

    Codecs.strictFailure[value]("breviloquence")

object Cbor extends Cbor1, Dynamic:
  // CBOR major-type representation in storage. Arrays are stored as an
  // odd-length `Array[Any]^{}` (sentinel-padded if the logical count is even),
  // and maps as an even-length `Array[Any]^{}` with alternating key/value
  // entries; the two share the same JVM type and are told apart by parity.
  type CborInteger   = Long
  type CborFloat     = Double
  type CborText      = String
  type CborBytes     = Array[Byte]^{}
  type CborArray     = Array[Any]^{}
  type CborMap       = Array[Any]^{}
  type CborBoolean   = Boolean
  // Distinct sentinel for a CBOR `null`, kept disjoint from the null-backed `Unset`
  // (CBOR `undefined`/absent): both would otherwise be the JVM `null` and collide.
  case object CborNull
  type CborNull      = CborNull.type
  type CborUndefined = vacuous.Unset

  type CborTypes =
    CborInteger | CborFloat | CborText | CborBytes | CborArray | CborMap | CborBoolean | CborNull |
      CborUndefined | Tag

  opaque type Ast = CborTypes

  object Ast:
    // In the companion (implicit scope), so aggregating a CBOR stream needs no import.
    given aggregable: (tactic: Tactic[Cbor.Error])
    =>  ( (Ast is Aggregable by Data)^{tactic} ) =
      CborParser.aggregable

    val Sentinel: AnyRef = new Object

    // Reinterpret a pre-boxed reference as `Ast` without unbox/rebox. Safe
    // because `Ast` is an opaque union whose erasure is `Object`. Useful for
    // callers that already hold a cached `java.lang.Long`, `String`, etc. and
    // want to avoid an auto-boxing round-trip through `apply`.
    private[breviloquence] inline def fromRef(value: AnyRef): Ast =
      Universal.cast[Ast](value)

    // Via `AnyRef`: the parameter's frozen-array union members freshen to an `any.rd` that
    // cannot flow back into the opaque union's own capture-free members.
    def apply(value: CborTypes): Ast = Universal.cast[Ast](Universal.cast[AnyRef](value))

    def map(keys: Array[Any]^{}, values: Array[Any]^{}): Ast =
      val count = keys.length
      val array = Array.allocate[Any](count*2)
      var index = 0

      while index < count do
        array(index*2) = keys.readUnchecked(index)
        array(index*2 + 1) = values.readUnchecked(index)
        index += 1

      Array.freeze(array)

    def array(elements: Array[Any]^{}): Ast =
      val count = elements.length

      if (count&1) == 1 then elements else
        val padded = Array.allocate[Any](count + 1)
        padded.place(elements, 0, 0, count)
        padded(count) = Sentinel
        Array.freeze(padded)

    def length(cbor: Ast): Int =
      val array = Universal.cast[scala.Array[AnyRef]](cbor)
      val count = array.length
      if count > 0 && Universal.eq(Universal.cast[AnyRef](array(count - 1)), Sentinel) then count - 1
      else count

    def size(cbor: Ast): Int = Universal.cast[Array[Any]^{}](cbor).length/2

    // Encodes a CBOR node to its binary form (RFC 8949 major types), through `write` below:
    // integers take the shortest of the 1/2/4/8-byte head encodings, floats are always emitted
    // as 64-bit, and arrays and maps are length-prefixed. `.encode` is the route to the whole
    // value's bytes; `Cbor.emit` produces the same bytes a block at a time.
    given encodable: Ast is Encodable in Data = cbor =>
      Producer.collect[Data](): producer => write(producer, cbor)

    // The whole tree, depth first.
    private[breviloquence] def write(out: (Producer.Bytes)^, cbor: Cbor.Ast): Unit =
      opening(out, cbor)

      if cbor.isTag then write(out, Universal.cast[Cbor.Ast](Universal.cast[Cbor.Tag](cbor).value))
      else if cbor.isArray then
        val count = cbor.elements
        var index = 0

        while index < count do
          write(out, cbor.element(index))
          index += 1

      else if cbor.isMap then
        val count = cbor.entries
        var index = 0

        while index < count do
          write(out, cbor.key(index))
          write(out, cbor.value(index))
          index += 1

    // A node's own bytes: the whole of a leaf, but only the head of an array, a map or a tag,
    // whose contents follow it. Returns the number of bytes written.
    private[breviloquence] def opening(out: (Producer.Bytes)^, cbor: Cbor.Ast): Int =
      if cbor.isInteger then long(out, Universal.cast[Long](cbor))
      else if cbor.isFloat then double(out, Universal.cast[Double](cbor))
      else if cbor.isTextString then text(out, Universal.cast[String](cbor))

      // `CborBytes` *is* the frozen array, so the erased storage needs no launder.
      else if cbor.isByteString then bytes(out, Universal.cast[Array[Byte]^{}](cbor))

      else if cbor.isBoolean then
        out.push(if Universal.cast[Boolean](cbor) then 0xF5.toByte else 0xF4.toByte)
        1

      else if cbor.nullary then
        out.push(0xF6.toByte)
        1

      else if cbor.unset then
        out.push(0xF7.toByte)
        1

      else if cbor.isTag then
        head(out, 6, Universal.cast[Cbor.Tag](cbor).tag)

      else if cbor.isArray then
        head(out, 4, cbor.elements.toLong)

      else if cbor.isMap then
        head(out, 5, cbor.entries.toLong)

      else
        0

    // The leaves, as generated printers write them too. Each returns the number of bytes
    // written.
    private[breviloquence] def long(out: (Producer.Bytes)^, value: Long): Int =
      if value >= 0 then head(out, 0, value) else head(out, 1, -1L - value)

    private[breviloquence] def double(out: (Producer.Bytes)^, value: Double): Int =
      out.push((0xE0 | 27).toByte)
      fixed(out, java.lang.Double.doubleToLongBits(value), 8)
      9

    private[breviloquence] def text(out: (Producer.Bytes)^, value: String): Int =
      bytes(out, Array.unsafeFrozen(value.getBytes(StandardCharsets.UTF_8).nn), 3)

    private[breviloquence] def bytes(out: (Producer.Bytes)^, value: Data, major: Int = 2): Int =
      val size = head(out, major, value.length.toLong)
      out.put(value)
      size + value.length

    // A major type's head: its type and the shortest encoding of its argument. Returns the
    // number of bytes written.
    private[breviloquence] def head(out: (Producer.Bytes)^, major: Int, value: Long): Int =
      val majorBits = major << 5

      if value < 0 then
        out.push((majorBits | 27).toByte)
        fixed(out, value, 8)
        9
      else if value < 24 then
        out.push((majorBits | value.toInt).toByte)
        1
      else if value < (1 << 8) then
        out.push((majorBits | 24).toByte)
        out.push(value.toByte)
        2
      else if value < (1 << 16) then
        out.push((majorBits | 25).toByte)
        fixed(out, value, 2)
        3
      else if value < (1L << 32) then
        out.push((majorBits | 26).toByte)
        fixed(out, value, 4)
        5
      else
        out.push((majorBits | 27).toByte)
        fixed(out, value, 8)
        9

    // The low `width` bytes of `value`, big-endian.
    private def fixed(out: (Producer.Bytes)^, value: Long, width: Int): Unit =
      var shift = (width - 1)*8

      repeat(width):
        out.push(((value >>> shift) & 0xFF).toByte)
        shift -= 8

    // The nodes that follow a node's head, in order: a tag's value, an array's elements, or a
    // map's keys and values, alternately; nothing for a leaf.
    private[breviloquence] def contents(cbor: Cbor.Ast): List[Cbor.Ast] =
      if cbor.isTag then
        List(Universal.cast[Cbor.Ast](Universal.cast[Cbor.Tag](cbor).value))

      else if cbor.isArray then
        List.range(0, cbor.elements).map(cbor.element(_))

      else if cbor.isMap then
        def entry(index: Int): List[Cbor.Ast] = List(cbor.key(index), cbor.value(index))
        List.range(0, cbor.entries).bind(entry)

      else
        List()

    // Renders a CBOR node in the RFC 8949 §8 diagnostic notation. The whole rendering lives in this
    // instance so `.show` is the single route to diagnostic text.
    given showable: Ast is Showable = cbor =>
      val builder = TextBuilder()

      def append(builder: TextBuilder, cbor: Cbor.Ast): Unit =
        if cbor.isInteger then builder.append(Universal.cast[Long](cbor))
        else if cbor.isFloat then
          val double = Universal.cast[Double](cbor)

          if double.nan then builder.append(t"NaN")
          else if double.coincides(Double.PositiveInfinity) then builder.append(t"Infinity")
          else if double.coincides(Double.NegativeInfinity) then builder.append(t"-Infinity")
          else builder.append(Text(double))

        else if cbor.isTextString then
          builder.append('"')
          val text = Universal.cast[String](cbor)
          var index = 0

          // The escaped form is bound before it is appended: written as the block argument of
          // `append`, the increment was the block's value, and `()` was appended instead.
          while index < text.length do
            val escaped: String = text.charAt(index) match
              case '"'                 => "\\\""
              case '\\'                => "\\\\"
              case '\n'                => "\\n"
              case '\r'                => "\\r"
              case '\t'                => "\\t"
              case char if char < 0x20 => f"\\u${char.toInt}%04x"
              case char                => char.tt.s

            builder.append(escaped.tt)
            index += 1

          builder.append('"')

        else if cbor.isByteString then
          val bytes = Universal.cast[scala.Array[Byte]](cbor)
          builder.append(t"h'")
          var index = 0

          while index < bytes.length do
            builder.append(f"${bytes(index) & 0xFF}%02x".tt)
            index += 1

          builder.append('\'')

        else if cbor.isBoolean then
          builder.append((Universal.cast[Boolean](cbor)).tt)
        else if cbor.nullary then
          builder.append(t"null")
        else if cbor.unset then
          builder.append(t"undefined")

        else if cbor.isTag then
          val tag = Universal.cast[Cbor.Tag](cbor)
          builder.append(tag.tag)
          builder.append('(')
          append(builder, Universal.cast[Cbor.Ast](tag.value))
          builder.append(')')

        else if cbor.isArray then
          val count = cbor.elements
          builder.append('[')
          var index = 0

          while index < count do
            if index > 0 then builder.append(t", ")
            append(builder, cbor.element(index))
            index += 1

          builder.append(']')

        else if cbor.isMap then
          val count = cbor.entries
          builder.append('{')
          var index = 0

          while index < count do
            if index > 0 then builder.append(t", ")
            append(builder, cbor.key(index))
            builder.append(t": ")
            append(builder, cbor.value(index))
            index += 1

          builder.append('}')

      append(builder, cbor)
      builder()

    // Accessors over the opaque AST representation, in the companion so that they are in
    // implicit scope wherever a `Cbor.Ast` is used, including through `soundness`, without
    // being top-level names whose generic spellings (`long`, `string`, `array`, `index`) would
    // clash in the umbrella.
    extension (cbor: Cbor.Ast)
      inline def unset: Boolean = Universal.equal(cbor, vacuous.Unset)
      inline def isInteger: Boolean = cbor.isInstanceOf[Long]
      inline def isFloat: Boolean = cbor.isInstanceOf[Double]
      inline def isTextString: Boolean = cbor.isInstanceOf[String]
      inline def isBoolean: Boolean = cbor.isInstanceOf[Boolean]
      inline def nullary: Boolean = Universal.eq(Universal.cast[AnyRef](cbor), Cbor.CborNull)
      inline def isTag: Boolean = cbor.isInstanceOf[Cbor.Tag]

      // Byte strings have runtime class `[B`; arrays/maps have `[Ljava/lang/Object;`.
      inline def isByteString: Boolean = cbor.isInstanceOf[scala.Array[Byte]]

      // Maps and arrays share the `Array[AnyRef]` runtime layout. Maps have an
      // even-length backing array; arrays are odd-length (with sentinel padding
      // when the logical element count is even).
      inline def isMap: Boolean =
        cbor.isInstanceOf[scala.Array[AnyRef]] &&
          (Universal.cast[scala.Array[?]](cbor).length & 1) == 0

      inline def isArray: Boolean =
        cbor.isInstanceOf[scala.Array[AnyRef]] &&
          (Universal.cast[scala.Array[?]](cbor).length & 1) == 1

      def primitive: Primitive =
        if isInteger then Primitive.Integer
        else if isFloat then Primitive.Float
        else if isTextString then Primitive.TextString
        else if isByteString then Primitive.ByteString
        else if isBoolean then Primitive.Boolean
        else if isMap then Primitive.Map
        else if isArray then Primitive.Array
        else if isTag then Primitive.Tag
        else if unset then Primitive.Undefined
        else Primitive.Null

      // `raise`, not `abort` (jacinta's leaf pattern): under an accruing scope every mistyped or
      // absent leaf registers its own error and continues with its caller's inconsequential `yet`
      // fallback — the derived record decoder detects the failure by foci delta and never lets the
      // fallback reach construction. Under a fail-fast tactic, the `raise` escapes identically.
      private def expected(expected: Primitive): Unit raises Cbor.Error =
        if unset then raise(Cbor.Error(Reason.Absent))
        else raise(Cbor.Error(Reason.NotType(primitive, expected)))

      inline def elements: Int = Cbor.Ast.length(cbor)
      inline def entries: Int = Cbor.Ast.size(cbor)

      def element(index: Int): Cbor.Ast = Universal.cast[Array[Cbor.Ast]^{}](cbor).readUnchecked(index)

      inline def key(index: Int): Cbor.Ast =
        Universal.cast[Array[Cbor.Ast]^{}](cbor).readUnchecked(index*2)

      inline def value(index: Int): Cbor.Ast =
        Universal.cast[Array[Cbor.Ast]^{}](cbor).readUnchecked(index*2 + 1)

      def index(key: String): Int =
        val array = Universal.cast[Array[Any]^{}](cbor)
        val count = array.length
        var index = 0

        while index < count do
          if array.readUnchecked(index) == key then return index/2
          index += 2

        -1

      def long: Long raises Cbor.Error =
        if isInteger then Universal.cast[Long](cbor)
        else if isFloat then Universal.cast[Double](cbor).toLong
        else expected(Primitive.Integer) yet 0L

      def double: Double raises Cbor.Error =
        if isFloat then Universal.cast[Double](cbor)
        else if isInteger then Universal.cast[Long](cbor).toDouble
        else expected(Primitive.Float) yet 0.0

      def string: String raises Cbor.Error =
        if isTextString then Universal.cast[String](cbor) else expected(Primitive.TextString) yet ""

      def byteString: Array[Byte]^{} raises Cbor.Error =
        if isByteString then Universal.cast[Array[Byte]^{}](cbor)
        else expected(Primitive.ByteString) yet Array.empty[Byte]

      def boolean: Boolean raises Cbor.Error =
        if isBoolean then Universal.cast[Boolean](cbor) else expected(Primitive.Boolean) yet false

      def tag: Cbor.Tag raises Cbor.Error =
        if isTag then Universal.cast[Cbor.Tag](cbor)
        else expected(Primitive.Tag) yet Cbor.Tag(0L, vacuous.Unset)

      def array: Array[Cbor.Ast]^{} raises Cbor.Error =
        if isArray then
          val full = Universal.cast[Array[Cbor.Ast]^{}](cbor)
          val count = elements

          if count == full.length then full else Array.tabulate(count)(full.readUnchecked(_))
        else
          expected(Primitive.Array)
          Array.empty[Cbor.Ast]

  // A tag and the value it tags, which is compared as a value is: its byte strings and its
  // arrays by what they hold, and not as the JVM arrays they are.
  final class Tag(val tag: Long, val value: Any):
    override def hashCode: Int = Cbor.discernible.hash(new Cbor(Cbor.Ast(this))).toInt

    override def equals(that: Any): Boolean = that match
      case that: Tag => same(Cbor.Ast(this), Cbor.Ast(that))
      case _         => false

  // What a value is, whatever it is stored as: the form by which two values are compared and
  // hashed. An array and a map are stored alike, and are different here; a number which is
  // not an integer is its bits, so that a value is always itself; and a map's entries are in
  // the order they were written, as two maps with the same entries in another order are
  // different documents.
  private[breviloquence] enum Form derives Discernible:
    case Whole(value: Long)
    case Real(value: Double)
    case Words(value: String)
    case Bytes(value: Data)
    case Flag(value: Boolean)
    case Null
    case Undefined
    case Tagged(tag: Long, value: Form)
    case Items(values: List[Form])
    case Entries(values: List[Form])

  private[breviloquence] def form(ast: Ast): Form =
    import Ast.*

    if ast.isInteger then Form.Whole(Universal.cast[Long](ast))
    else if ast.isFloat then Form.Real(Universal.cast[Double](ast))
    else if ast.isTextString then Form.Words(Universal.cast[String](ast))
    else if ast.isBoolean then Form.Flag(Universal.cast[Boolean](ast))
    else if ast.isByteString then Form.Bytes(Universal.cast[Data](ast))
    else if ast.nullary then Form.Null
    else if ast.isTag then
      val tag = Universal.cast[Tag](ast)
      Form.Tagged(tag.tag, form(Universal.cast[Ast](tag.value)))
    else if ast.isArray then
      Form.Items(List.tabulate(ast.elements) { index => form(ast.element(index)) })
    else if ast.isMap then
      Form.Entries:
        List.tabulate(ast.entries*2): index =>
          form(if (index & 1) == 0 then ast.key(index/2) else ast.value(index/2))
    else Form.Undefined

  given discernible: Cbor is Discernible = Discernible.by[Cbor](cbor => form(cbor.root))

  // Whether two values are the same, without making the form of either.
  private[breviloquence] def same(left: Ast, right: Ast): Boolean =
    import Ast.*

    if left.isInteger && right.isInteger then Universal.cast[Long](left) == Universal.cast[Long](right)
    else if left.isFloat && right.isFloat
    then Universal.cast[Double](left).identical(Universal.cast[Double](right))
    else if left.isTextString && right.isTextString
    then Universal.cast[String](left) == Universal.cast[String](right)
    else if left.isBoolean && right.isBoolean
    then Universal.cast[Boolean](left) == Universal.cast[Boolean](right)
    else if left.isByteString && right.isByteString
    then
      java.util.Arrays.equals
        ( Universal.cast[scala.Array[Byte]](left), Universal.cast[scala.Array[Byte]](right) )
    else if left.nullary && right.nullary then
      true
    else if left.unset && right.unset then
      true
    else if left.isTag && right.isTag
    then
      val leftTag = Universal.cast[Cbor.Tag](left)
      val rightTag = Universal.cast[Cbor.Tag](right)

      leftTag.tag == rightTag.tag &&
        same(Universal.cast[Cbor.Ast](leftTag.value), Universal.cast[Cbor.Ast](rightTag.value))

    else if left.isArray && right.isArray then
      val leftElements = left.elements
      val rightElements = right.elements

      if leftElements != rightElements then false else
        var index = 0
        var equal = true

        while index < leftElements && equal do
          if !same(left.element(index), right.element(index)) then equal = false
          index += 1

        equal

    else if left.isMap && right.isMap then
      val ln = left.entries
      val rn = right.entries

      if ln != rn then false else
        // Maps with arbitrary keys: compare position-by-position. This is
        // strict — re-ordered maps compare as unequal. Canonical CBOR uses a
        // deterministic key order, so well-formed inputs round-trip cleanly.
        var index = 0
        var equal = true

        while index < ln && equal do
          if
            !same(left.key(index), right.key(index)) ||
              !same(left.value(index), right.value(index))
          then equal = false

          index += 1

        equal

    else
      false

  // A value's bytes a block at a time, as each is pulled: a depth-first walk over an explicit
  // stack of the nodes still to write, so serialization pauses between blocks without a fiber.
  // A block ends at the first node boundary past the `Buffering` capacity, so one long string
  // may overrun it. The bytes are those `.encode` writes.
  def emit(cbor: Cbor)(using buffering: Buffering): Iterator[Data]^ =
    val block = buffering.capacity(summon[Data is Addressable].substrate)

    new Iterator[Data]:
      private var pending: List[Ast] = List(cbor.root)
      private var block0: Data = Array.empty[Byte]

      update def advance(): Boolean = !pending.nil && { block0 = emitBlock(); true }
      def current: Data = block0

      private update def emitBlock(): Data =
        Producer.collect[Data](block): out =>
          var size = 0

          while size < block && !pending.nil do pending match
            case node :: rest =>
              size += Ast.opening(out, node)
              pending = Ast.contents(node) + rest

            case _ =>
              ()

  // The push form: serializes on the caller's thread, handing each block to `deliver` as it
  // fills — the shape for writing to a file, a socket or an `OutputStream`.
  def emit(cbor: Cbor, deliver: Data => Unit)(using Buffering): Unit =
    Producer.sink[Data](deliver): producer => Ast.write(producer, cbor.root)

  given streamable: Buffering => Cbor is Streamable by Data over Credit =
    cbor => zephyrine.Stream(emit(cbor))

  def ast(value: Ast): Cbor = new Cbor(value)

  // `import codecs.derived`: the derived codecs, even for a type with a direct instance in
  // scope. Each outranks its direct counterpart in `Cbor1`, and applies only where that would.
  given aggregableDerived: [value: Decodable in Cbor]
  =>  ( derived: Codecs.Derived, parsable: (value is Cbor.Parsable)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( ((value in Cbor) is Aggregable by Data)^{tactic} ) =

    aggregableIn[value]

  given readableDerived: [value: Decodable in Cbor]
  =>  ( derived: Codecs.Derived, parsable: (value is Cbor.Parsable)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( (Data is Readable to (value in Cbor))^{tactic} ) =

    (data: Data) => Universal.cast[value in Cbor](Chain(data).read[Cbor].as[value])

  given encodableOverDerived: [value]
  =>  ( derived: Codecs.Derived, printable: (value is Cbor.Printable)^ )
  =>  ( encodable: (value is Encodable in Cbor)^ )
  =>  ( (value is Encodable in (Data over Cbor))^{encodable} ) =

    encodableOver[value]

  // `import codecs.strict`: the direct path, or a compile error, as a pair with `Cbor1`'s
  // `…StrictFailure` givens. These take a direct codec wherever one resolves, outranking
  // `Cbor1`'s direct entries only so that they outrank the failures too; the failures, above
  // `Cbor2`'s derived entries, report a type with no direct codec rather than letting those
  // resolve, as `codecs.direct` does.
  given aggregableStrict: [value]
  =>  ( strict: Codecs.Strict, parsable: (value is Cbor.Parsable)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( ((value in Cbor) is Aggregable by Data)^{parsable, tactic} ) =

    aggregableParsed[value]

  given encodableOverStrict: [value]
  =>  ( strict: Codecs.Strict, printable: (value is Cbor.Printable)^ )
  =>  ( (value is Encodable in (Data over Cbor))^{printable} ) =

    encodableOverPrinted[value]

  def unseal(cbor: Cbor): Ast = cbor.root

  // Panopticon optics: navigate and immutably update a CBOR document. `lens` is the
  // map-key (object-field) lens; `ordinalOptical` indexes an array; `eachOptical`
  // and `filterOptical` traverse every (or matching) array element. All reuse the
  // existing `selectDynamic`/`modify`/`element`/`Ast.array` primitives and rebuild
  // immutably. Mirrors jacinta's `Json` optics.
  given lens: [name <: Label: ValueOf] => (erased dynamical: (? >: Cbor) is Dynamical)
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( (name is Lens from Cbor onto Cbor)^{tactic} ) =
    // Both lambdas only read through the same resolution-scoped tactic; no aliased writer.
    Lens[name, Cbor, Cbor]
      ( (cbor: Cbor) => cbor.selectDynamic(valueOf[name]),
        (cbor: Cbor, value: Cbor) => cbor.modify(valueOf[name], value) )

  given ordinalOptical: [element] => Ordinal is Optical from Cbor onto Cbor = ordinal =>
    Optic: (origin, lambda) =>
      if origin.root.isArray then
        val n = origin.root.elements

        if n <= ordinal.n0 then origin else Cbor.ast:
          val updated = Array.allocate[Any](n)
          var i = 0

          while i < n do
            updated(i) =
              if i == ordinal.n0 then lambda(Cbor.ast(origin.root.element(i))).root
              else origin.root.element(i)

            i += 1

          Cbor.Ast.array(Array.freeze(updated))
      else
        origin

  given eachOptical: Each.type is Optical from Cbor onto Cbor = _ =>
    Optic: (origin, lambda) =>
      if origin.root.isArray then
        val n = origin.root.elements

        Cbor.ast:
          val updated = Array.allocate[Any](n)
          var i = 0

          while i < n do
            updated(i) = lambda(Cbor.ast(origin.root.element(i))).root
            i += 1

          Cbor.Ast.array(Array.freeze(updated))
      else
        origin

  given filterOptical: Filter[Cbor] is Optical from Cbor onto Cbor = filter =>
    val predicate: Cbor -> Boolean = filter.predicate

    Optic: (origin, lambda) =>
      if origin.root.isArray then
        val n = origin.root.elements

        Cbor.ast:
          val updated = Array.allocate[Any](n)
          var i = 0

          while i < n do
            val element = Cbor.ast(origin.root.element(i))
            updated(i) = (if predicate(element) then lambda(element) else element).root
            i += 1

          Cbor.Ast.array(Array.freeze(updated))
      else
        origin

  given boolean: (tactic: Tactic[Cbor.Error])
  =>  ( (Boolean is Decodable in Cbor)^{tactic} ) = _.root.boolean
  given double: (tactic: Tactic[Cbor.Error])
  =>  ( (Double is Decodable in Cbor)^{tactic} ) = _.root.double
  given float: (tactic: Tactic[Cbor.Error])
  =>  ( (Float is Decodable in Cbor)^{tactic} ) = _.root.double.toFloat
  given long: (tactic: Tactic[Cbor.Error])
  =>  ( (Long is Decodable in Cbor)^{tactic} ) = _.root.long
  given int: (tactic: Tactic[Cbor.Error])
  =>  ( (Int is Decodable in Cbor)^{tactic} ) = _.root.long.toInt
  given text: (tactic: Tactic[Cbor.Error])
  =>  ( (Text is Decodable in Cbor)^{tactic} ) = _.root.string.tt
  given string: (tactic: Tactic[Cbor.Error])
  =>  ( (String is Decodable in Cbor)^{tactic} ) = _.root.string
  given byteString: (tactic: Tactic[Cbor.Error])
  =>  ( ((Array[Byte]^{}) is Decodable in Cbor)^{tactic} ) = _.root.byteString
  given cbor: Cbor is Decodable in Cbor = identity(_)

  given aggregable: (tactic: Tactic[Cbor.Error])
  =>  ( (Cbor is Aggregable by Data)^{tactic} ) =
    Ast.aggregable.map(Cbor.ast)

  // HTTP content-type integration: `Abstractable across HttpStreams` makes a
  // `Cbor` value usable as an HTTP request/response body (telekinesis derives
  // `Postable`/`Servable` from it). Decoding a response body back into `Cbor`
  // is already covered by `aggregable` (`Aggregable by Data`).
  given abstractable: Cbor is Abstractable across HttpStreams to HttpStreams.Content =
    new Abstractable:
      type Self = Cbor
      type Domain = HttpStreams
      type Result = HttpStreams.Content

      def genericize(value: Cbor): HttpStreams.Content =
        (t"application/cbor", HttpStreams.Body(Ast.encodable.encoded(Cbor.unseal(value))))

  object Parsable extends Parsable2:
    // The base of generated parsers: generated code is capture-erased, so
    // the body receives the reader as a neutral carrier, and the capability
    // is asserted here at the rim — the audited point — like the reader's
    // own accessors. (A generated override of `parse` itself would narrow
    // the trait's `Reader^` parameter to a pure type, which capture
    // checking rejects at the instantiation site.)
    abstract class Direct[value] extends Cbor.Parsable:
      type Self = value

      protected def parseCarrier(reader: AnyRef): value

      def parse(reader: Cbor.Reader^): value = parseCarrier(Universal.cast[AnyRef](reader))

    def apply[value](parser: (reader: Cbor.Reader^) => value)
    :   ((value is Cbor.Parsable)^{parser}) =

      new Cbor.Parsable:
        type Self = value
        def parse(reader: Cbor.Reader^): value = parser(reader)

    // The universal bridge from the AST world: parse one whole item into a
    // `Cbor` and decode it. Field types with only a `Decodable in Cbor`
    // keep working through this, and it is the user's one-line escape hatch
    // when a custom decoder must beat a generated direct parser.
    def fromDecodable[value](decodable: (value is Decodable in Cbor)^)
    :   ((value is Cbor.Parsable)^{decodable}) =

      new Cbor.Parsable:
        type Self = value
        def parse(reader: Cbor.Reader^): value = decodable.decoded(reader.value())

        override def absent()(using Tactic[Cbor.Error]): value =
          decodable.decoded(Cbor.ast(Ast(Unset)))

    // A required field whose key was absent from the map. Public because
    // generated parsers are spliced into user modules.
    def missing[value]()(using Tactic[Cbor.Error]): value = abort(Cbor.Error(Reason.Absent))

    // The call points for a nominal `Parsable` in a field position of a
    // *generated* parser (a recursive record's own instance, or a
    // hand-written one). Both travel as neutral carriers — generated code
    // is capture-erased — and the capability is reasserted here, at the
    // audited point, exactly as the reader's own rim accessors do.
    def parseField[value](parsable: AnyRef, reader: AnyRef): value =
      Universal.cast[value is Cbor.Parsable](parsable).parse(Universal.cast[Cbor.Reader^](reader))

    def absentField[value](parsable: AnyRef)(using Tactic[Cbor.Error]): value =
      Universal.cast[value is Cbor.Parsable](parsable).absent()

    // The parser a type generated once, into its companion, with `derives Cbor.Direct`.
    given declared: [value] => (direct: Cbor.Direct[value]) => value is Cbor.Parsable =
      direct.parsable

  object Printable extends Printable2:
    // The base of generated printers, as `Parsable.Direct` is of generated parsers: generated
    // code is capture-erased, so the body receives the byte producer as a neutral carrier.
    abstract class Direct[value] extends Cbor.Printable:
      type Self = value

      protected def writeCarrier(value: value, out: AnyRef): Unit

      def write(value: value, out: Producer.Bytes^): Unit =
        writeCarrier(value, Universal.cast[AnyRef](out))

    // The bridge from the AST world: the value's tree, encoded and written in place.
    def fromEncodable[value](encodable: (value is Encodable in Cbor)^)
    :   ((value is Cbor.Printable)^{encodable}) =

      new Cbor.Printable:
        type Self = value

        def write(value: value, out: Producer.Bytes^): Unit =
          Ast.write(out, unseal(encodable.encode(value)))

    // The printer a type generated once, into its companion, with `derives Cbor.Direct`.
    given declared: [value] => (direct: Cbor.Direct[value]) => value is Cbor.Printable =
      direct.printable

    // A value's CBOR bytes through its `Printable`, whole.
    def print[value](value: value)(using printable: (value is Cbor.Printable)^): Data =
      Producer.collect[Data](): out => printable.write(value, out)

    // The same bytes in blocks of the `Buffering` capacity, each handed to `deliver` as it
    // fills, so no array of the whole value is built.
    def emit[value](value: value, deliver: Data => Unit)
      ( using printable: (value is Cbor.Printable)^, buffering: Buffering )
    :   Unit =

      Producer.sink[Data](deliver): out => printable.write(value, out)

    // The writers generated printers call: the producer travels as a neutral carrier, and is
    // reasserted here, at the audited point. Public because generated printers are spliced
    // into user modules.
    private inline def of(out: AnyRef): Producer.Bytes^ = Universal.cast[Producer.Bytes^](out)

    def writeHead(out: AnyRef, major: Int, count: Int): Unit =
      Ast.head(of(out), major, count.toLong)

    def writeLong(out: AnyRef, value: Long): Unit = Ast.long(of(out), value)
    def writeDouble(out: AnyRef, value: Double): Unit = Ast.double(of(out), value)
    def writeText(out: AnyRef, value: String): Unit = Ast.text(of(out), value)
    def writeBytes(out: AnyRef, value: Data): Unit = Ast.bytes(of(out), value)
    def writeAst(out: AnyRef, value: Ast): Unit = Ast.write(of(out), value)

    def writeBoolean(out: AnyRef, value: Boolean): Unit =
      of(out).push(if value then 0xF5.toByte else 0xF4.toByte)

    // Whether a field's encoded tree is written at all: the derived encoding leaves out a
    // field whose encoding is `Unset`.
    def present(value: Ast): Boolean =
      import Ast.unset
      !value.unset

    // The call point for a nominal `Printable` in a field position of a generated printer (a
    // recursive record's own instance, or a hand-written one).
    def writeField[value](printable: AnyRef, value: value, out: AnyRef): Unit =
      Universal.cast[value is Cbor.Printable](printable).write(value, of(out))

  // The direct-printing counterpart of `Encodable in Cbor`: writes a value's bytes straight
  // into a byte producer, with no tree built. It is reached through `in[Data over Cbor]`, and
  // its surface is explicit instances, `Inlinable.printable`, `derives Cbor.Direct` and
  // `import codecs.direct`. A producer may collect the whole value or hand it on a block at a
  // time (`Printable.emit`).
  trait Printable extends Typeclass:
    def write(value: Self, out: Producer.Bytes^): Unit

  // `import codecs.direct`: a generated parser and printer for every record, expanded where
  // each is needed. A type that is not a record fails `Generates`, and so takes the derived
  // path. Below the companions' `declared` instances, so a type that derives `Cbor.Direct`
  // uses the codec it generated once.
  trait Parsable2:
    inline given generated: [value]
    =>  ( mode: Codecs.Direct, generates: Inlinable.Generates[value] )
    =>  ( value is Cbor.Parsable ) =

      ${breviloquence.inlining.inlinableParsable[value]}

  trait Printable2:
    inline given generated: [value]
    =>  ( mode: Codecs.Direct, generates: Inlinable.Generates[value] )
    =>  ( value is Cbor.Printable ) =

      ${breviloquence.inlining.inlinablePrintable[value]}

  // The `derives` carrier for a generated codec: `case class Play(…) derives Cbor.Direct`
  // generates `Play`'s parser and printer once, into its companion. (A `Self`-typed typeclass
  // has no type parameters, so it cannot appear in a `derives` clause itself.)
  object Direct:
    inline def derived[value]: Direct[value] =
      Direct(Inlinable.parsable[value], Inlinable.printable[value])

  final class Direct[value]
    ( val parsable: value is Cbor.Parsable, val printable: value is Cbor.Printable )

  // The direct-parsing counterpart of `Decodable in Cbor`: consumes data
  // items straight off the input bytes through a `Cbor.Reader` instead of
  // walking a materialized `Cbor.Ast`, so `read[value in Cbor]` can
  // instantiate values without building the AST. `Parsable` is the opt-in
  // surface: explicit instances, `Inlinable.parsable`, `derives Cbor.Direct`
  // and `import codecs.direct`; without one of these, no read changes
  // behavior. Field types without one bridge through `Parsable.fromDecodable`.
  trait Parsable extends distillate.Parsable:
    type Transport = Cbor
    type Reader = Cbor.Reader

    // What a field of this type yields when its key is absent from the map,
    // mirroring the AST path's `decoded(Cbor(Ast(Unset)))`: an abort unless
    // overridden.
    def absent()(using Tactic[Cbor.Error]): Self = abort(Cbor.Error(Reason.Absent))

  given unit: (tactic: Tactic[Cbor.Error])
  =>  ( (Unit is Decodable in Cbor)^{tactic} ) =
    value =>
      if !value.root.nullary then
        val reason =
          if value.root.unset then Reason.Absent
          else Reason.NotType(value.root.primitive, Primitive.Null)

        abort(Cbor.Error(reason))

  // The same three policies as `optional`, yielding `None`.
  given option: [value: Decodable in Cbor]
  =>  ( absence: Decodable.Absence in Cbor,
        nullity: Decodable.Nullity in Cbor,
        fault:   Decodable.Fault in Cbor,
        tactic:  Tactic[Cbor.Error] )
  =>  ( (Option[value] is Decodable in Cbor)^{tactic} ) =

    cbor =>
      if cbor.root.unset then
        if absence.strict then abort(Cbor.Error(Reason.Absent)) else None
      else if cbor.root.nullary && !nullity.strict then
        None
      else if fault.strict then
        Some(value.decoded(cbor))
      else
        tactic.tolerate(value.decoded(cbor)).let(Some(_)).or(None)

  given optionEncodable: [value] => (encodable: value is Encodable in Cbor)
  =>  Option[value] is Encodable in Cbor =

    new Encodable:
      type Self = Option[value]
      type Form = Cbor

      def encoded(value: Option[value]): Cbor = value match
        case None        => ast(Ast(Unset))
        case Some(value) => encodable.encode(value)

  given integralEncodable: [integral: Integral] => integral is Encodable in Cbor =
    int => ast(Ast(integral.toLong(int)))

  given textEncodable: Text is Encodable in Cbor = text => ast(Ast(text.s))
  given stringEncodable: String is Encodable in Cbor = string => ast(Ast(string))
  given doubleEncodable: Double is Encodable in Cbor = double => ast(Ast(double))
  given floatEncodable: Float is Encodable in Cbor = float => ast(Ast(float.toDouble))
  given intEncodable: Int is Encodable in Cbor = int => ast(Ast(int.toLong))
  given longEncodable: Long is Encodable in Cbor = long => ast(Ast(long))
  given booleanEncodable: Boolean is Encodable in Cbor = boolean => ast(Ast(boolean))
  given unitEncodable: Unit is Encodable in Cbor = _ => ast(Ast(CborNull))
  given bytesEncodable: (Array[Byte]^{}) is Encodable in Cbor = bytes => ast(Ast(bytes))
  given cborEncodable: Cbor is Encodable in Cbor = identity(_)

  // The collection instances below are honest capabilities: each retains its by-name
  // element codec (and, where present, a resolution-scoped `Tactic`), which share the
  // instance's given-resolution lifetime (every given that includes a tactic is a
  // capability; Jon, 2026-07-12). See rep/DECISIONS.md.
  given listEncodable: [list <: List, element]
  =>  ( encodable: => (element is Encodable in Cbor)^ )
  =>  ( (list[element] is Encodable in Cbor)^{encodable} ) =
    arrayEncodable[list[element], element](encodable)

  given setEncodable: [set <: Set, element]
  =>  ( encodable: => (element is Encodable in Cbor)^ )
  =>  ( (set[element] is Encodable in Cbor)^{encodable} ) =
    arrayEncodable[set[element], element](encodable)

  given seriesEncodable: [sequence <: Sequence, element]
  =>  ( encodable: => (element is Encodable in Cbor)^ )
  =>  ( (sequence[element] is Encodable in Cbor)^{encodable} ) =
    arrayEncodable[sequence[element], element](encodable)

  // A collection as a CBOR array of its elements, for each collection type above.
  private def arrayEncodable[collection, element]
    ( encodable: => (element is Encodable in Cbor)^ )
    ( using traversable: collection is Traversable by element )
  :   ((collection is Encodable in Cbor)^{encodable}) =

    values =>
      val roots = traversable.traverse(values).map: value => encodable.encoded(value).root: Any

      ast(Ast.array(roots.to[List].to[Array]))

  given collectionDecodable: [collection <: Iterable, element]
  =>  ( factory: sc.Factory[element, collection[element]], tactic:  Tactic[Cbor.Error] )
  =>  ( decodable: => (element is Decodable in Cbor)^ )
  =>  ( (collection[element] is Decodable in Cbor)^{tactic, decodable} ) =
    collectionDecodableOf[collection, element]

  // The same for any type that can be built one element at a time, which a `Set`, being
  // no standard-library collection, is as well.
  private def collectionDecodableOf[collection[_], element]
    ( using factory: sc.Factory[element, collection[element]], tactic:  Tactic[Cbor.Error] )
    ( using decodable: => (element is Decodable in Cbor)^ )
  :   ( (collection[element] is Decodable in Cbor)^{tactic, decodable} ) =

    // An honest capability, as `optional` above.
    value =>
      val builder = factory.newBuilder
      value.root.array.each: cbor => builder += decodable.decoded(ast(cbor))

      builder.result()

  // Alias counterparts: the opaque prelude collections do not conform to `Iterable`, so each
  // decodes at the underlying stdlib type and casts, passing the by-name `decodable` straight
  // through so that a recursive derivation (`List[Tree]` inside `Tree`) still ties the knot.
  given listDecodable: [list <: List, element]
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( decodable: => (element is Decodable in Cbor)^ )
  =>  ( (list[element] is Decodable in Cbor)^{tactic, decodable} ) =
    Universal.cast[(list[element] is Decodable in Cbor)^{tactic, decodable}]:
      collectionDecodable[scala.collection.immutable.List, element]

  given setDecodable: [set <: Set, element: Discernible]
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( decodable: => (element is Decodable in Cbor)^ )
  =>  ( (set[element] is Decodable in Cbor)^{tactic, decodable} ) =
    Universal.cast[(set[element] is Decodable in Cbor)^{tactic, decodable}]:
      collectionDecodableOf[Set, element]

  given seriesDecodable: [sequence <: Sequence, element]
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( decodable: => (element is Decodable in Cbor)^ )
  =>  ( (sequence[element] is Decodable in Cbor)^{tactic, decodable} ) =
    Universal.cast[(sequence[element] is Decodable in Cbor)^{tactic, decodable}]:
      collectionDecodable[Vector, element]

  given mapDecodable: [key: Decodable in Text, element]
  =>  ( decodable: => (element is Decodable in Cbor)^ )
  =>  ( tactic: Tactic[Cbor.Error] )
  =>  ( (Map[key, element] is Decodable in Cbor)^{tactic, decodable} ) =

    // An honest capability, as `optional` above.
    value =>
      val root = value.root
      val count = if root.isMap then root.entries else 0

      Map.build[key, element]: entries =>
        var index = 0

        while index < count do
          val key = root.key(index)

          if key.isTextString
          then entries(key.string.tt.as) = decodable.decoded(ast(root.value(index)))
          else abort(Cbor.Error(Reason.NonStringKey))

          index += 1

  given mapEncodable: [key: Encodable in Text, element]
  =>  ( encodable: element is Encodable in Cbor )
  =>  Map[key, element] is Encodable in Cbor =

    map =>
      val keys: List[key] = map.keys.to[List]
      val values: Array[Any]^{} = keys.map { key => map(key).encode.root: Any }.to[Array]
      val names: Array[Any]^{} = keys.map { key => key.encode.s: Any }.to[Array]
      ast(Ast.map(names, values))

  def applyDynamicNamed(methodName: "make")(elements: (String, Cbor)*): Cbor =
    val keys: Array[Any]^{} = elements.map(_(0): Any).to[Array]
    val values: Array[Any]^{} = elements.map(value => Universal.cast[Any](value(1).root)).to[Array]
    Cbor(Ast.map(keys, values))

  // The map-key-discriminated `Discriminable` shape, as a nameable class so
  // that generated parsers (which dispatch on the discriminant
  // monomorphically) can recognize the shape and extract the key at
  // expansion time.
  final class DiscriminantKey[derivation](val key: Text) extends Discriminable:
    type Form = Cbor
    type Self = derivation

    import dynamicAccess.dynamicCbor

    def rewrite(kind: Text, cbor: Cbor): Cbor = unsafely(cbor.updateDynamic(key.s)(kind))
    def discriminate(cbor: Cbor): Optional[Text] =
      // The optional tactic is created and consumed here; no aliased writer.
      safely(cbor.selectDynamic(key.s).as[Text])

    def variant(cbor: Cbor): Cbor = unsafely(cbor.updateDynamic(key.s)(Unset))

  def discriminatedUnion[value](label: Text): value is Discriminable in Cbor =
    DiscriminantKey[value](label)

  // CborError → Cbor.Error
  object Error:
    object Primitive:
      given communicable: Primitive is Communicable =
        case Integer    => m"integer"
        case Float      => m"float"
        case ByteString => m"byte string"
        case TextString => m"text string"
        case Array      => m"array"
        case Map        => m"map"
        case Tag        => m"tag"
        case Boolean    => m"boolean"
        case Null       => m"null"
        case Undefined  => m"undefined"

    enum Primitive:
      case Integer, Float, ByteString, TextString, Array, Map, Tag, Boolean, Null, Undefined

    object Reason:
      given communicable: Reason is Communicable =
        case Truncated(offset)        => m"the input was truncated at byte $offset"
        case InvalidUtf8(offset)      => m"invalid UTF-8 was found at byte $offset"
        case Overflow(offset)         => m"an integer too large for Long was found at byte $offset"
        case UnexpectedBreak(offset)  => m"an unexpected break stop code was found at byte $offset"
        case Trailing(offset)         => m"unexpected trailing bytes were found from byte $offset"
        case OutOfRange               => m"the array index was out of range"
        case NotType(found, expected) => m"the CBOR value had type $found instead of $expected"
        case NonStringKey             => m"the map key was not a string"
        case Absent                   => m"the CBOR value was not present"

        case Reserved(offset, byte) =>
          m"a reserved CBOR head byte $byte was found at byte $offset"

        case BadSimpleValue(offset, value) =>
          m"an invalid simple value $value was found at byte $offset"

    enum Reason(val number: Int) extends Clarification:
      case Truncated(offset: Long) extends Reason(1)
      case Reserved(offset: Long, byte: Int) extends Reason(2)
      case BadSimpleValue(offset: Long, value: Int) extends Reason(3)
      case InvalidUtf8(offset: Long) extends Reason(4)
      case Overflow(offset: Long) extends Reason(5)
      case UnexpectedBreak(offset: Long) extends Reason(6)
      case Trailing(offset: Long) extends Reason(7)
      case OutOfRange extends Reason(8)
      case NotType(found: Primitive, expected: Primitive) extends Reason(9)
      case NonStringKey extends Reason(10)
      case Absent extends Reason(11)

  case class Error(reason: Cbor.Error.Reason)(using Diagnostics)
  extends fulminate.Error(104, 1, reason.number)
    ( m"could not process the CBOR value because $reason" )

  // CborReader → Cbor.Reader
  object Reader:
    // Sentinel of `keyWord()`; impossible as a packed key, whose bytes are all
    // 7-bit ASCII.
    inline final val KeyOpaque = -2L

    // Only breviloquence's read path (`Cbor.parseDirect`) constructs readers,
    // so the exclusivity of the wrapped parser and the resolution scope of the
    // carried tactic are preserved by construction. The wrapped tactic travels
    // as a neutral carrier (jacinta's `Json.Reader` pattern): the field stays
    // pure, and each accessor reasserts the type at the rim — the audited
    // point.
    private[breviloquence] def apply(parser: CborParser^, tactic: Tactic[Cbor.Error])
    :   Cbor.Reader^ =

      new Cbor.Reader(Universal.cast[AnyRef](parser), Universal.cast[AnyRef](tactic))

    // Reasserts the capability of a reader that travelled as a neutral carrier — the
    // generated parsers' `parseCarrier(reader0: AnyRef)` entry, which is spliced into user
    // modules, so this is public, as `Cbor.Parsable.parseField` is. Inline, so the cast
    // expression itself lands in the user module: a method's `^` result is read-only in a
    // module that is capture-checked but not separation-checked, and only the cast (or a
    // parameter) yields the exclusive reader every `update` call needs.
    inline def of(carrier: AnyRef): Cbor.Reader^ = Universal.cast[Cbor.Reader^](carrier)

  // The public, restricted rim of the CBOR parser, handed to `Cbor.Parsable`
  // instances so they can consume data items straight off the input without an
  // intermediate `Cbor.Ast`. Each method consumes exactly one item (or one
  // structural step). The reader carries its own `Tactic[Cbor.Error]` — CBOR's
  // single error type covers both malformed input and mistyped items — so
  // instance `parse` bodies need no error vocabulary: failures abort through
  // the read call's ambient tactic.
  //
  // An exclusive, stateful capability, like the parser it wraps: it is owned
  // by one `Cbor.Parsable.parse` call at a time, for the duration of that
  // call, and nothing of it may be retained afterwards.
  final class Reader private (parser0: AnyRef, tactic0: AnyRef)
  extends caps.ExclusiveCapability, caps.Stateful:
    private inline def parser: CborParser^ = Universal.cast[CborParser^](parser0)

    // The sealed conduit for generated parsers: package-private, so the only
    // path to the wrapped capabilities from outside breviloquence is through
    // the accessor the compiler synthesizes for breviloquence's own
    // macro-generated splices — hand-written code cannot name it. Generated
    // code binds the parser once per record and reads through `CborParser`'s
    // direct rim without this class's per-item forwarders.
    private[breviloquence] def rawParser: AnyRef = parser0
    private[breviloquence] def rawTactic: AnyRef = tactic0
    private inline def tactic: Tactic[Cbor.Error] = Universal.cast[Tactic[Cbor.Error]](tactic0)

    // ── Scalars: one data item each. Values and failures agree with the
    // `Cbor.Ast` accessors exactly, so direct and AST reads yield equal
    // values — integers coerce to floats and vice versa, as `.long` and
    // `.double` do. ──
    update def long(): Long = parser.directLong()(using tactic)
    update def int(): Int = parser.directLong()(using tactic).toInt
    update def double(): Double = parser.directDouble()(using tactic)
    update def boolean(): Boolean = parser.directBoolean()(using tactic)
    update def text(): Text = parser.directString()(using tactic).tt
    update def string(): String = parser.directString()(using tactic)
    update def byteString(): Array[Byte]^{} = parser.directBytes()(using tactic)

    // ── Undefined handling: `hasUndefined` peeks without consuming, for
    // optional wrappers that map a wire `undefined` (0xF7) to an absent
    // value, exactly as the AST path's `optional`. ──
    update def hasUndefined: Boolean = parser.directIsUndefined
    update def undefined(): Unit = parser.directUndefined()

    // ── Structure. `openMap()` and `openArray()` yield the entry or element
    // count, or -1 for an indefinite-length item, whose end is a Break stop
    // code consumed by `breakEnd()`. A non-map item under `openMap()` reads
    // as an empty map (the AST record decoder's semantics); a non-array item
    // under `openArray()` fails as the AST `.array` accessor. ──
    update def openMap(): Int = parser.directOpenMap()(using tactic)
    update def openArray(): Int = parser.directOpenArray()(using tactic)
    update def breakEnd(): Boolean = parser.directBreak()(using tactic)

    // The next map key in packed form, for parsers that compare keys against
    // literal constants (generated parsers compile field names to
    // immediates): the packed low word of the key (its high word from
    // `keyHigh`), or `KeyOpaque` when the key cannot be packed — the caller
    // then takes the `keyName` step instead, which consumes it generally.
    update def keyWord(): Long = parser.directKeyWord()

    update def keyHigh: Long = parser.directKeyHigh

    // The general key step: a text key's content, or `null` for a non-text
    // key, whose entry is ignored — the caller skips its value.
    update def keyName(): String | Null = parser.directKeyName()(using tactic)

    // ── The fallback seam: parse one whole item into an AST (for field types
    // that only have a `Decodable in Cbor`), or skip one whole item (for
    // unknown keys). ──
    update def value(): Cbor = Cbor.ast(parser.value()(using tactic))
    update def skipValue(): Unit = parser.directSkipValue()(using tactic)

    // Scans the upcoming map for the given key and returns its text value,
    // leaving the reader where it started — the dispatch primitive for a
    // sum's discriminant entry, which may appear anywhere in the map. `Unset`
    // when the item has no such key or its value is not text.
    update def discriminant(key: Text): Optional[Text] =
      parser.directDiscriminant(key.s)(using tactic) match
        case null        => Unset
        case tag: String => tag.tt

class Cbor(private[breviloquence] val root: Cbor.Ast) extends Dynamic derives CanEqual:
  def apply(index: Int): Cbor raises Cbor.Error = Cbor(root.array.readUnchecked(index))

  def selectDynamic(field: String)(using erased dynamical: (? >: Cbor) is Dynamical)
  :   Cbor raises Cbor.Error =

    apply(field.tt)


  def applyDynamic(field: String)(index: Int)(using erased dynamical: (? >: Cbor) is Dynamical)
  :   Cbor raises Cbor.Error =

    apply(field.tt)(index)


  def updateDynamic(field: String)[value: Encodable in Cbor](value: value)
    ( using erased dynamical: (? >: Cbor) is Dynamical )
  :   Cbor raises Cbor.Error =

    modify(field, value.encode)


  def updateDynamic(field: String)[value](unset: Unset.type)
    ( using erased dynamical: (? >: Cbor) is Dynamical )
  :   Cbor raises Cbor.Error =

    delete(field)


  private[breviloquence] def modify(field: String, value: Cbor): Cbor raises Cbor.Error =
    if !root.isMap then abort(Cbor.Error(Reason.NotType(root.primitive, Primitive.Map)))
    val array = Universal.cast[Array[Any]^{}](root)
    val length = array.length

    root.index(field) match
      case -1 =>
        val out = Array.allocate[Any](length + 2)
        out.place(array, 0, 0, length)
        out(length) = field
        out(length + 1) = value.root
        Cbor.ast(Cbor.Ast(Array.freeze(out)))

      case index =>
        val out = Array.allocate[Any](length)
        out.place(array, 0, 0, length)
        out(index*2 + 1) = value.root
        Cbor.ast(Cbor.Ast(Array.freeze(out)))

  private[breviloquence] def delete(field: String): Cbor raises Cbor.Error =
    if !root.isMap then abort(Cbor.Error(Reason.NotType(root.primitive, Primitive.Map)))
    val array = Universal.cast[scala.Array[Any]](root)
    val length = array.length

    root.index(field) match
      case -1 => Cbor.ast(root)

      case index =>
        val out = Array.allocate[Any](length - 2)
        System.arraycopy(array, 0, out.raw, 0, index*2)

        System.arraycopy(array, index*2 + 2, out.raw, index*2, length - index*2 - 2)
        Cbor.ast(Cbor.Ast(Array.freeze(out)))

  def apply(field: Text): Cbor raises Cbor.Error =
    if root.unset then Cbor.ast(Cbor.Ast(Unset))
    else if !root.isMap then abort(Cbor.Error(Reason.NotType(root.primitive, Primitive.Map)))
    else root.index(field.s) match
      case -1    => Cbor.ast(Cbor.Ast(Unset))
      case index => Cbor(root.value(index))

  // By the form of the value, as the `Discernible` instance hashes it: `root` may be a JVM
  // array, whose own hash is its identity.
  override def hashCode: Int = Cbor.discernible.hash(this).toInt

  override def equals(right: Any): Boolean = right match
    case right: Cbor => Cbor.same(root, right.root)
    case _           => false

  def as[value](using decodable: (value is Decodable in Cbor)^)
  :   (Tactic[Cbor.Error]^) ?->{decodable} value =

    decodable.decoded(this)
