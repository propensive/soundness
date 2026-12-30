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

import scala.caps
import scala.collection.Factory
import scala.compiletime.*
import scala.language.dynamics
import scala.language.experimental.pureFunctions

import adversaria.*
import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import hypotenuse.Bcd
import parasite.*
import prepositional.*
import rudiments.*
import serpentine.*
import spectacular.*
import turbulence.*
import vacuous.*
import wisteria.*
import zephyrine.*
import Json.Error.Reason
import murmuration.to

// Base mixin for Jacinta's decoder instances. Fixes the focus type to
// `Json.Focus` and provides the position-enrichment hook that `Json#as[T]` runs
// over the accumulated `Foci[Json.Focus]` after decoding.
private[jacinta] trait JsonDecodable[T] extends Decodable:
  type Self = T
  type Form = Json
  type Locus = Json.Focus

  override def position(value: Json, focus: Json.Focus): Json.Focus =
    focus.withPosition(value)

// Lowest-priority layer (extended by `Json2`), holding only the focus adapter,
// which lifts any `Decodable in Json` into one carrying `type Locus = Json.Focus`
// (used by `as[T]`). Keeping it below the carrying decoders matters: its result
// (`… at Json.Focus`) is itself a subtype of a plain `Decodable in Json`, so at
// equal priority it would compete with — and be incomparable to (`Locus` vs
// `shape`) — the carrying decoders for a plain `summon[T is Decodable in Json]`,
// yielding an ambiguity. At lower priority it is ignored for plain/carrier
// summons, yet `as[T]` still finds it because it is the *only* given producing the
// `at Json.Focus` form. Deliberately broad (`Decodable in Json`, not
// `Json.Decodable`) so generic `as[T]` callers bounded on `Decodable in Json`
// still resolve.
trait Json3 extends Json4:
  // The universal fallback for `Json.Field` — the typeclass the product
  // derivation resolves per field — mirroring `Json2.decodable`'s dispatch
  // order so a field's wire format is identical on both paths: an explicit
  // (or derived) direct parser; a string codec; structural derivation; or
  // the AST bridge over any remaining `Json.Decodable` (opaque leaf types
  // like `Instant`). A case class with both a `Reflection` and a custom
  // hand-written `Json.Decodable` derives here, diverging from its custom
  // decoder — the documented remedy is one line:
  // `given MyType is Json.Parsable = Json.Parsable.fromDecodable(...)`.
  // Lowest priority so `Json2`'s element-wise field givens match collection
  // types first (a `List`'s own `Mirror` would otherwise derive it as a
  // sum).
  inline given field: [value] => value is Json.Field = summonFrom:
    case parsable: (`value` is Json.Parsable) =>
      Json.Field(parsable)

    case given (`value` is distillate.Decodable in Text) =>
      // Laundered pure per the codec-thunk seal pattern: the parse lambda
      // closes over the resolution-scoped text decodable.
      // [sealed-capture:3] given field codec over text decodable, codec-thunk seal (#2908)
      caps.unsafe.unsafeAssumePure:
        Json.Field(Json.Parsable(Morphology.Str)(_.string().as[value]))

    case given Reflection[`value`] =>
      Json.ParsableDerivation.derived

    case given (`value` is Json.Decodable) =>
      // [sealed-capture:3] given field codec over decodable, codec-thunk seal (#2908)
      caps.unsafe.unsafeAssumePure:
        Json.Field(Json.Parsable.fromDecodable(infer[`value` is Json.Decodable]))

  given decodableAtFocus: [value]
  =>  ( inner: (value is Decodable in Json)^ )
  =>  ( (value is Decodable in Json at Json.Focus)^{inner} ) =

    new JsonDecodable[value]:
      def decoded(json: Json): value = inner.decoded(json)

trait Json2 extends Json3:
  given optionalEncodable: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( encodable: inner is Json.Encodable )
  =>  value is Json.Encodable =

    // Sealed lazily: the shape must stay by-name (recursive derivation
    // depends on deferral), and its thunk may not capture the evidence.
    val shape: () -> Morphology =
      // [by-name-capture] deferred shape thunk may not capture evidence
      () => Morphology.Opt(encodable.shape())

    Json.Encodable(shape): value =>
      value.let(Universal.cast[inner](_)).let(encodable.encode(_)).or(Json.ast(Json.Ast(Unset)))

  // The `Optional` and `Option` decoders consult the three `optionalityOptions` policies,
  // captured here at resolution (a lexically-imported given outranks the companion defaults).
  // Lenient faults run the inner decoder under `tactic.tolerate`, which discards whatever it
  // raises — the inner decoder is bound to the ambient tactic at the summon site, so the tactic
  // itself is the only place a fault can be intercepted, under accrual as much as fail-fast.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( decodable: => (inner is Json.Decodable)^ )
  =>  value is Json.Decodable =

    // HONESTY BLOCKED BY THE CHECKER, not by design (Jon's 2026-07-12 ruling wants
    // this instance to be a capability): a by-name parameter cannot be named in a
    // capture set, so the honest result type must illegally hide `decodable`, and
    // the synthesized shape thunk aliases the tactic argument under separation
    // checking. Sealed until the checker can express it; see rep/DECISIONS.md
    // (upstream candidate: nameable by-name captures).
    // [by-name-capture] by-name decodable cannot be named in capture set
    caps.unsafe.unsafeAssumePure:
      val shape: () -> Morphology =
        // [by-name-capture] shape thunk over by-name decodable
        caps.unsafe.unsafeAssumePure: () => Morphology.Opt(decodable.shape())

      Json.Decodable(shape()): json =>
        // Missing keys arrive here as `Unset`; a present `null` arrives as the `JsonNull`
        // sentinel. By default both read as `Unset`; a strict absence raises `Absent`, and a
        // strict null is handed to the inner decoder, which rejects it as any other field would.
        if json.root.isAbsent then
          if absence.strict then abort(Json.Error(Reason.Absent)) else Unset
        else if json.root.isNull && !nullity.strict then
          Unset
        else if fault.strict then
          decodable.decoded(json)
        else
          tactic.tolerate(decodable.decoded(json)).or(Unset)

  // An honest capability: the instance retains the resolution-scoped tactic
  // (every given that includes a tactic is a capability; Jon, 2026-07-12).
  given memory: (tactic: Tactic[Json.Error])
  =>  ( (Memory is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Whole)(_.root.long.b)

  // Element-wise `Json.Field` instances resolved during derivation: the
  // element's own parser comes from the fallback chain, so nested products
  // still parse directly. This layer beats `Json3`'s fallback, so collection
  // types never reach its `Reflection` case (a `List`'s own `Mirror` would
  // otherwise derive it as a sum).
  given fieldOptional: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( field: => (inner is Json.Field)^ )
  =>  value is Json.Field =
    Json.Field(Json.Parsable.optionality[inner, value](field))

  given fieldOption: [value]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( field: => (value is Json.Field)^ )
  =>  Option[value] is Json.Field =
    Json.Field(Json.Parsable.boxed(field))

  given fieldArray: [collection <: Iterable, element]
  =>  ( factory: Factory[element, collection[element]],
        tactic:  Tactic[Json.Error],
        foci:    Foci[Json.Focus] )
  =>  ( field: => (element is Json.Field)^ )
  =>  collection[element] is Json.Field =
    Json.Field(Json.Parsable.iterable[collection, element](field))

  // Alias counterparts of `fieldArray`: the opaque prelude collections do not
  // conform to `Iterable`, so each alias gets its own instance, built at the
  // underlying stdlib type and cast (a no-op at erasure).
  given fieldList: [list <: List, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( field: => (element is Json.Field)^ )
  =>  list[element] is Json.Field =
    Universal.cast[list[element] is Json.Field]:
      Json.Field(Json.Parsable.iterable[List, element](field))

  given fieldSet: [set <: Set, element: Discernible]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( field: => (element is Json.Field)^ )
  =>  set[element] is Json.Field =
    Universal.cast[set[element] is Json.Field]:
      Json.Field(Json.Parsable.iterable[Set, element](field))

  given fieldSequence: [sequence <: Sequence, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( field: => (element is Json.Field)^ )
  =>  sequence[element] is Json.Field =
    Universal.cast[sequence[element] is Json.Field]:
      Json.Field(Json.Parsable.iterable[Sequence, element](field))

  given fieldMap: [key: {distillate.Decodable in Text, Discernible}, element]
  =>  Tactic[Json.Error]
  =>  ( field: => (element is Json.Field)^ )
  =>  Map[key, element] is Json.Field =
    Json.Field(Json.Parsable.dictionary[key, element](field))

  // The nominal counterpart of `fieldOptional`: an `Optional` reads
  // directly only when its element has opted in.
  given optionalParsable: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( parsable: => (inner is Json.Parsable)^ )
  =>  value is Json.Parsable =
    Json.Parsable.optionality[inner, value](parsable)

  // The write-side mirror of `read[Play in Json]`: `play.in[Text over Json]` is the value's
  // JSON text, encoded to the tree and rendered in the `Json.Formatting` in scope, as `show`.
  given encodableOver: [value]
  =>  ( encodable: (value is anticipation.Encodable in Json)^, formatting: Json.Formatting )
  =>  ( (value is anticipation.Encodable in (Text over Json))^{encodable} ) =

    value => Universal.cast[Text over Json](encodable.encode(value).show)

  // `play.in[Data over Json]`: the same text, encoded in the `Codepage` in scope.
  given encodableOverData: [value]
  =>  ( text:     (value is anticipation.Encodable in (Text over Json))^,
        codepage: hieroglyph.Codepage )
  =>  ( (value is anticipation.Encodable in (Data over Json))^{text} ) =

    value => Universal.cast[Data over Json](codepage.encoded(text.encode(value)))

  // The AST-materializing read path: parse the whole input into a `Json`,
  // then decode. Lives at this priority so `object Json`'s direct-parsing
  // `aggregableParsed` wins whenever the value has a `Json.Parsable`; when it
  // does not (all pre-`Parsable` code), this resolves exactly as before.
  given aggregableDirect: [value: distillate.Decodable in Json]
  =>  ( tactic:     Tactic[Parse.Error],
        jsonTactic: Tactic[Json.Error],
        tracking:   PositionTracking,
        mode:       Json.NumberMode,
        tuning:     Json.Tuning )
  =>  ( (value in Json) is Aggregable by Data ) =

    // Sealed: besides its tactics, the instance reaches `Json` through this given-priority
    // trait, whose `this` the checker cannot see is pure.
    // [sealed-capture:3] given Aggregable codec over tactic, codec-thunk seal (#2908)
    caps.unsafe.unsafeAssumePure:
      new Aggregable:
        type Self = value in Json
        type Operand = Data

        def aggregate(bytes: Chain[Data]): value in Json =
          // The parser consumes an `Iterator`, which only the stdlib view of a `Chain` offers.
          Universal.cast[value in Json]
            ( Json.readJson(bytes.iterator).as[value] )

        override def accept(consume stream: (Stream[Data] over Credit)^): value in Json =
          Universal.cast[value in Json](Json.readJson(stream).as[value])

  inline given decodable: [value] => value is Json.Decodable = summonFrom:
    // `Json` decodes to itself. Handled here (not as a separate carrier given) so it
    // does not compete — as a `Json.Decodable` subtype — with the plain
    // `jsonDecodable` for a `Json is Decodable in Json` summon (which must beat
    // distillate's `generic`).
    case _: (`value` =:= Json) =>
      Universal.cast[value is Json.Decodable](Json.Decodable[Json](Morphology.Any)(identity(_)))

    case given (`value` is distillate.Decodable in Text) =>
      // The decode lambda closes over the `provide`-summoned tactic, which shares the
      // instance's given-resolution lifetime; laundered pure per the codec-thunk seal
      // pattern (see rep/DECISIONS.md), like the primitive codecs.
      // [sealed-capture:3] given decodable closing over provided tactic (#2908)
      caps.unsafe.unsafeAssumePure:
        Json.Decodable(Morphology.Str)(provide[Tactic[Json.Error]](_.root.string.as[value]))

    case given Reflection[`value`] =>
      DecodableDerivation.derived

    case _ =>
      wisteria.internal.underivable[value is Json.Decodable]
        ( "a `Decodable in Text` instance would also serve" )

  inline given encodable: [value] => value is Json.Encodable = summonFrom:
    case given (`value` is anticipation.Encodable in Text) =>
      Json.Encodable({ () => Morphology.Str }): value => Json.ast(Json.Ast(value.encode.s))

    case given Reflection[`value`] =>
      EncodableDerivation.derived

    case _ =>
      wisteria.internal.underivable[value is Json.Encodable]
        ( "an `Encodable in Text` instance would also serve" )

  object DecodableDerivation extends Derivable[Json.Decodable]:
    inline def conjunction[derivation <: Product: ProductReflection]
    :   (derivation is Json.Decodable)^ =

      // The capabilities are summoned at the derivation site, and the fresh (`^`) result
      // honestly admits the instance's capture of them — no seal. A single `contexts`
      // traversal collects, per field, its label, its wire key (`@name`-aware, read back the
      // same way it is written), its decoder and its declared default, in a method which
      // `Json.Decodable.Product` runs once: these are constants of the derivation, and were
      // once rebuilt for every value decoded (#2538). One traversal is load-bearing too: each
      // one re-summons every field's decoder, so the inlined code of a large schema module
      // (apoplexy's OpenAPI) grows with each. The engine owns the decode loop, the shape and
      // the construction, positionally through the threaded `Mirror`.
      val reflection = infer[ProductReflection[derivation]]
      val make: Array[Any]^{} -> derivation = Json.Parsable.assemble(reflection, _)

      new Json.Decodable.Product[derivation](make)
        ( using infer[Foci[Json.Focus]], infer[Tactic[Json.Error]] ):

        protected def table(): Array[(Text, String, Json.Decodable, Default[Any])]^{} =
          val renames: Map[Text, Text] = relabelling[derivation, Json]

          contexts[derivation]():
            [field] => context =>
              ( label,
                renames(label).or(label).s,
                context: Json.Decodable,
                // `summon`, not `infer`: the field's default is a context argument of this
                // lambda, in scope only while it is typed. Once it is inlined, a search finds
                // `Default`'s own instances instead, which are covariant, so an `Int` field
                // with no default would be given `0`.
                summon[Default[Optional[field]]]: Default[Any] )

    inline def disjunction[derivation: SumReflection]: derivation is Json.Decodable =
      // A sum encodes as a discriminated object. Its precise per-variant schema is
      // available from the standalone `Schematic` / `JsonSchema.derived`; the
      // codec-carried shape is kept permissive (`Any`) because the only way to walk
      // the variants here (`delegate`) is `fallible` and would leak a
      // `Tactic[Variant.Error]` requirement onto every codec.
      // The shape test happens once, outside the decode lambda: a reference
      // to the shape class inside the nested context functions poisons
      // their capture sets.
      val fieldShaped: Boolean =
        infer[derivation is Discriminable in Json].isInstanceOf[Json.DiscriminantField[?]]

      // `@name[Json]` / bare `@name` variant renames: map the serialized discriminator back to
      // the variant name before delegating. A per-derivation constant, resolved once here.
      val variantNames: Map[Text, Text] =
        variantRelabelling[derivation, Json].remap: (variant, wire) => wire -> variant

      Json.Decodable(Morphology.Any):
        json =>
          provide[Tactic[Json.Error]]:
            provide[Tactic[Variant.Error]]:
              val discriminable = infer[derivation is Discriminable in Json]

              discriminable.discriminate(json).lay:
                focus(prior.or(Json.Focus(JsonPointer()))):
                  // Under an accruing scope, a missing discriminator records ONE error and skips
                  // the variant decode without killing the whole scope: the returned value is
                  // never used (the caller sees the focus delta, or the tracking scope is
                  // tainted), so siblings keep accruing. Fail-fast scopes abort as before.
                  if infer[Foci[Json.Focus]].active
                  then raise(Json.Error(Reason.Absent)) yet Universal.cast[derivation](null)
                  else abort(Json.Error(Reason.Absent))

              . apply: wire =>
                  val discriminant: Text = variantNames(wire).or(wire)

                  // The variant decodes the whole value for the internal-field
                  // shape (its tag is simply skipped as an unknown key — no need
                  // to rebuild the object without it), and the extracted payload
                  // for every other shape.
                  val payload = if fieldShaped then json else discriminable.variant(json)

                  delegate(discriminant): [variant <: derivation] =>
                    context => context.decoded(payload)

  object ParsableDerivation extends Derivable[Json.Field]:
    inline def conjunction[derivation <: Product: ProductReflection]
    :   (derivation is Json.Field)^ =

      // Like `DecodableDerivation.conjunction`: the capabilities are summoned
      // at the derivation site, and the fresh (`^`) result honestly admits the
      // instance's capture of them — no seal. A single `contexts` traversal
      // collects, per field, its wire key (`@name`-aware), its parser (via the
      // `Field` fallback chain) and its declared default; `Json.Parsable.product`
      // owns the parse loop, so no per-field lambda ever closes over the reader.
      val reflection = infer[ProductReflection[derivation]]

      Json.Parsable.product[derivation](
        { () =>
          val renames: Map[Text, Text] = relabelling[derivation, Json]

          contexts[derivation]():
            [field] => context =>
              ( renames(label).or(label).s,
                context: Json.Parsing,
                default[Optional[field]]: Any )
        },
        values => Json.Parsable.assemble(reflection, values))
        (using infer[Foci[Json.Focus]], infer[Tactic[Json.Error]])

    inline def disjunction[derivation: SumReflection]: (derivation is Json.Field)^ =
      // Dispatch strategy by wire shape: a wrapper's tag is its first token,
      // so it streams with no lookahead at all; an envelope and an internal
      // field locate the tag with a bounded scan-ahead (`discriminant`
      // skips values without materializing them, then rewinds), after which
      // the chosen variant parses directly from the tokens. Any custom
      // `Discriminable` falls back to materializing one value's AST and
      // dispatching through the decoder. The fresh (`^`) result honestly
      // admits each instance's capture of its resolution-scoped tactics.
      locally:
        // Wire tag → variant label, a per-derivation constant: built once
        // here rather than on every `parse` call, whose profile it dominated
        // (map building plus generic-equality lookups, per occurrence).
        val variantNames: Map[Text, Text] =
          variantRelabelling[derivation, Json].remap: (variant, wire) => wire -> variant

        infer[derivation is Discriminable in Json] match
          case fielded: Json.DiscriminantField[?] =>
            new Json.Field:
              type Self = derivation
              def shape(): Morphology = Morphology.Any

              def parse(reader: Json.Reader^): derivation =
                provide[Tactic[Json.Error]]:
                  provide[Tactic[Variant.Error]]:
                    val wire: Text = reader.discriminant(fielded.field).or:
                      abort(Json.Error(Reason.Absent))

                    // The variant re-reads the whole object, skipping the
                    // tag as an unknown key.
                    delegate(variantNames(wire).or(wire)):
                      [variant <: derivation] => context => context.parse(reader)

          case wrapper: Json.DiscriminantWrapper[?] =>
            new Json.Field:
              type Self = derivation
              def shape(): Morphology = Morphology.Any

              def parse(reader: Json.Reader^): derivation =
                provide[Tactic[Json.Error]]:
                  provide[Tactic[Variant.Error]]:
                    reader.openObject()
                    val wire: Text = reader.key().or(abort(Json.Error(Reason.Absent)))

                    val result =
                      delegate(variantNames(wire).or(wire)):
                        [variant <: derivation] => context => context.parse(reader)

                    // A wrapper is a single-key object; anything more means
                    // no tag is identifiable, as on the AST path.
                    if !reader.key().absent then abort(Json.Error(Reason.Absent))
                    result

          case envelope: Json.DiscriminantEnvelope[?] =>
            new Json.Field:
              type Self = derivation
              def shape(): Morphology = Morphology.Any

              def parse(reader: Json.Reader^): derivation =
                provide[Tactic[Json.Error]]:
                  provide[Tactic[Variant.Error]]:
                    val wire: Text = reader.discriminant(envelope.tagField).or:
                      abort(Json.Error(Reason.Absent))

                    val name = variantNames(wire).or(wire)
                    reader.openObject()
                    var result: Optional[derivation] = Unset
                    var continue = true

                    while continue do
                      val key = reader.key()

                      if key.absent then continue = false
                      else if key.or(t"") == envelope.valueField && result.absent then
                        result = delegate(name):
                          [variant <: derivation] => context => context.parse(reader)
                      else
                        reader.skipValue()

                    result.or(abort(Json.Error(Reason.Absent)))

          case other =>
            Json.Field(Json.Parsable.fromDecodable(infer[derivation is Json.Decodable]))

  object EncodableDerivation extends Derivable[Json.Encodable]:
    inline def conjunction[derivation <: Product: ProductReflection]
    :   derivation is Json.Encodable =

      val morphology = () =>
        val fields: List[(Text, Morphology)] =
          contexts[derivation](): [field] => context => (label, context.shape())
          . pipe { array => array.stdlib.to(List) } // freshens the array

        Morphology.Obj(fields, fields.sweep { case (label, shape) if !shape.optional => label })

      Json.Encodable(morphology):
        // `@name[Json]` / bare `@name` renames: field name -> JSON key. Resolved once, on the
        // first encode, not on every one — and not at derivation, when a directly-recursive
        // type's field instances would re-enter this derivation without end. `arity` bounds
        // the output arrays exactly, so an encode with no absent field allocates its two
        // arrays once and copies nothing.
        lazy val renames: Map[Text, Text] = relabelling[derivation, Json]
        lazy val arity: Int = contexts[derivation]() { [field] => context => () }.length

        value =>
          provide[Foci[Json.Focus]]:
            val labels: Array[String]^ = Array.allocate[String](arity)
            val values: Array[Any]^ = Array.allocate[Any](arity)
            var count: Int = 0

            fields(value): [field] =>
              field =>
                val key: Text = renames(label).or(label)

                focus({
                  val base = prior.let(_.pointer).or(JsonPointer())

                  val newPointer =
                    JsonPointer
                      ( Path[JsonPointer, JsonPointer.type, Tuple]
                          ( base.path.root, (base.path.descent :+ key).to(List) ) )

                  Json.Focus(newPointer)
                }):
                  contextual.encode(field).root.tap: encoded =>
                    if !encoded.isAbsent then
                      labels(count) = key.s
                      values(count) = encoded
                      count += 1

            if count == arity
            then Json.ast(Json.Ast.obj(Array.freeze(labels), Array.freeze(values)))
            else
              val labels2: Array[String]^ = Array.allocate[String](count)
              val values2: Array[Any]^ = Array.allocate[Any](count)
              labels2.place(labels, 0, 0, count)
              values2.place(values, 0, 0, count)
              Json.ast(Json.Ast.obj(Array.freeze(labels2), Array.freeze(values2)))

    inline def disjunction[derivation: SumReflection]: derivation is Json.Encodable =
      // See the decoder disjunction: the codec-carried sum shape is permissive
      // (`Any`); precise `oneOf` schemas come from the standalone `Schematic`.
      //
      // `@name[Json]` / bare `@name` variant renames: variant name -> wire discriminator, read
      // back the same way by the decoder. A per-derivation constant, resolved once here.
      val variantNames: Map[Text, Text] = variantRelabelling[derivation, Json]

      Json.Encodable({ () => Morphology.Any }):
        value =>
          val discriminable = infer[derivation is Discriminable in Json]

          variant(value): [variant <: derivation] =>
            value => discriminable.rewrite(variantNames(label).or(label), contextual.encode(value))

// The direct path: the instances that drive a `Json.Parsable` or a `Json.Printable` whenever
// one exists. They sit above the derived path in `Json2`, and below `object Json`, where
// `import codecs.derived` overrides them.
trait Json1 extends Json2:
  this: Json.type =>

  // Direct parsing: when the value knows how to consume JSON tokens itself,
  // the AST is never materialized. Declared here (not in `Json2`, where the
  // `Decodable`-based `aggregableDirect` lives) so it wins whenever a
  // `Json.Parsable` exists, and is otherwise inapplicable — existing code
  // resolves exactly as before. Captures what it parses with, like `aggregable` above.
  given aggregableParsed: [value]
  =>  ( parsable: (value is Json.Parsable)^ )
  =>  ( tactic: Tactic[Parse.Error], tracking: PositionTracking )
  =>  ( mode: Json.NumberMode, tuning: Json.Tuning )
  =>  ( ((value in Json) is Aggregable by Data)^{parsable, tactic} ) =

    new Aggregable:
      type Self = value in Json
      type Operand = Data

      def aggregate(bytes: Chain[Data]): value in Json =
        // A single in-memory block — the common case — skips the iterator
        // plumbing entirely.
        // The single-block fast path is the `#::` pattern, which proves the block exists; the
        // general path hands the parser an `Iterator`, which has no native counterpart.
        bytes match
          case block #:: rest if rest.nil =>
            Universal.cast[value in Json](parseDirect(block, parsable))

          case _ => Universal.cast[value in Json](parseDirect(bytes.iterator, parsable))

      override def accept(consume stream: (Stream[Data] over Credit)^): value in Json =
        Universal.cast[value in Json](parseDirect(stream, parsable))

  // Whole-`Data` direct read: when the entire content is already in hand,
  // parse it in place rather than wrapping it in a one-element stream —
  // the `Readable.dataData` precedent. Concrete in `Data`, so it beats the
  // composed `dataToData` pipeline by specificity. Captures what it parses with, like
  // `aggregableParsed` above.
  given readableParsed: [value]
  =>  ( parsable: (value is Json.Parsable)^ )
  =>  ( tactic: Tactic[Parse.Error], tracking: PositionTracking )
  =>  ( mode: Json.NumberMode, tuning: Json.Tuning )
  =>  ( (Data is Readable to (value in Json))^{parsable, tactic} ) =

    data => Universal.cast[value in Json](parseDirect(data, parsable))

  // `in[Text over Json]`, printed directly wherever a `Printable` exists and the formatting is
  // compact: above `Json2`'s `encodableOver`, which builds the tree and renders it, as it still
  // does under indented formatting, which generated printers do not write.
  given encodableOverPrinted: [value]
  =>  ( printable: (value is Json.Printable)^ )
  =>  ( encodable: (value is anticipation.Encodable in Json)^, formatting: Json.Formatting )
  =>  ( (value is anticipation.Encodable in (Text over Json))^{printable, encodable} ) =

    value =>
      val text =
        if formatting.indent.present then encodable.encode(value).show
        else if formatting.trailingNewline then t"${Json.Printable.print(value)}\n"
        else Json.Printable.print(value)

      Universal.cast[Text over Json](text)

  // The failing halves of the `codecs.strict` pairs in `object Json`: above `Json2`'s derived
  // entries, which they shadow for every type under the mode, and below the pairs, which take
  // every type with a direct codec first. Inline, so the error is raised after selection, at
  // the use site, naming the type.
  inline given aggregableStrictFailure: [value]
  =>  ( strict: Codecs.Strict )
  =>  ( (value in Json) is Aggregable by Data ) =

    Codecs.strictFailure[value]("jacinta")

  inline given encodableOverStrictFailure: [value]
  =>  ( strict: Codecs.Strict )
  =>  ( value is anticipation.Encodable in (Text over Json) ) =

    Codecs.strictFailure[value]("jacinta")

object Json extends Json1, Dynamic:
  // A JSON document which is a resource on the classpath of the compilation is embedded as
  // the code which constructs the value it describes (see `embedding`).
  given embeddable: Json is hellenism.Embeddable = jacinta.embedding.embeddable

  object NumberMode:
    given default: NumberMode = Full

  // Selects how `Json.Parser` handles JSON numbers that exceed the in-Long
  // 15-nibble fast path. Numbers that fit the fast path are unaffected and
  // continue to be emitted as a numerically-decoded `Long` (integers) or
  // `Double` (floats); the mode only changes the >15-nibble path.
  enum NumberMode derives Discernible:
    // For >15-nibble inputs, accumulate digits in a `Bcd.Builder` and emit a
    // `Bcd` (`Array[Double]` packed via raw bits). Preserves full precision
    // via a per-number heap allocation. This is the current behavior and
    // the default.
    case Full

    // For >15-nibble inputs, drop the overflowing digits and emit the
    // truncated 15-nibble BCD accumulator as a raw `Long`. No heap
    // allocation; throughput-prioritised. The returned `Long` carries the
    // BCD-packed nibbles, not the numerically-decoded integer value, so
    // consumers under this mode should treat it as opaque.
    case Bcd

    // For >15-nibble inputs, drop the overflowing digits and emit an
    // IEEE-754 `Double` computed from the first 15 nibbles. No heap
    // allocation. Matches the default precision behavior of Jawn, Circe,
    // Jsoniter, and Jackson — useful for like-for-like throughput
    // comparisons.
    case Double

  // What a value is, in a form in which two values can be compared and hashed. JSON says what
  // a document may be written as, and not when two are the same, so there are two answers. In
  // the canonical form, a number is its value, however it was written or is held — `1`, `1.0`
  // and `1e0` are one number — and an object is its members in no order, the last of those
  // with one name: these are the values JSON Schema calls equal. In the literal form, a
  // number is what it is held as, and an object is its members in the order they are in.
  private[jacinta] enum Form derives Discernible:
    case Number(value: String)
    case Whole(value: Long)
    case Real(value: Double)
    case Decimal(digits: String)
    case Words(value: String)
    case Flag(value: Boolean)
    case Null
    case Absent
    case Items(values: List[Form])
    case Members(values: Map[String, Form])
    case Entries(names: List[String], values: List[Form])

  // A number's value, written one way: its digits without the zeros which end them, and the
  // power of ten they are multiplied by.
  private def decimal(number: java.math.BigDecimal): Form =
    Form.Number(Universal.toString(number.stripTrailingZeros.nn))

  private[jacinta] def form(ast: Ast, canonical: Boolean): Form =
    import Ast.*

    if ast.isString then Form.Words(Universal.cast[String](ast))
    else if ast.isBoolean then Form.Flag(Universal.cast[Boolean](ast))
    else if ast.isLong then
      val value = Universal.cast[Long](ast)
      if canonical then decimal(java.math.BigDecimal.valueOf(value).nn) else Form.Whole(value)
    else if ast.isDouble then
      val value = Universal.cast[Double](ast)

      if !canonical || value.nan || java.lang.Double.isInfinite(value) then Form.Real(value)
      else decimal(new java.math.BigDecimal(java.lang.Double.toString(value)))
    else if ast.isSmallBcd then
      val digits = hypotenuse.Bcd.bcdIntText(Universal.cast[Int](ast))
      if canonical then decimal(new java.math.BigDecimal(digits)) else Form.Decimal(digits)
    else if ast.isBcd then
      val digits = hypotenuse.Bcd.adopt(Universal.cast[scala.Array[Double]](ast)).text
      if canonical then decimal(new java.math.BigDecimal(digits)) else Form.Decimal(digits)
    else if ast.isNull then
      Form.Null
    else if ast.isArray then
      Form.Items:
        List.tabulate(ast.arrayLength): index => form(ast.arrayElement(index), canonical)
    else if ast.isObject then
      val size = ast.objectSize

      if canonical then
        Form.Members:
          Map.build[String, Form]: entries =>
            var index = 0

            while index < size do
              entries(ast.objectKey(index)) = form(ast.objectValue(index), true)
              index += 1
      else
        Form.Entries
          ( List.tabulate(size)(ast.objectKey(_)),
            List.tabulate(size) { index => form(ast.objectValue(index), false) } )
    else
      Form.Absent

  // Two values are the same when they are the same JSON value, whatever they were written as:
  // see `equalities.representationalJsonEquality` for the instance which tells them apart.
  given discernible: [json <: Json] => json is Discernible =
    Discernible.by[json]: json => form(json.root, true)

  // The lens and optics of a `Json`, in its companion, so that `json.lens(…)` finds them with no
  // import. Dynamic access to a `Json` is still a permission (`dynamicAccess.dynamicJson`), and
  // a field which is absent or of another kind is still an error the lens needs a tactic for.
  given lens: [name <: Label: ValueOf]
  =>  ( erased dynamical: (? >: Json) is Dynamical )
  =>  ( tactic: Tactic[Json.Error] )
  =>  ( (name is panopticon.Lens from Json onto Json)^{tactic} ) =

    panopticon.Lens
      ( _.selectField(valueOf[name]), (json, value) => json.modify(valueOf[name], value) )

  given ordinalOptical: [element] => Ordinal is panopticon.Optical from Json onto Json =
    ordinal =>
      panopticon.Optic: (origin, lambda) =>
        if origin.root.isArray then
          val n = origin.root.arrayLength

          if n <= ordinal.n0 then origin else Json.ast:
            val updated = Array.allocate[Any](n)
            var i = 0

            while i < n do
              updated(i) =
                if i == ordinal.n0
                then lambda(Json.ast(origin.root.arrayElement(i))).root
                else origin.root.arrayElement(i)

              i += 1

            Json.Ast.arr(Array.freeze(updated))
        else
          origin

  // `Each` applies the transform to every array element; `Filter` to those matching
  // its predicate. Both rebuild the array immutably and no-op on non-arrays.
  given eachOptical: panopticon.Each.type is panopticon.Optical from Json onto Json = _ =>
    panopticon.Optic: (origin, lambda) =>
      if origin.root.isArray then
        val n = origin.root.arrayLength

        Json.ast:
          val updated = Array.allocate[Any](n)
          var i = 0

          while i < n do
            updated(i) = lambda(Json.ast(origin.root.arrayElement(i))).root
            i += 1

          Json.Ast.arr(Array.freeze(updated))
      else
        origin

  given filterOptical: panopticon.Filter[Json] is panopticon.Optical from Json onto Json = filter =>
    val predicate: Json -> Boolean = filter.predicate

    panopticon.Optic: (origin, lambda) =>
      if origin.root.isArray then
        val n = origin.root.arrayLength

        Json.ast:
          val updated = Array.allocate[Any](n)
          var i = 0

          while i < n do
            val element = Json.ast(origin.root.arrayElement(i))
            updated(i) = (if predicate(element) then lambda(element) else element).root
            i += 1

          Json.Ast.arr(Array.freeze(updated))
      else
        origin

  // A value which encodes as JSON may be assigned through a lens, as `json.lens(_.age = 30)`,
  // with no conversion in scope.
  given coercible: [value: anticipation.Encodable in Json]
  =>  value is panopticon.Coercible to Json =
    _.encode

  // `import codecs.derived`: the derived codecs, even for a type with a direct instance in
  // scope. Each outranks its direct counterpart in `Json1`, and applies only where that would.
  given aggregableDerived: [value: distillate.Decodable in Json]
  =>  ( derived: Codecs.Derived, parsable: (value is Json.Parsable)^ )
  =>  ( tactic: Tactic[Parse.Error], jsonTactic: Tactic[Json.Error], tracking: PositionTracking )
  =>  ( mode: NumberMode, tuning: Json.Tuning )
  =>  ( (value in Json) is Aggregable by Data ) =

    aggregableDirect[value]

  given readableDerived: [value: distillate.Decodable in Json]
  =>  ( derived: Codecs.Derived, parsable: (value is Json.Parsable)^ )
  =>  ( tactic: Tactic[Parse.Error], jsonTactic: Tactic[Json.Error], tracking: PositionTracking )
  =>  ( mode: NumberMode, tuning: Json.Tuning )
  =>  ( Data is Readable to (value in Json) ) =

    // Sealed as `aggregableDirect` is: besides its tactics, the instance reaches `Json` through
    // this companion, whose `this` the checker cannot see is pure.
    // [sealed-capture:3] given Readable over tactic, codec-thunk seal (#2908)
    caps.unsafe.unsafeAssumePure:
      data => aggregableDirect[value].aggregate(Chain(data))

  given encodableOverDerived: [value]
  =>  ( derived: Codecs.Derived, printable: (value is Json.Printable)^ )
  =>  ( encodable: (value is anticipation.Encodable in Json)^, formatting: Json.Formatting )
  =>  ( (value is anticipation.Encodable in (Text over Json))^{encodable} ) =

    encodableOver[value]

  // `import codecs.strict`: the direct path, or a compile error, as a pair with `Json1`'s
  // `…StrictFailure` givens. These take a direct codec wherever one resolves, outranking
  // `Json1`'s direct entries only so that they outrank the failures too; the failures, above
  // `Json2`'s derived entries, report a type with no direct codec rather than letting those
  // resolve, as `codecs.direct` does.
  given aggregableStrict: [value]
  =>  ( strict: Codecs.Strict, parsable: (value is Json.Parsable)^ )
  =>  ( tactic: Tactic[Parse.Error], tracking: PositionTracking )
  =>  ( mode: NumberMode, tuning: Json.Tuning )
  =>  ( ((value in Json) is Aggregable by Data)^{parsable, tactic} ) =

    aggregableParsed[value]

  given encodableOverStrict: [value]
  =>  ( strict: Codecs.Strict, printable: (value is Json.Printable)^ )
  =>  ( encodable: (value is anticipation.Encodable in Json)^, formatting: Json.Formatting )
  =>  ( (value is anticipation.Encodable in (Text over Json))^{printable, encodable} ) =

    encodableOverPrinted[value]

  // Controls how a `Json` value is serialized. `indent` is the whitespace unit per nesting level;
  // `Unset` (the default) produces minimal, single-line JSON. `trailingNewline` appends a final
  // newline. Bundled as `formatting.compactJsonFormatting` / `formatting.indentedJsonFormatting`.
  object Formatting:
    def apply(indent: Optional[Text], trailingNewline: Boolean): Formatting =
      Basic(indent, trailingNewline)

    private case class Basic(indent: Optional[Text], trailingNewline: Boolean) extends Formatting

  trait Formatting extends zephyrine.Formatting:
    def indent: Optional[Text]
    def trailingNewline: Boolean

  type JsonString  = String
  type JsonNumber  = Long | Double | Bcd | Int
  type JsonBoolean = Boolean
  // A distinct sentinel for a JSON `null` value, kept disjoint from the null-backed
  // `Unset` (absent): both would otherwise be the JVM `null` and collide in `Ast`.
  case object JsonNull
  type JsonNull    = JsonNull.type
  type JsonObject  = Array[Any]^{}
  // The frozen forms are enumerated: `Array` is invariant, so `Array[Long]^{}` does not
  // subsume into `Array[Any]^{}`.
  type JsonArray   = Array[Any]^{} | Array[Long]^{} | Array[Int]^{}

  object Encodable:
    def apply[value](shape0: () => Morphology)(lambda: (value -> Json)^)
    :   ((value is Json.Encodable)^{shape0, lambda}) =

      // An honest capability: the instance retains the encode lambda and the shape
      // thunk, which may capture the resolution-scoped tactics of field/element
      // codecs (every given that includes a tactic is a capability; Jon,
      // 2026-07-13). The shape is an EXPLICIT thunk — nameable in the capture set,
      // unlike a by-name — so pure call sites yield pure instances, and deferral
      // (which recursive derivation depends on) is the caller's one-liner.
      new Json.Encodable:
        type Self = value
        def encoded(value: value): Json = lambda(value)
        def shape(): Morphology = shape0()

  // A JSON encoder that also carries the format-neutral `Morphology` describing exactly
  // what it produces. Making the shape travel *with* the codec is what lets a fused
  // `Encodable & Schematic` (built by `jsonSchematics.encodable`) be coherent by
  // construction — the shape is never resolved independently of the codec, so a
  // gated or `… in Text`-branch encoder always pairs with its own matching shape.
  // The `Morphology` is reified into a concrete `JsonSchema` downstream (in the schema
  // module), so the codec — and `jacinta.core` — need not know `JsonSchema` at all.
  // It is deliberately *not* `Schematic` (that subtyping is what caused the earlier
  // resolution ambiguity); it merely *has* a `shape()`.
  trait Encodable extends anticipation.Encodable:
    type Form = Json
    def shape(): Morphology

  object Decodable:
    def apply[value](shape0: => Morphology)(decoder: (value is distillate.Decodable in Json)^)
    :   ((value is Json.Decodable)^{decoder}) =

      // Same shape-thunk laundering as `Encodable.apply`; see the comment there.
      // [by-name-capture] by-name shape0 laundered to pure thunk
      val shape1: () -> Morphology = caps.unsafe.unsafeAssumePure: () => shape0

      new Json.Decodable:
        type Self = value
        def decoded(json: Json): value = decoder.decoded(json)
        def shape(): Morphology = shape1()

    // The derived product decoder's engine, as `Parsable.product` is the derived product
    // parser's. `table` yields, per field, its label, its wire key, its decoder and its
    // declared default: everything about the type that does not depend on the value being
    // decoded. It is run once, on the first decode or the first `shape()` — never at
    // derivation, when a recursive type's sibling instances are still being initialized. The
    // decode loop lives here, in an ordinary method body, so a derivation expands to one small
    // traversal, and no decoder, default or key is ever rebuilt for a record.
    //
    // A class to extend, not a method taking a thunk: the field decoders are resolved inside
    // `table`, and under capture checking a nested by-name codec (`optional` of a `List` of
    // `Text`) is rejected inside a function literal passed as an argument, where its capture
    // set is estimated before the decoders' tactic is seen, but accepted in a method body.
    abstract class Product[derivation](make: Array[Any]^{} -> derivation)
      ( using foci: Foci[Json.Focus], tactic: Tactic[Json.Error] )
    extends Json.Decodable:
      type Self = derivation

      protected def table(): Array[(Text, String, Json.Decodable, Default[Any])]^{}

      private lazy val fields: Array[(Text, String, Json.Decodable, Default[Any])]^{} =
        table()

      private lazy val keys: Array[String]^{} = fields.remap(_(1))

      // The object `Morphology` is built from the *field decoders'* own shapes, so it
      // describes exactly what this decoder reads (a `… in Text`-branch field contributes a
      // string shape, not its derived object shape), keeping a fused `Decodable & Schematic`
      // coherent.
      def shape(): Morphology =
        val entries: List[(Text, Morphology)] =
          fields.map { (label, _, decoder, _) => (label, decoder.shape()) }.to[List]

        Morphology.Obj
          ( entries, entries.sweep { case (label, shape) if !shape.optional => label } )

      // Whether the object's keys are exactly the fields' keys, in the order the fields are
      // declared, which is how an encoder writes them. The keys of one type are distinct, so
      // such an object has no duplicate key either, and field `index` is at position `index`.
      // Reference equality first: short keys come out of the tokenizer's intern cache.
      private def aligned(root: Json.Ast): Boolean =
        val named = keys

        named.spot: index =>
          val key = root.objectKey(index.n0)
          val name = named(index)
          !(Universal.eq(key, name) || key == name)

        . absent

      // The field a key names, or -1: the field after the one the key before it named, if
      // that is the one, so that an object which only omits fields, or adds keys, is matched
      // in one pass; and any other by a scan, by reference and then by value.
      private def slot(key: String, expected: Int): Int =
        val named = keys

        val same = named.at(expected.z).lay(false): name => Universal.eq(name, key) || name == key

        if same
        then expected
        else
          val identical = named.spot: index => Universal.eq(named(index), key)
          identical.or(named.spot { index => named(index) == key }).lay(-1)(_.n0)

      // One more than the position in the object of each field's value, or zero for a field
      // with no key there. The object's keys are taken in order, so the last of a duplicated
      // key is the one which stays. The loop is over the object's pairs, which have no
      // confined index, and writes to a field's slot, which `slot` has found among the fields.
      private def positions(root: Json.Ast, size: Int): Array[Int]^{} =
        val found = Array.allocate[Int](keys.length)
        var position = 0
        var expected = 0

        while position < size do
          val field = slot(root.objectKey(position), expected)

          if field >= 0 then
            found(field) = position + 1
            expected = field + 1

          position += 1

        Array.freeze(found)

      // A field whose key is absent takes its declared default, evaluated only now; with
      // none, its decoder is handed an absent value, and answers for it: an `Optional` reads
      // `Unset`, and anything else raises `Absent`.
      private def decodeField
        ( entry: (Text, String, Json.Decodable, Default[Any]), root: Json.Ast, position: Int )
      :   Any =

        if position >= 0 then entry(2).decoded(new Json(root.objectValue(position)))
        else
          val fallback = Universal.cast[Optional[Any]](entry(3)())
          if fallback.present then fallback else entry(2).decoded(new Json(Json.Ast(Unset)))

      def decoded(json: Json): derivation =
        val entries = fields
        val root = json.root
        val size = root.objectSize

        val places: Optional[Array[Int]^{}] =
          if size == entries.length && aligned(root) then Unset else positions(root, size)

        val values = Array.allocate[Any](entries.length)

        // With the inert default `Foci`, wrapping each field in a `focus` would observably do
        // nothing, so a fail-fast decode skips it: the first error escapes through the
        // tactic. An accruing decode marks a field failed if decoding it registered any
        // focus (the field decoders capture the resolution-scoped tactic, so a venture
        // cannot be interposed here; the foci delta detects the same thing), and constructs
        // the product only when every field is clean, so user code in a constructor never
        // sees a garbage value. On a failure the returned value is never used: this decode's
        // own caller sees its focus delta (or, at top level, the tracking scope is tainted),
        // and the fields after it keep accruing in the meantime.
        val focused = foci.active
        var failed = false

        entries.iterate: index =>
          val entry = entries(index)

          // `places` has a slot for each field, as `entries` has, and `index` is one of them.
          val position = places.lay(index.n0)(_.readUnchecked(index.n0) - 1)

          if !focused then values(index.n0) = decodeField(entry, root, position)
          else
            focus(Json.Parsable.descend(prior, entry(1).tt)):
              val before = foci.length
              values(index.n0) = decodeField(entry, root, position)
              if foci.length > before then failed = true

        if failed then Universal.cast[derivation](null) else make(Array.freeze(values))

  // The decoding counterpart of `Json.Encodable`: a `Decodable in Json` that also
  // carries the `Morphology` of exactly what it reads, so `jsonSchematics.decodable` and
  // `verify` get a schema that is guaranteed coherent with the decoder.
  trait Decodable extends distillate.Decodable:
    type Form = Json
    def shape(): Morphology

  // The parser a type generated once, into its companion, with `derives Json.Direct`, and the
  // printer likewise.
  object Printable extends Printable2:
    // The base of generated printers, as `Parsable.Direct` is of generated parsers: generated
    // code is capture-erased, so the body receives the writer as a neutral carrier.
    abstract class Direct[value] extends Json.Printable:
      type Self = value

      protected def writeCarrier(value: value, out: AnyRef): Unit

      def write(value: value, out: Json.Ast.Out^): Unit =
        writeCarrier(value, Universal.cast[AnyRef](out))

    // The bridge from the AST world: the value's tree, encoded and written compactly in place.
    def fromEncodable[value](encodable: (value is anticipation.Encodable in Json)^)
    :   ((value is Json.Printable)^{encodable}) =

      new Json.Printable:
        type Self = value

        def write(value: value, out: Json.Ast.Out^): Unit =
          Json.Ast.write(out, compact, encodable.encode(value).root)

    given declared: [value] => (direct: Json.Direct[value]) => value is Json.Printable =
      direct.printable

    private val compact: Json.Formatting = Json.Formatting(Unset, trailingNewline = false)

    // A value's compact JSON text through its `Printable`, whole.
    def print[value](value: value)(using printable: (value is Json.Printable)^): Text =
      Producer.collect[Text](): producer => printable.write(value, Json.Ast.Textual(producer))

    // The same text in blocks of the `Buffering` capacity, each handed to `deliver` as it fills,
    // so no text of the whole value is built.
    def emit[value](value: value, deliver: Text => Unit)
      ( using printable: (value is Json.Printable)^, buffering: Buffering )
    :   Unit =

      Producer.sink[Text](deliver): producer => printable.write(value, Json.Ast.Textual(producer))

    // The writers generated printers call: the writer travels as a neutral carrier, and is
    // reasserted here, at the audited point. Public because generated printers are spliced
    // into user modules.
    private inline def of(out: AnyRef): Json.Ast.Out^ = Universal.cast[Json.Ast.Out^](out)

    def writeAscii(out: AnyRef, value: String): Unit = of(out).ascii(value)
    def writeString(out: AnyRef, value: String): Unit = of(out).string(value)
    def writeLong(out: AnyRef, value: Long): Unit = of(out).long(value)
    def writeDouble(out: AnyRef, value: Double): Unit = of(out).ascii(Text(value).s)
    def writeAst(out: AnyRef, value: Json.Ast): Unit = Json.Ast.write(of(out), compact, value)

    def writeBoolean(out: AnyRef, value: Boolean): Unit =
      of(out).ascii(if value then "true" else "false")

    // Whether a field's encoded tree is written at all: the derived encoding leaves out a
    // field whose encoding is absent.
    def present(value: Json.Ast): Boolean = !value.isAbsent

    // The call point for a nominal `Printable` in a field position of a generated printer (a
    // recursive record's own instance, or a hand-written one).
    def writeField[value](printable: AnyRef, value: value, out: AnyRef): Unit =
      Universal.cast[value is Json.Printable](printable).write(value, of(out))

  // The direct-printing counterpart of `Json.Encodable`: writes a value's compact JSON text
  // straight into a writer, with no tree built. It is reached through `in[Text over Json]` and
  // `in[Data over Json]`, and its surface is explicit instances, `Inlinable.printable`,
  // `derives Json.Direct` and `import codecs.direct`.
  trait Printable extends Typeclass:
    def write(value: Self, out: Json.Ast.Out^): Unit

  // `import codecs.direct`: a generated parser and printer for every record, expanded where
  // each is needed. A type that is not a record fails `Generates`, and so takes the derived
  // path. Below the companions' `declared` instances, so a type that derives `Json.Direct`
  // uses the codec it generated once.
  trait Parsable2:
    inline given generated: [value]
    =>  ( mode: Codecs.Direct, generates: Inlinable.Generates[value] )
    =>  ( value is Json.Parsable ) =

      ${jacinta.inlining.inlinableParsable[value]}

  trait Printable2:
    inline given generated: [value]
    =>  ( mode: Codecs.Direct, generates: Inlinable.Generates[value] )
    =>  ( value is Json.Printable ) =

      ${jacinta.inlining.inlinablePrintable[value]}

  // The `derives` carrier for a generated codec: `case class Play(…) derives Json.Direct`
  // generates `Play`'s parser and printer once, into its companion. (A `Self`-typed typeclass
  // has no type parameters, so it cannot appear in a `derives` clause itself.)
  object Direct:
    inline def derived[value]: Direct[value] =
      Direct(Inlinable.parsable[value], Inlinable.printable[value])

  final class Direct[value]
    ( val parsable: value is Json.Parsable, val printable: value is Json.Printable )

  object Parsable extends Parsable2:
    given declared: [value] => (direct: Json.Direct[value]) => value is Json.Parsable =
      direct.parsable

    // The base of generated parsers: generated code is capture-erased, so
    // the body receives the reader as a neutral carrier, and the capability
    // is asserted here at the rim — the audited point — like the reader's
    // own accessors. (A generated override of `parse` itself would narrow
    // the trait's `Reader^` parameter to a pure type, which capture
    // checking rejects at the instantiation site.)
    abstract class Direct[value] extends Json.Parsable:
      type Self = value

      def shape(): Morphology = Morphology.Any

      protected def parseCarrier(reader: AnyRef): value

      def parse(reader: Json.Reader^): value = parseCarrier(Universal.cast[AnyRef](reader))

    // The call points for a nominal `Parsing` instance in a field position
    // of a *generated* parser (a recursive record's own `Parsable`, a
    // hand-written one, or the `Json.Field` fallback chain). Both travel as
    // neutral carriers — generated code is capture-erased — and the
    // capability is reasserted here, at the audited point.
    def parseField[value](parsing: AnyRef, reader: AnyRef): value =
      Universal.cast[value is Json.Parsing](parsing).parse(Universal.cast[Json.Reader^](reader))

    def absentField[value](parsing: AnyRef)(using Tactic[Json.Error]): value =
      Universal.cast[value is Json.Parsing](parsing).absent()

    def apply[value](shape0: => Morphology)(parser: (reader: Json.Reader^) => value)
    :   ((value is Json.Parsable)^{parser}) =

      // Same shape-thunk laundering as `Encodable.apply`; see the comment there.
      // [by-name-capture] by-name shape0 laundered to pure thunk
      val shape1: () -> Morphology = caps.unsafe.unsafeAssumePure: () => shape0

      new Json.Parsable:
        type Self = value
        def parse(reader: Json.Reader^): value = parser(reader)
        def shape(): Morphology = shape1()

    // The universal bridge from the AST world: parse one whole value into a
    // `Json` and decode it. Field types with only a `Decodable in Json` keep
    // working through this, and it is the user's one-line escape hatch when a
    // custom decoder must beat a derived direct parser.
    def fromDecodable[value](decodable: (value is Json.Decodable)^)
    :   ((value is Json.Parsable)^{decodable}) =

      new Json.Parsable:
        type Self = value
        def parse(reader: Json.Reader^): value = decodable.decoded(reader.value())
        def shape(): Morphology = decodable.shape()

        override def absent()(using Tactic[Json.Error]): value =
          decodable.decoded(Json.ast(Json.Ast(Unset)))

    // The one-line opt-in to direct parsing for a structural type:
    // `given MyType is Json.Parsable = Json.Parsable.derived` — a
    // Wisteria-derived direct parser, wrapped as a *nominal* `Parsable` so
    // it participates in the read trigger. Deliberately a method, not a
    // blanket given: a type parses directly only once it has opted in.
    inline def derived[value](using Reflection[value]): value is Json.Parsable =
      fromField(ParsableDerivation.derivedOne[value])

    // Generates a monomorphic parser at compile time — the staged
    // counterpart of `derived`, with identical semantics but no interpretive
    // machinery at runtime. A case class parses through typed local slots
    // and packed-literal key dispatch; a sealed sum (whose `Discriminable`
    // must be a field-discriminated shape, like `jsonByKindDiscriminable`)
    // dispatches its scan-ahead tag through a monomorphic comparison chain
    // into per-variant `Json.Field` instances. Method-local classes,
    // curried case classes, singleton variants and generic sums stay on
    // `derived`.
    inline def staged[value]: value is Json.Parsable = summonFrom:
      case given SumReflection[`value`] => stagedSum[value]
      case _                            => stagedProduct[value]

    private inline def stagedProduct[value]: value is Json.Parsable =
      ${jacinta.internal.stagedParsable[value]('{relabelling[value, Json]})}

    private inline def stagedSum[value]: value is Json.Parsable =
      ${jacinta.internal.stagedSum[value]('{variantRelabelling[value, Json]})}

    // The scan-ahead tag field of a field-discriminated sum, for staged
    // parsers, which dispatch on it monomorphically. The other shapes have
    // no equivalent single step, so a staged sum whose `Discriminable` is
    // not a `DiscriminantField` fails fast at instance construction. Public
    // because staged parsers are generated into user modules.
    def discriminantField(discriminable: Discriminable in Json): Text =
      discriminable match
        case fielded: Json.DiscriminantField[?] => fielded.field

        case other =>
          panic
            ( m"""
                staged sum parsing requires a field-discriminated sum (a `DiscriminantField`
                `Discriminable`, like `jsonByKindDiscriminable`); other shapes use
                `Json.Parsable.derived`
              """ )

    def fromField[value](field0: (value is Json.Parsing)^)
    :   ((value is Json.Parsable)^{field0}) =

      new Json.Parsable:
        type Self = value
        def parse(reader: Json.Reader^): value = field0.parse(reader)
        def shape(): Morphology = field0.shape()
        override def absent()(using Tactic[Json.Error]): value = field0.absent()

    // Shared element-wise implementations, used by the nominal
    // `Json.Parsable` givens (elements must themselves be nominally
    // `Parsable`, so the read trigger stays opt-in) and by the `Field`
    // givens above (elements resolve through the fallback chain). Each is
    // sealed per the codec-thunk pattern: a by-name parameter cannot be
    // named in a capture set (see `Json2.optional`).
    def optionality[inner <: value, value >: Unset.type]
      ( field: => (inner is Json.Parsing)^ )
      ( using absence: distillate.Decodable.Absence in Json,
              nullity: distillate.Decodable.Nullity in Json,
              fault:   distillate.Decodable.Fault in Json,
              tactic:  Tactic[Json.Error] )
    :   value is Json.Parsable =

      // [by-name-capture] parsable captures by-name field parser
      caps.unsafe.unsafeAssumePure:
        new Json.Parsable:
          type Self = value
          // Evaluated once, as in `iterable`.
          private lazy val parser = field
          def shape(): Morphology = Morphology.Opt(parser.shape())

          // A wire `null` reads as `Unset`, and so does an absent key: both mean "no value",
          // exactly as the AST decoder's `optional`; the `optionalityOptions` policies vary
          // either. A strict null is left for the field's own parser to reject.
          def parse(reader: Json.Reader^): value =
            if reader.hasNull && !nullity.strict then
              reader.nullValue()
              Unset
            else if Json.Parsable.mismatched(fault, parser, reader) then
              reader.skipValue()
              Unset
            else
              parser.parse(reader)

          override def absent()(using Tactic[Json.Error]): value =
            if absence.strict then abort(Json.Error(Reason.Absent)) else Unset

    def boxed[value](field: => (value is Json.Parsing)^)
      ( using absence: distillate.Decodable.Absence in Json,
              nullity: distillate.Decodable.Nullity in Json,
              fault:   distillate.Decodable.Fault in Json,
              tactic:  Tactic[Json.Error] )
    :   Option[value] is Json.Parsable =

      // [by-name-capture] parsable captures by-name field parser
      caps.unsafe.unsafeAssumePure:
        new Json.Parsable:
          type Self = Option[value]
          // Evaluated once, as in `iterable`.
          private lazy val parser = field
          def shape(): Morphology = Morphology.Opt(parser.shape())

          // As `optionality`, yielding `None`: an absent key or a wire `null` is `None` unless
          // the policy is strict, and a value of the wrong kind is `None` under lenient faults.
          def parse(reader: Json.Reader^): Option[value] =
            if reader.hasNull && !nullity.strict then
              reader.nullValue()
              None
            else if Json.Parsable.mismatched(fault, parser, reader) then
              reader.skipValue()
              None
            else
              Some(parser.parse(reader))

          override def absent()(using Tactic[Json.Error]): Option[value] =
            if absence.strict then abort(Json.Error(Reason.Absent)) else None

    // Whether, under lenient faults, the next value on the wire is of a different kind from
    // the one `field` reads, so the wrapper may skip it whole and yield its absent value. Only
    // a kind mismatch can be tolerated: a value that fails *within* its kind (a number too
    // large for an `Int`, say) has already been partly consumed, and the stream cannot be
    // resynchronized, so it still raises. A field whose shape admits several kinds (`Any`, a
    // disjunction) is never skipped.
    private[jacinta] def mismatched
      ( fault: distillate.Decodable.Fault in Json, field: Json.Parsing^, reader: Json.Reader^ )
    :   Boolean =

      !fault.strict && Json.primitiveOf(field.shape()).let: expected =>
        reader.primitive.let(_.ordinal != expected.ordinal).or(false)

      . or(false)

    def iterable[collection[_], element]
      ( field: => (element is Json.Parsing)^ )
      ( using factory: Factory[element, collection[element]],
              tactic:  Tactic[Json.Error],
              foci:    Foci[Json.Focus] )
    :   collection[element] is Json.Parsable =

      // [by-name-capture] parsable captures by-name field parser
      caps.unsafe.unsafeAssumePure:
        new Json.Parsable:
          type Self = collection[element]

          // The by-name parser, evaluated once. Left by-name, every element re-evaluates it — and
          // when it is an inline derivation, that rebuilds the whole derived parser per element.
          // Lazy, so a recursive type's parser is still resolved only at its first use.
          private lazy val parser = field

          def shape(): Morphology = Morphology.Arr(parser.shape())

          def parse(reader: Json.Reader^): collection[element] =
            val builder = factory.newBuilder
            // See the derived product parser: skip inert focus wrapping.
            val focused = foci.active
            reader.openArray()
            var index = 0

            while reader.element() do
              builder +=
                ( if focused
                  then focus(descend(prior, index.show))(parser.parse(reader))
                  else parser.parse(reader) )

              index += 1

            builder.result()

    def dictionary[key: {distillate.Decodable in Text, Discernible}, element]
      ( field: => (element is Json.Parsing)^ )
      ( using tactic: Tactic[Json.Error] )
    :   Map[key, element] is Json.Parsable =

      // [by-name-capture] parsable captures by-name field parser
      caps.unsafe.unsafeAssumePure:
        new Json.Parsable:
          type Self = Map[key, element]
          // Evaluated once, as in `iterable`.
          private lazy val parser = field
          def shape(): Morphology = Morphology.Dict(Morphology.Str, parser.shape())

          def parse(reader: Json.Reader^): Map[key, element] =
            reader.openObject()

            Map.build[key, element]: entries =>
              var name: String | Null = reader.keyName()

              while name != null do
                entries(name.nn.tt.as[key]) = parser.parse(reader)
                name = reader.keyName()

    // Support points for staged parsers, which are generated into user
    // modules and so may only reference public members.

    // The wire keys of a product's fields, `@name` renames applied.
    def wireKeys(names: Array[String]^{}, renames: Map[Text, Text]): Array[String]^{} =
      names.remap: name => renames(name.tt).or(name.tt).s

    // A required field whose key was absent from the object.
    def missing[value]()(using Tactic[Json.Error]): value = abort(Json.Error(Reason.Absent))

    // Focus bookkeeping for one field read, compiled away when the ambient
    // `Foci` is the inert default — the same short-circuit as the derived
    // parser's loop.
    inline def focusing[result](foci: Foci[Json.Focus], key: Text)(inline block: => result)
    :   result =

      if foci.active then focus(using foci)(descend(prior, key))(block) else block

    // The prior focus's pointer, extended by one step. Called inside
    // `focus`'s transform context, so it only runs at error-registration
    // time — the success path pays nothing.
    private[jacinta] def descend(base0: Optional[Json.Focus], key: Text): Json.Focus =
      val base = base0.let(_.pointer).or(JsonPointer())

      val pointer =
        JsonPointer
          ( Path[JsonPointer, JsonPointer.type, Tuple]
              ( base.path.root, (base.path.descent :+ key).to(List) ) )

      Json.Focus(pointer)

    // Wire kinds of the builtin primitive instances, so the derived product
    // parser can read them with a direct call on the reader instead of three
    // megamorphic hops (adapter, instance, lambda). Each case mirrors the
    // corresponding singleton's lambda exactly.
    private[jacinta] inline final val KindOther = 0
    private[jacinta] inline final val KindInt = 1
    private[jacinta] inline final val KindLong = 2
    private[jacinta] inline final val KindDouble = 3
    private[jacinta] inline final val KindFloat = 4
    private[jacinta] inline final val KindText = 5
    private[jacinta] inline final val KindString = 6
    private[jacinta] inline final val KindBoolean = 7

    private[jacinta] def kindOf(parsing: Json.Parsing): Byte =
      val actual = parsing match
        case adapter: Json.Field.Adapter[?] => adapter.source
        case other                          => other

      if Universal.eq(actual, Json.intParsable) then KindInt
      else if Universal.eq(actual, Json.longParsable) then KindLong
      else if Universal.eq(actual, Json.doubleParsable) then KindDouble
      else if Universal.eq(actual, Json.floatParsable) then KindFloat
      else if Universal.eq(actual, Json.textParsable) then KindText
      else if Universal.eq(actual, Json.stringParsable) then KindString
      else if Universal.eq(actual, Json.booleanParsable) then KindBoolean
      else KindOther

    // Sentinel for the derived product parser's value buffer: a slot still
    // `AbsentSlot` after the key loop had no key on the wire (`null`-checking
    // would be unsound — `Optional` fields legitimately store a null-backed
    // `Unset`, and a bitmask would cap the field count).
    private[jacinta] val AbsentSlot: AnyRef = new Object

    // Positional construction through the threaded `Mirror`, from the value
    // buffer the parse loop filled. `fromProduct` is the only construction
    // form that works for method-local and object-nested case classes; see
    // the note on `ProductDerivation.build`.
    def assemble[derivation <: Product]
      ( reflection: ProductReflection[derivation], values: Array[Any]^{} )
    :   derivation =

      reflection.fromProduct(ArrayProduct(values))

    private final class ArrayProduct(values: Array[Any]^{}) extends Product:
      def canEqual(that: Any): Boolean = true
      def productArity: Int = values.length
      def productElement(index: Int): Any = values.readUnchecked(index)

    // The derived product parser's engine. `fields0` is an explicit thunk
    // (nameable in the capture set, unlike a by-name) evaluated lazily, so
    // recursive derivation can defer sibling resolution; it yields, per
    // field, the wire key, the field's parser and its declared default (or
    // `Unset`). The parse loop lives here, in an ordinary method body —
    // no Wisteria per-field lambda ever closes over the reader, which is
    // what lets the whole construction respect the checker.
    def product[derivation]
      ( fields0: () => Array[(String, Json.Parsing, Any)]^{},
        make:    Array[Any]^{} -> derivation )
      ( using foci: Foci[Json.Focus], tactic: Tactic[Json.Error] )
    :   ((derivation is Json.Field)^{fields0, tactic}) =

      new Json.Field:
        type Self = derivation

        private lazy val fields: Array[(String, Json.Parsing, Any)]^{} = fields0()
        private lazy val keys: Array[String]^{} = fields.remap(_(0))
        private lazy val table: Json.KeyTable = Json.KeyTable(keys)
        private lazy val kinds: Array[Byte]^{} = fields.remap: field => kindOf(field(1))

        def shape(): Morphology =
          val entries: List[(Text, Morphology)] =
            fields.map { (key, parser, _) => (key.tt, parser.shape()) }.to[List]

          Morphology.Obj
            ( entries, entries.sweep { case (key, shape) if !shape.optional => key } )

        // Reference equality first: object keys of up to 16 bytes come out
        // of the tokenizer's per-thread intern cache, so a steady-state
        // lookup is a scan of pointer compares. The `equals` pass covers
        // cache evictions, longer keys and escaped keys.
        private def indexOf(key: String): Int =
          val named = keys
          val identical = named.spot: index => Universal.eq(named(index), key)

          val found =
            identical.or(named.spot{ index => named(index) == key })

          found.lay(-1): ordinal => ordinal.n0

        def parse(reader: Json.Reader^): derivation =
          val entries = fields
          val count = entries.length
          val values = Array.allocate[Any](count)
          var index = 0

          while index < count do
            values(index) = AbsentSlot
            index += 1

          // With the inert default `Foci`, per-field `focus` wrapping (a
          // try/finally and two closures per field) would observably do
          // nothing, so the hot loop skips it.
          val focused = foci.active

          // The kinds are a lazy value, read once here and not once for each field: a read of
          // one checks whether it has been initialized.
          val fieldKinds = kinds

          reader.openObject()
          // Each key is expected to be the one declared after the last which was found.
          var expected = 0
          var found = reader.keyIndex(table, expected)

          while found != Json.KeyTable.End do
            if found < 0 then reader.skipValue()
            else values(found) =
              if focused
              then
                focus(descend(prior, keys.readUnchecked(found).tt))
                  ( entries.readUnchecked(found)(1).parse(reader) )
              else
                (fieldKinds.readUnchecked(found): @scala.annotation.switch) match
                  case KindInt     => reader.long().toInt
                  case KindLong    => reader.long()
                  case KindDouble  => reader.double()
                  case KindFloat   => reader.double().toFloat
                  case KindText    => reader.string()
                  case KindString  => reader.string().s
                  case KindBoolean => reader.boolean()
                  case _           => entries.readUnchecked(found)(1).parse(reader)

            if found >= 0 then expected = found + 1
            found = reader.keyIndex(table, expected)

          index = 0
          var failed = false

          while index < count do
            if Universal.eq(Universal.cast[AnyRef](values.readUnchecked(index)), AbsentSlot) then
              val fallback = Universal.cast[Optional[Any]](entries.readUnchecked(index)(2))

              if fallback.present then values(index) = fallback
              else if focused then
                // Unlike the mid-loop parse (where a token-level mismatch must stay fail-fast —
                // the stream cannot be resynchronized), absent keys are only discovered here,
                // after the object is fully consumed, so EVERY missing field can accrue: the
                // venture delimits `absent()`'s abort (the `Tactic` is a call-time parameter,
                // not resolution-captured), records it at this field's focus, and continues.
                focus(descend(prior, keys.readUnchecked(index).tt)):
                  val ventured = venture(entries.readUnchecked(index)(1).absent())
                  if ventured.ready then values(index) = ventured.vouch else failed = true
              else
                values(index) = entries.readUnchecked(index)(1).absent()

            index += 1

          // Construction is gated on a full set of clean slots, so user constructor code never
          // sees a garbage value; on failure the returned value is never used (the caller's
          // tracking scope is tainted by the errors recorded above).
          if failed then Universal.cast[derivation](null) else make(Array.freeze(values))

  // The direct-parsing counterpart of `Json.Decodable`: consumes JSON tokens
  // from a `Json.Reader` instead of walking a materialized `Json`, so
  // `read[value in Json]` can instantiate values without building the AST.
  // Carries the same `Morphology` so a direct parser stays coherent with the
  // schema machinery. `Parsable` is the opt-in surface: explicit instances,
  // `Json.Parsable.derived`, and the read trigger. It has no blanket
  // fallback given, so no read changes behavior until a type opts in; the
  // fallback belongs to its operational sibling, `Json.Field`.
  trait Parsable extends Parsing

  // The shared substance of `Json.Parsable` and `Json.Field`. The two
  // subtraits add nothing: they exist so that neither is a subtype of the
  // other. A subtype relation in either direction would make one family's
  // givens candidates for the other's queries — nominal instances would
  // clash ambiguously with the field fallback, and Wisteria's codec probe
  // would find a generic type's own `Parsable` given while deriving it, a
  // lazy-val self-reference.
  trait Parsing extends distillate.Parsable:
    type Transport = Json
    type Reader = Json.Reader
    def shape(): Morphology

    // What a field of this type yields when its key is absent from the
    // object: an error unless overridden (`Unset` for `Optional`s, `None`
    // for `Option`s; the bridge delegates to its decoder). A wire `null` is
    // never routed here: the parse method consumes it itself.
    def absent()(using Tactic[Json.Error]): Self = abort(Json.Error(Reason.Absent))

  object KeyTable:
    inline final val Unknown = -1
    inline final val End = -2

    // Fibonacci hashing multiplier (2^64 / phi), spreading low-byte entropy
    // across the sign-discarded upper bits of the product.
    private[jacinta] inline final val Scramble = -7046029254386353131L

    def apply(keys: Array[String]^{}): KeyTable =
      val count = keys.length
      val lows = Array.allocate[Long](count)
      val highs = Array.allocate[Long](count)
      val packable = Array.allocate[Boolean](count)

      // What follows a key's opening quote when nothing separates the key from its colon: the
      // key, its closing quote and the colon, as two words and the masks of the bytes of each
      // which belong to it, with the count of those bytes, which is 0 for a key that cannot be
      // packed. A parser which expects a key reads two words there and knows at once whether
      // it has found it (`Parser.directKeyGuess`).
      val guessLows = Array.allocate[Long](count)
      val guessHighs = Array.allocate[Long](count)
      val guessLowMasks = Array.allocate[Long](count)
      val guessHighMasks = Array.allocate[Long](count)
      val guessSizes = Array.allocate[Int](count)
      var index = 0

      while index < count do
        val key = keys.readUnchecked(index)
        val length = key.length
        var fits = length > 0 && length <= 16
        var position = 0

        while fits && position < length do
          val char = key.charAt(position)
          if char < ' ' || char >= 127 then fits = false
          position += 1

        if fits then
          var low = 0L
          var high = 0L
          position = 0

          while position < length do
            val byte = key.charAt(position).toLong & 0xFF

            if position < 8 then low |= byte << (position*8) else high |= byte << ((position - 8)*8)

            position += 1

          lows(index) = low
          highs(index) = high
          packable(index) = true

          // The quote and the colon follow the key; a byte beyond the sixteenth is compared
          // by itself.
          val size = length + 2

          if length < 8 then low |= 0x22L << (length*8)
          else if length < 16 then high |= 0x22L << ((length - 8)*8)

          if length < 7 then low |= 0x3AL << ((length + 1)*8)
          else if length < 15 then high |= 0x3AL << ((length - 7)*8)

          guessLows(index) = low
          guessHighs(index) = high
          guessLowMasks(index) = if size >= 8 then -1L else (1L << (size*8)) - 1

          guessHighMasks(index) =
            if size <= 8 then 0L else if size >= 16 then -1L else (1L << ((size - 8)*8)) - 1

          guessSizes(index) = size

        index += 1

      val lowsFrozen = Array.freeze(lows)
      val highsFrozen = Array.freeze(highs)
      val packableFrozen = Array.freeze(packable)

      // Direct-mapped hash over the packed forms: capacity is the smallest
      // power of two holding all keys at load factor <= 1/2, retried at
      // double the size when two keys collide. Lookups are then one
      // multiply-shift and one slot probe. `slots.readUnchecked(slot)` holds the key's
      // index + 1 (0 = empty). Degenerates to `capacity = 0` (linear scan)
      // only if collisions persist at 4x — practically never for the small,
      // distinct key sets of a case class. Each attempt's buffer is local to
      // its `probe` frame (a `var` cannot hold an exclusive buffer), frozen
      // on success; recursion depth is the number of retries.
      def probe(capacity: Int): Optional[(Array[Int]^{}, Int)] =
        if capacity > count*16 then Unset else
          val attempt = Array.allocate[Int](capacity)
          var clash = false
          var probeIndex = 0

          while probeIndex < count && !clash do
            if packableFrozen.readUnchecked(probeIndex) then
              val slot =
                (((lowsFrozen.readUnchecked(probeIndex)*KeyTable.Scramble) ^
                  highsFrozen.readUnchecked(probeIndex)).toInt & (capacity - 1)).abs

              if attempt.readUnchecked(slot) == 0 then attempt.raw(slot) = probeIndex + 1
              else clash = true

            probeIndex += 1

          if clash then probe(capacity*2) else (Array.freeze(attempt), capacity)

      val table = probe(Integer.highestOneBit(count.max(1))*4)

      new KeyTable
        ( keys,
          lowsFrozen,
          highsFrozen,
          packableFrozen,
          table.lay(Array.freeze(Array.allocate[Int](0)))(_(0)),
          table.lay(0)(_(1)),
          Array.freeze(guessLows),
          Array.freeze(guessHighs),
          Array.freeze(guessLowMasks),
          Array.freeze(guessHighMasks),
          Array.freeze(guessSizes) )

  // Precomputed packed-byte forms of a fixed key set (a derived product's
  // wire keys): matching a wire key against the table needs no `String`
  // materialization, no intern-cache probe and no equality scan — a
  // multiply-shift hash into a direct-mapped slot table, then two `Long`
  // compares, against bytes packed straight from the input window. Only
  // non-empty ASCII keys of up to 16 bytes pack (the same packing as the
  // tokenizer's intern cache); any other key, or any wire key the fast scan
  // cannot handle, falls back to string comparison.
  final class KeyTable private
    ( keys:     Array[String]^{},
      lows:     Array[Long]^{},
      highs:    Array[Long]^{},
      packable: Array[Boolean]^{},
      slots:    Array[Int]^{},
      capacity: Int,
      private[jacinta] val guessLows:      Array[Long]^{},
      private[jacinta] val guessHighs:     Array[Long]^{},
      private[jacinta] val guessLowMasks:  Array[Long]^{},
      private[jacinta] val guessHighMasks: Array[Long]^{},
      private[jacinta] val guessSizes:     Array[Int]^{} ):

    private val count = keys.length
    private[jacinta] def size: Int = count

    def indexOf(low: Long, high: Long): Int =
      if capacity != 0 then
        val slot = (((low*KeyTable.Scramble) ^ high).toInt & (capacity - 1)).abs
        val found = slots.readUnchecked(slot) - 1

        if found >= 0 && lows.readUnchecked(found) == low && highs.readUnchecked(found) == high
        then found
        else KeyTable.Unknown
      else
        var index = 0

        while index < count do
          if packable.readUnchecked(index) && lows.readUnchecked(index) == low &&
            highs.readUnchecked(index) == high
          then return index

          index += 1

        KeyTable.Unknown

    def indexOfName(name: String): Int =
      val identical = keys.spot: index => Universal.eq(keys(index), name)

      val found =
        identical.or(keys.spot{ index => keys(index) == name })

      found.lay(KeyTable.Unknown): ordinal => ordinal.n0

  object Field:
    // Adapts an opted-in nominal instance (or any other `Parsing`) for use
    // as a field parser. A named class (with the wrapped instance held as a
    // neutral carrier and reasserted at the rim, preserving the declared
    // capture) so the derived product parser can recognize builtin
    // primitives through it and devirtualize them.
    private[jacinta] final class Adapter[value](source0: AnyRef) extends Json.Field:
      type Self = value

      private[jacinta] def source: value is Json.Parsing =
        Universal.cast[value is Json.Parsing](source0)

      def parse(reader: Json.Reader^): value = source.parse(reader)
      def shape(): Morphology = source.shape()
      override def absent()(using Tactic[Json.Error]): value = source.absent()

    def apply[value](parsing: (value is Json.Parsing)^)
    :   ((value is Json.Field)^{parsing}) =

      Universal.cast[(value is Json.Field)^{parsing}]:
        Adapter[value](Universal.cast[AnyRef](parsing))

  // The operational face of direct parsing: how a value is read from a
  // `Json.Reader`, whether directly or through the AST bridge. This is the
  // typeclass the product derivation resolves per field: `Json2` carries its
  // element-wise instances and `Json3` the universal fallback — declared as
  // members of this companion (like `Json2.decodable`) so Wisteria's wrapper
  // detection excludes the fallback during codec probing.
  trait Field extends Parsing

  // All internal references in a `PositionIndex` are stored as offsets
  // relative to the start of the containing node descriptor, so any slice
  // extracted at a descriptor boundary is itself a valid `PositionIndex`.
  // The frozen `Array[Int]^{}` itself: pure under `-Zfrozen-pure`, which classifies an opaque
  // alias over a frozen array as deriving from no capability class.
  opaque type PositionIndex = Array[Int]^{}

  object PositionIndex:
    private[jacinta] def apply(data: Array[Int]^{}): PositionIndex = data

  extension (positionIndex: PositionIndex)
    private[jacinta] def ints: Array[Int]^{} = positionIndex

  // Focus value tracked by Jacinta's decoders / encoders. `pointer` is the
  // JSON-pointer path to the current node. `position` is initially `Unset`
  // and filled in by `withPosition(json)` against the root `Json` that
  // produced the focus — typically at error-render time so the success
  // path pays nothing for `locate` lookups. Constructed lazily inside
  // `Foci.supplement`, only for actually-registered errors.
  case class Focus
    ( pointer:  JsonPointer,
      position: Optional[Json.Ast.Position] = Unset )
  derives Discernible:

    def withPosition(json: Json): Focus = copy(position = json.locate(pointer))

  opaque type Ast =
    JsonString | JsonNumber | JsonBoolean | JsonNull | JsonObject | JsonArray | Unset

  object Ast extends Parse.Format:
    def name: Text = "JSON"

    // The same JSON value, whatever it was written as, as `Json`'s own instance compares.
    given discernible: Ast is Discernible = Discernible.by[Ast](form(_, true))

    // Captures the tactic it raises through, as `Json.aggregable` does, and the tasks of a
    // `Json.Parallelism` which has them. A document is read from its source as it arrives,
    // unless it may be read in parts, which needs all of it: then it is gathered first.
    given parserAggregable: (tactic: Tactic[Parse.Error], mode: NumberMode, tuning: Json.Tuning)
    =>  ( parallelism: Json.Parallelism^ )
    =>  ( (Json.Ast is Aggregable by Data)^{tactic, parallelism} ) =

      new Aggregable:
        type Self = Json.Ast
        type Operand = Data

        // The parser consumes an `Iterator`, which only the stdlib view of a `Chain` offers.
        def aggregate(source: Chain[Data]): Json.Ast =
          if parallelism.divides then Json.Ast.parse(parallelism.gather(source))
          else Json.Ast.parse(source.iterator)

        override def accept(consume stream: (Stream[Data] over Credit)^): Json.Ast =
          if parallelism.divides then Json.Ast.parse(parallelism.gather(stream))
          else Json.Ast.parse(stream)

    // `Data` which is all in memory is read where it is, and not as a stream of one block:
    // the `Readable.dataData` precedent. Concrete in `Data`, so it is chosen before the
    // pipeline `Readable` composes from `parserAggregable`, for its specificity. This is where
    // a document may be read in parts with no copy of it.
    given readable: (tactic: Tactic[Parse.Error], mode: NumberMode, tuning: Json.Tuning)
    =>  ( parallelism: Json.Parallelism^ )
    =>  ( (Data is Readable to Json.Ast)^{tactic, parallelism} ) =

      data => Json.Ast.parse(data)

    // `Json.Ast` is an opaque union of primitives and arrays, so there is no reflection to derive
    // from, and its `Showable` (below) needs a `Formatting` which a debugger has no way to supply.
    // Inspection fixes the compact formatting, exactly as `Json.inspectable` does, and marks the
    // result `ᵃˢᵗ` so that a bare node is distinguishable from the `Json` document wrapping it.
    given inspectable: [ast <: Json.Ast] => ast is Inspectable = ast =>
      given formatting: Json.Formatting = Json.Formatting(Unset, trailingNewline = false)
      ((ast: Json.Ast).show.s+"ᵃˢᵗ").tt

    // Renders a `Json.Ast` node to its serialized text. The whole serialization fold lives in this
    // instance so that `ast.show` is the single route to JSON text; the producer is driven
    // synchronously and the result collected into one `Text`. Number nodes are emitted from their
    // BCD representation directly (preserving every digit the parser saw), and
    // objects/heterogeneous arrays are distinguished by the length parity of their boxed
    // `Array[Any]^{}` backing.
    given showable: (formatting: Json.Formatting) => Json.Ast is Showable = ast =>
      Producer.collect[Text](): producer => write(new Textual(producer), formatting, ast)

    // The single JSON serializer, driven through a `Producer`: `showable` collects it into one
    // `Text`, and `Json.emit` streams it chunk by chunk from a fiber, so a large document can
    // be sent before it is fully rendered — the model of xylophone's `emit`.
    private[jacinta] def write(out: Json.Ast.Out^, formatting: Json.Formatting, ast: Json.Ast)
    :   Unit =

      // Resolved once: testing the `Optional` on every structural character measured as a
      // sixth of the writer's time under compact formatting.
      val indentation: Optional[Text] = formatting.indent
      val indented: Boolean = indentation.present
      val unit: String = indentation.or(t"").s

      def newlineIndent(level: Int): Unit = if indented then
        out.ascii("\n")

        repeat(level):
          out.raw(unit)

      def writeObject(node: Array[Any]^{}, level: Int): Unit =
        val n = Json.Ast(node).objectSize
        out.ascii("{")
        val last = n - 1
        var index = 0

        while index < n do
          newlineIndent(level)

          out.string(Universal.cast[String](node.readUnchecked(index*2)))
          out.ascii(":")
          if indented then out.ascii(" ")
          recur(Universal.cast[Json.Ast](node.readUnchecked(index*2 + 1)), level + 1)

          if index < last then out.ascii(",")
          index += 1

        newlineIndent(level - 1)

        out.ascii("}")

      def writeArray(elements: Array[Any]^{}, level: Int): Unit =
        // Strip the sentinel pad if present (parity-padded heterogeneous arrays
        // carry one for empty/even-length cases).
        val raw = elements.length

        val n =
          val pad = Json.Ast.arrayPad

          if raw > 0 && Universal.eq(Universal.cast[AnyRef](elements.readUnchecked(raw - 1)), pad)
          then raw - 1
          else raw

        out.ascii("[")
        val last = n - 1
        var index = 0

        while index < n do
          newlineIndent(level)

          recur(Universal.cast[Json.Ast](elements.readUnchecked(index)), level + 1)
          if index < last then out.ascii(",")
          index += 1

        newlineIndent(level - 1)

        out.ascii("]")

      def writeBcdLongArray(bcds: scala.Array[Long]): Unit =
        val n = bcds.length
        out.ascii("[")
        val last = n - 1
        var index = 0

        while index < n do
          out.bcdLong(bcds(index))
          if index < last then out.ascii(",")
          index += 1

        out.ascii("]")

      def writeSmallBcdArray(smalls: scala.Array[Int]): Unit =
        val n = smalls.length
        out.ascii("[")
        val last = n - 1
        var index = 0

        while index < n do
          out.bcdInt(smalls(index))
          if index < last then out.ascii(",")
          index += 1

        out.ascii("]")

      // Ordered by frequency in typical documents — strings and objects first — since each
      // case is a type test the value passes through in turn.
      def recur(json: Json.Ast, level: Int): Unit = json.asMatchable match
        case string: String =>
          out.string(string)

        case arr: (Array[Any]^{}) @unchecked =>
          // Heterogeneous array or object, distinguished by length parity: even =
          // object (alternating key/value); odd = array (with optional sentinel
          // pad on the end).
          if (arr.length & 1) == 0 then writeObject(arr, level) else writeArray(arr, level)

        case long: Long =>
          out.long(long)

        case smallBcd: Int =>
          // Small-BCD number — at most 7 nibbles packed into one Int.
          out.bcdInt(smallBcd)

        case boolean: Boolean =>
          out.ascii(if boolean then "true" else "false")

        case double: Double =>
          out.ascii(Text(double).s)

        case bcd: scala.Array[Double] @unchecked =>
          // High-precision number — emit the canonical JSON-number text from the
          // BCD nibble stream directly; this preserves all digits the parser saw,
          // in contrast to a `Double.toString` round-trip.
          out.bcd(Universal.cast[Bcd](bcd))

        case bcds: scala.Array[Long] @unchecked =>
          writeBcdLongArray(bcds)

        case smalls: scala.Array[Int] @unchecked =>
          writeSmallBcdArray(smalls)

        case _ =>
          out.ascii("null")

      recur(ast, 1)
      if formatting.trailingNewline then out.ascii("\n")

    private[jacinta] object Out:
      def unicode(char: Char): Text =
        val hex = Integer.toHexString(char.toInt).nn
        if hex.length == 1 then t"\\u000$hex" else t"\\u00$hex"

      // For each ASCII character, the byte that follows the backslash in its escape (`n` for a
      // newline, `"` for a quote), `u` for a `\uXXXX` reference, or zero for none.
      // Built once and frozen, so the object holds only immutable tables.
      private[jacinta] val escapes: Array[Byte]^{} =
        val table = Array.allocate[Byte](128)
        var index = 0

        while index < 0x20 do
          table(index) = 'u'.toByte
          index += 1

        table('\b') = 'b'.toByte
        table('\f') = 'f'.toByte
        table('\n') = 'n'.toByte
        table('\r') = 'r'.toByte
        table('\t') = 't'.toByte
        table('"') = '"'.toByte
        table('\\') = '\\'.toByte
        Array.freeze(table)

      private[jacinta] val hexDigits: Array[Byte]^{} = Array.from("0123456789abcdef".map(_.toByte))

    // The leaf operations of the serializer, per output medium; the traversal in `write` is
    // shared. `Textual` puts text into a `Producer[Text]`, so `show` and the pull form of `emit`
    // render through the same code; `Bytes` writes UTF-8 straight into a byte block, escaping
    // and encoding each string in one pass over its characters and rendering numbers as digits
    // in place — the model of Jackson's generator — and delivers each block as it fills.
    // Public, as the medium a `Json.Printable` writes into; its implementations stay internal.
    trait Out extends caps.ExclusiveCapability, caps.Stateful:
      // A literal known to be ASCII: punctuation, keywords, digits.
      update def ascii(text: String): Unit

      // Text written verbatim, escaped for nothing: the indentation unit.
      update def raw(text: String): Unit

      // A JSON string literal, quoted and escaped per RFC 8259.
      update def string(string: String): Unit

      update def long(value: Long): Unit

      // The parser's three BCD forms, rendered as canonical JSON-number text: the nibbles are
      // digits, `.`, `e` and `e-`, so a byte-level output writes them without a round trip
      // through a `String`.
      update def bcdInt(value: Int): Unit
      update def bcdLong(value: Long): Unit
      update def bcd(value: Bcd): Unit

    private[jacinta] final class Textual(producer: (Producer[Text] { type Operand = Char })^)
    extends Out:
      update def ascii(text: String): Unit = producer.put(text.tt)
      update def raw(text: String): Unit = producer.put(text.tt)
      update def long(value: Long): Unit = producer.put(value.show)
      update def bcdInt(value: Int): Unit = producer.put(Bcd.bcdIntText(value).tt)
      update def bcdLong(value: Long): Unit = producer.put(Bcd.bcdLongText(value).tt)
      update def bcd(value: Bcd): Unit = producer.put(value.text.tt)

      // JSON string escaping: the quote and backslash, the named control escapes, and any other
      // U+0000-001F control character as a `\uXXXX` reference.
      update def string(string: String): Unit =
        producer.put("\"")
        val length = string.length
        var start = 0
        var index = 0

        inline def escape(entity: Text): Unit =
          if index > start then producer.put(string.tt, start.z, index - start)
          producer.put(entity)
          start = index + 1

        while index < length do
          string.charAt(index) match
            case '"'          => escape(t"\\\"")
            case '\\'         => escape(t"\\\\")
            case '\b'         => escape(t"\\b")
            case '\f'         => escape(t"\\f")
            case '\n'         => escape(t"\\n")
            case '\r'         => escape(t"\\r")
            case '\t'         => escape(t"\\t")
            case c if c < ' ' => escape(Out.unicode(c))
            case _            => ()

          index += 1

        if length > start then producer.put(string.tt, start.z, length - start)
        producer.put("\"")

    // The block classes keying the shared `Blockpool`: the cast erases the allocation's fresh
    // capture before `getClass`, which needs no capability (as `Conduit` does).
    private val bytesClass: Class[?] =
      runtimeClass(Universal.cast[AnyRef](new scala.Array[Byte](0))).nn

    private val charsClass: Class[?] =
      runtimeClass(new scala.Array[Char](0)).nn

    private[jacinta] final class Bytes(lending: Producer.Lending[Data], block: Int) extends Out:
      // The byte block and the char scratch are leased from the shared `Blockpool` and offered
      // back at `finish`, so a writer allocates nothing of its own once the pool is warm. Each
      // is reached only through this writer, which is exclusive, as they are.
      private val current: scala.Array[Byte]^ =
        Blockpool.poll(bytesClass, block) match
          case null   => new scala.Array[Byte](block)
          case pooled => Universal.cast[scala.Array[Byte]](pooled)

      private var index: Int = 0

      // Characters are inflated into this scratch a block at a time, so the encoding loop reads
      // a raw array rather than paying `charAt`'s coder check per character.
      private val scratch: scala.Array[Char]^ =
        Blockpool.poll(charsClass, block) match
          case null   => new scala.Array[Char](block)
          case pooled => Universal.cast[scala.Array[Char]](pooled)

      // A high surrogate awaiting its low half across a scratch boundary, or zero.
      private var pending: Char = 0

      // The filled block is lent, not copied: the consumer sees the writer's own array through
      // a `Region` for the duration of the call, after which the block is reused.
      private update def publish(): Unit =
        if index > 0 then
          Region.over[Data, Unit](current, 0, index)(lending)
          index = 0

      private update def byte(value: Int): Unit =
        if index == block then publish()
        current(index) = value.toByte
        index += 1

      private update def replacement(): Unit =
        byte(0xef)
        byte(0xbf)
        byte(0xbd)

      // The slow path: a non-ASCII character, or any character while a surrogate is pending.
      private update def encode(char: Char): Unit =
        if pending != 0 then
          val high = pending
          pending = 0

          if char.lowSurrogate then
            val codepoint = high.codepoint(char)
            byte(0xf0 | (codepoint >> 18))
            byte(0x80 | ((codepoint >> 12) & 0x3f))
            byte(0x80 | ((codepoint >> 6) & 0x3f))
            byte(0x80 | (codepoint & 0x3f))
          else
            replacement()
            encode(char)
        else if char.highSurrogate then
          pending = char
        else if char.lowSurrogate then
          replacement()
        else if char < 0x80 then
          byte(char)
        else if char < 0x800 then
          byte(0xc0 | (char >> 6))
          byte(0x80 | (char & 0x3f))
        else
          byte(0xe0 | (char >> 12))
          byte(0x80 | ((char >> 6) & 0x3f))
          byte(0x80 | (char & 0x3f))

      private update def escape(code: Byte, char: Char): Unit =
        byte('\\')
        byte(code)

        if code == 'u' then
          byte('0')
          byte('0')
          byte(Out.hexDigits.readUnchecked(char >> 4))
          byte(Out.hexDigits.readUnchecked(char & 0xf))

      // Encodes `text(from until end)` when `chars` is null, else `chars(from until end)`,
      // escaping for a JSON string when `escaping`. A short string is read through `charAt`,
      // whose per-character cost is below the fixed cost of inflating it into the scratch;
      // a long one is inflated a scratch-full at a time by `chars`. Shape 2 (index arithmetic
      // derived from the data): `k` runs over `[from, end)`, and `at` shadows `index` within
      // `[0, block]`, written back around every slow-path call and at exit, so the block's
      // fill count is always exact. The hot loop reads only locals.
      private update def encodeRange
        ( text: String, chars: scala.Array[Char] | Null, from: Int, end: Int, escaping: Boolean )
      :   Unit =

        val table = Out.escapes
        val out = current
        val limit = block
        var k = from
        var at = index

        while k < end do
          val char = if chars == null then text.charAt(k) else chars(k)

          if char < 0x80 && pending == 0 then
            val code: Byte = if escaping then table.readUnchecked(char) else 0

            if code == 0 then
              if at == limit then
                index = at
                publish()
                at = 0

              out(at) = char.toByte
              at += 1
            else
              index = at
              escape(code, char)
              at = index
          else
            index = at
            encode(char)
            at = index

          k += 1

        index = at

      private update def chars(text: String, escaping: Boolean): Unit =
        val end = text.length

        if end <= 64 then encodeRange(text, null, 0, end, escaping)
        else
          var from = 0

          // Shape 2: `from` advances through `text` by at most a scratch-full of characters at
          // a time, so every step makes progress.
          while from < end do
            val count = (end - from).min(scratch.length)
            text.getChars(from, from + count, scratch, 0)
            encodeRange(text, scratch, 0, count, escaping)
            from += count

        if pending != 0 then
          pending = 0
          replacement()

      update def ascii(text: String): Unit =
        val length = text.length
        if index + length > block then publish()
        var k = 0

        // Shape 2: `k` runs over `text`, whose length is at most a block (a literal).
        while k < length do
          current(index) = text.charAt(k).toByte
          index += 1
          k += 1

      update def raw(text: String): Unit = chars(text, false)

      update def string(string: String): Unit =
        byte('"')
        chars(string, true)
        byte('"')

      update def long(value: Long): Unit =
        if value == Long.MinValue then ascii("-9223372036854775808")
        else
          if index + 20 > block then publish()
          val out = current
          var n = if value < 0 then -value else value
          var k = index + 20

          // Digits are written backwards from a fixed end; shape 1, terminating when `n` is 0.
          while n != 0 do
            k -= 1
            out(k) = ('0' + n % 10).toByte
            n /= 10

          if k == index + 20 then
            k -= 1
            out(k) = '0'

          if value < 0 then
            k -= 1
            out(k) = '-'

          val length = index + 20 - k
          System.arraycopy(out, k, out, index, length)
          index += length

      // A nibble of any BCD form as its JSON-number character(s); at most two bytes.
      private update def nibble(value: Int): Unit =
        if value <= 9 then
          current(index) = ('0' + value).toByte
          index += 1
        else if value == 0xA then
          current(index) = '.'
          index += 1
        else
          current(index) = 'e'
          index += 1

          if value == 0xC then
            current(index) = '-'
            index += 1

      // Small BCD (at most 7 nibbles): at most 17 bytes, reserved up front so the nibble
      // writes need no bounds handling. The parser omits the leading `0` of `0.xxx`, so it is
      // re-inserted when the oldest nibble is `.`, as `Bcd.bcdIntText` does.
      update def bcdInt(value: Int): Unit =
        val count = Bcd.bcdIntNibbleCount(value)
        if index + 24 > block then publish()

        if count == 0 then
          current(index) = '0'
          index += 1
        else
          if Bcd.bcdIntNegative(value) then
            current(index) = '-'
            index += 1

          if ((value >>> ((count - 1)*4)) & 0xF) == 0xA then
            current(index) = '0'
            index += 1

          var j = count - 1

          // Shape 1: nibbles are read from the oldest down, terminating at the youngest.
          while j >= 0 do
            nibble((value >>> (j*4)) & 0xF)
            j -= 1

      // Single-Long BCD (at most 14 nibbles): at most 31 bytes, reserved up front.
      update def bcdLong(value: Long): Unit =
        val count = Bcd.bcdLongNibbleCount(value)
        if index + 40 > block then publish()

        if count == 0 then
          current(index) = '0'
          index += 1
        else
          if Bcd.bcdLongNegative(value) then
            current(index) = '-'
            index += 1

          if ((value >>> ((count - 1)*4)) & 0xFL) == 0xAL then
            current(index) = '0'
            index += 1

          var j = count - 1

          // Shape 1: nibbles are read from the oldest down, terminating at the youngest.
          while j >= 0 do
            nibble(((value >>> (j*4)) & 0xFL).toInt)
            j -= 1

      // The unbounded BCD form (more than 14 nibbles) is rare, and its inline nibble walk cannot
      // be expanded outside the opaque type's companion, so it renders through its text.
      update def bcd(value: Bcd): Unit = ascii(value.text)

      // Flushes the last block and returns both buffers to the pool; the writer is spent.
      update def finish(): Unit =
        publish()
        Blockpool.offer(bytesClass, block, Universal.cast[AnyRef](current))
        Blockpool.offer(charsClass, block, Universal.cast[AnyRef](scratch))

    case class Position
      ( line:                Int,
        column:              Int,
        override val offset: Optional[Int] = Unset,
        override val length: Optional[Int] = Unset )
    extends Parse.Format.Position derives Discernible:
      def describe: Text = ("line "+line+", column "+column).tt

      // `line`/`column` are 1-based here; the public span is 0-based.
      override def span: Span =
        Span.line((line - 1).max(0).z, (column - 1).max(0).z, length.or(0))

    enum Issue extends Parse.Format.Issue:
      case EmptyInput
      case UnexpectedChar(found: Char)
      case ExpectedTrue
      case ExpectedFalse
      case ExpectedNull
      case ExpectedSomeValue(char: Char)
      case ExpectedColon(found: Char)
      case InvalidWhitespace
      case ExpectedString(found: Char)
      case ExpectedHexDigit(found: Char)
      case PrematureEnd
      case NumberHasLeadingZero
      case SpuriousContent(found: Char)
      case LeadingDecimalPoint
      case NotEscaped(char: Char)
      case IncorrectEscape(char: Char)
      case MultipleDecimalPoints
      case ExpectedDigit(found: Char)

      // Raised only on the direct-parsing path (`Json.Parsable`), where a
      // typed reader knows which kind of value it expects next.
      case ExpectedNumber(found: Char)
      case ExpectedBoolean(found: Char)
      case ExpectedObject(found: Char)
      case ExpectedArray(found: Char)

      def describe: Message = this match
        case EmptyInput              => m"the input was empty"
        case UnexpectedChar(found)   => m"the character $found was not expected here"
        case ExpectedTrue            => m"true was expected"
        case ExpectedFalse           => m"false was expected"
        case ExpectedNull            => m"null was expected"
        case ExpectedSomeValue(char) => m"a value was expected but $char was found instead"
        case ExpectedColon(found)    => m"a colon was expected but $found was found instead"
        case InvalidWhitespace       => m"invalid whitespace was found"
        case ExpectedString(found)   => m"a string was expected but $found was found instead"
        case ExpectedHexDigit(found) => m"a hexadecimal digit was expected"
        case PrematureEnd            => m"the content ended prematurely"
        case SpuriousContent(found)  => m"$found was found after the full JSON value was read"
        case LeadingDecimalPoint     => m"a number cannot start with a decimal point"
        case NotEscaped(char)        => m"the character $char must be escaped with a backslash"
        case ExpectedDigit(found)    => m"a digit was expected but $found was found instead"
        case MultipleDecimalPoints   => m"a number cannot contain more than one decimal point"
        case ExpectedNumber(found)   => m"a number was expected but $found was found instead"
        case ExpectedBoolean(found)  => m"a boolean was expected but $found was found instead"
        case ExpectedObject(found)   => m"an object was expected but $found was found instead"
        case ExpectedArray(found)    => m"an array was expected but $found was found instead"

        case NumberHasLeadingZero =>
          m"a number cannot start with a zero except when followed by a decimal point"

        case IncorrectEscape(char) =>
          m"the character $char was escaped with a backslash unnecessarily"

    object AsciiByte:
      inline final val Tab:          9   = 9   // '\t'
      inline final val Newline:      10  = 10  // '\n'
      inline final val Return:       13  = 13  // '\r'
      inline final val Space:        32  = 32  // ' '
      inline final val Comma:        44  = 44  // ','
      inline final val Quote:        34  = 34  // '"'
      inline final val Minus:        45  = 45  // '-'
      inline final val Plus:         43  = 43  // '+'
      inline final val Slash:        47  = 47  // '/'
      inline final val Period:       46  = 46  // '.'
      inline final val Num0:         48  = 48  //'0'
      inline final val Num1:         49  = 49  //'1'
      inline final val Num2:         50  = 50  //'2'
      inline final val Num3:         51  = 51  //'3'
      inline final val Num4:         52  = 52  //'4'
      inline final val Num5:         53  = 53  //'5'
      inline final val Num6:         54  = 54  //'6'
      inline final val Num7:         55  = 55  //'7'
      inline final val Num8:         56  = 56  //'8'
      inline final val Num9:         57  = 57  //'9'
      inline final val Colon:        58  = 58  // ':'
      inline final val UpperA:       65  = 65  // 'A'
      inline final val UpperB:       66  = 66  // 'B'
      inline final val UpperC:       67  = 67  // 'C'
      inline final val UpperD:       68  = 68  // 'D'
      inline final val UpperE:       69  = 69  // 'E'
      inline final val UpperF:       70  = 70  // 'F'
      inline final val OpenBracket:  91  = 91  // '['
      inline final val CloseBracket: 93  = 93  // ']'
      inline final val Backslash:    92  = 92  // '\\'
      inline final val LowerA:       97  = 97  // 'a'
      inline final val LowerB:       98  = 98  // 'b'
      inline final val LowerC:       99  = 99  // 'c'
      inline final val LowerD:       100 = 100 // 'd'
      inline final val LowerE:       101 = 101 // 'e'
      inline final val LowerF:       102 = 102 // 'f'
      inline final val LowerL:       108 = 108 // 'l'
      inline final val LowerN:       110 = 110 // 'n'
      inline final val LowerR:       114 = 114 // 'r'
      inline final val LowerS:       115 = 115 // 's'
      inline final val LowerT:       116 = 116 // 't'
      inline final val LowerU:       117 = 117 // 'u'
      inline final val OpenBrace:    123 = 123 // '{'
      inline final val CloseBrace:   125 = 125 // '}'

    // Sentinel used to pad a heterogeneous array whose original length is
    // even, so that all such arrays have odd `Array[Any]^{}` length and can be
    // distinguished from objects (encoded as alternating `key, value, …` and
    // therefore always even length). The sentinel only ever appears as the
    // last element of a padded array and is never part of the user-visible
    // contents. (Pure number arrays use `Array[Double]` and need no
    // padding.)
    val arrayPad: AnyRef = new Object

    def apply
      ( value
      : JsonString | JsonNumber | JsonBoolean | JsonNull | JsonObject | JsonArray | Unset )
    :   Ast =

      // Asserted: `JsonArray`'s `Array` members decorate the union read-only under
      // separation checking, but AST arrays are internal, never-mutated data.
      Universal.cast[Ast](value)

    // How many keys an object may have before a table of them is kept with it. Through a
    // table a key is found in about four nanoseconds, whatever the object's size, where a
    // scan of sixty-four keys takes forty; but making one adds a seventh to a quarter to the
    // time an object takes to read, which eight to ten searches repay. An object of fewer
    // keys is more often a record, decoded by position and never searched, and so has none.
    inline val KeysLinear = 64

    // What a key's hash code is multiplied by to spread it over the table: the top bits of
    // the product choose the slot.
    inline val KeyScramble = 0x9e3779b9

    // Build an object node from parallel `keys` and `values` arrays. The result
    // is stored as a single `Array[Any]^{}` of length `2 * keys.length`, with keys
    // at even indices and values at odd indices.
    def obj(keys: Array[String]^{}, values: Array[Any]^{}): Ast =
      val n = keys.length
      val arr = Array.allocate[Any](n*2)
      var i = 0

      while i < n do
        arr(i*2) = keys.readUnchecked(i)
        arr(i*2 + 1) = values.readUnchecked(i)
        i += 1

      Array.freeze(arr)

    // Build a heterogeneous array node. If the element count is even, a
    // single sentinel `arrayPad` is appended so the stored `Array[Any]^{}` has
    // odd length, distinguishing it from objects (always even length).
    def arr(elements: Array[Any]^{}): Ast =
      val n = elements.length

      if (n & 1) == 1 then elements
      else
        val padded = Array.allocate[Any](n + 1)
        padded.place(elements, 0, 0, n)
        padded(n) = arrayPad
        Array.freeze(padded)

    // Build a number-only array node using the single-Long BCD encoding
    // (see `Bcd.packBcdLong`). Each `Long` element carries one number's
    // sign + count + nibbles inline — no per-element `Double` materialisation
    // and no per-element heap allocation.
    def bcdArr(values: Array[Long]^{}): Ast = values

    // Build a number-only array node using the single-Int small-BCD
    // encoding (see `Bcd.packBcdInt`). For arrays where every number
    // fits in 7 nibbles — the half-memory variant of `bcdArr`.
    def smallBcdArr(values: Array[Int]^{}): Ast = values

    // Accessors over the opaque AST representation. They live in the `Ast`
    // companion so they are in implicit scope wherever a `Json.Ast` is used,
    // without being top-level (and thus without entering the `soundness`
    // umbrella, where their generic names would clash).
    extension (json: Ast)
      inline def isNumber: Boolean = isDouble || isLong || isBcd || isSmallBcd
      inline def isAbsent: Boolean = json.absent
      inline def isLong: Boolean = json.isInstanceOf[Long]
      inline def isDouble: Boolean = json.isInstanceOf[Double]

      // Small-BCD number node — a single number with up to 7 nibbles packed
      // into one `Int` (see `Bcd.packBcdInt`). The boxed runtime class is
      // `java.lang.Integer`, distinct from `java.lang.Long` (`isLong`), so
      // the type test reliably separates the two.
      inline def isSmallBcd: Boolean = json.isInstanceOf[Int]

      // High-precision number node. `Bcd` is `Array[Double]` (`[D`) at
      // runtime, with each Double's raw bits packing 13 nibbles in its
      // mantissa — distinct from `Array[Int]` (`[I`, arrays of small BCDs),
      // `Array[Long]` (`[J`, arrays of larger BCDs), and `Array[AnyRef]`
      // (`[Ljava/lang/Object;`).
      inline def isBcd: Boolean = json.isInstanceOf[scala.Array[Double]]
      inline def isString: Boolean = json.isInstanceOf[String]
      inline def isBoolean: Boolean = json.isInstanceOf[Boolean]
      inline def isNull: Boolean = Universal.eq(Universal.cast[AnyRef](json), Json.JsonNull)

      // Objects and heterogeneous arrays share a runtime representation
      // (`Array[Any]^{}` = `[Ljava/lang/Object;`) and are distinguished by
      // length parity: even = object (alternating `key, value, …`), odd =
      // array (with sentinel padding when the logical element count is even).
      // Number-only arrays are stored unboxed as `Array[Double]` (`[D`),
      // a distinct runtime class.
      inline def isObject: Boolean =
        json.isInstanceOf[scala.Array[AnyRef]] &&
          (Universal.cast[scala.Array[?]](json).length & 1) == 0

      inline def isArray: Boolean =
        json.isInstanceOf[scala.Array[Long]] ||
          json.isInstanceOf[scala.Array[Int]] ||
          (json.isInstanceOf[scala.Array[AnyRef]] &&
            (Universal.cast[scala.Array[?]](json).length & 1) == 1)

      // True when the array is in either unboxed number-only form (BCD-packed).
      inline def isNumberArray: Boolean =
        json.isInstanceOf[scala.Array[Long]] || json.isInstanceOf[scala.Array[Int]]

      // True when the array is in the small-BCD `Array[Int]` form.
      inline def isBcdIntArray:  Boolean = json.isInstanceOf[scala.Array[Int]]

      // True when the array is in the larger-BCD `Array[Long]` form.
      inline def isBcdLongArray: Boolean = json.isInstanceOf[scala.Array[Long]]

      private def expected(jsonPrimitive: Json.Primitive): Unit raises Json.Error =
        val reason = if isAbsent then Reason.Absent else Reason.NotType(primitive, jsonPrimitive)
        raise(Json.Error(reason))

      // The number of user-visible elements in an array node (excludes the
      // sentinel pad of a parity-padded heterogeneous array, if present).
      def arrayLength: Int = (json: @unchecked) match
        case bcds: (Array[Long]^{}) @unchecked   => bcds.length
        case smalls: (Array[Int]^{}) @unchecked  => smalls.length

        case _ =>
          val arr = Universal.cast[scala.Array[?]](json)
          val n = arr.length
          if n > 0 && Universal.eq(Universal.cast[AnyRef](arr(n - 1)), arrayPad) then n - 1 else n

      // Materialise an array element as a `Json.Ast` node. Three cases:
      //   - `Array[Long]`: a single-Long BCD-packed number — decoded back to
      //     `Long` if it represents an exact integer that fits, else to
      //     `Double` via the canonical text form.
      //   - `Array[Int]`: a single-Int small BCD — the raw `Int` *is* a
      //     small-BCD `JsonNumber`, so it surfaces directly via `Json.Ast(_)`.
      //   - boxed `Array[Any]^{}`: direct indexed lookup.
      def arrayElement(index: Int): Json.Ast = (json: @unchecked) match
        case bcds: (Array[Long]^{}) @unchecked =>
          val v = bcds.readUnchecked(index)
          val text = Bcd.bcdLongText(v)

          Json.Ast(Numerals.long(text.tt)(return Json.Ast(java.lang.Double.parseDouble(text))))

        case smalls: (Array[Int]^{}) @unchecked =>
          Json.Ast(smalls.readUnchecked(index))

        case _ =>
          Universal.cast[Array[Json.Ast]^{}](json).readUnchecked(index)

      // The number of key/value pairs in an object node: half its length, less the pair
      // which holds the table of its keys, if it has one. Only an object of more than
      // `KeysLinear` keys can have one, so a shorter node is not looked into.
      inline def objectSize: Int =
        val pairs = Universal.cast[Array[Any]^{}](json)
        val length = pairs.length

        if length > 2*KeysLinear + 2 && !pairs.readUnchecked(length - 2).isInstanceOf[String]
        then length/2 - 1
        else length/2

      inline def objectKey(index: Int): String =
        Universal.cast[String](Universal.cast[Array[Any]^{}](json).readUnchecked(index*2))

      inline def objectValue(index: Int): Json.Ast =
        Universal.cast[Json.Ast](Universal.cast[Array[Any]^{}](json).readUnchecked(index*2 + 1))

      // The position of a key among the pairs, or -1. An object which was read with more
      // than `KeysLinear` keys has a table of them after its pairs (`Parser.keyed`), and the
      // key is found through it: from the slot its hash names, masked to the table's length,
      // to the first which is empty, each entry one more than a position among the pairs.
      // Any other object is scanned.
      def objectIndexOf(key: String): Int =
        val arr = Universal.cast[Array[Any]^{}](json)
        val len = arr.length

        if len <= 2*KeysLinear + 2 then
          var i = 0

          while i < len do
            arr.readUnchecked(i) match
              case name: String => if name == key then return i/2
              case _            => ()

            i += 2
          -1
        else
          tabled(arr, len, key)

      // The position of a key in an object too large to scan, through its table. Apart from
      // `objectIndexOf` so that the scan, which most objects get, stays small enough to be
      // inlined where it is called.
      private def tabled(arr: Array[Any]^{}, len: Int, key: String): Int =
        arr.readUnchecked(len - 2) match
          case table: (scala.Array[Byte] @unchecked) =>
            val capacity = table.length
            val shift = 32 - java.lang.Integer.numberOfTrailingZeros(capacity)
            var slot = (Discernible.string.digest(key).toInt*KeyScramble) >>> shift
            var found = -1

            while found < 0 && table(slot) != 0 do
              val position = (table(slot) & 0xff) - 1

              if key == Universal.cast[String](arr.readUnchecked(2*position))
              then found = position
              else slot = (slot + 1) & (capacity - 1)

            found

          case table: (scala.Array[Int] @unchecked) =>
            val capacity = table.length
            val shift = 32 - java.lang.Integer.numberOfTrailingZeros(capacity)
            var slot = (Discernible.string.digest(key).toInt*KeyScramble) >>> shift
            var found = -1

            while found < 0 && table(slot) != 0 do
              val position = table(slot) - 1

              if key == Universal.cast[String](arr.readUnchecked(2*position))
              then found = position
              else slot = (slot + 1) & (capacity - 1)

            found

          case _ =>
            scanned(arr, len, key)

      // The position of a key among the pairs, by a scan of them.
      private def scanned(arr: Array[Any]^{}, len: Int, key: String): Int =
        var i = 0

        while i < len do
          arr.readUnchecked(i) match
            case name: String => if name == key then return i/2
            case _            => ()

          i += 2
        -1

      def array(using Tactic[Json.Error]): Array[Json.Ast]^{} = (json: @unchecked) match
        // Freshly built, and frozen on return.
        case bcds: (Array[Long]^{}) @unchecked =>
          val count = bcds.length
          val out = Array.allocate[Json.Ast](count)
          var i = 0
          while i < count do { out(i) = json.arrayElement(i); i += 1 }
          Array.freeze(out)

        case smalls: (Array[Int]^{}) @unchecked =>
          val count = smalls.length
          val out = Array.allocate[Json.Ast](count)
          var i = 0
          while i < count do { out(i) = json.arrayElement(i); i += 1 }
          Array.freeze(out)

        case _ =>
          if isArray then
            val full = Universal.cast[Array[Json.Ast]^{}](json)
            val n = json.arrayLength

            if n == full.length then full else Array.tabulate(n)(full.readUnchecked(_))
          else
            // hoisted: a fresh array built inside `yet`'s by-name operand (which
            // captures the ambient Tactic) could not escape it
            val empty = Array[Json.Ast]()
            expected(Json.Primitive.Array) yet empty

      def double: Double raises Json.Error = json.asMatchable match
        case value: Double                         => value
        case value: Long                           => (value: Long).toDouble
        case value: Int                            => Bcd.bcdIntToDouble(value)
        case value: scala.Array[Double] @unchecked => Bcd.adopt(value).toDouble
        case _                                     => expected(Json.Primitive.Number) yet 0.0

      def bcd: Bcd raises Json.Error = json.asMatchable match
        case value: scala.Array[Double] @unchecked => Bcd.adopt(value)
        case value: Long                           => Bcd(BigDecimal(value))
        case value: Double                         => Bcd(BigDecimal(value))

        case value: Int =>
          Bcd.fromString(Bcd.bcdIntText(value).stripPrefix("-"), value < 0)

        case _ =>
          expected(Json.Primitive.Number) yet Bcd(BigDecimal(0L))

      def long: Long raises Json.Error = json.asMatchable match
        case value: Long                           => value
        case value: Double                         => (value: Double).toLong
        case value: Int                            => Bcd.bcdIntToDouble(value).toLong
        case value: scala.Array[Double] @unchecked => Bcd.adopt(value).toLong.or(0L)
        case _                                     => expected(Json.Primitive.Number) yet 0L

      def primitive: Json.Primitive =
        if isNumber then Json.Primitive.Number
        else if isBoolean then Json.Primitive.Boolean
        else if isString then Json.Primitive.String
        else if isObject then Json.Primitive.Object
        else if isArray then Json.Primitive.Array
        else Json.Primitive.Null

      def string: Text raises Json.Error =
        if isString then Universal.cast[Text](json) else expected(Json.Primitive.String) yet t""

      def boolean: Boolean raises Json.Error =
        if isBoolean then Universal.cast[Boolean](json)
        else expected(Json.Primitive.Boolean) yet false

      // Returns a (keys, values) view over an object node. This *materialises*
      // two new frozen arrays from the flat alternating layout, so prefer
      // `objectKey`/`objectValue` when you only need a few entries.
      def obj(using Tactic[Json.Error]): (Array[String]^{}, Array[Json.Ast]^{}) =
        if !isObject
        then
          val empty =
            Universal.cast[(Array[String]^{}, Array[Json.Ast]^{})]:
              (Array[String](), Array[Json.Ast]())

          expected(Json.Primitive.Object) yet empty
        else
          val arr = Universal.cast[Array[Any]^{}](json)
          val n = objectSize
          val keys = Array.allocate[String](n)
          val values = Array.allocate[Json.Ast](n)
          var i = 0

          while i < n do
            keys(i) = Universal.cast[String](arr.readUnchecked(i*2))
            values(i) = Universal.cast[Json.Ast](arr.readUnchecked(i*2 + 1))
            i += 1

          (Universal.cast[Array[String]^{}](Array.freeze(keys)),
           Array.freeze(values))

      def number: Long | Double | Bcd raises Json.Error =
        if isLong then long
        else if isDouble then double
        else if isBcd then bcd
        else if isSmallBcd then long
        else expected(Json.Primitive.Number) yet 0L

    // Low-level parsers building an `Ast` directly from input. Public reading
    // goes through `source.read[Json]` and `source.read[Json.Ast]` (the `Readable` and
    // `Aggregable` instances); these are the underlying engine, and no part of the API: a
    // second way to read a document would be one too many. The parser's
    // `Raw` result is asserted into `Ast` directly (the unions are equal member for
    // member): passing it through `Ast.apply` freshens both unions' frozen-array
    // members to distinct `any.rd` roots that cannot flow into each other.
    // A document which is all in memory may be read in parts, at once, where a
    // `Json.Parallelism` other than the default is given: it is asked first, and declines a
    // document it would not divide, or could not.
    // The tactic is a parameter, and not a `raises` in the result: a result which is a
    // function would hide `parallelism`, which is a capability.
    private[jacinta] def parse(source: Data)
      ( using mode:        NumberMode,
              tuning:      Json.Tuning,
              parallelism: Json.Parallelism^,
              tactic:      Tactic[Parse.Error] )
    :   Json.Ast =

      val attempt = parallelism.attempt(source, mode, tuning)

      if attempt.isInstanceOf[Parallelism.Declination]
      then Universal.cast[Json.Ast](Parser.parse(source, mode, tuning))
      else Universal.cast[Json.Ast](attempt)

    private[jacinta] def parse(source: Data, holes: Boolean)
      ( using mode: NumberMode, tuning: Json.Tuning )
    :   Json.Ast raises Parse.Error =

      Universal.cast[Json.Ast](Parser.parse(source, holes, mode, tuning))

    // The consumed input is handed on inside the method body itself, not a `raises` lambda,
    // which could not consume a parameter of the enclosing method.
    private[jacinta] def parse(consume input: Iterator[Data]^)
      ( using mode: NumberMode, tuning: Json.Tuning, tactic: Tactic[Parse.Error] )
    :   Json.Ast =

      Universal.cast[Json.Ast](Parser.parse(input, mode, tuning))

    private[jacinta] def parse(consume input: Iterator[Data]^, holes: Boolean)
      ( using mode: NumberMode, tuning: Json.Tuning, tactic: Tactic[Parse.Error] )
    :   Json.Ast =

      Universal.cast[Json.Ast](Parser.parse(input, holes, mode, tuning))

    private[jacinta] def parseTracked(source: Data)(using mode: NumberMode, tuning: Json.Tuning)
    :   (Json.Ast, Json.PositionIndex) raises Parse.Error =

      Parser.parseTracked(source, mode, tuning)

    private[jacinta] def parseTracked(consume input: Iterator[Data]^)
      ( using mode: NumberMode, tuning: Json.Tuning, tactic: Tactic[Parse.Error] )
    :   (Json.Ast, Json.PositionIndex) =

      Parser.parseTracked(input, mode, tuning)

    private[jacinta] def parse(consume input: (Stream[Data] over Credit)^)
      ( using mode: NumberMode, tuning: Json.Tuning, tactic: Tactic[Parse.Error] )
    :   Json.Ast =

      Universal.cast[Json.Ast](Parser.parse(input, mode, tuning))

    private[jacinta] def parseTracked(consume input: (Stream[Data] over Credit)^)
      ( using mode: NumberMode, tuning: Json.Tuning, tactic: Tactic[Parse.Error] )
    :   (Json.Ast, Json.PositionIndex) =

      Parser.parseTracked(input, mode, tuning)

  def ast(value: Json.Ast): Json = new Json(value)

  // `object Json` extends `Dynamic`, which suppresses the universal-apply
  // synthesis for `Json(...)`; these forward to the constructor manually.
  def apply(value: Any): Json = new Json(value)

  // A raw `Int` in the AST is a packed small decimal, not an integer (see `Ast.isSmallBcd`), so
  // the narrower primitives are widened to the AST's own number forms, never stored as they are.
  // `Long` and `Double` have overloads of their own, which store them as they are, so that numeric
  // widening never selects the `Float` overload for a `Long`.
  def apply(value: Long): Json = new Json(value)
  def apply(value: Double): Json = new Json(value)
  def apply(value: Int): Json = new Json(value.toLong)
  def apply(value: Short): Json = new Json(value.toLong)
  def apply(value: Byte): Json = new Json(value.toLong)
  def apply(value: Float): Json = new Json(value.toDouble)
  def apply(value: Any, positions: Optional[Json.PositionIndex]): Json = new Json(value, positions)

  // Parse a byte-chunk iterator into a `Json`, honouring the in-scope
  // `PositionTracking` toggle (`parsing.trackPositions`): when on, source
  // positions are recorded and retained on the `Json` (locatable via
  // `Positionable`); when off, the throughput path is unchanged. This is the
  // single place the `read`/`load` givens branch on tracking.
  private[jacinta] def readJson(consume input: Iterator[Data]^)
    ( using Tactic[Parse.Error], PositionTracking, NumberMode, Json.Tuning )
  :   Json =

    summon[PositionTracking] match
      case PositionTracking.On =>
        val (ast, index) = Json.Ast.parseTracked(input)
        new Json(ast, index)

      case PositionTracking.Off =>
        Json(Json.Ast.parse(input))

  // As above, of a document which is all in memory: the one which may be read in parts,
  // where its positions are not recorded.
  private[jacinta] def readJson(input: Data)
    ( using tactic:      Tactic[Parse.Error],
            tracking:    PositionTracking,
            mode:        NumberMode,
            tuning:      Json.Tuning,
            parallelism: Json.Parallelism^ )
  :   Json =

    tracking match
      case PositionTracking.On =>
        val (ast, index) = Json.Ast.parseTracked(input)
        new Json(ast, index)

      case PositionTracking.Off =>
        Json(Json.Ast.parse(input))

  // As above, but pulling from a demand-aware stream rather than a chunk
  // iterator.
  private[jacinta] def readJson(consume input: (Stream[Data] over Credit)^)
    ( using Tactic[Parse.Error], PositionTracking, NumberMode, Json.Tuning )
  :   Json =

    summon[PositionTracking] match
      case PositionTracking.On =>
        val (ast, index) = Json.Ast.parseTracked(input)
        new Json(ast, index)

      case PositionTracking.Off =>
        Json(Json.Ast.parse(input))

  // Direct-parsing counterpart of `readJson`: drives a `Json.Parsable`
  // instance over the input through a `Json.Reader`, so no AST is built for
  // the values the instance reads directly. Under `parsing.trackPositions`
  // the parser's lineation is enabled so parse errors carry real source
  // coordinates; there is no `PositionIndex` (nothing to index — the result
  // is the caller's value, not a `Json`).
  private[jacinta] def parseDirect[value]
    ( consume input: Iterator[Data]^, parsable: (value is Json.Parsable)^ )
    ( using
        tactic:   Tactic[Parse.Error],
        tracking: PositionTracking,
        mode:     NumberMode,
        tuning:   Json.Tuning )
  :   value =

    val parser = Parser.pool.take()

    try
      parser.tracking = tracking == PositionTracking.On
      parser.resetIterator(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.directBegin()
      val result = parsable.parse(Json.Reader(parser, tactic))
      parser.directEnd()
      result
    finally
      Parser.pool.give(parser)

  // As above, but parsing a single in-memory block: no stream, no filler,
  // no credit — the cursor reads the block in place.
  private[jacinta] def parseDirect[value]
    ( input: Data, parsable: (value is Json.Parsable)^ )
    ( using
        tactic:   Tactic[Parse.Error],
        tracking: PositionTracking,
        mode:     NumberMode,
        tuning:   Json.Tuning )
  :   value =

    Parser.pool.lend: parser =>
      parser.tracking = tracking == PositionTracking.On
      parser.resetData(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.directBegin()
      val result = parsable.parse(Json.Reader(parser, tactic))
      parser.directEnd()
      result

  // As above, but pulling from a demand-aware stream.
  private[jacinta] def parseDirect[value]
    ( consume input: (Stream[Data] over Credit)^, parsable: (value is Json.Parsable)^ )
    ( using
        tactic:   Tactic[Parse.Error],
        tracking: PositionTracking,
        mode:     NumberMode,
        tuning:   Json.Tuning )
  :   value =

    val parser = Parser.pool.take()

    try
      parser.tracking = tracking == PositionTracking.On
      parser.resetStream(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.directBegin()
      val result = parsable.parse(Json.Reader(parser, tactic))
      parser.directEnd()
      result
    finally
      Parser.pool.give(parser)

  // Canonical external accessor for the underlying AST. The `root`
  // method on `class Json` is package-private so that breaking through
  // the `Json` abstraction is a deliberate, named action.
  def unseal(json: Json): Json.Ast = json.root

  // Resolves a `JsonPointer` to the source `Position` recorded in a tracked
  // `Json`'s `PositionIndex`. Exposed uniformly as `json.locate(pointer)` /
  // `json.locateKey(pointer)` through zephyrine's `Positionable`.
  given positionable: Json is Positionable by JsonPointer to Json.Ast.Position =
    new Positionable:
      type Self    = Json
      type Operand = JsonPointer
      type Result  = Json.Ast.Position

      def locate(value: Json, path: JsonPointer): Optional[Json.Ast.Position] =
        value.positionIndex.let: posIndex =>
          val segments = List.from(path.path.descent.reverseIterator)
          walkIndex(value.root, posIndex.ints, 0, segments, false)

      def locateKey(value: Json, path: JsonPointer): Optional[Json.Ast.Position] =
        value.positionIndex.let: posIndex =>
          val segments = List.from(path.path.descent.reverseIterator)
          walkIndex(value.root, posIndex.ints, 0, segments, true)

  // `JsonPointer.path.descent` is stored leaf-first (Serpentine's `/` prepends), so the
  // callers reverse it, and `segments` is walked root-to-leaf.
  private def walkIndex
    ( ast:      Json.Ast,
      data:     Array[Int]^{},
      offset:   Int,
      segments: List[Text],
      keyMode:  Boolean )
  :   Optional[Json.Ast.Position] =

    segments match
      case Nil =>
        if keyMode then Unset
        else Json.Ast.Position
          ( line   = data.readUnchecked(offset + 1),
            column = data.readUnchecked(offset + 2),
            length = data.readUnchecked(offset + 3) )

      case segment :: rest =>
        val seg = segment.s

        if ast.isObject then
          val k = ast.objectIndexOf(seg)

          if k < 0 then Unset else
            val entryOff = data.readUnchecked(offset + 5 + k)

            if rest.nil && keyMode then
              Json.Ast.Position
                ( line   = data.readUnchecked(offset + entryOff),
                  column = data.readUnchecked(offset + entryOff + 1),
                  length = data.readUnchecked(offset + entryOff + 2) )
            else
              walkIndex(ast.objectValue(k), data, offset + entryOff + 3, rest, keyMode)
        else if ast.isArray then
          val k = Numerals.int(seg.tt)(-1)

          if k < 0 || k >= ast.arrayLength then Unset
          else
            val childOff = data.readUnchecked(offset + 5 + k)
            walkIndex(ast.arrayElement(k), data, offset + childOff, rest, keyMode)
        else
          Unset

  inline given interpolator: Json is Interpolable:
    type Result = Json

    transparent inline def interpolate[parts <: Tuple, origins <: Tuple]
      ( inline insertions: Any* )
    :   Json =

      ${jacinta.internal.interpolator[parts, origins]('insertions)}


  inline given extrapolator: Json is Extrapolable:
    transparent inline def extrapolate[parts <: Tuple, origins <: Tuple](scrutinee: Json)
    :   Boolean | Option[Tuple | Json] =

      ${jacinta.internal.extractor[parts, origins]('scrutinee)}


  // A `Json` value decodes to itself. Typed as the plain `Decodable in Json` (not
  // the `Json.Decodable` carrier) so it is *exactly* the queried type and strictly
  // beats distillate's universal `value is Decodable in value` identity given for a
  // `Json is Decodable in Json` summon (e.g. `someJson.as[Json]`); a carrier subtype
  // would be incomparable to `generic` and therefore ambiguous. `Json is
  // Json.Decodable` (needed when `Json` nests in a collection/`Optional`) comes from
  // the `Json` case in the `decodable` summonFrom above.
  given jsonDecodable: Json is distillate.Decodable in Json = identity(_)

  // The primitive codecs are honest capabilities: each instance retains its
  // resolution-scoped tactic, declared as exactly `^{tactic}` — deliberately without a
  // fresh (`caps.any`) component. The decode lambdas capture nothing beyond the tactic,
  // and a declared fresh component would be instantiated *inside* the synthesized
  // by-name thunk when one of these fills an element-wise codec given's `=> (… )^` slot
  // (`optional`, `array`, `map`), from where it cannot flow into the slot's own
  // expected fresh capture — rejecting e.g. an `Optional[Text]` field in a derived
  // product under capture checking (#1604). A concrete `^{tactic}` flows fine.
  given boolean: (tactic: Tactic[Json.Error])
  =>  ( (Boolean is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Bool)(_.root.boolean)

  given double: (tactic: Tactic[Json.Error])
  =>  ( (Double is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Real)(_.root.double)

  given float: (tactic: Tactic[Json.Error])
  =>  ( (Float is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Real)(_.root.double.toFloat)

  given long: (tactic: Tactic[Json.Error])
  =>  ( (Long is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Whole)(_.root.long)

  given int: (tactic: Tactic[Json.Error])
  =>  ( (Int is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Whole)(_.root.long.toInt)

  given ordinalDecodable: (tactic: Tactic[Json.Error])
  =>  ( (Ordinal is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Whole)(_.root.long.toInt.z)

  given text: (tactic: Tactic[Json.Error])
  =>  ( (Text is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Str)(_.root.string)

  given string: (tactic: Tactic[Json.Error])
  =>  ( (String is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Str)(_.root.string.s)

  given unit: (tactic: Tactic[Json.Error])
  =>  ( (Unit is Json.Decodable)^{tactic} ) =
    Json.Decodable(Morphology.Empty): value =>
      if value.root.isNull then ()
      else
        val reason =
          if value.root.isAbsent then Reason.Absent
          else Reason.NotType(value.root.primitive, Json.Primitive.Null)

        raise(Json.Error(reason))

  // Direct-parsing primitives. Genuinely pure — no tactic and no seal: all
  // raising happens inside the `Json.Reader`, through the tactic it carries.
  given booleanParsable: Boolean is Json.Parsable =
    Json.Parsable(Morphology.Bool)(_.boolean())

  given doubleParsable: Double is Json.Parsable =
    Json.Parsable(Morphology.Real)(_.double())

  given floatParsable: Float is Json.Parsable =
    Json.Parsable(Morphology.Real)(_.double().toFloat)

  given longParsable: Long is Json.Parsable =
    Json.Parsable(Morphology.Whole)(_.long())

  given intParsable: Int is Json.Parsable =
    Json.Parsable(Morphology.Whole)(_.long().toInt)

  given textParsable: Text is Json.Parsable =
    Json.Parsable(Morphology.Str)(_.string())

  given stringParsable: String is Json.Parsable =
    Json.Parsable(Morphology.Str)(_.string().s)

  given jsonParsable: Json is Json.Parsable =
    Json.Parsable(Morphology.Any)(_.value())

  // Nominal counterparts of the `Json.Field` element-wise givens:
  // a collection reads directly only when its element type has opted in.
  given optionParsable: [value]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( parsable: => (value is Json.Parsable)^ )
  =>  Option[value] is Json.Parsable =
    Json.Parsable.boxed(parsable)

  given arrayParsable: [collection <: Iterable, element]
  =>  ( factory: Factory[element, collection[element]],
        tactic:  Tactic[Json.Error],
        foci:    Foci[Json.Focus] )
  =>  ( parsable: => (element is Json.Parsable)^ )
  =>  collection[element] is Json.Parsable =
    Json.Parsable.iterable[collection, element](parsable)

  // Alias counterparts of `arrayParsable` (see `fieldList`).
  given listParsable: [list <: List, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( parsable: => (element is Json.Parsable)^ )
  =>  list[element] is Json.Parsable =
    Universal.cast[list[element] is Json.Parsable]:
      Json.Parsable.iterable[List, element](parsable)

  given setParsable: [set <: Set, element: Discernible]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( parsable: => (element is Json.Parsable)^ )
  =>  set[element] is Json.Parsable =
    Universal.cast[set[element] is Json.Parsable]:
      Json.Parsable.iterable[Set, element](parsable)

  given seriesParsable: [sequence <: Sequence, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( parsable: => (element is Json.Parsable)^ )
  =>  sequence[element] is Json.Parsable =
    Universal.cast[sequence[element] is Json.Parsable]:
      Json.Parsable.iterable[Sequence, element](parsable)

  given mapParsable: [key: {distillate.Decodable in Text, Discernible}, element]
  =>  Tactic[Json.Error]
  =>  ( parsable: => (element is Json.Parsable)^ )
  =>  Map[key, element] is Json.Parsable =
    Json.Parsable.dictionary[key, element](parsable)

  given option: [value]
  =>  ( absence: distillate.Decodable.Absence in Json,
        nullity: distillate.Decodable.Nullity in Json,
        fault:   distillate.Decodable.Fault in Json,
        tactic:  Tactic[Json.Error] )
  =>  ( decodable: => (value is Json.Decodable)^ )
  =>  Option[value] is Json.Decodable =

    // Sealed as `optional` is: the by-name parameter cannot be named in a capture set, and
    // the shape thunk must stay deferred for recursive derivation.
    // [by-name-capture] by-name decodable cannot be named in capture set
    caps.unsafe.unsafeAssumePure:
      val shape: () -> Morphology =
        // [by-name-capture] shape thunk over by-name decodable
        caps.unsafe.unsafeAssumePure: () => Morphology.Opt(decodable.shape())

      // The same three policies as `optional`, yielding `None`: an absent key or a wire `null`
      // is `None` unless strict; a rejected value is `None` only under lenient faults.
      Json.Decodable(shape()): json =>
        if json.root.isAbsent then
          if absence.strict then abort(Json.Error(Reason.Absent)) else None
        else if json.root.isNull && !nullity.strict then
          None
        else if fault.strict then
          Some(decodable.decoded(json))
        else
          tactic.tolerate(decodable.decoded(json)).let(Some(_)).or(None)

  given optionEncodable: [value] => (encodable: value is Json.Encodable)
  =>  Option[value] is Json.Encodable =

    // Sealed lazily: the shape must stay by-name (recursive derivation
    // depends on deferral), and its thunk may not capture the evidence.
    val shape: () -> Morphology =
      // [by-name-capture] deferred shape thunk may not capture evidence
      () => Morphology.Opt(encodable.shape())

    Json.Encodable(shape):
      case None        => Json.ast(Json.Ast(Unset))
      case Some(value) => encodable.encode(value)

  given integralEncodable: [integral: Integral] => integral is Json.Encodable =
    Json.Encodable({ () => Morphology.Whole }): int => Json.ast(Json.Ast(integral.toLong(int)))

  given textEncodableInJson: Text is Json.Encodable =
    Json.Encodable({ () => Morphology.Str }): text => Json.ast(Json.Ast(text.s))

  given stringEncodable: String is Json.Encodable =
    Json.Encodable({ () => Morphology.Str }): string => Json.ast(Json.Ast(string))

  given doubleEncodable: Double is Json.Encodable =
    Json.Encodable({ () => Morphology.Real }): double => Json.ast(Json.Ast(double))

  given intEncodable: Int is Json.Encodable =
    Json.Encodable({ () => Morphology.Whole }): int => Json.ast(Json.Ast(int.toLong))

  given unitEncodable: Unit is Json.Encodable =
    Json.Encodable({ () => Morphology.Empty }): unit => Json.ast(Json.Ast(JsonNull))

  given ordinalEncodable: Ordinal is Json.Encodable =
    Json.Encodable({ () => Morphology.Whole }): ordinal => Json.ast(Json.Ast(ordinal.n0.toLong))

  given longEncodable: Long is Json.Encodable =
    Json.Encodable({ () => Morphology.Whole }): long => Json.ast(Json.Ast(long))

  given booleanEncodable: Boolean is Json.Encodable =
    Json.Encodable({ () => Morphology.Bool }): boolean => Json.ast(Json.Ast(boolean))

  given jsonEncodable: Json is Json.Encodable = Json.Encodable{ () => Morphology.Any }(identity(_))

  given listEncodable: [list <: List, element] => (encodable: => (element is Json.Encodable))
  =>  list[element] is Json.Encodable =
    arrayEncodable[list[element], element](encodable)

  given setEncodable: [set <: Set, element] => (encodable: => (element is Json.Encodable))
  =>  set[element] is Json.Encodable =
    arrayEncodable[set[element], element](encodable)

  given seriesEncodable: [sequence <: Sequence, element]
  =>  ( encodable: => (element is Json.Encodable) )
  =>  sequence[element] is Json.Encodable =
    arrayEncodable[sequence[element], element](encodable)

  // A collection as a JSON array of its elements, for each collection type above.
  private def arrayEncodable[collection, element]
    ( encodable: => (element is Json.Encodable) )
    ( using traversable: collection is Traversable by element )
  :   collection is Json.Encodable =

    // Laundered pure per the codec-thunk seal pattern; see `optional`'s comment above.
    // [by-name-capture] encodable captures by-name element encoder
    caps.unsafe.unsafeAssumePure:
      // Sealed lazily: the shape must stay by-name (recursive derivation
      // depends on deferral), and its thunk may not capture the evidence.
      val shape: () -> Morphology =
        // [by-name-capture] shape thunk over by-name encodable
        caps.unsafe.unsafeAssumePure: () => Morphology.Arr(encodable.shape())

      Json.Encodable(shape): values =>
        val builder = scala.collection.immutable.List.newBuilder[Json.Ast]
        traversable.traverse(values).map(encodable.encoded(_).root).each(builder += _)
        val roots = Array.from(builder.result())
        Json.ast(Json.Ast.arr(Universal.cast[Array[Any]^{}](roots)))

  given array: [collection <: Iterable, element]
  =>  ( factory: Factory[element, collection[element]],
        tactic:  Tactic[Json.Error],
        foci:    Foci[Json.Focus] )
  =>  ( decodable: => (element is Json.Decodable)^ )
  =>  collection[element] is Json.Decodable =
    arrayOf[collection, element]

  // The same for any type that can be built one element at a time, which a `Set`, being
  // no standard-library collection, is as well.
  private def arrayOf[collection[_], element]
    ( using factory: Factory[element, collection[element]],
            tactic:  Tactic[Json.Error],
            foci:    Foci[Json.Focus] )
    ( using decodable: => (element is Json.Decodable)^ )
  :   collection[element] is Json.Decodable =

    // HONESTY BLOCKED BY THE CHECKER, not by design (Jon's 2026-07-12 ruling wants
    // this instance to be a capability): a by-name parameter cannot be named in a
    // capture set, so the honest result type must illegally hide `decodable`, and
    // the synthesized shape thunk aliases the tactic argument under separation
    // checking. Sealed until the checker can express it; see rep/DECISIONS.md
    // (upstream candidate: nameable by-name captures).
    // [by-name-capture] by-name decodable cannot be named in capture set
    caps.unsafe.unsafeAssumePure:
      val shape: () -> Morphology =
        // [by-name-capture] shape thunk over by-name decodable
        caps.unsafe.unsafeAssumePure: () => Morphology.Arr(decodable.shape())

      Json.Decodable(shape()): value =>
        val builder = factory.newBuilder

        value.root.array.each: json =>
          focus({
            val base = prior.let(_.pointer).or(JsonPointer())

            val newPointer =
              JsonPointer
                ( Path[JsonPointer, JsonPointer.type, Tuple]
                    ( base.path.root, (base.path.descent :+ ordinal.n0.show).to(List) ) )

            Json.Focus(newPointer)
          }):
            builder += decodable.decoded(Json.ast(json))

        builder.result()

  // Alias counterparts of `array` (see `fieldList`).
  given listDecodable: [list <: List, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( decodable: => (element is Json.Decodable)^ )
  =>  list[element] is Json.Decodable =
    Universal.cast[list[element] is Json.Decodable]:
      arrayOf[List, element]

  given setDecodable: [set <: Set, element: Discernible]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( decodable: => (element is Json.Decodable)^ )
  =>  set[element] is Json.Decodable =
    Universal.cast[set[element] is Json.Decodable]:
      arrayOf[Set, element]

  given seriesDecodable: [sequence <: Sequence, element]
  =>  ( tactic: Tactic[Json.Error],
        foci:   Foci[Json.Focus] )
  =>  ( decodable: => (element is Json.Decodable)^ )
  =>  sequence[element] is Json.Decodable =
    Universal.cast[sequence[element] is Json.Decodable]:
      arrayOf[Sequence, element]

  given map: [key: {distillate.Decodable in Text, Discernible}, element]
  =>  ( decodable: => (element is Json.Decodable)^ )
  =>  Tactic[Json.Error]
  =>  Map[key, element] is Json.Decodable =

    // HONESTY BLOCKED BY THE CHECKER, not by design (Jon's 2026-07-12 ruling wants
    // this instance to be a capability): a by-name parameter cannot be named in a
    // capture set, so the honest result type must illegally hide `decodable`, and
    // the synthesized shape thunk aliases the tactic argument under separation
    // checking. Sealed until the checker can express it; see rep/DECISIONS.md
    // (upstream candidate: nameable by-name captures).
    // [by-name-capture] by-name decodable cannot be named in capture set
    caps.unsafe.unsafeAssumePure:
      val shape: () -> Morphology =
        // [by-name-capture] shape thunk over by-name decodable
        caps.unsafe.unsafeAssumePure: () => Morphology.Dict(Morphology.Str, decodable.shape())

      Json.Decodable(shape()): value =>
        val root = value.root
        val n = root.objectSize

        Map.build[key, element]: entries =>
          var i = 0

          while i < n do
            entries(root.objectKey(i).tt.as) = decodable.decoded(Json.ast(root.objectValue(i)))
            i += 1

  given mapEncodable: [key: anticipation.Encodable in Text, element]
  =>  ( encodable: element is Json.Encodable )
  =>  Map[key, element] is Json.Encodable =

    // Sealed lazily: the shape must stay by-name (recursive derivation
    // depends on deferral), and its thunk may not capture the evidence.
    val shape: () -> Morphology =
      // [by-name-capture] deferred shape thunk may not capture evidence
      () => Morphology.Dict(Morphology.Str, encodable.shape())

    Json.Encodable(shape): map =>
      val keys: List[key] = map.keys.to[List]
      // `Array.from` takes an `IterableOnce`, so the mappings stay on the stdlib view.
      val values = keys.map(map(_).encode.root).to[Array]
      val keysArr = keys.map(_.encode.s).to[Array]

      Json.ast
        ( Json.Ast.obj
            ( Universal.cast[Array[String]^{}](keysArr), Universal.cast[Array[Any]^{}](values) ) )

  given jsonEncodableInText: Json is anticipation.Encodable in Text = json =>
    given Formatting = Formatting(Unset, false)
    json.root.show

  // Captures the parse tactic it raises through, and declares so; and the tasks of a
  // `Json.Parallelism` which has them. A document is read from its source as it arrives,
  // unless it may be read in parts, which needs all of it: then it is gathered first.
  given aggregable
  :   ( tactic: Tactic[Parse.Error], tracking: PositionTracking )
  =>  ( mode: NumberMode, tuning: Json.Tuning, parallelism: Json.Parallelism^ )
  =>  ( (Json is Aggregable by Data)^{tactic, parallelism} ) =

    new Aggregable:
      type Self = Json
      type Operand = Data

      // The parser consumes an `Iterator`, which only the stdlib view of a `Chain` offers.
      def aggregate(bytes: Chain[Data]): Json =
        if gathers then readJson(parallelism.gather(bytes))
        else readJson(bytes.iterator)

      override def accept(consume stream: (Stream[Data] over Credit)^): Json =
        if gathers then readJson(parallelism.gather(stream)) else readJson(stream)

      // A document whose positions are recorded is read by one parser.
      private def gathers: Boolean = tracking match
        case PositionTracking.On  => false
        case PositionTracking.Off => parallelism.divides

  // `Data` which is all in memory is read where it is, and not as a stream of one block: the
  // `Readable.dataData` precedent. Concrete in `Data`, so it is chosen before the pipeline
  // `Readable` composes from `aggregable`, for its specificity. This is where a document may
  // be read in parts with no copy of it.
  given readable
  :   ( tactic: Tactic[Parse.Error], tracking: PositionTracking )
  =>  ( mode: NumberMode, tuning: Json.Tuning, parallelism: Json.Parallelism^ )
  =>  ( (Data is Readable to Json)^{tactic, parallelism} ) =

    data => readJson(data)

  given showable: Formatting => Json is Showable = _.root.show

  // `^{monitor}` only: `Probate` is not capture-tracked, as in xylophone's `streamable`.
  given streamable: (formatting: Formatting, monitor: Monitor, probate: Probate)
  =>  ( (Json is Streamable by Text over Credit)^{monitor} ) =
    json => zephyrine.Stream(emit(json))

  // Serializes on a fiber, handing out text as it is produced, so a large document can be
  // written to a socket or file before it is fully rendered — the model of `Xml.emit`.
  def emit(json: Json)(using formatting: Formatting, monitor: Monitor, probate: Probate)
  :   Iterator[Text]^ =

    val producer = Producer[Text]()
    val output: Iterator[Text]^ = producer.iterator

    producer.transfer: (producer, _, _) ?=>
      Json.Ast.write(new Json.Ast.Textual(producer()), formatting, json.root)
      producer().finish()

    output

  // The push form: serializes on the caller's thread, handing each block to `deliver` as it
  // fills, so no fiber is involved — the right shape for writing to a file, a socket or an
  // `OutputStream`, where the pull form above pays a thread handoff per block. The medium is
  // chosen by the type argument: `emit[Text]` delivers text, and `emit[Data]` delivers UTF-8
  // bytes encoded straight from the serializer, with no intermediate `Text` per block.
  def emit[medium: Emitter](json: Json, deliver: medium => Unit)
    ( using formatting: Formatting, buffering: Buffering )
  :   Unit =

    summon[Emitter[medium]].emit(json, formatting, deliver)

  object Emitter:
    given text: Emitter[Text]:
      def emit(json: Json, formatting: Formatting, deliver: Text => Unit)(using Buffering): Unit =
        Producer.sink[Text](deliver): producer =>
          Json.Ast.write(new Json.Ast.Textual(producer), formatting, json.root)

    given data: Emitter[Data]:
      def emit(json: Json, formatting: Formatting, deliver: Data => Unit)
        ( using buffering: Buffering )
      :   Unit =

        lend(json){ region => interval => deliver(region.materialize(interval)) }(using formatting)

  // How the push form of `emit` reaches its consumer: as text blocks through a `Producer[Text]`,
  // or as UTF-8 blocks written directly by the byte-level writer.
  trait Emitter[medium]:
    def emit(json: Json, formatting: Formatting, deliver: medium => Unit)(using Buffering): Unit

  // The borrowing form of the push `emit`: serializes to UTF-8 on the caller's thread, and
  // lends each filled block to `lending` as a `Region[Data]` with its branded extent, valid
  // only for the duration of the call — the discipline of `Stream.lend` — so nothing is
  // copied. A consumer that must keep the bytes materializes them itself; `emit[Data]` is that
  // consumer for the common case.
  def lend(json: Json)(lending: Producer.Lending[Data])
    ( using formatting: Formatting, buffering: Buffering )
  :   Unit =

    val out = new Json.Ast.Bytes(lending, buffering.capacity(Substrate.Bytes))
    Json.Ast.write(out, formatting, json.root)
    out.finish()


  // `Json` is a plain class, so there is no reflection to derive from, and its `Showable`
  // needs a `Formatting` which a debugger has no way to supply — without an instance it
  // rendered as its `toString`. Inspection fixes the compact formatting rather than taking one
  // from the call site: an inspection is single-line by convention, and the indented form
  // would break that wherever a document appears inside another rendering.
  given inspectable: [json <: Json] => json is Inspectable = json =>
    given formatting: Formatting = Formatting(Unset, trailingNewline = false)
    (json: Json).root.show

  given abstractable: (encoder: Codepage, formatting: Formatting)
  =>  Json is Abstractable across HttpStreams to HttpStreams.Content =

    new Abstractable:
      type Self = Json
      type Domain = HttpStreams
      type Result = HttpStreams.Content

      def genericize(json: Json): HttpStreams.Content =
        ( t"application/json; charset=${encoder.encoding.name}",
          HttpStreams.Body(json.show.in[Data]) )

  // Laundered pure like the primitive codecs above; additionally, this instance is
  // summoned inside inline bodies that are expanded within staged quotes (superlunary's
  // `Stageable.json`), where a capturing instance cannot be pickled.
  given decodable: (tactic: Tactic[Parse.Error])
  =>  Json is distillate.Decodable in Text =
    // [sealed-capture:3] given text decodable over tactic, also pickled in quotes (#2908)
    caps.unsafe.unsafeAssumePure:
      text => Chain(text.in[Data](using codepages.utf8Codepage)).read[Json]

  given instantiable: (tactic: Tactic[Parse.Error])
  =>  ( (Json is Instantiable across HttpRequests from Text)^{tactic} ) =

    text => Chain(text.in[Data](using codepages.utf8Codepage)).read[Json]

  def applyDynamicNamed(methodName: "make")(elements: (String, Json)*): Json =
    val keys: Array[String]^{} = elements.map(_(0)).to[Array]

    val values: Array[Json.Ast]^{} =
      elements.map(_(1).root).to[Array]

    Json(Json.Ast.obj(keys, Universal.cast[Array[Any]^{}](values)))

  def discriminatedUnion[value](label: Text): value is Discriminable in Json =
    DiscriminantField(label)

  // The three standard shapes a discriminated sum takes on the wire. Each is
  // a NAMED class so both derivations can recognize the shape: the AST
  // decoder knows whether to decode the whole value or the variant payload,
  // and the direct parser picks the most streaming-friendly token-level
  // dispatch for each — a wrapper's tag is always its first token, an
  // envelope's usually is, and an internal field needs a bounded scan-ahead.
  // Any other (custom) `Discriminable` still works through the AST bridge.

  // `{"radius": 1.0, "type": "Circle"}` — the tag is a field of the
  // variant's own object, under `label`.
  class DiscriminantField[value](label: Text) extends Discriminable:
    type Form = Json
    type Self = value

    private[jacinta] def field: Text = label
    protected def key: String = label.s

    import dynamicAccess.dynamicJson

    def rewrite(kind: Text, json: Json): Json = json.updateDynamic(key)(kind)
    // Reads the discriminator through direct AST access rather than a `Decodable` summon:
    // the summoned instance would capture `safely`'s scoped tactic, which the summon's
    // invariant `Self` bound cannot absorb.
    def discriminate(json: Json): Optional[Text] = safely(json.selectField(key).root.string)
    def variant(json: Json): Json = json.updateDynamic(key)(Unset)

  // `{"Circle": {"radius": 1.0}}` — a single-key object whose key is the
  // tag and whose value is the variant's payload.
  class DiscriminantWrapper[value]() extends Discriminable:
    type Form = Json
    type Self = value

    def rewrite(kind: Text, json: Json): Json =
      Json.ast(Json.Ast.obj(Array(kind.s), Array(json.root)))

    def discriminate(json: Json): Optional[Text] =
      if json.root.isObject && json.root.objectSize == 1 then json.root.objectKey(0).tt else Unset

    def variant(json: Json): Json = Json.ast(json.root.objectValue(0))

  // `{"type": "Circle", "value": {"radius": 1.0}}` — the tag and the
  // variant's payload are adjacent fields of an enclosing object.
  class DiscriminantEnvelope[value](tagLabel: Text, valueLabel: Text) extends Discriminable:
    type Form = Json
    type Self = value

    private[jacinta] def tagField: Text = tagLabel
    private[jacinta] def valueField: Text = valueLabel

    def rewrite(kind: Text, json: Json): Json =
      Json.ast(Json.Ast.obj(Array(tagLabel.s, valueLabel.s), Array(kind.s, json.root)))

    def discriminate(json: Json): Optional[Text] =
      safely(json.selectField(tagLabel.s).root.string)

    def variant(json: Json): Json = json.selectField(valueLabel.s)

  // JsonError → Json.Error
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case OutOfRange                => m"the array index is out of range"
        case NotType(found, primitive) => m"the JSON value had type $found instead of $primitive"
        case Absent                    => m"the JSON value was not present"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case OutOfRange extends Reason(1)
      case NotType(found: Json.Primitive, primitive: Json.Primitive) extends Reason(2)
      case Absent     extends Reason(3)

  case class Error(reason: Json.Error.Reason)(using Diagnostics)
  extends fulminate.Error(106, 1, reason.number)(m"could not access the value because $reason")

  // Whether the parser may hand what is left of a long string to a vector search. A string's
  // first 64 bytes are always searched a word at a time; with `Simd`, the rest of a longer
  // one is searched by Phalanx, which pays where strings run to hundreds of bytes and costs
  // where they do not. `Scalar` is the default; `performanceTuning.simdJsonParsing` selects
  // `Simd`.
  object Tuning:
    given default: Tuning = Scalar

  enum Tuning derives Discernible:
    case Scalar, Simd

  // Whether a document may be read by several threads at once, as `read[Json]` and
  // `read[Json.Ast]` read one where they may. The document, gathered first if it is not all
  // in memory, is cut into parts at commas which are certainly outside a string
  // (`Fragment.cuts`), each part is read by a task of its own into a `Fragment`, and the
  // fragments are joined into the nodes one parser would have made. A
  // document which is not valid JSON is read again, whole, for its error, and so is one whose
  // parts do not fit together for any other reason. `Sequential` is the default;
  // `performanceTuning.parallelJsonParsing` divides a document among the processors, within
  // the `Monitor` it is imported under.
  object Parallelism:
    given default: Parallelism = Sequential

    // What `attempt` gives for a document it has not read.
    private[jacinta] final class Declination
    private[jacinta] val Declined: Declination = new Declination

    // The least a part may be, unless another is asked for: a document shorter than two of
    // them is read whole. Records of short strings and numbers, read by two tasks, first take
    // less time than by one parser at about 32 kB, where little is gained; at 64 kB two tasks
    // take three quarters of the time, and at 128 kB four take less than half.
    val grain: Memory = 32.kib

    object Sequential extends Parallelism:
      private[jacinta] def divides: Boolean = false

      private[jacinta] def gather(source: Chain[Data]): Data =
        panic(m"a document which one parser reads is not gathered")

      private[jacinta] def gather(consume stream: (Stream[Data] over Credit)^): Data =
        panic(m"a document which one parser reads is not gathered")

      private[jacinta] def attempt(source: Data, mode: NumberMode, tuning: Tuning): Any = Declined

    // A document of at least `2*grain` is read as `parts` parts, or as many of `grain` as it
    // has, if that is fewer.
    def apply
      ( parts: Int    = Runtime.getRuntime.nn.availableProcessors,
        grain: Memory = Parallelism.grain )
      ( using monitor: Monitor^, probate: Probate.Shared )
    :   Parallelism^{monitor, probate} =

      new Parallelism:
        private[jacinta] def divides: Boolean = true

        private[jacinta] def gather(source: Chain[Data]): Data =
          Aggregable.bytesData.aggregate(source)

        private[jacinta] def gather(consume stream: (Stream[Data] over Credit)^): Data =
          Aggregable.bytesData.accept(stream)

        private[jacinta] def attempt(source: Data, mode: NumberMode, tuning: Tuning): Any =
          val count = (source.length/grain.long.max(1L)).min(parts.toLong).toInt

          if count < 2 then Declined else
            val cuts = Fragment.cuts(source, count)

            if cuts.isEmpty then Declined else
              val fragments: Optional[Array[Fragment]^{}] =
                safely:
                  concurrently(cuts.length + 1, cuts.length + 1): index =>
                    Parser.part(source, cuts, index, mode, tuning)

              fragments.lay(Declined): fragments =>
                val parts: Scroll[Fragment] = Scroll(fragments.length)
                var failed = false

                fragments.each: fragment =>
                  if fragment.valley.kind == Fragment.Broken then failed = true
                  else parts.append(fragment)

                if failed then Declined else Parser.whole(parts).lay(Declined)(_.root)

  abstract class Parallelism:
    // Whether any document would be read in parts: one which arrives as a stream is
    // gathered, all of it, only if so.
    private[jacinta] def divides: Boolean

    // All of a document which arrives in blocks. Asked only of a parallelism which divides,
    // and a method of it so that a program which reads every document with one parser does
    // not link what gathers one (#2815).
    private[jacinta] def gather(source: Chain[Data]): Data
    private[jacinta] def gather(consume stream: (Stream[Data] over Credit)^): Data

    // The document, read in parts; or `Parallelism.Declined`.
    private[jacinta] def attempt(source: Data, mode: NumberMode, tuning: Tuning): Any

  // JsonPrimitive → Json.Primitive
  object Primitive:
    given communicable: Json.Primitive is Communicable = primitive => Message(primitive.show)

  enum Primitive derives Discernible:
    case Array, Object, Number, Null, Boolean, String

  // The one primitive a morphology reads, or `Unset` where it admits several
  private[jacinta] def primitiveOf(shape: Morphology): Optional[Json.Primitive] = shape match
    case Morphology.Str          => Json.Primitive.String
    case Morphology.Whole        => Json.Primitive.Number
    case Morphology.Real         => Json.Primitive.Number
    case Morphology.Bool         => Json.Primitive.Boolean
    case Morphology.Empty        => Json.Primitive.Null
    case Morphology.Arr(_)       => Json.Primitive.Array
    case Morphology.Dict(_, _)   => Json.Primitive.Object
    case Morphology.Obj(_, _)    => Json.Primitive.Object
    case Morphology.Opt(inner)   => primitiveOf(inner)
    case Morphology.Any          => Unset
    case Morphology.OneOf(_)     => Unset

  // JsonReader → Json.Reader
  object Reader:
    // Sentinels of `keyWord()`; impossible as packed keys, whose bytes are
    // all printable ASCII.
    inline final val KeyEnd = -1L
    inline final val KeyOpaque = -2L

    // The interned name of an opaque key, for generated parsers: the reader travels as a
    // neutral carrier, since generated code is capture-erased, and is reasserted here, at the
    // audited point. Public because generated parsers are spliced into user modules.
    def keyNameOf(reader: AnyRef): String | Null = Universal.cast[Json.Reader^](reader).keyName()

    // Only jacinta's read path (`Json.parseDirect`) constructs readers, so the
    // parser-pool invariants (one exclusive `Parser` per thread) and the
    // resolution scope of the carried tactic are preserved by construction. The
    // wrapped capabilities travel as neutral carriers (the `Http2.FrameReader`
    // pattern): the fields stay pure, and each accessor reasserts the type at
    // the rim — the audited point.
    private[jacinta] def apply(parser: Parser^, tactic: Tactic[Parse.Error]): Json.Reader^ =
      new Json.Reader(Universal.cast[AnyRef](parser), Universal.cast[AnyRef](tactic))

  // The public, restricted rim of the JSON tokenizer, handed to `Json.Parsable`
  // instances so they can consume JSON tokens straight off the input without an
  // intermediate `Json.Ast`. Each method consumes exactly one token (or one
  // structural step), skipping any leading whitespace. The reader carries its
  // own `Tactic[Parse.Error]`, so instance `parse` bodies need no error
  // vocabulary: malformed input and mistyped values abort through the read
  // call's ambient tactic.
  //
  // An exclusive, stateful capability, like the parser it wraps: it is owned by
  // one `Json.Parsable.parse` call at a time, for the duration of that call,
  // and nothing of it may be retained afterwards.
  final class Reader private (parser0: AnyRef, tactic0: AnyRef)
  extends caps.ExclusiveCapability, caps.Stateful:
    private inline def parser: Parser^ = Universal.cast[Parser^](parser0)

    // The sealed conduit for generated parsers: package-private, so the only
    // path to the wrapped capabilities from outside jacinta is through the
    // accessor the compiler synthesizes for jacinta's own macro-generated
    // splices — hand-written code cannot name it. Generated code binds the
    // parser once per record and reads through `Parser`'s direct rim without
    // this class's per-token forwarders (measured at ~3% of a parse).
    private[jacinta] def rawParser: AnyRef = parser0
    private[jacinta] def rawTactic: AnyRef = tactic0
    private inline def tactic: Tactic[Parse.Error] = Universal.cast[Tactic[Parse.Error]](tactic0)

    // ── Scalars: one JSON value each. Numbers coerce exactly as the
    // `Json.Ast` accessors do, so direct and AST reads yield equal values. ──
    inline update def string(): Text = parser.directString()(using tactic).tt
    inline update def boolean(): Boolean = parser.directBoolean()(using tactic)
    inline update def long(): Long = parser.directLong()(using tactic)
    inline update def int(): Int = parser.directLong()(using tactic).toInt
    inline update def double(): Double = parser.directDouble()(using tactic)
    update def bcd(): Bcd = parser.directBcd()(using tactic)

    // ── Null handling: `hasNull` peeks without consuming, for optional
    // wrappers that map a wire `null` to an absent value. ──
    update def hasNull: Boolean = parser.directIsNull()

    // The kind of the next value, from its first byte, without consuming it; `Unset` at the
    // end of input or on a byte that begins no value. For optional wrappers that compare the
    // wire against the field's shape before parsing.
    update def primitive: Optional[Json.Primitive] = parser.directPrimitive()
    update def nullValue(): Unit = parser.directNull()(using tactic)

    // ── Structure. After `openObject()`, `key()` yields each key in turn
    // (consuming the separator and the colon) and `Unset` once the closing
    // brace is consumed. After `openArray()`, `element()` is true while
    // another element follows (positioned at it) and false once the closing
    // bracket is consumed. ──
    inline update def openObject(): Unit = parser.directOpenObject()(using tactic)

    update def key(): Optional[Text] = parser.directKey()(using tactic) match
      case null        => Unset
      case key: String => key.tt

    // As `key()`, but exposing the tokenizer's interned `String` (repeated keys
    // return the same reference), so the derived product parser's key lookup is
    // a reference-equality scan in the steady state.
    private[jacinta] update def keyName(): String | Null = parser.directKey()(using tactic)

    // As `key()`, but resolving against a precomputed key table without
    // materializing the key at all: the table index, `KeyTable.Unknown`, or
    // `KeyTable.End` once the closing brace is consumed. Public because
    // staged parsers are generated into user modules; also the fastest way
    // for a hand-written parser to dispatch on keys.
    update def keyIndex(table: Json.KeyTable): Int =
      val fast = parser.directKeyIndexFast(table)
      if fast != Int.MinValue then fast else parser.directKeyIndexGeneral(table)(using tactic)

    // The same step for a parser which expects a particular key next, as the fields of a
    // record most often arrive in the order they were declared: `expected` is the index of
    // that key, and is only a guess. If it is right, and the key is written with nothing
    // between it and its colon, it is recognized by comparing two words; if not, the step is
    // `keyIndex`'s, and the result is the same.
    update def keyIndex(table: Json.KeyTable, expected: Int): Int =
      val guess = parser.directKeyGuess(table, expected)
      if guess != Int.MinValue then guess else keyIndex(table)

    // The next key step in packed form, for parsers that compare keys against
    // literal constants (staged parsers compile field names to immediates):
    // the packed low word of the key (its high word from `keyWordHigh`),
    // `KeyEnd` once the closing brace is consumed, or `KeyOpaque` when the key
    // cannot be scanned in place — the caller then takes the `keyIndex` step
    // instead, which consumes it generally.
    update def keyWord(): Long = parser.directKeyWordFast()

    // The split protocol for generated parsers whose loop statically knows
    // which step is first — the steady-state step consults no per-key state.
    inline update def keyWordFirst(): Long = parser.directKeyWordFirst()

    inline update def keyWordNext(): Long = parser.directKeyWordNext()

    inline update def keyWordHigh: Long = parser.directKeyWordHigh

    inline update def openArray(): Unit = parser.directOpenArray()(using tactic)
    inline update def element(): Boolean = parser.directElement()(using tactic)

    // ── The fallback seam: parse one whole value into an AST (for field types
    // that only have a `Decodable in Json`), or skip one whole value (for
    // unknown keys). ──
    update def value(): Json = Json.ast(Json.Ast(parser.directValue()(using tactic)))
    inline update def skipValue(): Unit = parser.directSkipValue()(using tactic)

    // Scans the upcoming object for the given key and returns its string
    // value, leaving the reader where it started — the dispatch primitive for
    // an internal discriminator field that may appear anywhere in the object.
    // `Unset` when the object has no such key or its value is not a string.
    update def discriminant(key: Text): Optional[Text] =
      parser.directDiscriminant(key.s)(using tactic) match
        case null        => Unset
        case tag: String => tag.tt

    // Abort through the reader's tactic, positioned at the current input
    // offset — for leaf instances that reject a well-formed token's content.
    update def fail(issue: Json.Ast.Issue): Nothing = parser.directFail(issue)(using tactic)

class Json(rootValue: Any, positions: Optional[Json.PositionIndex] = Unset)
extends Dynamic, Topical, Original:
  private[jacinta] def root: Json.Ast = Universal.cast[Json.Ast](rootValue)
  def positionIndex: Optional[Json.PositionIndex] = positions

  // Total field access used by the schema-typed navigation macros and by
  // internal optics: an absent `Json` for a missing key, never raising.
  private[jacinta] def selectField(field: String): Json =
    if root.isAbsent then Json.ast(Json.Ast(Unset))
    else root.objectIndexOf(field) match
      case -1    => Json.ast(Json.Ast(Unset))
      case index => Json(root.objectValue(index))

  // Total array access: an absent `Json` for an out-of-bounds index.
  private[jacinta] def selectIndex(index: Int): Json =
    if root.isArray && index >= 0 && index < root.arrayLength then Json(root.arrayElement(index))
    else Json.ast(Json.Ast(Unset))

  // Raising array access, preserving the behaviour of plain `json(i)`.
  private[jacinta] def indexValue(index: Int): Json raises Json.Error =
    Json(root.array.readUnchecked(index))

  // Array indexing. For a schema-typed `Json of List[E] from R` the navigation
  // macro yields `Json of E from R`; for a plain `Json` it indexes at runtime
  // (raising on a non-array or out-of-bounds index), exactly as before.
  transparent inline def apply(index: Int): Json = ${jacinta.internal.index('this, 'index)}

  // Dynamic field selection. For a schema-typed `Json of P from R` the macro
  // checks `P` has the field and yields `Json of <field-type> from R`; for a
  // plain `Json` it requires `Json is Dynamical` and reads the
  // field at runtime.
  transparent inline def selectDynamic(field: String): Json =
    ${jacinta.internal.select('this, 'field)}

  transparent inline def applyDynamic(field: String)(index: Int): Json =
    ${jacinta.internal.applied('this, 'field, 'index)}


  def update[value: anticipation.Encodable in Json](index: Int, value: value)
    ( using erased dynamical: (? >: Json) is Dynamical )
  :   Json raises Json.Error =

    if !root.isArray then raise(Json.Error(Reason.NotType(root.primitive, Json.Primitive.Array)))
    val n = root.arrayLength
    val updated = Array.allocate[Any](n)
    var i = 0

    while i < n do
      updated(i) =
        if i == index then value.encode.root else root.arrayElement(i)

      i += 1

    Json.ast(Json.Ast.arr(Array.freeze(updated)))


  // Total: a field is set or replaced, and a non-object carrier is a programming error
  // (`modify` has no path that raises).
  def updateDynamic(field: String)[value: anticipation.Encodable in Json](value: value)
    ( using erased dynamical: (? >: Json) is Dynamical )
  :   Json =

    modify(field, value.encode)


  def updateDynamic(field: String)[value](unset: Unset.type)
    ( using erased dynamical: (? >: Json) is Dynamical )
  :   Json =

    delete(field)


  private[jacinta] def modify(field: String, value: Json): Json =
    val arr = Universal.cast[Array[Any]^{}](root)

    root.objectIndexOf(field) match
      case -1 =>
        // The pairs alone: a table of the keys, after them, would not have the new one.
        val len = 2*root.objectSize
        val out = Array.allocate[Any](len + 2)
        out.place(arr, 0, 0, len)
        out(len) = field
        out(len + 1) = value.root
        Json.ast(Json.Ast(Array.freeze(out)))

      case index =>
        // The whole node, whose keys, and so any table of them, are as they were.
        val len = arr.length
        val out = Array.allocate[Any](len)
        out.place(arr, 0, 0, len)
        out(index*2 + 1) = value.root
        Json.ast(Json.Ast(Array.freeze(out)))

  private[jacinta] def delete(field: String): Json =
    val arr = Universal.cast[Array[Any]^{}](root)
    // The pairs alone: a table of the keys would name positions which the removal moves.
    val len = 2*root.objectSize

    root.objectIndexOf(field) match
      case -1 =>
        Json.ast(root)

      case index =>
        val out = Array.allocate[Any](len - 2)
        out.place(arr, 0, 0, index*2)
        out.place(arr, index*2 + 2, index*2, len - index*2 - 2)
        Json.ast(Json.Ast(Array.freeze(out)))

  def apply(field: Text): Json raises Json.Error =
    if root.isAbsent then Json.ast(Json.Ast(Unset))
    else root.objectIndexOf(field.s) match
      case -1    => Json.ast(Json.Ast(Unset))
      case index => Json(root.objectValue(index))

  // Plain using-parameters, de-sugared from `raises`/`tracks`: a context-function
  // result may not hide the capability-typed evidence.
  def as[value](using decodable: (value is distillate.Decodable in Json at Json.Focus)^)
    ( using Foci[Json.Focus], Tactic[Json.Error] )
  :   value =

    val result = decodable.decoded(this)
    val foci = summon[Foci[Json.Focus]]
    foci.supplement(foci.length, _.let(decodable.position(this, _)))
    result
