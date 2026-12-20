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

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*
import wisteria.*
import Tels.Polarity
import murmuration.to

// Constructors for fused `Encodable & Schematic` / `Decodable & Schematic`
// instances. The schema is taken from the codec itself (`Tel.Encodable` /
// `Tel.Decodable` *carry* a `Morphology`), never resolved independently, so the fused
// instance is coherent by construction — a gated or `… in Text`-branch codec
// always pairs with the schema for exactly what it reads/writes. The carried
// `Morphology` is reified into a `Tels.Type` here. Deliberately *methods*, not givens
// (a fused given is `<: Schematic`, so two would be ambiguous for a bare
// `Schematic` summon). Mirrors jacinta's `jsonSchematics`.
object telSchematics:
  def encodable[value](using encoder: value is Tel.Encodable)
  :   value is Encodable & Schematic in Tel over Tels.Type =

    new Encodable with Schematic:
      type Self = value
      type Form = Tel
      type Transport = Tels.Type
      def encoded(value: value): Tel = encoder.encoded(value)
      def schema(): Tels.Type = Tels2.reify(encoder.shape())

  def decodable[value](using decoder: value is Tel.Decodable)
  :   value is Decodable & Schematic in Tel over Tels.Type =

    new Decodable with Schematic:
      type Self = value
      type Form = Tel
      type Transport = Tels.Type
      def decoded(tel: Tel): value = decoder.decoded(tel)
      def schema(): Tels.Type = Tels2.reify(decoder.shape())

@unexported
object Tels2:
  // Reifies a codec's format-neutral `Morphology` (carried by `Tel.Encodable` /
  // `Tel.Decodable`) into a concrete `Tels.Type`. TEL records optionality and
  // repeatability on the *field*, so an `Opt` field becomes a `Loose` member and an
  // `Arr` (list/set) field a `Loose`/repeatable member whose type is the element's
  // schema (collections are repeated fields, per `#1291`, not wrapper structs).
  // Field keywords are camel→kebab-cased to match the encoding. A sum carries a
  // permissive `Any` shape; precise schemas come from the standalone `Schematic`.
  private[stratiform] def reify(shape: Morphology): Tels.Type = shape match
    case Morphology.Str | Morphology.Whole | Morphology.Real | Morphology.Bool | Morphology.Empty =>
      Tels.Scalar(Array.empty)

    case Morphology.Any        => Tels.Struct(Array.empty, Array.empty)
    case Morphology.OneOf(_)   => Tels.Struct(Array.empty, Array.empty)
    case Morphology.Opt(inner) => reify(inner)
    case Morphology.Arr(items) => reify(items)

    case Morphology.Dict(key, value) =>
      val entry =
        Tels.Struct
          ( Array
              ( Tels.Field(Polarity.Tight, Polarity.Implicit, t"key", reify(key), Unset),
                Tels.Field(Polarity.Tight, Polarity.Implicit, t"value", reify(value), Unset) ),
            Array.empty )

      Tels.Struct
        ( Array(Tels.Field(Polarity.Implicit, Polarity.Loose, t"entries", entry, Unset)),
          Array.empty )

    case Morphology.Obj(fields, required) =>
      val members: List[Tels.Member] = fields.map: (label, fieldShape) =>
        val repeatable = fieldShape match
          case Morphology.Arr(_) => Polarity.Loose
          case _                 => Polarity.Implicit

        val polarity = fieldShape match
          case Morphology.Arr(_) | Morphology.Opt(_) => Polarity.Loose

          case _ =>
            if required.has(label) then Polarity.Tight else Polarity.Loose

        Tels.Field
          ( polarity, repeatable, Tel.camelToKebab(label.s), reify(fieldShape), Unset )

      Tels.Struct(members.to[Array], Array.empty)

// Schema derivation for TEL: scalars map to `Tels.Scalar`, products to a
// `Tels.Struct` of `Field`s, collections to a `Struct` with a repeatable `item`
// field, and `Map` to repeatable `entries` of `key`/`value`. Mixed into `object
// Tels` so the givens sit in the `Transport` companion's implicit scope.
trait Tels2:
  // A type declaring a §21.7 encoding via the `Tel.Encoded` marker is a
  // scalar whose derived schema carries that encoding, so the AST and
  // staged BinTEL paths agree on its wire form by construction.
  given encoded: [value, name <: Label]
  =>  ( marker: value is Tel.Encoded[name] )
  =>  ( name0: ValueOf[name] )
  =>  value is Tels.Schematic over Tels.Type =
    () => Tels.Scalar(Array.empty, name0.value.tt)

  given text: Text is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given string: String is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given int: Int is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given long: Long is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given double: Double is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given boolean: Boolean is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)

  given optional: [inner <: value, value >: Unset.type: Mandatable to inner]
  =>  ( schematic: inner is Schematic over Tels.Type )
  =>  value is Tels.Schematic over Tels.Type =
    new Tels.Schematic:
      type Self = value
      def schema(): Tels.Type = schematic.schema()
      override def polarity: Tels.Polarity = Polarity.Loose

      override def schema(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.schemaOf(schematic, naming)

      override def fieldType(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.fieldTypeOf(schematic, naming)

      override def identities(seen: scala.collection.immutable.Set[Tels.Schematic.Identity]) =
        Tels.Schematic.identitiesOf(schematic, seen)

      override def layers
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   List[Tels.Layer] =

        Tels.Schematic.layersOf(schematic, seen, naming)

      override def definitions
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   Tels.Schematic.Definitions =

        Tels.Schematic.definitionsOf(schematic, seen, naming)

  // A `List`/`Set` field is a repeatable field whose type is the element's schema
  // (TEL repeats the field rather than wrapping it), so the schema node is the
  // element schema and the field is marked `Loose` (0+) and repeatable.
  given list: [value: Schematic over Tels.Type as schematic]
  =>  List[value] is Tels.Schematic over Tels.Type =
    new Tels.Schematic:
      type Self = List[value]
      def schema(): Tels.Type = schematic.schema()
      override def polarity: Tels.Polarity = Polarity.Loose
      override def repeatable: Tels.Polarity = Polarity.Loose

      override def schema(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.schemaOf(schematic, naming)

      override def fieldType(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.fieldTypeOf(schematic, naming)

      override def identities(seen: scala.collection.immutable.Set[Tels.Schematic.Identity]) =
        Tels.Schematic.identitiesOf(schematic, seen)

      override def layers
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   List[Tels.Layer] =

        Tels.Schematic.layersOf(schematic, seen, naming)

      override def definitions
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   Tels.Schematic.Definitions =

        Tels.Schematic.definitionsOf(schematic, seen, naming)

  given set: [value: Schematic over Tels.Type as schematic]
  =>  Set[value] is Tels.Schematic over Tels.Type =
    new Tels.Schematic:
      type Self = Set[value]
      def schema(): Tels.Type = schematic.schema()
      override def polarity: Tels.Polarity = Polarity.Loose
      override def repeatable: Tels.Polarity = Polarity.Loose

      override def schema(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.schemaOf(schematic, naming)

      override def fieldType(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.fieldTypeOf(schematic, naming)

      override def identities(seen: scala.collection.immutable.Set[Tels.Schematic.Identity]) =
        Tels.Schematic.identitiesOf(schematic, seen)

      override def layers
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   List[Tels.Layer] =

        Tels.Schematic.layersOf(schematic, seen, naming)

      override def definitions
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   Tels.Schematic.Definitions =

        Tels.Schematic.definitionsOf(schematic, seen, naming)

  given sequence: [value: Schematic over Tels.Type as schematic]
  =>  Sequence[value] is Tels.Schematic over Tels.Type =
    new Tels.Schematic:
      type Self = Sequence[value]
      def schema(): Tels.Type = schematic.schema()
      override def polarity: Tels.Polarity = Polarity.Loose
      override def repeatable: Tels.Polarity = Polarity.Loose

      override def schema(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.schemaOf(schematic, naming)

      override def fieldType(naming: Tels.Schematic.Naming): Tels.Type =
        Tels.Schematic.fieldTypeOf(schematic, naming)

      override def identities(seen: scala.collection.immutable.Set[Tels.Schematic.Identity]) =
        Tels.Schematic.identitiesOf(schematic, seen)

      override def layers
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   List[Tels.Layer] =

        Tels.Schematic.layersOf(schematic, seen, naming)

      override def definitions
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   Tels.Schematic.Definitions =

        Tels.Schematic.definitionsOf(schematic, seen, naming)

  // A map's `entries` struct has no record of its own to reference, so it stays inline: a
  // schema document cannot name it, and `Tels.Renderer` reports it as such.
  given map: [key: Schematic over Tels.Type as keys, value: Schematic over Tels.Type as values]
  =>  Map[key, value] is Tels.Schematic over Tels.Type =
    new Tels.Schematic:
      type Self = Map[key, value]

      def schema(): Tels.Type = schema(Tels.Schematic.Naming.simple)

      override def schema(naming: Tels.Schematic.Naming): Tels.Type =
        val keyType = Tels.Schematic.fieldTypeOf(keys, naming)
        val valueType = Tels.Schematic.fieldTypeOf(values, naming)

        val entry =
          Tels.Struct
            ( Array
                ( Tels.Field(Polarity.Implicit, Polarity.Implicit, t"key", keyType, Unset),
                  Tels.Field(Polarity.Implicit, Polarity.Implicit, t"value", valueType, Unset) ),
              Array.empty )

        Tels.Struct
          ( Array(Tels.Field(Polarity.Implicit, Polarity.Loose, t"entries", entry, Unset)),
            Array.empty )

      override def identities(seen: scala.collection.immutable.Set[Tels.Schematic.Identity]) =
        val left = Tels.Schematic.identitiesOf(keys, seen)
        left.reverse.unwind(Tels.Schematic.identitiesOf(values, seen))

      override def definitions
        ( seen:   scala.collection.immutable.Set[Tels.Schematic.Identity],
          naming: Tels.Schematic.Naming )
      :   Tels.Schematic.Definitions =

        val left = Tels.Schematic.definitionsOf(keys, seen, naming)
        val right = Tels.Schematic.definitionsOf(values, seen, naming)

        Tels.Schematic.Definitions
          ( left.records.reverse.unwind(right.records),
            left.selects.reverse.unwind(right.selects) )

  inline given schematic: [value: Reflection] => value is Tels.Schematic over Tels.Type =
    Tels.Derivation.derived

  // Assembles a self-contained `Tels` document whose root struct is the schema of
  // `value`, registering any `select` definitions the type contributes. A top-level
  // sum's schema is a `Reference`, so its document root is a struct with a single
  // select member referencing the registered `SelectDefinition`.
  //
  // Definitions are named by type: a type whose simple name is its own keeps it, and the types
  // of a group sharing one are qualified by their enclosing types (`PhraseCode`, `ElementCode`).
  // Two types the qualification cannot tell apart would be one definition, so the schema is
  // rejected as E210 here, where the types are known, rather than when a value fails to write
  // under it; and the assembled schema is checked as a hand-written one would be.
  def tels[value](name: Text)(using schematic: value is Tels.Schematic over Tels.Type)
  :   Tels raises Tel.Error =

    val naming = Tels.Schematic.Naming(schematic.identities(scala.collection.immutable.Set()))
    if !naming.ambiguous.nil then abort(Tel.Error(Tel.Error.Reason.DuplicateDefinition))

    val definitions = schematic.definitions(scala.collection.immutable.Set(), naming)

    // A type reached by several paths contributes its definition once per path.
    val records0 = Tels.Schematic.distinct(definitions.records, _.name)
    val selects = Tels.Schematic.distinct(definitions.selects, _.name)
    val layers = schematic.rootLayers(naming)

    // The root type's own record is registered only when some member references it — a
    // recursive type — since the document struct already declares its members.
    val rootRecord: Optional[Text] = schematic.fieldType(naming) match
      case Tels.Reference(reference) => reference
      case _                         => Unset

    def referenced(struct: Tels.Struct): List[Text] =
      struct.members.to[proscenium.List].bind:
        case Tels.Field(_, _, _, Tels.Reference(reference), _, _, _, _) => List(reference)
        case Tels.Field(_, _, _, nested: Tels.Struct, _, _, _, _)       => referenced(nested)
        case _                                                          => Nil

    val fromRecords: List[Text] =
      records0.bind: record => referenced(Tels.Struct(record.members, record.validators))

    val fromSelects: List[Text] = selects.bind: select =>
      select.variants.to[proscenium.List].bind: variant =>
        variant.variantType match
          case Tels.Reference(reference) => List(reference)
          case _                         => Nil

    val fromLayers: List[Text] = layers.bind: layer => referenced(layer.overlay)
    val references: List[Text] = fromRecords.reverse.unwind(fromSelects.reverse.unwind(fromLayers))

    val records = records0.filter: record =>
      rootRecord != record.name || references.has(record.name)

    val schema = schematic.schema(naming).absolve match
      case struct: Tels.Struct =>
        Tels
          ( name, struct, layers.to[Array], Unset, records.to[Array], Array.empty,
            selects.to[Array] )

      case Tels.Reference(reference) =>
        val member = Tels.SelectRef(Polarity.Implicit, Polarity.Implicit, reference)
        val root   = Tels.Struct(Array(member), Array.empty)
        Tels(name, root, layers.to[Array], Unset, records.to[Array], Array.empty, selects.to[Array])

    val defined = Tels.Schematic.defined(schema)
    Tels.Validation.checkBase(defined)

    // A layout is checked as that of a schema written by hand is, once its layers are
    // composed: a key which may be absent, an index over what is not a collection.
    if Tels.Schematic.laidOut(defined)
    then Tels.Validation.checkComposed(Tels.Layers.compose(defined))

    defined
