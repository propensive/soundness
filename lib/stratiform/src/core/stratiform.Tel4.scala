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
import fulminate.*
import gossamer.*
import murmuration.to
import polyvinyl.*
import polyvinyl.Specification.{Member, Multiplicity}
import prepositional.*
import rudiments.*
import vacuous.*

// Holds `Tel.Provider`, the type provider over a TEL schema. Its own layer in `Tel`'s companion
// chain so that `Tel.scala` need not carry it, and so that it precedes nothing: it contributes
// no givens for `Tel` itself.
@unexported
trait Tel4:
  // A polyvinyl `Specification` over a TEL schema. Each `Tel.Provider` binds a `Tels` schema to a
  // structurally-typed `Record` whose accessor fields are derived from the schema's document
  // struct, one field per `Field` member at the root, a nested record per reference to a record
  // definition.
  //
  // Usage:
  //   object MyRecords extends Tel.Provider(myTels):
  //     transparent inline def record(tel: Tel): Record = ${build('tel)}
  //
  //   val r = MyRecords.record(myTel)
  //   r.name: Text     // for a `field name String` Scalar
  //   r.`first-name`   // for a kebab-cased field
  //
  // The mapping from TEL validators to Scala types is provided by the `Intensional` instances in
  // the companion: "string", "identifier", "type-name" → `Text`; "sigil" → `Char`; "flag" →
  // `Boolean`. An optional field (`required` polarity `Loose`, or one a layer introduced) reads
  // as `Optional[T]`, and a repeatable one (`repeatable` polarity `Loose`) as `List[T]`.
  object Provider:
    // A Tel returned from `access` is "absent" iff its wrapped Compound has an empty keyword —
    // `Tel.empty` is the sentinel returned when a field is missing. Concrete present-but-no-value
    // cases (e.g. a Flag) have a non-empty keyword.
    private def absent(tel: Tel): Boolean = tel.keyword.nil

    given string: ("string" is Intensional in Tel.Provider from Tel to Text) =
      Intensional(_.primaryAtom)

    given identifier: ("identifier" is Intensional in Tel.Provider from Tel to Text) =
      Intensional(_.primaryAtom)

    given typeName: ("type-name" is Intensional in Tel.Provider from Tel to Text) =
      Intensional(_.primaryAtom)

    // A sigil is a single character; any other atom fails through the `Tactic` of the code
    // reading the field
    given sigil: Intensional.Reading["sigil", Tel.Provider, Tel, Char, Tel.Provider.Error] =
      Intensional.Reading: (tel, _) =>
        val text = tel.primaryAtom

        if text.length == 1 then Primitive.charAt(text, 0)
        else abort(Tel.Provider.Error(Tel.Provider.Error.Reason.NotSigil(text)))

    // A Flag field is satisfied when the schema declares the keyword *and* the parsed document
    // contains a compound with that keyword. Polyvinyl's accessor calls our `access` first,
    // which returns `Tel.empty` for an absent field; the Intensional below maps an absent Tel to
    // `false` and a present one to `true`.
    given flag: ("flag" is Intensional in Tel.Provider from Tel to Boolean) =
      Intensional(!absent(_))

    given tel: ("tel" is Intensional in Tel.Provider from Tel to Tel) = Intensional(identity)

    object Error:
      enum Reason(val number: Int) extends Clarification derives Discernible:
        case Absent(name: Text)    extends Reason(1)
        case NotSigil(value: Text) extends Reason(2)

      given communicable: Reason is Communicable =
        case Reason.Absent(name)    => m"the field $name is required"
        case Reason.NotSigil(value) => m"the value $value is not a single character"

    // A document which does not conform to the schema a `Tel.Provider` reads it by, as one of a
    // record's fields is read
    case class Error(reason: Tel.Provider.Error.Reason)(using Diagnostics)
    extends fulminate.Error(118, 10, reason.number)
      ( m"the TEL did not conform to its schema because $reason" )

    // Walk a Tels.Struct to produce the polyvinyl `Member` map. Each Field at the top level
    // contributes one entry whose `fieldType` names the Intensional instance to look up. A
    // member absent from `base` — the struct as the schema's base declares it, before any layer
    // — was introduced by a layer, and is optional whatever the layer declares: a document
    // composed without that layer omits it.
    //
    // `within` names the records this struct lies within. A record which contains itself is
    // not described again, since a type cannot go on for ever: it reads as its `Tel`.
    def fieldsOf
      ( struct: Tels.Struct, schema: Tels, base: Optional[Tels] = Unset,
        baseStruct: Optional[Tels.Struct] = Unset, within: List[Text] = Nil )
    :   List[(Text, Member)] =

      val declared: Set[Text] =
        baseStruct.lay(Set()): struct =>
          struct.members.sweep { case field: Tels.Field => field.keyword }.to[Set]

      List.build[(Text, Member)]: list =>
        struct.members.each:
          case field: Tels.Field =>
            val layered = base.present && !declared.has(field.keyword)
            list.add(field.keyword -> memberOf(field, schema, base, layered, within))

          // A select member is one of its definition's variants, each a field of its own
          // keyword, optional since any one of them may be the one present
          case select: Tels.SelectRef =>
            schema.selects.seek(_.name == select.reference).let: definition =>
              definition.variants.each: variant =>
                val multiplicity =
                  if select.repeatable == Tels.Polarity.Loose then Multiplicity.Many
                  else Multiplicity.Optional

                list.add:
                  variant.keyword ->
                    typeMember(variant.variantType, schema, base, multiplicity, within)

          case _ => ()

    // Map a single Tels.Field to its polyvinyl Member representation. A repeatable field
    // (`repeatable` = Loose) reads every occurrence; otherwise an optional one (`required` =
    // Loose, or introduced by a layer) reads as `Optional`. A scalar's first validator name is
    // the label its `Intensional` is found by, so a custom validator reads through a given of
    // that label in scope where `record` is called.
    //
    // Since §21.8 made `validate` optional, a scalar may be constrained by patterns alone; it
    // then has no validator name to key on and falls back to `string`, which is right — a
    // pattern narrows the accepted text but does not change its Scala representation.
    private def memberOf
      ( field:   Tels.Field,
        schema:  Tels,
        base:    Optional[Tels],
        layered: Boolean,
        within:  List[Text] )
    :   Member =

      val multiplicity =
        if field.repeatable == Tels.Polarity.Loose then Multiplicity.Many
        else if layered || field.required == Tels.Polarity.Loose then Multiplicity.Optional
        else Multiplicity.One

      typeMember(field.fieldType, schema, base, multiplicity, within)

    // The member reading a value of a TEL type. A flag is never optional: it reads `false` when
    // absent. An inline struct, or a reference to a record definition, is a nested record.
    private def typeMember
      ( fieldType:    Tels.Type,
        schema:       Tels,
        base:         Optional[Tels],
        multiplicity: Multiplicity,
        within:       List[Text] )
    :   Member =

      def scalar(validators: Array[Text]^{}): Member =
        Member.Value(validators.head.or("string"), Nil, multiplicity)

      fieldType match
        case s: Tels.Scalar => scalar(s.validators)
        case Tels.Flag      => Member.Value("flag")

        case Tels.Reference(name) if within.has(name) =>
          Member.Value("tel", Nil, multiplicity)

        case Tels.Reference(name) =>
          schema.scalars.seek(_.name == name).lay:
            schema.records.seek(_.name == name).lay(Member.Value("tel", Nil, multiplicity)):
              rec =>
                // The record as the base declares it, if it does: a record a layer introduced
                // has every member optional, and one a layer refined has its additions optional.
                val baseRecord: Optional[Tels.Struct] = base.let: base =>
                  base.records.seek(_.name == name)
                  . let: record => Tels.Struct(record.members, record.validators)
                  . or(Tels.Struct(Array.empty, Array.empty))

                val members = Tels.Struct(rec.members, rec.validators)
                val fields = fieldsOf(members, schema, base, baseRecord, name :: within)
                Member.Record(fields, multiplicity)

          . apply: sc => scalar(sc.validators)

        case struct: Tels.Struct =>
          Member.Record(fieldsOf(struct, schema, base, Unset, within), multiplicity)

  abstract class Provider(val tels: Tels) extends Specification:
    type Origin = Tel
    type Form = Tel.Provider
    type Failure = Tel.Provider.Error

    // The schema's base — before any layer — and its full composition. A member the full
    // composition declares and the base does not was introduced by a layer, and reads as
    // optional.
    //
    // Both are composed once: by the `record`/`tuple` macro, which reports a schema which does
    // not compose as a compile error at the use site, and otherwise at the first use, where a
    // schema never composed at expansion is a defect of the provider.
    private lazy val composition: Attempt[(Tels, Tels), Specification.Error] =
      given Diagnostics = Diagnostics.omit

      attempt[Specification.Error]:
        mitigate:
          case error: Tel.Error =>
            Specification.Error(error.message)(using error.diagnostics)

          case error: Tels.Resolution.Error =>
            Specification.Error(error.message)(using error.diagnostics)

        . protect((Tels.Layers.compose(tels, List()), Tels.Layers.compose(tels)))

    private def composed: Tels = composition match
      case Attempt.Success((_, composed)) => composed
      case Attempt.Failure(error)         => panic(error.message)

    def fields(using Tactic[Specification.Error]): List[(Text, Member)] = composition match
      case Attempt.Success((base, composed)) =>
        Tel.Provider.fieldsOf(composed.document, composed, base, base.document)

      case Attempt.Failure(error) =>
        abort(error)

    // The layers whose root members a document carries — the layers a value built from it was
    // composed with, for a writer serving an acceptance.
    def layersOf(tel: Tel): List[Text] =
      tels.layers.to[proscenium.List].filter: layer =>
        layer.overlay.members.exists:
          case field: Tels.Field => tel.field(field.keyword).present
          case _                 => false

      . map(_.name)

    // The acceptance a reader of these records sends (BinTEL §8.4): the base alone is the
    // requirement, every layer is offered, and the base in self-contained mode is the fallback.
    def acceptance(lineage: SchemaSignature.Lineage)
      ( using Tactic[Bintel.Error], Tactic[Tels.Resolution.Error], Tactic[Tel.Acceptance.Error] )
    :   Tel.Acceptance =

      val components =
        lineage.layers.map: layer => Tel.Acceptance.Component(lineage.prefixOf(layer.hash))

      val requirement = Tel.Acceptance.Signature(lineage.signature(List()))

      Tel.Acceptance
        ( Tel.Acceptance.Alternative(requirement, components = components),
          Tel.Acceptance.Alternative(requirement, selfContained = true) )

    // A document received in reply to `acceptance`, presented for `record` with every layer the
    // writer included: resolved against the library, decoded under its composed schema. `Unset`
    // when no alternative's schema is a supertype of the document's.
    def receive(acceptance: Tel.Acceptance, library: SchemaSignature.Library, data: Data)
      ( using Tactic[Bintel.Error], Tactic[Tels.Resolution.Error] )
    :   Optional[Tel] =

      val framed = Bintel.unframe(data)

      Tel.Acceptance.served(acceptance, library, framed.signature).let: reading =>
        val element = Bintel.decode(framed.body, reading.document, Tel.Codec.Bindings.builtins)
        Bintel.present(element, reading.document)

    def access(name: Text, tel: Tel)(using Tactic[Tel.Provider.Error]): Tel =
      tel.field(name).or(Tel.empty)

    def absent(tel: Tel): Boolean = tel.keyword.nil

    // Every keyword the composed schema declares as a flag, anywhere: a flag is never absent,
    // since its absence reads as `false`
    private lazy val flags: scala.collection.immutable.Set[Text] =
      val found = scala.collection.immutable.Set.newBuilder[Text]

      def within(members: Array[Tels.Member]^{}): Unit = members.each:
        case Tels.Field(_, _, keyword, Tels.Flag, _, _, _, _)     => found += keyword
        case Tels.Field(_, _, _, struct: Tels.Struct, _, _, _, _) => within(struct.members)
        case _                                                    => ()

      within(composed.document.members)
      composed.records.each: record => within(record.members)

      composed.selects.each: select =>
        select.variants.each:
          case Tels.Variant(keyword, Tels.Flag, _) => found += keyword
          case _                                   => ()

      found.result()

    // A required field which is absent fails as it is read, rather than reading as empty text;
    // a flag's absence is its `false`
    override def required(name: Text, tel: Tel)(using Tactic[Tel.Provider.Error]): Tel =
      if absent(tel) && !flags.contains(name)
      then abort(Tel.Provider.Error(Tel.Provider.Error.Reason.Absent(name)))
      else tel

    def repeated(name: Text, tel: Tel)(using Tactic[Tel.Provider.Error]): List[Tel] =
      tel.fields(name).to[List]
