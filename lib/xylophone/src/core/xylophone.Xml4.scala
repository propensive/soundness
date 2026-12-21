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

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import polyvinyl.*
import prepositional.*
import rudiments.*
import symbolism.*
import turbulence.read
import vacuous.*
import zephyrine.*
import murmuration.to
import polyvinyl.Specification.{Member, Multiplicity}

// The decoding shared by `Xml.Provider`'s readers, in a module of its own: one nested in the
// provider would make each reader capture it.
private[xylophone] object Xml4:
  import Xml.Provider.Error.Reason.{Absent, Malformed}

  // The `Tactic` for an `Xml.Error` met while reading a field, raising it through the field's
  // own `Tactic` as `Xml.Provider.Error`, so that every field of a record fails in one way
  def decoding(using tactic: Tactic[Xml.Provider.Error]): Tactic[Xml.Error]^{tactic} =
    tactic.contramap: error =>
      val reason = error.reason match
        case Xml.Error.Reason.Malformed(text, expected)     => Malformed(text, expected)
        case Xml.Error.Reason.Untextual(expected)           => Malformed(Unset, expected)
        case Xml.Error.Reason.Absent(expected)              => Absent(expected)
        case Xml.Error.Reason.AbsentProduct(product)        => Absent(product)
        case Xml.Error.Reason.AbsentVariant(sum)            => Absent(sum)
        case Xml.Error.Reason.UnknownVariant(variant, sum)  => Malformed(variant, sum)
        case Xml.Error.Reason.Empty                         => Malformed(Unset, t"text")
        case Xml.Error.Reason.Missing                       => Absent(t"value")

      Xml.Provider.Error(reason)(using error.diagnostics)

  // The text content of a leaf: an element's text nodes concatenated, or an attribute's value
  // as a `Xml.Text`; `Unset` for the absent sentinel
  def content(xml: Xml): Optional[Text] = xml match
    case _ if Universal.eq(xml, Xml.Absent) => Unset
    case Xml.Text(text)                     => text
    case Xml.Fragment(node: Xml.Node)       => content(node)

    case element: Xml.Element =>
      val builder = TextBuilder()

      element.children.extent.each: index =>
        element.children(index) match
          case Xml.Text(text)  => builder.append(text)
          case Xml.Cdata(text) => builder.append(text)
          case _               => ()

      builder()

    case _ =>
      Unset

  // A value's text, or the value read as a builtin type, failing as `decoding` does. A
  // decoder for `Xml` captures the `Tactic` it is given, so each is found at its own type, where
  // `decoding` is in scope, rather than summoned at an abstract one. Text is read directly: the
  // decoder for it is the generic one, which cannot be given a tracked `Tactic`.
  def text(xml: Xml)(using Tactic[Xml.Provider.Error]): Text =
    if Universal.eq(xml, Xml.Absent) then abort(Xml.Provider.Error(Absent(t"value")))
    else content(xml).or(abort(Xml.Provider.Error(Malformed(Unset, t"text"))))

  def boolean(xml: Xml)(using Tactic[Xml.Provider.Error]): Boolean =
    given Tactic[Xml.Error] = decoding
    xml.as[Boolean]

  def int(xml: Xml)(using Tactic[Xml.Provider.Error]): Int =
    given Tactic[Xml.Error] = decoding
    xml.as[Int]

  def long(xml: Xml)(using Tactic[Xml.Provider.Error]): Long =
    given Tactic[Xml.Error] = decoding
    xml.as[Long]

  def short(xml: Xml)(using Tactic[Xml.Provider.Error]): Short =
    given Tactic[Xml.Error] = decoding
    xml.as[Short]

  def byte(xml: Xml)(using Tactic[Xml.Provider.Error]): Byte =
    given Tactic[Xml.Error] = decoding
    xml.as[Byte]

  def double(xml: Xml)(using Tactic[Xml.Provider.Error]): Double =
    given Tactic[Xml.Error] = decoding
    xml.as[Double]

  def float(xml: Xml)(using Tactic[Xml.Provider.Error]): Float =
    given Tactic[Xml.Error] = decoding
    xml.as[Float]

// The lowest layer of `Xml`'s companion, holding the type provider over an XML Schema. It
// contributes no givens for `Xml` itself.
trait Xml4:
  // A polyvinyl type provider driven by an XML Schema: `object PurchaseOrder extends
  // Xml.Provider(cp"/xsd/po.xsd")` reads the schema at compiletime, and `PurchaseOrder.record(xml)`
  // is a record with one typed member per child element and attribute of the schema's root
  // element — `record.shipTo.name`, `record.items.item.map(_.quantity)` — checked by the
  // compiler against the schema.
  //
  // Child elements and attributes become fields by local name; an attribute that shares a
  // name with a child element is reached as `` `@name` ``, and the text of an element with
  // simple content and attributes as `text` (`` `#text` `` if an attribute is called `text`).
  // `minOccurs="0"` and `nillable` fields are `Optional`; `maxOccurs` above one gives a `List`;
  // each alternative of a `choice` is `Optional`. Builtin types read as `Text`, `Boolean`,
  // `Int`, `Long`, `Double`, and — through anticipation's interfaces — as instants, dates,
  // durations and URLs; `xs:list` types read as `List[Text]`; `anyType`, `xs:any`, recursive
  // and unresolved types read as raw `Xml`. Facets (`enumeration`, `pattern`, bounds, lengths,
  // digits) are checked as a field is read, raising `Xml.Provider.Error`.
  //
  // The provider reads instance documents by resolved name: a child is matched in the schema's
  // target namespace when the schema qualifies it (`elementFormDefault`, `form`, or a `ref` to
  // a global element), and in no namespace otherwise, whatever prefixes the document uses.
  // The lower-priority readers of the temporal and URI builtins: as `Text`, for when no
  // interface (`instantInterfaces.…`, `urlInterfaces.soundnessUrl`) is in scope to instantiate
  // them
  trait Provider2:
    // Every reader which can fail is a `Reader`, raising `Xml.Provider.Error` through the
    // `Tactic` of the code reading the field. A reader's givens are declared at that class type:
    // see `Intensional.Reading`.
    type Reader[label <: Label, result] =
      Intensional.Reading[label, Xml.Provider, Xml, result, Xml.Provider.Error]

    given dateTimeText: Reader["dateTime", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)
    given dateText: Reader["date", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)
    given timeText: Reader["time", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)
    given durationText: Reader["duration", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)
    given anyUriText: Reader["anyURI", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)

  object Provider extends Provider2:

    given string: Reader["string", Text] = Intensional.Reading: (xml, _) => Xml4.text(xml)
    given boolean: Reader["boolean", Boolean] = Intensional.Reading: (xml, _) => Xml4.boolean(xml)
    given int: Reader["int", Int] = Intensional.Reading: (xml, _) => Xml4.int(xml)
    given long: Reader["long", Long] = Intensional.Reading: (xml, _) => Xml4.long(xml)
    given short: Reader["short", Short] = Intensional.Reading: (xml, _) => Xml4.short(xml)
    given byte: Reader["byte", Byte] = Intensional.Reading: (xml, _) => Xml4.byte(xml)
    given double: Reader["double", Double] = Intensional.Reading: (xml, _) => Xml4.double(xml)
    given float: Reader["float", Float] = Intensional.Reading: (xml, _) => Xml4.float(xml)

    // `xs:decimal` reads as a `Double` for now
    given decimal: Reader["decimal", Double] = Intensional.Reading: (xml, _) => Xml4.double(xml)

    given xml: ("xml" is Intensional in Xml.Provider from Xml to Xml) = Intensional(identity(_))

    // An `xs:list` type: whitespace-separated tokens
    given tokens: ("tokens" is Intensional in Xml.Provider from Xml to List[Text]) =
      Intensional: xml => splitTokens(Xml4.content(xml).or(t""))

    private def splitTokens(text: Text): List[Text] =
      val words = text.s.trim.nn.split("\\s+").nn
      val parts = scala.collection.immutable.ArraySeq.unsafeWrapArray(words)
      List.from(parts.toList.filter(_.nn.nonEmpty).map(_.nn.tt))

    // The temporal and URI builtins read their text through the domain type's `Instantiable`,
    // found where the record is read, so a value it rejects fails through the `Tactic` its
    // interface was given there
    given dateTime: [instant: Instantiable across Instants from Text]
    =>  Reader["dateTime", instant] =
      Intensional.Reading: (xml, _) => Xml4.text(xml).instantiate

    given date: [date: Instantiable across Dates from Text] => Reader["date", date] =
      Intensional.Reading: (xml, _) => Xml4.text(xml).instantiate

    given time: [time: Instantiable across Times from Text] => Reader["time", time] =
      Intensional.Reading: (xml, _) => Xml4.text(xml).instantiate

    given duration: [duration: Instantiable across Durations from Text]
    =>  Reader["duration", duration] =
      Intensional.Reading: (xml, _) => Xml4.text(xml).instantiate

    given anyUri: [url: Instantiable across Urls from Text] => Reader["anyURI", url] =
      Intensional.Reading: (xml, _) => Xml4.text(xml).instantiate

    private def fail(reason: Xml.Provider.Error.Reason)(using Tactic[Xml.Provider.Error]): Nothing =
      abort(Xml.Provider.Error(reason))

    // The facets of a restricted member travel as `key=value` parameters: `min`, `max`, `xmin`
    // and `xmax` (exclusive) bounds, `minLength`, `maxLength`, `length`, `pattern`, `enum`
    // (alternatives separated by `|`), `totalDigits` and `fractionDigits`.
    private class Facets(params: List[Text]):
      import symbolism.+

      private val pairs: Map[Text, List[Text]] =
        Map.build[Text, List[Text]]: pairs =>
          params.each: param =>
            param.offsetOf(t"=").let: equals =>
              if equals != Prim then
                val key = param.before(equals)
                pairs(key) = pairs.fetch(key, Nil) + List(param.after(equals))

      def apply(key: Text): Optional[Text] = all(key) match
        case first :: _ => first
        case _          => Unset

      def all(key: Text): List[Text] = pairs.at(key).or(Nil)

      // The checks every restricted type shares: length, pattern and enumeration on the text
      def textual(value: Text)(using Tactic[Xml.Provider.Error]): Unit =
        val length = value.length

        def badLength(minimum: Optional[Text], maximum: Optional[Text]): Nothing =
          fail(Xml.Provider.Error.Reason.LengthOutOfRange(value, minimum, maximum))

        apply(t"minLength").let: minimum =>
          if length < Integer.parseInt(minimum.s) then badLength(minimum, apply(t"maxLength"))

        apply(t"maxLength").let: maximum =>
          if length > Integer.parseInt(maximum.s) then badLength(apply(t"minLength"), maximum)

        apply(t"length").let: exact =>
          if length != Integer.parseInt(exact.s) then badLength(exact, exact)

        all(t"pattern").each: pattern =>
          if !java.util.regex.Pattern.matches(pattern.s, value.s)
          then fail(Xml.Provider.Error.Reason.PatternMismatch(value, pattern))

        apply(t"enum").let: enumeration =>
          val permitted = enumeration.cut(t"|")

          if !permitted.has(value)
          then fail(Xml.Provider.Error.Reason.NotPermitted(value, permitted))

      def bounds[number](value: Text, number: number, parse: Text => number)
        ( using Tactic[Xml.Provider.Error], scala.math.Ordering[number] )
      :   Unit =

        import scala.math.Ordering.Implicits.infixOrderingOps

        def outside: Nothing =
          val minimum = apply(t"min").or(apply(t"xmin"))
          val maximum = apply(t"max").or(apply(t"xmax"))
          fail(Xml.Provider.Error.Reason.OutOfRange(value, minimum, maximum))

        apply(t"min").let: minimum => if number < parse(minimum) then outside
        apply(t"max").let: maximum => if number > parse(maximum) then outside
        apply(t"xmin").let: minimum => if number <= parse(minimum) then outside
        apply(t"xmax").let: maximum => if number >= parse(maximum) then outside

      def digits(value: Text)(using Tactic[Xml.Provider.Error]): Unit =
        val text = value.s.trim.nn.stripPrefix("-").stripPrefix("+")
        val point = text.indexOf('.')
        val integral = if point < 0 then text else text.substring(0, point).nn
        val fraction = if point < 0 then "" else text.substring(point + 1).nn
        val total = integral.count(_.isDigit) + fraction.count(_.isDigit)

        def tooMany: Nothing =
          val total = apply(t"totalDigits")
          val fraction = apply(t"fractionDigits")
          fail(Xml.Provider.Error.Reason.TooManyDigits(value, total, fraction))

        apply(t"totalDigits").let: limit => if total > Integer.parseInt(limit.s) then tooMany

        apply(t"fractionDigits").let: limit =>
          if fraction.count(_.isDigit) > Integer.parseInt(limit.s) then tooMany

    // The fallible readers are named classes with class-typed givens: a given typed with a
    // refinement over `any` would make every provider object a capability.
    class RestrictedText extends Intensional.Fallible:
      type Self = "string!"
      type Origin = Xml
      type Form = Xml.Provider
      type Result = Text
      type Error = Xml.Provider.Error

      def transform(xml: Xml, params: List[Text])(using Tactic[Xml.Provider.Error]): Text =
        val value = Xml4.text(xml)
        Facets(params).textual(value)
        value

    class RestrictedInt extends Intensional.Fallible:
      type Self = "int!"
      type Origin = Xml
      type Form = Xml.Provider
      type Result = Int
      type Error = Xml.Provider.Error

      def transform(xml: Xml, params: List[Text])(using Tactic[Xml.Provider.Error]): Int =
        val text = Xml4.text(xml)
        val value = Xml4.int(xml)
        val facets = Facets(params)
        facets.textual(text)
        facets.bounds(text, value, _.s.trim.nn.toInt)
        facets.digits(text)
        value

    class RestrictedLong extends Intensional.Fallible:
      type Self = "long!"
      type Origin = Xml
      type Form = Xml.Provider
      type Result = Long
      type Error = Xml.Provider.Error

      def transform(xml: Xml, params: List[Text])(using Tactic[Xml.Provider.Error]): Long =
        val text = Xml4.text(xml)
        val value = Xml4.long(xml)
        val facets = Facets(params)
        facets.textual(text)
        facets.bounds(text, value, _.s.trim.nn.toLong)
        facets.digits(text)
        value

    class RestrictedDouble extends Intensional.Fallible:
      type Self = "double!"
      type Origin = Xml
      type Form = Xml.Provider
      type Result = Double
      type Error = Xml.Provider.Error

      def transform(xml: Xml, params: List[Text])(using Tactic[Xml.Provider.Error]): Double =
        val text = Xml4.text(xml)
        val value = Xml4.double(xml)
        val facets = Facets(params)
        facets.textual(text)
        facets.bounds(text, value, _.s.trim.nn.toDouble)
        facets.digits(text)
        value

    given restrictedText: RestrictedText = RestrictedText()
    given restrictedInt: RestrictedInt = RestrictedInt()
    given restrictedLong: RestrictedLong = RestrictedLong()
    given restrictedDouble: RestrictedDouble = RestrictedDouble()

    // The fields of the schema's root element, with the namespaces its child elements and
    // attributes are expected in, keyed by parent and child local name
    case class Layout
      ( fields:     List[(Text, Member)],
        elements:   Map[(Text, Text), Optional[Text]],
        attributes: Map[(Text, Text), Optional[Text]] )

    def layout(xsd: Xsd, root: Optional[Text]): Layout = Walk(xsd).layout(root)

    def fieldsOf(xsd: Xsd, root: Optional[Text]): List[(Text, Member)] = layout(xsd, root).fields

    // The walk from an XML Schema to polyvinyl members. Names are followed by lookup; a type or
    // global element met again on the way down is recursive, and reads as raw `Xml`.
    private class Walk(xsd: Xsd):
      import Xsd.{AttributeUse, Builtin, Content, Facet, Particle, SimpleType, TypeRef}

      private val elementNames: Registry.Shared[(Text, Text), Optional[Text]] = Registry.Shared()
      private val attributeNames: Registry.Shared[(Text, Text), Optional[Text]] = Registry.Shared()

      private type Bag = Register[Text, Member]

      // The names met on the way down, on the stdlib set for its `+`
      private type Seen = scala.collection.immutable.Set[Text]

      def layout(root: Optional[Text]): Layout =
        val names = xsd.elements.keys.to[List]

        // The root is the sole global element, or the sole one with complex content — a
        // schema often also declares the simple elements its types refer to
        val rootName: Text = root.or:
          val complex = names.filter: name => xsd.element(name).lay(false)(hasComplexContent(_))

          (names, complex) match
            case (List(name), _) => name
            case (_, List(name)) => name
            case _ if names.nil  => panic(m"the XML Schema declares no global element")

            case _ =>
              panic:
                m"""
                  the XML Schema declares the global elements ${names.join(t", ")}; pass `root =`
                  to choose one
                """

        val declaration = xsd.element(rootName).or:
          panic(m"the XML Schema declares no global element $rootName")

        val fields = member(declaration, rootName, scala.collection.immutable.Set(rootName)) match
          case Member.Record(fields, _) => fields

          case _ =>
            panic(m"the root element $rootName does not have complex content")

        Layout
          ( fields,
            elementNames(_.snapshot()),
            attributeNames(_.snapshot()) )

      private def hasComplexContent(declaration: Xsd.ElementDecl): Boolean =
        declaration.typeRef match
          case TypeRef.Inline(_: Xsd.ComplexType) => true

          case TypeRef.Named(name) =>
            xsd.resolve(name).let(_.isInstanceOf[Xsd.ComplexType]).or(false)

          case _                                  => false

      private def expectedNamespace(qualified: Boolean): Optional[Text] =
        if qualified then xsd.targetNamespace else Unset

      // The member of an element declaration, whose type is named, inline, or absent
      private def member(declaration: Xsd.ElementDecl, local: Text, seen: Seen): Member =
        declaration.ref match
          case ref: Xml.Name =>
            if !xsd.local(ref) || seen.contains(ref.local) then Member.Value(t"xml")
            else xsd.element(ref.local).lay(Member.Value(t"xml")): global =>
              member(global, ref.local, seen + ref.local)

          case _ =>
            declaration.typeRef match
              case TypeRef.Named(name)        => named(name, local, seen)
              case TypeRef.Inline(definition) => typed(definition, local, seen)
              case _                          => Member.Value(t"xml")

      private def named(name: Xml.Name, local: Text, seen: Seen): Member =
        xsd.builtin(name).lay(complexNamed(name, local, seen))(builtin(_, Nil))

      private def complexNamed(name: Xml.Name, local: Text, seen: Seen): Member =
        val key = t"type:${name.local}"

        if !xsd.local(name) || seen.contains(key) then Member.Value(t"xml")
        else xsd.resolve(name).lay(Member.Value(t"xml"))(typed(_, local, seen + key))

      private def typed(definition: Xsd.Type, local: Text, seen: Seen): Member =
        definition match
          case simple: SimpleType         => simpleMember(simple, Nil, seen)
          case complex: Xsd.ComplexType   => complexMember(complex, local, seen)

      // A simple type as a value member: the builtin at the base of the restriction chain,
      // with the facets accumulated along it
      private def simpleMember(simple: SimpleType, facets: List[Facet], seen: Seen): Member =
        simple match
          case SimpleType.Builtin(base) => builtin(base, facets)

          case SimpleType.Restriction(base, own) =>
            val combined = own + facets

            base match
              case TypeRef.Inline(simple: SimpleType) => simpleMember(simple, combined, seen)
              case TypeRef.Inline(_)                  => Member.Value(t"xml")

              case TypeRef.Named(name) =>
                xsd.builtin(name).lay(restrictedNamed(name, combined, seen))(builtin(_, combined))

          case SimpleType.Sequence(_) => Member.Value(t"tokens")
          case SimpleType.Union(_)    => Member.Value(t"string")

      private def restrictedNamed(name: Xml.Name, facets: List[Facet], seen: Seen): Member =
        val key = t"type:${name.local}"

        if !xsd.local(name) || seen.contains(key) then Member.Value(t"xml")
        else xsd.resolve(name) match
          case simple: SimpleType => simpleMember(simple, facets, seen + key)
          case _                  => Member.Value(t"xml")

      // The label and implied bounds of a builtin, then the facets as parameters
      private def builtin(base: Builtin, facets: List[Facet]): Member =
        val labelled: (Text, List[Text]) = base match
          case Builtin.Boolean            => (t"boolean", Nil)
          case Builtin.Int                => (t"int", Nil)
          case Builtin.Short              => (t"short", Nil)
          case Builtin.Byte               => (t"byte", Nil)
          case Builtin.UnsignedByte       => (t"int!", List(t"min=0", t"max=255"))
          case Builtin.UnsignedShort      => (t"int!", List(t"min=0", t"max=65535"))
          case Builtin.Integer            => (t"long", Nil)
          case Builtin.Long               => (t"long", Nil)
          case Builtin.UnsignedInt        => (t"long!", List(t"min=0", t"max=4294967295"))
          case Builtin.UnsignedLong       => (t"long!", List(t"min=0"))
          case Builtin.NonNegativeInteger => (t"long!", List(t"min=0"))
          case Builtin.PositiveInteger    => (t"long!", List(t"min=1"))
          case Builtin.NonPositiveInteger => (t"long!", List(t"max=0"))
          case Builtin.NegativeInteger    => (t"long!", List(t"max=-1"))
          case Builtin.Decimal            => (t"decimal", Nil)
          case Builtin.Double             => (t"double", Nil)
          case Builtin.Float              => (t"float", Nil)
          case Builtin.DateTime           => (t"dateTime", Nil)
          case Builtin.Date               => (t"date", Nil)
          case Builtin.Time               => (t"time", Nil)
          case Builtin.Duration           => (t"duration", Nil)
          case Builtin.AnyUri             => (t"anyURI", Nil)
          case Builtin.NmTokens           => (t"tokens", Nil)
          case Builtin.IdRefs             => (t"tokens", Nil)
          case Builtin.Entities           => (t"tokens", Nil)
          case Builtin.AnyType            => (t"xml", Nil)
          case Builtin.AnySimpleType      => (t"string", Nil)
          case _                          => (t"string", Nil)

        val (label, implied) = labelled
        val params = implied + facetParams(facets)

        if params.nil then Member.Value(label)
        else
          val restricted = label.s match
            case "string" | "string!"                       => t"string!"
            case "int" | "short" | "byte" | "int!"          => t"int!"
            case "long" | "long!"                           => t"long!"
            case "decimal" | "double" | "float" | "double!" => t"double!"
            case _                                          => label

          if restricted == label && !label.ends(t"!") then Member.Value(label)
          else Member.Value(restricted, params)

      private def facetParams(facets: List[Facet]): List[Text] = facets.map:
        case Facet.Enumeration(values)    => t"enum=${values.join(t"|")}"
        case Facet.Pattern(regex)         => t"pattern=$regex"
        case Facet.MinInclusive(value)    => t"min=$value"
        case Facet.MaxInclusive(value)    => t"max=$value"
        case Facet.MinExclusive(value)    => t"xmin=$value"
        case Facet.MaxExclusive(value)    => t"xmax=$value"
        case Facet.MinLength(length)      => t"minLength=$length"
        case Facet.MaxLength(length)      => t"maxLength=$length"
        case Facet.Length(length)         => t"length=$length"
        case Facet.TotalDigits(digits)    => t"totalDigits=$digits"
        case Facet.FractionDigits(digits) => t"fractionDigits=$digits"
        case Facet.WhiteSpace(mode)       => t"whiteSpace=$mode"

      // A complex type as a record: its attributes, then its simple-content text, then the
      // fields of its particle, with an extension's base first. A type with simple content and
      // no attributes collapses to its text's value member.
      private def complexMember(complex: Xsd.ComplexType, local: Text, seen: Seen): Member =
        val attributes: Bag^ = Register()
        val fields: Bag^ = Register()
        var textMember: Optional[Member] = Unset

        def uses(attributeUses: List[AttributeUse], attributes: Bag^): Unit = attributeUses.each:
          case AttributeUse.Attribute(declaration) => attributeField(declaration, local, attributes)
          case AttributeUse.Any                    => ()

          case AttributeUse.Group(ref) =>
            if xsd.local(ref) then xsd.attributeGroups.at(ref.local).let(uses(_, attributes))

        def simpleBase(base: TypeRef, facets: List[Facet]): Unit =
          textMember = base match
            case TypeRef.Named(name) =>
              xsd.builtin(name).lay(restrictedNamed(name, facets, seen))(builtin(_, facets))

            case TypeRef.Inline(simple: SimpleType) => simpleMember(simple, facets, seen)
            case TypeRef.Inline(_)                  => Member.Value(t"xml")

        // The attributes and particle fields of a complex base type, for an extension
        def complexBase(base: TypeRef, attributes: Bag^, fields: Bag^): Unit = base match
          case TypeRef.Named(name) if xsd.local(name) && !seen.contains(t"type:${name.local}") =>
            xsd.resolve(name) match
              case parent: Xsd.ComplexType =>
                complexMember(parent, local, seen + t"type:${name.local}") match
                  case Member.Record(parentFields, _) =>
                    parentFields.each: (name, member) =>
                      if name.starts(t"@") then merge(attributes, name.skip(1), member)
                      else if name == t"text" || name == t"#text" then textMember = member
                      else merge(fields, name, member)

                  case value =>
                    textMember = value

              case simple: SimpleType => textMember = simpleMember(simple, Nil, seen)
              case _                  => ()

          case TypeRef.Inline(parent: Xsd.ComplexType) =>
            complexBase(TypeRef.Named(Xml.Name(t"?")), attributes, fields)

          case _ =>
            ()

        complex.content match
          case Content.Empty => ()

          case Content.Particles(particle) =>
            particleFields(particle, local, seen, fields, false, false)

          case Content.SimpleExtension(base, attributeUses) =>
            simpleBase(base, Nil)
            uses(attributeUses, attributes)

          case Content.SimpleRestriction(base, facets, attributeUses) =>
            simpleBase(base, facets)
            uses(attributeUses, attributes)

          case Content.ComplexExtension(base, additions, attributeUses) =>
            complexBase(base, attributes, fields)
            additions.let(particleFields(_, local, seen, fields, false, false))
            uses(attributeUses, attributes)

          case Content.ComplexRestriction(base, particle, attributeUses) =>
            particle.lay(complexBase(base, attributes, fields)):
              particleFields(_, local, seen, fields, false, false)

            uses(attributeUses, attributes)

        uses(complex.attributes, attributes)

        textMember match
          case member: Member if attributes.size == 0 && fields.size == 0 =>
            member

          // A type with nothing the schema names — `xs:any` alone, or nothing — reads as raw XML
          case _ if attributes.size == 0 && fields.size == 0 => Member.Value(t"xml")

          case _ =>
            val record: Bag^ = Register()

            attributes.each: (name, member) =>
              record(if fields.defines(name) then t"@$name" else name) = member

            textMember.let: member =>
              record(if attributes.defines(t"text") then t"#text" else t"text") = member

            fields.each: (name, member) => record.claim(name, member)

            Member.Record:
              List.build[(Text, Member)]: entries =>
                record.each: (name, member) => entries.add((name, member))

      private def attributeField(declaration: Xsd.AttributeDecl, parent: Text, bag: Bag^)
      :   Unit =

        val resolution: (Optional[Text], Xsd.AttributeDecl, Boolean) =
          declaration.ref match
            case ref: Xml.Name =>
              if xsd.local(ref) then (ref.local, xsd.attributes.at(ref.local).or(declaration), true)
              else (Unset, declaration, true)

            case _ =>
              val qualified = declaration.form.or(xsd.attributeFormDefault) == Xsd.Form.Qualified
              (declaration.name, declaration, qualified)

        val (name, resolved, qualified) = resolution

        name.let: name =>
          if declaration.use != Xsd.Use.Prohibited then
            val member = resolved.typeRef match
              case TypeRef.Named(typeName) =>
                val fresh: Seen = scala.collection.immutable.Set()
                xsd.builtin(typeName).lay(restrictedNamed(typeName, Nil, fresh))(builtin(_, Nil))

              case TypeRef.Inline(simple: SimpleType) =>
                simpleMember(simple, Nil, scala.collection.immutable.Set())

              case _ =>
                Member.Value(t"string")

            val required = declaration.use == Xsd.Use.Required && declaration.default.absent
            val expected = expectedNamespace(qualified)
            attributeNames(_((parent, name)) = expected)
            merge(bag, name, if required then member else member.optional)

      // The wider of two multiplicities, for a name declared twice within one type
      private def merge(bag: Bag^, name: Text, member: Member): Unit =
        bag.at(name) match
          case existing: Member =>
            val wider = (existing.multiplicity, member.multiplicity) match
              case (Multiplicity.Many, _) | (_, Multiplicity.Many)         => Multiplicity.Many
              case (Multiplicity.Optional, _) | (_, Multiplicity.Optional) => Multiplicity.Optional
              case (Multiplicity.Keyed, _) | (_, Multiplicity.Keyed)       => Multiplicity.Keyed
              case _                                                       => Multiplicity.One

            bag(name) = existing.of(wider)

          case Unset =>
            bag(name) = member

      private def particleFields
        ( particle: Particle,
          parent:   Text,
          seen:     Seen,
          bag:      Bag^,
          optional: Boolean,
          many:     Boolean )
      :   Unit =

        val occurs = particle.occurs
        val optional1 = optional || occurs.optional
        val many1 = many || occurs.many

        particle match
          case Particle.Sequence(items, _) =>
            items.each(particleFields(_, parent, seen, bag, optional1, many1))

          case Particle.All(items, _) =>
            items.each(particleFields(_, parent, seen, bag, optional1, many1))

          case Particle.Choice(items, _) =>
            items.each(particleFields(_, parent, seen, bag, true, many1))

          case Particle.Group(ref, _) =>
            val key = t"group:${ref.local}"

            if xsd.local(ref) && !seen.contains(key) then
              xsd.groups.at(ref.local).let: group =>
                particleFields(group, parent, seen + key, bag, optional1, many1)

          case Particle.Any(_) =>
            ()

          case Particle.Element(declaration, _) =>
            val name: Optional[Text] = declaration.name.or(declaration.ref.let(_.local))

            name.let: name =>
              val qualified = declaration.ref.present ||
                declaration.form.or(xsd.elementFormDefault) == Xsd.Form.Qualified

              val expected = expectedNamespace(qualified)
              elementNames(_((parent, name)) = expected)
              val base = member(declaration, name, seen)

              val multiplicity =
                if many1 then Multiplicity.Many
                else if optional1 || declaration.nillable then Multiplicity.Optional
                else Multiplicity.One

              merge(bag, name, base.of(multiplicity))

    // The schema a provider is built from: an `Xsd`, an `Xml` document of one, or — through
    // the conversions in the companion, applied at the `into` parameter — anything readable as
    // XML, such as a classpath resource (`cp"/xsd/po.xsd"`) or the schema's text.
    // A source is read as text and parsed with the freeform vocabulary, so no `XmlSchema` need
    // be in scope where a provider is declared
    trait Schema2:
      given readable: [source] => (readable: (source is turbulence.Readable to Text)^)
      =>  ( Conversion[source, Schema]^{readable} ) =
        source => Schema.parse(source.read[Text](using readable))

    // A schema is parsed when the provider first reads it: by the `record`/`tuple` macro, which
    // reports a schema it cannot read as a compile error at the use site.
    object Schema extends Schema2:
      private[Provider] def parse(text: Text): Schema = new Schema:
        def xsd(using Tactic[Specification.Error]): Xsd =
          mitigate:
            case error: Xsd.Error   => Specification.Error(error.message)(using error.diagnostics)
            case error: Parse.Error => Specification.Error(error.message)(using error.diagnostics)

          . protect(Xsd.parse(text))

      given xsd: Conversion[Xsd, Schema] = parsed =>
        new Schema:
          def xsd(using Tactic[Specification.Error]): Xsd = parsed

      given xml: Conversion[Xml, Schema] = document =>
        new Schema:
          def xsd(using Tactic[Specification.Error]): Xsd =
            mitigate:
              case error: Xsd.Error => Specification.Error(error.message)(using error.diagnostics)

            . protect(Xsd.parse(document))

      given text: Conversion[Text, Schema] = parse(_)

    trait Schema:
      def xsd(using Tactic[Specification.Error]): Xsd

    object Error:
      enum Reason(val number: Int) extends Clarification derives Discernible:
        case OutOfRange(value: Text, minimum: Optional[Text], maximum: Optional[Text])
        extends Reason(1)

        case LengthOutOfRange(value: Text, minimum: Optional[Text], maximum: Optional[Text])
        extends Reason(2)

        case PatternMismatch(value: Text, pattern: Text)             extends Reason(3)
        case NotPermitted(value: Text, permitted: List[Text])        extends Reason(4)

        case TooManyDigits(value: Text, total: Optional[Text], fraction: Optional[Text])
        extends Reason(5)

        case Absent(name: Text)                                      extends Reason(6)
        case Malformed(value: Optional[Text], expected: Text)        extends Reason(7)

      given communicable: Reason is Communicable =
        case Reason.OutOfRange(value, minimum, maximum) =>
          m"the value $value is outside the range ${minimum.or(t"…")} to ${maximum.or(t"…")}"

        case Reason.LengthOutOfRange(value, minimum, maximum) =>
          m"""
            the length of $value is outside the range ${minimum.or(t"…")} to ${maximum.or(t"…")}
          """

        case Reason.PatternMismatch(value, pattern) =>
          m"the value $value does not match the pattern $pattern"

        case Reason.NotPermitted(value, permitted) =>
          m"the value $value is not one of ${permitted.join(t", ")}"

        case Reason.TooManyDigits(value, total, fraction) =>
          m"""
            the value $value has more digits than the ${total.or(t"…")} total or
            ${fraction.or(t"…")} fraction digits permitted
          """

        case Reason.Absent(name) =>
          m"the element or attribute $name is required"

        case Reason.Malformed(value, expected) =>
          value.lay(m"the value has no text to read as $expected"): value =>
            m"the text $value is not a valid $expected"

    case class Error(reason: Xml.Provider.Error.Reason)(using Diagnostics)
    extends fulminate.Error(128, 4, reason.number)
      ( m"the XML did not conform to its schema because $reason" )

  abstract class Provider(schema0: into[Xml.Provider.Schema], root: Optional[Text] = Unset)
  extends Specification:
    type Origin = Xml
    type Form = Xml.Provider
    type Failure = Xml.Provider.Error

    // The schema, read once: by the `record`/`tuple` macro, which reports one it cannot read as
    // a compile error, and otherwise at the first use, where a schema never read at expansion
    // is a defect of the provider rather than of a document.
    private lazy val reading: Attempt[Xsd, Specification.Error] =
      given Diagnostics = Diagnostics.omit
      attempt[Specification.Error](schema0.xsd)

    def xsd(using Tactic[Specification.Error]): Xsd = reading()

    private lazy val layout: Xml.Provider.Layout = reading match
      case Attempt.Success(xsd)   => Xml.Provider.layout(xsd, root)
      case Attempt.Failure(error) => panic(error.message)

    def fields(using Tactic[Specification.Error]): List[(Text, Member)] = reading match
      case Attempt.Success(_)     => layout.fields
      case Attempt.Failure(error) => abort(error)

    // The element a value stands for: the document element of a parse result, or the element
    private def elementOf(xml: Xml): Optional[Xml.Element] = xml match
      case element: Xml.Element               => element
      case Xml.Fragment(element: Xml.Element) => element

      case fragment: Xml.Fragment =>
        fragment.nodes.collectFirst { case element: Xml.Element => element }.optional

      case _ =>
        Unset

    private def nil(element: Xml.Element): Boolean =
      element.attribute(Xml.Name(Xsd.instance, t"nil")).lay(false): value =>
        value.s == "true" || value.s == "1"

    // The children of `parent` the field selects: by resolved name in the namespace the schema
    // expects of that child, or by local name alone where the schema says nothing about the
    // parent (a root reached through a reference the walk did not follow)
    private def children(parent: Xml.Element, name: Text): List[Xml.Element] =
      // `Option`, since an expected namespace may itself be absent
      val expected: Option[Xml.Name] =
        layout.elements.at((parent.localName, name)).let(Xml.Name(_, name)).option

      List.build[Xml.Element]: buffer =>
        parent.children.extent.each: index =>
          parent.children(index) match
            case child: Xml.Element =>
              val matches = expected match
                case Some(expected) => child.qualified == expected
                case None           => child.localName == name

              if matches then buffer.add(child)

            case _ =>
              ()

    private def attributeOf(parent: Xml.Element, name: Text): Optional[Text] =
      layout.attributes.at((parent.localName, name)).lay(parent.attributes.fetch(name)):
        namespace => parent.attribute(Xml.Name(namespace, name))

    private def ownText(element: Xml.Element): Xml =
      val builder = TextBuilder()

      element.children.extent.each: index =>
        element.children(index) match
          case Xml.Text(text)  => builder.append(text)
          case Xml.Cdata(text) => builder.append(text)
          case _               => ()

      Xml.Text(builder())

    def access(name: Text, xml: Xml)(using Tactic[Xml.Provider.Error]): Xml =
      elementOf(xml).lay(Xml.Absent): parent =>
        if name.starts(t"#") then ownText(parent)
        else if name.starts(t"@") then
          attributeOf(parent, name.skip(1)).lay(Xml.Absent)(Xml.Text(_))
        else
          children(parent, name).head match
            case child: Xml.Element => if nil(child) then Xml.Absent else child

            case _ =>
              val fallback = if name == t"text" then ownText(parent) else Xml.Absent
              attributeOf(parent, name).lay(fallback)(Xml.Text(_))

    def absent(xml: Xml): Boolean = Universal.eq(xml, Xml.Absent)

    override def required(name: Text, xml: Xml)(using Tactic[Xml.Provider.Error]): Xml =
      if absent(xml) then abort(Xml.Provider.Error(Xml.Provider.Error.Reason.Absent(name))) else xml

    def repeated(name: Text, xml: Xml)(using Tactic[Xml.Provider.Error]): List[Xml] =
      elementOf(xml).lay(Nil): parent =>
        children(parent, name).filter(!nil(_)).map(identity[Xml](_))
