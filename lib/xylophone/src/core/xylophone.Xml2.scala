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
import distillate.*
import prepositional.*
import turbulence.*
import zephyrine.*

// The lower-priority layer of `object Xml` (which extends it), holding the
// AST-materializing read path so that `object Xml`'s direct-parsing
// `aggregableParsed` — a direct member, hence more specific — wins whenever
// the value has an `Xml.Parsable`; when it does not (all pre-`Parsable`
// code), this resolves exactly as before.
trait Xml2 extends Xml3:
  // The write-side mirror of `read[Play in Xml]`: `play.in[Text over Xml]` is the value's XML
  // text, encoded to the tree and rendered in the `Xml.Formatting` in scope, as `show`.
  given encodableOver: [value] => (encodable: (value is Encodable in Xml)^)
  =>  ( formatting: Xml.Formatting )
  =>  ( (value is Encodable in (Text over Xml))^{encodable} ) =

    value => Universal.cast[Text over Xml](Xml.showable[Xml].text(encodable.encode(value)))

  // `play.in[Data over Xml]`: the same text, encoded in the `Codepage` in scope.
  given encodableOverData: [value]
  =>  ( text: (value is Encodable in (Text over Xml))^, codepage: hieroglyph.Codepage )
  =>  ( (value is Encodable in (Data over Xml))^{text} ) =

    value => Universal.cast[Data over Xml](codepage.encoded(text.encode(value)))

  // `source.read[Play in Xml]` shorthand for `source.read[Xml].as[Play]`.
  // Mirrors `jacinta`'s `aggregableDirect` for `value in Json`. The `Form`
  // type-tag is added by an `asInstanceOf` cast — `value in Xml` is just
  // `value { type Form = Xml }` so the cast is a no-op at runtime.
  given aggregableIn: [value: Decodable in Xml]
  =>  ( schema: XmlSchema, scope: Xml.Scope, namespacing: Xml.Namespacing )
  =>  ( tactic: Tactic[Parse.Error], xmlTactic: Tactic[Xml.Error], buffering: Buffering )
  =>  ( ((value in Xml) is Aggregable by Data)^{tactic, xmlTactic} ) =

    new Aggregable:
      type Self = value in Xml
      type Operand = Data

      def aggregate(input: Chain[Data]): value in Xml =
        Universal.cast[value in Xml]:
          Xml.XmlParser.fromDataChain(input).parseXml(keepHeader = false).as[value]

      override def accept(stream: (Stream[Data] over Credit)^): value in Xml =
        Universal.cast[value in Xml]:
          // Parsed as it arrives, not gathered first as the trait's default `accept` would.
          Xml.XmlParser.fromStream(Xml.adopted(stream)).parseXml(keepHeader = false).as[value]

  given aggregableInText: [value: Decodable in Xml]
  =>  ( schema: XmlSchema, scope: Xml.Scope, namespacing: Xml.Namespacing )
  =>  ( tactic: Tactic[Parse.Error], xmlTactic: Tactic[Xml.Error], buffering: Buffering )
  =>  ( ((value in Xml) is Aggregable by Text)^{tactic, xmlTactic} ) =

    new Aggregable:
      type Self = value in Xml
      type Operand = Text

      def aggregate(input: Chain[Text]): value in Xml =
        Universal.cast[value in Xml]:
          Xml.XmlParser.fromChain(input).parseXml(keepHeader = false).as[value]

      override def accept(stream: (Stream[Text] over Credit)^): value in Xml =
        Universal.cast[value in Xml]:
          // Parsed as it arrives, not gathered first as the trait's default `accept` would.
          Xml.XmlParser.fromTextStream(Xml.adopted(stream)).parseXml(keepHeader = false).as[value]
