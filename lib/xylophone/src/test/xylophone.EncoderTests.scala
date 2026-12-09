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

import soundness.*


import strategies.throwUnsafely

// The `Encodable in Xml` derivation is the exact mirror of the decoder, so the
// fixtures (`DPerson`/`DContact`/`DShape`) are shared with `DecoderTests`. A
// product encodes to an element named after its type; each field becomes a
// child element named after the field; a sum encodes its variant under an
// element named after the variant. A field marked `@attribute` (e.g. `Book`'s
// `isbn`, defined in `xylophone_test.scala`) is written to / read from the
// element's attributes, so it round-trips.

// A stand-in for some other serialization format, to check that a `@name`
// scoped to it is ignored by XML.
sealed trait OtherFormat

// `title` is renamed for XML only; `author` for all formats (a bare `@name`,
// which infers `@name[Any]`); `note`'s rename is scoped to another format, so
// XML must ignore it and use the field name.
case class Labelled
   (@name[Xml](t"Title")          title:  Text,
    @name(t"writer")              author: Text,
    @name[OtherFormat](t"n")      note:   Text,
                                  pages:  Int)
derives Discernible

// `Stop` is renamed for XML only; `Go` for all formats (a bare `@name`); `Wait`
// is unannotated.
enum Light derives Discernible:
  @name[Xml](t"red") case Stop(seconds: Int)
  @name(t"green")    case Go(seconds: Int)
                     case Wait(seconds: Int)

// `Optional` fields: an absent value is no child element (or, for an
// `@attribute` field, no attribute) at all, and a present one is encoded as
// the inner type would be.
case class Profile(name: Text, nickname: Optional[Text], age: Optional[Int]) derives Discernible
case class Tagged(@attribute id: Text, @attribute lang: Optional[Text], body: Text) derives Discernible
case class Household(name: Text, head: Optional[DPerson]) derives Discernible

// `Map` fields: one child element per entry, each holding a `<key>` and a
// `<value>` child, so keys need not be valid element names.
case class Inventory(name: Text, stock: Map[Text, Int]) derives Discernible
case class Roster(members: Map[Int, DPerson]) derives Discernible

object EncoderTests extends Suite("xml-encoder", m"Xylophone case-class encoder tests"):
  def run(): Unit =
    given XmlSchema = XmlSchema.Freeform

    suite(m"Optional fields"):
      test(m"An absent Optional field encodes no element"):
        Profile(t"Hal", Unset, Unset).in[Xml]
      . assert(_ == x"<Profile><name>Hal</name></Profile>")

      test(m"A present Optional field encodes as its inner type"):
        Profile(t"Hal", t"harry", 30).in[Xml]
      . assert(_ == x"<Profile><name>Hal</name><nickname>harry</nickname><age>30</age></Profile>")

      test(m"An absent Optional @attribute field encodes no attribute"):
        Tagged(t"x1", Unset, t"hi").in[Xml]
      . assert(_ == x"""<Tagged id="x1"><body>hi</body></Tagged>""")

      test(m"A present Optional @attribute field encodes the attribute"):
        Tagged(t"x1", t"en", t"hi").in[Xml]
      . assert(_ == x"""<Tagged id="x1" lang="en"><body>hi</body></Tagged>""")

      test(m"A present Optional nested product encodes as a child element"):
        Household(t"Lancaster", DPerson(t"Hal", 30, t"a@b.c")).in[Xml]
      . assert: xml =>
          xml == x"""<Household><name>Lancaster</name><head><name>Hal</name><age>30</age><email>a@b.c</email></head></Household>"""

      test(m"Optional fields round-trip"):
        List
         ( Profile(t"Hal", Unset, Unset), Profile(t"Poins", t"ned", 41), Profile(t"Nym", Unset, 7) )
        . map(_.in[Xml].as[Profile])
      . assert(_ == List(Profile(t"Hal", Unset, Unset), Profile(t"Poins", t"ned", 41), Profile(t"Nym", Unset, 7)))

    suite(m"Map fields"):
      test(m"A Map field encodes one entry element per mapping"):
        Inventory(t"shop", Map(t"apple" -> 3)).in[Xml]
      . assert: xml =>
          xml == x"""<Inventory><name>shop</name><stock><key>apple</key><value>3</value></stock></Inventory>"""

      test(m"An empty Map field encodes no element"):
        Inventory(t"shop", Map()).in[Xml]
      . assert(_ == x"<Inventory><name>shop</name></Inventory>")

      test(m"A Map field round-trips"):
        Inventory(t"shop", Map(t"apple" -> 3, t"pear" -> 5)).in[Xml].as[Inventory]
      . assert(_ == Inventory(t"shop", Map(t"apple" -> 3, t"pear" -> 5)))

      test(m"A Map with non-textual keys and product values round-trips"):
        val roster = Roster(Map(1 -> DPerson(t"Hal", 30, t"a@b.c"), 2 -> DPerson(t"Nym", 41, t"b@c.d")))
        roster.in[Xml].as[Roster]
      . assert(_ == Roster(Map(1 -> DPerson(t"Hal", 30, t"a@b.c"), 2 -> DPerson(t"Nym", 41, t"b@c.d"))))

    suite(m"Simple product"):
      test(m"Encode a flat case class"):
        DPerson(t"Percy", 30, t"a@b.c").in[Xml]
      . assert(_ == x"<DPerson><name>Percy</name><age>30</age><email>a@b.c</email></DPerson>")

      test(m"Flat case class round-trips"):
        DPerson(t"Percy", 30, t"a@b.c").in[Xml].as[DPerson]
      . assert(_ == DPerson(t"Percy", 30, t"a@b.c"))

    suite(m"Nested product"):
      test(m"Encode a nested case class"):
        DContact(DPerson(t"Poins", 40, t"c@x"), t"London").in[Xml]
      . assert: xml =>
          xml == x"""<DContact><person><name>Poins</name><age>40</age><email>c@x</email></person><city>London</city></DContact>"""

      test(m"Nested case class round-trips"):
        DContact(DPerson(t"Poins", 40, t"c@x"), t"London").in[Xml].as[DContact]
      . assert(_ == DContact(DPerson(t"Poins", 40, t"c@x"), t"London"))

    suite(m"Sum type by element label"):
      test(m"Encode the Circle variant"):
        (DShape.Circle(5): DShape).in[Xml]
      . assert(_ == x"<Circle><radius>5</radius></Circle>")

      test(m"Encode the Square variant"):
        (DShape.Square(4): DShape).in[Xml]
      . assert(_ == x"<Square><side>4</side></Square>")

      test(m"Circle variant round-trips"):
        (DShape.Circle(5): DShape).in[Xml].as[DShape]
      . assert(_ == DShape.Circle(5))

      test(m"Square variant round-trips"):
        (DShape.Square(4): DShape).in[Xml].as[DShape]
      . assert(_ == DShape.Square(4))

    suite(m"@attribute fields"):
      test(m"An @attribute field encodes as an attribute"):
        Book(t"Hamlet", t"1603160316").in[Xml]
      . assert(_ == x"""<Book isbn="1603160316"><title>Hamlet</title></Book>""")

      test(m"An @attribute field round-trips"):
        Book(t"Hamlet", t"1603160316").in[Xml].as[Book]
      . assert(_ == Book(t"Hamlet", t"1603160316"))

    suite(m"@name fields"):
      test(m"@name[Xml] and bare @name rename elements; other-format @name ignored"):
        Labelled(t"Hamlet", t"Shakespeare", t"tragedy", 412).in[Xml]
      . assert: xml =>
          xml == x"""<Labelled><Title>Hamlet</Title><writer>Shakespeare</writer><note>tragedy</note><pages>412</pages></Labelled>"""

      test(m"@name fields round-trip"):
        Labelled(t"Hamlet", t"Shakespeare", t"tragedy", 412).in[Xml].as[Labelled]
      . assert(_ == Labelled(t"Hamlet", t"Shakespeare", t"tragedy", 412))

    suite(m"@name variants"):
      test(m"@name[Xml] renames a variant's element"):
        (Light.Stop(30): Light).in[Xml]
      . assert(_ == x"<red><seconds>30</seconds></red>")

      test(m"bare @name renames a variant's element"):
        (Light.Go(45): Light).in[Xml]
      . assert(_ == x"<green><seconds>45</seconds></green>")

      test(m"an unannotated variant keeps its name"):
        (Light.Wait(5): Light).in[Xml]
      . assert(_ == x"<Wait><seconds>5</seconds></Wait>")

      test(m"@name variants round-trip"):
        List(Light.Stop(30), Light.Go(45), Light.Wait(5)).map(_.in[Xml].as[Light])
      . assert(_ == List(Light.Stop(30), Light.Go(45), Light.Wait(5)))
