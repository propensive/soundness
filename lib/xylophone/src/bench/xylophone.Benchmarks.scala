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

import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import denominative.*
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import parasite.*, threads.virtualThreads, probates.cancelProbate
import probably.*
import proscenium.*
import quantitative.*
import quantitative.Byte
import sedentary.*
import spectacular.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import turbulence.*
import vacuous.*

import adversaria.name
import distillate.*
import prepositional.*

// The records for the derived-codec benchmarks: an attribute, a renamed field, a nested product
// and a repeated field, so the decode and encode exercise every branch of the per-field code.
case class BenchAuthor(name: Text, born: Int)

case class BenchBook
  ( @Xml.attribute isbn:        Text,
    title:                      Text,
    @name[Xml](t"pageCount") pages: Int,
    author:                     BenchAuthor,
    tags:                       List[Text] )

object Benchmarks extends Suite("xml-bench", m"Xylophone benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given schema:      XmlSchema       = XmlSchema.Freeform

  // Auto-scale byte sizes (B → kB → MB → GB → TB) and byte rates so the
  // table prints "1.3 MB·s¯¹" instead of "1.3×10⁶ B·s¯¹".
  given prefixes: Prefixes = Prefixes(List(Kilo, Mega, Giga, Tera))

  // ── Byte input ─────────────────────────────────────────────────────────
  //
  // A document arrives as UTF-8 bytes (a file, an HTTP body), so the parse that matters is
  // the one from bytes: Xylophone reads them through its `Readable` bridge, and the rivals
  // through an `InputStream`. Aalto is the fastest StAX parser on the JVM, and its pull scan
  // — every event visited, nothing built — is the floor for any tree-building parse; the
  // JDK's DOM builder is the tree-building rival an application gets with no dependency.
  // Xylophone parses bytes through the parser directly, as `load` does for text, so that a
  // document's leading declaration is accepted: `read[Xml]` parses a fragment, which has none.
  lazy val aaltoInput: javax.xml.stream.XMLInputFactory =
    new com.fasterxml.aalto.stax.InputFactoryImpl()

  lazy val domBuilder: javax.xml.parsers.DocumentBuilder =
    val factory = javax.xml.parsers.DocumentBuilderFactory.newDefaultInstance().nn
    factory.setNamespaceAware(true)
    factory.newDocumentBuilder().nn

  // ── Streaming output ───────────────────────────────────────────────────
  //
  // Every arm writes a parsed document to a discarding `OutputStream`, as a server writing a
  // response body would. Xylophone's `emit` streams chunks from a fiber or pushes them
  // synchronously, as text or as UTF-8 bytes; `lend` lends its own UTF-8 blocks; and `show`
  // renders the whole text first. The StAX arms walk a W3C DOM tree through a
  // `XMLStreamWriter`, so, like Xylophone, each serializes a generic tree rather than
  // code written for the document's shape: Aalto is the fastest StAX writer on the JVM, and
  // the JDK's own is what an application gets with no dependency. The JDK's `Transformer`
  // is the classic DOM-to-stream serializer, and scala-xml's `toString` builds the whole
  // text, the non-streaming baseline.
  lazy val aaltoOutput: javax.xml.stream.XMLOutputFactory =
    new com.fasterxml.aalto.stax.OutputFactoryImpl()

  lazy val jdkOutput: javax.xml.stream.XMLOutputFactory =
    javax.xml.stream.XMLOutputFactory.newDefaultFactory().nn

  lazy val transformer: javax.xml.transform.Transformer =
    javax.xml.transform.TransformerFactory.newDefaultInstance().nn.newTransformer().nn

  def parseDom(text: String): org.w3c.dom.Document =
    val factory = javax.xml.parsers.DocumentBuilderFactory.newDefaultInstance().nn
    factory.setNamespaceAware(true)
    val input = java.io.ByteArrayInputStream(text.getBytes("UTF-8").nn)
    factory.newDocumentBuilder().nn.parse(input).nn

  // Walks the DOM, writing each node through the StAX writer; attributes are written with
  // their qualified names, as the parser saw them.
  def walk(writer: javax.xml.stream.XMLStreamWriter, node: org.w3c.dom.Node): Unit =
    node.getNodeType match
      case org.w3c.dom.Node.ELEMENT_NODE =>
        writer.writeStartElement(node.getNodeName.nn)
        val attributes = node.getAttributes.nn
        val count = attributes.getLength
        var index = 0

        while index < count do
          val attribute = attributes.item(index).nn
          writer.writeAttribute(attribute.getNodeName.nn, attribute.getNodeValue.nn)
          index += 1

        var child = node.getFirstChild

        while child != null do
          walk(writer, child)
          child = child.getNextSibling

        writer.writeEndElement()

      case org.w3c.dom.Node.TEXT_NODE =>
        writer.writeCharacters(node.getNodeValue.nn)

      case org.w3c.dom.Node.CDATA_SECTION_NODE =>
        writer.writeCData(node.getNodeValue.nn)

      case org.w3c.dom.Node.COMMENT_NODE =>
        writer.writeComment(node.getNodeValue.nn)

      case _ =>
        ()

  lazy val document3: Document[Xml] = unsafely(xml3.load[Xml])
  lazy val document4: Document[Xml] = unsafely(xml4.load[Xml])
  lazy val document5: Document[Xml] = unsafely(xml5.load[Xml])
  lazy val xmlBytes1: Data = Array.unsafeFrozen(xmlText1.getBytes("UTF-8").nn)
  lazy val xmlBytes2: Data = Array.unsafeFrozen(xmlText2.getBytes("UTF-8").nn)
  lazy val xmlBytes3: Data = Array.unsafeFrozen(xmlText3.getBytes("UTF-8").nn)
  lazy val xmlBytes4: Data = Array.unsafeFrozen(xmlText4.getBytes("UTF-8").nn)
  lazy val xmlBytes5: Data = Array.unsafeFrozen(xmlText5.getBytes("UTF-8").nn)
  lazy val xmlBytes6: Data = Array.unsafeFrozen(xmlText6.getBytes("UTF-8").nn)
  lazy val dom3: org.w3c.dom.Document = parseDom(xmlText3)
  lazy val dom4: org.w3c.dom.Document = parseDom(xmlText4)
  lazy val dom5: org.w3c.dom.Document = parseDom(xmlText5)
  lazy val elem3: scala.xml.Elem = scala.xml.XML.loadString(xmlText3)
  lazy val elem4: scala.xml.Elem = scala.xml.XML.loadString(xmlText4)
  lazy val elem5: scala.xml.Elem = scala.xml.XML.loadString(xmlText5)

  // The derived instances, generated here rather than in a benchmark body, so that each macro
  // expands once, at its definition, and the benchmarks measure the codec, not its derivation.
  val bookDecodable: BenchBook is Decodable in Xml = summon[BenchBook is Decodable in Xml]
  val bookEncodable: BenchBook is Encodable in Xml = summon[BenchBook is Encodable in Xml]

  val bookText: Text =
    t"""<BenchBook isbn="978-0-00-000000-1"><title>A field guide to XML entities</title>"""
    + t"""<pageCount>312</pageCount><author><name>A. Writer</name><born>1970</born></author>"""
    + t"""<tags>xml</tags><tags>benchmark</tags><tags>codec</tags></BenchBook>"""

  lazy val bookXml: Xml = unsafely(bookText.read[Xml])
  lazy val book: BenchBook =
    given BenchBook is Decodable in Xml = bookDecodable
    unsafely(bookXml.as[BenchBook])

  def run(): Unit =
    val bench = Bench()

    val size1 = xmlText1.getBytes("UTF-8").nn.length*Byte
    val size2 = xmlText2.getBytes("UTF-8").nn.length*Byte
    val size3 = xmlText3.getBytes("UTF-8").nn.length*Byte
    val size4 = xmlText4.getBytes("UTF-8").nn.length*Byte
    val size6 = xmlText6.getBytes("UTF-8").nn.length*Byte
    val size5 = xmlText5.getBytes("UTF-8").nn.length*Byte

    suite(m"Parse example 1 (RSS feed)"):
      bench(m"Parse file with Xylophone")
        ( target = 1*Second, operationSize = size1 ):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml1.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size1):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml1.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size1):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText1) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size1):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes1
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size1):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes1)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size1):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes1)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    suite(m"Parse example 2 (SOAP envelope)"):
      bench(m"Parse file with Xylophone")
        ( target = 1*Second, operationSize = size2 ):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml2.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size2):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml2.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size2):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText2) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size2):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes2
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size2):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes2)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size2):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes2)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    suite(m"Parse example 3 (Atom feed)"):
      bench(m"Parse file with Xylophone")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml3.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size3):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml3.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size3):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText3) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size3):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes3
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size3):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes3)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size3):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes3)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    suite(m"Parse example 4 (100 book records)"):
      bench(m"Parse file with Xylophone")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml4.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size4):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml4.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size4):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText4) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size4):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes4
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size4):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes4)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size4):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes4)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    // Elements with six, ten and sixteen attributes each: what a drawing has, and where the
    // check for a repeated attribute is most of the work of reading a tag.
    suite(m"Parse example 6 (300 shapes of a drawing)"):
      bench(m"Parse file with Xylophone")(target = 1*Second, operationSize = size6):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml6.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size6):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml6.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size6):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText6) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size6):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes6
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size6):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes6)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size6):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes6)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    suite(m"Parse example 5 (500 log entries)"):
      bench(m"Parse file with Xylophone")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml5.load[Xml])
        }

      bench(m"Parse file with Xylophone (tracked)")(target = 1*Second, operationSize = size5):
        '{
            import zephyrine.parsing.trackPositions
            given XmlSchema = XmlSchema.Freeform
            unsafely(xylophone.Benchmarks.xml5.load[Xml])
        }

      bench(m"Parse file with scala-xml")(target = 1*Second, operationSize = size5):
        '{ scala.xml.XML.loadString(xylophone.Benchmarks.xmlText5) }

      bench(m"Parse bytes with Xylophone")(target = 1*Second, operationSize = size5):
        '{
            val bytes = xylophone.Benchmarks.xmlBytes5
            unsafely(Xml.XmlParser.fromData(bytes).parseXml(keepHeader = true))
        }

      bench(m"Parse bytes with JDK DOM")(target = 1*Second, operationSize = size5):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes5)
            xylophone.Benchmarks.domBuilder.parse(java.io.ByteArrayInputStream(bytes)).nn
        }

      bench(m"Scan bytes with Aalto (no tree)")(target = 1*Second, operationSize = size5):
        '{
            val bytes = Universal.cast[scala.Array[Byte]](xylophone.Benchmarks.xmlBytes5)

            val input = java.io.ByteArrayInputStream(bytes)
            val reader = xylophone.Benchmarks.aaltoInput.createXMLStreamReader(input).nn

            var events = 0

            while reader.hasNext do
              reader.next()
              events += 1

            reader.close()
            events
        }

    suite(m"Stream example 3 (Atom feed) to an output stream"):
      bench(m"Xylophone: emit, streamed chunk by chunk")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Xml.emit(xylophone.Benchmarks.document3).each: chunk =>
                out.write(chunk.s.getBytes(utf8).nn)
        }

      bench(m"Xylophone: emit, pushed synchronously")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val document = xylophone.Benchmarks.document3
            Xml.emit[Text](document, chunk => out.write(chunk.s.getBytes(utf8).nn))
        }

      bench(m"Xylophone: emit, pushed as UTF-8 bytes")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val document = xylophone.Benchmarks.document3
            Xml.emit[Data](document, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"Xylophone: lend, borrowed UTF-8 blocks")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn

            Xml.lend(xylophone.Benchmarks.document3): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

      bench(m"Xylophone: show, then write the whole text")
        ( target = 1*Second, operationSize = size3 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = xylophone.Benchmarks.document3.root.show.s
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

      bench(m"Aalto: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size3 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.aaltoOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom3.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size3 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.jdkOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom3.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: Transformer over a DOM, streamed")
        ( target = 1*Second, operationSize = size3 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn

            xylophone.Benchmarks.transformer.transform
              ( javax.xml.transform.dom.DOMSource(xylophone.Benchmarks.dom3),
                javax.xml.transform.stream.StreamResult(out) )
        }

      bench(m"scala-xml: toString, then write the whole text")
        ( target = 1*Second, operationSize = size3 ):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = Universal.toString(xylophone.Benchmarks.elem3)
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

    suite(m"Stream example 4 (100 book records) to an output stream"):
      bench(m"Xylophone: emit, streamed chunk by chunk")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Xml.emit(xylophone.Benchmarks.document4).each: chunk =>
                out.write(chunk.s.getBytes(utf8).nn)
        }

      bench(m"Xylophone: emit, pushed synchronously")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val document = xylophone.Benchmarks.document4
            Xml.emit[Text](document, chunk => out.write(chunk.s.getBytes(utf8).nn))
        }

      bench(m"Xylophone: emit, pushed as UTF-8 bytes")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val document = xylophone.Benchmarks.document4
            Xml.emit[Data](document, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"Xylophone: lend, borrowed UTF-8 blocks")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn

            Xml.lend(xylophone.Benchmarks.document4): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

      bench(m"Xylophone: show, then write the whole text")
        ( target = 1*Second, operationSize = size4 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = xylophone.Benchmarks.document4.root.show.s
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

      bench(m"Aalto: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size4 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.aaltoOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom4.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size4 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.jdkOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom4.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: Transformer over a DOM, streamed")
        ( target = 1*Second, operationSize = size4 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn

            xylophone.Benchmarks.transformer.transform
              ( javax.xml.transform.dom.DOMSource(xylophone.Benchmarks.dom4),
                javax.xml.transform.stream.StreamResult(out) )
        }

      bench(m"scala-xml: toString, then write the whole text")
        ( target = 1*Second, operationSize = size4 ):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = Universal.toString(xylophone.Benchmarks.elem4)
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

    suite(m"Stream example 5 (500 log entries) to an output stream"):
      bench(m"Xylophone: emit, streamed chunk by chunk")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Xml.emit(xylophone.Benchmarks.document5).each: chunk =>
                out.write(chunk.s.getBytes(utf8).nn)
        }

      bench(m"Xylophone: emit, pushed synchronously")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val document = xylophone.Benchmarks.document5
            Xml.emit[Text](document, chunk => out.write(chunk.s.getBytes(utf8).nn))
        }

      bench(m"Xylophone: emit, pushed as UTF-8 bytes")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val document = xylophone.Benchmarks.document5
            Xml.emit[Data](document, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"Xylophone: lend, borrowed UTF-8 blocks")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn

            Xml.lend(xylophone.Benchmarks.document5): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

      bench(m"Xylophone: show, then write the whole text")
        ( target = 1*Second, operationSize = size5 ):
        '{
            given Xml.Formatting = Xml.Formatting(Unset, false)
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = xylophone.Benchmarks.document5.root.show.s
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

      bench(m"Aalto: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size5 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.aaltoOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom5.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: StAX writer over a DOM, streamed")
        ( target = 1*Second, operationSize = size5 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val writer = xylophone.Benchmarks.jdkOutput.createXMLStreamWriter(out, "UTF-8").nn
            writer.writeStartDocument("UTF-8", "1.0")
            xylophone.Benchmarks.walk(writer, xylophone.Benchmarks.dom5.getDocumentElement.nn)
            writer.writeEndDocument()
            writer.close()
        }

      bench(m"JDK: Transformer over a DOM, streamed")
        ( target = 1*Second, operationSize = size5 ):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn

            xylophone.Benchmarks.transformer.transform
              ( javax.xml.transform.dom.DOMSource(xylophone.Benchmarks.dom5),
                javax.xml.transform.stream.StreamResult(out) )
        }

      bench(m"scala-xml: toString, then write the whole text")
        ( target = 1*Second, operationSize = size5 ):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = Universal.toString(xylophone.Benchmarks.elem5)
            java.io.OutputStream.nullOutputStream().nn.write(text.getBytes(utf8).nn)
        }

    // The derived codecs on an already-parsed element: the per-field code a derivation expands
    // to, isolated from parsing and printing. The instances are built once, above.
    suite(m"Derived codecs (a book record)"):
      val bookSize = xylophone.Benchmarks.bookText.s.getBytes("UTF-8").nn.length*Byte

      bench(m"Decode a parsed element into a record")(target = 1*Second, operationSize = bookSize):
        '{
            given BenchBook is Decodable in Xml = xylophone.Benchmarks.bookDecodable
            unsafely(xylophone.Benchmarks.bookXml.as[BenchBook])
        }

      bench(m"Encode a record to an element")(target = 1*Second, operationSize = bookSize):
        '{
            given BenchBook is Encodable in Xml = xylophone.Benchmarks.bookEncodable
            xylophone.Benchmarks.book.in[Xml]
        }

  lazy val xmlText1: String = xmlExample1.s
  lazy val xmlText2: String = xmlExample2.s
  lazy val xmlText3: String = xmlExample3.s
  lazy val xml1: Text = xmlExample1
  lazy val xml2: Text = xmlExample2
  lazy val xml3: Text = xmlExample3

  // Example 4: a catalogue of 100 book records — the typical "list of
  // records" pattern with a small fixed set of child elements per record.
  lazy val xmlText4: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
    sb.append("<catalog>")
    var i = 0
    while i < 100 do
      sb.append("<book id=\"b")
      sb.append(i)
      sb.append("\"><title>Book Number ")
      sb.append(i)
      sb.append("</title><author>Author ")
      sb.append(i % 20)
      sb.append("</author><year>")
      sb.append(1950 + (i % 75))
      sb.append("</year><price currency=\"USD\">")
      sb.append(10 + (i % 90))
      sb.append(".95</price><stock>")
      sb.append(i*3)
      sb.append("</stock></book>")
      i += 1
    sb.append("</catalog>")
    Universal.toString(sb)

  lazy val xml4: Text = xmlText4.tt

  // Example 5: a longer log document with 500 entries; 6 elements per entry,
  // all repeating across entries. Stresses the per-element tokenization path
  // more heavily than Example 4.
  lazy val xmlText5: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
    sb.append("<logs>")
    val levels = scala.Array("info", "debug", "warn", "error")
    val services = scala.Array("auth", "api", "db", "cache", "worker")
    var i = 0
    while i < 500 do
      val ts = 1700000000L + i
      val level = levels(i & 3)
      val service = services(i % 5)
      val userId = 1000 + (i % 50)
      sb.append("<entry><timestamp>")
      sb.append(ts)
      sb.append("</timestamp><level>")
      sb.append(level)
      sb.append("</level><service>")
      sb.append(service)
      sb.append("</service><requestId>req-")
      sb.append(i)
      sb.append("</requestId><userId>")
      sb.append(userId)
      sb.append("</userId><message>event ")
      sb.append(i)
      sb.append(" processed</message></entry>")
      i += 1
    sb.append("</logs>")
    Universal.toString(sb)

  lazy val xml5: Text = xmlText5.tt

  // Example 6: a drawing of 300 shapes, each with six, ten or sixteen attributes.
  lazy val xmlText6: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
    sb.append("<svg width=\"800\" height=\"600\" viewBox=\"0 0 800 600\" version=\"1.1\">")
    var i = 0
    while i < 100 do
      sb.append("<circle id=\"c" + i + "\" cx=\"" + (i*7) + "\" cy=\"")
      sb.append("" + (i*5) + "\" r=\"" + (3 + i%9) + "\" fill=\"#4a6\" stroke=\"none\"/>")
      sb.append("<rect id=\"r" + i + "\" x=\"" + (i*8) + "\" y=\"")
      sb.append("" + (i*6) + "\" width=\"" + (10 + i%30) + "\" height=\"")
      sb.append("" + (10 + i%20) + "\" rx=\"2\" fill=\"#c33\" stroke=\"#222\" stroke-width=\"1.5\"")
      sb.append(" opacity=\"0.8\"/>")
      sb.append("<path id=\"p" + i + "\" d=\"M" + i + " 0L" + (i*2))
      sb.append(" 40Z\" fill=\"none\" stroke=\"#06c\" stroke-width=\"2\" stroke-linecap=\"round\"")
      sb.append(" stroke-linejoin=\"round\" stroke-dasharray=\"4 2\" opacity=\"0.9\"")
      sb.append(" transform=\"rotate(" + (i%360) + ")\" class=\"outline\"")
      sb.append(" style=\"mix-blend-mode:multiply\" data-layer=\"" + (i%5))
      sb.append("\" data-name=\"path" + i + "\" aria-label=\"Path " + i)
      sb.append("\" role=\"img\" visibility=\"visible\"/>")
      i += 1
    sb.append("</svg>")
    Universal.toString(sb)

  lazy val xml6: Text = xmlText6.tt

  // Example 1: a small, self-contained RSS 2.0 feed with two items.
  val xmlExample1: Text = t"""<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0">
  <channel>
    <title>Example Channel</title>
    <link>http://example.com/</link>
    <description>A short example feed for parser benchmarking.</description>
    <language>en-gb</language>
    <pubDate>Mon, 12 Sep 2024 09:00:00 GMT</pubDate>
    <item>
      <title>First post</title>
      <link>http://example.com/posts/1</link>
      <description>The first post on this example feed.</description>
      <pubDate>Mon, 12 Sep 2024 09:00:00 GMT</pubDate>
      <guid isPermaLink="true">http://example.com/posts/1</guid>
    </item>
    <item>
      <title>Second post</title>
      <link>http://example.com/posts/2</link>
      <description>The second post on this example feed.</description>
      <pubDate>Tue, 13 Sep 2024 14:30:00 GMT</pubDate>
      <guid isPermaLink="true">http://example.com/posts/2</guid>
    </item>
  </channel>
</rss>
"""

  // Example 2: a SOAP 1.1 request envelope with a moderately nested body.
  val xmlExample2: Text = t"""<?xml version="1.0" encoding="UTF-8"?>
<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"
               xmlns:ord="http://example.com/orders">
  <soap:Header>
    <ord:Auth>
      <ord:User>romeo</ord:User>
      <ord:Token>a1b2c3d4e5f60718293a4b5c6d7e8f90</ord:Token>
    </ord:Auth>
  </soap:Header>
  <soap:Body>
    <ord:PlaceOrder>
      <ord:Customer id="c-4582">
        <ord:Name>Romeo Montague</ord:Name>
        <ord:Email>romeo@example.com</ord:Email>
        <ord:Address>
          <ord:Street>Montague Mansion</ord:Street>
          <ord:City>Verona</ord:City>
          <ord:Postcode>VR-37121</ord:Postcode>
          <ord:Country>IT</ord:Country>
        </ord:Address>
      </ord:Customer>
      <ord:Items>
        <ord:Item sku="W-100" quantity="2">
          <ord:Description>Standard widget</ord:Description>
          <ord:UnitPrice currency="GBP">12.50</ord:UnitPrice>
        </ord:Item>
        <ord:Item sku="W-200" quantity="1">
          <ord:Description>Deluxe sprocket</ord:Description>
          <ord:UnitPrice currency="GBP">42.00</ord:UnitPrice>
        </ord:Item>
        <ord:Item sku="A-007" quantity="3">
          <ord:Description>Assorted novelties</ord:Description>
          <ord:UnitPrice currency="GBP">5.25</ord:UnitPrice>
        </ord:Item>
      </ord:Items>
      <ord:Shipping method="standard"/>
      <ord:Notes>Please leave with the porter if no answer.</ord:Notes>
    </ord:PlaceOrder>
  </soap:Body>
</soap:Envelope>
"""

  // Example 3: an Atom 1.0 feed with several entries — exercises text-heavy
  // content and a richer mix of attributes and elements.
  val xmlExample3: Text = t"""<?xml version="1.0" encoding="UTF-8"?>
<feed xmlns="http://www.w3.org/2005/Atom">
  <title>Example Atom Feed</title>
  <link href="http://example.org/" rel="alternate" type="text/html"/>
  <link href="http://example.org/feed" rel="self"/>
  <id>urn:uuid:60a76c80-d399-11d9-b93C-0003939e0af6</id>
  <updated>2024-09-12T09:00:00Z</updated>
  <author>
    <name>Prospero</name>
    <email>prospero@example.org</email>
    <uri>http://example.org/~prospero</uri>
  </author>
  <generator uri="http://example.org/feed-tool" version="1.4.2">FeedTool</generator>
  <rights>Copyright (c) 2024 Prospero</rights>
  <subtitle>An example Atom feed used for parser benchmarking.</subtitle>
  <entry>
    <title>On the curious case of XML namespaces</title>
    <link href="http://example.org/posts/xml-namespaces" rel="alternate"/>
    <id>urn:uuid:1225c695-cfb8-4ebb-aaaa-80da344efa6a</id>
    <updated>2024-09-12T09:00:00Z</updated>
    <published>2024-09-11T18:30:00Z</published>
    <category term="parsing" label="Parsing"/>
    <category term="xml" label="XML"/>
    <summary>A brief look at namespace handling in XML parsers.</summary>
    <content type="html">
      &lt;p&gt;XML namespaces are a thorny corner of the spec. They are
      &lt;em&gt;essential&lt;/em&gt; in some contexts (notably SOAP) and
      essentially ignored in others (most data interchange).&lt;/p&gt;
      &lt;p&gt;This post sketches the rules and gives some examples.&lt;/p&gt;
    </content>
  </entry>
  <entry>
    <title>Streaming vs tree parsers</title>
    <link href="http://example.org/posts/streaming-vs-tree" rel="alternate"/>
    <id>urn:uuid:5a8b2c1d-3e4f-5061-7a2b-3c4d5e6f7081</id>
    <updated>2024-09-13T10:15:00Z</updated>
    <published>2024-09-13T10:15:00Z</published>
    <category term="parsing"/>
    <category term="performance"/>
    <summary>When to use a SAX-style parser and when to build a tree.</summary>
    <content type="text">
      Tree parsers are easier to use but materialise the entire document
      in memory; streaming parsers are harder to use but scale to inputs
      that don't fit in memory.
    </content>
  </entry>
  <entry>
    <title>A field guide to XML entities</title>
    <link href="http://example.org/posts/xml-entities" rel="alternate"/>
    <id>urn:uuid:9f8e7d6c-5b4a-3210-9876-543210fedcba</id>
    <updated>2024-09-15T08:00:00Z</updated>
    <published>2024-09-14T22:45:00Z</published>
    <category term="parsing"/>
    <category term="xml"/>
    <summary>The five built-in entities and the perils of the rest.</summary>
    <content type="text">
      Every XML parser handles &amp;amp;, &amp;lt;, &amp;gt;, &amp;apos; and
      &amp;quot;. Beyond that, it gets complicated.
    </content>
  </entry>
  <entry>
    <title>CDATA sections in practice</title>
    <link href="http://example.org/posts/cdata"/>
    <id>urn:uuid:11112222-3333-4444-5555-666677778888</id>
    <updated>2024-09-16T12:00:00Z</updated>
    <published>2024-09-16T12:00:00Z</published>
    <category term="xml"/>
    <summary>When CDATA helps and when it just confuses everyone.</summary>
    <content type="text">A short, opinionated overview.</content>
  </entry>
</feed>
"""
