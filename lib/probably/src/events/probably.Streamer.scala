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
package probably

import java.io as ji

import anticipation.*
import contingency.*
import gastronomy.*
import gossamer.*
import rudiments.*
import stratiform.*
import vacuous.*
import murmuration.to

// Writes a test run's `TestEvent`s as length-prefixed BinTEL frames to a host's
// `ji.OutputStream` — the single JDK-typed surface, because the host (a test-running tool such
// as fume) may call `stream` reflectively from ANOTHER CLASSLOADER WORLD, whose Soundness
// classes are not this one's. The first frame is a schema FINGERPRINT: both ends derive the
// BinTEL schema from their own `TestEvent` and compare fingerprints, so a version skew that
// changes the wire layout is detected before any event is decoded, rather than surfacing as a
// baffling decode failure.
object Streamer:
  // Whether suites on this classpath may be invoked repeatedly through one classloader (see
  // `Suite#invoke`). A host probes for this method reflectively: its absence means an older
  // Probably, whose suites memoize their first runner and so need a fresh loader each time.
  def reentrant: Boolean = true

  // Whether suites on this classpath understand `--workers=<n>` (see `Runner.defer`). Probed
  // reflectively like `reentrant`: to an older Probably the term is a name glob that admits
  // nothing, so a host must not pass it blindly.
  def queued: Boolean = true

  // Whether suites on this classpath understand `--diagnose=<presentations>` (see
  // `Diagnosis`), and so whether their failures can be diagnosed at all. Probed reflectively
  // like `reentrant`: an older Probably would take the term for a name glob.
  def diagnostic: Boolean = true

  // Installs the engine which diagnoses failed assertions, if the `probably.diagnosis`
  // component is on this classpath: it is found by name, because this module cannot depend
  // on one that brings a compiler with it. Without it a failure is reported as the value
  // prints itself.
  private def equip(): Unit =
    safely:
      val module = Class.forName("probably.Dissector$", true, runtimeClass(this).getClassLoader).nn

      module.getField("MODULE$").nn.get(null).nn.absolve match
        case diagnostician: Diagnostician => Diagnostician.install(diagnostician)

  // The derived BinTEL schema for `TestEvent`, computed once; every event encodes under it.
  // Deriving it cannot fail: no two of `TestEvent`'s types share a simple name.
  private lazy val schema: Tels = unsafely(Tels.tels[TestEvent](t"test-event"))

  // A canonical structural rendering of the derived schema — name, document structure, and
  // select definitions with their variants, in declaration order — hashed with BLAKE3. This is
  // a fingerprint of the WIRE LAYOUT: two Soundness versions whose `TestEvent`s differ in any
  // field, order or case produce different fingerprints.
  lazy val fingerprint: Data =
    def renderType(kind: Tels.Type): Text = kind match
      case Tels.Struct(members, _) =>
        val rendered = members.to[List].map: (member: Tels.Member) => renderMember(member)
        t"{${rendered.join(t";")}}"

      case Tels.Scalar(_, encoding, _, _, _) => t"scalar(${encoding.or(t"")})"
      case Tels.Flag                         => t"flag"
      case Tels.Reference(name)              => t"ref($name)"

    def renderMember(member: Tels.Member): Text = member match
      case Tels.Field(required, repeatable, keyword, fieldType, _, _, _, _) =>
        t"$keyword:${required.identifier}:${repeatable.identifier}:${renderType(fieldType)}"

      case Tels.SelectRef(required, repeatable, reference) =>
        t"select:$reference:${required.identifier}:${repeatable.identifier}"

      case Tels.Exclude(keyword) =>
        t"exclude:$keyword"

    def renderSelect(select: Tels.SelectDefinition): Text =
      val variants =
        select.variants.to[List].map: (variant: Tels.Variant) =>
          t"${variant.keyword}=${renderType(variant.variantType)}"

      t"${select.name}[${variants.join(t",")}]"

    val selects =
      schema.selects.to[List].map: (select: Tels.SelectDefinition) => renderSelect(select)

    val rendering: Text = t"${schema.name}|${renderType(schema.document)}|${selects.join(t"|")}"

    Blake3.hashOf(rendering.sysData, 32)

  private def encode(event: TestEvent): Data = unsafely(event.tel.bintel(schema))

  // The decode inverse, offered here for hosts whose own modules ARE separation-checked: the
  // derived decoder's inline expansion is not sep-clean (like the rest of the derivation
  // machinery), so it lives in this non-sep module, expanded exactly once. Decode failures
  // throw; a host wraps calls in `safely`.
  def read(data: Data): TestEvent =
    unsafely[Bintel.Error | Tel.Error | wisteria.Variant.Error](Bintel.read[TestEvent](data))

  // One frame: a 4-byte big-endian length prefix, then the payload, as one array, so that
  // whatever writes it writes the whole of it or none.
  private def framed(payload: Data): Data =
    val length: Int = payload.length
    val bytes: scala.Array[Byte] = new scala.Array[Byte](length + 4)
    bytes(0) = ((length >> 24) & 0xff).toByte
    bytes(1) = ((length >> 16) & 0xff).toByte
    bytes(2) = ((length >> 8) & 0xff).toByte
    bytes(3) = (length & 0xff).toByte
    java.lang.System.arraycopy(Array.unsafeJvm(payload), 0, bytes, 4, length)
    Array.unsafeFrozen(bytes)

  // Runs a suite which the caller already has, writing the fingerprint frame and then one
  // frame per event, each as a single call of `write`, and never two at once. This is the
  // whole of the protocol, and names nothing of the JVM's, so it is what a program uses where
  // a suite cannot be found by its name: Scala.js, Scala Native, a WebAssembly component
  // (see `Program`). Returns the suite's exit status (0 = passed, 1 = failures, 2 = the suite
  // or the machinery threw).
  def stream(suite: Suite[?], arguments: Text, write: Data => Unit): Int =
    val writer: Mutex = Mutex()
    def send(payload: Data): Unit = writer(write(framed(payload)))

    safely:
      send(fingerprint)
      suite.invoke(arguments, { (event: TestEvent) => send(encode(event)) })

    . or(2)

  // Runs the named suite (a `probably.Suite` object, loaded from THIS classloader — the
  // suite's own world, where `Suite` is nameable) with the given selection arguments
  // (newline-separated, as `Suite#invoke`), writing the fingerprint frame and then one frame
  // per event, flushed so the host's chunk stream sees it promptly. Returns the suite's exit
  // status (0 = passed, 1 = failures, 2 = the suite or the machinery threw). Erases to
  // `stream(String, String, OutputStream): int`, so a host in another classloader world can
  // call it through a structural type with JDK types alone.
  def stream(suite: Text, arguments: Text, output: ji.OutputStream): Int =
    def write(frame: Data): Unit =
      output.write(Array.unsafeJvm(frame))
      output.flush()

    val status: Int =
      safely:
        equip()

        val moduleClass = Class.forName(suite.s + "$", true, runtimeClass(this).getClassLoader).nn
        val instance = moduleClass.getField("MODULE$").nn.get(null).nn

        instance.absolve match
          case suite: Suite[?] => stream(suite, arguments, write(_))

      . or(2)

    safely(output.close())
    status
