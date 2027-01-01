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
package zeppelin

import anticipation.*
import aperture.*
import contingency.*
import galilei.*
import gossamer.*
import hieroglyph.*, codepages.utf8Codepage
import prepositional.*
import rudiments.*
import serpentine.*
import vacuous.*
import zephyrine.*
import murmuration.to

object Jar:
  private val ManifestName: Text = "META-INF/MANIFEST.MF"

  class JarHandle private[zeppelin] (zipfile: Zipfile) extends Zip.Handle(zipfile):

    // The main attributes of `META-INF/MANIFEST.MF`: continuation lines (a leading space)
    // rejoin the preceding attribute, and parsing stops at the first blank line, which ends
    // the main section. An archive without a manifest has no attributes.
    def manifest(using Tactic[Zip.Error]): Map[Text, Text] =
      zipfile.entries.seek(_.ref.encode == ManifestName).let: entry =>
        val bytes: Data = entry.contents.memoize
        val text: Text = bytes.utf8
        val unfolded = Primitive.split(text, "\r\n|\r|\n", -1).map(_.nn)
        val main = unfolded.takeWhile(!Primitive.isEmpty(_))

        val rejoined = main.foldLeft(List.empty[String]): (acc, line) =>
          acc match
            case head :: tail if Primitive.startsWith(line, " ") =>
              (head + line.stdlib.drop(1)) :: tail
            case _                                    => line :: acc

        val attributes: List[(Text, Text)] = rejoined.reverse.bind: line =>
          Primitive.indexOf(line, ": ") match
            case -1    => Nil
            case index => List((line.stdlib.take(index), line.stdlib.drop(index + 2)))

        attributes.to[Map]

      . or(Map())

  // A named class rather than an anonymous given instance, for the reasons documented on
  // galilei's `FileOpenable`. Like `Zip`, archives open read-only for now.
  class JarOpenable[plane: Filesystem, path <: Path on plane]
    ( using backend: FilesystemBackend on plane, zipTactic: Tactic[Zip.Error],
            ioTactic: Tactic[Io.Error] )
  extends Openable:

    type Self = path
    type Form = Jar
    type Operand = Nothing
    type Result = JarHandle

    def open[grants <: Grant, result]
      ( value: path, mode: Mode granting grants, flags: List[Nothing] )
      ( block: (JarHandle & Granting[grants]) ?=> result )
    :   result =

      if mode.atoms.has(Write) then abort(Zip.Error(Zip.Error.Reason.WriteUnsupported))

      backend.expanse(value): view =>
        block(using new JarHandle(Zipfile.parse(view)) with Granting[grants] {})

  class JarDataOpenable(using Tactic[Zip.Error]) extends Openable:
    type Self = Data
    type Form = Jar
    type Operand = Nothing
    type Result = JarHandle

    def open[grants <: Grant, result]
      ( value: Data, mode: Mode granting grants, flags: List[Nothing] )
      ( block: (JarHandle & Granting[grants]) ?=> result )
    :   result =

      if mode.atoms.has(Write) then abort(Zip.Error(Zip.Error.Reason.WriteUnsupported))
      block(using new JarHandle(Zipfile.parse(Zipfile.DataSource(value))) with Granting[grants] {})

  given openable: [plane: Filesystem, path <: Path on plane]
  =>  ( backend:   FilesystemBackend on plane,
        zipTactic: Tactic[Zip.Error],
        ioTactic:  Tactic[Io.Error] )
  =>  JarOpenable[plane, path] =
    JarOpenable[plane, path]

  given dataOpenable: Tactic[Zip.Error] => JarDataOpenable = JarDataOpenable()

  private val manifestRef: Path on Zip =
    Path[Zip, Text, Tuple]("", List("MANIFEST.MF", "META-INF"))

  // The `META-INF/MANIFEST.MF` entry for the given attributes, with values wrapped at 72 bytes
  // per the JAR specification. Put it first in the `Zipfile`, as convention prefers.
  def manifest(attributes: (Text, Text)*)(using Zip.Compression): Zip.Entry =
    val lines = attributes.map: (key, value) => wrap(t"$key: $value")
    val text = lines.join("", "\r\n", "\r\n\r\n")
    Zip.Entry(manifestRef, text)

  private def wrap(line: Text): Text =
    if line.length <= 70 then line else t"${line.stdlib.take(70)}\r\n ${wrap(line.stdlib.drop(70))}"

// The form for Java archives: `path.open[Jar]()`. A JAR is a ZIP, so a `JarHandle` is a
// `Zip.Handle` refined with the archive's parsed manifest; entries and their content behave
// exactly as they do for the `Zip` form.
trait Jar
