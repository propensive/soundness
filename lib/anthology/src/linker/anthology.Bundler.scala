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
package anthology

import ambience.*
import anticipation.*
import contingency.*
import digression.*
import distillate.*
import eucalyptus.*
import galilei.*
import gossamer.*
import hellenism.*
import prepositional.*
import revolution.*
import rudiments.*
import serpentine.*
import turbulence.*
import vacuous.*
import zeppelin.*
import filesystemBackends.javaBaseFilesystem
import filesystemOptions.dereferenceSymlinks
import filesystemTraversal.preOrderTraversal
import logging.silentLogging
import manifestAttributes.*
import murmuration.to
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory

object Bundler:
  // The classpath of the running application, as introspected from the classloader that
  // loaded this class (or the `java.class.path` system property as a fallback) — its own
  // loader rather than the thread's context loader, which a pooled thread may have inherited
  // from whatever ran first. A staging rig pairs this with its compiled output as an
  // `Emission` and packages it into a self-contained JAR through the `Jar` edge, so the JAR
  // carries the rig's own executor and dependencies.
  def applicationClasspath: LocalClasspath = LocalClasspath.of(Classloader[Bundler.type])

  // Writes a JAR of everything on `classpath` to `jarfile`, with `main` as its `Main-Class` if
  // there is one: what the `Jar` edge does, for a tool which packages a classpath of its own.
  def assemble[plane <: Platform: Filesystem]
    ( classpath: LocalClasspath, jarfile: Path on plane, main: Optional[Fqcn] )
  :   Path on plane raises Zip.Error raises Path.Error raises Io.Error raises Truncation.Error =

    val manifest =
      main.let(MainClass(_)).let: main =>
        Manifest(ManifestVersion(), CreatedBy(t"Soundness"), main)

      . or:
          Manifest(ManifestVersion(), CreatedBy(t"Soundness"))

    val omissions: Set[Text] = Set("MANIFEST.MF", "plugin.properties")

    val entries =
      Zip.Entry(%.on[Zip] / "META-INF" / "MANIFEST.MF", manifest) ::
        classpath.entries.bind:
        case Classpath.Entry.Directory(directory) =>
          val root = directory.as[Path on Local]

          root.descendants.filter { entry => !omissions.has(entry.name) }.bind: file =>
            if file.entry() == Directory then Nil else
              val ref = %.on[Zip] + root.toward(file).on[Zip]
              List(Zip.Entry(ref, file.read[Data]))

          . to[List]

        case Classpath.Entry.Jar(jar) =>
          val jarfile = workingDirectory[Path on Local].resolve(jar)

          // Re-emit each entry verbatim: it already carries its compressed bytes, so no
          // decompression or recompression is needed.
          Zipfile.read(jarfile).entries.filter: entry =>
            val name: Text = entry.ref.encode
            !entry.directory && name != t"META-INF/MANIFEST.MF"

        case _ =>
          Nil

    jarfile.write(Zipfile(entries.deduplicate(_.ref)))

    jarfile
