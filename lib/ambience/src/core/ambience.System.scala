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
package ambience

import scala.compiletime.ops.string.*
import scala.language.dynamics

import anticipation.*
import beneficence.*
import contingency.*
import distillate.*
import fulminate.*
import prepositional.*
import vacuous.*

object System:
  transparent inline given solvable: (System is Solvable) =
    Solvable
      ( "this reads the system's properties, from a source which must be chosen: `import " +
        "systems.javaBaseSystem` for the JVM's own, or `systems.emptySystem` for none" )

  object Property:
    case class Access[name <: String](property: String) extends Dynamic:
      def selectDynamic(key: String): Access[name+"."+key.type] =
        Access[name+"."+key.type](property+"."+key)


      def applyDynamic[property](key: String)()
        ( using properties: System, reader: ((name+"."+key.type) is Property of property)^ )
      :   property =

        val name = property+"."+key
        reader.read(properties(name.tt), name.tt)


      inline def apply[property]()
        ( using properties: System, reader: (name is Property of property)^ )
      :   property =

        val name = valueOf[name]
        reader.read(properties(name.tt), name.tt)


    def apply[name <: String, property](lambda: Text => property)
    :   ((name is Property of property)^{lambda}) =

      (value, property) => lambda(value.or(panic(m"the system property $property was unavailable")))


    given generic: [label <: String & Singleton] => (tactic: Tactic[Property.Error])
    =>  ( (label is Property of Text)^{tactic} ) =

      (value, property) => value.lest(Property.Error(property))

    given javaHome: [path: Instantiable across Paths from Text]
    =>  ( "java.home" is Property of path ) =

      Property(path(_))

    // given javaLibraryPath: [path: Instantiable across Paths from Text]
    //       => (system: System, property: Tactic[Property.Error])
    //       =>  Property["java.library.path", List[path]] =

    //   _.cut(system(t"path.separator").or(t":")).to[List].map(path(_))

    // given javaClassPath: [path: Instantiable across Paths from Text]
    //       => (system: System, property: Tactic[Property.Error])
    //       =>  Property["java.class.path", List[path]] =

    //   _.cut(system(t"path.separator").or(t":")).to[List].map(path(_))

    given javaVersion: ("java.version" is Property of Text) = Property(identity)
    given javaVendor: ("java.vendor" is Property of Text) = Property(identity)
    given javaVendorUrl: ("java.vendor.url" is Property of Text) = Property(identity)

    given javaRuntimeVersion: (tactic: Tactic[Property.Error])
    =>  ( ("java.runtime.version" is Property of Text)^{tactic} ) =

      (value, name) => value.lest(Property.Error(name))

    // The class-file version is a decimal, `65.0` for Java 21; its major part is what is wanted.
    // (It was read from `java.runtime.version`, `21.0.2+13-LTS`, which never decodes as an
    // `Int`.) Decoded under the tactic the instance captures, as `javaRuntimeVersion` is.
    given javaClassVersion: (tactic: Tactic[Property.Error])
    =>  ( ("java.class.version" is Property of Int)^{tactic} ) =

      (value, name) =>
        val text: Text = value.lest(Property.Error(name))
        safely(text.as[Double]).lest(Property.Error(name)).toInt

    // given javaExtDirs: [path: Instantiable across Paths from Text]
    // =>  ( system: System, property: Tactic[Property.Error] )
    // =>  Property["java.ext.dirs", List[path]] =

    //   _.cut(system(t"path.separator").or(t":")).to[List].map(path(_))

    // The JVM defines each separator as a single character, so one which is not is a fault in the
    // runtime, not in the program, and panics as an unavailable property does.
    given fileSeparator: ("file.separator" is Property of Char) =
      Property: text =>
        safely(text.as[Char]).or(panic(m"the system property file.separator was $text"))

    given pathSeparator: ("path.separator" is Property of Char) =
      Property: text =>
        safely(text.as[Char]).or(panic(m"the system property path.separator was $text"))

    given lineSeparator: ("line.separator" is Property of Text) = Property(identity)
    given userName: ("user.name" is Property of Text) = Property(identity)

    given userHome: [path: Instantiable across Paths from Text]
    =>  ( "user.home" is Property of path ) =

      Property(path(_))

    given userDir: [path: Instantiable across Paths from Text]
    =>  ( "user.dir" is Property of path ) =

      Property(path(_))

    given osName: ("os.name" is Property of Text) = Property(identity)
    given osVersion: ("os.version" is Property of Text) = Property(identity)

    given osArch: ("os.arch" is Property of Architecture) =
      Property(_.as[Architecture])

    given decoder: [label <: Label, property] => (decoder: (property is Decodable in Text)^)
    =>  ( tactic: Tactic[Property.Error] )
    =>  ( (label is Property of property)^{decoder, tactic} ) =

      (value, name) => decoder.decoded(value.lest(Property.Error(name)))

    // PropertyError → Property.Error
    case class Error(property: Text)(using Diagnostics)
    extends fulminate.Error(62, 1, 0)(m"the system property $property was not defined")

  trait Property extends Typeclass, Topical:
    type Self <: String

    def read(value: Optional[Text], property: Text): Topic

  // The running platform, normalised from the `os.name` and `os.arch` properties.
  def os(using System): Os = properties.os.name[Text]().as[Os]
  def architecture(using System): Architecture = properties.os.arch[Architecture]()

  // The machine itself, as the `System` in scope answers for it: how many processors the
  // program may use, the name the machine goes by, and how busy it has been. The name is made
  // into whichever type represents a hostname, as a path property is made into a path, so
  // one which is no valid hostname is that type's to refuse.
  def processors(using system: System): Int = system.processors
  def load(using system: System): Optional[Double] = system.load

  def hostname[hostname: Instantiable across Hostnames from Text](using system: System)
  :   Optional[hostname] =

    system.hostname.let(hostname(_))

  object properties extends Dynamic:
    def apply[property](property: Text)
      ( using properties: System, reader: (String is Property of property)^ )
    :   property =

      reader.read(properties(property), property)


    def selectDynamic(key: String): Property.Access[key.type] = Property.Access[key.type](key)

trait System extends Findable:
  def apply(name: Text): Optional[Text]

  // What a system may say of its machine, beside its properties. Each has the answer of a
  // system which does not know, so that one which is only its properties (a fixed `System` in
  // a test is a function from a name to a value) need say nothing: a single processor, since
  // there cannot be fewer; no name; and no load average, which is also the answer of a
  // platform which keeps none. `load` is the average, over the last minute, of how many
  // processes were running or waiting to run.
  def processors: Int = 1
  def hostname: Optional[Text] = Unset
  def load: Optional[Double] = Unset
