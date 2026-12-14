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
package hellenism

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import murmuration.map
import prepositional.*
import serpentine.*
import spectacular.*
import vacuous.*

object internal extends Hellenism2:
  opaque type ClassRef <: Class[?] = Class[?]

  object ClassRef:
    def apply(javaClass: Class[?]): ClassRef = javaClass
    inline def apply[template <: AnyKind]: ClassRef = ${hellenism.internal.makeClass[template]}

    // A `Class`'s own `toString` is `class java.lang.String`, which reads as two words rather
    // than one value; the rendering instead resembles the source which produces a `ClassRef`.
    given inspectable: [classRef <: ClassRef] => classRef is Inspectable = classRef =>
      ("classOf["+classRef.getName.nn+"]").tt

  extension (classRef: ClassRef)
    def classloader: Classloader = new Classloader(classRef.getClassLoader().nn)

  def classpath(context: Term of StringContext): Macro[Resource] =
    val name: String = context.value.or(halt(m"the path is not a literal")).parts.head

    val path = safely(name.tt.as[Path on Classpath]).or:
      halt(m"the path $name is not a valid classpath path")

    val relativeName = if name.startsWith("/") then name.substring(1) else name
    val contextLoader = Thread.currentThread.nn.getContextClassLoader()

    val stream =
      if contextLoader != null then contextLoader.getResourceAsStream(relativeName)
      else classOf[hellenism.internal.type].getResourceAsStream(name)

    Optional(stream).or:
      halt(m"the path $name is not on the classpath")

    // Lift the path components as `String`s and convert to `Text` at runtime (`.tt`), rather than
    // splicing lifted opaque-`Text` trees into the `Path` descent. Under capture checking a spliced
    // `into opaque type Text` literal is rechecked into a spurious `Text^…` (which fails); building
    // the `Text`s at runtime from lifted `String`s keeps the opaque out of the rechecked tree.
    val rootString: String = path.root.s
    val descentStrings: List[String] = path.descent.map(_.s).to(List)

    val resource =
      ' {
          Resource:
            Path[Classpath, Classpath.type, Tuple]
              ( ${Term(rootString)}.tt, ${Term(descentStrings)}.map(_.tt) )
        }

    Type.Refinement(Type[Resource], "Locus".tt, Type.Constant(name)).absolve match
      case '[type result <: Resource; result] => '{Universal.cast[result]($resource)}

trait Hellenism2:
  def makeClass[template <: AnyKind: Lucid]: Macro[ClassRef] =
    val symbol = Type[template].classSymbol.or:
      halt(m"the type ${Type[template].show} does not have a class")


    // The JVM binary name: a nested member joins its owner with `$`, where `fullName` (the
    // source name) joins with `.`; a module class's own name already ends in `$`.
    def binaryName(symbol: Symbol): String = symbol.owner.lay(symbol.name.s): owner =>
      owner match
        case owner: Symbol.Package =>
          if owner.root then symbol.name.s else owner.fullName.s+"."+symbol.name.s

        case owner =>
          binaryName(owner)+"$"+symbol.name.s

    // A proper type is linked with `classOf`, binding the class the caller itself links
    // against; only an unapplied type constructor needs a lookup by name.
    Type[template] match
      case '[proper] => '{ClassRef(${Term.classOf(Type[template])})}
      case _         => '{ClassRef(Class.forName(${Term(binaryName(symbol))}).nn)}
