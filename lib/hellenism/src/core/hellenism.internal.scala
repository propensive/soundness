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

  // Whether the classpath of the compilation has a resource: that of the thread which compiles,
  // where a build tool sets one, or the classpath the macro itself was loaded from, which has
  // what the module is compiled against and so its requirements, which it does not run with.
  private def stream(name: String): Optional[java.io.InputStream] =
    val relativeName = if name.startsWith("/") then name.substring(1).nn else name

    Optional(Thread.currentThread.nn.getContextClassLoader()).let: loader =>
      Optional(loader.getResourceAsStream(relativeName))

    . or(Optional(classOf[hellenism.internal.type].getResourceAsStream("/"+relativeName)))

  private def present(name: String): Boolean = stream(name).lay(false): stream =>
    stream.close()
    true

  // For a macro which is given a resource, `cp"…"`, to read as it is expanded: the path the
  // resource names, which its type has, so that the term is never evaluated.
  def locus(resource: Term of Resource)(using Quotes): Text =
    def recur(tpe: Type): Optional[Text] = tpe.dealias match
      case Type.Refinement(parent, name, member) =>
        if name != "Locus".tt then recur(parent) else member match
          case Type.Constant(path: String) => path.tt
          case _                           => Unset

      case _ =>
        Unset

    recur(resource.tpe.widen).or:
      halt(m"the resource must be written as a classpath reference, cp\"…\"")

  // What that resource holds, on the classpath of the compilation, as the text it encodes.
  def content(resource: Term of Resource)(using Quotes): Text =
    val path = locus(resource)

    val input = stream(path.s).or:
      halt(m"there is no resource $path on the classpath of this compilation")

    try String(input.readAllBytes(), "UTF-8").tt finally input.close()

  // The value of a term which is a member of an object on the classpath of the compilation,
  // and takes nothing: a given which is already compiled, which a macro needs as a value.
  def compiled(term: Term)(using Quotes): Optional[Any] =
    // The name of the class which is compiled from an object, or from a package's own members.
    def binaryName(symbol: Symbol): Optional[String] = symbol.owner.let: owner =>
      owner match
        case owner: Symbol.Package =>
          if owner.root then symbol.name.s else owner.fullName.s+"."+symbol.name.s

        case owner: Symbol.Module =>
          binaryName(owner).let(_+"$"+symbol.name.s)

        case _ =>
          Unset

    def unwrap(term: Term): Term = term match
      case Term.Inlined(Nil, term) => unwrap(term)
      case term                    => term

    unwrap(term).symbol.let: symbol =>
      symbol.owner.let: owner =>
        owner match
          case owner: Symbol.Module => binaryName(owner).let: name =>
            try
              val loader = classOf[hellenism.internal.type].getClassLoader
              val module = Class.forName(name+"$", true, loader).nn
              val instance = module.getField("MODULE$").nn.get(null).nn
              Optional(module.getMethod(symbol.name.s).nn.invoke(instance))
            catch case error: (ReflectiveOperationException | LinkageError) => Unset

          case _ =>
            Unset

  // `resource.embed[value in Format]`: the format's `Embeddable`, which is evaluated here, is
  // given the resource's text and the type of the value, and what it makes is a `value`.
  def embed[target: Lucid](resource: Term of Resource): Macro[Any] =
    val (value: Type, format: Type) = Type[target].dealias match
      case Type.Refinement(value, name, format) if name == "Form".tt =>
        (value, format)

      case other =>
        halt(m"a resource is embedded as a value in a format, and ${other.show} names no format")

    val instance: Term =
      Term.summon(Type.Refinement(Type[Embeddable], "Self".tt, format)).or:
        halt(m"${format.show} is not a format a resource can be embedded in")

    val embeddable: Embeddable = compiled(instance) match
      case embeddable: Embeddable => embeddable

      case _ =>
        halt:
          m"""
            the Embeddable instance ${instance.show} must be a given of an object which is
            already compiled
          """

    val made: Term = embeddable.embed(value, content(resource), locus(resource))

    value.absolve match
      case '[value] => made.narrow[value]

  def classpath(context: Term of StringContext): Macro[Resource] =
    val name: String = context.value.or(halt(m"the path is not a literal")).parts.head

    val path = safely(name.tt.as[Path on Classpath]).or:
      halt(m"the path $name is not a valid classpath path")

    if !present(name) then halt(m"the path $name is not on the classpath")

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
