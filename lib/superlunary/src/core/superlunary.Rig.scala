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
package superlunary

import java.nio.file as jnf
import java.util.function as juf

import scala.quoted.*

import ambience.*
import anthology.*
import anticipation.*
import contingency.*
import digression.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import inimitable.*
import prepositional.*
import rudiments.at
import serpentine.*
import spectacular.*
import vacuous.*
import pathInterfaces.pathOnLocal
import systems.javaBaseSystem

object Rig:
  // The staging compiler always names the class it generates `Generated$Code$From$Quoted`, in
  // the empty package. A rig's staged code is therefore compiled into this subdirectory of its
  // output, and never sits at the root of a classpath entry: there, every later staging
  // compiler in the same JVM — `murmuration.optimize` inside a benchmark, say — would have its
  // own generated class shadowed by the rig's, since a classloader asks its parent first.
  inline val Staged = "staged"

  // Where under `out` a rig's staged code is compiled to. A method of its own, and not written
  // in `dispatch`, which is inlined into every caller: there, the path's encoding is checked
  // again at each call site, and does not pass capture checking in all of them.
  // The name is written out: `/` checks a name as the code is compiled, and reads only a
  // literal, which `Staged` becomes only once it is inlined.
  def staged(out: Path on Local): String = (out / "staged").on[Local].encode.s

  // The rig's generated class, read from `Staged` through `parent`, which may serve its
  // resources from a directory, a jar or a packaged executable alike.
  def generated(parent: ClassLoader): Class[?] =
    StagedClassloader(parent).loadClass("Generated$Code$From$Quoted").nn

  // Defines the classes found under `Staged`, and only those: everything else is the
  // parent's. A class asked for here is one the parent has already failed to find.
  private final class StagedClassloader(parent: ClassLoader) extends ClassLoader(parent):
    override def findClass(name: String | Null): Class[?] | Null =
      val resource = s"$Staged/${name.nn.replace('.', '/')}.class"
      val stream = getParent.nn.getResourceAsStream(resource)

      // The parent's own `findClass`, which this overrides, fails with the exception due.
      if stream == null then super.findClass(name).nn else
        val bytes = try stream.readAllBytes().nn finally stream.close()
        defineClass(name, bytes, 0, bytes.length).nn

  // A value which will not cross is a failure of the rig, to whoever dispatched to it. A
  // method of its own, and not written in `dispatch`, which is inlined into every caller: a
  // suite of many benchmarks is near the size a class may be, and has no room for a copy each.
  def crossing(using tactic: Tactic[Rig.Error]): Tactic[Stageable.Error] =
    tactic.contramap: error =>
      val reason = error.reason match
        case Stageable.Error.Reason.Form  => Rig.Error.Reason.Deserialization
        case Stageable.Error.Reason.Value => Rig.Error.Reason.Unknown

      Rig.Error(reason)(using error.diagnostics)

  // RemoteError → Rig.Error
  // The failure of the marshalling boundary, not of the staged code: a value could not be
  // written into the rig's `Transport`, or read back out of it.
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case Serialization   extends Reason(1)
      case Deserialization extends Reason(2)
      case Unknown         extends Reason(3)
      case Staging         extends Reason(4)
      case Invocation      extends Reason(5)

    given Reason is Showable =
      case Reason.Serialization   => t"the output could not be serialized"
      case Reason.Deserialization => t"the input could not be deserialized"
      case Reason.Unknown         => t"of an unknown reason"
      case Reason.Staging         => t"the staged code could not be built or deployed"
      case Reason.Invocation      => t"the staged code could not be invoked"

  // `detail` is what the rig knows of the failure beyond its reason: why a process could not
  // be started, or what it wrote before it failed.
  case class Error(reason: Rig.Error.Reason, detail: Optional[Message] = Unset)
    ( using Diagnostics )
  extends fulminate.Error(121, 1, reason.number)
    ( detail.lay(m"failed to perform a remote operation because $reason"): detail =>
        m"failed to perform a remote operation because $reason: $detail" )

trait Rig(using classloader0: Classloader) extends Targetable, Formal, Transportive:
  type Result[output]
  type Transport <: Object

  protected val scalac: Scalac[?, ?]

  // Runs the staged function remotely; a failure to launch or to reach it is a `Rig.Error`.
  protected def invoke[output](stage: Stage[output, Form, Target])(using Tactic[Rig.Error])
  :   Result[output]

  // Keyed by call site AND the staged tree's printed form: one call site may legitimately
  // dispatch different trees (an axial benchmark stages one tree per implementation), and
  // trees which differ only in `References`-transported data share one compilation.
  private val cache: Registry.Shared[(Codepoint, Text), (Target, (Form => Form))] =
    Registry.Shared()

  protected val classloader = classloader0

  def classpath(out: Path on Local): LocalClasspath =
    // The rig's own classloader, not the thread's context loader: under a test-running host
    // such as fume, the suite's classes live in an isolating `URLClassLoader`, and a pooled
    // thread's context loader may be the host's own.
    val entries = Classpath.Directory(out) :: LocalClasspath.of(Classloader[Rig]).entries

    LocalClasspath(entries*)

  lazy val settings2: staging.Compiler.Settings =
    staging.Compiler.Settings.make(None, scalac.commandLineArguments.stdlib.map(_.s))

  lazy val compiler2: staging.Compiler = staging.Compiler.make(classloader.java)(using settings2)

  // What the compiler of the staged code is given. A rig whose code runs where there is no JVM
  // says here which universe it is compiled for, and against which classpath: an option named
  // here is read after the classpath the staging compiler takes from the rig's classloader,
  // and takes its place.
  def arguments(using Tactic[Rig.Error]): List[Text] = scalac.commandLineArguments

  // Builds and deploys the staged code under `path`; a failure to do so is a `Rig.Error`.
  def stage(path: Path on Local)(using Tactic[Rig.Error]): Target


  inline def dispatch[output]
    ( body: (References over Transport) ?=> Quotes ?=> Expr[output] )
    ( using codepoint:  Codepoint,
            properties: System,
            directory:  TemporaryDirectory,
            stageable:  Stageable over Transport in Form )
  :   Result[output] raises Compiler.Error raises Rig.Error =

    val references: References over Transport = References[Transport]()

    // A throwaway probe pass constructs the tree once to fingerprint it, before deciding
    // whether it is already compiled; its `References` instance is discarded so that the
    // real allocation happens exactly once on either path below.
    val fingerprint: Text =
      val probe: References over Transport = References[Transport]()
      given staging.Compiler = compiler2

      staging.withQuotes: quotes ?=>
        val expr =
          ' {
              (array: scala.Array[Object]) =>
                $ {
                    // As with `incoming` below: launder the reach `.rd` capability off
                    // the quoted array reference.
                    probe() = Universal.cast[Expr[scala.Array[Object]]]('array)
                    body(using probe)
                  }
            }

        // The tree's structure, not its source: the source-code printer behind `show` fails on
        // the capture annotations which inline code from a capture-checked library carries.
        import quotes.reflect.*
        Printer.TreeStructure.show(expr.asTerm).tt

    val key: (Codepoint, Text) = (codepoint, fingerprint)

    val (target: Target, function: (Form => Form)) =
      if cache(_.defines(key)) then
        given staging.Compiler = compiler2

        // This is necessary to allocate references as a side effect
        staging.withQuotes:
          ' {
              (array: scala.Array[Object]) =>
                $ {
                    // As with `incoming` below.
                    references() = Universal.cast[Expr[scala.Array[Object]]]('array)
                    body(using references)
                  }
            }

        cache(_.at(key)).or(panic(m"the staged function was removed from its cache"))

      else
        val uuid = Uuid()(using capricious.Random.secure)

        val out = (temporaryDirectory / uuid).on[Local]

        deleteOnShutdown(jnf.Paths.get(out.encode.s).nn)

        val settings: staging.Compiler.Settings =
          staging.Compiler.Settings.make
            ( Some(Rig.staged(out)), arguments.stdlib.map(_.s) )

        given compiler: staging.Compiler =
          staging.Compiler.make(classloader.java)(using settings)

        // A Scala function, and not a `java.util.function.Function`: that is a Java interface
        // on the JVM, whose parameter may be null, and a Scala trait where there is no JVM,
        // whose parameter may not, so a lambda typed against one does not implement the other.
        val function: (Form => Form) = staging.run:
          ' {
              form =>
                // Bound once: splices read transported values from this array, so it must
                // not be re-deserialized per evaluation — a spliced value inside a hot loop
                // would otherwise decode the whole transport on every iteration.
                // The form was serialised by this same `Stageable`, so it deserialises.
                val incoming: scala.Array[Object] = unsafely(stageable.deserialize(form))

                stageable.serialize:

                  val array = new scala.Array[Object](1)

                  array(0) =
                    stageable.embed[output]:
                      $ {
                          // A quoted reference to the `incoming` val is charged that val's
                          // reach `.rd` capability at inline expansion sites, which the pure
                          // `Expr[Array[Object]]` slot cannot hold; the staged program never
                          // mutates the array through this alias.
                          references() = Universal.cast[Expr[scala.Array[Object]]]('incoming)
                          body(using references)
                        }

                  array
            }

        val target = stage(out)
        cache(_(key) = (target, function))

        (target, function)

    given crossing: Tactic[Stageable.Error] = Rig.crossing

    invoke[output]
      ( Stage
          ( target,
            function =>
              stageable.extract[output]:
                Universal.cast[Transport]:
                  stageable.deserialize(function(stageable.serialize(references())))
                  . head ) )
