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
package sedentary

import anthology.*
import anticipation.*
import gossamer.*
import hellenism.*
import jacinta.*
import prepositional.*
import superlunary.*
import vacuous.*

// A type whose values say where a benchmark's code is to run. A plan spread over an axis of
// such values measures each cell where its value says: the platform is then a coordinate of
// the benchmark like any other, written where the benchmark is, and what differs between
// platforms is read across a row of its table.
object Venue:
  // A rig which a measurement can be dispatched to: its result comes back as it is, and its
  // values cross as JSON.
  type Measurer = Rig:
    type Result[output] = output
    type Form = Text
    type Transport = Json

trait Venue extends Typeclass:
  // The rig the code is staged for and run by; `Unset` for the JVM of the plan's own device,
  // which alone can say what a body allocated.
  def rig(value: Self): Optional[Venue.Measurer]

  // Whether what runs the code is here to run it. A cell whose venue is not is left out, as a
  // cell is which the body does not define.
  def available(value: Self): Boolean

// The platforms Soundness is built for, as where a benchmark may be run. The JVM is that of
// the benchmark's own device; the others run on this machine.
object Platform:
  // The rigs are made where the plan is spread, in the benchmark's own module: what its
  // dependencies are on another platform is its build's to say, and is read as it is compiled.
  given venue: (classloader: Classloader, counterparts: Counterparts) => Platform is Venue =
    new Venue:
      type Self = Platform

      private lazy val node: superlunary.Node = superlunary.Node()
      private lazy val nodeWasm: superlunary.Node =
        superlunary.Node(superlunary.Node.Engine.WebAssembly)
      private lazy val wasmtime: superlunary.Wasmtime = superlunary.Wasmtime()
      private lazy val hasNode: Boolean = superlunary.Node.available

      // A module of Scala.js's needs proposals which Node has had without flags since its
      // release 24; the optimizing compiler of an earlier one is stopped by a module as large
      // as a benchmark's, so its cells are left out there, and not measured without it.
      private lazy val hasNodeWasm: Boolean = superlunary.Node.release.lay(false)(_ >= 24)

      private lazy val hasWasmtime: Boolean = superlunary.Wasmtime.available

      // An executable is linked as one which is to be measured is: optimized, as the JVM's
      // compiler and an engine's would have it. It can be only where the build has said
      // which plugin of the compiler's writes for Scala Native, and there is a C compiler.
      private lazy val native: superlunary.ScalaNative =
        superlunary.ScalaNative(List(nativeOptions.mode.releaseFast))

      private lazy val hasNative: Boolean =
        superlunary.ScalaNative.available && counterparts.plugin(t"nir").present

      def rig(platform: Platform): Optional[Venue.Measurer] = platform match
        case Platform.Jvm      => Unset
        case Platform.Node     => node
        case Platform.NodeWasm => nodeWasm
        case Platform.Wasmtime => wasmtime
        case Platform.Native   => native

      def available(platform: Platform): Boolean = platform match
        case Platform.Jvm      => true
        case Platform.Node     => hasNode
        case Platform.NodeWasm => hasNodeWasm
        case Platform.Wasmtime => hasWasmtime
        case Platform.Native   => hasNative

enum Platform:
  // The JVM; Node's JavaScript engine; Node's WebAssembly engine; wasmtime, which runs a WASI
  // component; and this machine itself, which runs an executable of Scala Native's.
  case Jvm, Node, NodeWasm, Wasmtime, Native
