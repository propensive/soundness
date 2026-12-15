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
package xenophile

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*

// The terminal step of a foreign call: turning a navigation into the tree that performs it. The
// steps before it — peeling the navigation apart, and checking it against the ecosystem's
// definitions — are shared, and live in `Xenophile.navigation`.
//
// There is one implementation per backend: `PanamaInvoke` (a JVM Panama downcall), `NativeInvoke`
// (a Scala Native `dlsym`/`CFuncPtr` call), `Wasm.Invoke` (a Wasm Component Model import),
// `Js.Invoke` (a Scala.js dynamic call) and `Kotlin.Invoke` (a direct JVM call). Each ecosystem
// names the ones that serve it in its `Emission` member, and `core` loads whichever the build put
// on the classpath reflectively — so it depends on none of them, and the single `call`
// extension can live here rather than being duplicated once per backend.
trait Materializer:
  def materialize[result: Lucid](self: Term of Foreign): Macro[result]

  // Turns an assignment to a member of a foreign value into the tree that makes it. Few
  // backends have foreign values with members that can be assigned to, so this is not one
  // which each must implement.
  def assign(self: Term of Foreign, member: Text, value: Term of Foreign.Expression): Macro[Unit] =
    halt(m"a member of a foreign value cannot be assigned to on this platform")

  // Turns a foreign promise into the tree that waits for it to settle, and reads what it
  // settles as.
  def await[result: Lucid](self: Term of Foreign): Macro[result] =
    halt(m"a foreign promise cannot be waited for on this platform")

  // Turns a block into the tree that makes a foreign promise of its value: the value which
  // the foreign side holds, and not a `Foreign`. Promises may be waited for in the block.
  def async[result: Lucid](body: Term of result): Macro[Any] =
    halt(m"a foreign promise cannot be made on this platform")
