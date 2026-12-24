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
package rudiments

import java.util.concurrent.atomic as juca

// A reserve of one reusable instance for each thread, lent to one user at a time.
//
//     private object parsers extends Reserve[Parser]:
//       protected def make(): Parser^ = new Parser
//
//     parsers.lend: parser =>
//       parser.reset(input)
//       parser.parse()
//
// It is for an object which is costly to make and can be used again when it has been reset: a
// parser with its buffers. Keeping one in a `ThreadLocal` and handing it to whoever asks says
// that there is one for each thread, which is not that it has one user: code which runs while
// it is in use, on the same thread, and asks again would be handed the instance in use. Here
// the instance is taken out of the reserve for as long as it is lent, so whoever asks in that
// time is lent a new one, and the reference each is lent is the only one there is. The one
// lent last is the one kept.
//
// A `ThreadLocal` cannot say that what it holds is a capability, so the instance is held as an
// `AnyRef`. That is the whole of what is asserted, and it is asserted here: that the instance
// taken from an emptied slot is exclusively the taker's.
abstract class Reserve[resource <: AnyRef]:
  // A new instance, for a thread which has none, or whose own is on loan.
  protected def make(): resource^

  // Called on an instance as it is given back, before it is kept: whatever it took up for the
  // one use — an input it was reading, say — is let go here, so that the reserve, which lasts
  // as long as its thread, keeps nothing which that use lent.
  protected def settle(resource: resource^): Unit = ()

  private val slots: ThreadLocal[juca.AtomicReference[AnyRef | Null]] =
    new ThreadLocal[juca.AtomicReference[AnyRef | Null]]:
      override def initialValue(): juca.AtomicReference[AnyRef | Null] =
        juca.AtomicReference(null)

  // Lends the thread's instance, or a new one if that is on loan, for the duration of `block`.
  // A plain method, and not inline, so that the instance is a parameter of the lambda and
  // cannot be its result.
  def lend[result](block: resource^ => result): result =
    val resource: resource^ = take()
    try block(resource) finally give(resource)

  // The two halves of `lend`, for a user which must consume a capability of its own while it
  // holds the instance, which the body of a lambda may not. What `take` returns is nobody
  // else's, since it has left the reserve; `give` consumes it, and an instance which is never
  // given back is only not used again.
  def take(): resource^ = slots.get.nn.getAndSet(null) match
    case null     => make()
    // [field-purity] the slot's instance, exclusively the taker's once the slot is emptied
    case resource => Universal.cast[resource^](resource)

  def give(consume resource: resource^): Unit =
    settle(resource)
    // [field-purity] the consumed instance, held untyped until it is next taken
    slots.get.nn.lazySet(Universal.cast[AnyRef](resource))
