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
package exoskeleton

import scala.caps

import ambience.*
import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import gossamer.*
import parasite.*
import profanity.*
import quantitative.*
import rudiments.*
import symbolism.*
import turbulence.Stdio
import vacuous.*
import murmuration.to

object Cli:
  // The request which awaits the log and the request which writes it are different clients of
  // one daemon, on different threads, so both the messages and the promise which ends the wait
  // are atomic cells.
  private val messages: Atomic.Ref[List[Text]] = Atomic.Ref(Nil)
  private val trigger: Atomic[Promise[Unit]] = Atomic(Promise())

  def prepare(): Unit =
    messages() = Nil
    trigger() = Promise()

  def done(): Unit = trigger().offer(())
  def log(input: Text): Unit = messages.since(input :: _).unit

  def await()(using Monitor^): List[Text] =
    safely(trigger().await(10.0*Second)) yet messages().reverse


  def arguments
    ( textArguments: List[Text],
      focus:         Optional[Int]     = Unset,
      position:      Optional[Int]     = Unset,
      tab:           Optional[Ordinal] = Unset )
  :   List[Argument] =

    val target = focus.let(_ + 1).or(0)

    val padded =
      if textArguments.size >= target then textArguments
      else textArguments + List.fill(target - textArguments.size)(t"")

    // The focused word always carries a cursor, so the interpreter can tell which word is being
    // completed: at the end of the word when the shell does not say where (bash passes no
    // position), which is where its whole-word prefix matching assumes it anyway.
    padded.indexed.map: (text, ordinal) =>
      val index = ordinal.n0
      val cursor = if focus == index then position.or(text.length) else Unset
      Argument(index, text, cursor, tab, Argument.Format.Full)


// A `Cli` is a *capability*: it carries the live stdio, signal-dispatch and completion state of
// one command-line invocation, whose lifetime is the `process` scope that introduces it.
// `Exclusive` because an invocation has a single owner; nothing may retain it past the exit.
trait Cli
extends Console, caps.ExclusiveCapability, WorkingDirectory.Provider, Environment.Provider,
  Stdio.Provider:
  def arguments: List[Argument]
  def environment: Environment
  def workingDirectory: WorkingDirectory
  def proceed: Boolean
  def login: Login

  // Every flag which has been read or registered, with whether its type takes a value (it
  // does where it has an operand to name). An interpreter cannot tell a flag's values from
  // the operands which follow them without it, and nothing else says it: a flag is declared
  // where it is read, not in a schema.
  private val registered: Registry.Shared[Flag, Boolean] = Registry.Shared()

  def register(flag: Flag, discoverable: Discoverable, operand: Optional[Text]): Unit =
    registered(_(flag) = operand.present)

  // Whether the flag's type takes a value, as it was registered; a flag which was not is
  // taken to, since it is being asked for its value.
  protected def valued(flag: Flag): Boolean = registered(_.snapshot()).at(flag).or(true)

  // How many of the separate words which follow `key`, the argument a flag was written as,
  // are its values by the interpreter's reading: nothing, for a flag which was never
  // registered.
  protected def uptake(interpreter: Interpreter)(key: Argument): Optional[Int] =
    registered(_.snapshot()).to[List].seek { (flag, _) => flag.matches(key) }.lay(0):
      (flag, valued) => interpreter.uptake(flag, valued)

  // The arguments among these which are no flag's (see `operands`, the extension which asks
  // this): every one of them, for a `Cli` which interprets nothing.
  def operands(arguments: List[Argument]): List[Argument] = arguments
  def record(statuses: List[Status]): Unit = ()
  def present(flag: Flag): Unit = ()

  // Records that `flag` is required, and whether it was actually specified. Requirements are
  // accrued, never failed fast: an `Invocation` collects the missing flags for `execute` to
  // report together, and a `Completion` notes the requiredness for help, while continuing to
  // offer suggestions — completing a command whose required flags are not yet all present is
  // the common case.
  def demand(flag: Flag, present: Boolean): Unit = ()

  // Records that `flag` was specified but its operand could not be decoded, with the reason.
  // Like `demand`, faults are accrued for `execute` to report together, and never preclude
  // completions.
  def fault(flag: Flag, message: Text): Unit = ()

  // The flag's raw operand arguments, or `Unset` if the flag was not specified at all.
  def locate(flag: Flag): Optional[List[Argument]] = Unset
  def explain(update: (Optional[Text] aka "prior") ?=> Optional[Text]): Unit = ()

  // Records a successful `Subcommand` match during dispatch; `matches` is the contiguous
  // sequence of subcommand names matched so far, from the first argument onwards.
  def matched(argument: Argument): Unit = ()
  def matches: List[Text] = Nil

  // `Atomic.Ref`, not `Atomic[…]`: the match type does not reduce over an opaque type such as
  // `proscenium.List`, because its final arm needs the scrutinee proved distinct from `Int`,
  // `Long` and `Boolean`, and an opaque type's representation is not visible here to prove it.
  private val signalHandlers: Atomic.Ref[List[PartialFunction[Signal, Signal.Response]]] =
    Atomic.Ref(Nil)

  // The handlers which are asked about a signal only once every trap has deferred it, or
  // had nothing to say.
  private val signalFallbacks: Atomic.Ref[List[PartialFunction[Signal, Signal.Response]]] =
    Atomic.Ref(Nil)

  override def trap(handler: PartialFunction[Signal, Signal.Response]): Unit =
    signalHandlers.since(handler :: _)

  override def fallback(handler: PartialFunction[Signal, Signal.Response]): Unit =
    signalFallbacks.since(handler :: _)

  override def untrap(handler: PartialFunction[Signal, Signal.Response]): Unit =
    signalHandlers.since(_.filter(!Universal.eq(_, handler)))
    signalFallbacks.since(_.filter(!Universal.eq(_, handler)))

  // The traps are asked, the newest first, and then the fallbacks, likewise; a signal which
  // none of them decides is rejected.
  def dispatchSignal(signal: Signal): Signal.Response =
    def loop(handlers: List[PartialFunction[Signal, Signal.Response]], last: Boolean)
    :   Signal.Response =

      handlers match
        case Nil =>
          if last then Signal.Response.Reject else loop(signalFallbacks(), true)

        case pf :: rest =>
          if pf.isDefinedAt(signal) then pf(signal) match
            case Signal.Response.Defer => loop(rest, last)
            case decided               => decided
          else loop(rest, last)

    loop(signalHandlers(), false)

  def parameter[operand: Interpretable](flag: Flag)(using (? <: operand) is Discoverable)
  :   Optional[operand]


  def suggest
    ( argument: Argument,
      update:   (List[Suggestion] aka "prior") ?=> List[Suggestion],
      prefix:   Text,
      suffix:   Text )
  :   Unit =

    return
