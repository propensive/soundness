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

import java.util.function as juf

import anticipation.*
import austronesian.*
import contingency.*
import fulminate.*
import gossamer.*
import prepositional.*
import vacuous.*

// Anthology's end of the conversation with `anthology.driver.Interactive`, as `ScalacChannel`
// is its end of the conversation with `anthology.driver.Driver`: the driver is held as the JDK
// function it implements, what passes is an Austronesian `Pojo`, and these types are the
// protocol.
private[anthology] object InteractiveChannel:
  // A source of the module: its text, if it is open, and otherwise a file to be read when
  // another source refers to what it defines.
  case class Source(name: Text, text: Optional[Text])

  enum Request:
    case Version
    case Open(arguments: List[Text], sources: List[Source], pickling: Boolean)
    case Parse(name: Text, text: Text)
    case Type(name: Text, text: Text)
    case Close(name: Text)
    case Cancel
    case Ask(request: Data)
    case Post(request: Data)
    case Tasty(name: Text)
    case Shut

  type Function = juf.BiFunction[Object, juf.Function[Object, Object], Object]

  private val silent: juf.Function[Object, Object] = signal => java.lang.Boolean.TRUE

  private def fault: Nothing =
    panic(m"the interactive driver sent a value which was not understood")

  private def notices(pojo: Object | Null): List[Compiler.Notice] = pojo match
    case notices: scala.Array[Object] @unchecked =>
      List.build: list =>
        notices.foreach: notice =>
          ScalacChannel.signal(notice) match
            case noticed: ScalacChannel.Signal.Noticed => list.add(ScalacChannel.notice(noticed))
            case _                                     => fault

    case _ =>
      fault

  // How a run ended, as the driver says it: nothing, for a source which was closed and is not
  // a file to be typed again.
  private def outcome(pojo: Object | Null): Optional[Scalac.Interactive.Outcome] = pojo match
    case scala.Array(label: String, scala.Array(notices: scala.Array[Object] @unchecked))
    if label.tt == t"Finished" =>
      Scalac.Interactive.Outcome.Finished(this.notices(notices))

    case scala.Array(label: String, _) if label.tt == t"Cancelled" =>
      Scalac.Interactive.Outcome.Cancelled

    case scala.Array(label: String, scala.Array(message: String)) if label.tt == t"Failed" =>
      Scalac.Interactive.Outcome.Failed(message.tt)

    case scala.Array(label: String, _) if label.tt == t"Closed" =>
      Unset

    case _ =>
      fault

// `local` is the driver itself, where it is of the class Anthology is linked against: the
// compiler is then in Anthology's own classloader (`Scalac.Loading.Shared`).
private[anthology] class InteractiveChannel
  ( function: InteractiveChannel.Function, val local: Optional[anthology.driver.Interactive] ):

  import InteractiveChannel.*

  private def send(request: Request): Object | Null = function.apply(request.pojo, silent)

  def version: Text = ScalacChannel.text(send(Request.Version))

  // Opens the session. The driver keeps what it is sent with the request for as long as the
  // session is open, and gives it whatever the analysis tells the tool, as bytes, on whichever
  // thread the analysis tells it from.
  def open
    ( arguments: List[Text], sources: List[Source], heard: Data -> Unit, pickling: Boolean )
  :   Boolean =

    val listener: juf.Function[Object, Object] =
      case message: scala.Array[Byte] =>
        heard(ScalacChannel.bytes(message))
        java.lang.Boolean.TRUE

      case _ =>
        java.lang.Boolean.FALSE

    // The request is encoded as a `Request`, with its label, and not as the case it is.
    val request: Request = Request.Open(arguments, sources, pickling)
    ScalacChannel.affirmed(function.apply(request.pojo, listener))

  def parse(name: Text, text: Text): List[Compiler.Notice] =
    notices(send(Request.Parse(name, text)))

  def typecheck(name: Text, text: Text): Scalac.Interactive.Outcome =
    outcome(send(Request.Type(name, text))).or(fault)

  def close(name: Text): Optional[Scalac.Interactive.Outcome] = outcome(send(Request.Close(name)))

  // Stops the run in progress: it is the one request which does not wait for the session's
  // thread, and may be sent from any.
  def cancel(): Boolean = ScalacChannel.affirmed(send(Request.Cancel))

  def ask(request: Data)(using Tactic[Compiler.Error]): Data = send(Request.Ask(request)) match
    case answer: scala.Array[Byte] => ScalacChannel.bytes(answer)
    case _                         => abort(Compiler.Error())

  // Hands the analysis a request which it does not answer. Like `cancel`, it does not wait for
  // the session's thread, and may be sent from any.
  def post(request: Data): Unit =
    send(Request.Post(request))
    ()

  // The TASTy of a source as it was last typed, by the binary name of each top-level class it
  // defines: nothing, for a source which no run has finished for.
  def tasty(name: Text): Optional[Map[Text, Data]] = send(Request.Tasty(name)) match
    case scala.Array(classes: scala.Array[Object] @unchecked) =>
      Map.build: map =>
        classes.foreach:
          case scala.Array(name: String, bytes: scala.Array[Byte]) =>
            map(name.tt) = ScalacChannel.bytes(bytes)

          case _ =>
            fault

    case scala.Array() =>
      Unset

    case _ =>
      fault

  def shut(): Unit =
    send(Request.Shut)
    ()
