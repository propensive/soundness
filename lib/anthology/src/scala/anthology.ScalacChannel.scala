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
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*
import murmuration.to

// Anthology's end of the conversation with `anthology.driver.Driver`, which is the only code
// linked against the Scala compiler's internals. The driver is of a class in another
// classloader, unless the choice is `Scalac.Loading.Shared`, so it is held as the JDK function
// it implements, and what passes is an Austronesian `Pojo`: these types are the protocol, and
// their derived encodings are the layout the driver reads and writes by hand.
private[anthology] object ScalacChannel:
  case class Source(name: Text, content: Text)

  case class Extent(startLine: Int, startColumn: Int, endLine: Int, endColumn: Int)
  derives Discernible

  case class Classfile(path: Text, content: Data) derives Discernible

  // Another place a diagnostic concerns; and one edit, with the number and the title of the
  // fix it is part of. A fix is sent as its edits, and not as a record which holds them: a
  // record within a list within a record is more than the derived decoder can yet read (#1752).
  case class Place(file: Text, span: Optional[Extent], message: Text) derives Discernible

  case class Patch(fix: Int, title: Text, file: Text, span: Extent, replacement: Text)
  derives Discernible

  enum Request:
    case Version
    case Open(arguments: List[Text], warm: Boolean)
    case Run(sources: List[Source])
    case Emitted

  // What a driver says while it runs. Its answer to each is whether to go on.
  enum Signal derives Discernible:
    case Noticed
      ( level:   Int,
        file:    Text,
        message: Text,
        span:    Optional[Extent],
        markup:  Optional[Text],
        code:    Optional[Text],
        related: List[Place],
        patches: List[Patch] )

    case Progressed(percentage: Int, stage: Text)
    case Polled

  type Function = juf.BiFunction[Object, juf.Function[Object, Object], Object]

  private val silent: juf.Function[Object, Object] = signal => java.lang.Boolean.TRUE

  // A diagnostic as the driver sent it. `level` is the ordinal of its importance.
  def notice(noticed: Signal.Noticed): Compiler.Notice =
    def area(extent: Extent): Span =
      Span.area(extent.startLine.z, extent.startColumn.z, extent.endLine.z, extent.endColumn.z)

    val span: Optional[Span] = noticed.span.let(area)

    val related: List[Compiler.Notice.Related] = noticed.related.map: place =>
      Compiler.Notice.Related(place.file, place.span.let(area), place.message)

    // The patches of one fix are together, in the order the compiler gave them.
    def gather(patches: List[Patch]): List[Compiler.Notice.Fix] = patches match
      case Nil =>
        Nil

      case head :: _ =>
        val (own, rest) = patches.partition(_.fix == head.fix)

        val edits: List[Compiler.Notice.Edit] = own.map: patch =>
          Compiler.Notice.Edit(patch.file, area(patch.span), patch.replacement)

        Compiler.Notice.Fix(head.title, edits) :: gather(rest)

    val fixes: List[Compiler.Notice.Fix] = gather(noticed.patches)

    // Under `-Zbolt-codes`, Proscala gives an error or a warning a bolt code, which it writes in
    // the heading of its own report rather than in the message.
    val code: Optional[Bolt] = noticed.code.let: code =>
      val bolt = Bolt.parse(code)
      if bolt.coded then bolt else Unset

    Compiler.Notice
      ( Compiler.Importance.fromOrdinal(noticed.level),
        noticed.file,
        noticed.message,
        span,
        noticed.markup,
        code,
        related,
        fixes )

  // What a driver reports to while it runs: each diagnostic becomes a `Compiler.Notice` of the
  // process, each change in progress a `Compiler.Progress`, and the reply is whether the
  // process is still wanted, which is how `abort` reaches the compiler.
  def listener(process: Compiler.Process)(using loggable: (Compiler.Event is Loggable)^)
  :   juf.Function[Object, Object]^{loggable} =

    signal =>
      val continue: Boolean = ScalacChannel.signal(signal) match
        case noticed: Signal.Noticed =>
          Log.fine(Compiler.Event.Notice(t"${noticed.file}: ${noticed.message}"))
          process.put(notice(noticed))
          true

        case Signal.Progressed(percentage, stage) =>
          process.put(Compiler.Progress(percentage/100.0, stage))
          process.continue

        case Signal.Polled =>
          process.continue

      java.lang.Boolean.valueOf(continue).nn

  // The two ends are compiled together, from one source tree, so a value which does not
  // decode is a fault in this library, and nothing a caller could recover from.
  private def fault: Nothing = panic(m"the compiler driver sent a value which was not understood")

  // What the driver sends is read by hand, a leaf at a time, in the layout Austronesian
  // derives for these types (which the tests hold it to). A derived decoder cannot be used
  // here yet: under capture checking it retains the tactic it raises through, which wisteria's
  // derivation has no way to say, and it gives the bytes of a record a capability of their
  // own, which nothing outside it could then keep (#1752).
  def signal(pojo: Object | Null): Signal = pojo match
    case scala.Array(label: String, scala.Array(level: Integer, file: String, message: String,
        span: scala.Array[Object] @unchecked, markup: scala.Array[Object] @unchecked,
        code: scala.Array[Object] @unchecked, related: scala.Array[Object] @unchecked,
        fixes: scala.Array[Object] @unchecked)) if label.tt == t"Noticed" =>

      Signal.Noticed
        ( level.intValue, file.tt, message.tt, optional(span)(extent), optional(markup)(text),
          optional(code)(text), several(related)(place), several(fixes)(patch) )

    case scala.Array(label: String, scala.Array(percentage: Integer, stage: String))
    if label.tt == t"Progressed" =>
      Signal.Progressed(percentage.intValue, stage.tt)

    case scala.Array(label: String, _) if label.tt == t"Polled" =>
      Signal.Polled

    case _ =>
      fault

  private def optional[value](pojo: scala.Array[Object])(decode: (Object | Null) => value)
  :   Optional[value] =

    if pojo.length == 0 then Unset else decode(pojo(0))

  private def several[value](pojo: scala.Array[Object])(decode: (Object | Null) => value)
  :   List[value] =

    List.build: list =>
      pojo.foreach: element => list.add(decode(element))

  private def place(pojo: Object | Null): Place = pojo match
    case scala.Array(file: String, span: scala.Array[Object] @unchecked, message: String) =>
      Place(file.tt, optional(span)(extent), message.tt)

    case _ =>
      fault

  private def patch(pojo: Object | Null): Patch = pojo match
    case scala.Array(fix: Integer, title: String, file: String,
        span: scala.Array[Object] @unchecked, replacement: String) =>
      Patch(fix.intValue, title.tt, file.tt, extent(span), replacement.tt)

    case _ =>
      fault

  private def extent(pojo: Object | Null): Extent = pojo match
    case scala.Array(startLine: Integer, startColumn: Integer, endLine: Integer,
        endColumn: Integer) =>
      Extent(startLine.intValue, startColumn.intValue, endLine.intValue, endColumn.intValue)

    case _ =>
      fault

  def classfiles(pojo: Object | Null): List[Classfile] = pojo match
    case entries: scala.Array[Object] @unchecked =>
      List.build: list =>
        entries.foreach:
          case scala.Array(path: String, content: scala.Array[Byte]) =>
            list.add(Classfile(path.tt, bytes(content)))

          case _ =>
            fault

    case _ =>
      fault

  private def bytes(content: scala.Array[Byte]): Data =
    safely[Pojo.Error](Pojo(content).as[Data]).or(fault)

  def text(pojo: Object | Null): Text = pojo match
    case string: String => string.tt
    case _              => fault

  def affirmed(pojo: Object | Null): Boolean = pojo match
    case boolean: java.lang.Boolean => boolean.booleanValue
    case _                          => fault

// `analysis` is the tool's own reader of trees, where the compiler is loaded in layers: an
// `anthology.driver.Analysis` of the classloader beneath the driver's, held as the JDK function
// it is.
private[anthology] class ScalacChannel
  ( function: ScalacChannel.Function,
    val local: Optional[anthology.driver.Driver],
    analysis:  Optional[juf.BiFunction[Object, Object, Object]] = Unset ):

  import ScalacChannel.*

  // The driver takes a pure function, and calls it only until `apply` returns: whatever the
  // listener retains is in use for no longer than this call.
  private def send(request: Request, signal: juf.Function[Object, Object]^): Object | Null =
    function.apply(request.pojo, signal)

  // The version of the compiler the driver is linked against, as it reports itself.
  def version: Text = text(send(Request.Version, silent))

  // Processes the arguments into a base context, loading the classpath's symbol table: `false`
  // if the compiler would not accept them.
  def open(arguments: List[Text], warm: Boolean): Boolean =
    affirmed(send(Request.Open(arguments, warm), silent))

  // Compiles, reporting to `signal`: `true` if an error was reported. A crash of the compiler
  // is thrown.
  def run(sources: Map[Text, Text], signal: juf.Function[Object, Object]^): Boolean =
    affirmed(send(Request.Run(sources.to[List].map(Source(_, _))), signal))

  def emitted: List[Classfile] = classfiles(send(Request.Emitted, silent))

  // Asks the analysis, which is handed the driver itself, and so its compiler and its context.
  // What it throws is thrown through the call.
  def analyse(request: Data)(using Tactic[Compiler.Error]): Data =
    analysis.lay(abort(Compiler.Error())): analysis =>
      analysis.apply(function, request.pojo) match
        case answer: scala.Array[Byte] => bytes(answer)
        case _                         => abort(Compiler.Error())
