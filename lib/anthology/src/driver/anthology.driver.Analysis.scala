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
package anthology.driver

import java.util.function as juf

import dotty.tools.dotc as dtd
import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.core.Contexts.Context

// What reads a session's trees for a tool whose compiler is loaded in layers
// (`Scalac.Loading.layered`). A tool's analysis extends it with a class which has a constructor
// of no parameters, and names that class; one instance is made for each session, in a
// classloader beneath the compiler's, and is asked through `anthology.Scalac.Session#analyse`.
//
// Like the driver, it is written against the compiler, the Scala library and the JDK alone,
// and is defined beside the compiler: so the class an analysis extends is the one its session's
// driver was made in, and the compiler and the context it is handed are of the classes it was
// compiled against. What it is asked and what it answers are bytes, whose meaning is the
// tool's own, since the tool's classes and the analysis's are not the same classes, whatever
// their names.
abstract class Analysis extends juf.BiFunction[Object, Object, Object]:
  // Answers a request about a session: `compiler` is the session's own, and `context` the base
  // context its compilations have added to. They are good on the calling thread, until the
  // session's next crash replaces them, so nothing of them is kept from one call to the next.
  def answer(compiler: dtd.Compiler, context: Context, request: Array[Byte]): Array[Byte]

  // Answers a request about an interactive session (`anthology.Scalac.Interactive#analyse`),
  // on the session's thread: its typed trees, and the contexts they are read under, are the
  // session's to give, and are good until its next run. An analysis which is not written for
  // an interactive session has nothing to say of one.
  def ask(session: Interactive, request: Array[Byte]): Array[Byte] =
    throw UnsupportedOperationException("anthology: the analysis does not answer for a session")

  // An interactive session has been opened, and this is its analysis: it is told once, on the
  // session's thread, before it is asked anything, so that it has the session to speak to
  // (`Interactive#tell`) without having been asked.
  def opened(session: Interactive): Unit = ()

  // Takes a request about an interactive session (`anthology.Scalac.Interactive.Poster#post`)
  // which is not answered: it is called on the caller's thread, whatever the session's thread
  // is doing, and returns at once. What is to be done on the session's thread it queues there
  // (`Interactive#later`), and what there is to say of it, it tells the tool
  // (`Interactive#tell`): so a request can wait behind a run without its sender waiting, and
  // be told that an edit overtook it.
  def post(session: Interactive, request: Array[Byte]): Unit =
    throw UnsupportedOperationException("anthology: the analysis takes no posted request")

  // The tree an interactive session is to type in place of the one it parsed of the source
  // `name`: a part which does not compile can be replaced by something of a known type, and
  // the rest typed as if it did. It is asked on the session's thread, before each run.
  def replace(name: String, tree: untpd.Tree)(using Context): untpd.Tree = tree

  final def apply(driver: Object | Null, request: Object | Null): Object =
    (driver, request) match
      case (driver: Driver, request: Array[Byte]) =>
        answer(driver.compiler, driver.context, request)

      case _ =>
        throw IllegalArgumentException("anthology: an analysis is asked with a driver and bytes")
