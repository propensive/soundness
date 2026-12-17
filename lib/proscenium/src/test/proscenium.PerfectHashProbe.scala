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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

import scala.quoted.*

// A macro for the suite to see a program spliced: the keys are generated from `seed` at
// compile time, searched, and the program for them inlined over `key`.
object PerfectHashProbe:
  def key(seed: Long, index: Int): Long =
    var value = seed + index*0x9E3779B97F4A7C15L
    value = (value ^ (value >>> 30))*0xBF58476D1CE4E5B9L
    value = (value ^ (value >>> 27))*0x94D049BB133111EBL
    value ^ (value >>> 31)

  def keys(seed: Long, count: Int): scala.Array[Long] = scala.Array.tabulate(count)(key(seed, _))

  inline def spliced(inline seed: Long, inline count: Int)(key: Long): Int =
    ${expand('seed, 'count, 'key)}

  def expand(seed: Expr[Long], count: Expr[Int], key: Expr[Long])(using Quotes): Expr[Int] =
    val hash = PerfectHash.search(keys(seed.valueOrAbort, count.valueOrAbort), 1)

    if hash == null then quotes.reflect.report.errorAndAbort("no perfect hash was found") else
      ' {
          val table = ${hash.quotedTable}
          ${hash.quoted(List(key))('table)}
        }

  // Nine names, which need a table of sixteen slots: seven are empty.
  val names: scala.List[String] =
    scala.List
      ( "Hamlet", "Macbeth", "Othello", "Cymbeline", "Pericles", "Coriolanus", "Timon", "Lear",
        "Troilus" )

  inline def named(key: String): Int = ${dispatched('key)}

  def dispatched(key: Expr[String])(using Quotes): Expr[Int] =
    val entries = names.zipWithIndex.map { (name, index) => (index, name) }
    val hashed = PerfectHash.dispatch(entries, key, '{-1})

    if hashed == null then quotes.reflect.report.errorAndAbort("no perfect hash was found")
    else hashed
