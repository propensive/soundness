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
package gossamer

import anticipation.*
import vacuous.*

// The mutable accumulator of text: Soundness's counterpart of `StringBuilder`, which it wraps. Its
// content is read with `apply()`, as a `Text`, so that accumulating text never needs `toString`.
final class TextBuilder(size: Optional[Int] = Unset) extends Builder[Text](size):
  private val builder: java.lang.StringBuilder =
    size.lay(java.lang.StringBuilder())(java.lang.StringBuilder(_))

  protected def put(text: Text): Unit = builder.append(text.s)
  protected def putChar(char: Char): Unit = builder.append(char)
  def put(char: Char): Unit = builder.append(char)
  protected def wipe(): Unit = builder.setLength(0)
  protected def result(): Text = builder.toString.nn.tt
  def length: Int = builder.length

  override def append(text: Text): this.type =
    builder.append(text.s)
    this

  override def append(char: Char): this.type =
    builder.append(char)
    this

  def append(int: Int): this.type =
    builder.append(int)
    this

  def append(long: Long): this.type =
    builder.append(long)
    this

  // The part of `text` from index `start` up to, but not including, `end`
  def append(text: Text, start: Int, end: Int): this.type =
    builder.append(text.s, start, end)
    this

  // `count` characters of `chars`, from index `start`
  def append(chars: scala.Array[Char], start: Int, count: Int): this.type =
    builder.append(chars, start, count)
    this

  def appendCodepoint(codepoint: Int): this.type =
    builder.appendCodePoint(codepoint)
    this

  def insert(index: Int, text: Text): this.type =
    builder.insert(index, text.s)
    this

  def insert(index: Int, char: Char): this.type =
    builder.insert(index, char)
    this

  def at(index: Int): Char = builder.charAt(index)
  def last: Char = builder.charAt(builder.length - 1)
  def update(index: Int, char: Char): Unit = builder.setCharAt(index, char)

  // Keeps the first `length` characters, discarding the rest
  def truncate(length: Int): this.type =
    builder.setLength(length)
    this

  // The content from index `start` up to, but not including, `end`
  def slice(start: Int, end: Int): Text = builder.substring(start, end).nn.tt
