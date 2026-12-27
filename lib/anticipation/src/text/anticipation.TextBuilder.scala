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
package anticipation

// The mutable accumulator of text: Soundness's counterpart of `StringBuilder`, which it wraps. Its
// content is read with `apply()`, as a `Text`, so that accumulating text never needs `toString`.
// `size` is the number of characters to make room for at first.
final class TextBuilder(size: Int) extends Draft[Text]:
  def this() = this(16)

  private val builder: java.lang.StringBuilder = java.lang.StringBuilder(size)

  protected update def put(text: Text): Unit = builder.append(text.s)
  protected update def putChar(char: Char): Unit = builder.append(char)
  update def put(char: Char): Unit = builder.append(char)
  protected update def wipe(): Unit = builder.setLength(0)
  protected def result(): Text = String(builder).tt
  def length: Int = builder.length

  override update def append(text: Text): Unit =
    builder.append(text.s)

  override update def append(char: Char): Unit =
    builder.append(char)

  update def append(int: Int): Unit =
    builder.append(int)

  update def append(long: Long): Unit =
    builder.append(long)

  // The part of `text` from index `start` up to, but not including, `end`
  update def append(text: Text, start: Int, end: Int): Unit =
    builder.append(text.s, start, end)

  // `count` characters of `chars`, from index `start`
  update def append(chars: scala.Array[Char], start: Int, count: Int): Unit =
    builder.append(chars, start, count)

  update def appendCodepoint(codepoint: Int): Unit =
    builder.appendCodePoint(codepoint)

  update def insert(index: Int, text: Text): Unit =
    builder.insert(index, text.s)

  update def insert(index: Int, char: Char): Unit =
    builder.insert(index, char)

  def at(index: Int): Char = builder.charAt(index)
  def last: Char = builder.charAt(builder.length - 1)
  update def update(index: Int, char: Char): Unit = builder.setCharAt(index, char)

  // Keeps the first `length` characters, discarding the rest
  update def truncate(length: Int): Unit =
    builder.setLength(length)

  // The content from index `start` up to, but not including, `end`
  def slice(start: Int, end: Int): Text = builder.substring(start, end).nn.tt
