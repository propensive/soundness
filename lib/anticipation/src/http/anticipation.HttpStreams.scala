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

import java.util.concurrent.atomic as juca

object HttpStreams:
  // A minimal demand-aware pull protocol for HTTP message bodies: each call
  // to `next` produces at most `limit` bytes as one chunk, or `null` at the
  // end of the stream, and may block until input is available. Deliberately
  // dependency-free; richer streaming types (turbulence's `Source`,
  // zephyrine's `Stream`) adapt to and from it.
  object Body:
    val empty: Body = limit => null

    // A whole-value body, delivered in `limit`-bounded slices.
    // A body is a value which may be handed from thread to thread, so how far it has been read
    // is an atomic cell: each call takes the next slice, whichever thread makes it.
    def apply(data: Array[Byte]^{}): Body = new Body:
      private val position: juca.AtomicInteger = juca.AtomicInteger(0)

      def next(limit: Int): Array[Byte]^{} | Null =
        val start = position.getAndUpdate(at => data.length.min(at + limit.max(0)))

        if start >= data.length then null
        else Array.from(data.stdlib.slice(start, data.length.min(start + limit)))

    // A chunked body from a legacy iterator (this module sits below murmuration, so it is the
    // stdlib's); `limit` cannot bound the chunks' own sizes.
    def apply(chunks: scala.collection.Iterator[Array[Byte]^{}]^): Body^{chunks} = limit =>
      if chunks.hasNext then chunks.next() else null

    // A chunked body from a lazy chain of chunks, forced one cell per call;
    // as above, `limit` cannot bound the chunks' own sizes.
    def apply(chain: Chain[Array[Byte]^{}]): Body = new Body:
      private val remaining: juca.AtomicReference[Chain[Array[Byte]^{}]] =
        juca.AtomicReference(chain)

      def next(limit: Int): Array[Byte]^{} | Null =
        val step: Chain[Array[Byte]^{}] => Chain[Array[Byte]^{}] =
          case _ #:: tail => tail
          case finished   => finished

        remaining.getAndUpdate(chain => step(chain.nn)).nn match
          case chunk #:: _ => chunk
          case _           => null

  trait Body:
    def next(limit: Int): Array[Byte]^{} | Null

  type Content = (Text, Body)

sealed trait HttpStreams
