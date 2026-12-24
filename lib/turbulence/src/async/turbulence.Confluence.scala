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
package turbulence

import java.util.concurrent as juc

import scala.caps

import anticipation.*
import fulminate.*
import parasite.*
import prepositional.*
import rudiments.*
import vacuous.*
import zephyrine.*

// Fan-in: merges several pull endpoints into one, in arrival order. Pull
// architecture admits no `select` over blocked refills, so this is the
// honest cost of multiplexing: one pump task per input, each pulling
// block-sized credits into a shared bounded queue — a full queue parks the
// pumps, so slow consumption backpressures every input — and a reader
// endpoint that parks while the queue is empty. The merged stream ends when
// every input has ended; an input's failure is rethrown from the reader's
// next refill.
//
// An input is given as a `Stream.Source`, which opens it, not as an open stream: a stream is
// single-owner, and its owner here is the pump which drains it, on another task. So each pump
// opens its own, and nobody else ever holds it — there is no stream for the caller to keep
// using beside the pump (#2898). What a source captures is retained by a task, so it must be
// `Durable`, and the merged stream captures it too: it cannot leave the scope of anything its
// inputs read. A source which raises as it opens fails the merge, through its pump's tactic.
object Confluence:
  private object End

  private class Block(val storage: AnyRef, val start: Int, val size: Int)

  def apply[medium, cap^ <: {caps.any.only[anticipation.Durable]}]
    ( sources: (Stream.Source[medium]^{cap})* )
    ( using addressable0: medium is Addressable,
            buffering:    Buffering,
            monitor:      Monitor^,
            probate:      Probate.Shared )
  :   (Stream[medium] over Credit)^{cap, monitor, probate, caps.any} =

    // Pumps pull boundary-transfer-sized credits, not staging-block-sized ones:
    // every block crossing the queue costs a synchronized hand-off, so the
    // transfer size bounds the hand-off count, not the cache footprint.
    val block: Int = buffering.transfer(addressable0.substrate)

    // The sources are counted once, as the confluence is made.
    import denominative.size, proscenium.dysasymptotics.linearSize
    val count: Int = sources.size

    val queue: juc.ArrayBlockingQueue[AnyRef] =
      juc.ArrayBlockingQueue(buffering.depth.max(count))

    val remaining: Atomic[Int] = Atomic(count)
    val error: Atomic.Ref[Throwable | Null] = Atomic(null)

    def finish(): Unit = if remaining.since(_ - 1) == 0 then queue.put(End)

    val iterator = List.iterator(sources)

    while iterator.hasNext do
      val origin: Stream.Source[medium]^{cap} = iterator.next()

      async:
        // Opening is inside the `try`: an input which cannot be opened fails the merge as one
        // which cannot be read does.
        try
          val source: (Stream[medium] over Credit)^ = origin()
          val stable: Boolean = source.regionStable

          // A shared (stable) block costs no memory, so pull the whole window at
          // once and collapse the hand-off count; a copied block stays bounded.
          val pull: Int = if stable then Int.MaxValue else block

          // A while-loop rather than a self-recursive local def, which may not
          // capture the exclusive endpoint under the statement rule.
          var continue = true

          while continue do source.refill(Credit(pull)) match
            case count: Int =>
              // A stable source's window is shared by reference (as ZIO/FS2 pass
              // immutable chunks); a transient one is snapshotted into fresh
              // storage before the next refill reuses the buffer.
              val start = source.start

              val storage =
                if stable then source.unsafeStorage(using Unsafe)
                else
                  val fresh = addressable0.allocate(count)

                  addressable0.transfer
                    ( Universal.cast[addressable0.Storage](source.unsafeStorage(using Unsafe)),
                      source.start, fresh, 0, count )

                  fresh

              source.skip(count)

              // A full queue parks this pump here. There is no reader-side
              // close to release an abandoned merge: the pumps are children of
              // the enclosing scope, and cancelling it interrupts the put.
              queue.put
                ( Block(Universal.cast[AnyRef](storage), if stable then start else 0, count) )

            case _ =>
              continue = false
              finish()

        catch case exception: Exception =>
          error() = exception
          finish()

    new Stream[medium](using addressable0):
      type Transport = Credit

      // Untracked, cast-erased: reached only through this endpoint.
      // [abstract-storage] cast-erased abstract Storage field in anonymous Stream
      @caps.unsafe.untrackedCaptures
      private var storage: addressable0.Storage =
        Universal.cast[addressable0.Storage](addressable0.allocate(0))

      private var start0: Int = 0
      private var limit0: Int = 0
      private var end0: Int = 0
      private var ended: Boolean = false

      protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
      def start: Int = start0
      def limit: Int = limit0
      update def skip(count: Int): Unit = start0 += count

      update def refill(demand: Credit): Optional[Int] =
        if limit0 > start0 then limit0 - start0
        else if ended then Unset
        else
          val granted = summon[Credit is Regulation].grant(demand)

          if granted == 0 then 0
          else if limit0 < end0 then
            limit0 += (end0 - limit0).min(granted)
            limit0 - start0
          else
            (queue.take().nn: @unchecked) match
              case End =>
                ended = true
                val error0 = error()
                if error0 == null then Unset else throw error0

              case received: Block =>
                // A shared block may reference a sub-range of a source's buffer,
                // so it carries its own start.
                storage = Universal.cast[addressable0.Storage](received.storage)
                start0 = received.start
                end0 = received.start + received.size
                limit0 = start0 + received.size.min(granted)
                limit0 - start0

              case _ =>
                panic(m"unexpected value in confluence queue")
