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
package zephyrine

import scala.caps

import denominative.*
import fulminate.*
import prepositional.*
import vacuous.*

// The asynchronous boundary of a streaming pipeline: a factory yielding an `Intake` for
// the writing thread and a `Stream` for the reading thread, with exactly one thread ever
// touching each. Data crosses in blocks through a bounded queue, so a writer that
// outpaces its reader parks in `reserve` — cross-thread backpressure — and the free
// capacity is the credit the intake reports as its `demand`. This is the only
// synchronized component of a pipeline; every other stage is single-owner mutable state
// on one side of a conduit or the other.
//
// Threading matters more than anything else on this boundary, and the right
// choice depends on scale. A handful of pipelines on otherwise-idle cores run
// fastest on platform threads, whose spin budget catches most exchanges
// without a kernel transition. Under heavy load — more pipelines than cores —
// run BOTH endpoints on virtual threads: every park then suspends fiber-style
// on the carrier pool instead of oversubscribing the OS scheduler, and
// throughput keeps climbing with pipeline count rather than collapsing.
// Measured in the constrained-heap sweep (128 MB, 64 KiB blocks): platform
// pairs peak at ~145k op/s at two pipelines and fall to ~90k at sixty-four,
// where virtual pairs reach ~350k — ahead of every fiber runtime benchmarked,
// at a fraction of their allocation — because between parks the exchange is
// still a lock-free ring with no effect-system overhead. Mixed pairs sit in
// between: the platform side's kernel parks dominate.
//
// The two endpoints are separate exclusive capabilities: a single object owning both
// sides could not give two threads separated exclusive access. They share a
// `SharedCapability`-classified core — correctly exempt from separation checking, since
// the core's guarantees come from the queue's happens-before and its volatile flags, not from
// aliasing analysis. Capture sets are erased crossing the queue (it carries `AnyRef`);
// single ownership of a published block is discharged on the writer's side before the
// hand-off, and visibility is the queue's publication guarantee.
object Conduit:
  // A queued hand-off: `storage` is either a block the writer minted and
  // filled (start 0), or the immutable backing of a chunk passed through by
  // reference, regioned at [start, start + size). `recyclable` is true only for
  // writer-minted blocks, whose storage the reader may return to the freelist
  // for reuse; a passed-through backing is the caller's immutable data and must
  // never be recycled.
  private class Block(val storage: AnyRef, val start: Int, val size: Int, val recyclable: Boolean)

  // The synchronized substrate both endpoints capture: a spin-then-park SPSC
  // ring, the failure flag, and a non-blocking pool of spent blocks the reader
  // returns to the writer for reuse.
  private final class Core(val depth: Int) extends anticipation.Durable:
    val handoff: Handoff = Handoff(depth)
    val freelist: Freelist = Freelist(depth + 1)
    // A JMM-managed flag: its safety is the volatile publication guarantee, not
    // aliasing analysis, so its captures are untracked.
    // [synchronized] volatile error flag in shared core
    @caps.unsafe.untrackedCaptures @volatile var error: Throwable | Null = null

  def apply[medium]()
    (using addressable0: medium is Addressable)(using buffering: Buffering)
  :   ((Intake[medium] over Credit)^, (Stream[medium] over Credit)^) =

    val block: Int = buffering.capacity(addressable0.substrate)
    val ceiling: Int = buffering.transfer(addressable0.substrate).max(block)
    val core = new Core(buffering.depth)

    // Whether to recycle drained transfer blocks. When on, every minted block is
    // physically `ceiling`-sized, so the pool holds a single size and a reused
    // block always fits any reservation — no size matching, no wasted re-zeroing.
    val recycle: Boolean = buffering.recycle

    // The storage class this medium mints (e.g. `Array[Byte]`), keying the shared
    // `Blockpool` so a block reused across conduit instances is always type-correct.
    // The cast erases the allocation's fresh capture before `getClass`, which needs
    // no capability: only the runtime class is retained.
    val storageClass: Class[?] = runtimeClass(Universal.cast[AnyRef](addressable0.allocate(0))).nn

    // The write side; single writer. Without recycling, blocks are minted at the
    // size `reserve` is asked for, between `block` and `ceiling`: a bulk `put`
    // crosses the boundary in ceiling-sized hand-offs rather than being
    // re-chunked to the staging block size, since each hand-off costs a
    // synchronized queue transfer. With recycling, every block is physically
    // `ceiling`-sized (so any drained block fits any future reservation and the
    // pool stays single-size), while `capacity` still bounds the usable prefix,
    // leaving the publish cadence unchanged. The memory bound is the ring plus
    // the reader's adoption buffer (each up to the ring's slot count) plus the
    // staging block — roughly `2*depth + 1` blocks of at most `ceiling` either
    // way: the price of burst adoption, which frees the whole ring for the
    // writer in one step.
    val intake: (Intake[medium] over Credit)^ = new Intake[medium](using addressable0):
      type Transport = Credit

      // Untracked, with cast-erased assignments and an exclusive write view:
      // the block is reached only through this (single-writer) intake until
      // `publish` hands it to the ring.
      //
      // The first real block is minted lazily, by the first `reserve` that will
      // actually write into it (`minted` marks the pristine state), so a conduit
      // whose chunks all take the zero-copy pass-through path never allocates one at
      // all — the dominant per-instance cost for short-lived, by-reference
      // pipelines. `capacity` still reports `block` from construction, so advisory
      // `demand` is unchanged by the deferral.
      // [abstract-storage] abstract Storage block var
      @caps.unsafe.untrackedCaptures
      private var current: addressable0.Storage =
        Universal.cast[addressable0.Storage](addressable0.allocate(0))

      private var minted: Boolean = false
      private var capacity: Int = block
      private var mark0: Int = 0

      // A physically `size`-sized block: reused from this conduit's own freelist,
      // from the shared cross-conduit `Blockpool` (recycling mode mints only
      // `ceiling`-sized blocks, so any pooled block fits), or freshly allocated.
      private def mint(size: Int): addressable0.Storage =
        Universal.cast[addressable0.Storage]:
          ( if recycle then
              val reused = core.freelist.poll()

              if reused != null then reused else
                val pooled = Blockpool.poll(storageClass, ceiling)
                if pooled != null then pooled else addressable0.allocate(ceiling)
            else
              addressable0.allocate(size) )

      // Advisory free space: block-sized credit for each free ring slot, plus
      // the room left in the block being written. Zero exactly when `reserve`
      // would park on a full ring.
      def demand: Credit =
        Credit(core.handoff.free.toLong*block + (capacity - mark0))

      protected def buffer0: AnyRef = Universal.cast[AnyRef](current)
      def mark: Int = mark0

      update def reserve(min: Int): Int =
        val free = capacity - mark0

        if free >= min.max(1) then
          if !minted then
            current = mint(block)
            minted = true

          free
        else
          publish()
          capacity = min.min(ceiling).max(block)

          // With recycling, mint a physically `ceiling`-sized block and let
          // `capacity` bound the usable prefix. Without recycling, mint at exactly
          // the requested size, as before.
          current = mint(capacity)
          minted = true
          capacity

      update def commit(count: Int): Unit =
        mark0 += count
        if mark0 == capacity then publish()

      // Zero-copy pass-through: a chunk at least a block long, whose medium
      // exposes its immutable backing, crosses the boundary by reference — no
      // copy, one hand-off. Anything buffered is published first, preserving
      // order; small chunks take the default coalescing copy path.
      override update def put(source: medium, offset: Ordinal, size: Int): Unit =
        val backing: Optional[addressable0.Storage]^{caps.any.rd} =
          if size >= block then addressable0.backing(source) else Unset

        if backing.absent then  // SPIKE: a mutable operand has no equality
          // The default coalescing copy loop, inlined: `super` calls on update
          // methods are not permitted, and the loop reads the minted block
          // directly in any case.
          var done: Int = 0

          while done < size do
            val free = reserve(size - done)
            val count = free.min(size - done)

            addressable0.copyChunk
              ( source,
                offset.n0 + done,
                Universal.cast[addressable0.Storage^](current),
                mark0,
                count )

            commit(count)
            done += count
        else
          publish()

          core.handoff.offer
            ( Block(Universal.cast[AnyRef](backing), offset.n0, size, recyclable = false) )

      override update def flush(): Unit = publish()

      update def finish(): Unit =
        flush()
        core.handoff.finish()

      override update def fail(error: Throwable): Unit =
        core.error = error
        core.handoff.finish()

      // Hand the written block over (the ring discards it after close). The
      // storage moves to the ring, so the capacity drops to zero and the next
      // `reserve` mints a fresh block, sized to its request.
      private update def publish(): Unit =
        if mark0 > 0 then
          core.handoff.offer(Block(Universal.cast[AnyRef](current), 0, mark0, recyclable = true))
          mark0 = 0
          capacity = 0

    // The read side; single reader. `refill` parks (in `queue.take`) until the
    // writer publishes a block or finishes.
    val stream: (Stream[medium] over Credit)^ = new Stream[medium](using addressable0):
      type Transport = Credit

      // Untracked as `current` above: blocks adopted from the ring are owned by
      // this (single-reader) stream.
      // [abstract-storage] abstract Storage var in stream endpoint
      @caps.unsafe.untrackedCaptures
      private var storage: addressable0.Storage =
        Universal.cast[addressable0.Storage](addressable0.allocate(0))

      private var start0: Int = 0
      private var limit0: Int = 0
      private var end0: Int = 0
      private var ended: Boolean = false
      // Whether the block currently in `storage` was writer-minted (so its
      // storage may be returned to the pool once drained) or a passed-through
      // backing (the caller's immutable data, never to be recycled).
      private var recyclable0: Boolean = false

      // Blocks adopted from the ring in a burst (`drain`), served without
      // further synchronization: one `head` publication and one producer
      // unpark per burst, not per block. Consumer-owned, like `storage`.
      // [anon-fresh-field] fresh adoption array in anonymous Stream
      @caps.unsafe.untrackedCaptures
      private val adopted: scala.Array[AnyRef | Null] =
        new scala.Array[AnyRef | Null](core.handoff.width)

      private var adoptedIndex: Int = 0
      private var adoptedCount: Int = 0

      // The next buffered block, draining a fresh burst from the ring if none
      // remains: `null` only once the producer has finished and the ring is
      // empty.
      private update def adopt(): AnyRef | Null =
        if adoptedIndex >= adoptedCount then
          adoptedCount = core.handoff.drain(adopted)
          adoptedIndex = 0

        if adoptedCount == 0 then null else
          val item = adopted(adoptedIndex)
          Universal.cast[scala.Array[AnyRef | Null]^](adopted)(adoptedIndex) = null
          adoptedIndex += 1
          item

      protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
      def start: Int = start0
      def limit: Int = limit0

      update def skip(count: Int): Unit = start0 += count

      update def refill(demand: Credit): Optional[Int] =
        // Fail-fast: a producer failure pre-empts everything buffered, exactly
        // as the queue-clearing hand-off did.
        val error0 = if ended then null else core.error

        if error0 != null then
          ended = true
          throw error0
        else if limit0 > start0 then
          limit0 - start0
        else if ended then
          Unset
        else
          val granted = summon[Credit is Regulation].grant(demand)

          if granted == 0 then 0
          else if limit0 < end0 then
            limit0 += (end0 - limit0).min(granted)
            limit0 - start0
          else
            adopt() match
              case null =>
                ended = true

                // The writer has finished, so no further mint will consult the
                // freelist: this (reader) thread is now its only user, and the blocks
                // it still caches — along with the last drained block held here —
                // would otherwise die with the conduit. Demote them to the shared
                // `Blockpool` so the next conduit instance mints from them instead
                // of allocating afresh.
                if recycle then
                  if recyclable0 && addressable0.storageSize(storage) == ceiling then
                    Blockpool.offer(storageClass, ceiling, Universal.cast[AnyRef](storage))
                    storage = Universal.cast[addressable0.Storage](addressable0.allocate(0))
                    recyclable0 = false
                    start0 = 0
                    limit0 = 0
                    end0 = 0

                  var cached = core.freelist.poll()

                  while cached != null do
                    Blockpool.offer(storageClass, ceiling, cached)
                    cached = core.freelist.poll()

                Unset

              case received: Block =>
                // Single-ownership transfer: a minted block is never touched by
                // the writer again (proven on its side by the fresh re-mint in
                // `publish`), and a passed-through chunk backing is immutable.
                //
                // The outgoing block is fully drained (this branch runs only
                // once `limit0` reached `end0`) and its region is relinquished
                // the moment this `refill` returns a new one, so a ceiling-sized
                // minted block is safe to return to the writer for reuse. The
                // freelist's publication order carries the ownership across; a
                // block the freelist declines (it is bounded) demotes to the
                // shared cross-conduit `Blockpool` rather than dropping to the
                // collector.
                if recycle && recyclable0 && addressable0.storageSize(storage) == ceiling
                then
                  if !core.freelist.offer(Universal.cast[AnyRef](storage))
                  then Blockpool.offer(storageClass, ceiling, Universal.cast[AnyRef](storage))

                storage = Universal.cast[addressable0.Storage](received.storage)
                recyclable0 = received.recyclable
                start0 = received.start
                end0 = received.start + received.size
                limit0 = start0 + received.size.min(granted)
                limit0 - start0

              case _ =>
                panic(m"unexpected value in conduit hand-off")

      override update def close(): Unit = core.handoff.close()

    (intake, stream)
