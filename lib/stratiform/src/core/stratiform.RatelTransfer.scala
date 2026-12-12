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
package stratiform

import java.nio as jn

import scala.language.unsafeNulls

import anticipation.*
import contingency.*
import denominative.*
import denominative.dysasymptotics.linearSize
import fulminate.*
import gastronomy.*
import gossamer.*
import rudiments.*
import symbolism.*
import vacuous.*
import zephyrine.*
import murmuration.to

import RatelLayout.{Component, Entry, Kind, Payload, Slot}

// `seal` and `repack` of RaTEL §10.5 as they are for an image which is read in place and
// written in place: the document is never made a model on the heap, nor the new image an array
// of it. The rows of the old image are walked from the root, as materialisation walks them,
// twice: once to number the rows of the new image and to measure its regions, and once to
// write them where the measurements say they lie. Between the two, each index is sorted and
// loaded into its pages. What is kept meanwhile -- the number each old row has in the new
// image, the children each index names, and the pages of the indexes -- is kept in a scratch
// holding, which for an image in a file is a file; an entry too long for its page is kept in
// another, in the order the variable region is to have them.
//
// What is written is, byte for byte, what `RatelWriter` writes for the same document, and
// the order of everything is as it is described there.
private[stratiform] object RatelTransfer:
  import RatelWriter.Loading

  // What remains to be written of a record once its own row has been: a record which one of
  // its slots refers to, or the records of a child list, whose new rows are consecutive.
  private enum Pending:
    case One(table: Int, old: Long, fresh: Long, link: Int)
    case Run(table: Int, olds: Long, count: Long, fresh: Long, link: Int)

  // The pages of an index as they were built in the scratch holding, from `first`.
  private case class Built(first: Long, pages: Long, root: Long, height: Int, count: Long)

  // An entry of an index, with the child it names, for sorting an index which is small enough
  // to be sorted on the heap.
  private final class Keyed(val bytes: Data, val host: Long, val child: Long)

  private val bytewise: java.util.Comparator[Keyed] = new java.util.Comparator[Keyed]:
    def compare(left: Keyed | Null, right: Keyed | Null): Int =
      RatelBytes.order(left.nn.bytes, right.nn.bytes)

  // Writes the document of `source` into `target` as a new image, sealed or with `slack`
  // times the room it needs, and answers where, in `scratch`, the new number of each old row
  // of each table is kept: at four bytes a row, one more than the number, or zero for a row
  // the document does not reach. An index of no more than `nimble` entries is sorted on the
  // heap, which is quicker; one of more is sorted where it lies in the scratch holding.
  def apply
    ( source:  Ratel.Reader^,
      target:  Holding^,
      scratch: Holding^,
      spill:   Holding^,
      sealing: Boolean,
      slack:   Double,
      shift:   Int  = 12,
      nimble:  Long = 1L << 18 )
    ( using Tactic[Ratel.Error] )
  :   java.util.ArrayList[Long] =

    import Ratel.Error.Reason

    val none = RatelBytes.none
    val limit = 0x100000000L
    val layout = source.arrangement
    val codecs = source.bindings
    val pageSize: Int = 1 << shift
    val tableCount: Int = layout.tables.length
    val indexCount: Int = layout.indexes.length
    val indexes: List[RatelLayout.Index] = layout.indexes.to[List]

    def fail(reason: Reason): Nothing = Ratel.fail(reason)
    def roomy(count: Long): Long = if slack <= 1.0 then count else Math.ceil(count*slack).toLong
    def round4(size: Long): Long = (size + 3)/4*4
    def round8(size: Long): Long = (size + 7)/8*8

    def repeat(count: Long)(lambda: Long => Unit): Unit =
      @scala.annotation.tailrec
      def recur(position: Long): Unit = if position < count then
        lambda(position)
        recur(position + 1)

      recur(0L)

    def total(count: Long)(lambda: Long => Long): Long =
      @scala.annotation.tailrec
      def recur(position: Long, sum: Long): Long =
        if position >= count then sum else recur(position + 1, sum + lambda(position))

      recur(0L, 0L)

    // The scratch holding: the new number of each old row, a table at a time; then the
    // children each index names, as pairs of old rows, with room for as many as the index
    // says it has; then the pages of the indexes, as they are built.
    val mapBase: java.util.ArrayList[Long] = java.util.ArrayList()
    val pairBase: java.util.ArrayList[Long] = java.util.ArrayList()
    val pairRoom: java.util.ArrayList[Long] = java.util.ArrayList()
    val pairCount: java.util.ArrayList[Long] = java.util.ArrayList()

    val mapsEnd: Long = List.range(0, tableCount).fuse(0L):
      mapBase.add(state)
      state + 4L*source.count(next)

    val pairsEnd: Long = List.range(0, indexCount).fuse(round8(mapsEnd)):
      val room = source.tree(next).count
      pairBase.add(state)
      pairRoom.add(room)
      pairCount.add(0L)
      state + 8L*room

    if pairsEnd > scratch.size then scratch.expand(pairsEnd)
    scratch.zero(0L, pairsEnd)

    def fresh(table: Int, old: Long): Long =
      if old < 0 || old >= source.count(table) then fail(Reason.BadRecordIndex)
      val found = scratch.u32(mapBase.get(table).toLong + 4*old)
      if found == 0L then fail(Reason.BadRecordIndex) else found - 1

    // The indexes at each site, by table and slot.
    val sites: Map[Long, List[(RatelLayout.Index, Int)]] =
      Map.build[Long, List[(RatelLayout.Index, Int)]]: sites =>
        indexes.zip(List.range(0, indexCount)).each: (index, number) =>
          val site = index.table.toLong << 32 | index.slot.number
          sites(site) = sites.fetch(site, Nil) + List((index, number))

    // What the two walks keep count of: the rows each table has been given, and how much of
    // each region is taken. The second walk also writes, at the places the first one found.
    val cursors: java.util.ArrayList[Long] = java.util.ArrayList()
    val rowsAt: java.util.ArrayList[Long] = java.util.ArrayList()
    // In a cell, since the definitions which write it call one another, and a registry which
    // such definitions capture cannot be shown to have one writer.
    val interned: Registry.Shared[String, Long] = Registry.Shared()
    var writing: Boolean = false
    var stringsSize: Long = 0L
    var variableSize: Long = 0L
    var stringsAt: Long = 0L
    var variableAt: Long = 0L

    // The bytes of a value as a sealed image holds them: valid UTF-8, or the bytes which the
    // codec of its encoding gives for what it reads them as, of the width its scalar declares.
    def canon(scalar: Tels.Scalar, bytes: Data): Data =
      def plain: Data = if RatelBytes.utf8(bytes) then bytes else fail(Reason.BadUtf8)

      val canonical: Data = scalar.encoding.lay(plain): name =>
        val codec = codecs(name).or(fail(Reason.CodecUnresolved))

        codec.decode(bytes) match
          case Tel.Codec.Decoded.Failure(message) => fail(Reason.CodecDecodeFailed)

          case Tel.Codec.Decoded.Value(text) => codec.encode(text) match
            case Tel.Codec.Encoded.Bytes(data)      => data
            case Tel.Codec.Encoded.Invalid(message) => fail(Reason.Unencodable)

      RatelLayout.width(scalar).let: width =>
        if canonical.length != width then fail(Reason.WidthMismatch)

      canonical

    // What an interned value is known by: its encoding and its bytes.
    def name(scalar: Tels.Scalar, bytes: Data): String =
      val builder = TextBuilder(bytes.length + 16)
      builder.append(scalar.encoding.or(t""))
      builder.append('Ā')
      bytes.each: byte => builder.append((byte & 0xff).toChar)
      builder().s

    def append(item: Data): Long =
      val ref = variableSize
      if writing then target.write(variableAt + ref, item)
      variableSize += item.length
      if variableSize > limit then fail(Reason.Oversized)
      ref

    // A value item: in the string table, each distinct value once, if the scalar is interned,
    // and in the variable region otherwise.
    def value(scalar: Tels.Scalar, intern: Boolean, body: Data): Long =
      if !intern then append(RatelBytes.item(body.length, body)) else
        val known = name(scalar, body)

        interned(_.at(known)).or:
          val ref = stringsSize
          val item = RatelBytes.item(body.length, body)
          if writing then target.write(stringsAt + ref, item)
          stringsSize += item.length
          if stringsSize > limit then fail(Reason.Oversized)
          interned(_(known) = ref)
          ref

    // The room which a value's item takes in the variable region.
    def weight(intern: Boolean, body: Data): Long = if intern then 0L else 4L + round4(body.length)

    // A growable item which holds `count` elements of `unit` bytes each, or the empty ref if
    // it would hold none: its header is written, and its elements are for whoever asked for
    // it to write, from eight bytes after its ref.
    def grow(count: Long, unit: Int): Long =
      if count == 0L then none else
        val capacity = roomy(count)
        val ref = variableSize

        if writing then
          target.set32(variableAt + ref, capacity)
          target.set32(variableAt + ref + 4, count)

        variableSize += 8 + round4(capacity*unit)
        if variableSize > limit || capacity >= none then fail(Reason.Oversized)
        ref

    // A row of a table is given the next number, which the first walk records as the new
    // number of the old row: and a row which already has one is reached twice (↯/t.5.16).
    def allocate(table: Int, old: Long): Long =
      val number = cursors.get(table).toLong
      cursors.set(table, number + 1)
      if !writing then assign(table, old, number)
      number

    def assign(table: Int, old: Long, number: Long): Unit =
      if old < 0 || old >= source.count(table) then fail(Reason.BadRecordIndex)
      val place = mapBase.get(table).toLong + 4*old
      if scratch.u32(place) != 0L then fail(Reason.RowRevisited)
      if number + 1 >= none then fail(Reason.Oversized)
      scratch.set32(place, number + 1)

    // The first walk notes each child an index names, by the old rows of its host and itself.
    def pair(number: Int, host: Long, child: Long): Unit =
      val count = pairCount.get(number).toLong
      if count >= pairRoom.get(number).toLong then fail(Reason.IndexDisagrees)
      scratch.set32(pairBase.get(number).toLong + 8*count, host)
      scratch.set32(pairBase.get(number).toLong + 8*count + 4, child)
      pairCount.set(number, count + 1)

    def emit(table: Int, old: Long, number: Long, depth: Int, parent: Long, link: Int): Unit =
      if depth > 256 then fail(Reason.NestingLimitExceeded)
      val start = source.address(table, old)
      val plan = source.plan(table)
      val buffer = jn.ByteBuffer.allocate(plan.rowSize).order(jn.ByteOrder.LITTLE_ENDIAN)
      val pending: java.util.ArrayList[Pending] = java.util.ArrayList()

      // The row's header (§6.2): the row and the slot which refer to it, and that it is live.
      buffer.putInt(0, parent.toInt)
      buffer.putShort(4, link.toShort)
      buffer.putShort(6, RatelBytes.live.toShort)

      def mark(slot: Slot): Unit = if slot.presence >= 0 then
        val position = 8 + (slot.presence >> 3)
        buffer.put(position, (buffer.get(position) | 1 << (slot.presence & 7)).toByte)

      def child(inner: Int, row: Long, slot: Slot): Long =
        val fresh = allocate(inner, row)
        pending.add(Pending.One(inner, row, fresh, slot.link))
        fresh

      // What a select's payload is in the new image, for the variant its tag chooses.
      def choice(variants: List[RatelLayout.Variant], tag: Long, payload: Long, slot: Slot): Long =
        variants.seek(_.keywordIndex == tag).or(fail(Reason.BadTag)).payload match
          case Payload.Record(inner, _) =>
            child(inner, payload, slot)

          case Payload.Value(scalar, intern) =>
            value(scalar, intern, canon(scalar, source.bytes(intern, payload)))

          case Payload.Flag =>
            0L

      // The room which a select's payload will take in the variable region.
      def burden(variants: List[RatelLayout.Variant], tag: Long, payload: Long): Long =
        variants.seek(_.keywordIndex == tag).or(fail(Reason.BadTag)).payload match
          case Payload.Value(scalar, intern) =>
            weight(intern, canon(scalar, source.bytes(intern, payload)))

          case _ =>
            0L

      def fill(entries: List[Entry]): Unit = entries.each:
        case Entry.Flattened(_, _, _, inner) =>
          fill(inner)

        case Entry.Stored(slot) =>
          val at = start + slot.offset
          val site = table.toLong << 32 | slot.number

          val indexed: List[(RatelLayout.Index, Int)] =
            if writing then Nil else sites.at(site).or(Nil)

          slot.kind match
            case Kind.Always    => ()
            case Kind.Flag      => if source.present(start, slot) then mark(slot)
            case Kind.FlagCount => buffer.putInt(slot.offset, source.word(at).toInt)

            case Kind.Inline(scalar, width) => if source.present(start, slot) then
              val bytes = canon(scalar, source.copy(at, width))

              List.range(0, width).each: index =>
                buffer.put(slot.offset + index, bytes.u8(index).toByte)

              mark(slot)

            case Kind.Ref(scalar, intern) => if source.present(start, slot) then
              val bytes = canon(scalar, source.bytes(intern, source.word(at)))
              buffer.putInt(slot.offset, value(scalar, intern, bytes).toInt)
              mark(slot)

            case Kind.Packed(scalar, width) =>
              val array = source.list(source.word(at), width.toLong)
              val count = array.length
              indexed.each: (index, number) => repeat(count)(pair(number, old, _))
              val ref = grow(count, width)

              repeat(count): position =>
                val bytes = canon(scalar, source.copy(array.offset + position*width, width))
                if writing then target.write(variableAt + ref + 8 + position*width, bytes)

              buffer.putInt(slot.offset, ref.toInt)

            // The values of an array come before the array which refers to them, so where the
            // array will lie is found before anything is written.
            case Kind.Refs(scalar, intern) =>
              val array = source.list(source.word(at), 4L)
              val count = array.length

              def body(position: Long): Data =
                canon(scalar, source.bytes(intern, source.word(array.offset + 4*position)))

              indexed.each: (index, number) => repeat(count)(pair(number, old, _))

              val ahead =
                if !writing then 0L else total(count) { position => weight(intern, body(position)) }

              val place = variableAt + variableSize + ahead + 8

              repeat(count): position =>
                val ref = value(scalar, intern, body(position))
                if writing then target.set32(place + 4*position, ref)

              buffer.putInt(slot.offset, grow(count, 4).toInt)

            case Kind.Record(inner, _) => if source.present(start, slot) then
              buffer.putInt(slot.offset, child(inner, source.word(at), slot).toInt)
              mark(slot)

            // The rows of every child are reserved, and the list of them written, before any
            // child is filled.
            case Kind.Children(inner, _) =>
              val list = source.list(source.word(at), 4L)
              val count = list.length
              val first = cursors.get(inner).toLong
              cursors.set(inner, first + count)

              if !writing then repeat(count): position =>
                val row = source.word(list.offset + 4*position)
                assign(inner, row, first + position)
                indexed.each: (index, number) => pair(number, old, row)

              val ref = grow(count, 4)

              if writing then repeat(count): position =>
                target.set32(variableAt + ref + 8 + 4*position, first + position)

              buffer.putInt(slot.offset, ref.toInt)

              if count > 0L
              then pending.add(Pending.Run(inner, list.offset, count, first, slot.link))

            case Kind.Select(variants) => if source.present(start, slot) then
              val tag = source.word(at)
              buffer.putInt(slot.offset, tag.toInt)
              buffer.putInt(slot.offset + 4, choice(variants, tag, source.word(at + 4), slot).toInt)
              mark(slot)

            case Kind.SelectList(variants) =>
              val pairs = source.list(source.word(at), 8L)
              val count = pairs.length

              val ahead = if !writing then 0L else total(count): position =>
                val pair = pairs.offset + 8*position
                burden(variants, source.word(pair), source.word(pair + 4))

              val place = variableAt + variableSize + ahead + 8

              repeat(count): position =>
                val pair = pairs.offset + 8*position
                val tag = source.word(pair)
                val payload = choice(variants, tag, source.word(pair + 4), slot)

                if writing then
                  target.set32(place + 8*position, tag)
                  target.set32(place + 8*position + 4, payload)

              buffer.putInt(slot.offset, grow(count, 8).toInt)

      fill(plan.entries)

      if writing then
        val row: Data = Array.tabulate[Byte](plan.rowSize)(buffer.get(_))
        target.write(rowsAt.get(table).toLong + number*plan.rowSize, row)

      List.range(0, pending.size).each: position =>
        pending.get(position) match
          case Pending.One(inner, row, fresh, link) =>
            emit(inner, row, fresh, depth + 1, number, link)

          case Pending.Run(inner, olds, count, fresh, link) =>
            repeat(count): position =>
              val row = source.word(olds + 4*position)
              emit(inner, row, fresh + position, depth + 1, number, link)

    def walk(): Unit =
      cursors.clear()
      List.range(0, tableCount).each: table => cursors.add(0L)
      interned(_.clear())
      stringsSize = 0L
      variableSize = 0L
      emit(0, 0L, allocate(0, 0L), 0, none, RatelBytes.unlinked)

    // The first walk: every row is numbered, every item measured, every indexed child noted.
    walk()
    val stringsTotal: Long = stringsSize
    val itemsTotal: Long = variableSize
    val counts: List[Long] = List.range(0, tableCount).map(cursors.get(_).toLong)

    // A component of an index key, found by following its path from a child's row, as
    // `Ratel.Reader#component` finds it, but as the bytes a sealed image holds.
    def component(out: Scribe[Byte], component: Component, table: Int, row: Long): Unit =
      def follow(address: Long, hops: List[Slot]): Unit = hops.absolve match
        case Nil =>
          if !source.present(address, component.last) then RatelBytes.absent(out) else
            val bytes = canon(component.scalar, source.load(address, component.last))
            RatelBytes.component(out, bytes, component.width.present)

        case hop :: rest => hop.kind match
          case Kind.Record(inner, _) =>
            if !source.present(address, hop) then RatelBytes.absent(out)
            else follow(source.address(inner, source.word(address + hop.offset)), rest)

          case _ =>
            RatelBytes.absent(out)

      follow(source.address(table, row), component.hops)

    // §9.3: the entry of an index for a child of a host, both named by their old rows; for
    // an array, the child is the position of an element.
    def entry(index: RatelLayout.Index, host: Long, child: Long): Data =
      Array.collect[Byte](48): out =>
        RatelBytes.u32be(out, fresh(index.table, host))
        def slot: Long = source.address(index.table, host) + index.slot.offset

        index.slot.kind match
          case Kind.Children(inner, _) =>
            index.components.each(component(out, _, inner, child))
            RatelBytes.u32be(out, fresh(inner, child))

          case Kind.Packed(scalar, width) =>
            val array = source.list(source.word(slot), width.toLong)
            val bytes = canon(scalar, source.copy(array.offset + child*width, width))
            RatelBytes.component(out, bytes, true)
            RatelBytes.u32be(out, child)

          case Kind.Refs(scalar, intern) =>
            val array = source.list(source.word(slot), 4L)
            val bytes = canon(scalar, source.bytes(intern, source.word(array.offset + 4*child)))
            RatelBytes.component(out, bytes, false)
            RatelBytes.u32be(out, child)

          case _ =>
            ()

    // The pairs an index was noted to have are put into the order of their entries: on the
    // heap, if they are few, and otherwise where they lie, by a heap sort, which needs no
    // room but theirs.
    def sort(index: RatelLayout.Index, base: Long, count: Long): Unit =
      def host(position: Long): Long = scratch.u32(base + 8*position)
      def child(position: Long): Long = scratch.u32(base + 8*position + 4)

      if count <= nimble then
        val keyed: java.util.ArrayList[Keyed] = java.util.ArrayList()

        repeat(count): position =>
          val bytes = entry(index, host(position), child(position))
          keyed.add(new Keyed(bytes, host(position), child(position)))

        keyed.sort(bytewise)

        repeat(count): position =>
          scratch.set32(base + 8*position, keyed.get(position.toInt).host)
          scratch.set32(base + 8*position + 4, keyed.get(position.toInt).child)
      else
        def less(left: Long, right: Long): Boolean =
          val first = fresh(index.table, host(left))
          val second = fresh(index.table, host(right))

          if first != second then first < second else
            val one = entry(index, host(left), child(left))
            RatelBytes.order(one, entry(index, host(right), child(right))) < 0

        def swap(left: Long, right: Long): Unit =
          val held = scratch.u64(base + 8*left)
          scratch.set64(base + 8*left, scratch.u64(base + 8*right))
          scratch.set64(base + 8*right, held)

        @scala.annotation.tailrec
        def sift(root: Long, end: Long): Unit =
          val left = 2*root + 1

          if left < end then
            val pick = if left + 1 < end && less(left, left + 1) then left + 1 else left

            if less(root, pick) then
              swap(root, pick)
              sift(pick, end)

        @scala.annotation.tailrec
        def heapify(start: Long): Unit = if start >= 0 then
          sift(start, count)
          heapify(start - 1)

        @scala.annotation.tailrec
        def drain(end: Long): Unit = if end > 0 then
          swap(0L, end)
          sift(0L, end)
          drain(end - 1)

        heapify(count/2 - 1)
        drain(count - 1)

    // An entry or a separator too long for its page is kept, as the item it will be, in the
    // order the variable region is to have them, after every item of the walk.
    var spilled: Long = 0L

    def spilt(bytes: Data): Long =
      val item = RatelBytes.item(bytes.length, bytes)

      if spilled + item.length > spill.size
      then spill.expand((spilled + item.length).max(2L*spill.size).max(65536L))

      spill.write(spilled, item)
      val ref = variableSize
      spilled += item.length
      variableSize += item.length
      if variableSize > limit then fail(Reason.Oversized)
      ref

    var paged: Long = round8(pairsEnd)

    // §9.7: an index, loaded from its entries in their order: the leaves are filled first,
    // then each level of branches over the level below, with the first entry beneath each
    // child but the leftmost as its separator, until one page remains, which is the root.
    def build(index: RatelLayout.Index, number: Int): Built =
      val base = pairBase.get(number).toLong
      val count = pairCount.get(number).toLong
      val first = paged
      var pages: Long = 0L

      def flush(kind: Int, loading: Loading, more: Boolean): Unit =
        val link = if kind == 2 then loading.leftmost else if more then pages + 1 else none
        val page = RatelBytes.page(pageSize, kind, link, loading.cells.reverse)(spilt(_))

        if paged + pageSize > scratch.size
        then scratch.expand((paged + pageSize).max(2L*scratch.size))

        scratch.write(paged, page)
        paged += pageSize
        pages += 1

      // Fills pages from left to right, each with as many cells as fit, and answers the
      // number of each page with the first entry beneath it. The leaves are filled from the
      // entries of the index, in their order; a level of branches, from the pages of the
      // level below, `below`, and the first entry beneath each, `tops`.
      def pack
        ( kind:  Int,
          count: Long,
          below: java.util.ArrayList[Long],
          tops:  java.util.ArrayList[Data] )
      :   (java.util.ArrayList[Long], java.util.ArrayList[Data]) =

        val numbers: java.util.ArrayList[Long] = java.util.ArrayList()
        val firsts: java.util.ArrayList[Data] = java.util.ArrayList()
        val head = if kind == 2 then 4 else 0

        def child(position: Long): Long =
          if kind == 1 then none else below.get(position.toInt).toLong

        def bytes(position: Long): Data =
          if kind == 2 then tops.get(position.toInt)
          else entry(index, scratch.u32(base + 8*position), scratch.u32(base + 8*position + 4))

        def close(loading: Loading, more: Boolean): Unit =
          numbers.add(pages)
          firsts.add(loading.first)
          flush(kind, loading, more)

        @scala.annotation.tailrec
        def recur(position: Long, current: Optional[Loading], room: Int): Unit =
          if position >= count then current.let(close(_, false)) else
            val item = bytes(position)

            current.lay(recur(position, Loading(item, none, Nil), pageSize - 16)): loading =>
              if kind == 2 && loading.leftmost == none then
                recur(position + 1, loading.copy(leftmost = child(position)), room)
              else
                val size = RatelBytes.cell(pageSize, head, item) + 2

                if size <= room then
                  val cells = (child(position), item) :: loading.cells
                  recur(position + 1, loading.copy(cells = cells), room - size)
                else
                  close(loading, true)
                  recur(position, Unset, 0)

        recur(0L, Unset, 0)
        (numbers, firsts)

      @scala.annotation.tailrec
      def raise(numbers: java.util.ArrayList[Long], firsts: java.util.ArrayList[Data], height: Int)
      :   Built =

        if numbers.size == 1 then Built(first, pages, pages - 1, height, count) else
          val (above, tops) = pack(2, numbers.size.toLong, numbers, firsts)

          raise(above, tops, height + 1)

      if count == 0L then Built(first, 0L, none, 0, 0L) else
        sort(index, base, count)

        val (leaves, firsts) = pack(1, count, java.util.ArrayList(), java.util.ArrayList())

        raise(leaves, firsts, 1)

    val trees: List[Built] = indexes.zip(List.range(0, indexCount)).map(build(_, _))
    val variableTotal: Long = variableSize

    // The extents, each beginning at a multiple of eight, in the order of §10.5.
    val schemaSection: Data = RatelWriter.schemaSection(source.declared)
    val tables: List[RatelLayout.Table] = layout.tables.to[List]
    val schemaAt: Long = RatelBytes.header
    stringsAt = schemaAt + schemaSection.length
    val stringsRoom: Long = round8(roomy(stringsTotal))
    variableAt = stringsAt + stringsRoom
    val variableRoom: Long = round8(roomy(variableTotal))
    val tablesAt: Long = variableAt + variableRoom
    val rooms: java.util.ArrayList[Long] = java.util.ArrayList()

    val indexesAt: Long = tables.zip(counts).fuse(tablesAt + 32L*tableCount):
      val (table, count) = next
      val room = roomy(count)
      rowsAt.add(state)
      rooms.add(room)
      state + room*table.rowSize

    val pagesAt: java.util.ArrayList[Long] = java.util.ArrayList()
    val pageRooms: java.util.ArrayList[Long] = java.util.ArrayList()

    val digestsAt: Long = trees.fuse(indexesAt + 32L*indexCount):
      val room = roomy(next.pages)
      pagesAt.add(state)
      pageRooms.add(room)
      state + room*pageSize

    val committed: Long = digestsAt + (if sealing then RatelBytes.digests else 0)
    if committed > target.size then target.expand(committed)
    target.zero(0L, committed)

    // Bytes of one holding are copied into the target a part at a time.
    def copy(from: Offheap^, offset: Long, length: Long, to: Long): Unit =
      @scala.annotation.tailrec
      def recur(done: Long): Unit = if done < length then
        val size = (length - done).min(1L << 20).toInt
        target.write(to + done, from.read(offset + done, size))
        recur(done + size)

      recur(0L)

    // The second walk: every row and every item is written where the first found it to lie.
    writing = true
    walk()
    if stringsSize != stringsTotal || variableSize != itemsTotal then fail(Reason.Unencodable)
    target.write(schemaAt, schemaSection)
    copy(spill, 0L, spilled, variableAt + itemsTotal)

    tables.zip(counts).zip(List.range(0, tableCount)).each:
      case ((table, count), number) =>
        val entry = tablesAt + 32L*number
        target.set64(entry, rowsAt.get(number).toLong)
        target.set32(entry + 8, count)
        target.set32(entry + 12, rooms.get(number).toLong)
        target.set32(entry + 16, table.rowSize.toLong)
        target.set32(entry + 20, none)

    trees.zip(List.range(0, indexCount)).each: (tree, number) =>
      val entry = indexesAt + 32L*number
      target.set64(entry, pagesAt.get(number).toLong)
      target.set32(entry + 8, tree.pages)
      target.set32(entry + 12, pageRooms.get(number).toLong)
      target.set32(entry + 16, tree.root)
      target.set32(entry + 20, none)
      target.set32(entry + 24, tree.count)
      target.set8(entry + 29, shift)
      target.set8(entry + 30, tree.height)
      copy(scratch, tree.first, tree.pages*pageSize, pagesAt.get(number).toLong)

    // §12: the value hash is that of the document's BinTEL encoding, which is written from
    // the rows, a struct at a time, to the digest, and nowhere else.
    def hash(): Data = RatelBytes.digest: digest =>
      def varint(out: Scribe[Byte], value: Long): Unit =
        if value < 0x80L then out.append(value.toByte) else
          out.append(((value & 0x7fL) | 0x80L).toByte)
          varint(out, value >>> 7)

      def put(lambda: Scribe[Byte] => Unit): Unit = digest(Array.collect[Byte](16)(lambda))

      def valued(keywordIndex: Long, bytes: Data): Unit = put: out =>
        varint(out, keywordIndex)
        varint(out, bytes.length.toLong)
        out.append(bytes)

      def once(start: Long, slot: Slot): Long = if source.present(start, slot) then 1L else 0L

      def held(start: Long, slot: Slot, unit: Long): Long =
        source.list(source.word(start + slot.offset), unit).length

      def children(entries: List[Entry], start: Long): Long = entries.fuse(0L):
        next match
          case Entry.Flattened(_, _, _, _) => state + 1

          case Entry.Stored(slot) => slot.kind match
            case Kind.Always       => state + 1
            case Kind.FlagCount    => state + source.word(start + slot.offset)
            case Kind.Packed(_, width) => state + held(start, slot, width.toLong)
            case Kind.Refs(_, _)       => state + held(start, slot, 4L)
            case Kind.Children(_, _)   => state + held(start, slot, 4L)
            case Kind.SelectList(_)    => state + held(start, slot, 8L)
            case _                     => state + once(start, slot)

      def record(table: Int, row: Long): Unit =
        struct(source.plan(table).entries, source.address(table, row))

      def chosen(variants: List[RatelLayout.Variant], tag: Long, payload: Long): Unit =
        variants.seek(_.keywordIndex == tag).or(fail(Reason.BadTag)).payload match
          case Payload.Flag =>
            put(varint(_, tag))

          case Payload.Value(scalar, intern) =>
            valued(tag, canon(scalar, source.bytes(intern, payload)))

          case Payload.Record(inner, _) =>
            put(varint(_, tag))
            record(inner, payload)

      def struct(entries: List[Entry], start: Long): Unit =
        put(varint(_, children(entries, start)))

        entries.each:
          case Entry.Flattened(keywordIndex, _, _, inner) =>
            put(varint(_, keywordIndex.toLong))
            struct(inner, start)

          case Entry.Stored(slot) =>
            val at = start + slot.offset
            val keywordIndex = slot.keywordIndex.toLong

            slot.kind match
              case Kind.Always => put(varint(_, keywordIndex))
              case Kind.Flag   => if source.present(start, slot) then put(varint(_, keywordIndex))

              case Kind.FlagCount =>
                repeat(source.word(at)) { position => put(varint(_, keywordIndex)) }

              case Kind.Inline(scalar, width) => if source.present(start, slot) then
                valued(keywordIndex, canon(scalar, source.copy(at, width)))

              case Kind.Ref(scalar, intern) => if source.present(start, slot) then
                valued(keywordIndex, canon(scalar, source.bytes(intern, source.word(at))))

              case Kind.Packed(scalar, width) =>
                val array = source.list(source.word(at), width.toLong)

                repeat(array.length): position =>
                  val bytes = source.copy(array.offset + position*width, width)
                  valued(keywordIndex, canon(scalar, bytes))

              case Kind.Refs(scalar, intern) =>
                val array = source.list(source.word(at), 4L)

                repeat(array.length): position =>
                  val ref = source.word(array.offset + 4*position)
                  valued(keywordIndex, canon(scalar, source.bytes(intern, ref)))

              case Kind.Record(inner, _) => if source.present(start, slot) then
                put(varint(_, keywordIndex))
                record(inner, source.word(at))

              case Kind.Children(inner, _) =>
                val list = source.list(source.word(at), 4L)

                repeat(list.length): position =>
                  put(varint(_, keywordIndex))
                  record(inner, source.word(list.offset + 4*position))

              case Kind.Select(variants) => if source.present(start, slot) then
                chosen(variants, source.word(at), source.word(at + 4))

              case Kind.SelectList(variants) =>
                val pairs = source.list(source.word(at), 8L)

                repeat(pairs.length): position =>
                  val pair = pairs.offset + 8*position
                  chosen(variants, source.word(pair), source.word(pair + 4))

      record(0, 0L)

    val flags: Int =
      if !sealing then 0 else RatelBytes.sealing | RatelBytes.hashed | RatelBytes.digested

    val valueHash: Data = if sealing then hash() else Array.empty[Byte]

    val header: Data = Array.collect[Byte](RatelBytes.header): out =>
      out.append(RatelBytes.magic)
      out.append(1.toByte)
      out.append(0.toByte)
      out.append(flags.toByte)
      out.append(0.toByte)
      RatelBytes.u64(out, committed)

      def section(offset: Long, length: Long, capacity: Long): Unit =
        RatelBytes.u64(out, offset)
        RatelBytes.u64(out, length)
        RatelBytes.u64(out, capacity)

      section(schemaAt, schemaSection.length, schemaSection.length)
      section(stringsAt, stringsTotal, stringsRoom)
      section(variableAt, variableTotal, variableRoom)
      section(tablesAt, 32L*tableCount, 32L*tableCount)
      section(indexesAt, 32L*indexCount, 32L*indexCount)
      val digests: Long = if sealing then RatelBytes.digests else 0
      section(digestsAt, digests, digests)
      RatelBytes.u64(out, 0L)
      if sealing then out.append(valueHash) else RatelBytes.zeros(out, 32)

    target.write(0L, header)

    // §5.7: the body is digested as it lies, and then the header as it was written.
    if sealing then
      val body = RatelBytes.digest: digest =>
        @scala.annotation.tailrec
        def recur(done: Long): Unit = if RatelBytes.header + done < digestsAt then
          val size = (digestsAt - RatelBytes.header - done).min(1L << 20).toInt
          digest(target.read(RatelBytes.header + done, size))
          recur(done + size)

        recur(0L)

      target.write(digestsAt, body)
      target.write(digestsAt + 32, Blake3.hashOf(header, 32))

    target.flush()
    mapBase
