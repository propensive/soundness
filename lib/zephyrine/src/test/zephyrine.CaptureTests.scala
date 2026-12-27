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

import soundness.*

import strategies.throwUnsafely

// A serializer lends each block it fills as a `Region`, valid only for the call; the region is
// a capability, so capture checking stops a consumer keeping it.
object CaptureTests extends Suite("streams-capture", m"Lending confinement tests"):
  def run(): Unit =
    // A lent region was an untracked value, which a consumer could keep after the call (#2565).
    test(m"a lent region cannot be kept in a collection"):
      demilitarize:
        var kept: List[zephyrine.Region[Data]] = Nil
        Producer.lendUtf8(region => interval => kept = region :: kept)(_.put(t"Exit"))
      . map(_.message)
    . assert(_.exists(_.contains("cannot flow into capture set")))

    test(m"a closure over a lent region cannot be kept"):
      demilitarize:
        var kept: () => Data = () => Data()
        Producer.lendUtf8(region => interval => kept = () => region.materialize(interval)):
          _.put(t"Exit")
    . assert(!_.nil)

    test(m"what a consumer copies from a lent region may be kept"):
      demilitarize:
        var kept: List[Data] = Nil
        Producer.lendUtf8(region => interval => kept = region.materialize(interval) :: kept):
          _.put(t"Exit")
    . assert(_ == Nil)

    // A mark is a position in a buffer which only a hold keeps: outside one, a mark which was
    // carried out of its hold cannot be taken up again (#2565).
    test(m"a mark carried out of its hold cannot be grabbed"):
      demilitarize:
        val cursor = Cursor(Iterator(t"hello", t"world"))
        val mark = cursor.hold(cursor.mark)
        cursor.grab(mark, mark)
    . assert(!_.nil)

    test(m"a mark carried out of its hold cannot be returned to"):
      demilitarize:
        val cursor = Cursor(Iterator(t"hello", t"world"))
        val mark = cursor.hold(cursor.mark)
        cursor.cue(mark)
    . assert(!_.nil)

    test(m"marks are grabbed within the hold which took them"):
      demilitarize:
        val cursor = Cursor(Iterator(t"hello", t"world"))
        val word: Text = cursor.hold:
          val start = cursor.mark
          cursor.next()
          cursor.grab(start, cursor.mark)
    . assert(_ == Nil)

    // A slice between two marks reads the buffer as a grab does, and so needs the hold (#2679).
    test(m"a slice between marks is lent only within a hold"):
      demilitarize:
        val cursor = Cursor(Iterator(t"hello", t"world"))
        val mark = cursor.hold(cursor.mark)
        cursor.slice(mark, mark)((storage, offset, length) => length)
    . assert(!_.nil)

    test(m"a slice is lent within the hold which took its marks"):
      demilitarize:
        val cursor = Cursor(Iterator(t"hello", t"world"))
        val length: Int = cursor.hold:
          val start = cursor.mark
          cursor.next()
          cursor.slice(start, cursor.mark)((storage, offset, length) => length)
    . assert(_ == Nil)

    // A mark is branded with the hold which made it, so a later hold cannot read it (#2679).
    suite(m"Marks are branded with their hold"):
      test(m"a mark kept from one hold cannot be grabbed in a later one"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))
          val stale = cursor.hold(cursor.mark)
          cursor.hold(cursor.grab(stale, cursor.mark))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"a mark kept from one hold cannot be returned to in a later one"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))
          val stale = cursor.hold(cursor.mark)
          cursor.hold(cursor.cue(stale))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"a mark kept from one hold cannot be sliced from in a later one"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))
          val stale = cursor.hold(cursor.mark)
          cursor.hold(cursor.slice(stale, cursor.mark)((storage, offset, length) => length))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"a mark kept in a variable cannot be read in a later hold"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))
          var kept: Cursor.Mark = Cursor.Mark.Initial
          cursor.hold { kept = cursor.mark }
          cursor.hold(cursor.cue(kept))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"the first mark of a cursor is not a mark of any hold"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))
          cursor.hold(cursor.cue(Cursor.Mark.Initial))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"a mark of an outer hold is not a mark of a hold inside it"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))

          cursor.hold:
            val outer = cursor.mark
            cursor.hold(cursor.cue(outer))
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

      test(m"a method may take a hold and a mark of it"):
        demilitarize:
          def rewind[cap^](cursor: Cursor[Text, cap]^)(using held: cursor.Held)
            ( mark: Cursor.Mark in held.type )
          :   Unit =
            cursor.cue(mark)

          val cursor = Cursor(Iterator(t"hello", t"world"))

          cursor.hold:
            val start = cursor.mark
            cursor.next()
            rewind(cursor)(start)
      . assert(_ == Nil)

      test(m"a mark may be kept in a variable of its hold"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))

          val word: Text = cursor.hold:
            var start = cursor.mark
            cursor.next()
            start = cursor.mark
            cursor.next()
            cursor.grab(start, cursor.mark)
      . assert(_ == Nil)

      // The token is one value for every cursor, but each cursor has a type of its own for
      // it (`cursor.Held`), so a hold of one cursor is not a hold of another (#2887).
      test(m"a mark of one cursor is not accepted by another in the same hold"):
        demilitarize:
          val first = Cursor(Iterator(t"hello", t"world"))
          val second = Cursor(Iterator(t"other"))
          first.hold(second.cue(first.mark))
        . map(_.message)
      . assert(!_.nil)

      test(m"a cursor is not marked inside a hold of another cursor"):
        demilitarize:
          val first = Cursor(Iterator(t"hello", t"world"))
          val second = Cursor(Iterator(t"other"))
          first.hold(second.mark)
        . map(_.message)
      . assert(!_.nil)

      test(m"a mark of one cursor is not read by another which is also held"):
        demilitarize:
          val first = Cursor(Iterator(t"hello", t"world"))
          val second = Cursor(Iterator(t"other"))

          first.hold:
            val start = first.mark
            second.hold(second.grab(start, second.mark))
        . map(_.message)
      . assert(!_.nil)

      test(m"two cursors may each be held, and each read its own marks"):
        demilitarize:
          val first = Cursor(Iterator(t"hello", t"world"))
          val second = Cursor(Iterator(t"other"))

          first.hold:
            val start = first.mark
            first.next()

            second.hold:
              val other = second.mark
              second.next()
              (first.grab(start, first.mark), second.grab(other, second.mark))
      . assert(_ == Nil)

      // The token is not a capability, but the body of `hold` is checked where it is written:
      // a closure which reads a mark captures the cursor, and may not leave the hold as a
      // value which hides it.
      test(m"a closure which reads a mark may not leave its hold"):
        demilitarize:
          val cursor = Cursor(Iterator(t"hello", t"world"))

          val later: () => Text = cursor.hold:
            val start = cursor.mark
            () => cursor.grab(start, start)
        . map(_.message)
      . assert(_.exists(_.contains("Separation failure")))

    // A cursor over a source reads it at every refill, so its type carries what the source
    // captures (#2895): it was `Cursor[data, {}]^` whatever it read.
    suite(m"A cursor carries what its source captures"):
      test(m"a cursor over a capturing iterator cannot be typed as pure"):
        demilitarize:
          def attempt(tactic: Tactic[Truncation.Error], source: Iterator[Text]^{tactic})
          :   Cursor[Text, {}]^ =
            Cursor(source)
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"cannot flow into capture set {}")))

      test(m"a cursor over a capturing iterator names what it captures"):
        demilitarize:
          def attempt(tactic: Tactic[Truncation.Error], source: Iterator[Text]^{tactic})
          :   Cursor[Text, {tactic}]^ =
            Cursor(source)
        . map(_.message.tt)
      . assert(_ == Nil)

      test(m"a cursor over a capturing chain cannot be typed as pure"):
        demilitarize:
          def attempt(tactic: Tactic[Truncation.Error])(consume source: Chain[Text]^{tactic})
          :   Cursor[Text, {}]^ =
            Cursor(source)
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"cannot flow into capture set {}")))

      test(m"a cursor over a consumed stream cannot be typed as pure"):
        demilitarize:
          def attempt(consume source: (Stream[Text] over Credit)^): Cursor[Text, {}]^ =
            Cursor(source)
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"cannot flow into capture set {}")))

      test(m"a cursor over a consumed stream is read where it is made"):
        demilitarize:
          def attempt(consume source: (Stream[Text] over Credit)^): Unit =
            val cursor = Cursor(source)
            cursor.next()
        . map(_.message.tt)
      . assert(_ == Nil)
