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
package dissonance

import soundness.*


import proximities.levenshteinProximity
import caseSensitivity.caseSensitive
import strategies.throwUnsafely
import errorDiagnostics.emptyDiagnostics

import Redraft.Directive as D

object Tests extends Suite("diff", m"Dissonance tests"):
  def run(): Unit =
    suite(m"Inspection"):
      test(m"A diff of characters can be inspected"):
        diff(Sequence('a', 'b'), Sequence('a', 'c')).inspect
      . assert(_ == t"Diff(edits:“List(Par(0,0,a), Del(1,b), Ins(1,c))”)")

      test(m"A diff of lines can be inspected"):
        diff(Sequence(t"a", t"b"), Sequence(t"a", t"c")).rdiff(_ == _).inspect
      . assert(_ == t"RDiff(changes:“List(Par(0,0,a), Sub(1,1,b,c))”)")

    suite(m"Diff tests"):
      test(m"Empty lists"):
        diff(Sequence[Char](), Sequence[Char]())
      . assert(_ == Diff[Char]())

      test(m"One element, equal"):
        diff(Sequence('a'), Sequence('a'))
      . assert(_ == Diff(Diff.Par(0, 0, 'a')))

      test(m"Straight swap"):
        diff(Sequence('a'), Sequence('A'))
      . assert(_ == Diff(Diff.Del(0, 'a'), Diff.Ins(0, 'A')))

      test(m"Two elements, equal"):
        diff(Sequence('a', 'b'), Sequence('a', 'b'))
      . assert(_ == Diff(Diff.Par(0, 0, 'a'), Diff.Par(1, 1, 'b')))

      test(m"Insertion to empty list"):
        diff(Sequence[Char](), Sequence('a'))
      . assert(_ == Diff(Diff.Ins(0, 'a')))

      test(m"Deletion to become empty list"):
        diff(t"a".chars.to[Sequence], t"".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'a')))

      test(m"Prefix to short list"):
        diff(t"BC".chars.to[Sequence], t"ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Ins(0, 'A'), Diff.Par(0, 1, 'B'), Diff.Par(1, 2, 'C')))

      test(m"Suffix to short list"):
        diff(t"AB".chars.to[Sequence], t"ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Par(1, 1, 'B'), Diff.Ins(2, 'C')))

      test(m"Insertion in middle of short list"):
        diff(t"AC".chars.to[Sequence], t"ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Ins(1, 'B'), Diff.Par(1, 2, 'C')))

      test(m"Deletion from middle of short list"):
        diff(t"ABC".chars.to[Sequence], t"AC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Del(1, 'B'), Diff.Par(2, 1, 'C')))

      test(m"Deletion from start of short list"):
        List.from(diff(t"ABC".chars.to[Sequence], t"BC".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'A'), Diff.Par(1, 0, 'B'), Diff.Par(2, 1, 'C')))

      test(m"Deletion from end of short list"):
        diff(t"ABC".chars.to[Sequence], t"AB".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Par(1, 1, 'B'), Diff.Del(2, 'C')))

      test(m"Multiple inner keeps"):
        diff(t"BCD".chars.to[Sequence], t"ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Ins(0, 'A'), Diff.Par(0, 1, 'B'), Diff.Par(1, 2, 'C'), Diff.Del(2, 'D')))

      test(m"Example from blog"):
        List.from(diff(t"ABCABBA".chars.to[Sequence], t"CBABAC".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'A'), Diff.Del(1, 'B'), Diff.Par(2, 0, 'C'), Diff.Ins(1, 'B'), Diff.Par(3, 2, 'A'),
          Diff.Par(4, 3, 'B'), Diff.Del(5, 'B'), Diff.Par(6, 4, 'A'), Diff.Ins(5, 'C')))

      test(m"Reversed example from blog"):
        List.from(diff(t"CBABAC".chars.to[Sequence], t"ABCABBA".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'C'), Diff.Ins(0, 'A'), Diff.Par(1, 1, 'B'), Diff.Ins(2, 'C'), Diff.Par(2, 3, 'A'),
          Diff.Par(3, 4, 'B'), Diff.Ins(5, 'B'), Diff.Par(4, 6, 'A'), Diff.Del(5, 'C')))

      test(m"Item swap"):
        diff(t"AB".chars.to[Sequence], t"BA".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Par(1, 0, 'B'), Diff.Ins(1, 'A')))

      test(m"Item change"):
        diff(t"A".chars.to[Sequence], t"C".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Ins(0, 'C')))

      test(m"Item change between values"):
        diff(t"NAN".chars.to[Sequence], t"NCN".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'N'), Diff.Del(1, 'A'), Diff.Ins(1, 'C'), Diff.Par(2, 2, 'N')))

      test(m"Item swap between values"):
        diff(t"NABN".chars.to[Sequence], t"NBAN".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'N'), Diff.Del(1, 'A'), Diff.Par(2, 1, 'B'), Diff.Ins(2, 'A'), Diff.Par(3, 3, 'N')))

      test(m"Item swap interspersed with values"):
        diff(t"AZB".chars.to[Sequence], t"BZA".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Del(1, 'Z'), Diff.Par(2, 0, 'B'), Diff.Ins(1, 'Z'), Diff.Ins(2, 'A')))

      test(m"real-world example 1"):
        List.from(diff(Sequence('a', 'b', 'c'), Sequence('A', 'b', 'C')).edits)
      . assert(_ == List.from(Diff(Diff.Del(0, 'a'), Diff.Ins(0, 'A'), Diff.Par(1, 1, 'b'), Diff.Del(2, 'c'), Diff.Ins(2, 'C')).edits))

      test(m"real-world example 2"):
        diff(Sequence(t"A", t"B"), Sequence(t"B", t"C", t"D"))
      . assert(_ == Diff(Diff.Del(0, t"A"), Diff.Par(1, 0, t"B"), Diff.Ins(1, t"C"), Diff.Ins(2, t"D")))

    val start = proscenium.Sequence(t"Lear", t"Fool", t"Kent")
    val end = proscenium.Sequence(t"Lear", t"Edgar", t"Edmund", t"Kent")

    suite(m"Diff parsing tests"):
      val diffStream = proscenium.Chain(t"2c2,3", t"< Fool", t"---", t"> Edgar", t"> Edmund")
      val reverseStream = proscenium.Chain(t"2,3c2", t"< Edgar", t"< Edmund", t"---", t"> Fool")

      test(m"Parse a simple diff file"):
        diffStream.read[Diff[Text]]
      . assert(_ == Diff(Diff.Par(0, 0), Diff.Del(1, t"Fool"), Diff.Ins(1, t"Edgar"), Diff.Ins(2, t"Edmund")))

      test(m"Apply parsed diff to source to get result"):
        diffStream.read[Diff[Text]].patch(Sequence(t"Lear", t"Fool", t"Kent"))
      . assert(_.to[List] == end.to[List])

      test(m"Parse reverse diff file"):
        reverseStream.read[Diff[Text]]
      . assert(_ == Diff(Diff.Par(0, 0), Diff.Del(1, t"Edgar"), Diff.Del(2, t"Edmund"), Diff.Ins(1, t"Fool")))

      test(m"Apply parsed reverse diff to get source"):
        reverseStream.read[Diff[Text]].patch(Sequence(t"Lear", t"Edgar", t"Edmund", t"Kent"))
      . assert(_.to[List] == start.to[List])

    // A patched sequence is a lazy `Chain`, shown by converting it or by inspecting it once it
    // has been evaluated (#2445).
    suite(m"Showing a patched sequence"):
      val changes = diff(Sequence(t"Lear", t"Fool"), Sequence(t"Lear", t"Kent"))

      test(m"A patched sequence converts to a list"):
        changes.patch(Sequence(t"Lear", t"Fool")).to[List]
      . assert(_ == List(t"Lear", t"Kent"))

      // The first element is one the patch already had in hand; nothing after it is evaluated.
      test(m"A patched sequence is not evaluated by inspecting it"):
        changes.patch(Sequence(t"Lear", t"Fool")).inspect
      . assert(_ == t"t\"Lear\" ⋰ ∿∿∿")

      test(m"An evaluated patched sequence inspects as its elements"):
        val patched = changes.patch(Sequence(t"Lear", t"Fool"))
        patched.each { element => () }
        patched.inspect
      . assert(_ == t"""t"Lear" ⋰ t"Kent" ⋰ ⯁ """)

    suite(m"Flipping a diff"):
      val before = Sequence(t"Lear", t"Fool", t"Kent")
      val after = Sequence(t"Lear", t"Edgar", t"Edmund", t"Kent")

      test(m"A flipped diff patches the result back to the original"):
        diff(before, after).flip.patch(after).to[Sequence]
      . assert(_ == before)

      test(m"Flipping a diff twice gives the original diff"):
        diff(before, after).flip.flip.patch(before).to[Sequence]
      . assert(_ == after)

      test(m"A flipped parsed diff has optional values"):
        val parsed = proscenium.Chain(t"2c2,3", t"< Fool", t"---", t"> Edgar", t"> Edmund").read[Diff[Text]]
        val flipped: Diff[Optional[Text]] = parsed.flip
        flipped.size
      . assert(_ == 3)

    suite(m"Diff serialization tests"):
      val changes = diff(start, end)
      val reverseChanges = diff(end, start)

      test(m"Serialize a trivial diff"):
        diff(Sequence(), Sequence(t"a")).serialize.to[List]
      . assert(_ == List(t"0a1", t"> a"))

      test(m"Serialize a trivial deletion diff"):
        diff(Sequence(t"a", t"b", t"c", t"d"), Sequence(t"a", t"d")).serialize.to[List]
      . assert(_ == List(t"2,3d1", t"< b", t"< c"))

      test(m"Serialize another trivial diff"):
        diff(Sequence(t"a"), Sequence()).serialize.to[List]
      . assert(_ == List(t"1d0", t"< a"))

      test(m"Serialize a simple diff"):
        changes.serialize.to[List]
      . assert(_ == List(t"2c2,3", t"< Fool", t"---", t"> Edgar", t"> Edmund"))

      test(m"Serialize the reverse diff"):
        reverseChanges.serialize.to[List]
      . assert(_ == List(t"2,3c2", t"< Edgar", t"< Edmund", t"---", t"> Fool"))

      test(m"Serialize an insertion followed directly by a deletion"):
        Diff(Diff.Del(0, t"a"), Diff.Par(1, 0, t"b"), Diff.Ins(1, t"c"), Diff.Del(2, t"d"))
        . serialize.to[List]
      . assert(_ == List(t"1d0", t"< a", t"2a2", t"> c", t"3d2", t"< d"))

      test(m"Experimental diff"):
        diff(Sequence(t"one"), Sequence(t"two")).serialize.to[List]
      . assert(_ == List(t"1c1", t"< one", t"---", t"> two"))

      test(m"Experimental diff 2"):
        diff(Sequence(t"zero", t"one"), Sequence(t"two")).serialize.to[List]
      . assert(_ == List(t"1,2c1", t"< zero", t"< one", t"---", t"> two"))

      test(m"Experimental diff 3"):
        diff(Sequence(t"zero", t"one"), Sequence(t"zero", t"two")).serialize.to[List]
      . assert(_ == List(t"2c2", t"< one", t"---", t"> two"))

    val italian = Sequence(t"zero", t"uno", t"due", t"tre", t"quattro", t"cinque", t"sei", t"sette")
    val spanish = Sequence(t"cero", t"uno", t"dos", t"tres", t"cuatro", t"cinco", t"seis", t"siete")

    suite(m"Rdiff tests"):
      val italianToSpanish = test(m"Do a normal diff on Italian/Spanish numbers"):
        diff(italian, spanish)
      .check(_ == Diff(Diff.Del(0, t"zero"), Diff.Ins(0, t"cero"), Diff.Par(1,1, t"uno"), Diff.Del(2, t"due"),
          Diff.Del(3, t"tre"), Diff.Del(4, t"quattro"), Diff.Del(5, t"cinque"), Diff.Del(6, t"sei"), Diff.Del(7, t"sette"),
          Diff.Ins(2, t"dos"), Diff.Ins(3, t"tres"), Diff.Ins(4, t"cuatro"), Diff.Ins(5, t"cinco"), Diff.Ins(6, t"seis"),
          Diff.Ins(7, t"siete")))

      test(m"Align on Levenshtein distance < 4"):
        italianToSpanish.rdiff(_.proximity(_) < 4)
      . assert(_ == RDiff(Diff.Sub(0, 0, t"zero", t"cero"), Diff.Par(1, 1, t"uno"), Diff.Sub(2, 2, t"due", t"dos"),
          Diff.Sub(3, 3, t"tre", t"tres"), Diff.Sub(4, 4, t"quattro", t"cuatro"),
          Diff.Sub(5, 5, t"cinque", t"cinco"), Diff.Sub(6, 6, t"sei", t"seis"),
          Diff.Sub(7, 7, t"sette", t"siete")))

      test(m"Align on Levenshtein distance < 3"):
        italianToSpanish.rdiff(_.proximity(_) < 3)
      . assert(_ == RDiff(Diff.Sub(0, 0, t"zero", t"cero"), Diff.Par(1, 1, t"uno"), Diff.Sub(2, 2, t"due", t"dos"),
          Diff.Sub(3, 3, t"tre", t"tres"), Diff.Sub(4, 4, t"quattro", t"cuatro"), Diff.Del(5, t"cinque"),
          Diff.Ins(5, t"cinco"), Diff.Sub(6, 6, t"sei", t"seis"), Diff.Sub(7, 7, t"sette", t"siete")))

      test(m"Align on Levenshtein distance < 2"):
        italianToSpanish.rdiff(_.proximity(_) < 2)
      . assert(_ == RDiff(Diff.Sub(0, 0, t"zero", t"cero"), Diff.Par(1, 1, t"uno"), Diff.Del(2, t"due"),
          Diff.Ins(2, t"dos"), Diff.Sub(3, 3, t"tre", t"tres"), Diff.Del(4, t"quattro"), Diff.Del(5, t"cinque"),
          Diff.Ins(4, t"cuatro"), Diff.Ins(5, t"cinco"), Diff.Sub(6, 6, t"sei", t"seis"),
          Diff.Del(7, t"sette"), Diff.Ins(7, t"siete")))

    suite(m"Evolution tests"):
      test(m"Sample words"):
        val evolution =
          evolve(List.from((scala.collection.immutable.List(t"slain", t"stain", t"strange", t"star", t"rain", t"train").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat, Quin, Sen).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("slain", "stain", "strange", "star", "rain", "train"))

      test(m"dog/cat"):
        val evolution = evolve(List.from((scala.collection.immutable.List(t"dog", t"cat", t"dog").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("dog", "cat", "dog"))

      test(m"dog/cat 2"):
        val evolution = evolve(List.from((scala.collection.immutable.List(t"dog", t"cat", t"dog", t"dog2").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("dog", "cat", "dog", "dog2"))

      test(m"dog/cat 3"):
        val evolution = evolve(List.from((scala.collection.immutable.List(t"dog", t"cat", t"dog", t"do").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("dog", "cat", "dog", "do"))

      test(m"Dogs and cats"):
        val evolution = evolve(List.from((scala.collection.immutable.List(t"dog", t"dog and cat", t"cat", t"cat and dog").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("dog", "dog and cat", "cat", "cat and dog"))

      test(m"Romeo and Juliet"):
        val evolution = evolve(List.from((scala.collection.immutable.List(t"Romeo and Juliet", t"Romeo with Juliet", t"Romeo und Juliet").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter).map(evolution(_).map(Universal.toString(_).tt).join.s)
      . assert(_ == List("Romeo and Juliet", "Romeo with Juliet", "Romeo und Juliet"))

    val source = Sequence(t"line1", t"line2", t"line3")
    val dup = Sequence(t"a", t"b", t"a")
    val list = Sequence(t"- alpha", t"- beta", t"- gamma")

    suite(m"Redraft parsing tests"):
      val roundtrip =
        Chain(t"line1", t"- line2", t"+ new", t"\\- escaped", t"< forced", t"> add")

      test(m"Parse a simple redraft"):
        Redraft.parse(Chain(t"line1", t"- line2", t"+ new line 2a", t"line3"))
      . assert(_ == Redraft(D.Keep(t"line1"), D.Mark(t"line2", false), D.Mark(t"new line 2a", true),
          D.Keep(t"line3")))

      test(m"Parse forced and escaped directives"):
        Redraft.parse(Chain(t"< forced", t"> add", t"\\- escaped"))
      . assert(_ == Redraft(D.Cut(t"forced"), D.Add(t"add"), D.Keep(t"- escaped")))

      test(m"Serialize round-trips through parse"):
        Redraft.parse(roundtrip).serialize.to[List]
      . assert(_ == roundtrip.to[List])

    suite(m"Redraft application tests"):
      test(m"Apply a simple redraft"):
        Redraft.parse(Chain(t"- line2", t"+ new line 2a")).patch(source).to[Sequence]
      . assert(_ == Sequence(t"line1", t"new line 2a", t"line3"))

      test(m"Omitted unchanged lines are skipped"):
        Redraft.parse(Chain(t"- line2")).patch(source).to[Sequence]
      . assert(_ == Sequence(t"line1", t"line3"))

      test(m"Insert before the first line"):
        Redraft.parse(Chain(t"+ line0")).patch(source).to[Sequence]
      . assert(_ == Sequence(t"line0", t"line1", t"line2", t"line3"))

      test(m"Forced insert with the alternate marker"):
        Redraft.parse(Chain(t"> line0")).patch(source).to[Sequence]
      . assert(_ == Sequence(t"line0", t"line1", t"line2", t"line3"))

      test(m"Deletion anchored by context"):
        Redraft.parse(Chain(t"b", t"- a")).patch(dup).to[Sequence]
      . assert(_ == Sequence(t"a", t"b"))

      test(m"A verbatim marker line is kept as context"):
        Redraft.parse(Chain(t"- alpha", t"< - beta", t"- gamma")).patch(list).to[Sequence]
      . assert(_ == Sequence(t"- alpha", t"- gamma"))

      test(m"Escaped context matches a literal marker line"):
        Redraft.parse(Chain(t"\\- alpha")).patch(list).to[Sequence]
      . assert(_ == Sequence(t"- alpha", t"- beta", t"- gamma"))

      test(m"Delete a literal marker line with a doubled marker"):
        Redraft.parse(Chain(t"- alpha", t"- - beta", t"- gamma")).patch(list).to[Sequence]
      . assert(_ == Sequence(t"- alpha", t"- gamma"))

    suite(m"Redraft ambiguity tests"):
      test(m"An under-anchored deletion is rejected"):
        capture[Redraft.Error](Redraft.parse(Chain(t"- a")).patch(dup))
      . assert(_.reason == Redraft.Error.Reason.Unanchored)

      test(m"verify reports the under-anchored line"):
        Redraft.parse(Chain(t"- a")).verify(dup)
      . assert(_ == List(Redraft.Anomaly(0, t"a", Redraft.Error.Reason.Unanchored)))

      test(m"A non-matching context line is rejected"):
        capture[Redraft.Error](Redraft.parse(Chain(t"absent", t"- line2")).patch(source))
      . assert(_.reason == Redraft.Error.Reason.NoMatch)

    suite(m"Redraft rendering tests"):
      val target = Sequence(t"line1", t"new", t"line3")

      test(m"Render a minimal redraft, dropping all context"):
        diff(source, Sequence(t"line1", t"new line 2a", t"line3")).redraft().serialize.to[List]
      . assert(_ == List(t"- line2", t"+ new line 2a"))

      test(m"Render minimal context to anchor an ambiguous deletion"):
        diff(dup, Sequence(t"a", t"b")).redraft().serialize.to[List]
      . assert(_ == List(t"b", t"- a"))

      test(m"A rendered redraft reproduces the target when applied"):
        diff(source, target).redraft().patch(source).to[Sequence]
      . assert(_ == target)

    // suite(m"Casual diff tests"):
    //   test(m"Parse a simple casual diff"):
    //     import unsafeExceptions.canThrowAny
    //     CasualDiff.parse(t"- remove\n+ insert".cut(t"\n").to[Chain])
    //   .assert(_ == CasualDiff(List(Replace(Nil, List(t"remove"), List(t"insert")))))

    //   test(m"Parse a slightly longer casual diff"):
    //     import unsafeExceptions.canThrowAny
    //     CasualDiff.parse(t"- remove\n+ insert\n- removal".cut(t"\n").to[Chain])
    //   .assert(_ == CasualDiff(List(Replace(Nil, List(t"remove"), List(t"insert")), Replace(Nil, List(t"removal"), Nil))))

    //   test(m"Parse a longer casual diff"):
    //     import unsafeExceptions.canThrowAny
    //     CasualDiff.parse(t"- remove 1\n- remove 2\n+ insert 1\n+ insert 2\n- removal".cut(t"\n").to[Chain])
    //   .assert(_ == CasualDiff(List(Replace(Nil, List(t"remove 1", t"remove 2"), List(t"insert 1", t"insert 2")), Replace(Nil, List(t"removal"), Nil))))

    //   test(m"Fail to parse a problematic casual diff"):
    //     import unsafeExceptions.canThrowAny
    //     capture[CasualDiffError](CasualDiff.parse(t"- remove 1\n- remove 2\n insert 1\n+ insert 2\n- removal".cut(t"\n").to[Chain]))
    //   .assert(_ == CasualDiffError(CasualDiffError.Reason.BadLineStart(t" insert 1"), 3))

    // suite(m"Invariance tests"):
    //   val values = List(t"alpha", t"beta", t"gamma")

    //   def permutations(n: Int): List[List[Text]] =
    //     if n == 0 then List(Nil) else
    //       val last = permutations(n - 1)
    //       for value <- values; perm <- last yield value :: perm

    //   def allPermutations(n: Int): List[List[Text]] =
    //     if n == 0 then Nil else permutations(n) ++ allPermutations(n - 1)

    //   allPermutations(3).map(_.to[Sequence]).each: perm1 =>
    //     allPermutations(3).map(_.to[Sequence]).each: perm2 =>
    //       import unsafeExceptions.canThrowAny
    //       val d = diff(perm1, perm2).casual
    //       test(m"Check differences"):
    //         d.patch(perm1).to[Sequence]
    //       . assert(_ == perm2)
