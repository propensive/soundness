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
      . assert(_ == "Diff(edits:“List(Par(0,0,a), Del(1,b), Ins(1,c))”)")

      test(m"A diff of lines can be inspected"):
        diff(Sequence("a", "b"), Sequence("a", "c")).rdiff(_ == _).inspect
      . assert(_ == "RDiff(changes:“List(Par(0,0,a), Sub(1,1,b,c))”)")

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
        diff("a".chars.to[Sequence], "".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'a')))

      test(m"Prefix to short list"):
        diff("BC".chars.to[Sequence], "ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Ins(0, 'A'), Diff.Par(0, 1, 'B'), Diff.Par(1, 2, 'C')))

      test(m"Suffix to short list"):
        diff("AB".chars.to[Sequence], "ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Par(1, 1, 'B'), Diff.Ins(2, 'C')))

      test(m"Insertion in middle of short list"):
        diff("AC".chars.to[Sequence], "ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Ins(1, 'B'), Diff.Par(1, 2, 'C')))

      test(m"Deletion from middle of short list"):
        diff("ABC".chars.to[Sequence], "AC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Del(1, 'B'), Diff.Par(2, 1, 'C')))

      test(m"Deletion from start of short list"):
        List.from(diff("ABC".chars.to[Sequence], "BC".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'A'), Diff.Par(1, 0, 'B'), Diff.Par(2, 1, 'C')))

      test(m"Deletion from end of short list"):
        diff("ABC".chars.to[Sequence], "AB".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'A'), Diff.Par(1, 1, 'B'), Diff.Del(2, 'C')))

      test(m"Multiple inner keeps"):
        diff("BCD".chars.to[Sequence], "ABC".chars.to[Sequence])
      . assert(_ == Diff(Diff.Ins(0, 'A'), Diff.Par(0, 1, 'B'), Diff.Par(1, 2, 'C'), Diff.Del(2, 'D')))

      test(m"Example from blog"):
        List.from(diff("ABCABBA".chars.to[Sequence], "CBABAC".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'A'), Diff.Del(1, 'B'), Diff.Par(2, 0, 'C'), Diff.Ins(1, 'B'), Diff.Par(3, 2, 'A'),
          Diff.Par(4, 3, 'B'), Diff.Del(5, 'B'), Diff.Par(6, 4, 'A'), Diff.Ins(5, 'C')))

      test(m"Reversed example from blog"):
        List.from(diff("CBABAC".chars.to[Sequence], "ABCABBA".chars.to[Sequence]).edits)
      . assert(_ == List(Diff.Del(0, 'C'), Diff.Ins(0, 'A'), Diff.Par(1, 1, 'B'), Diff.Ins(2, 'C'), Diff.Par(2, 3, 'A'),
          Diff.Par(3, 4, 'B'), Diff.Ins(5, 'B'), Diff.Par(4, 6, 'A'), Diff.Del(5, 'C')))

      test(m"Item swap"):
        diff("AB".chars.to[Sequence], "BA".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Par(1, 0, 'B'), Diff.Ins(1, 'A')))

      test(m"Item change"):
        diff("A".chars.to[Sequence], "C".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Ins(0, 'C')))

      test(m"Item change between values"):
        diff("NAN".chars.to[Sequence], "NCN".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'N'), Diff.Del(1, 'A'), Diff.Ins(1, 'C'), Diff.Par(2, 2, 'N')))

      test(m"Item swap between values"):
        diff("NABN".chars.to[Sequence], "NBAN".chars.to[Sequence])
      . assert(_ == Diff(Diff.Par(0, 0, 'N'), Diff.Del(1, 'A'), Diff.Par(2, 1, 'B'), Diff.Ins(2, 'A'), Diff.Par(3, 3, 'N')))

      test(m"Item swap interspersed with values"):
        diff("AZB".chars.to[Sequence], "BZA".chars.to[Sequence])
      . assert(_ == Diff(Diff.Del(0, 'A'), Diff.Del(1, 'Z'), Diff.Par(2, 0, 'B'), Diff.Ins(1, 'Z'), Diff.Ins(2, 'A')))

      test(m"real-world example 1"):
        List.from(diff(Sequence('a', 'b', 'c'), Sequence('A', 'b', 'C')).edits)
      . assert(_ == List.from(Diff(Diff.Del(0, 'a'), Diff.Ins(0, 'A'), Diff.Par(1, 1, 'b'), Diff.Del(2, 'c'), Diff.Ins(2, 'C')).edits))

      test(m"real-world example 2"):
        diff(Sequence("A", "B"), Sequence("B", "C", "D"))
      . assert(_ == Diff(Diff.Del(0, "A"), Diff.Par(1, 0, "B"), Diff.Ins(1, "C"), Diff.Ins(2, "D")))

    val start = proscenium.Sequence("Lear", "Fool", "Kent")
    val end = proscenium.Sequence("Lear", "Edgar", "Edmund", "Kent")

    suite(m"Diff parsing tests"):
      val diffStream = proscenium.Chain("2c2,3", "< Fool", "---", "> Edgar", "> Edmund")
      val reverseStream = proscenium.Chain("2,3c2", "< Edgar", "< Edmund", "---", "> Fool")

      test(m"Parse a simple diff file"):
        diffStream.read[Diff[Text]]
      . assert(_ == Diff(Diff.Par(0, 0), Diff.Del(1, "Fool"), Diff.Ins(1, "Edgar"), Diff.Ins(2, "Edmund")))

      test(m"Apply parsed diff to source to get result"):
        diffStream.read[Diff[Text]].patch(Sequence("Lear", "Fool", "Kent"))
      . assert(_.to[List] == end.to[List])

      test(m"Parse reverse diff file"):
        reverseStream.read[Diff[Text]]
      . assert(_ == Diff(Diff.Par(0, 0), Diff.Del(1, "Edgar"), Diff.Del(2, "Edmund"), Diff.Ins(1, "Fool")))

      test(m"Apply parsed reverse diff to get source"):
        reverseStream.read[Diff[Text]].patch(Sequence("Lear", "Edgar", "Edmund", "Kent"))
      . assert(_.to[List] == start.to[List])

    // A patched sequence is a lazy `Chain`, shown by converting it or by inspecting it once it
    // has been evaluated (#2445).
    suite(m"Showing a patched sequence"):
      val changes = diff(Sequence("Lear", "Fool"), Sequence("Lear", "Kent"))

      test(m"A patched sequence converts to a list"):
        changes.patch(Sequence("Lear", "Fool")).to[List]
      . assert(_ == List("Lear", "Kent"))

      // The first element is one the patch already had in hand; nothing after it is evaluated.
      test(m"A patched sequence is not evaluated by inspecting it"):
        changes.patch(Sequence("Lear", "Fool")).inspect
      . assert(_ == "\"Lear\" ⋰ ∿∿∿")

      test(m"An evaluated patched sequence inspects as its elements"):
        val patched = changes.patch(Sequence("Lear", "Fool"))
        patched.each { element => () }
        patched.inspect
      . assert(_ == """"Lear" ⋰ "Kent" ⋰ ⯁ """)

    suite(m"Flipping a diff"):
      val before = Sequence("Lear", "Fool", "Kent")
      val after = Sequence("Lear", "Edgar", "Edmund", "Kent")

      test(m"A flipped diff patches the result back to the original"):
        diff(before, after).flip.patch(after).to[Sequence]
      . assert(_ == before)

      test(m"Flipping a diff twice gives the original diff"):
        diff(before, after).flip.flip.patch(before).to[Sequence]
      . assert(_ == after)

      test(m"A flipped parsed diff has optional values"):
        val parsed = proscenium.Chain("2c2,3", "< Fool", "---", "> Edgar", "> Edmund").read[Diff[Text]]
        val flipped: Diff[Optional[Text]] = parsed.flip
        flipped.size
      . assert(_ == 3)

    suite(m"Diff serialization tests"):
      val changes = diff(start, end)
      val reverseChanges = diff(end, start)

      test(m"Serialize a trivial diff"):
        diff(Sequence(), Sequence("a")).serialize.to[List]
      . assert(_ == List("0a1", "> a"))

      test(m"Serialize a trivial deletion diff"):
        diff(Sequence("a", "b", "c", "d"), Sequence("a", "d")).serialize.to[List]
      . assert(_ == List("2,3d1", "< b", "< c"))

      test(m"Serialize another trivial diff"):
        diff(Sequence("a"), Sequence()).serialize.to[List]
      . assert(_ == List("1d0", "< a"))

      test(m"Serialize a simple diff"):
        changes.serialize.to[List]
      . assert(_ == List("2c2,3", "< Fool", "---", "> Edgar", "> Edmund"))

      test(m"Serialize the reverse diff"):
        reverseChanges.serialize.to[List]
      . assert(_ == List("2,3c2", "< Edgar", "< Edmund", "---", "> Fool"))

      test(m"Serialize an insertion followed directly by a deletion"):
        Diff(Diff.Del(0, "a"), Diff.Par(1, 0, "b"), Diff.Ins(1, "c"), Diff.Del(2, "d"))
        . serialize.to[List]
      . assert(_ == List("1d0", "< a", "2a2", "> c", "3d2", "< d"))

      test(m"Experimental diff"):
        diff(Sequence("one"), Sequence("two")).serialize.to[List]
      . assert(_ == List("1c1", "< one", "---", "> two"))

      test(m"Experimental diff 2"):
        diff(Sequence("zero", "one"), Sequence("two")).serialize.to[List]
      . assert(_ == List("1,2c1", "< zero", "< one", "---", "> two"))

      test(m"Experimental diff 3"):
        diff(Sequence("zero", "one"), Sequence("zero", "two")).serialize.to[List]
      . assert(_ == List("2c2", "< one", "---", "> two"))

    val italian = Sequence("zero", "uno", "due", "tre", "quattro", "cinque", "sei", "sette")
    val spanish = Sequence("cero", "uno", "dos", "tres", "cuatro", "cinco", "seis", "siete")

    suite(m"Rdiff tests"):
      val italianToSpanish = test(m"Do a normal diff on Italian/Spanish numbers"):
        diff(italian, spanish)
      .check(_ == Diff(Diff.Del(0, "zero"), Diff.Ins(0, "cero"), Diff.Par(1,1, "uno"), Diff.Del(2, "due"),
          Diff.Del(3, "tre"), Diff.Del(4, "quattro"), Diff.Del(5, "cinque"), Diff.Del(6, "sei"), Diff.Del(7, "sette"),
          Diff.Ins(2, "dos"), Diff.Ins(3, "tres"), Diff.Ins(4, "cuatro"), Diff.Ins(5, "cinco"), Diff.Ins(6, "seis"),
          Diff.Ins(7, "siete")))

      test(m"Align on Levenshtein distance < 4"):
        italianToSpanish.rdiff(_.proximity(_) < 4)
      . assert(_ == RDiff(Diff.Sub(0, 0, "zero", "cero"), Diff.Par(1, 1, "uno"), Diff.Sub(2, 2, "due", "dos"),
          Diff.Sub(3, 3, "tre", "tres"), Diff.Sub(4, 4, "quattro", "cuatro"),
          Diff.Sub(5, 5, "cinque", "cinco"), Diff.Sub(6, 6, "sei", "seis"),
          Diff.Sub(7, 7, "sette", "siete")))

      test(m"Align on Levenshtein distance < 3"):
        italianToSpanish.rdiff(_.proximity(_) < 3)
      . assert(_ == RDiff(Diff.Sub(0, 0, "zero", "cero"), Diff.Par(1, 1, "uno"), Diff.Sub(2, 2, "due", "dos"),
          Diff.Sub(3, 3, "tre", "tres"), Diff.Sub(4, 4, "quattro", "cuatro"), Diff.Del(5, "cinque"),
          Diff.Ins(5, "cinco"), Diff.Sub(6, 6, "sei", "seis"), Diff.Sub(7, 7, "sette", "siete")))

      test(m"Align on Levenshtein distance < 2"):
        italianToSpanish.rdiff(_.proximity(_) < 2)
      . assert(_ == RDiff(Diff.Sub(0, 0, "zero", "cero"), Diff.Par(1, 1, "uno"), Diff.Del(2, "due"),
          Diff.Ins(2, "dos"), Diff.Sub(3, 3, "tre", "tres"), Diff.Del(4, "quattro"), Diff.Del(5, "cinque"),
          Diff.Ins(4, "cuatro"), Diff.Ins(5, "cinco"), Diff.Sub(6, 6, "sei", "seis"),
          Diff.Del(7, "sette"), Diff.Ins(7, "siete")))

    suite(m"Evolution tests"):
      test(m"Sample words"):
        val evolution =
          evolve(List.from((scala.collection.immutable.List("slain", "stain", "strange", "star", "rain", "train").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat, Quin, Sen).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("slain", "stain", "strange", "star", "rain", "train"))

      test(m"dog/cat"):
        val evolution = evolve(List.from((scala.collection.immutable.List("dog", "cat", "dog").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("dog", "cat", "dog"))

      test(m"dog/cat 2"):
        val evolution = evolve(List.from((scala.collection.immutable.List("dog", "cat", "dog", "dog2").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("dog", "cat", "dog", "dog2"))

      test(m"dog/cat 3"):
        val evolution = evolve(List.from((scala.collection.immutable.List("dog", "cat", "dog", "do").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("dog", "cat", "dog", "do"))

      test(m"Dogs and cats"):
        val evolution = evolve(List.from((scala.collection.immutable.List("dog", "dog and cat", "cat", "cat and dog").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter, Quat).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("dog", "dog and cat", "cat", "cat and dog"))

      test(m"Romeo and Juliet"):
        val evolution = evolve(List.from((scala.collection.immutable.List("Romeo and Juliet", "Romeo with Juliet", "Romeo und Juliet").map { w => w.chars.to[List] })))
        List(Prim, Sec, Ter).map(evolution(_).map(Universal.toString(_)).join)
      . assert(_ == List("Romeo and Juliet", "Romeo with Juliet", "Romeo und Juliet"))

    val source = Sequence("line1", "line2", "line3")
    val dup = Sequence("a", "b", "a")
    val list = Sequence("- alpha", "- beta", "- gamma")

    suite(m"Redraft parsing tests"):
      val roundtrip =
        Chain("line1", "- line2", "+ new", "\\- escaped", "< forced", "> add")

      test(m"Parse a simple redraft"):
        Redraft.parse(Chain("line1", "- line2", "+ new line 2a", "line3"))
      . assert(_ == Redraft(D.Keep("line1"), D.Mark("line2", false), D.Mark("new line 2a", true),
          D.Keep("line3")))

      test(m"Parse forced and escaped directives"):
        Redraft.parse(Chain("< forced", "> add", "\\- escaped"))
      . assert(_ == Redraft(D.Cut("forced"), D.Add("add"), D.Keep("- escaped")))

      test(m"Serialize round-trips through parse"):
        Redraft.parse(roundtrip).serialize.to[List]
      . assert(_ == roundtrip.to[List])

    suite(m"Redraft application tests"):
      test(m"Apply a simple redraft"):
        Redraft.parse(Chain("- line2", "+ new line 2a")).patch(source).to[Sequence]
      . assert(_ == Sequence("line1", "new line 2a", "line3"))

      test(m"Omitted unchanged lines are skipped"):
        Redraft.parse(Chain("- line2")).patch(source).to[Sequence]
      . assert(_ == Sequence("line1", "line3"))

      test(m"Insert before the first line"):
        Redraft.parse(Chain("+ line0")).patch(source).to[Sequence]
      . assert(_ == Sequence("line0", "line1", "line2", "line3"))

      test(m"Forced insert with the alternate marker"):
        Redraft.parse(Chain("> line0")).patch(source).to[Sequence]
      . assert(_ == Sequence("line0", "line1", "line2", "line3"))

      test(m"Deletion anchored by context"):
        Redraft.parse(Chain("b", "- a")).patch(dup).to[Sequence]
      . assert(_ == Sequence("a", "b"))

      test(m"A verbatim marker line is kept as context"):
        Redraft.parse(Chain("- alpha", "< - beta", "- gamma")).patch(list).to[Sequence]
      . assert(_ == Sequence("- alpha", "- gamma"))

      test(m"Escaped context matches a literal marker line"):
        Redraft.parse(Chain("\\- alpha")).patch(list).to[Sequence]
      . assert(_ == Sequence("- alpha", "- beta", "- gamma"))

      test(m"Delete a literal marker line with a doubled marker"):
        Redraft.parse(Chain("- alpha", "- - beta", "- gamma")).patch(list).to[Sequence]
      . assert(_ == Sequence("- alpha", "- gamma"))

    suite(m"Redraft ambiguity tests"):
      test(m"An under-anchored deletion is rejected"):
        capture[Redraft.Error](Redraft.parse(Chain("- a")).patch(dup))
      . assert(_.reason == Redraft.Error.Reason.Unanchored)

      test(m"verify reports the under-anchored line"):
        Redraft.parse(Chain("- a")).verify(dup)
      . assert(_ == List(Redraft.Anomaly(0, "a", Redraft.Error.Reason.Unanchored)))

      test(m"A non-matching context line is rejected"):
        capture[Redraft.Error](Redraft.parse(Chain("absent", "- line2")).patch(source))
      . assert(_.reason == Redraft.Error.Reason.NoMatch)

    suite(m"Redraft rendering tests"):
      val target = Sequence("line1", "new", "line3")

      test(m"Render a minimal redraft, dropping all context"):
        diff(source, Sequence("line1", "new line 2a", "line3")).redraft().serialize.to[List]
      . assert(_ == List("- line2", "+ new line 2a"))

      test(m"Render minimal context to anchor an ambiguous deletion"):
        diff(dup, Sequence("a", "b")).redraft().serialize.to[List]
      . assert(_ == List("b", "- a"))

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
