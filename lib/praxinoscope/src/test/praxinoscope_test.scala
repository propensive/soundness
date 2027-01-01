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
package praxinoscope

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import praxinoscope.Motif.Ranges

object Tests extends Suite("re2", m"Praxinoscope tests"):
  def run(): Unit =
    import Motif.Node, Node.*, Node.Anchor.*
    import Motif.Error.Reason

    suite(m"Parsing"):
      test(m"Parse a single literal")(Motif.parse("a").node)
      . assert(_ == Literal('a'.toInt))

      test(m"Parse a sequence of literals")(Motif.parse("abc").node)
      . assert(_ == Sequence(List(Literal('a'.toInt), Literal('b'.toInt), Literal('c'.toInt))))

      test(m"Parse the empty pattern")(Motif.parse("").node)
      . assert(_ == Empty)

      test(m"Parse a literal containing a space")(Motif.parse("a b").node)
      . assert(_ == Sequence(List(Literal('a'.toInt), Literal(' '.toInt), Literal('b'.toInt))))

      test(m"Parse an astral-plane literal")(Motif.parse("🦆").node)
      . assert(_ == Literal(0x1f986))

      test(m"Parse an alternation")(Motif.parse("a|b").node)
      . assert(_ == Alternation(List(Literal('a'.toInt), Literal('b'.toInt))))

      test(m"Parse a three-way alternation")(Motif.parse("a|b|c").node)
      . assert(_ == Alternation(List(Literal('a'.toInt), Literal('b'.toInt), Literal('c'.toInt))))

      test(m"Parse an alternation with an empty option")(Motif.parse("a|").node)
      . assert(_ == Alternation(List(Literal('a'.toInt), Empty)))

      test(m"Parse a dot")(Motif.parse(".").node)
      . assert(_ == Klass(Ranges.any))

      test(m"Parse a capturing group")(Motif.parse("(a)").node)
      . assert(_ == Group(Literal('a'.toInt), 1))

      test(m"Parse a non-capturing group")(Motif.parse("(?:a)").node)
      . assert(_ == Group(Literal('a'.toInt), Unset))

      test(m"Number capturing groups in opening order")(Motif.parse("((a)(b))").captures)
      . assert(_ == 3)

      test(m"Parse nested groups")(Motif.parse("((a))").node)
      . assert(_ == Group(Group(Literal('a'.toInt), 2), 1))

      test(m"Parse a group in context")(Motif.parse("a(b|c)d").node)
      . assert:
          _ == Sequence
                 ( List
                     ( Literal('a'.toInt),
                       Group(Alternation(List(Literal('b'.toInt), Literal('c'.toInt))), 1),
                       Literal('d'.toInt) ) )

      test(m"Parse a starred literal")(Motif.parse("a*").node)
      . assert(_ == Repeat(Literal('a'.toInt), 0, Unset, false))

      test(m"Parse a reluctant star")(Motif.parse("a*?").node)
      . assert(_ == Repeat(Literal('a'.toInt), 0, Unset, true))

      test(m"Parse a plus")(Motif.parse("a+").node)
      . assert(_ == Repeat(Literal('a'.toInt), 1, Unset, false))

      test(m"Parse a question mark")(Motif.parse("a?").node)
      . assert(_ == Repeat(Literal('a'.toInt), 0, 1, false))

      test(m"Parse an exact repetition")(Motif.parse("a{3}").node)
      . assert(_ == Repeat(Literal('a'.toInt), 3, 3, false))

      test(m"Parse an at-least repetition")(Motif.parse("a{3,}").node)
      . assert(_ == Repeat(Literal('a'.toInt), 3, Unset, false))

      test(m"Parse a bounded repetition")(Motif.parse("a{3,5}").node)
      . assert(_ == Repeat(Literal('a'.toInt), 3, 5, false))

      test(m"Parse a repeated group")(Motif.parse("(ab)+").node)
      . assert:
          _ == Repeat(Group(Sequence(List(Literal('a'.toInt), Literal('b'.toInt))), 1), 1, Unset,
                 false)

      test(m"A brace without digits is a literal")(Motif.parse("a{x}").node)
      . assert:
          _ == Sequence
                 ( List
                     ( Literal('a'.toInt),
                       Literal('{'.toInt),
                       Literal('x'.toInt),
                       Literal('}'.toInt) ) )

      test(m"Parse a character class")(Motif.parse("[a-c]").node)
      . assert(_ == Klass(Ranges('a'.toInt, 'c'.toInt)))

      test(m"Parse a multi-part character class")(Motif.parse("[a-cx]").node)
      . assert(_ == Klass(Ranges('a'.toInt, 'c'.toInt).union(Ranges.point('x'.toInt))))

      test(m"Coalesce adjacent class ranges")(Motif.parse("[a-cd-f]").node)
      . assert(_ == Klass(Ranges('a'.toInt, 'f'.toInt)))

      test(m"Parse a negated character class")(Motif.parse("[^a]").node)
      . assert(_ == Klass(Ranges.point('a'.toInt).negate()))

      test(m"Parse a class with a leading hyphen")(Motif.parse("[-a]").node)
      . assert(_ == Klass(Ranges.point('-'.toInt).union(Ranges.point('a'.toInt))))

      test(m"Parse a class with a trailing hyphen")(Motif.parse("[a-]").node)
      . assert(_ == Klass(Ranges.point('-'.toInt).union(Ranges.point('a'.toInt))))

      test(m"Parse a perl class in a character class")(Motif.parse("[\\d.]").node)
      . assert(_ == Klass(Ranges.digit.union(Ranges.point('.'.toInt))))

      test(m"Parse a digit class")(Motif.parse("\\d").node)
      . assert(_ == Klass(Ranges.digit))

      test(m"Parse a negated digit class")(Motif.parse("\\D").node)
      . assert(_ == Klass(Ranges.digit.negate()))

      test(m"Parse a word class")(Motif.parse("\\w").node)
      . assert(_ == Klass(Ranges.word))

      test(m"Parse a space class")(Motif.parse("\\s").node)
      . assert(_ == Klass(Ranges.space))

      test(m"Parse anchors")(Motif.parse("^a$").node)
      . assert(_ == Sequence(List(Boundary(Start), Literal('a'.toInt), Boundary(End))))

      test(m"Parse word boundaries")(Motif.parse("\\ba\\B").node)
      . assert:
          _ == Sequence(List(Boundary(WordBoundary), Literal('a'.toInt),
                 Boundary(NonWordBoundary)))

      test(m"Parse absolute anchors")(Motif.parse("\\Aa\\z").node)
      . assert(_ == Sequence(List(Boundary(Start), Literal('a'.toInt), Boundary(End))))

      test(m"Parse an escaped dot")(Motif.parse("\\.").node)
      . assert(_ == Literal('.'.toInt))

      test(m"Parse an escaped backslash")(Motif.parse("\\\\").node)
      . assert(_ == Literal('\\'.toInt))

      test(m"Parse a newline escape")(Motif.parse("\\n").node)
      . assert(_ == Literal('\n'.toInt))

      test(m"Parse a two-digit hex escape")(Motif.parse("\\x41").node)
      . assert(_ == Literal('A'.toInt))

      test(m"Parse a braced hex escape")(Motif.parse("\\x{1f986}").node)
      . assert(_ == Literal(0x1f986))

    suite(m"Range algebra"):
      test(m"Union of overlapping ranges coalesces")
        (Ranges(0, 10).union(Ranges(5, 15)).spans)
      . assert(_ == List(0, 15))

      test(m"Union of adjacent ranges coalesces")(Ranges(0, 4).union(Ranges(5, 9)).spans)
      . assert(_ == List(0, 9))

      test(m"Union of disjoint ranges keeps both")(Ranges(0, 1).union(Ranges(5, 9)).spans)
      . assert(_ == List(0, 1, 5, 9))

      test(m"Negation of a range")(Ranges(5, 9).negate().spans)
      . assert(_ == List(0, 4, 10, Ranges.maxSymbol))

      test(m"Double negation is identity")(Ranges(5, 9).negate().negate().spans)
      . assert(_ == List(5, 9))

      test(m"Negation of everything is empty")(Ranges(0, Ranges.maxSymbol).negate().spans)
      . assert(_ == List())

      test(m"Intersection of overlapping ranges")(Ranges(0, 10).intersect(Ranges(5, 15)).spans)
      . assert(_ == List(5, 10))

      test(m"Intersection of disjoint ranges is empty")(Ranges(0, 4).intersect(Ranges(6, 9)).vacant)
      . assert(_ == true)

      test(m"Containment inside a range")(Ranges(5, 9).contains(7))
      . assert(_ == true)

      test(m"Containment outside a range")(Ranges(5, 9).contains(10))
      . assert(_ == false)

    suite(m"Parsing failures"):
      test(m"Reject an unclosed group")(capture[Motif.Error](Motif.parse("(ab")))
      . assert(_.reason == Reason.UnclosedGroup)

      test(m"Reject a stray closing parenthesis")(capture[Motif.Error](Motif.parse("ab)c")))
      . assert(_ == Motif.Error(2, Reason.NotInGroup))

      test(m"Reject a dangling quantifier")(capture[Motif.Error](Motif.parse("*a")))
      . assert(_ == Motif.Error(0, Reason.UnexpectedChar))

      test(m"Reject a double quantifier")(capture[Motif.Error](Motif.parse("a**")))
      . assert(_ == Motif.Error(2, Reason.UnexpectedChar))

      test(m"Reject an inverted repetition")(capture[Motif.Error](Motif.parse("a{3,1}")))
      . assert(_.reason == Reason.BadRepetition)

      test(m"Reject an unclosed repetition")(capture[Motif.Error](Motif.parse("a{3")))
      . assert(_.reason == Reason.IncompleteRepetition)

      test(m"Reject an oversized repetition")(capture[Motif.Error](Motif.parse("a{1001}")))
      . assert(_.reason == Reason.RepetitionTooLarge)

      test(m"Reject an empty character class")(capture[Motif.Error](Motif.parse("a[]b")))
      . assert(_ == Motif.Error(2, Reason.EmptyCharClass))

      test(m"Reject an unclosed character class")(capture[Motif.Error](Motif.parse("[ab")))
      . assert(_.reason == Reason.UnclosedClass)

      test(m"Reject an inverted class range")(capture[Motif.Error](Motif.parse("[z-a]")))
      . assert(_.reason == Reason.InvertedRange)

      test(m"Reject a trailing escape")(capture[Motif.Error](Motif.parse("ab\\")))
      . assert(_.reason == Reason.UnclosedEscape)

      test(m"Reject an unknown letter escape")(capture[Motif.Error](Motif.parse("\\q")))
      . assert(_.reason == Reason.InvalidEscape)

      test(m"Reject a malformed hex escape")(capture[Motif.Error](Motif.parse("\\xg1")))
      . assert(_.reason == Reason.InvalidEscape)

      test(m"Reject an oversized braced hex escape"):
        capture[Motif.Error](Motif.parse("\\x{110000}"))
      . assert(_.reason == Reason.InvalidEscape)

      test(m"Reject a backreference")(capture[Motif.Error](Motif.parse("(a)\\1")))
      . assert(_.reason == Reason.Backreference)

      test(m"Reject a named backreference")(capture[Motif.Error](Motif.parse("(a)\\k<x>")))
      . assert(_.reason == Reason.Backreference)

      test(m"Reject lookahead")(capture[Motif.Error](Motif.parse("(?=a)")))
      . assert(_.reason == Reason.Lookaround)

      test(m"Reject negative lookahead")(capture[Motif.Error](Motif.parse("(?!a)")))
      . assert(_.reason == Reason.Lookaround)

      test(m"Reject lookbehind")(capture[Motif.Error](Motif.parse("(?<=a)")))
      . assert(_.reason == Reason.Lookaround)

      test(m"Reject an unclosed named group"):
        capture[Motif.Error](Motif.parse("(?<name a)"))
      . assert(_.reason == Reason.UnclosedGroup)

      test(m"Reject an unknown group prefix")(capture[Motif.Error](Motif.parse("(?Qa)")))
      . assert(_.reason == Reason.Flag)

      test(m"Reject an atomic group")(capture[Motif.Error](Motif.parse("(?>a)")))
      . assert(_.reason == Reason.AtomicGroup)

      test(m"Reject a possessive quantifier")(capture[Motif.Error](Motif.parse("a*+")))
      . assert(_.reason == Reason.PossessiveQuantifier)

      test(m"Reject an unknown inline flag")(capture[Motif.Error](Motif.parse("(?x)a")))
      . assert(_.reason == Reason.Flag)

      test(m"Reject an unknown unicode class")(capture[Motif.Error](Motif.parse("\\p{Nope}")))
      . assert(_.reason == Reason.UnknownUnicodeClass)

      test(m"Reject an unknown POSIX class"):
        capture[Motif.Error](Motif.parse("[[:nope:]]"))
      . assert(_.reason == Reason.InvalidPosixClass)

    suite(m"Matching"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      test(m"Match a literal")(motif("abc").matches("abc")).assert(_ == true)
      test(m"Reject a wrong literal")(motif("abc").matches("abd")).assert(_ == false)
      test(m"Matching is whole-input")(motif("abc").matches("xabcx")).assert(_ == false)
      test(m"Match an alternation")(motif("cat|dog").matches("dog")).assert(_ == true)
      test(m"Match a star")(motif("ab*c").matches("abbbc")).assert(_ == true)
      test(m"Match a star zero times")(motif("ab*c").matches("ac")).assert(_ == true)
      test(m"A plus requires one")(motif("ab+c").matches("ac")).assert(_ == false)
      test(m"Match a bounded repetition")(motif("a{2,3}").matches("aaa")).assert(_ == true)
      test(m"Reject an excessive repetition")(motif("a{2,3}").matches("aaaa")).assert(_ == false)
      test(m"Reject a deficient repetition")(motif("a{2,3}").matches("a")).assert(_ == false)
      test(m"Match a character class")(motif("[a-c]+").matches("abcba")).assert(_ == true)
      test(m"Match a negated class")(motif("[^a]+").matches("bcd")).assert(_ == true)
      test(m"A negated class excludes")(motif("[^a]+").matches("bad")).assert(_ == false)
      test(m"Dot excludes newline")(motif(".").matches("\n")).assert(_ == false)
      test(m"Match the empty pattern")(motif("").matches("")).assert(_ == true)
      test(m"Match an astral literal")(motif("🦆+").matches("🦆🦆")).assert(_ == true)
      test(m"Match a perl class")(motif("\\d+").matches("0123")).assert(_ == true)
      test(m"Anchors are consistent inside matches")(motif("^abc$").matches("abc"))
      . assert(_ == true)

      test(m"Empty-loop star terminates")(motif("(a*)*").matches("aaa")).assert(_ == true)
      test(m"Empty-loop star matches nothing")(motif("(a*)*").matches("")).assert(_ == true)

      test(m"Seek finds the leftmost match")(motif("o").seek("Romeo"))
      . assert(_ == Interval.zerary(1, 2))

      test(m"Seek respects word boundaries")(motif("\\blear\\b").seek("clear lear"))
      . assert(_ == Interval.zerary(6, 10))

      test(m"Seek misses absent patterns")(motif("z").seek("lear")).assert(_ == Unset)

      test(m"Search finds every occurrence")(motif("a").search("banana"))
      . assert(_.to[List] == List(Interval.zerary(1, 2), Interval.zerary(3, 4), Interval.zerary(5, 6)))

      test(m"Search survives empty matches")(motif("a*").search("ab"))
      . assert:
          _.to[List] == List(Interval.zerary(0, 1), Interval.zerary(1, 1), Interval.zerary(2, 2))

    suite(m"Seek acceleration"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)
      val filler = Primitive.repeat("to be or not to be that is the question ", 64)
      val haystack = filler + "ERROR overload"

      test(m"A literal-prefix pattern is found deep in the input"):
        motif("ERROR [a-z]+").seek(haystack)
      . assert(_ == Interval.zerary(filler.length, haystack.length))

      test(m"A class-prefix pattern is found deep in the input"):
        motif("[0-9]+x").seek((filler + "42x"))
      . assert(_ == Interval.zerary(filler.length, filler.length + 3))

      test(m"An absent literal prefix yields no match"):
        motif("ERROR [a-z]+").seek(filler)
      . assert(_ == Unset)

      test(m"An anchored pattern still only matches at the start"):
        motif("^to be").seek(haystack).present && motif("^ERROR").seek(haystack).absent
      . assert(_ == true)

      test(m"A nullable pattern still matches emptily at the start"):
        motif("(?:ERROR)*").seek(haystack)
      . assert(_ == Interval.zerary(0, 0))

      test(m"Skipping does not confuse repeated search"):
        motif("ERROR").search((filler + "ERROR ERROR"))
      . assert(_.to[List] == List(Interval.zerary(filler.length, filler.length + 5),
          Interval.zerary(filler.length + 6, filler.length + 11)))

    suite(m"Captures"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      test(m"Capture two groups")(motif("(a+)(b+)").groups("aabb"))
      . assert(_ == List(Interval.zerary(0, 2), Interval.zerary(2, 4)))

      test(m"Greedy star captures maximally")(motif("(a*)a*").groups("aaa"))
      . assert(_ == List(Interval.zerary(0, 3)))

      test(m"Reluctant star captures minimally")(motif("(a*?)a*").groups("aaa"))
      . assert(_ == List(Interval.zerary(0, 0)))

      test(m"An unmatched optional group is unset")(motif("(a)?b").groups("b"))
      . assert(_ == List[Optional[Interval]](Unset))

      test(m"A repeated group records its last iteration")(motif("(a|b)+").groups("ab"))
      . assert(_ == List(Interval.zerary(1, 2)))

      test(m"Nested groups capture independently")(motif("((a)b)").groups("ab"))
      . assert(_ == List(Interval.zerary(0, 2), Interval.zerary(0, 1)))

      test(m"No match yields no groups")(motif("(a)").groups("b")).assert(_ == Unset)

    suite(m"Linearity"):
      test(m"A pathological pattern completes in linear time"):
        Motif.parse("(?:a+)+b").matches((Primitive.repeat("a", 200)))
      . assert(_ == false)

      test(m"A pathological alternation completes")
        (Motif.parse("(?:a|a)*c").matches((Primitive.repeat("a", 200))))
      . assert(_ == false)

    suite(m"Containment"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      test(m"A star subsumes a repetition")(motif("a*").subsumes(motif("aa")))
      . assert(_ == true)

      test(m"A repetition does not subsume a star")(motif("aa").subsumes(motif("a*")))
      . assert(_ == false)

      test(m"A class subsumes an alternation")(motif("[a-z]+").subsumes(motif("abc|def")))
      . assert(_ == true)

      test(m"An alternation does not subsume a class")(motif("abc|def").subsumes(motif("[a-z]+")))
      . assert(_ == false)

      test(m"Everything subsumes itself")(motif("(a|b)*c").subsumes(motif("(a|b)*c")))
      . assert(_ == true)

      test(m"Equivalent forms subsume each other"):
        motif("(a|b)*").subsumes(motif("[ab]*")) && motif("[ab]*").subsumes(motif("(a|b)*"))
      . assert(_ == true)

      test(m"A redundant anchor changes nothing")(motif("a").subsumes(motif("^a$")))
      . assert(_ == true)

      test(m"The empty pattern is subsumed by a star")(motif("a*").subsumes(motif("")))
      . assert(_ == true)

      test(m"A star does not subsume a different letter")(motif("a*").subsumes(motif("b")))
      . assert(_ == false)

      test(m"Dot does not subsume newline")(motif(".").subsumes(motif("\\n")))
      . assert(_ == false)

      test(m"Overlapping classes intersect")(motif("a+").intersects(motif("[ab]+")))
      . assert(_ == true)

      test(m"Distinct literals do not intersect")(motif("abc").intersects(motif("abd")))
      . assert(_ == false)

      test(m"Disjoint classes do not intersect")(motif("[a-m]+").intersects(motif("[n-z]+")))
      . assert(_ == false)

      test(m"Nullable patterns intersect on the empty input")
        (motif("a*").intersects(motif("b*")))
      . assert(_ == true)

      test(m"Word boundaries are unverifiable"):
        capture[Motif.Error](motif("\\blear\\b").subsumes(motif("lear")))
      . assert(_.reason == Reason.Unverifiable)

    suite(m"POSIX and Unicode classes"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      test(m"A POSIX class matches its members")(motif("[[:alpha:]]").matches("a"))
      . assert(_ == true)

      test(m"A POSIX class rejects a non-member")(motif("[[:alpha:]]").matches("1"))
      . assert(_ == false)

      test(m"A negated POSIX class complements it")(motif("[[:^digit:]]").matches("a"))
      . assert(_ == true)

      test(m"A POSIX class combines with other class items"):
        motif("[[:digit:]abc]+").matches("1a2b")
      . assert(_ == true)

      // `[:alpha:]` outside a bracket pair is an ordinary class of those characters, as RE2
      // reads it — the POSIX form only exists nested inside a character class.
      test(m"A bare colon form is an ordinary class")(motif("x[:alpha:]y").matches("xay"))
      . assert(_ == true)

      test(m"A general category matches")(motif("\\p{Lu}").matches("A")).assert(_ == true)

      test(m"A general category rejects another category")(motif("\\p{Lu}").matches("a"))
      . assert(_ == false)

      test(m"A one-letter category is the union of its subcategories"):
        motif("\\pL+").matches("abc\u00c5")
      . assert(_ == true)

      test(m"A negated category complements it")(motif("\\P{L}").matches("1"))
      . assert(_ == true)

      test(m"A script class matches its script")(motif("\\p{Greek}+").matches("\u03b1\u03b2"))
      . assert(_ == true)

      test(m"A script class rejects another script")(motif("\\p{Greek}+").matches("abc"))
      . assert(_ == false)

      // The table of scripts is praxinoscope's own, since Scala.js has no
      // `Character.UnicodeScript`; `JvmTests` holds it to the JDK's.
      test(m"A script's four-letter code names the same script"):
        Ranges.unicode("Grek") == Ranges.unicode("Greek")
        && Ranges.unicode("grek") == Ranges.unicode("GREEK")
      . assert(_ == true)

      test(m"A script's name may be written with underscores in any case"):
        Ranges.unicode("old_italic") == Ranges.unicode("Ital")
        && Ranges.unicode("Ital").present
      . assert(_ == true)

      test(m"Every code point has exactly one script"):
        val scripts = praxinoscope.Scripts.names.cut(",").map(Primitive.substring(_, 0, 4))
        def count(spans: List[Int], total: Int): Int = spans match
          case lo :: hi :: tail => count(tail, total + hi - lo + 1)
          case _                => total

        scripts.map(Ranges.unicode(_).or(Ranges.empty).spans).fuse(0)(count(next, state))
      . assert(_ == 0x110000)

      test(m"An unknown script is still rejected")(capture[Motif.Error](Motif.parse("\\p{Grik}")))
      . assert(_.reason == Reason.UnknownUnicodeClass)

      test(m"A category nests inside a character class"):
        motif("[\\p{Lu}0-9]+").matches("A1B")
      . assert(_ == true)

      test(m"Quoted text is literal")(motif("\\Qa.b\\E").matches("a.b")).assert(_ == true)

      test(m"Quoted text does not act as a metacharacter"):
        motif("\\Qa.b\\E").matches("axb")
      . assert(_ == false)

      test(m"Quoting ends at the terminator")(motif("\\Qa+b\\Ec").matches("a+bc"))
      . assert(_ == true)

    suite(m"Inline flags"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      test(m"`i` folds a literal")(motif("(?i)abc").matches("AbC")).assert(_ == true)

      test(m"`i` does not make unrelated letters match")(motif("(?i)abc").matches("abd"))
      . assert(_ == false)

      test(m"`i` folds a character class")(motif("(?i)[a-z]+").matches("AbC"))
      . assert(_ == true)

      test(m"`i` folds a Unicode class")(motif("(?i)\\p{Lu}").matches("a")).assert(_ == true)

      test(m"`i` applies from where it is set")(motif("a(?i)bc").matches("aBC"))
      . assert(_ == true)

      test(m"`i` does not apply before where it is set")(motif("a(?i)bc").matches("Abc"))
      . assert(_ == false)

      test(m"A scoped flag applies to its group")(motif("(?i:ab)c").matches("ABc"))
      . assert(_ == true)

      test(m"A scoped flag is restored after its group")(motif("(?i:ab)c").matches("ABC"))
      . assert(_ == false)

      test(m"A cleared flag has no effect")(motif("(?-i)a").matches("a")).assert(_ == true)

      // The Kelvin sign folds together with `K` and `k`, so a fold orbit is not always a pair.
      test(m"`i` folds a whole orbit, not just a pair")(motif("(?i)K").matches("\u212a"))
      . assert(_ == true)

      test(m"`i` folds beyond ASCII")(motif("(?i)\u03a3").matches("\u03c3"))
      . assert(_ == true)

      test(m"`s` lets a dot match a newline")(motif("(?s).").matches("\n")).assert(_ == true)

      test(m"A dot does not match a newline by default")(motif(".").matches("\n"))
      . assert(_ == false)

      test(m"`m` anchors at a line boundary"):
        motif("(?m)^b$").seek("a\nb\nc").present
      . assert(_ == true)

      test(m"Anchors bind to the whole input by default"):
        motif("^b$").seek("a\nb\nc").present
      . assert(_ == false)

      test(m"A named group captures positionally"):
        motif("(?<x>a)(b)").groups("ab").let(_.size)
      . assert(_ == 2)

      test(m"A P-style named group captures too")(motif("(?P<x>a)b").matches("ab"))
      . assert(_ == true)

    suite(m"Containment of an intersection"):
      def motif(pattern: Text): Motif = Motif.parse(pattern)

      // One conjunct also admits two digits and the other also admits six, so neither alone is
      // contained in the cover; only their intersection is. This is the case a pairwise-only
      // decision procedure gets wrong.
      test(m"An intersection narrower than either conjunct is contained"):
        motif("[A-Z]{2}-[0-9]{4}").subsumes
         (List(motif("[A-Z]{2}-[0-9]{4}|[A-Z]{2}-[0-9]{2}"),
               motif("[A-Z]{2}-[0-9]{4}|[A-Z]{2}-[0-9]{6}")))
      . assert(_ == true)

      test(m"Neither conjunct alone is contained"):
        motif("[A-Z]{2}-[0-9]{4}").subsumes(motif("[A-Z]{2}-[0-9]{4}|[A-Z]{2}-[0-9]{2}"))
      . assert(_ == false)

      // Both conjuncts admit `AB-X-1234`, which the cover does not: a genuine widening that
      // survives intersection.
      test(m"An intersection wider than the cover is not contained"):
        motif("[A-Z]{2}-[0-9]{4}")
        . subsumes(List(motif("[A-Z]{2}-.*"), motif(".*-[0-9]{4}")))
      . assert(_ == false)

      test(m"A singleton intersection agrees with the pairwise form"):
        motif("[a-z]+").subsumes(List(motif("[a-z]{2,}")))
      . assert(_ == true)

      test(m"A widening intersection is not contained"):
        motif("(EU|UK)-[0-9]{4}").subsumes(List(motif("[A-Z]{2}-[0-9]{4}")))
      . assert(_ == false)

      test(m"An unsatisfiable intersection is contained in anything"):
        motif("zzz").subsumes(List(motif("[a-m]+"), motif("[n-z]+")))
      . assert(_ == true)

      test(m"A nullable intersection is contained in a nullable cover"):
        motif("a*").subsumes(List(motif("a*"), motif("[ab]*")))
      . assert(_ == true)

      test(m"An empty input escaping the cover is not contained"):
        motif("a+").subsumes(List(motif("a*"), motif("[ab]*")))
      . assert(_ == false)

      test(m"A word boundary in any conjunct is unverifiable"):
        capture[Motif.Error](motif("lear").subsumes(List(motif("lear"), motif("\\blear\\b"))))
      . assert(_.reason == Reason.Unverifiable)
