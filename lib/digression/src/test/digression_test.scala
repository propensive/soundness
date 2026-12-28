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
package digression

import soundness.*

import StackTrace.Frame.Kind

case class Person(name: Text, age: Int)

object Tests extends Suite("stacktrace", m"Digression Tests"):
  def run(): Unit =
    suite(m"Class names"):
      test(m"A class segment starting with a digit is not called a package"):
        capture[Fqcn.Error](Fqcn(t"verona.2Gentlemen")).message.text
      . assert:
          _ == t"the class name verona.2Gentlemen is not valid because a segment of the name may "+
            t"not start with the character 2"

      // Whether a name is refused because one of its segments is empty.
      def empty(name: Text): Boolean =
        capture[Fqcn.Error](Fqcn(name)).message.text.ends(t"a segment of the name cannot be empty")

      test(m"A name which ends in a dot has an empty segment"):
        empty(t"verona.Romeo.")
      . assert(identity)

      test(m"A name which is only a dot has an empty segment"):
        empty(t".")
      . assert(identity)

      test(m"A name with an empty segment elsewhere is still rejected"):
        (empty(t"verona..Romeo"), empty(t".verona"), empty(t""))
      . assert(_ == (true, true, true))

      test(m"A name with no empty segment keeps every part"):
        safely(Fqcn(t"verona.Romeo")).let(_.text)
      . assert(_ == t"verona.Romeo")

    suite(m"Demangling compiled names"):
      test(m"An operator name is decoded"):
        StackTrace.rewrite("$plus$plus", method = true)

      . assert(_ == t"++()")

      test(m"An anonymous function is marked as a lambda"):
        StackTrace.rewrite("Play$$anonfun$3", method = true)

      . assert(_ == t"Play.λ₃()")

      test(m"A default getter is marked as a default"):
        StackTrace.rewrite("defaulted$default$1")

      . assert(_ == t"defaultedδ₁")

      test(m"A constructor is marked"):
        StackTrace.rewrite("<init>", method = true)

      . assert(_ == t"ⲛ()")

      test(m"A static initializer and a trait initializer are marked as initializers"):
        (StackTrace.rewrite("<clinit>"), StackTrace.rewrite("$init$"))

      . assert(_ == (t"ι", t"ι"))

      test(m"A lambda's method is marked with its number"):
        StackTrace.rewrite("lam$$anonfun$1", method = true)

      . assert(_ == t"lam.λ₁()")

      test(m"An adapted lambda's bridge marks the lambda"):
        StackTrace.rewrite("lam$$anonfun$1$adapted", method = true)

      . assert(_ == t"lam.Λ₁()")

      test(m"An anonymous class is marked"):
        StackTrace.rewrite("Outer$$anon$3")

      . assert(_ == t"Outer#α₃")

      test(m"A lazy value's initializer is marked"):
        StackTrace.rewrite("lazily$lzyINIT1", method = true)

      . assert(_ == t"lazilyℓ₁()")

      test(m"Accessors are marked"):
        List("super$stage", "protected$stage", "inline$stage", "stage$accessor").map:
          StackTrace.rewrite(_)

      . assert(_ == List(t"↑stage", t"⇢stage", t"⇢stage", t"stage⇢"))

      test(m"A specialized method shows its signature, result last"):
        StackTrace.rewrite("apply$mcJII$sp", method = true)

      . assert(_ == t"applyΣ((Int, Int) -> Long)()")

      test(m"A specialized function interface reads as a function type"):
        StackTrace.rewrite("scala.runtime.java8.JFunction2$mcJII$sp")

      . assert(_ == t"((Int, Int) => Long)")

      test(m"A trait setter is marked"):
        StackTrace.rewrite("pkg$Base$_setter_$field_$eq", method = true)

      . assert(_ == t"pkg.Base≔field_=()")

      test(m"An expanded private name joins its owner with one separator"):
        StackTrace.rewrite("Play$$hidden", method = true)

      . assert(_ == t"Play.hidden()")

      test(m"A unicode escape is decoded"):
        StackTrace.rewrite("x$u002Ey")

      . assert(_ == t"x.y")

      test(m"The JVM's lambda class is marked as a lambda"):
        StackTrace.rewrite("pkg.Thing$$Lambda/0x000001")

      . assert(_ == t"pkg.Thing#λ/0x000001")

      test(m"A module class keeps its marker"):
        StackTrace.rewrite("pkg.Play$")

      . assert(_ == t"pkg.ΞPlay")

      test(m"A package file is bracketed"):
        StackTrace.rewrite("pkg.Play$package$")

      . assert(_ == t"pkg.⁅Play⁆")

      test(m"A name with no `.` to split on is left alone"):
        StackTrace.rewrite("Play$")

      . assert(_ == t"Play#")

      test(m"Every glyph the markers produce is in the legend"):
        StackTrace.Marker.all.filter { marker => StackTrace.legend.at(marker.glyph).absent }

      . assert(_ == Nil)

      test(m"The legend describes a constructor as such"):
        StackTrace.legend.at(t"ⲛ")

      . assert(_ == t"constructor")

    suite(m"Capturing a stack trace"):
      test(m"A captured frame keeps the compiled names it was built from"):
        Exception("boom").stackTrace.frames.head.let(_.jvmClass)

      . assert(_.let(_.starts(t"digression.Tests")) == true)

      test(m"Frames are unresolved unless a resolver is imported"):
        val sources: Set[Optional[StackTrace.Frame.Source]] =
          Exception("boom").stackTrace.frames.map(_.source).to[Set]

        sources

      . assert(_ == Set[Optional[StackTrace.Frame.Source]](Unset))

      test(m"An unresolved frame displays its demangled names"):
        Exception("boom").stackTrace.frames.head.let: frame =>
          (frame.displayClass, frame.displayMethod)

      . assert: value =>
          value.let((cls, method) => cls.starts(t"digression.ΞTests") && method.ends(t"()"))
          == true

    suite(m"Resolved frames"):
      val source =
        StackTrace.Frame.Source(t"/src/Play.scala", t"pkg.Play.stage", t"λ", Kind.Lambda)

      val frame =
        StackTrace.Frame
         ( StackTrace.Method(t"pkg.ΞPlay", t"stage.λ₁()"), t"Play.scala", 12, false,
           t"pkg.Play$$", t"stage$$anonfun$$1", source )

      test(m"A resolved frame displays the source definition"):
        (frame.displayClass, frame.displayMethod)

      . assert(_ == (t"pkg.Play.stage", t"λ"))

      test(m"The displayed owner splits at its last segment"):
        (frame.displayPrefix, frame.displaySegment)

      . assert(_ == (t"pkg.Play", t"stage"))

      test(m"A definition joins its owner and name"):
        source.definition

      . assert(_ == t"pkg.Play.stage.λ")

      test(m"A definition with no owner is just its name"):
        source.copy(owner = t"").definition

      . assert(_ == t"λ")

      test(m"Compiler-generated frames are marked as plumbing"):
        List(Kind.Bridge, Kind.Forwarder, Kind.Initializer, Kind.Specialized, Kind.Synthetic)
        . map(_.plumbing)

      . assert(_.all(identity))

      test(m"Frames from source are not marked as plumbing"):
        List(Kind.Method, Kind.Lambda, Kind.Value, Kind.Class, Kind.Constructor, Kind.Extension)
        . map(_.plumbing)

      . assert(_.all(!_))

    val smap: Optional[Smap] =
      Smap.parse:
        Text:
          List
            ( "SMAP", "Main.scala", "Scala",
              "*S Scala",
              "*F", "+ 1 Main.scala", "Main.scala", "+ 2 Util.scala", "globe/Util.scala",
              "*L", "1#1,120:1", "3#2,2:121",
              "*S ScalaDebug",
              "*F", "+ 1 Main.scala", "Main.scala",
              "*L", "3#1:121", "3#1:122",
              "*S ScalaClass",
              "*F", "1 Util",
              "*L", "1#1:121", "1#1:122",
              "*E" )
          . map(_.tt).join(t"\n").s

    val nested: Optional[Smap] =
      Smap.parse:
        Text:
          List
            ( "SMAP", "Main.scala", "Scala",
              "*S Scala",
              "*F", "+ 1 Main.scala", "Main.scala", "+ 2 B.scala", "B.scala",
              "+ 3 A.scala", "A.scala",
              "*L", "1#1,10:1", "3#2:11", "3#3:12",
              "*S ScalaDebug",
              "*F", "+ 1 Main.scala", "Main.scala", "+ 2 B.scala", "B.scala",
              "*L", "3#1:11", "11#2:12",
              "*S ScalaClass",
              "*F", "1 B", "2 A",
              "*L", "1#1:11", "1#2:12",
              "*E" )
          . map(_.tt).join(t"\n").s

    suite(m"SMAP parsing and expansion"):
      test(m"Unparsable text is not an SMAP"):
        Smap.parse(t"not an SMAP")

      . assert(_ == Unset)

      test(m"A real line expands to nothing"):
        smap.let(_.expand(50))

      . assert(_ == Unset)

      test(m"A line beyond every mapping expands to nothing"):
        smap.let(_.expand(200))

      . assert(_ == Unset)

      test(m"A synthetic line recovers its origin, its class and its call site"):
        smap.let(_.expand(121))

      . assert(_ == Smap.Expansion(
          List(Smap.Origin(t"Util.scala", t"globe/Util.scala", 3, t"Util")), 3))

      test(m"A coalesced run maps each of its lines"):
        smap.let(_.expand(122))

      . assert(_ == Smap.Expansion(
          List(Smap.Origin(t"Util.scala", t"globe/Util.scala", 4, t"Util")), 3))

      test(m"Nested inlining expands innermost first, back to a real line"):
        nested.let(_.expand(12))

      . assert:
          _ == Smap.Expansion
                 ( List
                     ( Smap.Origin(t"A.scala", t"A.scala", 3, t"A"),
                       Smap.Origin(t"B.scala", t"B.scala", 3, t"B") ),
                   3 )

      test(m"A chain with no call-site information keeps its origins but no line"):
        val bare =
          List
            ( "SMAP", "Main.scala", "Scala",
              "*S Scala",
              "*F", "+ 1 Main.scala", "Main.scala", "+ 2 Util.scala", "Util.scala",
              "*L", "1#1,120:1", "3#2:121",
              "*E" )
          . map(_.tt).join(t"\n").s

        Smap.parse(Text(bare)).let(_.expand(121))

      . assert(_ == Smap.Expansion(List(Smap.Origin(t"Util.scala", t"Util.scala", 3)), Unset))

    suite(m"SMAP inversion"):
      // Util.scala line 3 inlined at two distinct sites, the second with a two-line increment.
      val multi: Optional[Smap] =
        Smap.parse:
          Text:
            List
              ( "SMAP", "Main.scala", "Scala",
                "*S Scala",
                "*F", "+ 1 Main.scala", "Main.scala", "+ 2 Util.scala", "globe/Util.scala",
                "*L", "1#1,100:1", "3#2:101", "3#2,2:105,2",
                "*E" )
            . map(_.tt).join(t"\n").s

      test(m"An inlined line answers the generated range standing for it"):
        smap.let(_.sites(t"Util.scala", 3))

      . assert(_ == List((121, 122)))

      test(m"Each line of a coalesced run answers its own range"):
        smap.let(_.sites(t"Util.scala", 4))

      . assert(_ == List((122, 123)))

      test(m"A line beyond the inlined run answers nothing"):
        smap.let(_.sites(t"Util.scala", 5).nil)

      . assert(_ == true)

      test(m"The generated file's own lines are not sites"):
        smap.let(_.sites(t"Main.scala", 3).nil)

      . assert(_ == true)

      test(m"A file foreign to the SMAP answers nothing"):
        smap.let(_.sites(t"Nowhere.scala", 3).nil)

      . assert(_ == true)

      test(m"A line inlined at several sites answers every range"):
        multi.let(_.sites(t"Util.scala", 3))

      . assert(_ == List((101, 102), (105, 107)))

      test(m"Nested inlining sites resolve per file"):
        (nested.let(_.sites(t"B.scala", 3)), nested.let(_.sites(t"A.scala", 3)))

      . assert(_ == (List((11, 12)), List((12, 13))))

    suite(m"Rendering inlined frames"):
      val method = StackTrace.Method(t"Main", t"run()")

      val inlined =
        List
          ( StackTrace.Frame.Inlined(t"A.scala", t"A.scala", 3),
            StackTrace.Frame.Inlined(t"B.scala", t"B.scala", 3) )

      val frame = StackTrace.Frame(method, t"Main.scala", 3, false, inlined = inlined)
      val stack = StackTrace(t"scala", t"Exception", Message(t"boom"), List(frame), Unset)

      test(m"An inlined origin is rendered beneath its frame"):
        stack.show.contains(t"↳ inlined from A.scala:3")

      . assert(_ == true)

      test(m"Inlined origins are rendered innermost first"):
        val text = stack.show
        text.s.indexOf("A.scala:3") < text.s.indexOf("B.scala:3")

      . assert(_ == true)

      test(m"A frame with no inline information renders as before"):
        StackTrace(t"scala", t"Exception", Message(t"boom"),
            List(frame.copy(inlined = Nil)), Unset)
        . show.contains(t"inlined")

      . assert(_ == false)

      test(m"A resolved inline origin names its definition ahead of its position"):
        val source = StackTrace.Frame.Source(t"A.scala", t"ThrowerA", t"fail", Kind.Method)
        val origin = StackTrace.Frame.Inlined(t"A.scala", t"A.scala", 3, source)

        StackTrace(t"scala", t"Exception", Message(t"boom"),
            List(frame.copy(inlined = List(origin))), Unset)
        . show.contains(t"↳ inlined from ThrowerA.fail (A.scala:3)")

      . assert(_ == true)

    suite(m"Terminal rendering"):
      import textMetrics.uniformMetric
      import digression.teletypeables.stackTraceTeletype
      import dysasymptotics.linearSize

      def frame(cls: Text, method: Text, file: Text, line: Int): StackTrace.Frame =
        StackTrace.Frame(StackTrace.Method(cls, method), file, line, false)

      val stack =
        StackTrace(t"scala", t"Exception", Message(t"boom"),
            List(frame(t"pkg.ΞTests", t"run()", t"Tests.scala", 42),
                 frame(t"pkg.ΞTests", t"main()", t"Tests.scala", 1234),
                 frame(t"pkg.ΞMain", t"go()", t"Main.scala", 7)),
            Unset)

      // The first line is the message; the rest are frames.
      val lines: List[Text] = stack.teletype.plain.cut(t"\n").skip(1)

      test(m"A location renders contiguously, with no space around the colon"):
        lines.exists(_.contains(t"Tests.scala:42"))

      . assert(_ == true)

      test(m"Successive locations stay aligned on the colon"):
        lines.map(_.s.indexOf(":")).to[Set].size

      . assert(_ == 1)

      test(m"A class, its separator and its method render contiguously"):
        lines.exists(_.contains(t"pkg.Main.go()"))

      . assert(_ == true)

      test(m"Successive methods stay aligned on their separator"):
        // The dot immediately before the method name is the class/method separator.
        lines.map { line => line.s.lastIndexOf(".", line.s.indexOf("()")) }
        . to[Set].size

      . assert(_ == 1)
