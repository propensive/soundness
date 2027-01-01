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
package spectacular

import scala.collection.immutable.Vector

import soundness.*

import errorDiagnostics.emptyDiagnostics

case class Person(name: Text, age: Int)

case class Banishment(city: Text)(using Diagnostics) extends Error(m"banished to $city")

case class Leaf(value: Int)
case class Depth4(leaf: Leaf, tag: Int)
case class Depth3(child: Depth4, tag: Int)
case class Depth2(child: Depth3, tag: Int)
case class Depth1(child: Depth2, tag: Int)
case class Depth0(child: Depth1, tag: Int)

case class Branch(value: Int, kids: List[Branch])

enum Colour:
  case Red, Green, Blue

enum Shape:
  case Circle(radius: Int)
  case Rectangle(width: Int, height: Int)

sealed trait Animal
case class Dog(name: Text) extends Animal
case object Cat extends Animal

// Has no instance, and no text of its own: what stands for it is the JVM's, `spectacular.Underived`
// and an identity hash, which the tests match by its beginning.
class Underived(val x: Int)

case class Holder(item: Underived, count: Int)

object Tests extends Suite("show", m"Spectacular Tests"):
  def run(): Unit =
    suite(m"Debug tests"):
      test(m"serialize boring string"):
        "Hello world!".inspect
      . assert(_ == "\"Hello world!\"")

      test(m"serialize string with newline"):
        "Hello\nworld".inspect
      . assert(_ == "\"Hello\\nworld\"")

      test(m"serialize string with tab"):
        "Hello\tworld".inspect
      . assert(_ == "\"Hello\\tworld\"")

      test(m"serialize string with apostrophe"):
        "Hell' world".inspect
      . assert(_ == "\"Hell\\' world\"")

      test(m"serialize string with quote"):
        "Hello \"world\"".inspect
      . assert(_ == "\"Hello \\\"world\\\"\"")

      test(m"serialize string with backslash"):
        "Hello\\world".inspect
      . assert(_ == "\"Hello\\\\world\"")

      test(m"serialize string with linefeed"):
        "Hello world\r".inspect
      . assert(_ == "\"Hello world\\r\"")

      test(m"serialize string with unicode escapes"):
        "Hello мир".inspect
      . assert(_ == "\"Hello \\u043c\\u0438\\u0440\"")

      test(m"pattern match on Text"):
        var text = "Hello"
        text match
          case "Hello" => true
          case _        => false
      . assert(_ == true)

      test(m"pattern non-match on Text"):
        var text = "Hello"
        text match
          case "World" => true
          case _        => false
      . assert(_ == false)

      test(m"serialize double"):
        3.1.inspect
      . assert(_ == "3.1")

      test(m"serialize float"):
        3.1f.inspect
      . assert(_ == "3.1F")

      test(m"serialize long"):
        3L.inspect
      . assert(_ == "3L")

      test(m"serialize int"):
        3.inspect
      . assert(_ == "3")

      test(m"serialize short"):
        3.toShort.inspect
      . assert(_ == "3.toShort")

      test(m"serialize +infinity"):
        (1.0/0.0).inspect
      . assert(_ == "Double.PositiveInfinity")

      test(m"serialize -infinity"):
        (-1.0/0.0).inspect
      . assert(_ == "Double.NegativeInfinity")

      test(m"serialize NaN"):
        (0.0/0.0).inspect
      . assert(_ == "Double.NaN")

      test(m"serialize float +infinity"):
        (1.0F/0.0F).inspect
      . assert(_ == "Float.PositiveInfinity")

      test(m"serialize float -infinity"):
        (-1.0F/0.0F).inspect
      . assert(_ == "Float.NegativeInfinity")

      test(m"serialize float NaN"):
        (0.0F/0.0F).inspect
      . assert(_ == "Float.NaN")

      test(m"serialize tab char"):
        '\t'.inspect
      . assert(_ == "'\\t'")

      test(m"serialize backslash char"):
        '\\'.inspect
      . assert(_ == "'\\\\'")

      test(m"serialize newline char"):
        '\n'.inspect
      . assert(_ == "'\\n'")

      test(m"serialize backspace char"):
        '\b'.inspect
      . assert(_ == "'\\b'")

      test(m"serialize unicode char"):
        '«'.inspect
      . assert(_ == "'\\u00ab'")

      test(m"serialize apostrophe char"):
        '\''.inspect
      . assert(_ == "'\\''")

      test(m"serialize quote char"):
        '\"'.inspect
      . assert(_ == "'\\\"'")

      test(m"serialize case class"):
        Person("Lear", 80).inspect
      . assert(_ == "Person(name:\"Lear\" ╱ age:80)")

      test(m"serialize tuple"):
        ("Lear", 80).inspect
      . assert(_ == "(\"Lear\" ╱ 80)")

      test(m"serialize named tuple"):
        (name = "Lear", age = 80).inspect
      . assert(_ == "(name:\"Lear\" ╱ age:80)")

      test(m"serialize empty tuple"):
        EmptyTuple.inspect
      . assert(_ == "()")

      test(m"serialize one-element tuple"):
        Tuple1(72).inspect
      . assert(_ == "(72)")

      // The standard library's list is not Soundness's, and without an instance of its own
      // it is derived, as the cells it is made of.
      test(m"serialize a standard-library list"):
        scala.collection.immutable.List(1, 2).inspect
      . assert(_ == "List(1, 2)")

      test(m"serialize a standard-library list of texts"):
        scala.collection.immutable.List("a", "b").map(identity(_)).inspect
      . assert(_ == "List(\"a\", \"b\")")

      test(m"serialize a standard-library cons cell"):
        scala.collection.immutable.::(1, scala.collection.immutable.Nil).inspect
      . assert(_ == "List(1)")

      test(m"serialize the standard library's empty list"):
        scala.collection.immutable.Nil.inspect
      . assert(_ == "List()")

      test(m"serialize named tuple nested in a tuple"):
        ("Lear", (width = 3, height = 4)).inspect
      . assert(_ == "(\"Lear\" ╱ (width:3 ╱ height:4))")

      test(m"serialize tuple nested in a named tuple"):
        (name = "Lear", size = (3, 4)).inspect
      . assert(_ == "(name:\"Lear\" ╱ size:(3 ╱ 4))")

      // Only the *element* carries the marker: the surrounding named tuple still renders, and
      // every other element still reaches its own instance.
      test(m"a named tuple's underivable element falls back on its own"):
        (item = Underived(7), count = 3).inspect
      . assert: text =>
          text.starts("(item:“spectacular.Underived@") && text.ends("” ╱ count:3)")

      test(m"a fully-covered named tuple inspects natively"):
        Inspectable.fallbacks((name = "Lear", age = 80).inspect)
      . assert(_ == Nil)

      // The element types of a value typed as a bare `Tuple` cannot be walked, so the whole
      // value falls back to its `toString`, marked as such.
      test(m"a tuple of unknown shape falls back to toString"):
        val opaqueTuple: Tuple = ("Lear", 80)
        Inspectable.fallbacks(opaqueTuple.inspect)
      . assert(_ == List("“(Lear,80)”"))

      test(m"serialize list of strings"):
        (List("one", "two", "three"): List[Text]).inspect
      . assert(_ == """["one", "two", "three"]""")

      // A chain is never evaluated in order to show it (#2445): inspecting must not block, run
      // an effect, or fail to return for one which has no end. Only what has been evaluated
      // already is shown.
      test(m"a chain which has not been evaluated shows none of its elements"):
        Chain("one", "two").inspect
      . assert(_ == "∿∿∿")

      test(m"inspecting a chain does not evaluate it"):
        val evaluated = java.util.concurrent.atomic.AtomicInteger(0)
        val chain = Chain(1, 2, 3).map { number => evaluated.incrementAndGet() yet number }
        (chain.inspect, evaluated.get)
      . assert(_ == ("∿∿∿", 0))

      test(m"a chain evaluated to its end shows its elements and its end"):
        val chain = Chain("one", "two")
        chain.each { element => () }
        chain.inspect
      . assert(_ == """"one" ⋰ "two" ⋰ ⯁ """)

      test(m"a chain evaluated in part shows only that part"):
        val chain = Chain(1, 2, 3)
        chain.head
        chain.inspect
      . assert(_ == "1 ⋰ ∿∿∿")

      test(m"a long evaluated chain shows its first three elements"):
        val chain = Chain(1, 2, 3, 4, 5)
        chain.each { element => () }
        chain.inspect
      . assert(_ == "1 ⋰ 2 ⋰ 3 ⋰ ..?")

      // A list literal is a `List[element] & Populated`, which must be shown as a list is.
      test(m"a list literal is shown as a list"):
        List(1, 2).inspect
      . assert(_ == "[1, 2]")

      test(m"a list literal of texts shows each as a text"):
        List("one", "two").inspect
      . assert(_ == """["one", "two"]""")

      test(m"a list literal bound to a value is shown as a list"):
        val list = List(1, 2)
        list.inspect
      . assert(_ == "[1, 2]")

      test(m"a list literal within a list is shown as a list"):
        List(List(1), List(2, 3)).inspect
      . assert(_ == "[[1], [2, 3]]")

      test(m"a list literal in a case class is shown as a list"):
        Branch(1, List(Branch(2, Nil))).inspect
      . assert(_ == "Branch(value:1 ╱ kids:[Branch(value:2 ╱ kids:[])])")

      test(m"serialize set of strings"):
        Set("one", "two", "three").inspect
      . assert(_ == """{"one", "two", "three"}""")

      test(m"serialize Array of strings"):
        Inspectable.array[Text].text:
          Universal.cast[scala.Array[Text]]:
            java.util.Arrays
            . copyOf(Universal.cast[scala.Array[AnyRef | Null]](scala.Array("one", "two", "three")), 3)
            . nn
      . assert(_ == """⦋🅻₀"one"∣₁"two"∣₂"three"⦌""")

      test(m"serialize Array of ints"):
        Inspectable.array[Int].text(java.util.Arrays.copyOf(scala.Array(1, 2, 3), 3).nn)
      . assert(_ == """⦋🅸₀1∣₁2∣₂3⦌""")

      test(m"serialize Sequence of shorts"):
        Sequence(1.toShort, 2.toShort, 3.toShort).inspect
      . assert(_ == """⟨ 1.toShort 2.toShort 3.toShort ⟩""")

      test(m"serialize Array of Longs"):
        Inspectable.array[Long].text(java.util.Arrays.copyOf(scala.Array(1L, 2L, 3L), 3).nn)
      . assert(_ == """⦋🅹₀1L∣₁2L∣₂3L⦌""")

      test(m"serialize frozen array of booleans"):
        Array(true, false, true).inspect
      . assert(_ == """🆉⁅₀true╱₁false╱₂true⁆""")

      test(m"serialize frozen array of strings"):
        Array("one", "two", "three").inspect
      . assert(_ == """🅻⁅₀"one"╱₁"two"╱₂"three"⁆""")

    suite(m"Derivation tests"):
      test(m"derive deeply-nested case class graph (issue #666)"):
        Depth0(Depth1(Depth2(Depth3(Depth4(Leaf(5), 4), 3), 2), 1), 0).inspect
      . assert(_ == "Depth0(child:Depth1(child:Depth2(child:Depth3(child:Depth4(leaf:Leaf(value:5) ╱ tag:4) ╱ tag:3) ╱ tag:2) ╱ tag:1) ╱ tag:0)")

      test(m"derive recursive case class via collection field"):
        Branch(1, List(Branch(2, Nil), Branch(3, Nil))).inspect
      . assert(_ == "Branch(value:1 ╱ kids:[Branch(value:2 ╱ kids:[]), Branch(value:3 ╱ kids:[])])")

      test(m"derivable field with underivable leaf falls back on its own"):
        Holder(Underived(7), 3).inspect
      . assert: text =>
          text.starts("Holder(item:“spectacular.Underived@") && text.ends("” ╱ count:3)")

    suite(m"Primitive tests"):
      test(m"serialize boolean true"):
        true.inspect
      . assert(_ == "true")

      test(m"serialize boolean false"):
        false.inspect
      . assert(_ == "false")

      test(m"serialize byte"):
        3.toByte.inspect
      . assert(_ == "3.toByte")

      test(m"serialize unit"):
        ().inspect
      . assert(_ == "()")

      test(m"serialize BigInt"):
        BigInt(42).inspect
      . assert(_ == "BigInt(42)")

      test(m"serialize BigDecimal"):
        BigDecimal("1.5").inspect
      . assert(_ == "BigDecimal(1.5)")

      test(m"serialize int"):
        42.inspect
      . assert(_ == "42")

      // `Self` is invariant, so an instance written against the bare type would not match a
      // singleton literal type, and the value would fall through to the `“…”` toString case.
      test(m"inspect a value typed as an integer literal"):
        val three: 3 = 3
        three.inspect
      . assert(_ == "3")

      test(m"inspect a value typed as a character literal"):
        val char: 'x' = 'x'
        char.inspect
      . assert(_ == "'x'")

      test(m"inspect a value typed as a boolean literal"):
        val yes: true = true
        yes.inspect
      . assert(_ == "true")

    suite(m"Sized numeric tests"):
      test(m"inspect an unsigned byte"):
        U8(200.toByte.bits).inspect
      . assert(_ == "200ᵘ⁸")

      test(m"inspect an unsigned 16-bit integer"):
        U16(40000.toShort.bits).inspect
      . assert(_ == "40000ᵘ¹⁶")

      test(m"inspect an unsigned 32-bit integer"):
        U32(7.bits).inspect
      . assert(_ == "7ᵘ³²")

      test(m"inspect an unsigned 64-bit integer"):
        U64(7L.bits).inspect
      . assert(_ == "7ᵘ⁶⁴")

      test(m"inspect a signed 32-bit integer"):
        S32((-7).bits).inspect
      . assert(_ == "-7ˢ³²")

      test(m"inspect a signed 64-bit integer"):
        S64((-7L).bits).inspect
      . assert(_ == "-7ˢ⁶⁴")

      test(m"inspect an 8-bit bitmap"):
        47.toByte.bits.inspect
      . assert(_ == "2Fᵇ⁸")

      test(m"inspect a 32-bit bitmap"):
        255.bits.inspect
      . assert(_ == "000000FFᵇ³²")

      test(m"inspect a 64-bit bitmap"):
        (-1L).bits.inspect
      . assert(_ == "FFFFFFFFFFFFFFFFᵇ⁶⁴")

      test(m"inspect a 64-bit floating-point number"):
        F64(3.5).inspect
      . assert(_ == "3.5ᶠ⁶⁴")

      test(m"inspect a floating-point infinity"):
        F64(Double.PositiveInfinity).inspect
      . assert(_ == "∞ᶠ⁶⁴")

    suite(m"Quantity and message tests"):
      test(m"inspect a byte count"):
        Memory(4194304L).inspect
      . assert(_ == "4194304B")

      test(m"inspect a digit"):
        Digit(7).inspect
      . assert(_ == "｢7ᵈᵍ｣")

      test(m"inspect a message"):
        m"the file was not found".inspect
      . assert(_ == "m\"the file was not found\"")

    // A missing instance never fails to compile, so coverage can only be held in place by
    // asserting on the renderings themselves. Each of these lists the types a library owns;
    // a failure names the renderings which fell back rather than merely reporting a count.
    suite(m"Native-rendering coverage"):
      test(m"the types spectacular renders itself all inspect natively"):
        Inspectable.fallbacks
         ( "text".inspect,
           'x'.inspect,
           42.inspect,
           42L.inspect,
           42.toByte.inspect,
           42.toShort.inspect,
           3.1.inspect,
           3.1f.inspect,
           true.inspect,
           ().inspect,
           BigInt(42).inspect,
           BigDecimal("1.5").inspect,
           Unset.inspect,
           Memory(1024L).inspect,
           m"a message".inspect,
           Ordinal.zerary(0).inspect,
           Interval().inspect,
           Span.empty.inspect,
           Person("Lear", 80).inspect,
           Colour.Red.inspect,
           Shape.Circle(5).inspect )
      . assert(_ == Nil)

      test(m"the sized numeric types all inspect natively"):
        Inspectable.fallbacks
         ( U8(200.toByte.bits).inspect,
           U16(40000.toShort.bits).inspect,
           U32(7.bits).inspect,
           U64(7L.bits).inspect,
           S8((-7).toByte.bits).inspect,
           S16((-7).toShort.bits).inspect,
           S32((-7).bits).inspect,
           S64((-7L).bits).inspect,
           47.toByte.bits.inspect,
           47.toShort.bits.inspect,
           255.bits.inspect,
           (-1L).bits.inspect,
           F32(3.5f).inspect,
           F64(3.5).inspect,
           Q32(3, 4).inspect,
           Q64(3L, 4L).inspect,
           Decimal(314L, 2).inspect )
      . assert(_ == Nil)

      test(m"the collection types all inspect natively"):
        Inspectable.fallbacks
         ( (List(1, 2): List[Int]).inspect,
           Set(1, 2).inspect,
           Map(1 -> 2).inspect,
           Ledger(1 -> 2).inspect,
           Sequence(1, 2).inspect )
      . assert(_ == Nil)

      // The counterpart: a type with no instance must be *reported*, or the assertions above
      // would pass vacuously.
      test(m"a type with no instance is reported as a fallback"):
        Inspectable.fallbacks(Underived(7).inspect)
      . assert(_.map(_.starts("“spectacular.Underived@")) == List(true))

    suite(m"Position tests"):
      test(m"inspect the first ordinal"):
        Ordinal.zerary(0).inspect
      . assert(_ == "1ˢᵗ")

      test(m"inspect the third ordinal"):
        Ordinal.zerary(2).inspect
      . assert(_ == "3ʳᵈ")

      test(m"inspect a teens ordinal"):
        Ordinal.zerary(10).inspect
      . assert(_ == "11ᵗʰ")

      test(m"inspect the twenty-first ordinal"):
        Ordinal.zerary(20).inspect
      . assert(_ == "21ˢᵗ")

      test(m"inspect an interval"):
        (Ordinal.zerary(0) thru Ordinal.zerary(4)).inspect
      . assert(_ == "1ˢᵗ‥5ᵗʰ")

      test(m"inspect an empty interval"):
        Interval().inspect
      . assert(_ == "∅")

      test(m"inspect an empty span"):
        Span.empty.inspect
      . assert(_ == "⟪∅⟫")

      test(m"inspect an offset span"):
        Span.offset(Ordinal.zerary(3), 5).inspect
      . assert(_ == "⟪@4+5⟫")

      test(m"inspect a line span"):
        Span.line(Ordinal.zerary(3), Ordinal.zerary(7), 5).inspect
      . assert(_ == "⟪4:8+5⟫")

      test(m"inspect a whole-lines span"):
        Span.lines(Ordinal.zerary(3), 5).inspect
      . assert(_ == "⟪4‥8⟫")

      test(m"inspect an area span"):
        Span.area(Ordinal.zerary(3), Ordinal.zerary(7), Ordinal.zerary(5), Ordinal.zerary(1))
        . inspect
      . assert(_ == "⟪4:8‥6:2⟫")

    suite(m"Collection tests"):
      test(m"serialize map"):
        Map(1 -> 2, 3 -> 4).inspect
      . assert(_ == "{1 → 2, 3 → 4}")

      test(m"serialize map with string values"):
        Map("a" -> 1).inspect
      . assert(_ == """{"a" → 1}""")

      test(m"serialize empty map"):
        Map[Int, Int]().inspect
      . assert(_ == "{}")

      test(m"serialize set of ints (no spurious optional wrapping)"):
        Set(1).inspect
      . assert(_ == "{1}")

      test(m"serialize map of ints (no spurious optional wrapping)"):
        Map(1 -> 2).inspect
      . assert(_ == "{1 → 2}")

      // Bracketed differently from a `Map`, whose entries have no significant order.
      test(m"serialize ledger"):
        Ledger(1 -> 2, 3 -> 4).inspect
      . assert(_ == "⟦1 → 2, 3 → 4⟧")

      test(m"a ledger keeps its insertion order"):
        Ledger(3 -> 4, 1 -> 2).inspect
      . assert(_ == "⟦3 → 4, 1 → 2⟧")

      // Raw `Vector` is not a `Sequence` (which is opaque) and matches no curated instance, so
      // it falls back to the quoted `toString` rendering; `Sequence` renders as `⟨ 1 2 3 ⟩`.
      test(m"serialize vector"):
        Vector(1, 2, 3).inspect
      . assert(_ == "“Vector(1, 2, 3)”")

      test(m"serialize sequence"):
        Sequence(1, 2, 3).inspect
      . assert(_ == "⟨ 1 2 3 ⟩")

      test(m"serialize empty list"):
        List[Int]().inspect
      . assert(_ == "[]")

      test(m"serialize option some"):
        (Some(3): Option[Int]).inspect
      . assert(_ == "Some(3)")

      test(m"serialize option none"):
        (None: Option[Int]).inspect
      . assert(_ == "None")

      test(m"serialize nested options in list"):
        (List(Some(1), None): List[Option[Int]]).inspect
      . assert(_ == "[Some(1), None]")

    suite(m"Attempt tests"):
      test(m"a successful attempt shows its value"):
        (Attempt.Success(3): Attempt[Int, Banishment]).inspect
      . assert(_ == "Success(3)")

      // An error has no rendering of its own yet, so the comparison is with whatever it has.
      test(m"a failed attempt shows its error"):
        (Attempt.Failure(Banishment("Mantua")): Attempt[Int, Banishment]).inspect
      . assert(_ == t"Failure(${Banishment("Mantua").inspect})")

      test(m"the result of `attempt` can be inspected"):
        attempt[Banishment](abort(Banishment("Mantua")) yet 3).inspect
      . assert(_ == t"Failure(${Banishment("Mantua").inspect})")

      test(m"a successful `attempt` can be inspected"):
        attempt[Banishment]("Verona").inspect
      . assert(_ == "Success(\"Verona\")")

      test(m"an attempt's rendering borrows nothing"):
        Inspectable.fallbacks((Attempt.Success(3): Attempt[Int, Banishment]).inspect)
      . assert(_ == Nil)

    suite(m"Optional tests"):
      test(m"serialize set optional"):
        (5: Optional[Int]).inspect
      . assert(_ == "｢5｣")

      test(m"serialize unset optional"):
        (Unset: Optional[Int]).inspect
      . assert(_ == "○")

      test(m"serialize bare Unset"):
        Unset.inspect
      . assert(_ == "○")

    suite(m"Sum-type derivation tests"):
      test(m"derive sealed trait product case"):
        (Dog("Tray"): Animal).inspect
      . assert(_ == """Dog(name:"Tray")""")

      test(m"derive sealed trait case object (no trailing parens)"):
        (Cat: Animal).inspect
      . assert(_ == "Cat")

      test(m"derive case object directly"):
        Cat.inspect
      . assert(_ == "Cat")

      test(m"inspect simple enum case"):
        Colour.Red.inspect
      . assert(_ == "Red")

      test(m"inspect parameterised enum case"):
        (Shape.Circle(5): Shape).inspect
      . assert(_ == "Circle(radius:5)")

    suite(m"Show tests"):
      test(m"Show a string"):
        "Hello world".show
      . assert(_ == "Hello world")

      test(m"Show an Int"):
        43.show
      . assert(_ == "43")

      test(m"Show yes/no booleans"):
        import affirmations.yesNoAffirmation
        t"${true} ${false}"
      . assert(_ == "yes no")

      test(m"Show true/false booleans"):
        import affirmations.trueFalseAffirmation
        t"${true} ${false}"
      . assert(_ == "true false")

      test(m"Show on/off booleans"):
        import affirmations.onOffAffirmation
        t"${true} ${false}"
      . assert(_ == "on off")

      test(m"Show 1/0 booleans"):
        import affirmations.oneZeroAffirmation
        t"${true} ${false}"
      . assert(_ == "1 0")

      test(m"Show a stable Boolean by the singleton type of its value"):
        import affirmations.yesNoAffirmation
        val married: Boolean = true
        summon[married.type is Showable].text(married)
      . assert(_ == "yes")

      test(m"A Boolean with no Affirmation in scope is told which import it lacks"):
        demilitarize:
          val married: Boolean = true
          t"$married"
        . map(_.message)
      . assert(_ == List("a Boolean is shown in the words of an Affirmation, and none is in scope; import one from affirmations, such as affirmations.trueFalseAffirmation"))

      test(m"A value which is not Showable is named by its type, not by its singleton"):
        demilitarize:
          class Dagger()
          val dagger: Dagger = Dagger()
          t"$dagger"
        . map(_.message)
      . assert(_ == List("a value of Dagger is not Showable"))

      // Inspection borrows the `Showable` rendering only as a last resort, and marks it as
      // borrowed: a human-facing form is not a debug form.
      test(m"Show a locally-declared showable"):
        given Exception is Showable = e => txt"<exception>"
        Exception("error message").inspect
      . assert(_ == "⸢<exception>⸣")
