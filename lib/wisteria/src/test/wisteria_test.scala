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
package wisteria

import scala.{compiletime, math}

import soundness.*

import scala.language.dynamics
import proscenium.dysasymptotics.linearSize

object Tests extends Suite("derivation", m"Wisteria tests"):

  // ===== Typeclass: Presentation =====

  trait Presentation[value]:
    def present(value: value): Text

  object Presentation extends Derivation[Presentation]:
    given Presentation[Text] = identity(_)
    given Presentation[Double] = Text(_)
    given Presentation[Boolean] = boolean => if boolean then t"yes" else t"no"
    given Presentation[Int] = _.show

    inline def conjunction[derivation <: Product: ProductReflection]: Presentation[derivation] = value =>
      inline if singleton[derivation] then typeName[derivation] else
        val prefix = inline if tuple[derivation] then t"" else typeName[derivation]
        fields(value):
          [field] => field => s"$index:$label=${contextual.present(field)}".tt
        .join(t"$prefix(", t", ", t")")

    inline def disjunction[derivation: SumReflection]: Presentation[derivation] = value =>
      variant(value):
        [variant <: derivation] =>
          variant => (typeName[derivation].s+"."+contextual.present(variant)).tt

  extension [value](value: value)
    def present(using presentation: Presentation[value]): Text = presentation.present(value)

  // ===== Typeclass: Readable =====

  trait Readable[value]:
    def read(text: Text): value

  object Readable extends Derivation[Readable]:
    given text: Readable[Text] = identity(_)
    given int: Readable[Int] = _.s.toInt
    given boolean: Readable[Boolean] = _ == t"yes"

    inline def conjunction[derivation <: Product: ProductReflection]: Readable[derivation] = text =>
      Array.unsafeFrozen(text.s.split(",").nn).to[List].map(_.nn).pipe:
        array =>
          build[derivation]:
            [field] =>
              readable =>
                if index < array.size then readable.read(array.stdlib(index).tt) else default.or(???)

    inline def disjunction[derivation: SumReflection]: Readable[derivation] = text =>
      Array.unsafeFrozen(text.s.split(":").nn).to[List].map(_.nn.tt).absolve match
        case List(variant, text2) =>
          // Seal the variant-dispatch tactic inside the instance (the austronesian/jacinta
          // pattern): without it the derived instance captures the enclosing scope's
          // `Tactic[Variant.Error]` given and is itself a capability.
          provide[Tactic[Variant.Error]]:
            delegate[derivation](variant):
              [variant <: derivation] =>
                context => context.read(text2)

  extension (text: Text)
    def read[value](using readable: Readable[value]): value = readable.read(text)

  // ===== Typeclass: Eq =====

  trait Eq[value]:
    def equal(left: value, right: value): Boolean

  object Eq extends Derivation[Eq]:
    given int: Eq[Int] = _ == _
    given text: Eq[Text] = _.s.toLowerCase == _.s.toLowerCase
    given boolean: Eq[Boolean] = _ == _
    given double: Eq[Double] = (left, right) => math.abs(left - right) < 0.1

    inline def conjunction[derivation <: Product: ProductReflection]: Eq[derivation] =
      (left, right) =>
        contexts[derivation]():
          [field] => typeclass =>
            val extract: derivation => field = dereference
            typeclass.equal(extract(left), extract(right))
        . all { boolean => boolean }

    inline def disjunction[derivation: SumReflection]: Eq[derivation] =
      (left, right) =>
        variant(left):
          [variant <: derivation] => leftValue =>
            complement(right).lay(false): rightValue => contextual.equal(leftValue, rightValue)

  // ===== Typeclass: Parser =====

  trait Parser[value]:
    def parse(s: String): Option[value]

  object Parser extends ProductDerivation[Parser]:
    given Parser[Int]:
      def parse(s: String): Option[Int] = s.toIntOption

    given Parser[Boolean] with
      def parse(s: String): Option[Boolean] = s.toBooleanOption

    inline def conjunction[derivation <: Product: ProductReflection]: Parser[derivation] = input =>
      Array.unsafeFrozen(input.split(',')).pipe: inputArr =>
        construct[Option, derivation](
          [in, out] => _.flatMap,
          [monadic] => Some(_),
          [field] => context =>
            // The confined read cannot narrow inside this inline lambda (its `Applicable`
            // evidence is left unresolved), so the bounds check stays explicit.
            if index < inputArr.length then context.parse(inputArr.stdlib(index))
            else None
        )

  // ===== Typeclass: Show =====

  trait Show[-T]:
    def show(value: T): String

  object Show extends Derivation[Show]:
    inline def conjunction[derivation <: Product: ProductReflection]: Show[derivation] = value =>
      typeName[derivation].s

    inline def disjunction[derivation: SumReflection]: Show[derivation] = value =>
      inline if choice[derivation] then
        variant(value):
          [variant <: derivation] =>
            arm => typeName[derivation].s+"."+contextual.show(arm)
      else
        compiletime.error("cannot derive Show for adt")

  // ===== Typeclass: Producer =====

  trait Producer[value]:
    def produce(s: String): Option[value]

  object Producer extends Derivation[Producer]:
    inline def conjunction[derivation <: Product: ProductReflection]: Producer[derivation] =
      compiletime.error("not a product choice")

    inline def disjunction[derivation: SumReflection]: Producer[derivation] = input =>
      inline if choice[derivation] then Some(singleton[derivation](input))
      else compiletime.error("not a choice")

  // ===== Typeclass: SumOnly =====

  trait SumOnly[Type]:
    def applyTo(value: Type): Unit

  object SumOnly extends SumDerivation[SumOnly]:
    given SumOnly[SumOnlyEnum.Alpha] = alpha => ()
    given SumOnly[SumOnlyEnum.Beta] = beta => ()

    inline def disjunction[derivation: SumReflection]: SumOnly[derivation] =
      value => variant(value):
        [variant <: derivation] => value =>
          contextual.applyTo(value)

  // ===== Typeclass: Labels — exercises `contexts` (product) and `variantLabels` (sum) =====

  trait Labels[value]:
    def labels: List[Text]

  object Labels extends Derivation[Labels]:
    class Impl[derivation](val labels: List[Text]) extends Labels[derivation]

    inline def conjunction[derivation <: Product: ProductReflection]: Labels[derivation] =
      Impl(wisteria.internal.fieldLabelList[derivation])

    inline def disjunction[derivation: SumReflection]: Labels[derivation] =
      Impl(wisteria.internal.variantLabelList[derivation])

  // ===== Data types =====

  enum Month:
    case Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec

  sealed trait Temporal
  case class Date(day: Int, month: Month, year: Int) extends Temporal
  case class Time(hour: Int, minute: Int, second: Int) extends Temporal derives Discernible

  enum Tree derives Presentation, Eq:
    case Leaf
    case Branch(value: Int, left: Tree, right: Tree)

  case class Person(name: Text = t"Lear", age: Int = 80, male: Boolean = true) derives Discernible
  case class User(person: Person, email: Text = t"lear@example.com")

  enum SumOnlyEnum:
    case Alpha(n: Int)
    case Beta(n: String)

  case class ParserTestCaseClass(intValue: Int, booleanValue: Boolean) derives Discernible

  enum Adt:
    case First
    case Second(a: Boolean)

  case class Empty()
  case class Wrap(n: Int)

  case object Solo

  sealed trait Shape
  case class Circle(radius: Int) extends Shape
  case class Square(side: Int) extends Shape

  // ===== Specific overrides =====

  trait Codec:
    type Self
    type Form

  type Json
  type CodecJson = [self] =>> self is Codec in Json

  case class Fencer(name: Text, age: Int)
  case class Duel(challenger: Fencer, opponent: Fencer)

  sealed trait Contact
  case class Email(address: Text) extends Contact
  case class Phone(number: Text) extends Contact
  case class Account(holder: Text, contact: Contact)

  // A Self-based typeclass with product + sum derivation, to observe overrides end-to-end.
  // A `Specific` given which is a member of an object: the compiler keeps the definition of a
  // local given, and not of a member, so the derivation cannot read its paths as it compiles.
  object MemberLeaf:
    val shout: Text is Display = _.upper

    given (Duel is Specific over Display) =
      specifically:
        case root.opponent.name() => shout

    def displayed(duel: Duel): Text = Display.derived[Duel].display(duel)

  object MemberSpines:
    val shout: Text is Display = _.upper
    val doubled: Int is Display = number => (number*2).show

    given (Duel is Specific over Display) =
      specifically:
        case root.challenger.name() => shout
        case root.opponent.age()    => doubled

    def displayed(duel: Duel): Text = Display.derived[Duel].display(duel)

  object MemberWhole:
    val terse: Fencer is Display = fencer => t"<${fencer.name}>"

    given (Duel is Specific over Display) =
      specifically:
        case root.opponent() => terse

    def displayed(duel: Duel): Text = Display.derived[Duel].display(duel)

  // The type of the field has an instance of its own, so the derivation does not go into it, and
  // an override meant for a field within it cannot be applied.
  object MemberBeneath:
    val shout: Text is Display = _.upper
    given fencer: (Fencer is Display) = fencer => t"E(${fencer.name})"

    given (Duel is Specific over Display) =
      specifically:
        case root.opponent.name() => shout

    def displayed(duel: Duel): Text = Display.derived[Duel].display(duel)

  trait Display:
    type Self
    def display(value: Self): Text

  object Display extends Derivable[Display]:
    given (Text is Display) = identity(_)
    given (Int is Display) = _.show

    inline def conjunction[derivation <: Product: ProductReflection]: derivation is Display = value =>
      fields(value):
        [field] => field => contextual.display(field)
      .join(t",")

    inline def disjunction[derivation: SumReflection]: derivation is Display = value =>
      variant(value):
        [variant <: derivation] => variant => contextual.display(variant)

  extension [value](value: value)
    def display(using display: value is Display): Text = display.display(value)

  // A typeclass resolved, like the codecs, through a fallback given which chooses by `summonFrom`
  // and stops, by `underivable`, at a type it can do nothing with.
  trait Outline:
    type Self
    def outline(value: Self): Text

  object Outline extends Outline2:
    given text: Text is Outline = identity(_)

    given list: [element] => (outline: element is Outline) => List[element] is Outline =
      _.map(outline.outline(_)).join(t"[", t" ", t"]")

    object Derivation extends Derivable[Outline]:
      inline def conjunction[derivation <: Product: ProductReflection]: derivation is Outline =
        value =>
          fields(value):
            [field] => field => contextual.outline(field)
          .join(t",")

      inline def disjunction[derivation: SumReflection]: derivation is Outline = value =>
        variant(value):
          [variant <: derivation] => variant => contextual.outline(variant)

  trait Outline2:
    inline given fallback: [value] => value is Outline = compiletime.summonFrom:
      case given Reflection[`value`] => Outline.Derivation.derived[value]
      case _                         => wisteria.internal.underivable[value is Outline]("or so")

  class Opaque
  case class Casket(metal: Text, contents: Opaque)
  case class Suitor(name: Text, choice: Casket)
  case class Lottery(caskets: List[Opaque])
  sealed trait Bond
  case class Flesh(pound: Opaque) extends Bond
  case class Ducats(sum: Text) extends Bond

  // A covariant list in the manner of the standard library's, whose cell names its own type
  // parameter in a field with `@uncheckedVariance`.
  sealed trait Trail[+element]

  case class Step[+element]
    ( head: element, next: Trail[element @scala.annotation.unchecked.uncheckedVariance] )
  extends Trail[element]

  case object Halt extends Trail[Nothing]

  // ===== Tests =====

  def run(): Unit =
    // A non-capturing tactic: `throwUnsafely` captures the universal `canThrowAny`, and that
    // capture flows into every derived instance summoned under it, making the derivation itself
    // a capability. `uncheckedErrors` throws identically (the tests still observe Variant.Error)
    // but captures nothing.
    erased given uncheckedVariantError: Variant.Error is Unchecked =
      new Unchecked { type Self = Variant.Error }

    given Tactic[Variant.Error] = strategies.uncheckedErrors

    suite(m"Product derivation"):
      test(m"Parse a product via construct"):
        Parser.derived[ParserTestCaseClass].parse("42,true")
      . assert(_ == Some(ParserTestCaseClass(42, true)))

      test(m"Failed parse returns None via construct"):
        Parser.derived[ParserTestCaseClass].parse("notanint,true")
      . assert(_ == None)

      test(m"Present a product with default arguments"):
        Person().present
      . assert(_ == t"Person(0:name=Lear, 1:age=80, 2:male=yes)")

      test(m"Present a nested product"):
        User(person = Person()).present
      . assert(_ == t"User(0:person=Person(0:name=Lear, 1:age=80, 2:male=yes), 1:email=lear@example.com)")

      test(m"Present an empty product"):
        Empty().present
      . assert(_ == t"Empty()")

      test(m"Present a single-field product"):
        Wrap(7).present
      . assert(_ == t"Wrap(0:n=7)")

      test(m"Present a tuple"):
        val pair: (Int, Text) = (5, t"hi")
        pair.present
      . assert(_ == t"(0:_1=5, 1:_2=hi)")

      test(m"Read a product by comma-separated text"):
        t"kent,48,yes".read[Person]
      . assert(_ == Person(t"kent", 48, true))

      test(m"Read a product falling back to defaults for missing tail"):
        t"kent".read[Person]
      . assert(_ == Person(t"kent"))

      test(m"Read a product partially with defaults"):
        t"kent,42".read[Person]
      . assert(_ == Person(t"kent", 42, true))

      test(m"Compare equal products"):
        Eq.derived[Person].equal(Person(), Person())
      . assert(_ == true)

      test(m"Compare unequal products"):
        Eq.derived[Person].equal(Person(t"kent"), Person(t"edgar"))
      . assert(_ == false)

      test(m"Equality is case-insensitive (per Eq[Text] given)"):
        Eq.derived[Person].equal(Person(t"KENT"), Person(t"kent"))
      . assert(_ == true)

      test(m"Equality of two empty products"):
        Eq.derived[Empty].equal(Empty(), Empty())
      . assert(_ == true)

      test(m"Equality of single-field products"):
        Eq.derived[Wrap].equal(Wrap(7), Wrap(7))
      . assert(_ == true)

      test(m"Equality of single-field products differs"):
        Eq.derived[Wrap].equal(Wrap(7), Wrap(8))
      . assert(_ == false)

    suite(m"Sum derivation"):
      test(m"Present a singleton variant"):
        val tree: Tree = Tree.Leaf
        tree.present
      . assert(_ == t"Tree.Leaf")

      test(m"Present a recursive product variant"):
        val tree: Tree = Tree.Branch(1, Tree.Leaf, Tree.Leaf)
        tree.present
      . assert(_ == t"Tree.Branch(0:value=1, 1:left=Tree.Leaf, 2:right=Tree.Leaf)")

      test(m"Present a deeply-nested recursive value"):
        val tree: Tree = Tree.Branch(1, Tree.Branch(2, Tree.Leaf, Tree.Leaf), Tree.Leaf)
        tree.present
      . assert(_ == t"Tree.Branch(0:value=1, 1:left=Tree.Branch(0:value=2, 1:left=Tree.Leaf, 2:right=Tree.Leaf), 2:right=Tree.Leaf)")

      test(m"Read a product with multiple Int fields"):
        Readable.derived[Time].read(t"1,30,45")
      . assert(_ == Time(1, 30, 45))

      test(m"Equal sum variants compare equal"):
        val left: Shape = Circle(3)
        val right: Shape = Circle(3)
        Eq.derived[Shape].equal(left, right)
      . assert(_ == true)

      test(m"Different sum variants compare unequal"):
        val left: Shape = Circle(3)
        val right: Shape = Square(3)
        Eq.derived[Shape].equal(left, right)
      . assert(_ == false)

      test(m"Equal recursive trees compare equal"):
        val left: Tree = Tree.Branch(1, Tree.Leaf, Tree.Leaf)
        val right: Tree = Tree.Branch(1, Tree.Leaf, Tree.Leaf)
        Eq.derived[Tree].equal(left, right)
      . assert(_ == true)

      test(m"Different recursive trees compare unequal"):
        val left: Tree = Tree.Branch(1, Tree.Leaf, Tree.Leaf)
        val right: Tree = Tree.Branch(2, Tree.Leaf, Tree.Leaf)
        Eq.derived[Tree].equal(left, right)
      . assert(_ == false)

      test(m"Tree.Leaf and Tree.Branch are unequal"):
        val left: Tree = Tree.Leaf
        val right: Tree = Tree.Branch(1, Tree.Leaf, Tree.Leaf)
        Eq.derived[Tree].equal(left, right)
      . assert(_ == false)

      test(m"Variant.Error is raised for unknown variant tag"):
        sealed trait Wrapped
        case class WrappedInt(value: Int) extends Wrapped
        case class WrappedBool(value: Boolean) extends Wrapped

        try
          Readable.derived[Wrapped].read(t"Unknown:42")
          t""
        catch case error: Variant.Error => error.inputLabel
      . assert(_ == t"Unknown")

      test(m"Variant.Error reports the parent sum type"):
        sealed trait Wrapped
        case class WrappedInt(value: Int) extends Wrapped
        case class WrappedBool(value: Boolean) extends Wrapped

        try
          Readable.derived[Wrapped].read(t"Unknown:42")
          t""
        catch case error: Variant.Error => error.sum
      . assert(_ == t"Wrapped")

      test(m"Variant.Error lists the valid variants"):
        sealed trait Wrapped
        case class WrappedInt(value: Int) extends Wrapped
        case class WrappedBool(value: Boolean) extends Wrapped

        try
          Readable.derived[Wrapped].read(t"Unknown:42")
          List.empty[Text]
        catch case error: Variant.Error => error.validVariants
      . assert(_ == List(t"WrappedInt", t"WrappedBool"))

      test(m"SumOnly applies to a manually-given variant"):
        val sumOnly = summon[SumOnly[SumOnlyEnum]]
        sumOnly.applyTo(SumOnlyEnum.Alpha(42))
        sumOnly.applyTo(SumOnlyEnum.Beta("hi"))
      . assert()

    suite(m"Field labels and variant labels"):
      test(m"Labels for a multi-field product"):
        Labels.derived[Person].labels
      . assert(_ == List(t"name", t"age", t"male"))

      test(m"Labels for a nested product"):
        Labels.derived[User].labels
      . assert(_ == List(t"person", t"email"))

      test(m"Labels for an empty product"):
        Labels.derived[Empty].labels
      . assert(_ == Nil)

      test(m"Labels for a single-field product"):
        Labels.derived[Wrap].labels
      . assert(_ == List(t"n"))

      test(m"Labels for a sum type"):
        Labels.derived[Temporal].labels
      . assert(_ == List(t"Date", t"Time"))

      test(m"Labels for a sealed trait hierarchy"):
        Labels.derived[Shape].labels
      . assert(_ == List(t"Circle", t"Square"))

    suite(m"Arithmetic derivation"):
      case class Pair(name: Text, age: Int) derives Discernible
      case class Pt(x: Int, y: Int) derives Discernible

      test(m"Addable composes products field-wise"):
        import arithmetic.addable
        Pair(t"Rosen", 10) + Pair(t"crantz", 15)
      . assert(_ == Pair(t"Rosencrantz", 25))

      test(m"Subtractable composes products field-wise"):
        import arithmetic.subtractable
        Pt(10, 7) - Pt(3, 4)
      . assert(_ == Pt(7, 3))

      test(m"Multiplicable composes products field-wise"):
        import arithmetic.multiplicable
        Pt(3, 4) * Pt(5, 6)
      . assert(_ == Pt(15, 24))

      test(m"Divisible composes products field-wise"):
        import arithmetic.divisible
        Pt(20, 18) / Pt(5, 3)
      . assert(_ == Pt(4, 6))

    suite(m"Compile-time errors"):
      test(m"Show fails on a non-choice ADT"):
        demilitarize:
          Show.derived[Adt]
      . assert(!_.nil)

      test(m"Producer fails on a non-choice ADT"):
        demilitarize:
          Producer.derived[Adt]
      . assert(!_.nil)

      test(m"Producer fails on a regular product"):
        demilitarize:
          Producer.derived[ParserTestCaseClass]
      . assert(!_.nil)

      test(m"Derivation fails when no Mirror is available"):
        demilitarize:
          trait NotADataType
          Eq.derived[NotADataType]
      . assert(!_.nil)

      test(m"Derivation fails when a field's typeclass is missing"):
        demilitarize:
          case class HasUnknown(unknown: java.io.File)
          Eq.derived[HasUnknown]
      . assert(!_.nil)

      val reason = t"`Opaque` is not a case class, an enum or a sealed trait; or so"

      def wanted(site: Text): Text =
        t"the $site needs a `Tests.Outline` instance for `Opaque`, but none could be "
        + t"found or derived: $reason"

      test(m"An underivable field is named, with its type and its owner"):
        demilitarize:
          summon[Casket is Outline]
        . map(_.message)
      . assert(_ == List(wanted(t"field `contents` of `Casket`")))

      test(m"An underivable field of a nested product is named in that product"):
        demilitarize:
          summon[Suitor is Outline]
        . map(_.message)
      . assert(_ == List(wanted(t"field `contents` of `Casket`")))

      test(m"An underivable element of a collection is named by its field"):
        demilitarize:
          summon[Lottery is Outline]
        . map(_.message)
      . assert(_ == List(wanted(t"field `caskets` of `Lottery`")))

      test(m"An underivable field of a variant is named in the variant"):
        demilitarize:
          summon[Bond is Outline]
        . map(_.message)
      . assert(_ == List(wanted(t"field `pound` of `Flesh`")))

      test(m"An underivable type wanted directly names no field"):
        demilitarize:
          summon[Opaque is Outline]
        . map(_.message)
      . assert:
          _ == List(t"no `Tests.Outline` instance for `Opaque` could be found or "+
              t"derived: $reason")

      test(m"A derivable product with a fallback given still derives"):
        summon[Ducats is Outline].outline(Ducats(t"three thousand"))
      . assert(_ == t"three thousand")

      test(m"Derivation fails on an unsupported parameter type"):
        demilitarize:
          case class Bag(items: List[java.io.File])
          Readable.derived[Bag]
      . assert(!_.nil)

    suite(m"Specific override detection"):
      val nameCodec: Text is Codec in Json = new Codec:
        type Self = Text
        type Form = Json

      val ageCodec: Int is Codec in Json = new Codec:
        type Self = Int
        type Form = Json

      test(m"No Specific in scope yields no override paths"):
        wisteria.internal.overridePaths[CodecJson, Duel]
      . assert(_ == Nil)

      test(m"A Specific in scope yields its override paths"):
        given (Duel is Specific over (Codec in Json)) =
          specifically:
            case root.opponent.name()  => nameCodec
            case root.challenger.age() => ageCodec

        wisteria.internal.overridePaths[CodecJson, Duel].to[Set]
      . assert(_ == Set(t"opponent.name", t"challenger.age"))

      test(m"A Specific for a different typeclass is ignored"):
        given (Duel is Specific over (Codec in Json)) =
          specifically:
            case root.opponent.name() => nameCodec

        wisteria.internal.overridePaths[Eq, Duel]
      . assert(_ == Nil)

    suite(m"A field with an unchecked variance"):
      val trail: Trail[Int] = Step(1, Step(2, Halt))

      test(m"A sum whose variant refers to it through `@uncheckedVariance` is derived"):
        Display.derived[Trail[Int]].display(trail)
      . assert(_ == t"1,2,")

      test(m"A variant is derived once where its own field reaches it again"):
        Display.derived[Step[Int]].display(Step(1, Step(2, Halt)))
      . assert(_ == t"1,2,")

    suite(m"Specific override in derivation"):
      val duel = Duel(Fencer(t"laertes", 25), Fencer(t"hamlet", 30))
      val shout: Text is Display = _.upper
      val doubled: Int is Display = n => (n*2).show

      test(m"Without a Specific, all fields use default instances"):
        Display.derived[Duel].display(duel)
      . assert(_ == t"laertes,25,hamlet,30")

      test(m"A Specific overrides one field path along its spine only"):
        given (Duel is Specific over Display) =
          specifically:
            case root.opponent.name() => shout

        Display.derived[Duel].display(duel)
      . assert(_ == t"laertes,25,HAMLET,30")

      test(m"Overrides at distinct spines stay independent"):
        given (Duel is Specific over Display) =
          specifically:
            case root.challenger.name() => shout
            case root.opponent.age()    => doubled

        Display.derived[Duel].display(duel)
      . assert(_ == t"LAERTES,25,hamlet,60")

      test(m"A whole non-leaf field can be overridden with a custom instance"):
        val terse: Fencer is Display = e => t"<${e.name}>"

        given (Duel is Specific over Display) =
          specifically:
            case root.opponent() => terse

        Display.derived[Duel].display(duel)
      . assert(_ == t"laertes,25,<hamlet>")

      test(m"A Specific which is a member overrides one field path"):
        MemberLeaf.displayed(duel)
      . assert(_ == t"laertes,25,HAMLET,30")

      test(m"A Specific which is a member keeps distinct spines independent"):
        MemberSpines.displayed(duel)
      . assert(_ == t"LAERTES,25,hamlet,60")

      test(m"A Specific which is a member overrides a whole non-leaf field"):
        MemberWhole.displayed(duel)
      . assert(_ == t"laertes,25,<hamlet>")

      test(m"A member's override beneath a field with its own instance is refused"):
        try MemberBeneath.displayed(duel) catch case error: IllegalStateException => t"refused"
      . assert(_ == t"refused")

      test(m"A local element given is picked up by re-derivation"):
        given Fencer is Display = e => t"E(${e.name})"
        Display.derived[Duel].display(duel)
      . assert(_ == t"E(laertes),E(hamlet)")

      test(m"a sum field's variant is overridden via a local given + re-derive"):
        val maskedEmail: Email is Display = e => t"<hidden>"
        val account = Account(t"viola", Email(t"viola@example.com"))

        given (Account is Specific over Display) =
          specifically:
            case root.contact() =>
              given Email is Display = maskedEmail
              Display.derived[Contact]

        Display.derived[Account].display(account)
      . assert(_ == t"viola,<hidden>")

      test(m"the same override leaves other variants on their defaults"):
        val maskedEmail: Email is Display = e => t"<hidden>"
        val account = Account(t"feste", Phone(t"555-1234"))

        given (Account is Specific over Display) =
          specifically:
            case root.contact() =>
              given Email is Display = maskedEmail
              Display.derived[Contact]

        Display.derived[Account].display(account)
      . assert(_ == t"feste,555-1234")

      test(m"a nested Specific specialises one branch of a component"):
        // `Account.contact` uses a `Contact` whose `Email` variant has its `address` masked, while
        // a top-level `Account` derivation leaves other `Contact`s alone.
        val masked: Text is Display = _ => t"***"
        val account = Account(t"viola", Email(t"viola@example.com"))

        given (Account is Specific over Display) =
          specifically:
            case root.contact() =>
              given (Email is Specific over Display) =
                specifically:
                  case root.address() => masked

              given Email is Display = Display.derived[Email]
              Display.derived[Contact]

        Display.derived[Account].display(account)
      . assert(_ == t"viola,***")
