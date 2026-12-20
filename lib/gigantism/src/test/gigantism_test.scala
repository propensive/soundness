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
package gigantism

import soundness.*

case class Colour(name: Text) derives Discernible

case class Shape(name: Text) derives Discernible

case class Missing(name: Text) derives Discernible

class Lonely

sealed trait Fairy extends scala.caps.Mutable:
  type Realm
  var mood: Int = 0
  val name: Text = t"Puck"
  private val secret: Text = t"flower"
  def enchant(victim: Text, times: Int): Text = victim

class Portia(using val casket: Text)

class Prospero:
  protected def staff: Text = t"oak"
  private[gigantism] def book: Text = t"spells"
  private def cloak: Text = t"mantle"
  def island: Text = t"bare"

object Colours:
  given red: Colour = Colour(t"red")
  given green: Colour = Colour(t"green")
  given blue: Colour = Colour(t"blue")

object Shapes:
  given square: Shape = Shape(t"square")

// A type constructor which is not known, but for its kind; and a type whose kind is not known.
def troupe[stage[+_]]: Text = kinded[stage]
def stranger[topic <: AnyKind]: Text = kinded[topic]

object Tests extends Suite("macros", m"Gigantism Tests"):
  def run(): Unit =
    suite(m"Kinds"):
      test(m"A type which has values is of the proper kind"):
        kinded[Int]
      . assert(_ == t"*")

      test(m"A class's kind has its parameter and its variance"):
        kinded[scala.collection.immutable.List]
      . assert(_ == t"[+A] =>> *")

      test(m"A kind has a variance for each parameter"):
        kinded[scala.Function1]
      . assert(_ == t"[-T1, +R] =>> *")

      test(m"A parameter which takes arguments is shown with them"):
        kinded[Chorus]
      . assert(_ == t"[stage[_]] =>> *")

      test(m"A bounded parameter is shown with its bound"):
        kinded[Sonnet]
      . assert(_ == t"[line <: Text] =>> *")

      test(m"A bound may refer to the parameter it bounds"):
        kinded[Rival]
      . assert(_ == t"[self <: Rival[self]] =>> *")

      test(m"A type lambda varies as its body uses its parameter"):
        kinded[[role] =>> scala.Either[Text, role]]
      . assert(_ == t"[+role] =>> *")

      test(m"An abstract type constructor has the kind it is declared with"):
        troupe[Option]
      . assert(_ == t"[+_] =>> *")

      test(m"A type bounded by AnyKind has an indefinite kind"):
        stranger[Int]
      . assert(_ == t"?")

      test(m"A kind is matched by its shape"):
        shaped[scala.Function1]
      . assert(_ == t"2: -T1, +R")

      test(m"The kind of a type which has values is matched as proper"):
        shaped[Text]
      . assert(_ == t"proper")

      test(m"A constructor is applicable to a type of its parameter's kind"):
        applicable[scala.collection.immutable.List, Int]
      . assert(_ == true)

      test(m"A constructor is not applicable to a type of another kind"):
        applicable[scala.collection.immutable.List, Option]
      . assert(_ == false)

      test(m"A constructor of a higher kind is applicable to a constructor"):
        applicable[Chorus, Option]
      . assert(_ == true)

      test(m"A constructor of a higher kind is not applicable to a proper type"):
        applicable[Chorus, Int]
      . assert(_ == false)

      test(m"A constructor is not applicable to one with more parameters"):
        applicable[Chorus, scala.Either]
      . assert(_ == false)

      test(m"A constructor is not applicable to fewer arguments than it takes"):
        applicable[scala.Either, Int]
      . assert(_ == false)

      test(m"A constructor is applicable to a type within its bounds"):
        applicable[Sonnet, Text]
      . assert(_ == true)

      test(m"A constructor is not applicable to a type outside its bounds"):
        applicable[Sonnet, Int]
      . assert(_ == false)

      test(m"A type which has values is not applicable"):
        applicable[Int, Int]
      . assert(_ == false)

      test(m"A kind admits a type of the same kind"):
        admitted[Option, scala.collection.immutable.List]
      . assert(_ == true)

      test(m"A constructor's kind does not admit a proper type"):
        admitted[Option, Int]
      . assert(_ == false)

      test(m"A kind does not admit a type of another variance"):
        admitted[scala.Function1, scala.Either]
      . assert(_ == false)

      test(m"An invariant kind admits a covariant constructor"):
        admitted[scala.collection.mutable.Map, scala.Either]
      . assert(_ == true)

      test(m"A covariant kind does not admit an invariant constructor"):
        admitted[scala.Either, scala.collection.mutable.Map]
      . assert(_ == false)

      test(m"A covariant kind is a subkind of an invariant one"):
        subkind[scala.Either, scala.collection.mutable.Map]
      . assert(_ == true)

      test(m"An invariant kind is not a subkind of a covariant one"):
        subkind[scala.collection.mutable.Map, scala.Either]
      . assert(_ == false)

    suite(m"Summoning every instance"):
      test(m"No instances are found when none are in scope"):
        List.from(every[Missing].values)
      . assert(_ == Nil)

      test(m"A single instance in scope is found"):
        import Shapes.square
        List.from(every[Shape].values)
      . assert(_ == List(Shape(t"square")))

      test(m"Every mutually-ambiguous instance in scope is found"):
        import Colours.{red, green, blue}
        Set.from(every[Colour].values.map(_.name))
      . assert(_ == Set(t"red", t"green", t"blue"))

      test(m"Only the imported instances are found"):
        import Colours.{red, blue}
        Set.from(every[Colour].values.map(_.name))
      . assert(_ == Set(t"red", t"blue"))

      test(m"Instances are not found outside their import scope"):
        every[Colour].values
      . assert(_.isEmpty)

      test(m"A locally-defined instance is found"):
        given local: Shape = Shape(t"triangle")
        List.from(every[Shape].values)
      . assert(_ == List(Shape(t"triangle")))

      test(m"Local and imported instances are both found"):
        import Shapes.square
        given local: Shape = Shape(t"triangle")
        Set.from(every[Shape].values.map(_.name))
      . assert(_ == Set(t"square", t"triangle"))

      test(m"The default given collects every instance"):
        import Colours.{red, green}
        Set.from(summon[Every[Colour]].values.map(_.name))
      . assert(_ == Set(t"red", t"green"))

    suite(m"Terms known by a bound"):
      test(m"A narrower term is passed where a bound is expected"):
        described(7)
      . assert(_ == "7")

      test(m"Terms of different types are collected as terms of a bound"):
        gathered(1, "two")
      . assert:
          case List(one: Int, two: String) => one == 1 && two == "two"
          case _                           => false

      test(m"A term known by a bound is returned as a term of the bound"):
        answer
      . assert(_ == 42)

      test(m"A fallback of a wider type needs no conversion"):
        fallback(3)
      . assert(_ == 3)

    suite(m"Terms"):
      val text: Text = t"hello"

      test(m"An application of a selection is seen by its shape"):
        val count: Int = 3
        shape(count + 1)
      . assert(_ == t"apply count + 1")

      test(m"A literal is seen by its shape"):
        shape(42)
      . assert(_ == t"literal 42")

      test(m"A local identifier is seen by its shape"):
        val count: Int = 3
        shape(count)
      . assert(_ == t"ident count")

      test(m"A quote pattern matches a term and rebuilds it"):
        swap(text.length - 10)
      . assert(_ == -5)

      test(m"Operands swapped by a quote keep their meaning"):
        swap(text.length + 10)
      . assert(_ == 15)

    suite(m"Types"):
      test(m"An applied type is seen by its shape"):
        typeShape[List[Int]]
      . assert(_ == t"applied List 1")

      test(m"A type constructor is a type of a higher kind"):
        typeShape[Option]
      . assert(_ == t"ref Option")

      test(m"A type known only as a value can be quoted"):
        none[Text]
      . assert(_ == None)

    suite(m"Symbols"):
      test(m"A class is known by its kind, owner and companion"):
        kind[Colour]
      . assert(_ == t"class Colour in gigantism, companion Colour, as gigantism.Colour")

      test(m"A class without a companion says so"):
        kind[Lonely]
      . assert(_ == t"class Lonely in gigantism, no companion, as gigantism.Lonely")

      test(m"An opaque type is an alias, not a class"):
        kind[Text]
      . assert(_ == t"alias Text")

      test(m"A method call refers to a method"):
        termKind(Colour(t"red"))
      . assert(_ == t"method apply")

      test(m"An object refers to a module"):
        termKind(Colours)
      . assert(_ == t"module Colours")

      test(m"A local value refers to a field"):
        val count: Int = 3
        termKind(count)
      . assert(_ == t"field count, as count")

      test(m"A literal refers to no definition"):
        termKind(42)
      . assert(_ == t"none")

    suite(m"Patterns and cases"):
      test(m"The cases of a partial function are seen by their patterns"):
        cases:
          case _: Int            => 1
          case text: String      => 2
          case 3 | 4             => 3
          case Some(value)       => 4
          case None if 1 + 1 > 1 => 5
          case _                 => 6
      // `None` is the umbrella's, which this file imports, and is shown by its path: a name
      // found through a root import, as it was when only Proscenium exported it, is shown bare.
      . assert: description =>
          description == t"typed (wildcard); bind text (typed (wildcard)); alternatives 2; "+
            t"typed (extractor 1 (bind value (wildcard))); value soundness.None if; wildcard"

      test(m"The rest of a sequence is seen as what it is gathered and matched as"):
        cases:
          case List(first, rest*) => 1
      . assert(_ == t"typed (extractor 2 (bind first (wildcard), gathered (bind rest (wildcard))))")

      test(m"A match which is made chooses a literal case"):
        numbered(1)
      . assert(_ == t"one")

      test(m"A match which is made chooses among alternatives"):
        numbered(3)
      . assert(_ == t"few")

      test(m"A match which is made binds a name its guard uses"):
        numbered(500)
      . assert(_ == t"many")

      test(m"A match which is made falls through to a typed pattern"):
        numbered(50)
      . assert(_ == t"some")

    suite(m"Definitions and control"):
      test(m"A loop over local variables is made"):
        triangle(10)
      . assert(_ == 55)

      test(m"A local method is made and called"):
        quadrupled(6)
      . assert(_ == 24)

      test(m"A function of three parameters is made and applied"):
        summed(1, 20, 300)
      . assert(_ == 321)

      test(m"A function literal is taken apart"):
        parameters((left: Int, right: Text) => left)
      . assert(_ == t"left, right")

      test(m"A term which is no function literal is not one"):
        parameters(42)
      . assert(_ == t"not a function literal")

      test(m"The shapes of control are found in a term"):
        forms:
          var count = 0
          while count < 3 do count = count + 1
          def twice(value: Int): Int = value*2
          if count > 2 then twice(count) else (count: Any) match { case _ => 0 }
      . assert(_ == t"val while assign def if match")

      test(m"A new instance and a function value are found in a term"):
        forms(Some(Lonely()).map(lonely => lonely))
      . assert(_ == t"new def val closure")

    suite(m"Traversal"):
      test(m"Every string literal in a term is found"):
        strings(List("one", "two").map(_ + "three"))
      . assert(_ == List(t"one", t"two", t"three"))

      test(m"A result is folded over every part of a term"):
        val first = 1
        val second = 2
        names(first + second*first)
      . assert(_ == 3)

      test(m"A term's own parts are its children"):
        val number = 1
        parts(number + 2)
      . assert(_ == 2)

      test(m"The terms a partial function is defined for are replaced"):
        val number = 10
        bumped(number*2 + 1)
      . assert(_ == 32)

    suite(m"Types which are made"):
      test(m"Function and context function types are made from their parts"):
        arrows[Int, Text, Boolean]
      . assert(_ == true)

      test(m"A type constructor is made and applied"):
        constructed[Int]
      . assert(_ == true)

      test(m"A wildcard argument is made and matched by its bounds"):
        bounded[Text]
      . assert(_ == true)

      test(m"The type of a method has its parameters and its result"):
        signature[Fairy]("enchant")
      . assert(_ == t"(victim, times) 2 => Text")

      test(m"A named type has a prefix"):
        prefixed[Fairy]
      . assert(_ == true)

    suite(m"Symbols which are found"):
      test(m"A class is found by its full name"):
        lookup("scala.Option")
      . assert(_ == t"class scala.Option")

      test(m"An object is found by its full name"):
        lookup("gigantism.Colours")
      . assert(_ == t"object gigantism.Colours")

      test(m"A method is found by its full name"):
        lookup("scala.Predef.identity")
      . assert(_ == t"method identity")

      test(m"A name which is not defined finds nothing"):
        lookup("scala.Nonsense")
      . assert(_ == t"nothing")

      test(m"A sealed trait and its values say what they are"):
        adjectives[Fairy]
      . assert: description =>
          description.starts(t"sealed trait plain types Realm ") &&
            description.contains(t"mood:mutable") && description.contains(t"secret:restricted")

      test(m"A given parameter of a class is contextual"):
        adjectives[Portia]
      . assert(_.contains(t"casket:contextual"))

      test(m"The definition a macro is expanded in is known"):
        def titania: Text = enclosing
        titania
      . assert(_ == t"titania")

    suite(m"Searches for given instances"):
      test(m"A given instance of a type held as a value is found"):
        import Shapes.square
        available[Shape]
      . assert(_ == t"found once")

      test(m"Ignoring the instance which is found finds the next"):
        import Shapes.square

        def nested: Text =
          given triangle: Shape = Shape(t"triangle")
          available[Shape]

        nested
      . assert(_ == t"found twice")

      test(m"A search which fails is explained"):
        available[Missing]
      . assert: description =>
          description.starts(t"missing: ") && description.length > 12

    suite(m"Terms which are made from others"):
      test(m"A term is ascribed a type"):
        ascribed(1)
      . assert(_ == t"scala.AnyVal")

      test(m"A member is selected by its name"):
        lengthOf("Oberon")
      . assert(_ == 6)

      test(m"A function literal which is applied is reduced"):
        reduced(3)
      . assert(_ == true)

      test(m"The body of an inlined argument is replaced"):
        val number = 3
        replaced(number)
      . assert(_ == 7)

    suite(m"Symbols of Java classes"):
      test(m"Every overload of a method's name is found"):
        overloads[String]("indexOf")
      . assert(_ > 1)

      test(m"A method which is not overloaded is found alone"):
        overloads[String]("isEmpty")
      . assert(_ == 1)

      test(m"A name which is no method's finds none"):
        overloads[String]("enchant")
      . assert(_ == 0)

      test(m"A static method is not a method of an instance"):
        overloads[String]("valueOf")
      . assert(_ == 0)

      test(m"A static method is a method of the class's companion"):
        statics[String]("valueOf")
      . assert(_ > 1)

      test(m"A Java class declares several constructors"):
        constructors[java.lang.StringBuilder]
      . assert(_ > 1)

      test(m"A method of a package is found by its name"):
        packaged("packaged")
      . assert(_ == 1)

      test(m"A Java class is foreign, and its members are not restricted to a scope"):
        access[java.lang.Runnable]
      . assert(_ == t"foreign run:open")

      test(m"A member says what it is restricted to"):
        access[Prospero]
      . assert: description =>
          description ==
            t"native staff:guarded book:open within gigantism cloak:restricted island:open"

      test(m"A static field is read through the class's companion"):
        staticValue[java.lang.Integer]("MAX_VALUE")
      . assert(_ == Int.MaxValue)

      test(m"An instance is made by one of a class's constructors"):
        built("Ariel")
      . assert(_ == "Ariel")

      test(m"An overload is chosen by the type of its argument"):
        chosen(42)
      . assert(_ == "42")

      test(m"A repeated argument is made for an element type held as a value"):
        listed(3, 4)
      . assert(_ == 7)

      // A term known by a bound is, in a quote, a value of its bound: its members are selected.
      test(m"A method is called on a term known by a bound"):
        burnt(Lantern(10))
      . assert(_ == 8)

      test(m"A field is read from a term known by a bound"):
        wick(Lantern(10))
      . assert(_ == 10)

      test(m"An extension method is called on a term known by a bound"):
        glowing(Lantern(10))
      . assert(_ == 100)

      test(m"A member of a bounded term has a type which depends on the bound"):
        opened(Casket(t"lead"))
      . assert(_ == t"lead")

      test(m"A method is called on a term bounded by a type with a capture set"):
        tracked(Lantern(10))
      . assert(_ == 8)

      test(m"An update method is called on a term bounded by an exclusive capability"):
        val wand = Wand(10)
        waved(wand)
      . assert(_ == 7)

      test(m"An inline update method is called on a bounded exclusive capability"):
        val wand = Wand(10)
        flicked(wand)
      . assert(_ == 9)

      test(m"A field is read from a term bounded by an exclusive capability"):
        wandLength(Wand(10))
      . assert(_ == 13)

      test(m"A member is selected from a term bounded by a shared capability"):
        val charm: Charm = new Charm:
          def strength: Int = 5
          def cast(victim: Text): Text = t"$victim sleeps"

        (strength(charm), cast(charm, t"Titania"))
      . assert(_ == (5, t"Titania sleeps"))

      // A given instance is summoned as a term known by its bound, so one of a capability, or
      // of any type with a capture set, is summoned as any other is.
      test(m"A given instance of a plain type is summoned"):
        given Lantern = Lantern(10)
        givenBurn
      . assert(_ == 8)

      test(m"A given instance which is not there is not summoned"):
        givenBurn
      . assert(_ == 0)

      test(m"A given instance of a generic type is summoned"):
        given Casket[Text] = Casket(t"lead")
        givenCasket
      . assert(_ == t"lead")

      test(m"A given instance whose type has a capture set is summoned"):
        def lit(flame: Lantern^): Int =
          given tracked: (Lantern^{flame}) = flame
          givenBurn

        lit(Lantern(12))
      . assert(_ == 10)

      test(m"A given exclusive capability is summoned"):
        def measured(using Wand): Int = givenWand
        measured(using Wand(10))
      . assert(_ == 13)

      test(m"A given shared capability is summoned"):
        given Charm = new Charm:
          def strength: Int = 5
          def cast(victim: Text): Text = t"$victim sleeps"

        givenCharm(t"Bottom")
      . assert(_ == t"Bottom sleeps")

      test(m"A given function which captures is summoned"):
        def kindled(flame: Lantern^): Int =
          given (Int => Lantern) = hours => Lantern(hours + flame.wick)
          givenFunction

        kindled(Lantern(3))
      . assert(_ == 10)

      test(m"Every given instance of a type is summoned"):
        given Lantern = Lantern(10)
        givenCount
      . assert(_ == 1)

      test(m"A function which captures is a term known by a bound"):
        def kindled(flame: Lantern^): Int = applied(hours => Lantern(hours + flame.wick))
        kindled(Lantern(3))
      . assert(_ == 7)

      test(m"A mutable array is a term known by a bound"):
        val hours: scala.Array[Int] = scala.Array(3, 4)
        first(hours)
      . assert(_ == 3)

      test(m"A frozen array is a term known by a bound"):
        size(Data(1, 2, 3))
      . assert(_ == 3)

      // This build has no flexible types (`-Yno-flexible-types`), so a Java result is a union.
      test(m"What a Java method gives may be null"):
        yielded[String]("trim")
      . assert(_ == t"either java.lang.String or scala.Null")

    suite(m"Values written out as terms and read back"):
      test(m"A list is written out as its own literal"):
        sonnets
      . assert(_ == List(14, 28, 42))

      test(m"An empty list is written out"):
        nothing
      . assert(_ == List.empty[Text])

      test(m"A sequence is written out as its own literal"):
        acts
      . assert(_ == Sequence(1, 2, 3, 4, 5))

      test(m"A set of texts is written out with its instance"):
        fools
      . assert(_ == Set(t"Feste", t"Touchstone"))

      test(m"A map is written out from its entries"):
        casts
      . assert(_ == Map(t"Hamlet" -> 30, t"Lear" -> 25))

      test(m"A ledger is written out in its order"):
        procession.keys
      . assert(_ == List(t"Puck", t"Ariel"))

      test(m"A pair is written out"):
        pair
      . assert(_ == (t"Macbeth", 5))

      test(m"A list literal written by hand is read as a value"):
        summed(List(14, 28, 42))
      . assert(_ == 84)

      test(m"A list of many elements is read as a value"):
        summed(List(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14))
      . assert(_ == 105)

      test(m"An empty list is read as a value"):
        summed(List.empty[Int])
      . assert(_ == 0)

      test(m"Nil is read as a value"):
        summed(Nil)
      . assert(_ == 0)

      test(m"A list which is not a literal is not a value"):
        val numbers = List(1, 2)
        summed(numbers)
      . assert(_ == -1)

      test(m"A set literal is read as a value"):
        greatest(Set(14, 154, 37))
      . assert(_ == 154)

      test(m"A map literal is read as a value"):
        speeches(Map(3 -> 30, 5 -> 25))
      . assert(_ == 30)

      test(m"An option which holds a value is read as a value"):
        chosen(Some(154))
      . assert(_ == 154)

      test(m"An option which holds nothing is read as a value"):
        chosen(None)
      . assert(_ == 0)

      test(m"An option which is not a literal is not a value"):
        val sonnet: Option[Int] = Some(154)
        chosen(sonnet)
      . assert(_ == -1)

      test(m"A pair in parentheses is read as a value"):
        leading((37, t"plays"))
      . assert(_ == 37)

      test(m"A pair written with an arrow is read as a value"):
        leading(37 -> t"plays")
      . assert(_ == 37)

      test(m"A list which is written out is read back"):
        echoedList
      . assert(_ == true)

      test(m"A set which is written out is read back"):
        echoedSet
      . assert(_ == true)

      test(m"A map which is written out is read back"):
        echoedMap
      . assert(_ == true)

      test(m"A repeated argument of terms is spread where it is spliced"):
        spread
      . assert(_ == List(1, 2))

    suite(m"Instances which are derived"):
      test(m"A value of a class is written out by its constructor"):
        player
      . assert(_ == Player(t"Burbage", 1470))

      test(m"A case of an enumeration is written out as itself"):
        humour
      . assert(_ == Humour.Choleric)

      test(m"An object of a sealed type is written out as itself"):
        pursued
      . assert(_ == Pursued)

      test(m"A class of a sealed type is written out with its fields"):
        slain
      . assert(_ == Slain(5, Player(t"Kempe", 310)))

      test(m"A class whose fields are collections is written out"):
        company.humours
      . assert(_ == Map(t"Burbage" -> Humour.Melancholic, t"Kempe" -> Humour.Sanguine))

      test(m"A class which takes a type is written out"):
        val pair = brace
        (pair.first, pair.second)
      . assert(_ == (14, 154))

      test(m"A class applied by hand is read as a value"):
        spoken(Player(t"Armin", 96))
      . assert(_ == 96)

      test(m"A class made with `new` is read as a value"):
        spoken(new Player(t"Armin", 96))
      . assert(_ == 96)

      test(m"A class one of whose fields is not a constant is not a value"):
        val count = 96
        spoken(Player(t"Armin", count))
      . assert(_ == -1)

      test(m"A value which is not a literal is not a value"):
        val armin = Player(t"Armin", 96)
        spoken(armin)
      . assert(_ == -1)

      test(m"A class is read as a value of the class it is"):
        jests(Globe.Fool(12))
      . assert(_ == 12)

      test(m"A class of the same name in another object is not read"):
        jests(Curtain.Fool(12))
      . assert(_ == -1)

      test(m"A case of an enumeration is read as a value"):
        temper(Humour.Melancholic)
      . assert(_ == 2)

      test(m"An object of a sealed type is read as a value"):
        act(Pursued)
      . assert(_ == 3)

      test(m"A class of a sealed type is read as a value"):
        act(Slain(5, Player(t"Kempe", 310)))
      . assert(_ == 5)

      test(m"A class which takes a type is read as a value"):
        second(Brace(14, 154))
      . assert(_ == 154)

      test(m"A class which is written out is read back"):
        echoedPlayer
      . assert(_ == true)

      test(m"A case of an enumeration which is written out is read back"):
        echoedHumour
      . assert(_ == true)

      test(m"A value of a sealed type which is written out is read back"):
        echoedDeparture
      . assert(_ == true)

      test(m"A class of nested collections which is written out is read back"):
        echoedTroupe
      . assert(_ == true)

      test(m"A class which takes a type and is written out is read back"):
        echoedBrace
      . assert(_ == true)

    suite(m"Macros declared by their result"):
      test(m"A macro declared as a Macro is spliced"):
        twice(21)
      . assert(_ == 42)

      test(m"A macro declared as a Macro calls another"):
        fourfold(3)
      . assert(_ == 12)

      test(m"A macro declared as a Macro takes a type which is Lucid"):
        titled[Colour]
      . assert(_ == t"Colour")

      test(m"A macro gives a narrower term than it declares"):
        narrower(7)
      . assert:
          case text: String => text == "7"
          case _            => false

      test(m"A macro of a narrower result stands for one of a wider"):
        wider(4)
      . assert:
          case number: Int => number == 8
          case _           => false
