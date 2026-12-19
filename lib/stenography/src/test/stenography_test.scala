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
package stenography

import scala.{caps, Enumeration}
import scala.language.experimental.pureFunctions

import anticipation.*
import fulminate.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import probably.*
import spectacular.*
import stenography.Syntax.{Designator, Imports}
import symbolism.*

// Capture sets are written in terms of capabilities, so the tests which render them need some
// capabilities to name.
trait Sensor extends caps.ExclusiveCapability
trait Reader extends caps.SharedCapability, caps.Classifier
trait Store extends caps.Mutable

// A capture set makes sense only on a type which can capture something, so the tests which
// render one use these rather than a pure type such as `Text`.
class Crate
class Shelf[item]

// A dependent method applied to an argument which is not a stable path has its result selected
// from a skolem: `?1.Alias`, in the compiler's notation, where `?1` stands for the argument. The
// typer reduces such a selection itself when it can see the member in the argument's type, so
// one survives to be rendered only where the refinement is behind a type alias, as it is in a
// typeclass written `Play is Act to Scene`. Type inference and an ordinary `val` both widen the
// skolem away too, so the tests read the type of the expression's own tree, through
// `Probe.typeName`.
trait Dependent:
  type Alias
  type Abstract <: AnyRef

infix type aliasing[dependent <: Dependent, alias] = dependent { type Alias = alias }

def alias(dependent: Dependent): dependent.Alias = ???
def abstraction(dependent: Dependent): dependent.Abstract = ???
def refined: Dependent aliasing Int = ???

object Tests extends Suite("typenames", m"Stenography Tests"):
  def run(): Unit =
    test(m"Decode a term"):
      Designator(t"immutable.List")
    . assert(_ == Designator.term(Designator.top("immutable"), "List"))

    test(m"Decode a type of a term"):
      Designator(t"immutable.List#Value")
    . assert(_ == Designator.term(Designator.member(Designator.top("immutable"), "List"), "Value"))

    test(m"Decode a term of a term"):
      Designator(t"immutable.List.Value")
    . assert(_ == Designator.term(Designator.term(Designator.top("immutable"), "List"), "Value"))

    test(m"Show `Int`"):
      Syntax.name[Int]
    . assert(_ == t"Int")

    test(m"Show `Int & String`"):
      Syntax.name[Int & String]
    . assert(_ == t"Int & String")

    test(m"Show `Int | String`"):
      Syntax.name[Int | String]
    . assert(_ == t"Int | String")

    test(m"Show `Int | String & Double`"):
      Syntax.name[Int | String & Double]
    . assert(_ == t"Int | String & Double")

    test(m"Show `Double & Int | String`"):
      Syntax.name[Double & Int | String]
    . assert(_ == t"Double & Int | String")

    test(m"Show `Double & (Int | String)`"):
      Syntax.name[Double & (Int | String)]
    . assert(_ == t"Double & (Int | String)")

    test(m"Show `Double & Int & String`"):
      Syntax.name[Double & Int & String]
    . assert(_ == t"Double & Int & String")

    test(m"Show a named tuple"):
      Syntax.name[(name: String, age: Int)]
    . assert(_ == t"(name: String, age: Int)")

    test(m"Show `List[Int]`"):
      Syntax.name[scala.collection.immutable.List[Int]]
    . assert(_ == t"collection.immutable.List[Int]")

    test(m"Show constant String type"):
      Syntax.name["hello"]
    . assert(_ == t""""hello"""")

    test(m"Show constant Int type"):
      Syntax.name[42]
    . assert(_ == t"42")

    test(m"Show constant Long type"):
      Syntax.name[42L]
    . assert(_ == t"42L")

    test(m"Show constant Double type"):
      Syntax.name[4.2]
    . assert(_ == t"4.2")

    test(m"Show constant Float type"):
      Syntax.name[4.2F]
    . assert(_ == t"4.2F")

    test(m"Show constant Boolean true type"):
      Syntax.name[true]
    . assert(_ == t"true")

    test(m"Show constant Boolean false type"):
      Syntax.name[false]
    . assert(_ == t"false")

    test(m"Show constant Char type"):
      Syntax.name['a']
    . assert(_ == t"'a'")

    test(m"Show wildcard type argument"):
      Syntax.name[scala.collection.immutable.List[?]]
    . assert(_ == t"collection.immutable.List[?]")

    test(m"Show upper-bounded wildcard"):
      Syntax.name[scala.collection.immutable.List[? <: AnyRef]]
    . assert(_ == t"collection.immutable.List[? <: AnyRef]")

    test(m"Show lower-bounded wildcard"):
      Syntax.name[scala.collection.immutable.List[? >: String]]
    . assert(_ == t"collection.immutable.List[? >: String]")

    test(m"Show wildcard with both bounds"):
      Syntax.name[scala.collection.immutable.List[? >: String <: AnyRef]]
    . assert(_ == t"collection.immutable.List[? >: String <: AnyRef]")

    test(m"Show into-annotated type"):
      Syntax.name[Int @scala.annotation.internal.$into]
    . assert(_ == t"into Int")

    test(m"Show match type"):
      Syntax.name[[scrutinee] =>> scrutinee match
        case String => Char
        case Int    => Boolean]
    . assert(_ == t"[scrutinee] =>> scrutinee match { case String => Char; case Int => Boolean }")

    test(m"Show match type with parametric case"):
      Syntax.name[[scrutinee] =>> scrutinee match
        case List[item] => item]
    . assert(_ == t"[scrutinee] =>> scrutinee match { case List[item] => item }")

    test(m"Show singleton type"):
      Syntax.name[None.type]
    . assert(_ == t"None.type")

    test(m"Show name with package"):
      Syntax.name[turbulence.Streamable]
    . assert(_ == t"turbulence.Streamable")

    test(m"An exported type renders by its leaf name under the exporting import"):
      stenographyProbe.Probe.exportedName
    . assert(_ == t"Syntax")

    test(m"An exported type's companion renders by its leaf name too"):
      stenographyProbe.Probe.companionName
    . assert(_ == t"Syntax.type")

    test(m"A type nested in an exported object is written through the object"):
      stenographyProbe.Probe.nestedInExportedObjectName
    . assert(_ == t"Parse.Error")

    test(m"A type nested in an exported object is written so as an argument"):
      stenographyProbe.Probe.appliedToNestedName
    . assert(_ == t"Tactic[Parse.Error]")

    test(m"A second forwarder to an exported type renders by its leaf name"):
      stenographyProbe.Probe.siblingForwarderName
    . assert(_ == t"Text")

    test(m"Write an infix alias reached through a re-export infix, by its leaf"):
      stenographyProbe.Probe.infixExportName
    . assert(_ == t"Probe.Planar on Int")

    test(m"Prefer an infix alias reached through a re-export over the refinement"):
      stenographyProbe.Probe.refinedExportName
    . assert(_ == t"Probe.Planar on Int")

    test(m"Prefer an infix alias at render time, from the imports' aliases"):
      val refined: Syntax =
        Syntax.Structural(Syntax.Simple(Designator("Addable")), Ledger((t"Operand", Syntax.Simple(Designator("Int")))), Ledger())
      refined.text(using Imports(scala.collection.immutable.Set(), scala.collection.immutable.Set(), scala.collection.immutable.Map("Operand" -> t"by")))
    . assert(_ == t"Addable by Int")

    val nothing = scala.collection.immutable.Set[Designator]()

    def aliases(pairs: (String, Text)*): scala.collection.immutable.Map[String, Text] =
      scala.collection.immutable.Map(pairs*)

    test(m"Write only the aliased later member of a refinement infix"):
      val refined: Syntax =
        Syntax.Structural
          ( Syntax.Simple(Designator("Addable")),
            Ledger
              ( (t"Operand", Syntax.Simple(Designator("Int"))),
                (t"Result", Syntax.Simple(Designator("Double"))) ),
            Ledger() )

      refined.text(using Imports(nothing, nothing, aliases("Result" -> t"to")))
    . assert(_ == t"Addable { type Operand = Int } to Double")

    test(m"Write only the aliased earlier member of a refinement infix"):
      val refined: Syntax =
        Syntax.Structural
          ( Syntax.Simple(Designator("Addable")),
            Ledger
              ( (t"Operand", Syntax.Simple(Designator("Int"))),
                (t"Result", Syntax.Simple(Designator("Double"))) ),
            Ledger() )

      refined.text(using Imports(nothing, nothing, aliases("Operand" -> t"by")))
    . assert(_ == t"Addable by Int { type Result = Double }")

    test(m"A bounded member is not written with an infix alias"):
      val bounded = Syntax.Infix(Syntax.Symbolic(t"?"), t"<:", Syntax.Simple(Designator("Int")))

      val refined: Syntax =
        Syntax.Structural
          ( Syntax.Simple(Designator("Addable")),
            Ledger((t"Operand", Syntax.Declaration(false, Nil, bounded))),
            Ledger() )

      refined.text(using Imports(nothing, nothing, aliases("Operand" -> t"by")))
    . assert(_ == t"Addable { type Operand = ? <: Int }")

    test(m"An infix alias applies only where it is in scope"):
      val refined: Syntax =
        Syntax.Structural
          ( Syntax.Simple(Designator("Addable")),
            Ledger((t"Operand", Syntax.Simple(Designator("Int")))),
            Ledger() )

      refined.text(using Imports(nothing, nothing))
    . assert(_ == t"Addable { type Operand = Int }")

    val function: Syntax =
      Syntax.Function
        ( Syntax.Simple(Designator("scala#Int")),
          false,
          false,
          Nil,
          Syntax.Simple(Designator("anticipation#Text")) )

    val scope = scala.collection.immutable.Set(Designator("scala"), Designator("anticipation"))

    test(m"A pure function is written -> with pure functions in scope"):
      function.text(using Imports(scope, nothing))
    . assert(_ == t"Int -> Text")

    test(m"A pure function is written => without pure functions in scope"):
      function.text(using Imports(scope, nothing, aliases(), false))
    . assert(_ == t"Int => Text")

    test(m"A pure by-name type is written => without pure functions in scope"):
      Syntax.Prefix(t"->", Syntax.Simple(Designator("scala#Int")))
      . text(using Imports(scope, nothing, aliases(), false))
    . assert(_ == t"=> Int")

    test(m"Equal designators are interned as one instance"):
      Universal.eq(Designator(t"a.b#C"), Designator(t"a.b#C"))
    . assert(identity(_))

    test(m"A designator made by its case constructor equals an interned one"):
      Designator.term(Designator.member(Designator.top("a"), "b"), "C") == Designator(t"a.b#C")
    . assert(identity(_))

    test(m"Show typeclass type"):
      Syntax.name[Addable by Int to Double]
    . assert(_ == t"Addable by Int to Double")

    test(m"Show infix type"):
      Syntax.name[Text is Showable]
    . assert(_ == t"Text is Showable")

    test(m"Show function"):
      Syntax.name[Text => Int]
    . assert(_ == t"Text => Int")

    test(m"Show context function"):
      Syntax.name[Text ?=> Int]
    . assert(_ == t"Text ?=> Int")

    test(m"Show two-parameter function"):
      Syntax.name[(Text, Double) => Int]
    . assert(_ == t"(Text, Double) => Int")

    test(m"Show two-parameter context function"):
      Syntax.name[(Text, Double) ?=> Int]
    . assert(_ == t"(Text, Double) ?=> Int")

    test(m"Show named function"):
      Syntax.name[(text: Text) => Int]
    . assert(_ == t"(text: Text) => Int")

    test(m"Show named context function"):
      Syntax.name[(text: Text) ?=> Int]
    . assert(_ == t"(text: Text) ?=> Int")

    test(m"Show polymorphic lambda"):
      Syntax.name[[field] => (x: field) -> Int]
    . assert(_ == t"[field] => (x: field) -> Int")

    test(m"Show polymorphic lambda with upper bound"):
      Syntax.name[[field <: String] => (x: field) -> Int]
    . assert(_ == t"[field <: String] => (x: field) -> Int")

    test(m"Show polymorphic lambda with lower bound"):
      Syntax.name[[field >: String] => (x: field) -> Int]
    . assert(_ == t"[field >: String] => (x: field) -> Int")

    test(m"Show polymorphic lambda with upper and lower bound"):
      Syntax.name[[field >: String <: AnyRef] => (x: field) -> Int]
    . assert(_ == t"[field >: String <: AnyRef] => (x: field) -> Int")

    test(m"By-name type"):
      Syntax.name[(=> Int) => Double]
    . assert(_ == t"(=> Int) => Double")

    test(m"Projection type"):
      Syntax.name[Enumeration#Value]
    . assert(_ == t"Enumeration#Value")

    test(m"Refined type"):
      Syntax.name[Addable { type Q = Int }]
    . assert(_ == t"Addable { type Q = Int }")

    test(m"Refined type with def speak(x: Int): String"):
      Syntax.name[Addable { def speak(x: Int): String }]
    . assert(_ == t"Addable { def speak(x: Int): String }")

    test(m"Refined type with def speak: Int => String"):
      Syntax.name[Addable { def speak: Int => String }]
    . assert(_ == t"Addable { def speak: Int => String }")

    test(m"Refined type with def speak: (x: Int) => String"):
      Syntax.name[Addable { def speak: (x: Int) => String }]
    . assert(_ == t"Addable { def speak: (x: Int) => String }")

    test(m"Refined types"):
      Syntax.name[Addable { type Q = Int; type Other = String}]
    . assert(_ == t"Addable { type Q = Int; type Other = String }")

    // Written as refinements rather than as `Addable by Int`, because the compiler keeps the
    // alias when it is written, and it is precisely the dealiased form these cover.
    test(m"Prefer an infix alias over the refinement it expands to"):
      Syntax.name[Addable { type Operand = Int }]
    . assert(_ == t"Addable by Int")

    test(m"Prefer `in` over a `Form` refinement"):
      Syntax.name[Addable { type Form = Int }]
    . assert(_ == t"Addable in Int")

    test(m"Prefer infix aliases for several refined members"):
      Syntax.name[Addable { type Operand = Int; type Result = Double }]
    . assert(_ == t"Addable by Int to Double")

    test(m"Prefer an infix alias alongside a member which has none"):
      Syntax.name[Addable { type Operand = Int; type Q = String }]
    . assert(_ == t"Addable by Int { type Q = String }")

    // The parentheses are redundant — an alphabetic infix type operator binds tighter than the
    // function arrow — but `Function` parenthesises any parameter whose precedence it exceeds,
    // and alphabetic operators score lowest. That applies equally to the `is` this generalises,
    // so it is left alone here.
    test(m"Prefer an infix alias within a function type"):
      Syntax.name[(Addable { type Operand = Int }) => String]
    . assert(_ == t"(Addable by Int) => String")

    // `Addable by (? <: Int)` is not what `by` expands to, so a bounded member has to stay a
    // refinement rather than acquire a wildcard operand.
    test(m"Leave a refinement which bounds, rather than aliases, its member"):
      Syntax.name[Addable { type Operand <: Int }]
    . assert(_ == t"Addable { type Operand = ? <: Int }")

    // `Q` has no infix alias refining it, so this must not pick up a neighbour's operator.
    test(m"Leave a refinement whose member has no infix alias"):
      Syntax.name[Addable { type Q = Int }]
    . assert(_ == t"Addable { type Q = Int }")

    test(m"Refined higher-kinded type member"):
      Syntax.name[Addable { type Hkt[Verse] = Option[Verse] }]
    . assert(_ == t"Addable { type Hkt = [Verse] =>> Option[Verse] }")

    // test(m"Refined type member with selection"):
    //   Syntax.name[Addable { val speech: String; type Verse = speech.type }]
    // .assert(_ == t"Addable { val speech: String; type Verse = speech.type }")

    test(m"Refined higher-kinded type member 2"):
      Syntax.name[Addable { type Hkt[Verse <: String] = Option[Verse] }]
    . assert(_ == t"Addable { type Hkt = [Verse <: String] =>> Option[Verse] }")

    // test(m"Refined higher-kinded type member 2"):
    //   Syntax.name[Addable { type Hkt[Coll[T] <: Iterable[T]] = Option[Coll[String]] }]
    // .assert(_ == t"Addable { type Hkt[Coll[T] <: Iterable[T]] = Option[Coll[String]] }")

    test(m"Projected refined type"):
      Syntax.name[(Addable { type Q = Int; type Other = String})#Q]
    . assert(_ == t"Int")

    test(m"Function type of infix types"):
      Syntax.name[Int is Addable by Double => String is Checkable against String]
    . assert(_ == t"Int is Addable by Double => String is Checkable against String")

    test(m"Context function type of infix types"):
      Syntax.name[Int is Addable by Double ?=> String is Checkable against String]
    . assert(_ == t"Int is Addable by Double ?=> String is Checkable against String")

    test(m"Named function type of infix types"):
      Syntax.name[(addable: Int is Addable by Double) ?=> String is Checkable against String]
    . assert(_ == t"(addable: Int is Addable by Double) ?=> String is Checkable against String")

    test(m"Tuple"):
      Syntax.name[(Int, String, Exception)]
    . assert(_ == t"(Int, String, Exception)")

    test(m"Named tuple"):
      Syntax.name[(x: Int, y: String, z: Exception)]
    . assert(_ == t"(x: Int, y: String, z: Exception)")

    test(m"Type lambda"):
      Syntax.name[[T] =>> Option[T]]
    . assert(_ == t"[T] =>> Option[T]")

    test(m"Pure function"):
      Syntax.name[Int -> String]
    . assert(_ == t"Int -> String")

    test(m"Pure function returning a function"):
      Syntax.name[Int -> Text -> String]
    . assert(_ == t"Int -> Text -> String")

    test(m"Pure function taking a function"):
      Syntax.name[(Int -> Text) -> String]
    . assert(_ == t"(Int -> Text) -> String")

    test(m"Pure by-name type"):
      Syntax.name[(-> Int) -> Double]
    . assert(_ == t"(-> Int) -> Double")

    test(m"Dependent function type"):
      Syntax.name[(e: Enumeration) => e.Value]
    . assert(_ == t"(e: Enumeration) => e.Value")

    test(m"Pure dependent function type"):
      Syntax.name[(e: Enumeration) -> e.Value]
    . assert(_ == t"(e: Enumeration) -> e.Value")

    test(m"Show a member aliased in a skolem's type as its alias"):
      stenographyProbe.Probe.typeName(alias(refined))
    . assert(_ == t"Int")

    test(m"Show a member bounded in a skolem's type as a projection on it"):
      stenographyProbe.Probe.typeName(abstraction(refined))
    . assert(_ == t"(Dependent aliasing Int)#Abstract")

    // What the compiler leaves in a `final val`'s type, where it has replaced the skolem with
    // the type it stands for.
    test(m"Show a member aliased in a projected alias as its alias"):
      Syntax.name[(Dependent aliasing Int)#Alias]
    . assert(_ == t"Int")

    test(m"Show a member bounded in a projected alias as a projection on it"):
      Syntax.name[(Dependent aliasing Int)#Abstract]
    . assert(_ == t"(Dependent aliasing Int)#Abstract")

    test(m"Parenthesise a refinement under a projection"):
      Syntax.name[(Addable { type Q = Int })#Result]
    . assert(_ == t"(Addable { type Q = Int })#Result")

    captures(new Sensor {}, new Sensor {}, Nil, new Store {})

  // The capabilities a capture set names have to be tracked references, so the tests which
  // render capture sets take them as parameters rather than referring to globals.
  def captures(alpha: Sensor, beta: Sensor, sensors: List[Sensor], store: Store): Unit =
    test(m"Capture set with one capability"):
      Syntax.name[Crate^{alpha}]
    . assert(_ == t"Crate^{alpha}")

    test(m"Capture set with two capabilities"):
      Syntax.name[Crate^{alpha, beta}]
    . assert(_ == t"Crate^{alpha, beta}")

    test(m"Universal capture set"):
      Syntax.name[Crate^]
    . assert(_ == t"Crate^")

    test(m"Empty capture set"):
      Syntax.name[Crate^{}]
    . assert(_ == t"Crate^{}")

    test(m"Capture set on an applied type"):
      Syntax.name[Shelf[Text]^{alpha}]
    . assert(_ == t"Shelf[Text]^{alpha}")

    test(m"Capture set on a union type"):
      Syntax.name[(Int | Crate)^{alpha}]
    . assert(_ == t"(Int | Crate)^{alpha}")

    test(m"Function capturing one capability"):
      Syntax.name[Int ->{alpha} String]
    . assert(_ == t"Int ->{alpha} String")

    test(m"Function capturing two capabilities"):
      Syntax.name[Int ->{alpha, beta} String]
    . assert(_ == t"Int ->{alpha, beta} String")

    test(m"Context function capturing a capability"):
      Syntax.name[Int ?->{alpha} String]
    . assert(_ == t"Int ?->{alpha} String")

    test(m"Capture set of a capture-set type"):
      Syntax.name[caps.CapSet^{alpha, beta}]
    . assert(_ == t"caps.CapSet^{alpha, beta}")

    test(m"Restricted capability in a capture set"):
      Syntax.name[Crate^{alpha.only[Reader]}]
    . assert(_ == t"Crate^{alpha.only[Reader]}")

    test(m"Capability excluding a classifier in a capture set"):
      Syntax.name[Crate^{alpha.except[Reader]}]
    . assert(_ == t"Crate^{alpha.except[Reader]}")

    test(m"Read-only capability in a capture set"):
      Syntax.name[Crate^{store.rd}]
    . assert(_ == t"Crate^{store.rd}")

    test(m"Universal capability in a capture set"):
      Syntax.name[Crate^{caps.any}]
    . assert(_ == t"Crate^{any}")

    test(m"Capture-set type parameter"):
      Syntax.name[[cap^] =>> Crate^{cap}]
    . assert(_ == t"[cap^] =>> Crate^{cap}")

    test(m"Bounded capture-set type parameter"):
      Syntax.name[[cap^ >: {alpha}] =>> Crate^{cap}]
    . assert(_ == t"[cap^ >: {alpha}] =>> Crate^{cap}")
