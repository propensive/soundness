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
package adversaria

import soundness.*

// `unique` is also an example annotation here; this named import takes precedence
// over `soundness.*`'s `unique` (the sole-element-of-a-`Seq` helper).
import adversaria.unique

// A sum type with `@name`-annotated variants, for `subtypeAnnotations` /
// `variantRelabelling`. `Accept` is renamed for one type argument, `Reject` by a
// bare `@name` (i.e. `name[Any]`), and `Defer` is unannotated.
sealed trait Decision
@name[Person](t"yes")
case object Accept extends Decision

@name(t"no")
case object Reject extends Decision

case object Defer  extends Decision

// Field renames for `relabelling`: `a` is renamed for one type argument, `b` by a bare
// `@name`, and `c` is unannotated.
case class Renamed(@name[Person](t"first") a: Text, @name(t"second") b: Int, c: Int)

// A rename whose argument is not a literal: `relabelling` cannot bake it into the generated
// code as a constant, so it rebuilds the annotation and reads it at the expansion site.
object Wire:
  val value: Text = t"dynamic"

case class Dynamic(@name(Wire.value) x: Int)

object Tests extends Suite("annotations", m"Adversaria tests"):

  def run(): Unit =
    test(m"access field annotations"):
      summon[Part is Annotated on "lines"]().map(Universal.toString(_).tt)
    . assert(_ == Set(t"ident()", t"unique()"))

    test(m"access specific field annotation"):
      summon[Part is Annotated by unique on "lines"]().map(Universal.toString(_).tt)
    . assert(_ == Set(t"unique()"))

    test(m"access type annotations"):
      summon[Play is Annotated]()
    . assert(_.has(number(10)))

    test(m"access type annotations with no annotations"):
      summon[Colored is Annotated]()
    . assert(_.nil)

    test(m"exclude type annotations"):
      summon[Play is Annotated by unique].annotations
    . assert(_.nil)

    test(m"unique annotation"):
      summon[Letters is Annotated].fields.map(_.map(Universal.toString(_).tt))
    . assert: result =>
        result ==
          Map
            ( t"alpha" -> Set(t"ref(1)"),
              t"beta"  -> Set(t"ref(2)", t"ref(3)"),
              t"delta" -> Set(t"ref(4)") )

    test(m"unique annotation 2"):
      summon[adversaria.Hsv is Annotated by ident].field
    . assert(_ == "value")

    test(m"subtype annotations"):
      summon[Annotated under Colored].subtypes.map(_.map(Universal.toString(_).tt))
    . assert(_ == Map(t"Rgb" -> Set(t"unique()"), t"Hsv" -> Set(t"number(3)")))

    test(m"read a type-parameterized annotation, filtered by type argument"):
      summon[Marked is Annotated by marker[Person]].fields.map(_.map(Universal.toString(_).tt))
    . assert(_ == Map(t"one" -> Set(t"marker(1)")))

    test(m"a different type argument selects different annotations"):
      summon[Marked is Annotated by marker[Play]].fields
    . assert(_ == Map(t"one" -> Set(marker[Play](2)), t"two" -> Set(marker[Play](3))))

    test(m"fieldAnnotations drops fields without the queried annotation"):
      fieldAnnotations[Marked, marker[Person]]
    . assert(_ == Map(t"one" -> Set(marker[Person](1))))

    test(m"a bare annotation (no type argument) is read as the `Any` instance"):
      fieldAnnotations[Tagged, marker[Any]]
    . assert(_ == Map(t"bare" -> Set(marker(1)), t"anyArg" -> Set(marker(2))))

    test(m"a bare annotation is not read by a specific type-argument query"):
      fieldAnnotations[Tagged, marker[Person]]
    . assert(_ == Map(t"specific" -> Set(marker[Person](3))))

    test(m"subtypeAnnotations reads @name on sum-type variants"):
      subtypeAnnotations[Decision, name[Person]]
    . assert(_ == Map(t"Accept" -> Set(adversaria.name[Person](t"yes"))))

    test(m"variantRelabelling merges per-format and bare variant renames"):
      variantRelabelling[Decision, Person]
    . assert(_ == Map(t"Accept" -> t"yes", t"Reject" -> t"no"))

    test(m"variantRelabelling for another format reads only the bare renames"):
      variantRelabelling[Decision, Play]
    . assert(_ == Map(t"Reject" -> t"no"))

    test(m"relabelling merges per-format and bare field renames"):
      relabelling[Renamed, Person]
    . assert(_ == Map(t"a" -> t"first", t"b" -> t"second"))

    test(m"relabelling for another format reads only the bare renames"):
      relabelling[Renamed, Play]
    . assert(_ == Map(t"b" -> t"second"))

    test(m"relabelling is empty for a type without renames"):
      relabelling[Part, Person]
    . assert(_.nil)

    test(m"relabelling reads a rename which is not a literal"):
      relabelling[Dynamic, Person]
    . assert(_ == Map(t"x" -> t"dynamic"))

    test(m"annotatedFields names the fields carrying the annotation"):
      annotatedFields[Letters, ref]
    . assert(_ == Set(t"alpha", t"beta", t"delta"))

    test(m"annotatedFields is empty when no field carries the annotation"):
      annotatedFields[Part, number]
    . assert(_.nil)

    test(m"typeAnnotation reads the annotation on the type itself"):
      typeAnnotation[Play, number]
    . assert(_ == number(10))

    test(m"typeAnnotation is Unset for an unannotated type"):
      typeAnnotation[Person, number]
    . assert(_ == Unset)

    test(m"typeAnnotation is Unset for a type annotated with something else"):
      typeAnnotation[Play, unique]
    . assert(_ == Unset)

    test(m"a field without the queried annotation is not listed"):
      summon[Part is Annotated by unique].fields
    . assert(_ == Map(t"lines" -> Set(unique())))

    test(m"a named field without the annotation has an empty set"):
      summon[Part is Annotated by unique on "player"]()
    . assert(_.nil)

    test(m"naming a field which the type does not have does not compile"):
      demilitarize(summon[Part is Annotated on "costume"]()).map(_.message)
    . assert(_ == List(t"Part has no field costume; its fields are player, lines"))

    test(m"the names of a case class's fields are in declaration order"):
      summon[Letters is Dereferenceable to Int].names(Letters(1, 2, 3, 4))
    . assert(_ == List(t"alpha", t"beta", t"gamma", t"delta"))

    test(m"the members of a type are in declaration order"):
      Letters(1, 2, 3, 4).membersOfType[Int]
    . assert(_ == List(1, 2, 3, 4))

    test(m"the fields of an object are in declaration order"):
      summon[Example1.type is Dereferenceable to Int].names(Example1)
    . assert(_ == List(t"lines", t"night"))

    test(m"List map of fields of an object"):
      summon[Example1.type is Dereferenceable to Int].members(Example1)
    . assert(_ == Map(t"lines" -> 42, t"night" -> 12))

    test(m"Get all members of a particular type"):
      Example1.membersOfType[Int].to[Set]
    . assert(_ == Set(12, 42))

    // The discovered accessors are panopticon `Lens`es (#490), so they write as well as read.
    suite(m"Field accessors as lenses"):
      val dereferenceable = summon[Letters is Dereferenceable to Int]
      val letters = Letters(1, 2, 3, 4)

      test(m"a lens reads the field it names"):
        dereferenceable.lens(t"beta").let(_(letters))
      . assert(_ == 2)

      test(m"a lens writes the field it names, leaving the others"):
        dereferenceable.lens(t"beta").let(_.update(letters, 20))
      . assert(_ == Letters(1, 20, 3, 4))

      test(m"a lens modifies in place"):
        dereferenceable.lens(t"delta").let(_.modify(letters)(_*10))
      . assert(_ == Letters(1, 2, 3, 40))

      test(m"update through the typeclass"):
        dereferenceable.update(letters, t"alpha", 100)
      . assert(_ == Letters(100, 2, 3, 4))

      test(m"modify through the typeclass"):
        dereferenceable.modify(letters, t"gamma")(_ + 7)
      . assert(_ == Letters(1, 2, 10, 4))

      test(m"a name which is not a field has no lens"):
        dereferenceable.lens(t"epsilon")
      . assert(_.absent)

      // Reading is unchanged: every discovered field still reports, whether or not it is
      // writable, so nothing that depended on the read-only accessors changes.
      test(m"reading still covers every discovered field"):
        dereferenceable.members(letters)
      . assert(_ == Map(t"alpha" -> 1, t"beta" -> 2, t"gamma" -> 3, t"delta" -> 4))

      // An object's `val`s are not constructor parameters, so there is nothing to write: they
      // remain readable, and simply have no lens.
      test(m"a field which is not a constructor parameter is readable"):
        summon[Example1.type is Dereferenceable to Int].select(Example1, t"lines")
      . assert(_ == 42)

      test(m"a field which is not a constructor parameter has no lens"):
        summon[Example1.type is Dereferenceable to Int].lens(t"lines")
      . assert(_.absent)

      // A heterogeneous record dereferenced `to Any` (#1954): every field is readable, but none
      // can be written, since a `Person` or a `Long` field cannot accept an arbitrary `Any`.
      val heterogeneous = summon[Part is Dereferenceable to Any]
      val part = Part(Person(t"Viola", t"viola@example.com"), 7L)

      test(m"a heterogeneous record dereferences to Any"):
        // The values have no common type, so they are compared as text.
        heterogeneous.members(part).map(Universal.toString(_).tt)
      . assert(_ == Map(t"player" -> Universal.toString(part.player).tt, t"lines" -> t"7"))

      test(m"a field narrower than the yield type has no lens"):
        heterogeneous.lens(t"lines")
      . assert(_.absent)

      test(m"a field narrower than the yield type is not updated"):
        heterogeneous.update(part, t"lines", 8L)
      . assert(_ == Unset)

      // Finding an annotated field and then writing through it, which is what the name alone
      // could not do.
      test(m"an annotated field yields a lens onto itself"):
        val annotated = summon[Person is Annotated by ident]
        annotated.lens.update(Person(t"Viola", t"viola@example.com"), t"cesario@example.com")
      . assert(_ == Person(t"Viola", t"cesario@example.com"))

      test(m"an annotated field's lens reads it"):
        summon[Person is Annotated by ident].lens(Person(t"Viola", t"viola@example.com"))
      . assert(_ == t"viola@example.com")
