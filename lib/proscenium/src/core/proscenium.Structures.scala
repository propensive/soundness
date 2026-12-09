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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

import scala.collection.immutable as sci

// SPIKE: instances for the structures a value is made of, each from the instances of its
// parts. They are written plainly, to find out how the search for them behaves: the hashing
// is not what the real ones would do.
object Structures:
  type Part[part] = Discernible { type Self >: part }

  abstract class Structure[self] extends Discernible.Derived[self]:
    def hash(value: self): Long = Discernible.finish(digest(value))
    def hash(value: self, seed: Long): Long = Discernible.finish(Discernible.step(seed, digest(value)))
    def residual(left: self, right: self): Boolean = equal(left, right)

  final class Elementwise[self](element: Discernible) extends Structure[self]:
    private val each = scala.Universal.cast[Discernible.Derived[Any]](element)

    def digest(value: self): Long =
      scala.Universal.cast[sci.Iterable[Any]](value).foldLeft(0L): (state, next) =>
        Discernible.step(state, each.digest(next))

    def equal(left: self, right: self): Boolean =
      val lefts = scala.Universal.cast[sci.Iterable[Any]](left).iterator
      val rights = scala.Universal.cast[sci.Iterable[Any]](right).iterator
      var same = true
      while same && lefts.hasNext && rights.hasNext do same = each.equal(lefts.next(), rights.next())
      same && !lefts.hasNext && !rights.hasNext

  // Order does not matter. SPIKE: membership is the standard library's.
  final class Unordered[self](element: Discernible) extends Structure[self]:
    private val each = scala.Universal.cast[Discernible.Derived[Any]](element)

    def digest(value: self): Long =
      scala.Universal.cast[sci.Iterable[Any]](value).foldLeft(0L)(_ + each.digest(_))

    def equal(left: self, right: self): Boolean =
      val lefts = scala.Universal.cast[sci.Set[Any]](left)
      val rights = scala.Universal.cast[sci.Set[Any]](right)
      lefts.size == rights.size && lefts.forall(rights.contains(_))

  final class Keyed[self](key: Discernible, value: Discernible) extends Structure[self]:
    private val keys = scala.Universal.cast[Discernible.Derived[Any]](key)
    private val values = scala.Universal.cast[Discernible.Derived[Any]](value)

    def digest(map: self): Long =
      scala.Universal.cast[sci.Map[Any, Any]](map).foldLeft(0L): (state, entry) =>
        state + Discernible.step(keys.digest(entry(0)), values.digest(entry(1)))

    def equal(left: self, right: self): Boolean =
      val lefts = scala.Universal.cast[sci.Map[Any, Any]](left)
      val rights = scala.Universal.cast[sci.Map[Any, Any]](right)

      lefts.size == rights.size && lefts.forall: entry =>
        rights.get(entry(0)) match
          case scala.Some(other) => values.equal(entry(1), other)
          case _                 => false

  final class Fieldwise[self](parts: sci.Vector[Discernible]) extends Structure[self]:
    def digest(value: self): Long =
      val product = scala.Universal.cast[scala.Product](value)
      var state = 0L
      var index = 0
      while index < parts.length do
        val each = scala.Universal.cast[Discernible.Derived[Any]](parts(index))
        state = Discernible.step(state, each.digest(product.productElement(index)))
        index += 1
      state

    def equal(left: self, right: self): Boolean =
      val lefts = scala.Universal.cast[scala.Product](left)
      val rights = scala.Universal.cast[scala.Product](right)
      var same = true
      var index = 0
      while same && index < parts.length do
        val each = scala.Universal.cast[Discernible.Derived[Any]](parts(index))
        same = each.equal(lefts.productElement(index), rights.productElement(index))
        index += 1
      same

  // A union of singletons and at most one other type: a singleton is itself and nothing else.
  final class Singular[self]
    ( rest: Discernible | Null, singles: sci.Vector[AnyRef], nullable: Boolean )
  extends Structure[self]:
    private val each = scala.Universal.cast[Discernible.Derived[Any] | Null](rest)

    private def single(value: Any): Boolean =
      var index = 0
      var found = nullable && scala.Universal.equal(value, null)
      while !found && index < singles.length do
        found = scala.Universal.eq(scala.Universal.cast[AnyRef | Null](value), singles(index))
        index += 1
      found

    def digest(value: self): Long =
      if single(value) || each == null
      then System.identityHashCode(value).toLong else each.nn.digest(value)

    def equal(left: self, right: self): Boolean =
      if single(left) || single(right) || each == null
      then scala.Universal.eq
        (scala.Universal.cast[AnyRef | Null](left), scala.Universal.cast[AnyRef | Null](right))
      else each.nn.equal(left, right)

  object Units extends Structure[Unit]:
    def digest(value: Unit): Long = 0L
    def equal(left: Unit, right: Unit): Boolean = true

// The instances themselves, inherited by `Discernible`'s companion so that those written
// there are preferred.
trait StructuralInstances:
  import Structures.*

  given unit: (Unit is Discernible) = Units

  given list: [element] => (element: Part[element]) => (List[element] is Discernible) =
    Elementwise(element)

  given sequence: [element] => (element: Part[element]) => (Sequence[element] is Discernible) =
    Elementwise(element)

  given set: [element] => (element: Part[element]) => (Set[element] is Discernible) =
    Unordered(element)

  given map: [key, value] => (key: Part[key], value: Part[value])
  =>  (Map[key, value] is Discernible) =
    Keyed(key, value)

  given tuple2: [a, b] => (a: Part[a], b: Part[b]) => ((a, b) is Discernible) =
    Fieldwise(sci.Vector(a, b))

  given tuple3: [a, b, c] => (a: Part[a], b: Part[b], c: Part[c]) => ((a, b, c) is Discernible) =
    Fieldwise(sci.Vector(a, b, c))

  given tuple4: [a, b, c, d] => (a: Part[a], b: Part[b], c: Part[c], d: Part[d])
  =>  ((a, b, c, d) is Discernible) =
    Fieldwise(sci.Vector(a, b, c, d))

  given tuple5: [a, b, c, d, e] => (a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e])
  =>  ((a, b, c, d, e) is Discernible) =
    Fieldwise(sci.Vector(a, b, c, d, e))

  given tuple6: [a, b, c, d, e, f]
  =>  (a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f])
  =>  ((a, b, c, d, e, f) is Discernible) =
    Fieldwise(sci.Vector(a, b, c, d, e, f))
