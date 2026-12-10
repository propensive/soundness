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

// The first opaque collection alias: an immutable indexed sequence backed by `Vector`, whose
// members are deliberately invisible — its API is the typeclass-driven extension surface
// (`Applicable`, `Countable`, `Traversable`, `Reshapable`, `Convertible`, …), which is total.
// The companion holds only construction, the `stdlib` bridge, pattern support and the `Seq`
// conversion (for vararg splices and stdlib-boundary interop); operations live with their
// typeclasses. The boundary functions cast (`asInstanceOf`): under capture checking an identity
// ascription fails box adaptation when the element type captures.
// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(Sequence)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object Sequence extends scala.caps.Pure:
  // Element by element, in order, by the instance of the elements or of a supertype of them.
  given discernible: [element] => (element: Aggregate.Part[element])
  =>  (Sequence[element] is Discernible) =

    new Aggregate.Sequential[Sequence[element]](element)

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[element](vector: sci.Vector[element]): Sequence[element] =
    Universal.cast[Sequence[element]](vector)

  def apply[element](elements: element*): Sequence[element] = of(sci.Vector(elements*))

  // The branded literal constructors; see `List.apply`.
  def apply[element](e1: element): Sequence[element] & Populated =
    populated(sci.Vector(e1))

  def apply[element](e1: element, e2: element): Sequence[element] & Populated =
    populated(sci.Vector(e1, e2))

  def apply[element](e1: element, e2: element, e3: element): Sequence[element] & Populated =
    populated(sci.Vector(e1, e2, e3))

  def apply[element](e1: element, e2: element, e3: element, e4: element)
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element)
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element, e6: element)
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7, e8))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7, e8, e9))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7, e8, e9, e10))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element, e12: element )
  :   Sequence[element] & Populated =

    populated(sci.Vector(e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12))

  // See `List.populated`.
  private def populated[element](vector: sci.Vector[element]): Sequence[element] & Populated =
    Universal.cast[Sequence[element] & Populated](vector)

  def empty[element]: Sequence[element] = of(sci.Vector.empty[element])

  // The parameter is capturing (`^`): iterators produced by the transforming operations capture
  // their lambdas, and a pure parameter type would reject them. It is consumed eagerly here.
  // A branded sequence (`& Populated`, as the literal constructors mint) compares with a plain one:
  // `CanEqual` is sought in the companions of the compared types, and the brand, a refinement of
  // `Any`, contributes no companion, so the equalities live here rather than at package level.
  given populatedEquality: [left, right] => CanEqual[Sequence[left] & Populated, Sequence[right]] =
    CanEqual.derived

  given populatedEqualityReversed: [left, right]
  =>  CanEqual[Sequence[left], Sequence[right] & Populated] =
    CanEqual.derived

  def from[element](elements: IterableOnce[element]^): Sequence[element] =
    of(sci.Vector.from(elements))

  // Allocate → mutate → freeze, for a sequence, as `List.build` is for a list: the block is
  // lent an exclusive `Builder` to append to, and what it has appended comes back as an
  // ordinary immutable `Sequence`, in the order it arrived —
  //     Sequence.build[Int]: sequence =>
  //       sequence.add(8)
  def build[element](lambda: Builder[element]^ => Unit): Sequence[element] =
    val builder: Builder[element]^ = new Builder[element]()
    lambda(builder)
    of(builder.result())

  // The sequence while it is being filled. Only an exclusive reference can append to it, and
  // the only one there is belongs to the block `build` runs.
  final class Builder[element] private[proscenium] () extends scala.caps.Mutable:
    private val buffer: scala.collection.mutable.Builder[element, sci.Vector[element]] =
      sci.Vector.newBuilder[element]

    private var count: Int = 0

    def size: Int = count

    update def add(element: element): Unit =
      buffer.addOne(element)
      count += 1

    private[proscenium] update def result(): sci.Vector[element] = buffer.result()

  def unapplySeq[element](sequence: Sequence[element]): Option[Seq[element]] = Some(sequence.stdlib)

  // Deliberately NO `Conversion[Sequence[e], Seq[e]]`: with `implicitConversions` enabled
  // globally, such a conversion applies at *member selection* too, silently re-exposing the
  // entire partial `Seq` surface (`sequence.head` would compile again). Vararg splices work
  // directly (`f(sequence*)`) via proscala's `spliceopaque` feature (3.9.0-RC1-p5+), which
  // pierces an opaque alias over a Seq/Array at splice positions only; other `Seq`-boundary
  // crossings use the explicit, greppable bridge (`sequence.stdlib`).

  extension [element](sequence: Sequence[element])
    inline def stdlib: sci.Vector[element] = Universal.cast[sci.Vector[element]](sequence)

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [element: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Sequence[element]]:
    def apply(sequence: Sequence[element])(using scala.quoted.Quotes)
    :   scala.quoted.Expr[Sequence[element]] =

      '{Sequence.from(${scala.quoted.Expr.ofList(sequence.toList.map(scala.quoted.Expr(_)))})}

  given fromExpr: [element: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  scala.quoted.FromExpr[Sequence[element]]:
    def unapply(expr: scala.quoted.Expr[Sequence[element]])(using scala.quoted.Quotes)
    :   Option[Sequence[element]] =

      expr match
        case '{Sequence.from($elements: sci.List[`element`])} =>
          scala.quoted.FromExpr.ListFromExpr[element].unapply(elements).map(Sequence.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` for the rationale. Within this file the opaque alias is transparent.
  def size[element](sequence: Sequence[element]): Int = sequence.length
  def nil[element](sequence: Sequence[element]): Boolean = sequence.isEmpty
  def head[element](sequence: Sequence[element]): element = sequence.head
  def tail[element](sequence: Sequence[element]): Sequence[element] = sequence.tail
  def last[element](sequence: Sequence[element]): element = sequence.last
  def lead[element](sequence: Sequence[element]): Sequence[element] = sequence.init
  def at[element](sequence: Sequence[element], index: Int): element = sequence(index)

  def define[element](sequence: Sequence[element], index: Int, value: element)
  :   Sequence[element] =

    sequence.updated(index, value)

  def has[element](sequence: Sequence[element], value: element)
    ( using discernible: element is Discernible )
  :   Boolean =

    sequence.exists(discernible.equal(_, value))

  def drop[element](sequence: Sequence[element], count: Int): Sequence[element] =
    sequence.drop(count)

  def append[element](sequence: Sequence[element], value: element): Sequence[element] =
    sequence.appended(value)

  def prepend[element](sequence: Sequence[element], value: element): Sequence[element] =
    sequence.prepended(value)

  def concat[element](left: Sequence[element], right: Sequence[element]): Sequence[element] =
    left ++ right

  // Multiset intersection and difference, in the left operand's order: an element of `right`
  // accounts for at most one equal element of `left`.
  def intersect[element](left: Sequence[element], right: Sequence[element])
    ( using element is Discernible )
  :   Sequence[element] =

    Multiset.select(left.iterator, right.iterator, true, sci.Vector.newBuilder[element])

  def except[element](left: Sequence[element], right: Sequence[element])
    ( using element is Discernible )
  :   Sequence[element] =

    Multiset.select(left.iterator, right.iterator, false, sci.Vector.newBuilder[element])

  def invert[element](sequence: Sequence[element]): Sequence[element] = sequence.reverse

  def map[element, element2](sequence: Sequence[element], lambda: element => element2)
  :   Sequence[element2] =

    sequence.map(lambda)

  def slice[element](sequence: Sequence[element], from: Int, until: Int): Sequence[element] =
    sequence.slice(from, until)

  def iterator[element](sequence: Sequence[element]): Iterator[element] = sequence.iterator

  // Subtype-parametric so branded sequences splat too.
  given sequenceIsSpreadable: [element, sequence <: Sequence[element]]
  =>  ( Spreadable[sequence] { type Out = sci.Vector[element] } ) =
    new Spreadable[sequence]:
      type Out = sci.Vector[element]
      def spread(value: sequence): sci.Vector[element] = value

opaque type Sequence[+element] = sci.Vector[element]
