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

// When two values are the same. `Discernible` extends it with a hash which agrees, and is what
// a `Map` keeps its keys by; an `Equatable` alone serves whatever compares and never hashes.
// A type has equality only by an instance given for it, or derived; `Universal` is `==` and
// `##`, taken on trust where it is named, and never found.
object Equatable:
  // One instance for every type, which reads nothing of the type it is asked for: `==`, and
  // `##`, the equality and the hash the standard library's maps use. It is taken on trust
  // that the two agree for the type, as the language requires of every `equals` and
  // `hashCode`.
  object Universal extends Discernible.Derived[Any]:
    def digest(value: Any): Long = scala.Universal.hash(value).toLong
    def hash(value: Any): Long = Discernible.finish(scala.Universal.hash(value).toLong)

    def hash(value: Any, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, scala.Universal.hash(value).toLong))

    def equal(left: Any, right: Any): Boolean = scala.Universal.equal(left, right)
    def residual(left: Any, right: Any): Boolean = scala.Universal.equal(left, right)
    private[proscenium] override def native: Boolean = true

  // The instance of a union which no other serves: of one type with types of a single value
  // each, such as an `Optional`, it is made from that one type's; of types with distinct
  // runtime classes, it compares member by member (see `Discernible.fallback`). For any other
  // type it is a compile error which names the type. It is typed as a `Discernible`, and not
  // as the `Equatable` it also is, so that an instance given for a type is chosen over it
  // whichever of the two is asked for.
  inline given unions: [value] => (value is Discernible) = ${Discernible.fallback[value]}

  def apply[value](lambda: (value, value) -> Boolean): value is Equatable = new Equatable:
    type Self = value
    def equal(left: value, right: value): Boolean = lambda(left, right)

  // Values told apart by which object they are, and not by what they contain: two structurally
  // equal values in different places stay distinct, and a large value is never hashed through.
  // An identity hash differs from one run to the next, so these keys have no perfect map.
  object Identity extends Discernible.Derived[AnyRef]:
    def digest(value: AnyRef): Long = System.identityHashCode(value).toLong
    def hash(value: AnyRef): Long = Discernible.finish(System.identityHashCode(value).toLong)

    def hash(value: AnyRef, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, System.identityHashCode(value).toLong))

    def equal(left: AnyRef, right: AnyRef): Boolean = scala.Universal.eq(left, right)
    def residual(left: AnyRef, right: AnyRef): Boolean = scala.Universal.eq(left, right)

trait Equatable extends scala.caps.Pure:
  type Self
  def equal(left: Self, right: Self): Boolean

// The policies a map's keys can be kept by, other than the one found for their type: each is
// imported by name where a map is built.
package equalities:
  // By reference: `eq`, and the identity hash.
  given identityEquality: [key <: AnyRef] => (key is Discernible) =
    scala.Universal.cast[key is Discernible](Equatable.Identity)
