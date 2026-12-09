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

// Equality as an operator. Under `-Zbare-equality` no type has `==` or `!=` as a member, and a
// comparison is whichever of these applies: for a primitive or a string, the comparison the
// member made, with nothing between; for any other type, the one its `Discernible` instance
// makes. Both operands are of one type, so that a comparison written either way round is the
// same comparison.

extension (inline left: Int)
  transparent inline def ==(inline right: Int): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Int): Boolean = !scala.Universal.equal(left, right)

extension (inline left: Long)
  transparent inline def ==(inline right: Long): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Long): Boolean = !scala.Universal.equal(left, right)

extension (inline left: Boolean)
  transparent inline def ==(inline right: Boolean): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Boolean): Boolean = !scala.Universal.equal(left, right)

extension (inline left: String)
  transparent inline def ==(inline right: String): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: String): Boolean = !scala.Universal.equal(left, right)

// SPIKE: a value narrower than an `Int` is compared as an `Int`, with whatever widens to one, as
// the members allowed; a second overload for its own type would be ambiguous for a literal.

extension (inline left: Short)
  transparent inline def ==(inline right: Int): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Int): Boolean = !scala.Universal.equal(left, right)

extension (inline left: Byte)
  transparent inline def ==(inline right: Int): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Int): Boolean = !scala.Universal.equal(left, right)

extension (inline left: Char)
  transparent inline def ==(inline right: Int): Boolean = scala.Universal.equal(left, right)
  transparent inline def !=(inline right: Int): Boolean = !scala.Universal.equal(left, right)

// A floating-point number has two equalities, and `==` is neither. Two numbers are `identical`
// if they are the same number: a NaN is itself, and zero is not negative zero; this is the
// equality of `Double is Discernible`, and the one a map or a set keys by. Two numbers
// `coincide` if IEEE 754 compares them equal: zero coincides with negative zero, and a NaN with
// nothing, itself included, so it is not an equivalence.

// SPIKE: `==` warns for the census; the ruling is a compile error naming the two operations
extension (inline left: Double)
  inline def ==(inline right: Double): Boolean = ${Spike.float('left, 'right)}
  inline def !=(inline right: Double): Boolean = ${Spike.unfloat('left, 'right)}

  inline def identical(inline right: Double): Boolean =
    scala.Universal.equal(Discernible.word(left), Discernible.word(right))

  inline def coincides(inline right: Double): Boolean = scala.Universal.equal(left, right)

extension (inline left: Float)
  inline def ==(inline right: Float): Boolean = ${Spike.float('left, 'right)}
  inline def !=(inline right: Float): Boolean = ${Spike.unfloat('left, 'right)}

  inline def identical(inline right: Float): Boolean =
    scala.Universal.equal(Discernible.word(left), Discernible.word(right))

  inline def coincides(inline right: Float): Boolean = scala.Universal.equal(left, right)

// The instance may be one for a supertype of the operands' type, so that two values of a variant
// are compared as the sum they belong to.
extension [value](left: value)
  def ==(right: value)(using discernible: Discernible { type Self >: value }): Boolean =
    discernible.equal(left, right)

  def !=(right: value)(using discernible: Discernible { type Self >: value }): Boolean =
    !discernible.equal(left, right)

// Whether a value is `null`, which is not a comparison of two values of a type: it is what
// tells the compiler, under `-Yexplicit-nulls`, that the value is not `null` afterwards.
extension [value](inline left: value | Null)
  transparent inline def ==(inline right: Null): Boolean = scala.Universal.equal(left, null)
  transparent inline def !=(inline right: Null): Boolean = !scala.Universal.equal(left, null)
