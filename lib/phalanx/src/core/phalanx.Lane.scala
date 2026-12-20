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
package phalanx

import vacuous.*

// A `Lane` stands, inside a `simd` lambda, for one element of a collection in every lane
// of a SIMD register at once. It is never constructed and its methods are never called:
// the lambda is read by a macro, which compiles each operation into a vector instruction, and
// into the same operation on a single element where vector instructions are not available. So
// the members below are the whole vocabulary of a loop body, and an expression which is not
// written with them is refused by the typer, not by the macro.
//
// Arithmetic is lane-wise and wraps at the width of the element, as the instruction does:
// `x*2` on bytes is a byte. That is the reason a lane is not typed as its element, whose own
// `*` gives an `Int`. A lane may be of bytes, shorts, ints, longs, floats or doubles; only
// floats and doubles are divided, and only the others have bitwise operations. It may also be
// of a type which is one of those underneath, and is `Broadcastable`, such as Hypotenuse's
// `U8`: the lane is then of the primitive's instructions, ordered as the type says.
@unexported
object Lane:
  // What may stand on the right of an operator: another lane, or a value which is the same in
  // every lane and is evaluated once, before the loop. An overload for each would stop a
  // literal from narrowing to the element's type, so the alternatives are a union, and whether
  // a value suits the lanes it meets is checked when the lambda is read. A value of the
  // element's own type is not among them, since a union cannot have a member which is not yet
  // known: each operator has a second form which takes one.
  type Operand[element] = Lane[element] | Byte | Short | Int | Long | Float | Double | Char

sealed abstract class Lane[element]:
  def + (right: Lane.Operand[element]): Lane[element]
  def - (right: Lane.Operand[element]): Lane[element]
  def * (right: Lane.Operand[element]): Lane[element]
  def / (right: Lane.Operand[element]): Lane[element]
  def & (right: Lane.Operand[element]): Lane[element]
  def | (right: Lane.Operand[element]): Lane[element]
  def ^ (right: Lane.Operand[element]): Lane[element]

  // The same, of an operand of the element's own type.
  @targetName("add")
  def + (right: element): Lane[element]

  @targetName("subtract")
  def - (right: element): Lane[element]

  @targetName("multiply")
  def * (right: element): Lane[element]

  @targetName("divide")
  def / (right: element): Lane[element]

  @targetName("conjoin")
  def & (right: element): Lane[element]

  @targetName("disjoin")
  def | (right: element): Lane[element]

  @targetName("exclude")
  def ^ (right: element): Lane[element]

  def unary_- : Lane[element]
  def unary_~ : Lane[element]

  // The bits of each element moved up or down by a number of places, which is written in the
  // loop: `x >>> 4`. They are moved within the element's own width, so the upper half of a
  // byte moved down is its lower half, and nothing else. `>>` keeps the sign bit in the places
  // left empty, and `>>>` leaves noughts there.
  def << (places: Int): Lane[element]
  def >> (places: Int): Lane[element]
  def >>> (places: Int): Lane[element]

  // The bits of each element turned round by a number of places, which is written in the loop:
  // those moved out of one end come back in at the other, within the element's own width, so
  // `x.rotateRight(8)` on ints moves the lowest byte to the top. Only lanes with bitwise
  // operations are rotated.
  def rotateLeft(places: Int): Lane[element]
  def rotateRight(places: Int): Lane[element]

  // The lesser and the greater of two elements, in the order of the element's type, which is
  // that of unsigned numbers for an unsigned type; and the size of each element, which is its
  // negation if it is negative. The size of the most negative number wraps to itself, as its
  // negation does, and the elements of an unsigned type have no size other than themselves, so
  // `abs` is not for them.
  def min(right: Lane.Operand[element]): Lane[element]
  def max(right: Lane.Operand[element]): Lane[element]

  @targetName("minElement")
  def min(right: element): Lane[element]

  @targetName("maxElement")
  def max(right: element): Lane[element]

  def abs: Lane[element]

  // Addition and subtraction which stop at the least and the greatest number the element's type
  // has, instead of wrapping past them: `250 + 10` is 255 in a lane of unsigned bytes. Signed or
  // unsigned as the type is; only for lanes of whole numbers.
  def saturatingAdd(right: Lane.Operand[element]): Lane[element]
  def saturatingSubtract(right: Lane.Operand[element]): Lane[element]

  @targetName("saturatingAddElement")
  def saturatingAdd(right: element): Lane[element]

  @targetName("saturatingSubtractElement")
  def saturatingSubtract(right: element): Lane[element]

  def == (right: Lane.Operand[element]): Mask
  def != (right: Lane.Operand[element]): Mask
  def < (right: Lane.Operand[element]): Mask
  def <= (right: Lane.Operand[element]): Mask
  def > (right: Lane.Operand[element]): Mask
  def >= (right: Lane.Operand[element]): Mask

  @targetName("equal")
  def == (right: element): Mask

  @targetName("unequal")
  def != (right: element): Mask

  @targetName("less")
  def < (right: element): Mask

  @targetName("lessOrEqual")
  def <= (right: element): Mask

  @targetName("greater")
  def > (right: element): Mask

  @targetName("greaterOrEqual")
  def >= (right: element): Mask

  // The running total: the lane of the totals of the elements up to and including each one.
  // It wraps as the element's arithmetic does, and a running total of floats or doubles
  // needs the permit which their total does.
  def totals: Lane[element]

  // What a table has for each element: the entry of the table which the low four bits of the
  // element number. A table has sixteen entries: one with fewer is nought beyond its end, and
  // one with more is not read beyond its sixteenth. The table is the same for every element.
  // Only a lane of bytes is looked up.
  def lookup(table: Array[element]^{}): Lane[element]

  // The same, of a table of `2^bits` entries, numbered by the element's low `bits` bits: a
  // number from one to six, written in the loop, so `x.lookup(alphabet, 6)` maps each of 64
  // values to the entry of a table of 64.
  def lookup(table: Array[element]^{}, bits: Int): Lane[element]

  // The lane of another type which each element is as a number of that type: what the same
  // conversion of the element gives, so a whole number which is too large for the type loses
  // its upper bits, and a fraction is cut off. An element of a type which is unsigned is
  // converted as the number it stands for.
  //
  // A loop works in one type, and these are how a collection of another takes part in it. An
  // element is converted as it is loaded, `bytes.simd(b => b.int.total)`, which here keeps
  // the total from wrapping at eight bits; and what a loop stores is converted as it is
  // stored, `x() = (a + b).byte`. Nothing else is converted.
  def byte: Lane[Byte]
  def short: Lane[Short]
  def int: Lane[Int]
  def long: Lane[Long]
  def float: Lane[Float]
  def double: Lane[Double]

  // The position of each element, counted from where the loop began, as a lane of the same
  // type as this one: `x() = x.index` numbers the elements of a collection. It wraps, or is
  // rounded, as any number that large is when it is made a number of that type, so a lane of
  // bytes is at position 0 again after 256 elements.
  def index: Lane[element]

  // The neighbors of each element: the element of the same collection which is `distance`
  // before it, or after it. Where there is none, because that would be before the first
  // element of the loop or after its last, the neighbor is nought. The distance is the same
  // for every element, and is evaluated once. Only an element of a collection has
  // neighbors, not a value made from one; and a collection whose neighbors are read
  // cannot be stored into by the same loop.
  def earlier(distance: Int): Lane[element]
  def later(distance: Int): Lane[element]

  // One of each group of the collection's elements: the lane of every `count`th element,
  // beginning with the first, or with the one which is `start` after it. A loop which takes
  // a collection so has one position for each whole group of `count` elements, and that many
  // elements of it at each: `pairs.every(2)` and `pairs.every(2, 1)` are the first and the
  // second of each pair. It is how a loop gives fewer elements than it reads, or more: two
  // digits become one byte, or one byte two digits. A store into such a lane,
  // `x.every(2)() = y`, is of that one of each group. Both numbers are written in the loop;
  // a collection is taken in groups of one size, and then its lane is used only so.
  def every(count: Int): Lane[element]
  def every(count: Int, start: Int): Lane[element]

  // The lane of the elements of another type which the bytes of a collection of bytes are:
  // each two, four or eight of them, as that type has, taken as one element, with the least
  // significant byte first or the most. `bytes.simd(_.littleEndian[Int].total)` totals the
  // ints which a collection of bytes holds. The loop takes the collection in groups of that
  // many bytes, as `every` does, and has one position for each whole group. A store into
  // such a lane, `x.bigEndian[Int]() = y`, is of the bytes of each element. The element is
  // converted as it is loaded, as an element of a collection is: `x.bigEndian[Short].int`.
  def littleEndian[target]: Lane[target]
  def bigEndian[target]: Lane[target]

  // The lane of only those elements which satisfy a condition. It is not an operand: it is
  // reduced, to the sum, the least, the greatest or a bitwise reduction of the elements there; or
  // swept, into an array of just those elements; or stored, where the condition holds.
  def filter(condition: Mask): Lane[element]

  // The store, `x() = x + y`: the element of the lane's collection becomes the value. Reading
  // the lane after the store still gives the element that was loaded, so the order of a loop's
  // statements does not matter. The reference to the collection must be exclusive.
  def update(value: Lane.Operand[element]): Unit

  @targetName("store")
  def update(value: element): Unit

  // The reductions: each makes the value of the loop from every element, and so may only be
  // what the lambda gives, alone or in a tuple. The sum wraps, as the additions do; the least
  // and greatest of no elements are `Unset`.
  def total: element
  def minimum: Optional[element]
  def maximum: Optional[element]

  // The bitwise reductions: the `&`, the `|` and the `^` of every element. Of no elements, they
  // are what changes nothing: every bit set, for `conjunction`, and none, for the others. Only
  // lanes with bitwise operations are reduced so.
  def conjunction: element
  def disjunction: element
  def exclusion: element

  // The lane's values as a collection of their own, as long as the shortest in the loop. It
  // can only be the whole of what the lambda gives.
  def sweep: Array[element]^{}
