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

import hypotenuse.*
import prepositional.*

// What can be the element of a lane, beside the primitive numbers themselves: a type which is
// one of them underneath, and can therefore be broadcast, one value to every lane of a
// register. `Form` is the primitive it is: `U8 is Broadcastable in Byte`. An instance is one of
// three kinds, which say what its values are, since that is not the primitive's to say: a
// `U8` of 200 is the byte -56, and is greater than a `U8` of 100; and a `B8` is eight bits,
// which are not a number at all.
//
// An instance promises that its type is erased to its form, as an opaque alias of a primitive
// is: a loop reads an array of the one as an array of the other. That is all it has to say,
// so it has no members; a loop over `Array[U8]` is compiled as a loop over bytes whose
// comparisons, least and greatest are unsigned.
object Broadcastable:
  // A type whose values are ordered as its form's are.
  trait Signed extends Broadcastable

  // A type whose values are ordered as the unsigned numbers with its form's bits.
  trait Unsigned extends Broadcastable

  // A type whose values are patterns of bits, and not numbers. A lane of them has the
  // bitwise operations and equality, and nothing which would treat a pattern as a number: no
  // arithmetic, no order, no total, least or greatest, and no conversion to a number.
  trait Bitwise extends Broadcastable

  private def signed[self, form]: self is Signed in form =
    new Signed { type Self = self; type Form = form }

  private def unsigned[self, form]: self is Unsigned in form =
    new Unsigned { type Self = self; type Form = form }

  private def bitwise[self, form]: self is Bitwise in form =
    new Bitwise { type Self = self; type Form = form }

  // Hypotenuse's numbers. Their companions cannot hold these, since Hypotenuse is below
  // Phalanx, so they are here, in the typeclass's.
  given u8: U8 is Unsigned in Byte = unsigned
  given u16: U16 is Unsigned in Short = unsigned
  given u32: U32 is Unsigned in Int = unsigned
  given u64: U64 is Unsigned in Long = unsigned
  given s8: S8 is Signed in Byte = signed
  given s16: S16 is Signed in Short = signed
  given s32: S32 is Signed in Int = signed
  given s64: S64 is Signed in Long = signed
  given b8: B8 is Bitwise in Byte = bitwise
  given b16: B16 is Bitwise in Short = bitwise
  given b32: B32 is Bitwise in Int = bitwise
  given b64: B64 is Bitwise in Long = bitwise
  given f32: F32 is Signed in Float = signed
  given f64: F64 is Signed in Double = signed

trait Broadcastable extends Typeclass, Formal
