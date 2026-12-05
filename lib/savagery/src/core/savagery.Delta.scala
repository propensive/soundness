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
package savagery

import anticipation.*
import gossamer.*
import mosquito.*
import prepositional.*
import spectacular.*
import symbolism.*

object Delta:
  def apply(dx: Float, dy: Float): Delta = Delta(Vector((dx, dy)))

  // The four unit steps, in SVG's top-origin coordinates: `Up` decreases y.
  val Up:    Delta = Delta(0.0f, -1.0f)
  val Down:  Delta = Delta(0.0f, 1.0f)
  val Left:  Delta = Delta(-1.0f, 0.0f)
  val Right: Delta = Delta(1.0f, 0.0f)

  given showable: Delta is Showable =
    delta => t"${String.valueOf(delta.dx).nn} ${String.valueOf(delta.dy).nn}"

  // Labelled like `Point`'s, but with the `dx`/`dy` names which distinguish a displacement from
  // the absolute position it would otherwise render identically to.
  given inspectable: [delta <: Delta] => delta is Inspectable = delta =>
    t"Delta(dx:${delta.dx.inspect} ╱ dy:${delta.dy.inspect})"

  given addable: Delta is Addable by Delta to Delta = Addable: (left, right) =>
    Delta(left.dx + right.dx, left.dy + right.dy)

  given subtractable: Delta is Subtractable by Delta to Delta = Subtractable: (left, right) =>
    Delta(left.dx - right.dx, left.dy - right.dy)

  given negatable: Delta is Negatable to Delta = Negatable: delta => Delta(-delta.dx, -delta.dy)

  given multiplicableFloat: Float is Multiplicable by Delta to Delta = Multiplicable:
    (scalar, delta) => Delta(scalar*delta.dx, scalar*delta.dy)

  given multiplicableDouble: Double is Multiplicable by Delta to Delta = Multiplicable:
    (scalar, delta) => Delta((scalar*delta.dx).toFloat, (scalar*delta.dy).toFloat)

  given multiplicableInt: Int is Multiplicable by Delta to Delta = Multiplicable:
    (scalar, delta) => Delta(scalar*delta.dx, scalar*delta.dy)

  given multiplicableByFloat: Delta is Multiplicable by Float to Delta = Multiplicable:
    (delta, scalar) => Delta(delta.dx*scalar, delta.dy*scalar)

  given multiplicableByDouble: Delta is Multiplicable by Double to Delta = Multiplicable:
    (delta, scalar) => Delta((delta.dx*scalar).toFloat, (delta.dy*scalar).toFloat)

  given multiplicableByInt: Delta is Multiplicable by Int to Delta = Multiplicable:
    (delta, scalar) => Delta(delta.dx*scalar, delta.dy*scalar)

final case class Delta(vector: Vector[Float, 2]):
  def dx: Float = vector.element(0)
  def dy: Float = vector.element(1)
