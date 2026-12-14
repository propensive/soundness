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
package serpentine

import scala.compiletime.*, ops.int.*

import anticipation.*
import denominative.*
import distillate.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object Relative:
  @targetName("Up")
  object ^

  @targetName("Self")
  object ? extends Ascent(0):
    type Topic = Zero
    type Limit = 0


  def apply[filesystem, topic <: Tuple, limit <: Int](ascent: Int, descent: Text*)
  :   Relative of topic on filesystem under limit =

    new Relative(ascent, descent):
      type Plane = filesystem
      type Topic = topic
      type Limit = limit


  private def conversion[from, to](fn: from -> to) =
    new Conversion[from, to]:
      def apply(from: from): to = fn(from)

  // As for a `Path`, each name is checked with the plane's `Admissible`, which the decoder
  // retains: the parent's name is read as a step of ascent only where it leads the text, and
  // is refused anywhere after a name.
  given decodable: [filesystem: Filesystem]
  =>  ( admissible: (Text is Admissible on filesystem)^ )
  =>  ( ((Relative on filesystem) is Decodable in Text)^{admissible} ) =
    text =>
      if text == filesystem.self then ? else
        text.cut(filesystem.separator).stdlib.pipe: parts =>
          (if parts.last == t"" then parts.init else parts).pipe: parts =>
            if parts.isEmpty then Relative(0) else
              (if parts.head == filesystem.self then parts.tail else parts).pipe: parts =>
                val ascent = parts.takeWhile(_ == filesystem.parent).length
                val descent = parts.drop(ascent).reverse
                descent.foreach(admissible.check(_))

                Relative(ascent, descent*)

  inline given conversion: [topic, ascent <: Int, filesystem]
  =>  Conversion[Relative of topic under ascent, Relative of topic under ascent on filesystem] =

    conversion(_.on[filesystem])

  given encodable: [filesystem: Filesystem] => Relative on filesystem is Encodable in Text =
    relative =>
      if relative.descent.nil then
        if relative.ascent == 0 then filesystem.self
        else List.fill(relative.ascent)(filesystem.parent).join(filesystem.separator)
      else
        val ascender = filesystem.parent+filesystem.separator
        relative
        . descent
        . stdlib
        . reverse
        . join(ascender*relative.ascent, filesystem.separator, t"")

  given showable: [filesystem: Filesystem, relative <: Relative on filesystem]
  =>  relative is Showable =

    _.encode

  // Both the `Showable` and the `Encodable` above need a `Filesystem` to supply the separator
  // and the parent and self names, and a `Relative` which has not been qualified with a
  // filesystem has neither; a debug rendering, though, must always be available. Inspection
  // therefore uses the POSIX-like notation which every filesystem's own notation is read
  // against — `..` for each step of ascent, `/` between segments, `.` for the self-relative
  // path — regardless of the filesystem the value is (or is not) qualified with.
  given inspectable: [relative <: Relative] => relative is Inspectable = relative =>
    if relative.descent.nil then
      if relative.ascent == 0 then t"." else List.fill(relative.ascent)(t"..").join(t"/")
    else
      relative.descent.reverse.join(t"../"*relative.ascent, t"/", t"")

  // The explicit type ascription after this method is used to force silent failure of this `given`
  // definition, so that contextual search can continue normally if it fails. This would not be the
  // case for a non-`transparent` `inline given`, which would cause contextual resolution to fail.
  // However, we do not wish the return type to be refined further, as would typically be the case
  // for a `transparent` method.
  transparent inline given quotient: [filesystem, relative <: (Relative on filesystem) | Text]
  =>  relative is Quotient =

    relative0 =>
      relative0 match
        case _: Relative =>
          val relative = Universal.cast[Relative on filesystem](relative0)

          val descent0 = relative.descent.stdlib

          if descent0.length < 2 then None
          else if descent0.length == 2 then Some((descent0(1), descent0(0)))
          else Some((descent0.last, Relative(0, descent0.init*)))

        case _ =>
          None

  :   relative is Quotient of Text over (Relative on filesystem) | Text

case class Relative(ascent: Int, descent: List[Text] = Nil) extends Planar, Topical, Limited
derives Discernible:
  type Topic <: Tuple
  type Limit <: Int

  // Paths are shallow, so counting the descent by walking it is cheap.
  def delta: Int =
    import proscenium.dysasymptotics.linearSize
    descent.size - ascent

  def name: Optional[Text] = descent.head
  def self: Boolean = ascent == 0 && descent == Nil

  transparent inline def rename(lambda: (Text aka "prior") ?=> Text): Optional[Relative] =
    descent.head.let: prior => parent / lambda(using prior.aka["prior"])

  private inline def check[topic, filesystem](path: List[Text]): Unit =
    inline scala.compiletime.erasedValue[topic] match
      case _: (head *: tail) =>
        path match
          case first :: rest =>
            Admissible.admit[head, filesystem](first)
            check[tail, filesystem](rest).unit

          case _ =>
            ()

      case EmptyTuple =>
        ()

      case _ =>
        path.each(infer[Text is Admissible on filesystem].check(_))

  inline def on[filesystem]: Relative of Topic under Limit on filesystem =
    summonFrom:
      case compliant: (Plane is Compliant on `filesystem`) =>
        Universal.cast[Relative of Topic under Limit on filesystem](this)

      case _ =>
        check[Topic, filesystem](descent)
        Universal.cast[Relative of Topic under Limit on filesystem](this)

  inline def unqualified: Relative of Topic under Limit = this

  transparent inline def parent = inline scala.compiletime.erasedValue[Topic] match
    case head *: tail =>
      descent match
        case _ :: rest => Relative[Plane, tail.type, Limit](ascent, rest*)
        case _         => Relative[Plane, tail.type, Limit](ascent)

    case EmptyTuple   => Relative[Plane, Zero, S[Limit]](ascent)

    case _ =>
      descent match
        case _ :: rest => Relative[Plane, Topic, Limit](ascent, rest*)
        case _         => Relative[Plane, Topic, S[Limit]](ascent + 1)

  transparent inline def / (child: Any): Relative of (child.type *: Topic) under Limit =
    summonFrom:
      case given (child.type is Admissible on Plane) =>
        Relative[Plane, child.type *: Topic, Limit]
          ( ascent, (infer[child.type is Navigable].follow(child) :: descent)* )

      case _ =>
        Relative[Plane, child.type *: Topic, Limit]
          ( ascent, infer[child.type is Navigable].follow(child) :: descent* )

        . unqualified

// case class Relative(ascent: Int, descent: Text*):
//   type Plane
//   type Topic <: Tuple
//   type Limit <: Int

// object Relative:

//   given [ElementType] => (Relative by ElementType) is Addable by (Relative by ElementType) into
//           (Relative by ElementType) =
//     (left, right) =>
//       def recur(ascent: Int, descent: List[Text], ascent2: Int): Relative by ElementType =
//         if ascent2 > 0 then
//           if descent.nil then recur(ascent + 1, Nil, ascent - 1)
//           else recur(ascent, descent.tail, ascent - 1)
//         else Relative.from(ascent, right.textDescent ++ descent, left.separator)

//       recur(left.ascent, left.textDescent, right.ascent)
