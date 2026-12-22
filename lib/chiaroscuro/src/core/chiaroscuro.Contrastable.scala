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
package chiaroscuro

import scala.compiletime.*
import scala.reflect.*

import anticipation.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import gossamer.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import wisteria.*
import dissonance.Diff.{Del, Ins, Par, Sub}
import murmuration.to

object Contrastable:
  inline given derived: [entity] => entity is Contrastable = summonFrom:
    case contrastable: (`entity` is Contrastable.Foundation) => contrastable
    case given ProductReflection[`entity`]                   => Derivation.derived[entity]
    case given SumReflection[`entity`]                       => Derivation.disjunction[entity]

    case given (`entity` is Decomposable) =>
      (left, right) => juxtaposition(typeName, left.decompose, right.decompose)

  object Derivation extends Derivable[Contrastable]:
    inline def conjunction[derivation <: Product: ProductReflection]: derivation is Contrastable =
      (left, right) =>
        def show(value: derivation) = summonFrom:
          case given (`derivation` is Showable)          => value.show
          case given (`derivation` is Encodable in Text) => value.encode
          case _                                         => Universal.toString(value).tt

        if left == right then Juxtaposition.Same(show(left)) else
          val map = contexts[derivation](): [field] =>
            context => label -> context.juxtaposition(dereference(left), dereference(right))

          Juxtaposition.Collation(typeName, map.to[List], show(left), show(right))

    inline def disjunction[derivation: SumReflection]: derivation is Contrastable =
      (left, right) =>
        def show(value: derivation) = summonFrom:
          case given (`derivation` is Showable)          => value.show
          case given (`derivation` is Encodable in Text) => value.encode
          case _                                         => Universal.toString(value).tt

        def decompose(value: derivation): Decomposition = summonFrom:
          case given (`derivation` is Decomposable) => value.decompose

          case given (`derivation` is Showable) =>
            Decomposition.Primitive(typeName, value.show, value)

        if left == right then Juxtaposition.Same(show(left))
        else juxtaposition(typeName, decompose(left), decompose(right))

  object Foundation extends Protofoundation:
    given decomposition: Decomposition is Contrastable.Foundation = juxtaposition(t"", _, _)
    given int: Int is Contrastable.Foundation = long.juxtaposition(_, _)
    given short: Short is Contrastable.Foundation = long.juxtaposition(_, _)
    given byte: Byte is Contrastable.Foundation = long.juxtaposition(_, _)
    given float: Float is Contrastable.Foundation = double.juxtaposition(_, _)

    given set: [element: {Showable, Discernible}] => Set[element] is Contrastable.Foundation =
      (left, right) =>
        if left == right then Juxtaposition.Same(left.show) else
          val leftExtra: Set[element] = left.except(right)
          val rightExtra: Set[element] = right.except(left)
          val leftOnly: Set[Text] = leftExtra.map(_.show)
          val rightOnly: Set[Text] = rightExtra.map(_.show)

          def describe(set: Set[Text]): Text =
            ( if set.size > 5
              then set.to[List].keep(4) + List(t"…${(set.size - 4).show.subscripts}")
              else set.to[List] )

            . join(t"{", t", ", t"}")

          val message =
            if leftOnly.nil then t"+${describe(rightOnly)}"
            else if rightOnly.nil then t"-${describe(leftOnly)}"
            else t"-${describe(leftOnly)}╱+${describe(rightOnly)}"

          Juxtaposition.Different(left.show, right.show, message)

    given exception: Exception is Contrastable.Foundation:
      def juxtaposition(left: Exception, right: Exception): Juxtaposition =
        val leftMsg = Option(left.getMessage).fold(t"null")(_.nn.tt)
        val rightMsg = Option(right.getMessage).fold(t"null")(_.nn.tt)

        if runtimeClass(left) == runtimeClass(right) && leftMsg == rightMsg
        then Juxtaposition.Same(leftMsg)
        else Juxtaposition.Different(leftMsg, rightMsg)

    given double: Double is Contrastable.Foundation = (left, right) =>
      given Decimalizer(3)

      if left.coincides(right) then Juxtaposition.Same(left.show)
      else
        val difference =
          given Decimalizer(plusSign = '+', significantFigures = 4)
          (right - left).show

        val (left2, right2) =
          given Decimalizer
            ( decimalPlaces = (-log10((left - right).abs)).ceiling.double.toInt,
              exponentThreshold = Unset )

          (left.show, right.show)

        Juxtaposition.Different(left2, right2, difference)

    given long: Long is Contrastable.Foundation = (left, right) =>
      if left == right then Juxtaposition.Same(left.show) else
        val plus = if right > left then t"+" else t""
        Juxtaposition.Different(left.show, right.show, t"$plus${(right - left)}")

    given string: String is Contrastable.Foundation =
      (left, right) => text.juxtaposition(left.tt, right.tt)

    given text: Text is Contrastable.Foundation =
      (left, right) =>
        if left == right then Juxtaposition.Same(left) else
          def decompose(chars: Array[Char]^{}): Array[Decomposition]^{} = chars.remap: char =>
            Decomposition.Primitive(t"Char", char.show, char)

          comparison[Char](t"Text", decompose(left.chars), decompose(right.chars), left, right)

  inline def nothing[value]: value is Contrastable = (left, right) =>
    provide[value is Decomposable](Juxtaposition.Same(left.decompose.text))

  def juxtaposition(typeName: Text, left: Decomposition, right: Decomposition): Juxtaposition =
    if Universal.equal(left.ref, right.ref) then Juxtaposition.Same(left.text)
    else (left, right) match
      case (Decomposition.Primitive(_, left, lRef), Decomposition.Primitive(_, right, rRef)) =>
        Juxtaposition.Different(left, right)

      case (Decomposition.Sequence(name, left, _), Decomposition.Sequence(rightName, right, _)) =>
        comparison(typeName, left.to[Array], right.to[Array], name, rightName)

      case (Decomposition.Product(leftName, left, _), Decomposition.Product(rightName, right, _)) =>
        val name = if leftName == rightName then leftName else t"$leftName/$rightName"

        // Products of different types may have differing field sets; a field absent on one
        // side is compared against a blank placeholder (as in the sum case below), so it
        // registers as a difference.
        val keys = left.keys + right.keys
        val missing = Decomposition.Primitive(t"", t"", Unset)

        Juxtaposition.Collation
          ( name,
            keys.to[List].map: key =>
              key -> juxtaposition(t"", left(key).or(missing), right(key).or(missing)),
            leftName,
            rightName )

      case (Decomposition.Sum(lname0, left, _), Decomposition.Sum(rname0, right, _)) =>
        (left, right) match
          case (Decomposition.Product(lname, left, _), Decomposition.Product(rname, right, _)) =>
            val keys = left.keys + right.keys
            val missing = Decomposition.Primitive(t"", t"", Unset)

            val entries =
              keys.to[List].map: key =>
                key -> juxtaposition(t"", left(key).or(missing), right(key).or(missing))

            val name = if lname == rname then lname else t"$lname/$rname"
            Juxtaposition.Collation(name, entries, lname, rname)

          case (left, right) =>
            val name = if lname0 == rname0 then lname0 else t"$lname0/$rname0"
            juxtaposition(name, left, right)

      case (left, right) =>
        def kind(value: Decomposition): Text = value match
          case Decomposition.Primitive(_, _, _) => t"<primitive>"
          case Decomposition.Sequence(_, _, _)  => t"<sequence>"
          case Decomposition.Product(_, _, _)   => t"<product>"
          case Decomposition.Sum(_, _, _)       => t"<sum>"

        Juxtaposition.Different(kind(left), kind(right))


  def comparison[value]
    ( name:       Text,
      left:       Array[Decomposition]^{},
      right:      Array[Decomposition]^{},
      leftDebug:  Text,
      rightDebug: Text )
  :   Juxtaposition =

    if left == right then Juxtaposition.Same(leftDebug) else
      val comparison =
        Array.from:
          dissonance.diff(left.to[Sequence], right.to[Sequence])
          . rdiff(_ == _, 10)
          . changes
          . map:
            case Par(leftIndex, rightIndex, value) =>
              val label =
                if leftIndex == rightIndex then leftIndex.show
                else t"${leftIndex.show.superscripts}╱${rightIndex.show.subscripts}"

              label -> Juxtaposition.Same(value.let(_.short).or(t"?"))

            case Ins(rightIndex, value) =>
              t" ╱${rightIndex.show.subscripts}" -> Juxtaposition.Different(t"", value.short)

            case Del(leftIndex, value) =>
              t"${leftIndex.show.superscripts}╱ " ->
                Juxtaposition.Different(value.let(_.short).or(t"?"), t"")

            case Sub(leftIndex, rightIndex, leftValue, rightValue) =>
              val label = t"${leftIndex.show.superscripts}╱${rightIndex.show.subscripts}"

              label -> juxtaposition(t"", Decomposition(leftValue), Decomposition(rightValue))

      Juxtaposition.Collation(name, comparison.to[List], leftDebug, rightDebug)


  trait Foundation extends Contrastable:
    def juxtaposition(left: Self, right: Self): Juxtaposition

  trait Protofoundation:
    given showable: [value: {Showable, Discernible}] => value is Contrastable = (left, right) =>
      if left == right then Juxtaposition.Same(left.show)
      else Juxtaposition.Different(left.show, right.show)

trait Contrastable extends Typeclass.Pure:
  def juxtaposition(left: Self, right: Self): Juxtaposition

  def contramap[self2](lambda: self2 -> Self): self2 is Contrastable =
    (left, right) => juxtaposition(lambda(left), lambda(right))
