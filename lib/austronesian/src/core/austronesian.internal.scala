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
package austronesian

import scala.caps
import scala.collection.immutable.Vector

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import prepositional.*
import probably.*
import rudiments.*
import vacuous.*
import wisteria.*

object internal:
  opaque type Pojo <: Object =
    scala.Array[Object] | scala.Array[Byte] | String | java.lang.Boolean | java.lang.Byte |
      java.lang.Character | java.lang.Short | java.lang.Integer | java.lang.Long |
      java.lang.Float | java.lang.Double

  object Pojo extends Pojo2:
    def apply
      ( pojo: scala.Array[Object] | scala.Array[Byte] | String | java.lang.Boolean |
        java.lang.Byte | java.lang.Character | java.lang.Short | java.lang.Integer |
        java.lang.Long | java.lang.Float | java.lang.Double )
    :   Pojo =

      // The union's array member drags a read capability through the opaque alias;
      // laundered (the cast is a no-op at erasure).
      Universal.cast[Pojo](pojo)


    given text: Text is Encodable:
      type Form = Pojo

      inline def encoded(text: Text): Pojo = text.s

    given string: String is Encodable:
      type Form = Pojo

      inline def encoded(value: String): Pojo = value

    given int: Int is Encodable:
      type Form = Pojo

      inline def encoded(value: Int): Pojo = java.lang.Integer.valueOf(value).nn

    given long: Long is Encodable:
      type Form = Pojo

      inline def encoded(value: Long): Pojo = java.lang.Long.valueOf(value).nn

    given float: Float is Encodable:
      type Form = Pojo

      inline def encoded(value: Float): Pojo = java.lang.Float.valueOf(value).nn

    given double: Double is Encodable:
      type Form = Pojo

      inline def encoded(value: Double): Pojo = java.lang.Double.valueOf(value).nn

    given char: Char is Encodable:
      type Form = Pojo

      inline def encoded(value: Char): Pojo = java.lang.Character.valueOf(value).nn

    given boolean: Boolean is Encodable:
      type Form = Pojo

      inline def encoded(value: Boolean): Pojo = java.lang.Boolean.valueOf(value).nn

    given byte: Byte is Encodable:
      type Form = Pojo

      inline def encoded(value: Byte): Pojo = java.lang.Byte.valueOf(value).nn

    given short: Short is Encodable:
      type Form = Pojo

      inline def encoded(value: Short): Pojo = java.lang.Short.valueOf(value).nn

    given list: [collection <: Iterable, element: Encodable in Pojo]
    =>  collection[element] is Encodable in Pojo =

      iterable =>
        Universal.cast[Pojo]
          ( scala.Array.from(iterable.map { value => Universal.cast[Object](value.encode) }) )

    // Alias counterparts of `list`/`collection`: the opaque prelude collections
    // do not conform to `Iterable`, so each gets its own instance built at the
    // underlying stdlib type and cast (a no-op at erasure).
    given listEncodable: [list <: List, element: Encodable in Pojo]
    =>  list[element] is Encodable in Pojo =
      Universal.cast[list[element] is Encodable in Pojo](listOf[element])

    // A `List` is no standard-library collection, so it is encoded through its view.
    private def listOf[element: Encodable in Pojo]: List[element] is Encodable in Pojo =
      val inner = list[scala.collection.immutable.LinearSeq, element]
      list => inner.encoded(list.view)

    given setEncodable: [set <: Set, element: Encodable in Pojo]
    =>  set[element] is Encodable in Pojo =
      Universal.cast[set[element] is Encodable in Pojo](setOf[element])

    // A `Set` is no standard-library collection, so it is encoded through its view.
    private def setOf[element: Encodable in Pojo]: Set[element] is Encodable in Pojo =
      val inner = list[scala.collection.immutable.Set, element]
      set => inner.encoded(set.stdlib)

    given seriesEncodable: [sequence <: Series, element: Encodable in Pojo]
    =>  sequence[element] is Encodable in Pojo =
      Universal.cast[sequence[element] is Encodable in Pojo](seriesOf[element])

    // A `Series` is no standard-library collection, so it is encoded through its view.
    private def seriesOf[element: Encodable in Pojo]: Series[element] is Encodable in Pojo =
      val inner = list[scala.collection.immutable.IndexedSeq, element]
      series => inner.encoded(series.stdlib)

    // Bytes cross as the JVM's own `byte[]`, a leaf: an array of boxed bytes would be sixteen
    // times the size. The array is the frozen one, shared and only ever read.
    given dataEncodable: Data is Encodable in Pojo =
      // [java-boundary] frozen bytes handed over as a `byte[]`, never written
      data => Universal.cast[Pojo](Array.unsafeJvm(data))

    // An `Optional` is an array of its one value, or of none where it is `Unset`: no leaf of a
    // `Pojo` can stand for absence, and `null` is not one.
    given optionalEncodable: [inner <: value, value >: Unset.type: Mandatable to inner]
    =>  ( encodable: inner is Encodable in Pojo )
    =>  value is Encodable in Pojo =

      value =>
        Universal.cast[Pojo]:
          value.let(Universal.cast[inner](_)).lay(new scala.Array[Object](0)): inner =>
            scala.Array[Object](encodable.encoded(inner))

    given text2: Text is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Text = Universal.cast[Text](value)

    given string2: String is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): String = Universal.cast[String](value)

    given int2: Int is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Int = Universal.cast[Int](value)

    given long2: Long is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Long = Universal.cast[Long](value)

    given float2: Float is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Float = Universal.cast[Float](value)

    given double2: Double is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Double = Universal.cast[Double](value)

    given char2: Char is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Char = Universal.cast[Char](value)

    given boolean2: Boolean is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Boolean = Universal.cast[Boolean](value)

    given byte2: Byte is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Byte = Universal.cast[Byte](value)

    given short2: Short is Decodable:
      type Form = Pojo

      inline def decoded(value: Pojo): Short = Universal.cast[Short](value)

    // The element decoder is taken by-name (not as a context bound) so that a type recursive
    // through a collection (`case class Tree(…, children: List[Tree])`) derives: wisteria's
    // `deriveGraph` recognises this single-by-name-element codec shape and ties the recursion
    // through a lazy sibling instead of structurally sum-deriving `List` (issue #1431).
    given collection: [collection <: Iterable, element]
    =>  ( factory: scala.collection.Factory[element, collection[element]],
          tactic:  Tactic[Pojo.Error] )
    =>  ( decodable: => element is Decodable in Pojo )
    =>  collection[element] is Decodable in Pojo =
      collectionOf[collection, element]

    // The same for any type that can be built one element at a time, which a `Set`, being
    // no standard-library collection, is as well.
    private def collectionOf[collection[_], element]
      ( using factory: scala.collection.Factory[element, collection[element]],
              tactic:  Tactic[Pojo.Error] )
      ( using decodable: => element is Decodable in Pojo )
    :   collection[element] is Decodable in Pojo =

      // The by-name element codec and resolution-scoped tactic share this instance's
      // given-resolution lifetime; laundered pure (the codec-thunk seal pattern).
      // [by-name-capture] by-name element codec sealed into derived given
      caps.unsafe.unsafeAssumePure:
        case array: scala.Array[Pojo @unchecked] =>
          factory.newBuilder.pipe: builder =>
            array.iterator.foreach(builder += decodable.decoded(_))
            builder.result()

        case other =>
          abort(Pojo.Error())

    given listDecodable: [list <: List, element]
    =>  ( tactic: Tactic[Pojo.Error] )
    =>  ( decodable: => element is Decodable in Pojo )
    =>  list[element] is Decodable in Pojo =
      Universal.cast[list[element] is Decodable in Pojo]:
        collectionOf[List, element]

    given setDecodable: [set <: Set, element: Discernible]
    =>  ( tactic: Tactic[Pojo.Error] )
    =>  ( decodable: => element is Decodable in Pojo )
    =>  set[element] is Decodable in Pojo =
      Universal.cast[set[element] is Decodable in Pojo]:
        collectionOf[Set, element]

    given seriesDecodable: [sequence <: Series, element]
    =>  ( tactic: Tactic[Pojo.Error] )
    =>  ( decodable: => element is Decodable in Pojo )
    =>  sequence[element] is Decodable in Pojo =
      Universal.cast[sequence[element] is Decodable in Pojo]:
        collectionOf[Series, element]

    given dataDecodable: (tactic: Tactic[Pojo.Error]) => Data is Decodable in Pojo =
      // The resolution-scoped tactic shares this instance's lifetime, as in `collectionOf`.
      // [by-name-capture] resolution-scoped tactic sealed into the given
      caps.unsafe.unsafeAssumePure:
        // [java-boundary] a `byte[]` received whole; its sender keeps no writer
        case bytes: scala.Array[Byte] => Array.unsafeFrozen(bytes)
        case other                    => abort(Pojo.Error())

    given optionalDecodable: [inner <: value, value >: Unset.type: Mandatable to inner]
    =>  ( tactic: Tactic[Pojo.Error] )
    =>  ( decodable: => inner is Decodable in Pojo )
    =>  value is Decodable in Pojo =

      // [by-name-capture] by-name element codec sealed into derived given
      caps.unsafe.unsafeAssumePure:
        case array: scala.Array[Pojo @unchecked] =>
          if array.length == 0 then Unset
          else if array.length == 1 then decodable.decoded(array(0))
          else abort(Pojo.Error())

        case other =>
          abort(Pojo.Error())

    // The decoder may be a capability: a derived one retains the tactic it raises through.
    extension (pojo: Pojo)
      inline def as[entity](using decodable: (entity is Decodable in Pojo)^): entity =
        decodable.decoded(pojo)

    // PojoError → Pojo.Error
    case class Error()(using Diagnostics)
    extends fulminate.Error(120, 1, 0)(m"could not deserialize from Java POJO types")

  trait Pojo2:
    given checkable: Pojo is Checkable:
      type Contrast = Pojo

      def check(left: Pojo, right: Pojo): Boolean = left match
        case left: scala.Array[?] =>
          right match
            case right: scala.Array[?] =>
              left.length == right.length && left.indices.forall: index =>
                left(index) match
                  case left: Pojo @unchecked => right(index) match
                    case right: Pojo @unchecked => checkable.check(left, right)
                    case _                      => false

                  case _                     => false

            case _               => false

        // A leaf is a boxed primitive or a string, which compares itself.
        case left =>
          Universal.equal(left, right)

    inline given encodable: [value: Reflection] => value is Encodable in Pojo =
      protointernal.EncodableDerivation.derived

    inline given decodable: [value: Reflection] => value is Decodable in Pojo =
      protointernal.DecodableDerivation.derived
