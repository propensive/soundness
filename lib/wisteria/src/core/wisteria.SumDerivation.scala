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
package wisteria

import scala.compiletime.*
import scala.deriving.Mirror
import scala.reflect.ClassTag

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import vacuous.*

object SumDerivation:
  trait Methods[typeclass[_]]:

    transparent inline def choice[derivation]: Boolean =
      ${wisteria.internal.isChoice[derivation]}


    protected transparent inline def complement[derivation, variant](sum: derivation)
      ( using variantIndex: Int & Variant.Index[variant] aka "index",
              reflection:   SumReflection[derivation] )
    :   Optional[variant] =

      type Labels = reflection.MirroredElemLabels
      type Variants = reflection.MirroredElemTypes

      val size: Int = valueOf[Tuple.Size[reflection.MirroredElemTypes]]

      fold[derivation, Variants, Labels](sum, size, 0, false)(index == reflection.ordinal(sum)):
        [variant2 <: derivation] => field =>
          // The explicit import outranks the deindexing `apply`, which would otherwise
          // shadow the `Tagged` unwrapping.
          if index == variantIndex() then field.asInstanceOf[variant] else Unset


    protected inline def variantLabels[derivation](using reflection: SumReflection[derivation])
    :   List[Text] =

      constValueTuple[reflection.MirroredElemLabels].toList.map(_.toString.tt).to(List)


    // A value-less fold over every variant of the sum — the sum analogue of `contexts` — yielding
    // the `lambda`'s result for each, with its typeclass instance, label and index in scope. Used
    // for schemas and other instance-free derivations needing a variant without a dispatch value.
    protected transparent inline def choices[derivation]
      ( using reflection: SumReflection[derivation] )
      [ result ]
      ( inline lambda:  [variant <: derivation] => typeclass[variant]
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   Array[result]^{} =

      type Labels = reflection.MirroredElemLabels
      type Variants = reflection.MirroredElemTypes

      provide[ClassTag[result]]:
        val array = new scala.Array[result](valueOf[Tuple.Size[Variants]])

        choicesFold[derivation, Variants, Labels, Unit]((), 0): accumulator =>
          [variant <: derivation] => context => array(index) = lambda[variant](context)

        // [closure-capture] filled by the fold's closure, then never written again
        Array.unsafeFrozen(array)


    private transparent inline def choicesFold
      [ derivation, variants <: Tuple, labels <: Tuple, result ]
      ( inline accumulator: result, index: Int )
      ( inline lambda:  result => [variant <: derivation] => typeclass[variant]
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              (Int & Variant.Index[variant]) aka "index" ) ?=> result )
    :   result =

      inline scala.compiletime.erasedValue[variants] match
        case _: Zero => accumulator

        case _: (variant *: moreVariants) =>
          inline scala.compiletime.erasedValue[labels] match
            case _: (label *: moreLabels) => inline valueOf[label].asMatchable match
              case label: String =>
                type variant0 = variant & derivation

                val typeclass =
                  wisteria.internal.sited[typeclass, variant0, derivation, label, "variant"]

                val variantIndex: Int & Variant.Index[variant0] =
                  Variant.Index[variant0](index)

                val accumulator2 =
                  lambda(accumulator)[variant0](typeclass)
                    ( using typeclass.aka["contextual"],
                            label.tt.aka["label"],
                            variantIndex.aka["index"] )

                choicesFold[derivation, moreVariants, moreLabels, result]
                  ( accumulator2, index + 1 )
                  ( lambda )


    protected transparent inline def singleton[derivation](input: Text)
      ( using reflection: SumReflection[derivation] )
    :   derivation =

      type Variants = reflection.MirroredElemTypes
      type Labels = reflection.MirroredElemLabels

      singletonFold[derivation, Variants, Labels](_ == input).or:
        provide[Tactic[Variant.Error]]:
          abort(Variant.Error[derivation](input))


    private transparent inline def singletonFold[derivation, variants <: Tuple, labels <: Tuple]
      ( using reflection: SumReflection[derivation] )
      ( predicate: Text => Boolean )
    :   Optional[derivation] =

      inline scala.compiletime.erasedValue[variants] match
        case _: (variant *: variants) =>
          inline scala.compiletime.erasedValue[labels] match
            case _: (label *: labelsType) =>
              type variant0 = variant & derivation

              if predicate(valueOf[label & String].tt)
              then infer[Mirror.ProductOf[variant0]].fromProduct(Zero)
              else singletonFold[derivation, variants, labelsType](predicate)

        case _ =>
          Unset


    protected transparent inline def delegate[derivation](delegation: Text)
      ( using reflection: SumReflection[derivation] )
      [ result ]
      ( inline lambda:  [variant <: derivation] => typeclass[variant]
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   result =

      type Labels = reflection.MirroredElemLabels
      type Variants = reflection.MirroredElemTypes

      val size: Int = valueOf[Tuple.Size[reflection.MirroredElemTypes]]

      // Here label comes from context of fold's predicate
      fold[derivation, Variants, Labels](delegation, size, 0, true)(label == delegation):
        [variant <: derivation] =>
          lambda[variant](_)

      . or(panic(m"a fallible fold either yields a variant or raises for the bad label"))


    // As `delegate`, but choosing the variant by its index, which cannot fail for an index in
    // range: the caller holds no `Tactic[Variant.Error]`.
    protected transparent inline def delegateAt[derivation](ordinal: Int)
      ( using reflection: SumReflection[derivation] )
      [ result ]
      ( inline lambda:  [variant <: derivation] => typeclass[variant]
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   result =

      type Labels = reflection.MirroredElemLabels
      type Variants = reflection.MirroredElemTypes

      val size: Int = valueOf[Tuple.Size[reflection.MirroredElemTypes]]

      fold[derivation, Variants, Labels]("".tt, size, 0, false)(index == ordinal):
        [variant <: derivation] =>
          lambda[variant](_)

      . or(panic(m"the variant index $ordinal is not less than the number of variants, $size"))


    protected transparent inline def variant[derivation](sum: derivation)
      ( using reflection: SumReflection[derivation] )
      [ result ]
      ( inline lambda:  [variant <: derivation]
                        =>  variant
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   result =

      type Labels = reflection.MirroredElemLabels
      type Variants = reflection.MirroredElemTypes

      val size: Int = valueOf[Tuple.Size[reflection.MirroredElemTypes]]

      fold[derivation, Variants, Labels](sum, size, 0, false)(index == reflection.ordinal(sum)):
        [variant <: derivation] => variant => lambda[variant](variant)

      . or(panic(m"the sum's ordinal always identifies one of its variants"))


    private transparent inline def fold[derivation, variants <: Tuple, labels <: Tuple]
      ( inline inputLabel: Text, size: Int, index: Int, fallible: Boolean )
      ( using reflection: SumReflection[derivation] )
      ( inline predicate:
          (Text aka "label", Int & Variant.Index[derivation] aka "index") ?=> Boolean )
      [ result ]
      ( inline lambda:  [variant <: derivation]
                        =>  typeclass[variant]
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   Optional[result] =

      inline scala.compiletime.erasedValue[variants] match
        case _: (variant *: variants) =>
          inline scala.compiletime.erasedValue[labels] match
            case _: (label *: moreLabels) =>
              type variant0 = variant & derivation

              if index >= size then Unset else
                (valueOf[label].asMatchable: @unchecked) match
                  case label: String =>
                    val index2: Int & Variant.Index[derivation] = Variant.Index[derivation](index)

                    if predicate(using label.tt.aka["label"], index2.aka["index"])
                    then
                      val index3: Int & Variant.Index[variant0] = Variant.Index[variant0](index)

                      val context =
                        wisteria.internal.sited[typeclass, variant0, derivation, label, "variant"]

                      lambda[variant0](context)
                        ( using context.aka["contextual"],
                                label.tt.aka["label"],
                                index3.aka["index"] )
                    else
                      fold
                        [ derivation, variants, moreLabels ]
                        ( inputLabel, size, index + 1, fallible )
                        ( predicate )
                        ( lambda )

        case _ =>
          inline if fallible
          then provide[Tactic[Variant.Error]]:
            abort(Variant.Error[derivation](inputLabel))
          else panic(m"Should be unreachable")


    private transparent inline def fold[derivation, variants <: Tuple, labels <: Tuple]
      ( inline sum: derivation, size: Int, index: Int, fallible: Boolean )
      ( using reflection: SumReflection[derivation] )
      ( inline predicate: ( label: Text aka "label",
                            index: Int & Variant.Index[derivation] aka "index" )
                          ?=> Boolean )
      [ result ]
      ( inline lambda:  [variant <: derivation]
                        =>  variant
                        ->  ( typeclass[variant] aka "contextual",
                              Text aka "label",
                              Int & Variant.Index[variant] aka "index" ) ?=> result )
    :   Optional[result] =

      inline scala.compiletime.erasedValue[variants] match
        case _: (variant *: variants) =>
          inline scala.compiletime.erasedValue[labels] match
            case _: (label *: moreLabels) =>
              type variant0 = variant & derivation

              if index >= size then Unset else
                (valueOf[label].asMatchable: @unchecked) match
                  case label: String =>
                    val index2: Int & Variant.Index[derivation] = Variant.Index[derivation](index)

                    if predicate(using label.tt.aka["label"], index2.aka["index"]) then
                      val index3: Int & Variant.Index[variant0] = Variant.Index[variant0](index)
                      val variant: variant0 = sum.asInstanceOf[variant0]

                      val context =
                        wisteria.internal.sited[typeclass, variant0, derivation, label, "variant"]

                      lambda[variant0](variant)
                        ( using context.aka["contextual"],
                                label.tt.aka["label"],
                                index3.aka["index"] )
                    else
                      fold[derivation, variants, moreLabels](sum, size, index + 1, fallible)
                        ( predicate )
                        ( lambda )

        case _ =>
          inline if fallible
          then provide[Tactic[Variant.Error]](abort(Variant.Error[derivation]("".tt)))
          else panic(m"Should be unreachable")


    // A fresh (`^`) result, like `conjunction`.
    inline def disjunction[derivation: SumReflection]: typeclass[derivation]^

trait SumDerivation[typeclass[_]] extends SumDerivation.Methods[typeclass]:
  inline def derivedOne[derivation]: typeclass[derivation] =
    disjunction[derivation](using summonInline[SumReflection[derivation]]).asMatchable match
      case typeclass: typeclass[`derivation`] => typeclass

  inline given derived: [derivation] => Reflection[derivation] => typeclass[derivation] =
    ${wisteria.internal.deriveGraph[typeclass, derivation]('this)}
