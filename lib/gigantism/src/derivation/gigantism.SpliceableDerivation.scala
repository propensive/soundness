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
package gigantism

import scala.quoted.Quotes

import contingency.*
import denominative.*
import rudiments.at
import murmuration.*
import prepositional.*
import vacuous.*
import wisteria.*

// How an instance of `Spliceable` is derived for a class or an enumeration, by Wisteria: the
// counterpart of `QuotableDerivation`, found by `derives Spliceable`.
//
// A term is the value of a class where it applies that class's constructor, or the `apply` of
// its companion, to terms which are each the value of a field; and is the value of an
// enumeration or a sealed type where it is the value of one of its variants.
@unexported
object SpliceableDerivation extends Derivable[Spliceable]:
  inline def conjunction[derivation <: Product: ProductReflection]: derivation is Spliceable =
    Spliceable[derivation]: (term, quotes) =>
      given Quotes = quotes

      Spliceable.arguments(term, fullTypeName[derivation], singleton[derivation]).let:
        arguments =>
          // A type which has one value has it from its reflection, which makes it of no
          // fields, and whose own type for it is wider than the type of the value.
          inline if singleton[derivation] then
            Universal.cast[derivation]:
              summon[ProductReflection[derivation]].fromProduct(EmptyTuple)
          else
            val made: Option[derivation] =
              construct[Option, derivation]
                ( [input, output] => option => next => option.flatMap(next),
                  [monadic] => value => Some(value),
                  [field] => context =>
                    arguments.at(index.z).let: argument =>
                      context.splice(Universal.cast[Term of field](argument))

                    . option )

            made.optional

  inline def disjunction[derivation: SumReflection]: derivation is Spliceable =
    Spliceable[derivation]: (term, quotes) =>
      given Quotes = quotes

      // Each label is one of the sum's own, so `delegate` cannot raise for it.
      given tactic: Tactic[Variant.Error] = Tactic.Throw()

      // A variant which the term is not a value of gives `None`, and not `Unset`, which
      // `delegate` would take for a label that names no variant.
      variantLabels.fold(Unset: Optional[derivation]): (found, label) =>
        found.or:
          val read: Option[derivation] = delegate(label):
            [variant <: derivation] => context =>
              context.splice(Universal.cast[Term of variant](term)).option: Option[derivation]

          read.optional
