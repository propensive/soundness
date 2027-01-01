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
package denominative

import scala.collection.immutable.IndexedSeq
import scala.collection.mutable as scm
import scala.language.experimental.pureFunctions

import anticipation.*
import prepositional.*
import vacuous.*

object Applicable:
  // The array, frozen or not: reading through any reference is sound under separation
  // checking, since a live writer is excluded wherever a reader aliases it, and an array's
  // length never changes, so an index confined to one stays in range whatever is written to
  // it. Capture-set polymorphism, as in `Traversable.frozenArray`, admits the frozen
  // `Array[element]^{}`, a read-only view and an exclusive array alike. The bounds-partial
  // `readUnchecked` is safe behind `contains`.
  given frozenArray: [element, refs^] => (Array[element]^{refs}) is Applicable:
    type Self = Array[element]^{refs}
    type Operand = Ordinal
    type Result = element

    def contains(array: Array[element]^{refs}, index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < array.length

    def access(array: Array[element]^{refs}, index: Ordinal): Result =
      array.readUnchecked(index.n0)

  // A `Sized` array's own instance, for the reason `Countable.sizedFrozenArray` gives. A
  // variable ordinal on a proven array is still a bounds-checked `Optional` read; the literal
  // reads go through the `Sized` macro and never reach this instance. It is the frozen array
  // alone: the brand's intersection with a capture variable is given the read-only root as
  // well, which no method of the instance can then be declared to take.
  given sizedFrozenArray: [element, length <: Int]
  =>  (Array[element]^{} & Sized[length]) is Applicable:
    type Self = Array[element]^{} & Sized[length]
    type Operand = Ordinal
    type Result = element

    def contains(array: Array[element]^{} & Sized[length], index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < array.length

    def access(array: Array[element]^{} & Sized[length], index: Ordinal): Result =
      array.readUnchecked(index.n0)

  given indexedSeq: [element] => IndexedSeq[element] is Applicable:
    type Self = IndexedSeq[element]
    type Operand = Ordinal
    type Result = element

    def contains(sequence: IndexedSeq[element], index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < sequence.length

    def access(sequence: IndexedSeq[element], index: Ordinal): Result = sequence(index.n0)

  // Opaque `Sequence` is no longer an `IndexedSeq` subtype, so it needs its own instance.
  given sequence: [element, sequence <: Sequence[element]] => sequence is Applicable:
    type Self = sequence
    type Operand = Ordinal
    type Result = element

    def contains(sequence: Self, index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < Sequence.size(sequence)

    def access(sequence: Self, index: Ordinal): Result = Sequence.read(sequence, index.n0)

  // Opaque `List`: positional access is O(n), so the instance is gated behind
  // `Dysasymptotic.LinearAccess`.
  given list: [element, list <: List[element]] => (complexity: Dysasymptotic.LinearAccess)
  =>  list is Applicable:
    type Self = list
    type Operand = Ordinal
    type Result = element

    def contains(list: Self, index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < List.size(list)

    def access(list: Self, index: Ordinal): Result = List.at(list, index.n0)

  given text: [element] => Text is Applicable:
    type Self = Text
    type Operand = Ordinal
    type Result = Char

    def contains(text: Text, index: Ordinal): Boolean =
      index.n0 >= 0 && index.n0 < Primitive.length(text)

    def access(text: Text, index: Ordinal): Result = Primitive.charAt(text, index.n0)

  given map: [key, value] => Map[key, value] is Probing:
    type Self = Map[key, value]
    type Operand = key
    type Result = value

    def contains(value: Self, index: key): Boolean = Map.defines(value, index)
    def access(value: Self, index: key): value = Map.at(value, index)
    override def probe(value: Self, index: key): Optional[value] = Map.probe(value, index, Unset)

  given ledger: [key, value] => Ledger[key, value] is Probing:
    type Self = Ledger[key, value]
    type Operand = key
    type Result = value

    def contains(value: Self, index: key): Boolean = Ledger.defines(value, index)
    def access(value: Self, index: key): value = Ledger.at(value, index)

    override def probe(value: Self, index: key): Optional[value] =
      Ledger.probe(value, index, Unset)

  given hashMap: [key, value] => scm.HashMap[key, value] is Probing:
    type Self = scm.HashMap[key, value]
    type Operand = key
    type Result = value

    def contains(value: Self, index: key): Boolean = value.contains(index)
    def access(value: Self, index: key): value = value(index)
    override def probe(value: Self, index: key): Optional[value] = value.getOrElse(index, Unset)

  // An `Applicable` whose structure answers the check and the read together, and so overrides
  // `probe`: a hash map finds a key's slot once, where `contains` followed by `access` would
  // find it twice. The checked `at` and `apply` call `probe` wherever the receiver's instance
  // is statically one of these, and are unchanged for every other receiver.
  trait Probing extends Applicable

trait Applicable extends Typeclass.Pure, Operable, Resultant:
  def contains(value: Self, index: Operand): Boolean
  def access(value: Self, index: Operand): Result

  // The checked read as one call: the result at `index`, or `Unset`. Here it is the check and
  // then the access; a `Probing` instance overrides it with one step.
  // `@distinct`: a call with a `Result` which may itself be `Unset` cannot tell a missing
  // index from an absent value, and is reported under `-Zdistinct-unions`.
  @scala.annotation.internal.distinct
  def probe(value: Self, index: Operand): Optional[Result] =
    if contains(value, index) then access(value, index) else Unset
