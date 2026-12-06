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
package zephyrine

import scala.quoted.{Expr, Quotes}

import anticipation.*
import fulminate.*
import gigantism.*
import hypotenuse.*
import prepositional.*
import proscenium.*
import rudiments.*
import vacuous.*

object layoutInternal:
  // Stores of a fixed-width integer at a position in a mutable array, in each byte order: the
  // counterparts of the loads on `Data`.
  def store8(target: Array[Byte]^, offset: Int, value: Byte): Unit = target(offset) = value

  def store16(target: Array[Byte]^, offset: Int, value: Short, big: Boolean): Unit =
    val high = if big then offset else offset + 1
    target(high) = (value >> 8).toByte
    target(2*offset + 1 - high) = value.toByte

  def store32(target: Array[Byte]^, offset: Int, value: Int, big: Boolean): Unit =
    val high = if big then offset else offset + 2
    store16(target, high, (value >> 16).toShort, big)
    store16(target, 2*offset + 2 - high, value.toShort, big)

  def store64(target: Array[Byte]^, offset: Int, value: Long, big: Boolean): Unit =
    val high = if big then offset else offset + 4
    store32(target, high, (value >> 32).toInt, big)
    store32(target, 2*offset + 4 - high, value.toInt, big)

  def derive[record <: Product: Lucid](big0: Term of Boolean)(using Quotes)
  :   Term of (record is Structural) =

    val big: Boolean = big0.value.or(halt(m"the byte order is not a literal"))
    val bigEndian: Term of Boolean = Term(big)
    val record: Type = Type[record]

    // Types are named as they were written, without their packages and wrappers, or the
    // annotations which capture checking adds.
    def named(tpe: Type): Text = tpe match
      case Type.Annotated(inner) => named(inner)
      case _                     => tpe.short

    def refuse: Nothing =
      halt(m"a layout can be derived only for a case class, not ${named(record)}")

    val symbol = record.classSymbol.or(refuse)
    if !symbol.caseClass then refuse

    type Target = Array[Byte]^

    // What is known of one field: its width in bytes if it is a sized integer, or the instance
    // its type defers to if it is not.
    case class Field(member: Symbol.Field, fieldType: Type, width: Int, instance: Optional[Term])

    def is[value: Lucid](field: Field): Boolean = field.fieldType =:= Type[value]

    def field(member: Symbol.Field, fieldType: Type): Field =
      def sized(width: Int): Field = Field(member, fieldType, width, Unset)
      def any(types: Type*): Boolean = types.exists(fieldType =:= _)

      if any(Type[Byte], Type[B8], Type[U8], Type[S8]) then sized(1)
      else if any(Type[Short], Type[B16], Type[U16], Type[S16]) then sized(2)
      else if any(Type[Int], Type[B32], Type[U32], Type[S32]) then sized(4)
      else if any(Type[Long], Type[B64], Type[U64], Type[S64]) then sized(8)
      else fieldType.absolve match
        case '[value] =>
          val instance = Term.summon[value is Structural].or:
            val field = m"the field ${member.name} of ${named(record)} has no fixed layout"
            val kind = m"its type, ${named(fieldType)}, is not a sized integer"
            halt(field+m": "+kind+m" and is not Structural")

          Field(member, fieldType, 0, instance)

    // The array read from, and the one written to, stay `Expr`s: a quoted reference to an array
    // is charged a capability on it, which neither an exact `Topic` nor a bound on one can hold.
    def load(field: Field, data: Expr[Data], offset: Term of Int): Term =
      def byte: Term of Byte = '{$data.u8($offset).toByte}

      def short: Term of Short =
        if big then '{$data.u16be($offset).toShort} else '{$data.u16($offset).toShort}

      def int: Term of Int = if big then '{$data.i32be($offset)} else '{$data.i32($offset)}
      def long: Term of Long = if big then '{$data.u64be($offset)} else '{$data.u64($offset)}

      def sized: Term =
        if is[Byte](field) then byte
        else if is[B8](field) then '{$byte.bits}
        else if is[U8](field) then '{$byte.bits.u8}
        else if is[S8](field) then '{$byte.bits.s8}
        else if is[Short](field) then short
        else if is[B16](field) then '{$short.bits}
        else if is[U16](field) then '{$short.bits.u16}
        else if is[S16](field) then '{$short.bits.s16}
        else if is[Int](field) then int
        else if is[B32](field) then '{$int.bits}
        else if is[U32](field) then '{$int.bits.u32}
        else if is[S32](field) then '{$int.bits.s32}
        else if is[Long](field) then long
        else if is[B64](field) then '{$long.bits}
        else if is[U64](field) then '{$long.bits.u64}
        else '{$long.bits.s64}

      field.instance.lay(sized): instance =>
        field.fieldType.absolve match
          case '[value] => '{${instance.narrow[value is Structural]}.load($data, $offset)}

    def store
      ( field: Field, value: Term, target: Expr[Target], offset: Term of Int )
    :   Term of Unit =

      def as[field: Lucid]: Term of field = value.narrow[field]

      def byte(byte: Term of Byte): Term of Unit =
        '{layoutInternal.store8($target, $offset, $byte)}

      def short(short: Term of Short): Term of Unit =
        '{layoutInternal.store16($target, $offset, $short, $bigEndian)}

      def int(int: Term of Int): Term of Unit =
        '{layoutInternal.store32($target, $offset, $int, $bigEndian)}

      def long(long: Term of Long): Term of Unit =
        '{layoutInternal.store64($target, $offset, $long, $bigEndian)}

      def sized: Term of Unit =
        if is[Byte](field) then byte(as[Byte])
        else if is[B8](field) then byte('{${as[B8]}.s8.byte})
        else if is[U8](field) then byte('{${as[U8]}.bits.s8.byte})
        else if is[S8](field) then byte('{${as[S8]}.byte})
        else if is[Short](field) then short(as[Short])
        else if is[B16](field) then short('{${as[B16]}.s16.short})
        else if is[U16](field) then short('{${as[U16]}.bits.s16.short})
        else if is[S16](field) then short('{${as[S16]}.short})
        else if is[Int](field) then int(as[Int])
        else if is[B32](field) then int('{${as[B32]}.s32.int})
        else if is[U32](field) then int('{${as[U32]}.bits.s32.int})
        else if is[S32](field) then int('{${as[S32]}.int})
        else if is[Long](field) then long(as[Long])
        else if is[B64](field) then long('{${as[B64]}.s64.long})
        else if is[U64](field) then long('{${as[U64]}.bits.s64.long})
        else long('{${as[S64]}.long})

      field.instance.lay(sized): instance =>
        field.fieldType.absolve match
          case '[value] =>
            '{${instance.narrow[value is Structural]}.store(${as[value]}, $target, $offset)}

    val fields: List[Field] =
      symbol.fields.map: member => field(member, record.memberType(member))

    // Each field with its offset, and the width of them all. Every sized integer's offset is a
    // constant; a field with an instance of its own adds that instance's width to each offset
    // after it.
    def layout(base: Term of Int): (List[(Field, Term of Int)], Term of Int) =
      def recur(fields: List[Field], fixed: Int, sum: Term of Int)
      :   (List[(Field, Term of Int)], Term of Int) =

        val offset: Term of Int = if fixed == 0 then sum else '{$sum + ${Term(fixed)}}

        fields match
          case field :: more =>
            val sum2: Term of Int = field.instance.lay(sum): instance =>
              '{$sum + ${instance.narrow[Structural]}.width}

            val (offsets, width) = recur(more, fixed + field.width, sum2)
            ((field, offset) :: offsets, width)

          case _ =>
            (Nil, offset)

      recur(fields, 0, base)

    def loader(data: Expr[Data], offset: Term of Int): Term of record =
      val arguments: List[Term] = layout(offset)(0).map: (field, position) =>
        load(field, data, position)

      Term.construct(record, arguments*).narrow[record]

    def storer(value: Term of record, target: Expr[Target], offset: Term of Int)
    :   Term of Unit =

      val stores: List[Statement] = layout(offset)(0).map: (field, position) =>
        store(field, value.select(field.member), target, position)

      Term.Block(stores, '{()}).narrow[Unit]

    ' {
        new Structural:
          type Self = record
          def width: Int = ${layout('{0})(1)}
          def load(data: Data, offset: Int): record = ${loader('data, 'offset)}

          def store(value: record, target: Array[Byte]^, offset: Int): Unit =
            ${storer('value, 'target, 'offset)}
      }
