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
package vivisection

import anticipation.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import gossamer.*
import proscenium.*
import rudiments.*
import spectacular.*
import vacuous.*

@unexported
object Variable:
  // Where a variable's storage was found. The JVM flattens a source-level scope into slots and
  // fields; the provenance records the storage each logical variable was recovered from, so that
  // an assignment later knows where to write.
  // Where a variable's value lives, carrying whatever identity a write needs: the frame slot, the
  // object holding the (captured or member) field, the array, or the ref cell. The identifiers
  // are only stable while the halt's thread stands suspended — exactly the lifetime of the halt
  // which produced the variable.
  enum Provenance:
    case Local(slot: Int)
    case Captured(fieldPath: List[Text], holder: ObjectId, field: FieldId)
    case Field(owner: Text, target: ObjectId, field: FieldId)
    case Element(array: ObjectId, index: Int)
    case Cell(cell: ObjectId, elem: FieldId, inner: Provenance)

  // Whether a lazy binding has been evaluated. An unforced lazy val is *never* forced by the
  // debugger — forcing would change the program under observation — so its value is absent and
  // it renders as `∿∿∿`, the notation for unforced state.
  enum State derives Discernible:
    case Forced
    case Unforced

  object Snapshot:
    // Remote identities render as the class name (or the array's component letter) followed by a
    // fullwidth `＠` and the JDWP object identifier — echoing Java's `Play@1a2b` closely enough to
    // read instantly as an object identity, while staying distinct from any literal rendering.
    // Parameterised over subtypes because `Inspectable`'s `Self` is invariant (see `Jdwp.Value`).
    given inspectable: [snapshot <: Snapshot] => snapshot is Inspectable = render(_)

    private def render(snapshot: Snapshot): Text = snapshot match
      case Primitive(value) =>
        value.inspect

      case Str(_, text) =>
        text.inspect

      case Arr(id, component, length, prefix) =>
        // `indexed` numbers from `Prim`, so the subscript reads the zero-based `n0`.
        val items: List[Text] = prefix.indexed.map: (element, index) =>
          val subscript = index.n0.tt.stdlib.map: digit => (digit + 8272).toChar
          (subscript+render(element))

        // The prefix is bounded by `Halt.prefixLength`, so counting it is a handful of cells.
        val ellipsis = if length > prefix.size then "…" else ""

        items.join(t"⦋${letter(component)}", "∣", t"$ellipsis⦌＠${id.long}")

      case Obj(id, cls) =>
        val simple: Text = cls.offsetOf(".", Rtl).lay(cls)(cls.after(_))
        t"$simple＠${id.long}"

      case Null =>
        "null"

    private def letter(tag: Jdwp.Tag): String = tag match
      case Jdwp.Tag.ByteTag    => "🅱"
      case Jdwp.Tag.CharTag    => "🅲"
      case Jdwp.Tag.DoubleTag  => "🅳"
      case Jdwp.Tag.FloatTag   => "🅵"
      case Jdwp.Tag.IntTag     => "🅸"
      case Jdwp.Tag.LongTag    => "🅹"
      case Jdwp.Tag.ShortTag   => "🆂"
      case Jdwp.Tag.BooleanTag => "🆉"
      case _                   => "🅻"

  // The decoded, debugger-side view of a remote value: primitives arrive whole, strings and a
  // bounded prefix of each array are fetched eagerly, and any other object stays a summary for
  // on-demand expansion.
  enum Snapshot derives Discernible:
    case Primitive(value: Jdwp.Value)
    case Str(id: ObjectId, text: Text)
    case Arr(id: ObjectId, component: Jdwp.Tag, length: Int, prefix: List[Snapshot])
    case Obj(id: ObjectId, cls: Text)
    case Null

  given inspectable: Variable is Inspectable = variable =>
    val value = variable.state match
      case State.Unforced => "∿∿∿"
      case State.Forced   => variable.value.let(_.inspect).or("○")

    t"${variable.name}:$value"

  // Maps a JVM type signature to the wire tag with which to request a value of that type. Every
  // reference signature requests with the generic object tag; the VM's reply carries the precise
  // tag.
  private[vivisection] def tag(signature: Text): Jdwp.Tag =
    Jdwp.Tag(scala.Primitive.charAt(signature, 0))

  // Renders a JVM type signature as the Scala type it erased from, as far as the signature alone
  // can say: primitives by name, `Lscala/collection/List;` as `scala.collection.List`, arrays
  // recursively. A module class's trailing `$` is dropped and inner-class `$`s read as dots.
  private[vivisection] def demangle(signature: Text): Text =
    scala.Primitive.charAt(signature, 0) match
      case 'B' => "Byte"
      case 'C' => "Char"
      case 'D' => "Double"
      case 'F' => "Float"
      case 'I' => "Int"
      case 'J' => "Long"
      case 'S' => "Short"
      case 'Z' => "Boolean"
      case 'V' => "Unit"
      case '[' => t"Array[${demangle(signature.skip(1))}]"

      case 'L' =>
        val name = signature.skip(1).skip(1, Rtl)
        val stripped = if name.ends("$") then name.skip(1, Rtl) else name
        stripped.sub("/", ".").sub("$", ".")

      case _ =>
        signature

  // The name a wire tag implies, for values whose signature is not to hand (array elements).
  private[vivisection] def tagName(tag: Jdwp.Tag): Text = tag match
    case Jdwp.Tag.ByteTag    => "Byte"
    case Jdwp.Tag.CharTag    => "Char"
    case Jdwp.Tag.DoubleTag  => "Double"
    case Jdwp.Tag.FloatTag   => "Float"
    case Jdwp.Tag.IntTag     => "Int"
    case Jdwp.Tag.LongTag    => "Long"
    case Jdwp.Tag.ShortTag   => "Short"
    case Jdwp.Tag.BooleanTag => "Boolean"
    case Jdwp.Tag.VoidTag    => "Unit"
    case Jdwp.Tag.StringTag  => "String"
    case Jdwp.Tag.ArrayTag   => "Array"
    case _                   => "Object"

  // Strips the owner-qualified prefix from an outer-accessor field name: a class reaching an
  // enclosing instance's member `seed` sees it as a field named `pkg$Owner$$seed`, where the `$$`
  // separates the mangled owner path from the written name. Names without `$$` are returned as-is.
  private[vivisection] def fieldName(name: Text): Text =
    val index = scala.Primitive.lastIndexOf(name, "$$")
    if index < 0 then name else name.skip(index + 2)

  // Recovers the written name from a compiler-mangled capture field: `x$3` was `x`. `Unset` for
  // any name which does not carry a purely numeric suffix.
  private[vivisection] def captured(name: Text): Optional[Text] =
    val string = name
    val dollar = scala.Primitive.lastIndexOf(string, '$')

    if dollar <= 0 then Unset else
      val suffix = scala.Primitive.substring(string, dollar + 1)

      if scala.Primitive.length(suffix) > 0 && suffix.stdlib.forall(_.isDigit)
      then name.keep(dollar)
      else Unset

  // Recovers the written name from a lazy val's backing field: `x$lzy2` was `x`.
  private[vivisection] def lazyField(name: Text): Optional[Text] =
    val string = name
    val index = scala.Primitive.lastIndexOf(string, "$lzy")

    if index <= 0 then Unset else
      val suffix = scala.Primitive.substring(string, index + 4)

      if scala.Primitive.length(suffix) > 0 && suffix.stdlib.forall(_.isDigit)
      then name.keep(index)
      else Unset

// A logical variable visible at a suspended frame: the name and form the programmer wrote,
// recovered from the JVM's storage form before anything downstream sees it — captures
// un-flattened from their fields, ref cells unboxed, lazy sentinels read but never forced.
// `static` is the variable's declared Scala type, when TASTy resolution (a later phase) has
// supplied it; `erased` is always available from the JVM signature.
case class Variable
  ( name:       Text,
    static:     Optional[Text],
    erased:     Text,
    value:      Optional[Variable.Snapshot],
    provenance: Variable.Provenance,
    mutable:    Boolean,
    state:      Variable.State )
