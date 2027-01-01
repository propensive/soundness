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
package degustation

import java.nio.charset.StandardCharsets

import anticipation.*
import gossamer.*
import rudiments.{at, reverse}
import vacuous.*

import Pickled.*

// The little of a Java classfile that erasure and member lookup need: the class's name, kind and
// supertypes, and its members' names and descriptors — which, for a Java member, already *are*
// its erased signature. Of what is generic, only how many type parameters a class or a method
// has is read, since a signature counts them: a Java type parameter erases to its bound, which
// the descriptor spells out, and the erasure of a Scala reference to a Java class is the class.
@unexported
object Classfile:
  case class Method(name: Text, descriptor: Text, flags: Int, typeParams: Int)
  case class Field(name: Text, descriptor: Text, flags: Int)

  // A class named in a classfile's `InnerClasses` attribute: the binary name of the class it is
  // nested in, and whether it is static there.
  case class Nesting(outer: Text, static: Boolean)

  case class Class
    ( name:       Text,
      flags:      Int,
      superclass: Optional[Text],
      interfaces: List[Text],
      fields:     List[Field],
      methods:    List[Method],
      // The binary name of the enclosing class, from the `InnerClasses` attribute, and whether
      // the class is static within it.
      outer:      Optional[Text],
      static:     Boolean,
      typeParams: Int,
      // Every nested class the classfile refers to, its own nested classes or another's, by
      // binary name: a classfile must list each one it names.
      nestings:   Map[Text, Nesting] ):

    def isInterface: Boolean = (flags & 0x0200) != 0

  private val Interface = 0x0200

  // The number of type parameters a generic signature declares: two in `<K:Ljava/lang/Object;V:…>…`.
  // Colons occur nowhere else in a signature, and each parameter's name is followed by one; a
  // further bound's colon follows the `;` which ends the bound before it, or, where a parameter
  // has no class bound, the colon before it.
  def typeParameters(signature: Optional[Text]): Int =
    def count(text: String, from: Int, total: Int): Int =
      val colon = Primitive.indexOf(text, ':', from)

      if colon < 0 then total else
        val before = Primitive.codePointBefore(text, colon)
        count(text, colon + 1, if before == ';' || before == ':' then total else total + 1)

    signature.lay(0): signature =>
      if Primitive.startsWith(signature, "<") then count(signature, 0, 0) else 0

  // Reads the constant pool, the class header and the member tables; of the attributes, only
  // `Signature` and the class's `InnerClasses` are read.
  def apply(data: Data): Class =
    // [java-boundary] the constant pool's UTF-8 entries are decoded by `String(bytes, …)`
    val bytes = Array.unsafeJvm(data)
    var position = 0

    def u1(): Int =
      val value = bytes(position) & 0xff
      position += 1
      value

    def u2(): Int = (u1() << 8) | u1()
    def u4(): Int = (u2() << 16) | u2()

    if u4() != 0xcafebabe then throw Malformed("not a classfile")
    u2() // minor
    u2() // major

    val count = u2()
    val utf8 = Registry[Int, Text]()
    val classes = Registry[Int, Int]()
    var index = 1

    while index < count do
      u1() match
        case 1 =>
          val length = u2()
          utf8(index) = String(bytes, position, length, StandardCharsets.UTF_8)
          position += length

        case 3 | 4                      => position += 4
        case 5 | 6                      => position += 8; index += 1
        case 7                          => classes(index) = u2()
        case 8                          => position += 2
        case 9 | 10 | 11 | 12 | 17 | 18 => position += 4
        case 15                         => position += 3
        case 16                         => position += 2
        case 19 | 20                    => position += 2
        case other                      => throw Malformed(t"unknown constant pool tag $other")

      index += 1

    def className(reference: Int): Text =
      utf8.at(classes.fetch(reference, -1)).lay(throw Malformed(t"bad class reference $reference")):
        name => Primitive.replace(name, '/', '.')

    val flags = u2()
    val name = className(u2())
    val superIndex = u2()
    val superclass: Optional[Text] = if superIndex == 0 then Unset else className(superIndex)
    val interfaceCount = u2()
    val interfaces = List.fill(interfaceCount)(className(u2()))

    // A member's generic signature, if it has one; its other attributes are skipped.
    def signatureAttribute(): Optional[Text] =
      val attributes = u2()
      var attribute = 0
      var signature: Optional[Text] = Unset

      // The length is read before `position` advances: `position += u4()` would read `position`
      // first and lose the four bytes `u4` consumes.
      while attribute < attributes do
        val attributeName = utf8.fetch(u2(), "")
        val length = u4()
        val end = position + length
        if attributeName == "Signature" then signature = utf8.at(u2())
        position = end
        attribute += 1

      signature

    def member[result](make: (Text, Text, Int, Optional[Text]) => result): result =
      val memberFlags = u2()
      val memberName = utf8.fetch(u2(), "")
      val descriptor = utf8.fetch(u2(), "")
      make(memberName, descriptor, memberFlags, signatureAttribute())

    val fields = List.fill(u2()):
      member { (name, descriptor, flags, _) => Field(name, descriptor, flags) }

    val methods = List.fill(u2()):
      member: (name, descriptor, flags, signature) =>
        Method(name, descriptor, flags, typeParameters(signature))

    // Of the class's attributes, only `InnerClasses` is read, for the entry describing the class
    // itself: its enclosing class and whether it is static there.
    var outer: Optional[Text] = Unset
    var static = false
    var signature: Optional[Text] = Unset
    val nestings = Registry[Text, Nesting]()
    val attributes = u2()
    var attribute = 0

    while attribute < attributes do
      val attributeName = utf8.fetch(u2(), "")
      val length = u4()
      val end = position + length

      if attributeName == "InnerClasses" then
        val entries = u2()
        var entry = 0

        while entry < entries do
          val inner = u2()
          val outerIndex = u2()
          u2()
          val innerFlags = u2()

          if outerIndex != 0 && classes.defines(inner) then
            val nesting = Nesting(className(outerIndex), (innerFlags & 0x0008) != 0)
            nestings(className(inner)) = nesting

            if className(inner) == name then
              outer = nesting.outer
              static = nesting.static

          entry += 1

      else if attributeName == "Signature" then signature = utf8.at(u2())

      position = end
      attribute += 1

    Class(name, flags, superclass, interfaces, fields, methods, outer, static,
        typeParameters(signature), Map.freeze(nestings))

  // A descriptor's types as the model's types: references to the named classes, with primitives
  // as the Scala value classes they correspond to and arrays as `scala.Array` applications.
  object Descriptor:
    def parameters(descriptor: Text): List[Type] = parse(descriptor)(0)
    def result(descriptor: Text): Type = parse(descriptor)(1)

    def field(descriptor: Text): Type =
      val (parsed, _) = tpe(descriptor, 0)
      parsed

    private def parse(descriptor: Text): (List[Type], Type) =
      val text = descriptor
      var position = 1
      var params: List[Type] = Nil

      while Primitive.charAt(text, position) != ')' do
        val (tpe, next) = this.tpe(text, position)
        params = tpe :: params
        position = next

      val (result, _) = tpe(text, position + 1)
      (params.reverse, result)

    private def tpe(text: String, start: Int): (Type, Int) = Primitive.charAt(text, start) match
      case 'B' => (scala("Byte"), start + 1)
      case 'C' => (scala("Char"), start + 1)
      case 'D' => (scala("Double"), start + 1)
      case 'F' => (scala("Float"), start + 1)
      case 'I' => (scala("Int"), start + 1)
      case 'J' => (scala("Long"), start + 1)
      case 'S' => (scala("Short"), start + 1)
      case 'Z' => (scala("Boolean"), start + 1)
      case 'V' => (scala("Unit"), start + 1)

      case '[' =>
        val (element, next) = tpe(text, start + 1)
        (Type.Applied(scala("Array"), List(element)), next)

      case 'L' =>
        val end = Primitive.indexOf(text, ';', start)
        val name = Primitive.replace(Primitive.substring(text, start + 1, end), '/', '.')
        (Universe.classRef(name), end + 1)

      case other => throw Malformed(t"bad descriptor $text")

    private def scala(name: Text): Type = Type.TypeRef(name, Type.TermRefPkg("scala"))

  case class Malformed(detail: Text) extends RuntimeException(detail)
