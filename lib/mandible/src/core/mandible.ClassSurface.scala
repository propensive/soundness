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
package mandible

import java.lang.classfile as jlc
import java.lang.classfile.attribute as jlca

import anticipation.*
import gossamer.*
import gossamer.collationComparable
import gossamer.collations.codepointCollation
import rudiments.*
import symbolism.*
import vacuous.*
import rudiments.sortingAlgorithms.timsort
import murmuration.to

// The *declaration* surface of a classfile, as distinct from the bytecode surface `Classfile`
// exposes. Everything a compiled consumer can bind to at link time is here — names, descriptors,
// access flags, the supertype chain and the generic signatures a recompiling consumer reads back
// — and nothing else is: `Code`, `SourceFile`, `LineNumberTable` and the annotation attributes
// are all dropped, since none of them is linkage surface, and two builds of the same sources may
// legitimately differ in all of them.
object ClassSurface:
  enum Kind derives Discernible:
    case Method, Field

  // A member reduced to what the JVM resolves against. `signature` is the generic signature
  // attribute, kept because erasure discards the type arguments a consumer's *next* compile
  // needs; `constant` is the `ConstantValue` a `static final` field may have had inlined into
  // consumers already.
  case class Member
    ( kind:       Kind,
      name:       Text,
      descriptor: Text,
      flags:      Int,
      signature:  Optional[Text] = Unset,
      exceptions: List[Text]     = Nil,
      constant:   Optional[Text] = Unset ):

    // The member's selector within its owning class; the atom key is the owner's name with this
    // appended, so methods and fields of the same name never collide.
    def selector: Text = kind match
      case Kind.Method => t"#$name:$descriptor"
      case Kind.Field  => t".$name:$descriptor"

    def public: Boolean    = (flags & jlc.ClassFile.ACC_PUBLIC) != 0
    def protect: Boolean   = (flags & jlc.ClassFile.ACC_PROTECTED) != 0
    def priv: Boolean      = (flags & jlc.ClassFile.ACC_PRIVATE) != 0
    def static: Boolean    = (flags & jlc.ClassFile.ACC_STATIC) != 0
    def finl: Boolean      = (flags & jlc.ClassFile.ACC_FINAL) != 0
    def abstrakt: Boolean  = (flags & jlc.ClassFile.ACC_ABSTRACT) != 0
    def bridge: Boolean    = (flags & jlc.ClassFile.ACC_BRIDGE) != 0
    def synthetic: Boolean = (flags & jlc.ClassFile.ACC_SYNTHETIC) != 0

    // Package-private and private members are not consumer surface: no consumer outside the
    // runtime package can resolve against them, so they never become atoms.
    def visible: Boolean = public || protect

    // A `static final` field of primitive or `String` type whose value javac may already have
    // copied into every consumer's constant pool (JLS 13.4.9, `classfile.md` §11). Its value is
    // therefore *replaceable* surface, not rigid — see `ClassfileAtomizer`. A `ConstantValue`
    // on anything else is not a constant a consumer's compiler inlines, so the predicate tests
    // all three conditions, not merely the attribute's presence.
    def inlinable: Boolean =
      val constable = descriptor == t"Ljava/lang/String;" || descriptor.length == 1
      kind == Kind.Field && static && finl && constable && constant.present

  private def text(entry: jlc.constantpool.Utf8Entry): Text = entry.stringValue.nn.tt

  private def signatureOf(attributes: List[jlc.Attribute[?]]): Optional[Text] =
    attributes.reap:
      case attribute: jlca.SignatureAttribute => attribute.signature.nn.stringValue.nn.tt

  // The constant's *class* is folded alongside its value: `1` as an `Integer` and `"1"` as a
  // `String` are different contracts, and their `toString` forms are not.
  private def constantOf(attributes: List[jlc.Attribute[?]]): Optional[Text] =
    attributes.reap:
      case attribute: jlca.ConstantValueAttribute =>
        val value = attribute.constant.nn.constantValue.nn
        t"${runtimeClass(value).nn.getName.nn.tt}:${Universal.toString(value).nn.tt}"

  // A nested class's own `access_flags` record the *outer* view — a `protected` member class has
  // neither `ACC_PUBLIC` nor `ACC_PROTECTED` there — while its real accessibility lives in the
  // `InnerClasses` entry describing itself. Reading it back is what stops a protected nested
  // class from being silently treated as package-private and dropped from the interface.
  private def innerFlagsOf(attributes: List[jlc.Attribute[?]], name: Text): Optional[Int] =
    attributes.reap:
      case attribute: jlca.InnerClassesAttribute => attribute

    . let: attribute =>
        attribute.classes.nn.to[List].seek(_.innerClass.nn.asInternalName.nn.tt == name)
        . let(_.flagsMask)

  private def exceptionsOf(attributes: List[jlc.Attribute[?]]): List[Text] =
    attributes.reap:
      case attribute: jlca.ExceptionsAttribute =>
        // Sorted: the `Exceptions` attribute's order is source order, which is not contractual.
        // The `.nn` result is bound first: passed inline to `to`, its null-elision proxy leaks
        // into the inferred receiver type and fails to conform.
        val entries = attribute.exceptions.nn
        val names: List[Text] = entries.to[List].map(_.asInternalName.nn.tt)

        names.sort[List[Text]]

    . or(Nil)

  def apply(data: Data): ClassSurface =
    val model = jlc.ClassFile.of().nn.parse(Universal.cast[scala.Array[Byte]](data)).nn

    val fields = model.fields.nn.to[List].map: field =>
      val attributes = field.attributes.nn.to[List]

      Member
        ( Kind.Field,
          text(field.fieldName.nn),
          text(field.fieldType.nn),
          field.flags.nn.flagsMask,
          signatureOf(attributes),
          Nil,
          constantOf(attributes) )

    val methods = model.methods.nn.to[List].map: method =>
      val attributes = method.attributes.nn.to[List]

      Member
        ( Kind.Method,
          text(method.methodName.nn),
          text(method.methodType.nn),
          method.flags.nn.flagsMask,
          signatureOf(attributes),
          exceptionsOf(attributes),
          Unset )

    // Members are sorted by selector: `java.lang.classfile` yields them in file order, and file
    // order is an artifact of the compilation run, not of the interface (§11.2 requirement 3).
    val members: List[Member] = (fields + methods).order(_.selector.s)

    val name = model.thisClass.nn.asInternalName.nn.tt
    val attributes = model.attributes.nn.to[List]

    ClassSurface
      ( name,
        model.flags.nn.flagsMask,
        Optional(model.superclass.nn.orElse(null)).let(_.asInternalName.nn.tt),
        model.interfaces.nn.to[List].map(_.asInternalName.nn.tt).sort[List[Text]],
        signatureOf(attributes),
        members,
        innerFlagsOf(attributes, name) )

// The parsed declaration surface of one class. `name`, `superclass` and `interfaces` are JVM
// internal names (`java/lang/String`), which is the form every reference in a classfile uses.
case class ClassSurface
  ( name:       Text,
    flags:      Int,
    superclass: Optional[Text],
    interfaces: List[Text],
    signature:  Optional[Text],
    members:    List[ClassSurface.Member],
    innerFlags: Optional[Int] = Unset ):

  def interface: Boolean = (flags & jlc.ClassFile.ACC_INTERFACE) != 0
  def isFinal: Boolean   = (flags & jlc.ClassFile.ACC_FINAL) != 0
  def synthetic: Boolean = (flags & jlc.ClassFile.ACC_SYNTHETIC) != 0

  // Accessibility comes from the `InnerClasses` entry where there is one, since that is the only
  // place a nested class's `protected` survives.
  def access: Int = innerFlags.or(flags)

  def visible: Boolean =
    (access & (jlc.ClassFile.ACC_PUBLIC | jlc.ClassFile.ACC_PROTECTED)) != 0

  // The supertypes named directly by this class, superclass first: the order the JVM's own
  // resolution walks, and the order membership keying inherits members in.
  def supertypes: List[Text] = superclass.lay(interfaces)(_ :: interfaces)

  def member(selector: Text): Optional[ClassSurface.Member] =
    members.seek(_.selector == selector)
