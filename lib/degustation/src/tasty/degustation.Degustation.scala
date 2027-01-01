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

import scala.collection.immutable.Set
import scala.collection.mutable

import anticipation.*
import gossamer.*
import hieroglyph.*
import murmuration.*
import symbolism.*
import vacuous.*

import Pickled.*
import denominative.{nil, size}
import gossamer.collationComparable, gossamer.collations.codepointCollation
import murmuration.to
import proscenium.dysasymptotics.linearSize
import rudiments.sortingAlgorithms.timsort
import rudiments.{Scribe, all, at, collect, each, head, reap, seek, sort}

// The atomization rules of the Scala discipline, applied over the `Pickled` model of a module's
// TASTy with a `Universe` answering the two questions the bytes cannot: what a reference names,
// and what a declaration's parameters erase to. The folding principle (LIRA §10.3) governs every
// decision here, as it did when these rules ran over the compiler's reflection: declarations whose
// addition cannot break consumers stand alone as atoms; fragments whose addition can break
// consumers fold into their enclosing atom's value, so the entire compatibility check stays set
// arithmetic.
//
// Canonicalization is structural, never printed: symbols appear as fully-qualified names, types
// as a tag-length-value fold over the type constructors, type-lambda parameters as de Bruijn
// indices, and members in sorted key order. Positions, tool versions and sharing never enter the
// encoding. A construct outside the encoder's vocabulary is a hard error, so vocabulary drift in
// the toolchain is detected rather than silently absorbed.
object Degustation:
  class Unencodable(val construct: Text) extends RuntimeException(construct)

  // Atomizes the `.tasty` files of one module — each named by its classpath-relative path — against
  // the classpath `dependencies`, which must carry everything the files reference, including the
  // Scala library and the JDK's classes.
  def atomize(files: List[(Text, Data)], dependencies: Universe.Source): List[ScalaAtom] =
    val (universe, session) = begin(files, dependencies)
    files.each: (path, _) => universe.scope(path).let(session.file(_))

    session.result

  // The methods of the same files as the JVM has them: for each one a class file holds, the
  // class, name and descriptor it has there, against the key and the erased signature it has
  // here. Unlike `atomize`, it passes over nothing for being private, since a debugger stops in
  // a private method as in any other; a private method's key is the one its atom would have.
  //
  // There is a row for every method declared in a class, trait or object of the files, at any
  // depth, and for every constructor of a class. There is none for what is never compiled to a
  // method of its own — an inline method which implements no other, a macro, an erased method
  // — nor for a trait's constructor, a value's getter, a method local to another, or the
  // members of a class local to one; nor for what the compiler emits that no definition
  // corresponds to, which `Erasure#descriptor` lists. The constructor of a class nested in a
  // class takes the instance it is made within before its own parameters, and its row's
  // descriptor has it, where `Erasure#descriptor` alone has not. A private method which another
  // class reaches — a companion, a nested class — is renamed by the compiler to `Class$$name`:
  // the name here is the one it was declared with.
  def methods(files: List[(Text, Data)], dependencies: Universe.Source): List[ScalaMethod] =
    val (universe, session) = begin(files, dependencies)
    files.bind: (path, _) => universe.scope(path).lay(Nil)(session.methods(_))

  private def begin(files: List[(Text, Data)], dependencies: Universe.Source)
  :   (Universe, Session) =

    val own: Map[Text, Data] = files.to[Map]
    val paths: List[Text] = files.map(_(0)).distinct

    val module = new Universe.Source:
      def read(path: Text): Optional[Data] = own.at(path)

      def list(directory: Text): List[Text] =
        paths.filter(Primitive.startsWith(_, if directory == "" then "" else directory + "/"))
          . map(Primitive.substring(_, if directory == "" then 0 else directory.length + 1))
          . filter(Primitive.indexOf(_, '/') < 0)

    val universe = Universe(Universe.Source(module, dependencies))
    (universe, Session(universe))

  private class Session(universe: Universe):
    private val erasure = universe.erasure
    private val atoms: Register.Shared[String, ScalaAtom] = Register.Shared()

    // --- canonical binary encoding -----------------------------------------------------------
    private def uvarint(out: Scribe[Byte], value0: Long): Unit =
      var value = value0

      while value >= 0x80L do
        out.append(((value & 0x7f) | 0x80).toByte)
        value >>>= 7

      out.append(value.toByte)

    // The compiler renders a module class's qualified name through `qualToString`, which
    // sanitizes `<` and `>` to `$` across the whole string (`scala.<:<$` is `scala.$:$$`); a
    // member of a module class carries the sanitized owner. Other qualified names are untouched.
    private def spelled(name: String): String =
      val cut = Primitive.lastIndexOf(name, "$.") match
        case -1    => if Primitive.endsWith(name, "$") then name.length else -1
        case index => index + 1

      if cut < 0 then
        name
      else
        val opened = Primitive.replace(Primitive.substring(name, 0, cut), '<', '$')
        val prefix = Primitive.replace(opened, '>', '$')
        prefix + Primitive.substring(name, cut)

    private def utf8(out: Scribe[Byte], text: String): Unit =
      val bytes = Primitive.getBytes(text, "UTF-8")
      uvarint(out, bytes.length.toLong)

      val data = Data.build(bytes.length): array =>
        java.lang.System.arraycopy(bytes, 0, array, 0, bytes.length)

      out.append(data)

    private def tag(out: Scribe[Byte], char: Char): Unit = out.append(char.toByte)

    // --- symbols ----------------------------------------------------------------------------

    // What this layer knows of a definition the module's trees refer to: its fully-qualified
    // name, the key of the class or package that declares it, whether it is a type, whether it is
    // inline or a macro, its erased signature, and — for a definition in one of the module's own
    // files — its address and scope, so that locality can be decided.
    private case class Symbol
      ( fullName:  Text,
        ownerKey:  Text,
        isType:    Boolean,
        inline:    Boolean,
        signature: Text,
        address:   Optional[Int],
        scope:     Optional[Scope],
        isPackage: Boolean = false )

    // A package as a symbol: the compiler gives every package the signature of a non-method.
    private def packageSymbol(path: Text): Symbol =
      Symbol(path, path, false, false, "()", Unset, Unset, isPackage = true)

    private def symbolOf(tree: Tree, scope: Scope): Symbol = tree match
      case Tree.Ident(name, tpe) =>
        try symbolOfType(tpe, name.unsigned.text, scope)
        catch case error: Unencodable =>
          val detail = Universal.toString(tpe).stdlib.take(240)
          throw Unencodable(t"${error.getMessage.nn} [identifier ${name.text}: $detail]")

      case Tree.IdentTpt(name, tpe) => symbolOfType(tpe, name, scope)
      case Tree.Path(tpe)           => symbolOfType(tpe, "", scope)

      case Tree.Select(name, qualifier) =>
        val prefix = Universe.termType(qualifier)

        try select(name, prefix, scope)
        catch case error: Unencodable =>
          val detail = Universal.toString(prefix).stdlib.take(900)
          throw Unencodable(t"${error.getMessage.nn} [selection ${name.text} on $detail]")

      case Tree.SelectTpt(name, qualifier) =>
        selectType(name, Universe.termType(qualifier), scope)

      case Tree.SelectIn(name, qualifier, owner) => selectIn(name, owner, scope)
      case Tree.QualifiedThis(qualifier)         => symbolOf(qualifier, scope)
      case Tree.Typed(expression, _)             => symbolOf(expression, scope)
      case Tree.Inlined(expression, _, _)        => symbolOf(expression, scope)
      case Tree.Apply(function, _)               => symbolOf(function, scope)
      case Tree.TypeApply(function, _)           => symbolOf(function, scope)

      case other =>
        throw Unencodable(t"symbol of ${runtimeClass(other).getSimpleName.nn}")

    private def symbolOfType(tpe: Type, name: Text, scope: Scope): Symbol = tpe match
      case Type.TermRefDirect(address)     => local(address, scope)
      case Type.TermRefLocal(address, _)   => local(address, scope)
      case Type.TypeRefDirect(address)     => local(address, scope)
      case Type.TypeRefLocal(address, _)   => local(address, scope)
      case Type.TermRef(name, prefix)      => select(name, prefix, scope)
      case Type.TermRefIn(name, _, owner)  => selectIn(name, owner, scope)
      case Type.TypeRef(name, prefix)      => selectType(name, prefix, scope)
      case Type.TypeRefIn(name, prefix, _) => selectType(name, prefix, scope)
      case Type.TermRefPkg(name)           => packageSymbol(name)
      case Type.TypeRefPkg(name)           => packageSymbol(name).copy(isType = true)
      // The compiler gives a type symbol the signature of a non-method.
      case Type.This(cls)                  => symbolOfType(cls, name, scope)
      case Type.Annotated(underlying, _)   => symbolOfType(underlying, name, scope)
      case Type.Applied(constructor, _)    => symbolOfType(constructor, name, scope)

      case Type.Foreign(path, inner) =>
        universe.scope(path).lay(symbolOfType(inner, name, scope))(symbolOfType(inner, name, _))

      // A type lambda or bounds standing for a type (an export forwarder's alias, say) names
      // what its body or bound does.
      case Type.Lambda(_, _, _, result)      => symbolOfType(result, name, scope)
      case Type.Abstraction(_, _, _, result) => symbolOfType(result, name, scope)
      case Type.Opaque(alias, _)             => symbolOfType(alias, name, scope)
      case Type.Bounds(low, high, _)         => symbolOfType(high.or(low), name, scope)

      case other =>
        throw Unencodable(t"symbol of type ${runtimeClass(other).getSimpleName.nn}")

    // The method a `throw` applies, which the compiler defines in no file.
    private val throwSymbol: Symbol =
      val signature = "(java.lang.Throwable)scala.Nothing"
      Symbol("<special-ops>.throw", "<special-ops>", false, false, signature, Unset, Unset)

    // A definition in one of the module's files, by address.
    private def local(address: Int, scope: Scope): Symbol =
      val tree = scope.definition(address).or(throw Unencodable(t"no definition at $address"))

      val fullName = scope.names.at(address).or:
        // A local definition is named for diagnostics only.
        tree match
          case Tree.ValDef(_, name, _, _, _)    => name.text
          case Tree.DefDef(_, name, _, _, _, _) => name.text
          case Tree.TypeDef(_, name, _, _)      => name
          case Tree.TypeParam(_, name, _, _)    => name
          case Tree.Param(_, name, _, _)        => name.text
          case Tree.Bind(_, name, _, _, _)      => name
          case _                                => "<local>"

      val ownerKey = scope.enclosingClass(address).let(ownerKeyOf(_, scope)).or:
        scope.owners.at(address) match
          case pkg: Text => pkg
          case _         => ""

      val (isType, inline) = tree match
        case Tree.TypeDef(_, _, _, _) | Tree.TypeParam(_, _, _, _) => (true, false)

        case Tree.DefDef(_, _, _, _, _, modifiers) =>
          (false, modifiers.has(Flag.Inline) || modifiers.has(Flag.Macro))

        case Tree.ValDef(_, _, _, _, modifiers) =>
          (false, modifiers.has(Flag.Inline) || modifiers.has(Flag.Macro))

        case _ => (false, false)

      val owner = scope.enclosingClass(address).let(classAt(_, scope))
      val signature = if isType then "()" else signatureText(tree, scope, owner)
      Symbol(fullName, ownerKey, isType, inline, signature, address, scope)

    private def classAt(address: Int, scope: Scope): Optional[Universe.ClassInfo] =
      scope.names.at(address).let(universe.classOf(_))

    // The owner key of the class at `address`: the package for a top-level-definition carrier,
    // the class's full name otherwise.
    private def ownerKeyOf(address: Int, scope: Scope): Text =
      val name = scope.names.at(address).or("")

      if isCarrier(name) then
        scope.owners.at(address) match
          case pkg: Text => pkg
          case _         => name

      else
        name

    private def ownerKeyOf(info: Universe.ClassInfo): Text =
      if isCarrier(info.fullName) then info.pkg else info.fullName

    // A top-level-definition carrier, by its own name: a class nested in one (an opaque type's
    // companion) is not one.
    private def isCarrier(fullName: Text): Boolean =
      Primitive.endsWith(fullName, "$package") || Primitive.endsWith(fullName, "$package$")

    // A term member selected from a prefix: the declaring class, by name and signature. A member
    // of a refinement — a polymorphic function's `apply` — belongs to the refined class, with the
    // refinement's own type.
    private def select(name: Name, prefix: Type, scope: Scope): Symbol = prefix match
      case Type.Refined(parent, refined, _) if refined == name.unsigned.text =>
        // The compiler joins the refinement with the parent's member of that name, whose symbol
        // the selection then carries; a refinement of a name the parent lacks — a polymorphic
        // function's `apply` — has no symbol at all.
        val owner = universe.classOf(parent, scope).or:
          throw Unencodable(t"refined class of $refined")

        if universe.termsIn(owner, refined).nil
        then Symbol("<none>", "", false, false, "()", Unset, Unset)
        else memberSymbol(owner, name)

      case Type.Annotated(underlying, _) => select(name, underlying, scope)

      case Type.Foreign(path, inner) =>
        universe.scope(path).lay(select(name, inner, scope))(select(name, inner, _))

      // An applied method reference — `x.asInstanceOf[T]`, `head(xs)(using t)` — has the method's
      // result with the type and term arguments in place of its parameters, which is where a
      // dependent result (`t.Operand`) comes to refer to the argument.
      case Type.Applied(Type.TermRef(_, _) | Type.TermRefIn(_, _, _) | Type.TermRefDirect(_)
        | Type.TermRefLocal(_, _) | Type.AppliedTerms(_, _), _) | Type.AppliedTerms(_, _) =>
        val (applied, appliedScope) = universe.applicationType(prefix, scope)
        if applied == prefix then throw Unencodable(t"application of ${name.text}'s prefix")
        select(name, applied, appliedScope.or(scope))

      // A selection on `C.this` may name a member of `C`'s declared self type.
      case Type.This(cls) =>
        try select0(name, prefix, scope)
        catch case error: Unencodable =>
          universe.classOf(cls, scope).let(universe.selfType(_)) match
            case self: Type => select(name, self, scope)
            case _          => throw error

      case _ => universe.parts(prefix, scope) match
        // A member of an intersection comes from whichever part has it.
        case (left: Type, right: Type) =>
          try select(name, left, scope) catch case _: Unencodable => select(name, right, scope)

        case _ => select0(name, prefix, scope)

    private def select0(name: Name, prefix: Type, scope: Scope): Symbol =
      universe.resolve(prefix, scope) match
        // A term's members are those of its declared type, refinements and all.
        case Resolution.Term(declared, termScope) =>
          select(name, declared, termScope.or(scope))

        case Resolution.Alias(0, apply, aliasScope, _, _) =>
          select(name, apply(List()), aliasScope.or(scope))

        case Resolution.Abstract(high, boundScope) => select(name, high, boundScope.or(scope))
        case Resolution.Class(info, _, _)          => memberSymbol(info, name)

        case Resolution.Package(path) =>
          // A term in a package is an object, a top-level definition in a carrier, or a package.
          val fullName = Universe.qualify(path, name.unsigned.text)

          universe.classOf(t"$fullName$$") match
            case module: Universe.ClassInfo =>
              Symbol(fullName, path, false, false, "()", Unset, Unset)

            // A Java class named as a term holds its statics.
            case _ if universe.classOf(fullName).lay(false)(_.java) =>
              Symbol(fullName, path, false, false, "()", Unset, Unset)

            case _ =>
              val carried: Optional[(Universe.ClassInfo, Member)] =
                universe.packageObjectMember(path, name.unsigned.text, Set(Kind.Val, Kind.Def))

              carried.let { pair => memberSymbol(pair(0), name) }.or:
                universe.resolve(Type.TermRef(name, prefix), scope) match
                  case Resolution.Package(sub) => packageSymbol(sub)

                  case other =>
                    throw Unencodable(t"member ${name.text} of package $path: $other")

        case other => throw Unencodable(t"prefix of ${name.text}: $other")

    private def selectIn(name: Name, owner: Type, scope: Scope): Symbol =
      universe.owner(owner, scope) match
        case Resolution.Class(info, _, _) => memberSymbol(info, name)
        case other                        => throw Unencodable(t"owner of ${name.text}: $other")

    private def memberSymbol(info: Universe.ClassInfo, name: Name): Symbol =
      def missing: Symbol = throw Unencodable(t"no member ${name.text} in ${info.fullName}")

      universe.choose(info, name).lay(missing): pair =>
        val (owner, member) = pair
        // A Java class's statics belong to its module class.
        val static = owner.java && member.flags.contains(Flag.Static)
        val ownerName = if static then t"${owner.fullName}$$" else owner.fullName
        val ownerKey = if static then ownerName else ownerKeyOf(owner)
        val inline = member.flags.contains(Flag.Inline) || member.flags.contains(Flag.Macro)
        val address: Optional[Int] = if member.address < 0 then Unset else member.address

        val target = targeted(universe.targetOf(owner, member), member.name)
        val signature = t"$target${erasure.signature(owner, member)}"
        val fullName = t"$ownerName.${member.name}"
        Symbol(fullName, ownerKey, false, inline, signature, address, owner.scope)

    private def selectType(name: Text, prefix: Type, scope: Scope): Symbol =
      def typeMember(owner: Universe.ClassInfo, member: Member): Symbol =
        val fullName = qualifiedMember(owner, name)
        Symbol(fullName, ownerKeyOf(owner), true, false, "()", Unset, owner.scope)

      def noSymbol: Symbol = Symbol("<none>", "", true, false, "()", Unset, Unset)

      def general(): Symbol = universe.parts(prefix, scope) match
        // A member of an intersection comes from whichever part has it.
        case (left: Type, right: Type) =>
          try selectType(name, left, scope)
          catch case _: Unencodable => selectType(name, right, scope)

        case _ => universe.resolve(prefix, scope) match
          // A term's type members are its declared type's, refinements and all.
          case Resolution.Term(declared, termScope) =>
            selectType(name, declared, termScope.or(scope))

          // An abstract type's members are its upper bound's, which may be an intersection.
          case Resolution.Abstract(high, boundScope) =>
            selectType(name, high, boundScope.or(scope))

          // An opaque type's members are those of the type it stands for, a refinement's in
          // particular: outside its scope only its bounds are seen, but nothing which compiled
          // there selects a member the bounds lack.
          case Resolution.Alias(0, apply, aliasScope, _, true) =>
            selectType(name, apply(List()), aliasScope.or(scope))

          case _ => dealias(prefix, scope) match
            // An alias's members are its expansion's, a refinement's in particular.
            case expansion: Type => selectType(name, expansion, scope)
            case _               => selectType0(name, prefix, scope)

      prefix match
        // A refinement's type member has no symbol unless the parent declares it too.
        case Type.Refined(parent, refined, _) if refined == name =>
          val kinds = Set(Kind.Type, Kind.Class)

          universe.classOf(parent, scope).let(universe.memberIn(_, name, kinds))
            . lay(noSymbol): pair => typeMember(pair(0), pair(1))

        case Type.Refined(parent, _, _)    => selectType(name, parent, scope)
        case Type.Annotated(underlying, _) => selectType(name, underlying, scope)

        case Type.Foreign(path, inner) =>
          universe.scope(path).lay(selectType(name, inner, scope))(selectType(name, inner, _))

        // A selection on `C.this` may name a type member of `C`'s declared self type.
        case Type.This(cls) =>
          try general()
          catch case error: Unencodable =>
            universe.classOf(cls, scope).let(universe.selfType(_)) match
              case self: Type => selectType(name, self, scope)
              case _          => throw error

        case _ => general()

    private def selectType0(name: Text, prefix: Type, scope: Scope): Symbol =
      def typeMember(owner: Universe.ClassInfo, member: Member): Symbol =
        val fullName = qualifiedMember(owner, name)
        Symbol(fullName, ownerKeyOf(owner), true, false, "()", Unset, owner.scope)

      universe.owner(prefix, scope) match
        case Resolution.Class(info, _, _) =>
          // A Java class's nested classes are not among its classfile's members.
          def javaNested: Optional[Symbol] =
            if !info.java then Unset
            else universe.classOf(t"${info.fullName}$$$name").let: nested =>
              Symbol(nested.fullName, ownerKeyOf(nested), true, false, "()", Unset, Unset)

          def missing: Symbol =
            val detail = Universal.toString(prefix).stdlib.take(200)
            throw Unencodable(t"no type $name in ${info.fullName} [prefix $detail]")

          universe.memberIn(info, name, Set(Kind.Type, Kind.Class))
            . lay(javaNested.or(missing)): pair =>
              val (owner, member) = pair
              typeMember(owner, member)

        case Resolution.Package(path) =>
          val fullName = Universe.qualify(path, name)

          // `scala.AnyRef` is the compiler's own alias of `java.lang.Object`, in no file; a
          // reference to it names the alias.
          if fullName == "scala.AnyRef" || fullName == Universe.fromJavaObject ||
            Universe.impureFunction(fullName).present
          then
            Symbol(fullName, path, true, false, "()", Unset, Unset)

          else
            universe.classOf(fullName) match
              case info: Universe.ClassInfo =>
                Symbol(info.fullName, ownerKeyOf(info), true, false, "()", Unset, info.scope)

              case _ =>
                val carried: Optional[(Universe.ClassInfo, Member)] =
                  universe.packageObjectMember(path, name, Set(Kind.Type, Kind.Class))

                carried.let: pair => typeMember(pair(0), pair(1))
                  . or(throw Unencodable(t"no type $fullName"))

        case other => throw Unencodable(t"prefix of type $name: $other")

    // A member's full name as the compiler spells it: its declaring class's full name, carrier
    // objects included, then the member's name.
    private def qualifiedMember(owner: Universe.ClassInfo, name: Text): Text =
      t"${owner.fullName}.$name"

    // Whether the definition `symbol` lies inside the definition at `enclosing` in `scope`.
    // Whether the definition `symbol` lies inside the definition at `enclosing` in `scope`, or is
    // that definition: a recursive reference to the inlined method is local to its body too.
    private def isWithin(symbol: Symbol, enclosing: Int, scope: Scope): Boolean =
      symbol.address.lay(false): address =>
        symbol.scope.lay(false)(_.path == scope.path) &&
          (address == enclosing || scope.within(address, enclosing))

    // --- types --------------------------------------------------------------------------------

    // A binder in scope while encoding a type: a methodic type or lambda, by the address the
    // `PARAMtype` references name it by, and the addresses of parameters it binds when it was
    // spelled as definitions.
    private case class Binder(address: Int, params: List[Int])

    private def denylisted(fullName: Text): Boolean =
      val diagnostic = Set(
        "scala.deprecated", "scala.deprecatedInheritance", "scala.deprecatedOverriding",
        "scala.annotation.deprecatedName", "scala.annotation.implicitNotFound",
        "scala.annotation.implicitAmbiguous", "scala.annotation.migration",
        "scala.annotation.nowarn", "scala.annotation.unused")

      val interop = List(
        "scala.scalajs.js.annotation.", "scala.scalanative.unsafe.",
        "scala.annotation.internal.", "scala.annotation.unchecked.")

      diagnostic.contains(fullName) || interop.exists: prefix =>
        Primitive.startsWith(fullName, prefix)

    // Capture annotations are capture checking's, and no atom holds one: `encodeType` leaves them
    // out wherever they stand, so a type is encoded as it was pickled but for what it captures.
    // That is the one form which does not depend on the compiler reading it. A compiler with
    // capture checking on keeps the annotations through every type map; one without it drops
    // them from each type it maps (`RetainingAnnotation.mapWith`), expands the aliases they were
    // under, and leaves them in the types it did not map; and it is the first capture-checked
    // file a compiler reads which turns capture checking on for the files after it.
    private def retainsLike(annotation: Tree, scope: Scope): Boolean =
      val name = annotationName(annotation, scope)

      name == "scala.annotation.retains" || name == "scala.annotation.retainsCap" ||
        name == "scala.annotation.retainsByName"

    // The compiler's `dealiasKeepAnnotsAndOpaques`: the full expansion of an alias reference or
    // application, through annotations, or `Unset` when there is nothing to expand.
    private def dealias(tpe: Type, scope: Scope): Optional[Type] =
      def pinned(expansion: Type, aliasScope: Optional[Scope]): Type =
        aliasScope.lay(expansion): aliasScope => Type.Foreign(aliasScope.path, expansion)

      def step(tpe: Type, scope: Scope): Optional[Type] = tpe match
        case Type.Applied(constructor, arguments) =>
          universe.resolve(constructor, scope) match
            case Resolution.Alias(arity, apply, aliasScope, body, false)
              if arity > 0 && arity == arguments.size =>
              val pinnedArguments = Universe.pin(arguments, scope)
              val bodyScope = aliasScope.or(scope)

              val expansion = body match
                case Type.Lambda(address, _, _, result) =>
                  Universe.substitute(result, address, pinnedArguments)

                case Type.Abstraction(params, _, _, result) =>
                  Universe.replace(result, params, pinnedArguments)

                case _ => apply(pinnedArguments)

              pinned(foldAndOr(expansion, bodyScope), aliasScope)

            case _ => Unset

        case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefDirect(_)
          | Type.TypeRefLocal(_, _) =>
          universe.resolve(tpe, scope) match
            case Resolution.Alias(0, apply, aliasScope, _, false) =>
              pinned(apply(List()), aliasScope)

            case _ => Unset

        case Type.Annotated(underlying, annotation) =>
          step(underlying, scope).let(Type.Annotated(_, annotation))

        case Type.Foreign(path, inner) =>
          universe.scope(path).lay(step(inner, scope))(step(inner, _)).let(Type.Foreign(path, _))

        case _ => Unset

      def chain(tpe: Type): Type = step(tpe, scope).lay(tpe)(chain)

      step(tpe, scope).let(chain)

    // `avoidPrivateLeaks` runs over every non-synthetic member's info and dealiases any
    // unqualified-private type alias it refers to, which only a definition in the alias's own
    // class can (so the reference is by address); the expansion is itself checked.
    private def privateLeaks(tpe: Type, scope: Scope): Type =
      def hidden(address: Int): Boolean = scope.definition(address) match
        case Tree.TypeDef(_, _, rhs, modifiers) =>
          !rhs.isInstanceOf[Tree.Template] && modifiers.has(Flag.Private) &&
            !modifiers.has(Flag.Opaque)

        case _ => false

      def expand(reference: Type, address: Int, arguments: List[Type]): Type =
        universe.resolve(reference, scope) match
          case Resolution.Alias(arity, apply, aliasScope, _, false) if arity == arguments.size =>
            val expansion = foldAndOr(apply(Universe.pin(arguments, scope)), aliasScope.or(scope))

            val pinned = aliasScope.lay(expansion): aliasScope =>
              Type.Foreign(aliasScope.path, expansion)

            privateLeaks(pinned, scope)

          case _ => if arguments.nil then reference else Type.Applied(reference, arguments)

      Universe.transform(tpe):
        case Type.Applied(reference @ Type.TypeRefDirect(address), arguments) if hidden(address) =>
          expand(reference, address, arguments)

        case Type.Applied(reference @ Type.TypeRefLocal(address, _), arguments)
          if hidden(address) =>
          expand(reference, address, arguments)

        case reference @ Type.TypeRefDirect(address) if hidden(address) =>
          expand(reference, address, List())

        case reference @ Type.TypeRefLocal(address, _) if hidden(address) =>
          expand(reference, address, List())

    // A method parameter's type as `MethodType.fromSymbols` adapts it: a repeated
    // parameter's `@Repeated Seq[T]` made `<repeated>[T]`, and a `consume` annotation on the
    // parameter copied onto its type.
    private def parameterInfo(param: Tree.Param, scope: Scope): Type =
      val declared = Universe.typeOf(param.tpt)

      // `revealInto`: a covariant `T @$into` — the suppressed form the compiler pickles for a
      // synthetic member's parameter — is `into[T]` again, by its external name.
      def reveal(tpe: Type): Type = tpe match
        case Type.Annotated(underlying, annotation)
          if annotationName(annotation, scope) == "scala.annotation.internal.$into" =>
          val conversion = Type.TermRef(Name.Simple("Conversion"), Type.TermRefPkg("scala"))
          val into = Type.TypeRef("into", conversion)
          Type.Applied(into, List(reveal(underlying)))

        case Type.Annotated(underlying, annotation) =>
          Type.Annotated(reveal(underlying), annotation)

        case Type.ByName(underlying) => Type.ByName(reveal(underlying))
        case other                   => other

      val repeated = reveal(declared) match
        case Type.Annotated(Type.Applied(_, arguments), annotation)
          if annotationName(annotation, scope) == "scala.annotation.internal.Repeated" =>
          Type.Applied(Type.TypeRef("<repeated>", Type.TermRefPkg("scala")), arguments)

        case other => other

      def annotate(tpe: Type, annotation: Tree): Type = tpe match
        case Type.ByName(underlying) => Type.ByName(annotate(underlying, annotation))
        case other                   => Type.Annotated(other, annotation)

      param.modifiers.annotations
        . seek: annotation =>
            annotationName(annotation.tree, scope) == "scala.caps.internal$.consume"

        . lay(repeated): consume => annotate(repeated, consume.tree)

    // The class of an annotation: its tree may name the class through an alias (`proscenium`
    // re-exports `targetName`), which the compiler's `annotClass` sees through.
    private def annotationName(annotation: Tree, scope: Scope): Text =
      def classOf(tpe: Type, scope: Scope): Text =
        val head = tpe match
          case Type.Applied(constructor, _) => constructor
          case other                        => other

        universe.resolve(head, scope) match
          case Resolution.Alias(0, apply, aliasScope, _, false) =>
            classOf(apply(List()), aliasScope.or(scope))

          case Resolution.Class(info, _, _) => info.fullName
          case _                            => symbolOfType(head, "", scope).fullName

      classOf(Universe.annotationType(annotation), scope)

    // The addresses of the parameters of the clause of the definition at `address` whose names
    // are `names`, or none when the binder is not a definition's.
    private def clauseAddresses(address: Int, names: List[Text], scope: Scope): List[Int] =
      universe.clauseAddresses(address, names, scope, typeClause = false)

    private def clauseAddresses(address: Int, names: List[Text], scope: Scope, typeClause: Boolean)

    :   List[Int] =

      universe.clauseAddresses(address, names, scope, typeClause)

    // The compiler's `typeSymbol` of a `this` type is its class's self type's: the class itself
    // without a declared self type, else whatever the declared self type names — nothing, for an
    // intersection.
    private def thisSymbol(cls: Type, scope: Scope): Text =
      val info = universe.classOf(cls, scope)

      val self: Optional[Tree] = info.let: info =>
        if info.isObject || info.address < 0 then Unset
        else info.scope.let(_.definition(info.address)).let:
          case Tree.TypeDef(_, _, Tree.Template(_, _, _, self, _), _) => self.let(_(1))
          case _                                                      => Unset

      // The class's self type with a declared one is `givenSelf & C`
      // (`Universe.ClassInfo.selfType`), an intersection whatever is declared, and an intersection
      // names no symbol.
      self.lay(symbolOfType(cls, "", scope).fullName): _ => "<none>"

    // Structural type encoding. `binders` tracks enclosing lambda-like binders outermost-last,
    // so parameter references encode as (de Bruijn depth, index) and binder names vanish.
    private def encodeType
      ( out: Scribe[Byte], tpe: Type, binders: List[Binder], scope: Scope )

    :   Unit =

      def recur(inner: Type, inner2: List[Binder] = binders): Unit =
        encodeType(out, inner, inner2, scope)

      // How many binders out the nearest binder of an address is, if any is.
      def depthOf(address: Int): Optional[Int] =
        def recur(todo: List[Binder], depth: Int): Optional[Int] = todo match
          case binder :: rest => if binder.address == address then depth else recur(rest, depth + 1)
          case Nil            => Unset

        recur(binders, 0)

      // The position of an address among a binder's parameters, counted from `index`.
      def position(params: List[Int], address: Int, index: Int): Optional[Int] = params match
        case head :: tail => if head == address then index else position(tail, address, index + 1)
        case Nil          => Unset

      // A reference to a parameter of an enclosing binder, by address: how many binders out
      // the nearest is which has it, and its position among that binder's parameters.
      def paramOf(address: Int): Option[(Int, Int)] =
        def recur(todo: List[Binder], depth: Int): Option[(Int, Int)] = todo match
          case binder :: rest =>
            position(binder.params, address, 0).lay(recur(rest, depth + 1)): index =>
              Some((depth, index))

          case Nil =>
            None

        recur(binders, 0)

      tpe match
        case Type.TypeRefDirect(address) =>
          paramOf(address) match
            case Some((depth, index)) =>
              tag(out, 'p')
              uvarint(out, depth.toLong)
              uvarint(out, index.toLong)

            case None =>
              tag(out, 'R')
              utf8(out, spelled(symbolOfType(tpe, "", scope).fullName))

        case Type.TypeRefLocal(address, _) =>
          paramOf(address) match
            case Some((depth, index)) =>
              tag(out, 'p')
              uvarint(out, depth.toLong)
              uvarint(out, index.toLong)

            case None =>
              tag(out, 'R')
              utf8(out, spelled(symbolOfType(tpe, "", scope).fullName))

        case Type.TermRefDirect(address) =>
          paramOf(address) match
            case Some((depth, index)) =>
              tag(out, 'p')
              uvarint(out, depth.toLong)
              uvarint(out, index.toLong)

            case None =>
              tag(out, 'S')
              utf8(out, spelled(termTypeSymbol(tpe, scope)))

        case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefPkg(_) =>
          tag(out, 'R')
          utf8(out, spelled(symbolOfType(tpe, "", scope).fullName))

        case Type.TermRef(_, _) | Type.TermRefIn(_, _, _) | Type.TermRefLocal(_, _)
          | Type.TermRefPkg(_) =>
          tag(out, 'S')
          utf8(out, spelled(termTypeSymbol(tpe, scope)))

        case Type.Applied(constructor, arguments) =>
          reduceApplication(tpe, scope) match
            case reduced: Type => recur(reduced)

            case _ =>
              tag(out, 'A')
              recur(constructor)
              uvarint(out, arguments.size.toLong)
              arguments.each(recur(_))

        case Type.And(left, right) =>
          tag(out, '&')
          recur(left)
          recur(right)

        case Type.Or(left, right) =>
          tag(out, '|')
          recur(left)
          recur(right)

        case Type.ByName(underlying) =>
          tag(out, 'N')
          recur(underlying)

        case Type.Annotated(underlying, annotation) =>
          // Interop and diagnostic annotations are denylisted (they never alter what Scala
          // consumers can depend on), and what a type captures is capture checking's alone;
          // every other retained annotation folds.
          val name = annotationName(annotation, scope)

          if denylisted(name) || retainsLike(annotation, scope) then recur(underlying) else
            tag(out, '@')
            utf8(out, name)
            recur(underlying)

        case Type.Literal(constant) =>
          tag(out, 'C')
          encodeConstant(out, constant, binders, scope)

        case Type.Lambda(address, names, bounds, result) =>
          tag(out, 'L')
          uvarint(out, names.size.toLong)
          val inner = Binder(address, Nil) :: binders
          bounds.each(recur(_, inner))
          recur(result, inner)

        case Type.Abstraction(params, names, bounds, result) =>
          tag(out, 'L')
          uvarint(out, names.size.toLong)
          val inner = Binder(-1, params) :: binders
          bounds.each(recur(_, inner))
          recur(result, inner)

        // A methodic type spelled by a definition's clauses (a refinement's method, say) binds
        // the parameters of the clause with its names; a dependent result refers to them by
        // address.
        case Type.Method(address, names, params, result, clause) =>
          tag(out, 'M')
          if clause != Clause.Plain then tag(out, 'i')
          uvarint(out, names.size.toLong)
          val addresses = clauseAddresses(address, names, scope, typeClause = false)
          val inner = Binder(address, addresses) :: binders
          params.each(recur(_, inner))
          recur(result, inner)

        case Type.Poly(address, names, bounds, result) =>
          tag(out, 'P')
          uvarint(out, names.size.toLong)
          val addresses = clauseAddresses(address, names, scope, typeClause = true)
          val inner = Binder(address, addresses) :: binders
          bounds.each(recur(_, inner))
          recur(result, inner)

        case Type.Param(binder, number) =>
          tag(out, 'p')
          uvarint(out, depthOf(binder).or(binders.size).toLong)
          uvarint(out, number.toLong)

        case Type.This(cls) =>
          tag(out, 'H')
          utf8(out, spelled(thisSymbol(cls, scope)))

        case Type.Super(thisType, underlying) =>
          tag(out, 'U')
          recur(thisType)
          recur(underlying)

        case Type.Refined(parent, name, info) =>
          tag(out, 'F')
          recur(parent)
          utf8(out, name)
          recur(info)

        case Type.Bounds(low, high, _) =>
          tag(out, 'B')
          recur(low)
          recur(high.or(low))

        case Type.Opaque(_, bounds) => recur(bounds)

        case Type.Recursive(address, parent) =>
          tag(out, 'r')
          recur(parent, Binder(address, Nil) :: binders)

        case Type.RecursiveThis(address) =>
          tag(out, 'h')
          uvarint(out, depthOf(address).or(0).toLong)

        case Type.Flexible(underlying) => recur(underlying)

        // A term application stands in for a type only while a selection on it is resolved.
        case Type.AppliedTerms(_, _) => throw Unencodable("a term application as a type")

        case Type.Match(bound, scrutinee, cases) =>
          tag(out, 'X')
          recur(bound)
          recur(scrutinee)
          uvarint(out, cases.size.toLong)
          cases.each(recur(_))

        case Type.MatchCase(pattern, rhs) =>
          tag(out, 'x')
          recur(pattern)
          recur(rhs)

        // A type pattern's binder is a type symbol of its own, named like a method-local type.
        case Type.Bind(address, _, _) => recur(Type.TypeRefDirect(address))

        case Type.Foreign(path, inner) =>
          universe.scope(path).lay(recur(inner))(encodeType(out, inner, binders, _))

    // The compiler reduces an application of a type alias as it reads it (`appliedTo`): an
    // application of a type lambda itself is instantiated, and so is one of an alias whose body is
    // an eta-expansion — `type F[A, B] = G[A, B]` — which becomes `G[args]`; any other alias
    // application stays as written. Returns the reduced type, pinned to the alias's file, or
    // `Unset` when the application stands.
    private def reduceApplication(tpe: Type, scope: Scope): Optional[Type] = tpe match
      case Type.Applied(constructor, arguments) =>
        val pinned = Universe.pin(arguments, scope)

        constructor match
          case Type.Lambda(address, _, _, result) =>
            Universe.substitute(result, address, pinned)

          case Type.Abstraction(params, _, _, result) =>
            Universe.replace(result, params, pinned)

          // An application with a wildcard argument reduces (the compiler's `Reducer`) when every
          // occurrence of the parameters can take the wildcard: as a type argument of a class, or
          // as the alias of a refinement, which becomes the wildcard's bounds.
          case _ if arguments.exists(wildcardArgument) =>
            universe.resolve(constructor, scope) match
              case Resolution.Alias(arity, apply, aliasScope, _, false)
                if arity == arguments.size =>
                reduceWildcards(apply(pinned)).let: reduced =>
                  aliasScope.lay(reduced): aliasScope => Type.Foreign(aliasScope.path, reduced)

              case _ => Unset

          case _ =>
            universe.resolve(constructor, scope) match
              // An alias whose body applies a `scala.compiletime.ops` type reduces like an
              // eta-expansion does.
              case Resolution.Alias(arity, apply, aliasScope, body, false)
                if arity > 0 && reducible(body, aliasScope.or(scope)) =>
                val folded = foldAndOr(apply(pinned), aliasScope.or(scope))
                aliasScope.lay(folded): aliasScope => Type.Foreign(aliasScope.path, folded)

              case _ => Unset

      case _ => Unset

    // The compiler's `&` and `|` are its own aliases, whose applications a reduction produces as
    // the intersection and union types themselves (`processAppliedType`); written directly in a
    // pickled type, `scala.&[A, B]` stays an application.
    private def foldAndOr(expansion: Type, scope: Scope): Type = expansion match
      case Type.Applied(head, arguments) if arguments.size == 2 =>
        val name = universe.classOf(head, scope).let(_.fullName)

        arguments match
          case List(left, right) =>
            if name == "scala.&" then Type.And(left, right)
            else if name == "scala.|" then Type.Or(left, right)
            else expansion

          case _ => expansion

      case _ => expansion

    // Whether an alias body reduces when applied: an eta-expansion or a `compiletime.ops`
    // application.
    private def reducible(body: Optional[Type], scope: Scope): Boolean =
      etaExpansion(body) || compiletimeApplication(body, scope)

    private def wildcardArgument(tpe: Type): Boolean = tpe match
      case Type.Bounds(_, _, _)   => true
      case Type.Foreign(_, inner) => wildcardArgument(inner)
      case _                      => false

    private def reduceWildcards(expansion: Type): Optional[Type] =
      // A refinement aliasing a wildcard — `type Self = A` with `A := ? >: lo <: hi` — is the
      // bounds themselves.
      def wildcard(tpe: Type): Boolean = tpe match
        case Type.Bounds(_, _, _)   => true
        case Type.Foreign(_, inner) => wildcard(inner)
        case _                      => false

      val normalized = Universe.transform(expansion):
        case Type.Refined(parent, name, Type.Bounds(low, high, _))
          if high == low && wildcard(low) =>
          Type.Refined(parent, name, low)

      var replaced = true

      def check(tpe: Type, argument: Boolean): Unit = tpe match
        case Type.Bounds(_, _, _)     => if !argument then replaced = false
        case Type.Foreign(_, inner)   => check(inner, argument)
        case Type.Applied(head, args) => check(head, false); args.each(check(_, true))

        case Type.Refined(parent, _, info) =>
          check(parent, false)

          def bounds(info: Type): Unit = info match
            case Type.Bounds(low, high, _) => check(low, false); high.let(check(_, false))
            case Type.Foreign(_, inner)    => bounds(inner)
            case other                     => check(other, false)

          bounds(info)

        case other => Universe.mapChildren(other): child =>
          check(child, false)
          child

      check(normalized, false)
      if replaced then normalized else Unset

    private def compiletimeApplication(body: Optional[Type], scope: Scope): Boolean =
      def compiletime(head: Type): Boolean =
        Universe.className(head).lay(false)(Primitive.startsWith(_, "scala.compiletime.ops."))

      body match
        case Type.Lambda(_, _, _, Type.Applied(head, _))      => compiletime(head)
        case Type.Abstraction(_, _, _, Type.Applied(head, _)) => compiletime(head)
        case _                                                => false

    // Whether a parameterized alias's body applies some constructor to exactly its own parameters,
    // in order.
    private def etaExpansion(body: Optional[Type]): Boolean = body match
      case Type.Lambda(address, names, _, Type.Applied(_, arguments)) =>
        // Whether each argument is the lambda's own parameter of its position.
        def aligned(arguments: List[Type], index: Int): Boolean = arguments match
          case Type.Param(binder, number) :: rest =>
            binder == address && number == index && aligned(rest, index + 1)

          case Nil => true
          case _   => false

        arguments.size == names.size && aligned(arguments, 0)

      case Type.Abstraction(params, _, _, Type.Applied(_, arguments)) =>
        arguments.size == params.size &&
          arguments.zip(params).all:
            case (Type.TypeRefDirect(address), param)   => address == param
            case (Type.TypeRefLocal(address, _), param) => address == param
            case _                                      => false

      case _ => false

    // The compiler's `typeSymbol` of a term reference: the symbol its declared type names — an
    // alias as much as a class, undealiased — through applications and wrappers; an application
    // reduces as the compiler reduces it, and a union or intersection names no symbol.
    private def termTypeSymbol(tpe: Type, scope: Scope): Text =
      def symbol(tpe: Type, scope: Scope): Text = tpe match
        case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefPkg(_)
          | Type.TypeRefDirect(_) | Type.TypeRefLocal(_, _) =>
          symbolOfType(tpe, "", scope).fullName

        case Type.Applied(constructor, _) =>
          reduceApplication(tpe, scope) match
            case reduced: Type => symbol(reduced, scope)

            case _ =>
              universe.resolve(constructor, scope) match
                case Resolution.Class(info, _, _) => info.fullName
                case _                            => symbol(constructor, scope)

        case Type.And(_, _) | Type.Or(_, _) => "<none>"
        case Type.Annotated(underlying, _)  => symbol(underlying, scope)
        case Type.Flexible(underlying)      => symbol(underlying, scope)
        case Type.ByName(underlying)        => symbol(underlying, scope)
        case Type.This(cls)                 => symbol(cls, scope)
        case Type.Opaque(_, bounds)         => symbol(bounds, scope)
        case Type.Bounds(_, high, _)        => symbol(high.or(tpe), scope)
        case Type.Refined(parent, _, _)     => symbol(parent, scope)

        case Type.Foreign(path, inner) =>
          universe.scope(path).lay(symbol(inner, scope))(symbol(inner, _))

        case other =>
          universe.resolve(other, scope) match
            case Resolution.Term(declared, termScope) =>
              symbol(declared, termScope.or(scope))

            case Resolution.Class(info, _, _) => info.fullName

            case _ =>
              throw Unencodable(t"type symbol of ${runtimeClass(other).getSimpleName.nn}")

      symbol(tpe, scope)

    // --- constants ----------------------------------------------------------------------------

    // The compiler's own rendering, class name and all, of a constant: what the compiler-driven
    // atomizer wrote, kept so that the two agree byte for byte.
    private def constantText(constant: Constant, scope: Scope): String =
      "dotty.tools.dotc.core.Constants$Constant:" + constantShow(constant, scope)

    // A class constant is the type it names, encoded as any other type is: how the compiler
    // would print that type is a matter of its printer, and says less.
    private def encodeConstant
      ( out: Scribe[Byte], constant: Constant, binders: List[Binder], scope: Scope )
    :   Unit =

      utf8(out, constantText(constant, scope))

      constant match
        case Constant.ClassValue(tpe) => encodeType(out, tpe, binders, scope)
        case _                        => ()

    private def constantShow(constant: Constant, scope: Scope): String = constant match
      case Constant.UnitValue          => "()"
      case Constant.NullValue          => "null"
      case Constant.TrueValue          => "true"
      case Constant.FalseValue         => "false"
      case Constant.ByteValue(value)   => value.tt
      case Constant.ShortValue(value)  => value.tt
      case Constant.IntValue(value)    => value.tt
      case Constant.LongValue(value)   => value.tt + "L"
      case Constant.FloatValue(value)  => Text(value) + "f"
      case Constant.DoubleValue(value) => Text(value) + "d"
      case Constant.CharValue(value)   => escapedChar(value)
      case Constant.StringValue(value) => escapedString(value)
      case Constant.ClassValue(_)      => "classOf"

    private def requiresFormat(char: Char): Boolean = char match
      case '\b' | '\t' | '\n' | '\f' | '\r' | '"' | '\'' | '\\' => true

      case _ =>
        char < ' ' || char == '\u007f' || char.control

    private def escaped(builder: TextBuilder, char: Char): Unit =
      val replacement = char match
        case '\b'                      => "\\b"
        case '\t'                      => "\\t"
        case '\n'                      => "\\n"
        case '\f'                      => "\\f"
        case '\r'                      => "\\r"
        case '"'                       => "\\\""
        case '\''                      => "\\'"
        case '\\'                      => "\\\\"
        case _ if requiresFormat(char) => "\\u%04x".stdlib.format(char.toInt)
        case _                         => char.tt

      builder.append(replacement)

    private def escapedChar(char: Char): String =
      val builder = TextBuilder()
      builder.append('\'')
      escaped(builder, char)
      builder.append('\'')
      builder()

    private def escapedString(text: String): String =
      val builder = TextBuilder()
      builder.append('"')
      text.foreach(escaped(builder, _))
      builder.append('"')
      builder()

    // --- flags and keys -----------------------------------------------------------------------

    // The subset of modifier flags that consumers can depend on, in a fixed bit order. The
    // `exported` flag is deliberately absent (`tasty.md` §9): an `export` forwarder atomizes
    // identically to the equivalent hand-written forwarder, so converting between them is a
    // non-event.
    // `abstract override` is a flag of its own to the compiler, and no `abstract`.
    private def flagBits
      ( modifiers:   Modifiers,
        deferred:    Boolean,
        module:      Boolean = false,
        moduleValue: Boolean = false )
    :   Long =

      val flags = modifiers.flags

      val bits: List[Boolean] = List(
        flags.contains(Flag.Abstract),
        flags.contains(Flag.Case), deferred, flags.contains(Flag.Enum),
        flags.contains(Flag.Erased), flags.contains(Flag.Final) || module || moduleValue,
        flags.contains(Flag.Given), flags.contains(Flag.Implicit), flags.contains(Flag.Infix),
        flags.contains(Flag.Inline), flags.contains(Flag.Lazy) || moduleValue,
        flags.contains(Flag.Macro), flags.contains(Flag.Object),
        flags.contains(Flag.Mutable), flags.contains(Flag.Opaque), flags.contains(Flag.Open),
        flags.contains(Flag.Protected), flags.contains(Flag.Sealed), flags.contains(Flag.Trait),
        flags.contains(Flag.Transparent))

      // Each bit which is set, at the position it has in the list.
      def fold(todo: List[Boolean], index: Int, acc: Long): Long = todo match
        case bit :: rest => fold(rest, index + 1, if bit then acc | (1L << index) else acc)
        case Nil         => acc

      fold(bits, 0, 0L)

    // Whether a definition is deferred: a term with no right-hand side (a parameter is not, nor
    // a constructor), or a type known only by bounds.
    private def deferred(tree: Tree): Boolean = tree match
      // A parameter accessor or setter lacks a body without being deferred (`normalizeFlags`).
      case Tree.ValDef(_, _, _, rhs, modifiers) => rhs.absent && !modifiers.has(Flag.ParamSetter)

      case Tree.DefDef(_, name, _, _, rhs, modifiers) =>
        rhs.absent && name.text != "<init>" && !modifiers.has(Flag.ParamSetter)

      case Tree.TypeDef(_, _, rhs, modifiers) =>
        // An opaque type is abstract to everything outside its scope, the TASTy's readers
        // included; a higher-kinded abstract type is bounds under a lambda.
        def abstractRhs(rhs: Tree): Boolean = rhs match
          case Tree.BoundsTpt(_, _, alias)        => alias.absent
          case Tree.Path(Type.Bounds(_, high, _)) => high.present
          case Tree.LambdaTpt(_, body)            => abstractRhs(body)
          case _                                  => false

        modifiers.has(Flag.Opaque) || abstractRhs(rhs)

      case Tree.TypeParam(_, _, _, _) => true
      case _                          => false

    private def modifiersOf(tree: Tree): Modifiers = Universe.modifiersOf(tree)

    private def nameOf(tree: Tree): Text = tree match
      case Tree.ValDef(_, name, _, _, _)    => name.text
      case Tree.DefDef(_, name, _, _, _, _) => name.text
      case Tree.TypeDef(_, name, _, _)      => name
      case Tree.TypeParam(_, name, _, _)    => name
      case Tree.Param(_, name, _, _)        => name.text
      case _                                => ""

    private def addressOf(tree: Tree): Int = tree match
      case Tree.ValDef(address, _, _, _, _)    => address
      case Tree.DefDef(address, _, _, _, _, _) => address
      case Tree.TypeDef(address, _, _, _)      => address
      case Tree.TypeParam(address, _, _, _)    => address
      case Tree.Param(address, _, _, _)        => address
      case _                                   => -1

    // The erased-signature disambiguator of a term member's key: overloads differ here, and the
    // spelling matches what consumers' TASTy references carry in their SIGNED names.
    // Overloads may erase alike if their `@targetName`s differ, and it is by its target that a
    // consumer's reference then tells one from another (a `TARGETSIGNED` name), so a target
    // which is not the member's own name goes before the signature, in brackets.
    private def signatureText(tree: Tree, scope: Scope, owner: Optional[Universe.ClassInfo]): Text =
      val target = targeted(universe.targetName(tree, scope), nameOf(tree))
      t"$target${erasure.signature(tree, scope, owner)}"

    private def targeted(target: Optional[Text], name: Text): Text =
      target.lay(""): target => if target == name then "" else t"[$target]"

    // The erased signature a method's atom has as a field: a method's alone.
    private def signatureOf(tree: Tree, scope: Scope, owner: Optional[Universe.ClassInfo])
    :   Optional[Text] =

      tree match
        case Tree.DefDef(_, _, _, _, _, _) => signatureText(tree, scope, owner)
        case _                             => Unset

    private def keyOf(ownerKey: Text, tree: Tree, scope: Scope, owner: Optional[Universe.ClassInfo])
    :   String =

      s"${spelled(ownerKey)}.${nameOf(tree)}${signatureText(tree, scope, owner)}"

    private def excluded(tree: Tree): Boolean =
      val modifiers = modifiersOf(tree)
      val flags = modifiers.flags

      // Qualified-private (`private[scope]`) members are included, conservatively (`tasty.md`
      // §5): macros and derivation can reach them from dependency TASTy, so only unqualified
      // `private` and `private[this]` are outside the API.
      val qualified = modifiers.privateWithin.present
      val hidden = (flags.contains(Flag.Private) && !qualified) || flags.contains(Flag.Local)
      hidden || flags.contains(Flag.Artifact)

    private def record
      ( key:         String,
        replaceable: Boolean,
        data:        Data,
        references:  List[String]   = Nil,
        signature:   Optional[Text] = Unset )

    :   Unit =

      if atoms(_.defines(key)) then throw Unencodable(t"duplicate key $key")

      val listed = references.map: reference => ScalaReference.Own(reference)
      val atom = ScalaAtom(key, replaceable, data, listed, signature)
      atoms(_(key) = atom)

    // --- members ------------------------------------------------------------------------------

    // The declared type of a member, as the compiler's `info` presents it: a parameterless
    // method is an expression type, a method with clauses a methodic type, a type member its
    // bounds (an alias being bounds that coincide).
    private def infoOf(tree: Tree): Type = tree match
      case Tree.DefDef(address, _, clauses, returns, _, _) =>
        if clauses.nil then Type.ByName(Universe.typeOf(returns))
        else Universe.methodType(address, clauses, returns)

      case Tree.ValDef(_, _, tpt, _, _)    => Universe.typeOf(tpt)
      case Tree.Param(_, _, tpt, _)        => Universe.typeOf(tpt)
      case Tree.TypeParam(_, _, bounds, _) => Universe.typeOf(bounds)

      // A type alias's info is bounds that coincide; an opaque type's, its declared bounds, or
      // the unbounded ones when it declares none. A higher-kinded abstract or opaque type is
      // bounded below by `Nothing` and above by a lambda to its upper bound.
      case Tree.TypeDef(_, _, rhs, modifiers) => Universe.typeOf(rhs) match
        case Type.Bounds(low, Unset, variances) => Type.Bounds(low, low, variances)
        case bounds: Type.Bounds                => bounds
        case Type.Opaque(_, bounds)             => bounds

        case Type.Abstraction(params, names, bounds, Type.Opaque(_, Type.Bounds(_, high, _))) =>
          val any = Type.TypeRef("Any", Type.TermRefPkg("scala"))

          Type.Bounds(Type.TypeRef("Nothing", Type.TermRefPkg("scala")),
              Type.Abstraction(params, names, bounds, high.or(any)), List())

        case Type.Abstraction(params, names, bounds, _) if modifiers.has(Flag.Opaque) =>
          val any = Type.TypeRef("Any", Type.TermRefPkg("scala"))

          Type.Bounds(Type.TypeRef("Nothing", Type.TermRefPkg("scala")),
              Type.Abstraction(params, names, bounds, any), List())

        case _ if modifiers.has(Flag.Opaque) => unbounded
        case alias                           => Type.Bounds(alias, alias, List())

      case _                              => throw Unencodable("info of a non-member")

    private val unbounded: Type =
      Type.Bounds(Type.TypeRef("Nothing", Type.TermRefPkg("scala")),
          Type.TypeRef("Any", Type.TermRefPkg("scala")), List())

    // A constructor's clauses as the compiler normalizes them: an empty clause is prepended
    // before a leading `implicit` clause, and appended after clauses that are all `using`.
    private def normalizedClauses(tree: Tree): List[List[Tree]] = tree match
      case Tree.DefDef(_, name, clauses, _, _, _) if name.text == "<init>" =>
        def isTypeClause(clause: List[Tree]): Boolean = clause.head match
          case Tree.TypeParam(_, _, _, _) => true
          case _                          => false

        def leads(clause: List[Tree], flag: Flag): Boolean = clause.head match
          case Tree.Param(_, _, _, modifiers) => modifiers.has(flag)
          case _                              => false

        val (typeClauses, termClauses) = clauses.span(isTypeClause)
        val empty: List[Tree] = Nil

        val normalizedTerms: List[List[Tree]] =
          if termClauses.head.lay(false)(leads(_, Flag.Implicit)) then empty :: termClauses
          else if termClauses.all(leads(_, Flag.Given)) then termClauses + List(empty)
          else termClauses

        typeClauses + normalizedTerms

      case Tree.DefDef(_, _, clauses, _, _, _) => clauses
      case _                                   => Nil

    // The binders a definition's own clauses introduce, for the parameter references in its
    // type: each clause of a method is a binder over its parameters' addresses.
    private def clauseBinders(tree: Tree): List[Binder] = tree match
      case Tree.DefDef(address, _, clauses, _, _, _) =>
        clauses.map: clause => Binder(address, clause.map(addressOf))

      case _ => Nil

    private def termAtom
      ( ownerKey: Text, tree: Tree, scope: Scope, owner: Optional[Universe.ClassInfo] )
    :   Unit =

      val modifiers = modifiersOf(tree)

      // The value of an object is final and lazy to the compiler, whatever its definition says.
      val moduleValue = tree.isInstanceOf[Tree.ValDef] && modifiers.has(Flag.Object)

      val encoded = Array.collect[Byte](): out =>
        tag(out, if tree.isInstanceOf[Tree.DefDef] then 'd' else 'v')
        uvarint(out, flagBits(modifiers, deferred(tree), moduleValue = moduleValue))

        // Parameter names are not part of the key, but they are named-argument surface, so they
        // fold into the value; `HASDEFAULT` existence travels through the flag bits of the
        // default getters, which are ordinary (synthetic) members.
        normalizedClauses(tree).each: clause =>
          uvarint(out, clause.size.toLong)
          clause.each: param => utf8(out, nameOf(param))

        encodeInfo(out, tree, scope)
        annotations(out, modifiers, scope)

      record
        ( keyOf(ownerKey, tree, scope, owner), replaceable = false, encoded,
          signature = signatureOf(tree, scope, owner) )

      if modifiers.has(Flag.Inline) || modifiers.has(Flag.Macro) then
        inlineAtom(ownerKey, tree, scope, owner)

    // Encodes a member's declared type. A method's clauses bind its parameters, so references to
    // them inside the type encode as parameter references, as the compiler's method types have
    // them; the clauses themselves are encoded as nested methodic types, innermost last.
    private def encodeInfo(out: Scribe[Byte], tree: Tree, scope: Scope): Unit = tree match
      case Tree.DefDef(address, name, clauses, returns, _, modifiers) if !clauses.nil =>
        def encodeClauses
          ( remaining: List[List[Tree]], infos: List[List[Type]], result: Type,
            binders: List[Binder] )
        :   Unit =

          remaining match
            case trees :: rest =>
              val binder = Binder(address, trees.map(addressOf))
              val inner = binder :: binders

              val types: List[Type] = infos match
                case first :: _ => first
                case Nil        => Nil

              val after: List[List[Type]] = infos match
                case _ :: more => more
                case Nil       => Nil

              trees match
                case Tree.TypeParam(_, _, _, _) :: _ =>
                  tag(out, 'P')
                  uvarint(out, trees.size.toLong)
                  types.each(encodeType(out, _, inner, scope))
                  encodeClauses(rest, after, result, inner)

                case _ =>
                  tag(out, 'M')

                  val implicitClause = trees.exists:
                    case Tree.Param(_, _, _, modifiers) =>
                      modifiers.has(Flag.Implicit) || modifiers.has(Flag.Given)

                    case _ => false

                  if implicitClause then tag(out, 'i')
                  uvarint(out, trees.size.toLong)

                  types.each: info =>
                    val synthetic = modifiers.has(Flag.Synthetic)
                    val leaked = if synthetic then info else privateLeaks(info, scope)
                    encodeType(out, leaked, inner, scope)

                  encodeClauses(rest, after, result, inner)

            case Nil =>
              val mapped =
                if modifiers.has(Flag.Synthetic) then result else privateLeaks(result, scope)

              encodeType(out, mapped, binders, scope)

        // The type of each parameter of each clause (the bounds, of a type parameter), and the
        // result. `MethodType.resultType` dealiases a method type's false dependencies: types
        // such as `calendar.Annual` which depend on a parameter only as the prefix of an alias,
        // when nothing after the clause truly depends on it. A type map reads `resultType`, so
        // the aliases are gone from any method type which has been mapped: one nested in another
        // clause, whose integration maps it, or any at all in a member `avoidPrivateLeaks` is
        // run over.
        def settle(remaining: List[List[Tree]], enclosed: Boolean): (List[List[Type]], Type) =
          remaining match
            case Nil => (Nil, selections(resultType))

            case trees :: rest =>
              val own: List[Type] = trees.sweep:
                case Tree.TypeParam(_, _, bounds, _) => Universe.typeOf(bounds)
                case param: Tree.Param               => selections(parameterInfo(param, scope))

              val (later, result) = settle(rest, enclosed || !trees.nil)
              val params: List[Int] = trees.sweep { case Tree.Param(address, _, _, _) => address }

              val found = (result :: later.bind(identity(_))).map(dependency(_, params))
              val falsely = enclosed && found.has(1) && !found.has(2)

              if !falsely then (own :: later, result)
              else (own :: later.map(_.map(independent(_, params))), independent(result, params))

        def leakChecked: Boolean =
          val member = scope.owners.at(address).lay(false):
            case owner: Int =>
              scope.definition(owner) match
                case Tree.TypeDef(_, _, _: Tree.Template, _) => true
                case _                                       => false

            case _ => true

          member && !modifiers.has(Flag.Synthetic) && !modifiers.has(Flag.Private)

        // How `tpe` depends on the parameters at `params`: not at all (0), only through
        // prefixes of aliases whose expansions do not (1), or truly (2). An address is a
        // parameter's only in this file, which `home` is until a type pinned to another is entered.
        def dependency(tpe: Type, params: List[Int], home: Scope = scope): Int = tpe match
          case Type.TermRefDirect(address) if params.has(address) && home.path == scope.path   => 2
          case Type.TermRefLocal(address, _) if params.has(address) && home.path == scope.path => 2

          case Type.TypeRef(_, prefix) =>
            val direct = dependency(prefix, params, home)

            if direct < 2 then direct
            else memberAlias(tpe, home).lay(2): alias => dependency(alias, params, home).max(1)

          case Type.Annotated(underlying, annotation) =>
            if mentioned(annotation, params, home) then 2 else dependency(underlying, params, home)

          case Type.Foreign(path, inner) =>
            universe.scope(path).lay(0)(dependency(inner, params, _))

          case other =>
            var worst = 0

            Universe.mapChildren(other): child =>
              worst = worst.max(dependency(child, params, home))
              child

            worst

        def mentioned(tree: Tree, params: List[Int], home: Scope): Boolean =
          var found = tree match
            case Tree.Ident(_, tpe)    => dependency(tpe, params, home) > 0
            case Tree.IdentTpt(_, tpe) => dependency(tpe, params, home) > 0
            case Tree.Path(tpe)        => dependency(tpe, params, home) > 0
            case Tree.Elided(tpe)      => dependency(tpe, params, home) > 0
            case _                     => false

          Universe.children(tree): child =>
            if !found then found = mentioned(child, params, home)

          found

        // What a type member selected on a parameter is an alias of, if it is one, as seen from
        // the parameter: the `this` of the class which declares the alias is the parameter.
        def memberAlias(tpe: Type, home: Scope): Optional[Type] = tpe match
          case Type.TypeRef(_, prefix) =>
            universe.resolve(tpe, home) match
              case Resolution.Alias(0, apply, aliasScope, _, false) =>
                val declared = aliasScope.or(home)

                def module(cls: Type): Boolean = cls match
                  case Type.TypeRefDirect(address)   => moduleAt(address, declared)
                  case Type.TypeRefLocal(address, _) => moduleAt(address, declared)
                  case other =>
                    Universe.className(other).lay(false)(Primitive.endsWith(_, "$"))

                def seen(tpe: Type): Type = tpe match
                  case Type.This(cls) if !module(cls) => Type.Foreign(home.path, prefix)
                  case Type.Foreign(_, _)             => tpe
                  case other                          => Universe.mapChildren(other)(seen)

                // Seen from a class applied to a wildcard, the member is no longer an alias.
                def bounded(tpe: Type): Boolean = tpe match
                  case Type.Bounds(_, _, _)  => true
                  case Type.Foreign(_, tpe)  => bounded(tpe)
                  case _                     => false

                val alias = seen(apply(List()))
                if bounded(alias) then Unset else Type.Foreign(declared.path, alias)

              case _ =>
                Unset

          case _ =>
            Unset

        def moduleAt(address: Int, declared: Scope): Boolean = declared.definition(address) match
          case Tree.TypeDef(_, _, _, modifiers) => modifiers.has(Flag.Object)
          case _                                => false

        def independent(tpe: Type, params: List[Int], home: Scope = scope): Type = tpe match
          case Type.TypeRef(_, prefix) if dependency(prefix, params, home) == 2 =>
            memberAlias(tpe, home).lay(tpe)(independent(_, params, home))

          case Type.Foreign(path, inner) =>
            universe.scope(path).lay(tpe): foreign =>
              Type.Foreign(path, independent(inner, params, foreign))

          case other =>
            Universe.mapChildren(other)(independent(_, params, home))

        // Integrating the parameters into the method type maps every reference to them, and a
        // type selected on a parameter — `instantiable.Self` — then reduces (`derivedSelect`,
        // `lookupRefined`) to the alias the parameter's type refines it with, if any.
        def paramAddresses: List[Int] = clauses.bind(identity(_)).sweep:
          case Tree.Param(address, _, _, _) => address

        def selections(tpe: Type): Type = Universe.transform(tpe):
          case selected @ Type.TypeRef(member, Type.TermRefDirect(address))
            if paramAddresses.has(address) =>
            refinedAlias(address, member).or(selected)

          case selected @ Type.TypeRef(member, Type.TermRefLocal(address, _))
            if paramAddresses.has(address) =>
            refinedAlias(address, member).or(selected)

        def refinedAlias(address: Int, member: Text): Optional[Type] =
          def loop(tpe: Type, depth: Int): Optional[Type] =
            if depth > 8 then Unset else tpe match
              case Type.Refined(parent, refined, info) =>
                if refined == member then info match
                  case Type.Bounds(low, high, _) if high == low => low
                  case Type.Bounds(_, _, _)                     => loop(parent, depth + 1)
                  case alias                                    => alias

                else loop(parent, depth + 1)

              case Type.Annotated(underlying, _) => loop(underlying, depth)
              case Type.Foreign(_, inner)        => loop(inner, depth)
              case other                         => dealias(other, scope).let(loop(_, depth + 1))

          scope.definition(address).let:
            case Tree.Param(_, _, tpt, _) => loop(Universe.typeOf(tpt), 0)
            case _                        => Unset

        // A constructor's result is its class, applied to the constructor's own type parameters;
        // every tracked parameter (of a constructor, or of a given method) refines the result with
        // its singleton type.
        def resultType: Type =
          val plain =
            if name.text == "<init>" then
              val cls = scope.enclosingClass(address).or(throw Unencodable("constructor's class"))

              val typeParams: List[Type] = clauses.head.lay(Nil): clause =>
                clause.sweep:
                  case Tree.TypeParam(address, _, _, _) => Type.TypeRefDirect(address)

              if typeParams.nil then Type.TypeRefDirect(cls)
              else Type.Applied(Type.TypeRefDirect(cls), typeParams)

            else
              Universe.typeOf(returns)

          // A given method's tracked parameters would refine its result too, but only when the
          // reader has the modularity feature enabled, which the atomizer's compiler never did.
          val tracked: List[(Text, Int)] =
            if name.text != "<init>" then Nil
            else clauses.bind(identity(_)).sweep:
              case Tree.Param(address, paramName, _, modifiers) if modifiers.has(Flag.Tracked) =>
                (paramName.text, address)

          tracked.fold(plain): (result, param) =>
            Type.Refined(result, param(0), Type.TermRefDirect(param(1)))

        val (infos, result) = settle(normalizedClauses(tree), leakChecked)
        encodeClauses(normalizedClauses(tree), infos, result, Nil)

      case Tree.Param(_, _, tpt, _) => encodeType(out, Universe.typeOf(tpt), Nil, scope)

      // A synthetic value's declared type reaches its symbol as it stands.
      case other =>
        val checked = isTerm(other) && !modifiersOf(other).has(Flag.Synthetic)
        val info = infoOf(other)
        encodeType(out, if checked then privateLeaks(info, scope) else info, Nil, scope)

    private def inlineAtom
      ( ownerKey: Text, tree: Tree, scope: Scope, owner: Optional[Universe.ClassInfo] )
    :   Unit =

      // The body of an inline or macro definition is copied into consumers at their compile
      // time: a replaceable atom (LIRA §10.2), keyed by the declaration, whose value is the
      // canonical encoding of the body tree — local names alpha-normalized, every outward
      // reference fully qualified — and whose reference list names everything the body splices
      // into consumers, for used-set closure (LIRA §13.4).
      val references = mutable.TreeSet[String]()
      val definitionAddress = addressOf(tree)

      val encoded = Array.collect[Byte](): out =>
        tag(out, 'i')

        val locals = Registry[Int, Int]()

        def localIndex(address: Int): Int = locals.establish(address)(locals.size)

        def reference(symbol: Symbol): Unit =
          if symbol.isPackage || symbol.fullName == "<none>" then ()
          else if symbol.isType then references += spelled(symbol.fullName)
          else
            // The symbol's own name is what follows its owner's key, which is not the last dotted
            // segment when the symbol is a carrier of a dotted file name.
            val full = symbol.fullName
            val prefix = symbol.ownerKey + "."

            val simple =
              if isCarrier(symbol.fullName) && !Primitive.isEmpty(symbol.ownerKey) &&
                Primitive.startsWith(full, prefix)
              then Primitive.substring(full, prefix.length)
              else Primitive.substring(full, Primitive.lastIndexOf(full, '.') + 1)

            // A reference is keyed as the atom it refers to is: a constructor's default getter by
            // its member name, not by its `fullName` spelling.
            val keyed = Primitive.replace(simple, "<init>$default$", "$lessinit$greater$default$")
            val key = s"${spelled(symbol.ownerKey)}.$keyed${symbol.signature}"
            references += key

            // Closure through nested inlining: using an inline member copies its body too.
            if symbol.inline then references += key + "[inline]"

        def name(symbol: Symbol): Unit =
          symbol.address match
            case address: Int if isWithin(symbol, definitionAddress, scope) =>
              tag(out, 'l')
              uvarint(out, localIndex(address).toLong)

            case _ =>
              tag(out, 'g')
              utf8(out, spelled(symbol.fullName) + symbol.signature)
              reference(symbol)

        def encodeTypeHere(tpe: Type): Unit = encodeType(out, tpe, Nil, scope)

        def isTermPattern(tree: Tree): Boolean = tree match
          case Tree.Bind(_, _, _, _, _) | Tree.Unapply(_, _, _, _) | Tree.Alternative(_) => false
          case _                                                                         => true

        def term(tree: Tree): Unit = tree match
          case Tree.Inlined(body, _, bindings) =>
            tag(out, 'I')
            uvarint(out, bindings.size.toLong)
            bindings.each(term)
            term(body)

          // A wildcard pattern is an identifier to the compiler's reflection, whose symbol is
          // whatever its type names — a term, or the type it is ascribed — or none at all.
          case Tree.Ident(wildcard, tpe) if wildcard.unsigned.text == "_" =>
            tag(out, 'x')

            // Only a named type (or a `this`) has a denotation to take a symbol from; the
            // compiler reads the symbol off the type with its annotations stripped.
            def stripAnnotations(tpe: Type): Type = tpe match
              case Type.Annotated(underlying, _) => stripAnnotations(underlying)
              case other                         => other

            val stripped = stripAnnotations(tpe)

            val named = stripped match
              case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefPkg(_)
                | Type.TypeRefDirect(_) | Type.TypeRefLocal(_, _) | Type.TermRef(_, _)
                  | Type.TermRefIn(_, _, _) | Type.TermRefPkg(_) | Type.TermRefDirect(_)
                  | Type.TermRefLocal(_, _) | Type.This(_) =>
                true

              case _ => false

            val symbol =
              if !named then Unset
              else
                try symbolOfType(stripped, "_", scope)
                catch case _: Unencodable => Unset

            symbol.lay({ tag(out, 'g'); utf8(out, "<none>()") })(name(_))

          case Tree.Ident(_, _) =>
            tag(out, 'x')
            name(symbolOf(tree, scope))

          case Tree.Path(tpe) => path(tpe)

          case Tree.Select(_, qualifier) =>
            tag(out, '.')
            term(qualifier)
            name(symbolOf(tree, scope))

          case Tree.SelectIn(_, qualifier, _) =>
            tag(out, '.')
            term(qualifier)
            name(symbolOf(tree, scope))

          case Tree.New(tpt) =>
            tag(out, 'n')
            encodeTypeHere(Universe.typeOf(tpt))

          case Tree.Apply(function, arguments) =>
            if arguments.nil && spurious(function) then term(function)
            else
              tag(out, 'a')
              term(function)
              uvarint(out, arguments.size.toLong)
              arguments.each(term)

          case Tree.TypeApply(function, arguments) =>
            tag(out, 'y')
            term(function)
            uvarint(out, arguments.size.toLong)
            arguments.each: argument => encodeTypeHere(Universe.typeOf(argument))

          case Tree.Typed(expression, tpt) =>
            tag(out, if isTermPattern(expression) then ':' else 'o')
            term(expression)
            encodeTypeHere(Universe.typeOf(tpt))

          case Tree.Block(statements, expression) =>
            tag(out, '{')

            // Imports and exports among a body's statements are purely lexical: every
            // reference this encoding emits is already fully-qualified, so they carry no
            // semantic content and fold into nothing, like positions.
            val retained = statements.filter:
              case Tree.Import(_, _) => false
              case Tree.Export(_, _) => false
              case _                 => true

            uvarint(out, retained.size.toLong)
            retained.each(term)
            term(expression)

          case Tree.If(_, condition, positive, negative) =>
            tag(out, '?')
            term(condition)
            term(positive)
            term(negative)

          case Tree.Match(Tree.MatchKind.Implicit, _, cases) =>
            tag(out, 'f')
            uvarint(out, cases.size.toLong)
            cases.each(term)

          case Tree.Match(kind, scrutinee, cases) =>
            tag(out, if kind == Tree.MatchKind.Inline then 'M' else 'm')
            scrutinee.let(term(_))
            uvarint(out, cases.size.toLong)
            cases.each(term)

          case Tree.CaseDef(pattern, guard, rhs) =>
            tag(out, 'e')
            term(pattern)
            guard.lay(tag(out, '0'))(term(_))
            term(rhs)

          case Tree.Bind(address, _, _, pattern, _) =>
            tag(out, 'b')
            uvarint(out, localIndex(address).toLong)
            term(pattern)

          case Tree.Unapply(function, implicits, _, patterns) =>
            tag(out, 'u')
            term(function)
            uvarint(out, implicits.size.toLong)
            implicits.each(term)
            uvarint(out, patterns.size.toLong)
            patterns.each(term)

          case Tree.Alternative(patterns) =>
            tag(out, '/')
            uvarint(out, patterns.size.toLong)
            patterns.each(term)

          case Tree.While(condition, body) =>
            tag(out, 'w')
            term(condition)
            term(body)

          case Tree.Assign(lhs, rhs) =>
            tag(out, '=')
            term(lhs)
            term(rhs)

          case Tree.Return(_, expression) =>
            tag(out, 'j')
            expression.lay(tag(out, '0'))(term(_))

          case Tree.Try(expression, cases, finalizer) =>
            tag(out, 'q')
            term(expression)
            uvarint(out, cases.size.toLong)
            cases.each(term)
            finalizer.lay(tag(out, '0'))(term(_))

          case Tree.Repeated(elements, tpt) =>
            tag(out, '*')
            uvarint(out, elements.size.toLong)
            elements.each(term)
            encodeTypeHere(Universe.typeOf(tpt))

          case Tree.Lambda(method, _) =>
            tag(out, '\\')
            term(method)

          case Tree.NamedArg(argName, argument) =>
            tag(out, '$')
            utf8(out, argName)
            term(argument)

          case Tree.ValDef(address, _, tpt, rhs, _) =>
            tag(out, 'V')
            uvarint(out, localIndex(address).toLong)
            encodeTypeHere(Universe.typeOf(tpt))
            rhs.lay(tag(out, '0'))(term(_))

          case Tree.DefDef(address, _, clauses, returns, rhs, _) =>
            tag(out, 'D')
            uvarint(out, localIndex(address).toLong)

            clauses.each: clause =>
              clause.each:
                case Tree.Param(address, _, _, _) => uvarint(out, localIndex(address).toLong)
                case _                            => ()

            encodeTypeHere(Universe.typeOf(returns))
            rhs.lay(tag(out, '0'))(term(_))

          // A class local to the body — an anonymous class, most often — is copied with it: its
          // constructor, its parents, its self type and its members, in declaration order. A
          // local type is not alpha-normalized (types refer to it by its full name, as they do
          // to any other), so the definition says which type it defines. The compiler keeps the
          // primary constructor apart from the body, and counts the class's parameters in it.
          case Tree.TypeDef(address, _, template: Tree.Template, _) =>
            tag(out, 'c')
            utf8(out, spelled(local(address, scope).fullName))

            def primary(tree: Tree): Boolean = tree match
              case Tree.DefDef(_, name, _, _, _, _) => name.text == "<init>"
              case _                                => false

            val constructor = template.body.seek(primary).or:
              throw Unencodable("a local class without a constructor")

            term(constructor)
            uvarint(out, template.parents.size.toLong)
            template.parents.each(term)

            template.self.lay(tag(out, '-')): (_, tpt) =>
              tag(out, 's')
              encodeTypeHere(Universe.typeOf(tpt))

            val members: List[Tree] = template.typeParams + template.params + template.body

            val retained = members.filter:
              case Tree.Import(_, _) => false
              case Tree.Export(_, _) => false
              case member            => addressOf(member) != addressOf(constructor)

            uvarint(out, retained.size.toLong)
            retained.each(term)

          case Tree.TypeDef(address, _, _, _) =>
            tag(out, 't')
            utf8(out, spelled(local(address, scope).fullName))
            encodeTypeHere(infoOf(tree))

          case Tree.TypeParam(address, _, _, _) =>
            tag(out, 't')
            utf8(out, spelled(local(address, scope).fullName))
            encodeTypeHere(infoOf(tree))

          // A class parameter is a value of the class's body to the compiler.
          case Tree.Param(address, _, tpt, _) =>
            tag(out, 'V')
            uvarint(out, localIndex(address).toLong)
            encodeTypeHere(Universe.typeOf(tpt))
            tag(out, '0')

          case Tree.QualifiedThis(qualifier) =>
            tag(out, 'z')
            utf8(out, spelled(symbolOf(qualifier, scope).fullName))

          case Tree.Elided(tpe) =>
            tag(out, 'T')
            encodeTypeHere(tpe)

          // The compiler's reflection presents a quote or a splice as the application of the
          // quotation runtime's `quote`/`splice` to its body, with the quoted type as type
          // argument; this encoding keeps that shape.
          case Tree.Quote(body, tpe) =>
            quotation("quote", tpe, body)

          case Tree.Splice(expression, tpe) =>
            quotation("splice", tpe, expression)

          case Tree.SplicePattern(pattern, tpe, typeArguments, arguments) =>
            tag(out, 'Y')
            term(pattern)
            encodeTypeHere(tpe)
            uvarint(out, typeArguments.size.toLong)
            typeArguments.each: argument => encodeTypeHere(Universe.typeOf(argument))
            uvarint(out, arguments.size.toLong)
            arguments.each(term)

          case Tree.QuotePattern(bindings, body, quotes, tpe) =>
            tag(out, 'W')
            uvarint(out, bindings.size.toLong)
            bindings.each(term)
            term(body)
            term(quotes)
            encodeTypeHere(tpe)

          case Tree.Hole(_, index, tpe, arguments) =>
            tag(out, 'H')
            uvarint(out, index.toLong)
            encodeTypeHere(tpe)
            uvarint(out, arguments.size.toLong)
            arguments.each(term)

          // The compiler reads a `throw` as the application of its own `<special-ops>.throw`,
          // which a static owner's member is referred to by a bare identifier.
          case Tree.Throw(expression) =>
            tag(out, 'a')
            tag(out, 'x')
            name(throwSymbol)
            uvarint(out, 1L)
            term(expression)

          case other if other.isTypeTree =>
            tag(out, 'T')
            encodeTypeHere(Universe.typeOf(other))

          case other => throw Unencodable(t"term ${runtimeClass(other).getSimpleName.nn}")

        def quotation(method: Text, tpe: Type, argument: Tree): Unit =
          tag(out, 'a')
          tag(out, 'y')
          tag(out, 'x')
          val runtime = Type.TermRef(Name.Simple("Expr"), Type.TermRefPkg("scala.quoted.runtime"))
          name(select(Name.Simple(method), runtime, scope))
          uvarint(out, 1L)
          encodeTypeHere(tpe)
          uvarint(out, 1L)
          term(argument)

        // A path or constant in term position is a reference tree or a literal to the compiler.
        def path(tpe: Type): Unit = tpe match
          case Type.Literal(constant) =>
            tag(out, 'k')
            encodeConstant(out, constant, Nil, scope)

          case Type.This(cls) =>
            tag(out, 'z')
            utf8(out, spelled(symbolOfType(cls, "", scope).fullName))

          case Type.TermRef(_, prefix) =>
            val symbol = symbolOfType(tpe, "", scope)

            if isStatic(symbol) || elidable(prefix, symbol) then
              tag(out, 'x')
              name(symbol)

            else
              tag(out, '.')
              path(prefix)
              name(symbol)

          case Type.TermRefIn(_, prefix, _) =>
            val symbol = symbolOfType(tpe, "", scope)

            if isStatic(symbol) || elidable(prefix, symbol) then
              tag(out, 'x')
              name(symbol)

            else
              tag(out, '.')
              path(prefix)
              name(symbol)

          case Type.TermRefDirect(_) | Type.TermRefPkg(_) =>
            tag(out, 'x')
            name(symbolOfType(tpe, "", scope))

          case Type.TermRefLocal(_, prefix) =>
            val symbol = symbolOfType(tpe, "", scope)

            val local = isWithin(symbol, definitionAddress, scope)

            if isStatic(symbol) || local || elidable(prefix, symbol) then
              tag(out, 'x')
              name(symbol)

            else
              tag(out, '.')
              path(prefix)
              name(symbol)

          case Type.Annotated(underlying, _) => path(underlying)

          case other =>
            tag(out, 'T')
            encodeTypeHere(other)

        // Whether a term's owner chain is all packages and objects, which is when the compiler
        // refers to it by a bare identifier rather than a selection.
        // The compiler reads a `C.this.x` reference as a bare identifier (`prefixIsElidable`)
        // when `C` is a static owner — an object nested only in objects and packages — or when
        // `x` is a parameter accessor of `C` itself and `C` is not a trait.
        def elidable(prefix: Type, symbol: Symbol): Boolean = prefix match
          case Type.This(cls) =>
            universe.classOf(cls, scope).lay(false): info =>
              val dot = Primitive.lastIndexOf(symbol.fullName, '.')
              val member = Primitive.substring(symbol.fullName, dot + 1)

              val accessor = info.members.exists: m =>
                m.name == member && m.flags.contains(Flag.ParamAccessor)

              isStaticOwner(info) || (!info.isTrait && accessor && symbol.ownerKey == info.fullName)

          // A prefix that is a static object: `Variable.generic`, whichever class declares
          // `generic`.
          case Type.TermRef(_, _) | Type.TermRefIn(_, _, _) | Type.TermRefLocal(_, _)
            | Type.TermRefDirect(_) =>
            val module =
              try symbolOfType(prefix, "", scope).fullName catch case _: Unencodable => ""

            universe.classOf(t"$module$$").lay(false)(isStaticOwner)

          case _ => false

        def isStaticOwner(info: Universe.ClassInfo): Boolean =
          info.isObject && {
            val full = info.fullName
            val index = Primitive.lastIndexOf(full, '.')

            index < 0 ||
              universe.classOf(Primitive.substring(full, 0, index)).lay(true)(isStaticOwner)

          }

        def isStatic(symbol: Symbol): Boolean =
          symbol.ownerKey == "" || Primitive.indexOf(symbol.ownerKey, '.') < 0 ||
            universe.classOf(symbol.ownerKey).lay(true)(_.isObject) ||
            universe.classOf(t"${symbol.ownerKey}$$").present &&
            universe.classOf(symbol.ownerKey).absent

        // The compiler drops an empty argument list applied to a parameterless method that
        // overrides a Java or `Any` member (`x.toString()`).
        def spurious(function: Tree): Boolean =
          def parameterless: Boolean =
            try
              val symbol = symbolOf(function, scope)

              symbol.address.lay(false): address =>
                symbol.scope.let(_.definition(address)).lay(false):
                  case Tree.DefDef(_, _, clauses, _, _, _) => clauses.nil
                  case _                                   => false

            catch case _: Unencodable => false

          function match
            case Tree.Select(name, _)      => spuriousName(name.unsigned.text) && parameterless
            case Tree.SelectIn(name, _, _) => spuriousName(name.unsigned.text) && parameterless
            case Tree.Ident(name, _)       => spuriousName(name.unsigned.text) && parameterless
            case _                         => false

        def spuriousName(name: Text): Boolean = name == "toString" || name == "hashCode"

        tree match
          case Tree.DefDef(_, _, clauses, _, rhs, _) =>
            clauses.each: clause =>
              clause.each:
                case Tree.Param(address, _, _, _) => uvarint(out, localIndex(address).toLong)
                case _                            => ()

            rhs.lay(tag(out, '0'))(term(_))

          case Tree.ValDef(_, _, _, rhs, _) => rhs.lay(tag(out, '0'))(term(_))
          case _                            => tag(out, '0')

      record(keyOf(ownerKey, tree, scope, owner) + "[inline]", replaceable = true, encoded,
          references.to(List), signatureOf(tree, scope, owner))

    private def typeMemberAtom(ownerKey: Text, tree: Tree, scope: Scope): Unit =
      val modifiers = modifiersOf(tree)

      val encoded = Array.collect[Byte](): out =>
        tag(out, 't')
        uvarint(out, flagBits(modifiers, deferred(tree)))
        encodeType(out, infoOf(tree), Nil, scope)
        annotations(out, modifiers, scope)

      record(s"${spelled(ownerKey)}.${nameOf(tree)}", replaceable = false, encoded)

    private def annotations(out: Scribe[Byte], modifiers: Modifiers, scope: Scope): Unit =
      val listed: List[Text] = modifiers.annotations.map: annotation =>
        annotationName(annotation.tree, scope)

      val names: List[String] = listed.filter(!denylisted(_)).sort

      uvarint(out, names.size.toLong)
      names.each: name => utf8(out, name)

    // --- templates ----------------------------------------------------------------------------
    private def classAtoms(tree: Tree.TypeDef, template: Tree.Template, scope: Scope): Unit =
      if !excluded(tree) then
        val fullName = scope.names.at(tree.address).or(throw Unencodable("unnamed class"))
        val isCarrier = this.isCarrier(tree.name)
        val ownerKey = ownerKeyOf(tree.address, scope)
        val info = universe.classOf(fullName)

        if !isCarrier then templateAtom(tree, template, fullName, scope)

        val declarations: List[Tree] = template.typeParams + template.params + template.body

        // The compiler's reflection counts neither a `case` value — an enum case, a case object's
        // value — as a value definition nor a `case` type as a type definition, so neither is
        // atomized.
        //
        // Nor is anything the compiler adds to a class as it reads it and no TASTy holds: the
        // constructor proxies (an `apply` in a companion, a companion for a class which has none,
        // a forwarder beside an exported alias of one) and the companion of a type with a context
        // bound. Once typed, a use of any of them is the constructor call or the witness it stood
        // for, so nothing can refer to one; and which of them a compiler has made depends on the
        // order it completed the classes in.
        declarations.each: member =>
          if !excluded(member) && !modifiersOf(member).has(Flag.Case) then member match
            case nested @ Tree.TypeDef(_, _, inner: Tree.Template, _) =>
              classAtoms(nested, inner, scope)

            case Tree.TypeDef(_, _, _, _) | Tree.TypeParam(_, _, _, _) =>
              typeMemberAtom(ownerKey, member, scope)

            case Tree.DefDef(_, _, _, _, _, _) | Tree.ValDef(_, _, _, _, _)
              | Tree.Param(_, _, _, _) =>
              termAtom(ownerKey, member, scope, info)

            case _ => ()

          else if !excluded(member) then member match
            case nested @ Tree.TypeDef(_, _, inner: Tree.Template, _) =>
              classAtoms(nested, inner, scope)

            case Tree.DefDef(_, _, _, _, _, _) =>
              termAtom(ownerKey, member, scope, info)

            case _                                                    => ()

    private def templateAtom
      ( tree:     Tree.TypeDef,
        template: Tree.Template,
        fullName: Text,
        scope:    Scope )
    :   Unit =

      val modifiers = tree.modifiers
      val info = universe.classOf(fullName)

      val encoded = Array.collect[Byte](): out =>
        tag(out, 'c')
        // A module class is final, whether or not its definition says so.
        uvarint(out, flagBits(modifiers, deferred = false, module = modifiers.has(Flag.Object)))

        // Type parameters: positional, variance and bounds folded; names alpha-normalized away.
        val typeParams = template.typeParams
        uvarint(out, typeParams.size.toLong)

        typeParams.each:
          case Tree.TypeParam(_, _, bounds, paramModifiers) =>
            val variance =
              if paramModifiers.has(Flag.Covariant) then 1L
              else if paramModifiers.has(Flag.Contravariant) then 2L else 0L

            uvarint(out, variance)
            encodeType(out, Universe.typeOf(bounds), Nil, scope)

          case _ => ()

        // Parents, in linearization-relevant declaration order. A parent that is a type tree
        // stands as written, alias and all; a constructor call's type is the constructed class —
        // `new AnyRef()` is a `java.lang.Object` — so an alias it names dealiases.
        val parents = template.parents.map: parent =>
          val tpe = Universe.parentType(parent)

          parent match
            case Tree.Apply(_, _) | Tree.TypeApply(_, _) | Tree.Block(_, _) =>
              val bare = tpe match
                case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefDirect(_)
                  | Type.TypeRefLocal(_, _) =>
                  dealias(tpe, scope).or(tpe)

                case _ => tpe

              trackedRefinements(parent, bare, scope)

            case _ => tpe

        uvarint(out, parents.size.toLong)
        parents.each: parent => encodeType(out, parent, Nil, scope)

        // The self type, when declared.
        template.self.lay(tag(out, '-')): (_, tpt) =>
          tag(out, 's')
          encodeType(out, Universe.typeOf(tpt), Nil, scope)

        // Abstract members fold into an *open* template (adding one breaks external subclasses);
        // on sealed or final templates they are pure additions and do not fold.
        val open =
          !modifiers.has(Flag.Final) && !modifiers.has(Flag.Sealed) && !modifiers.has(Flag.Object)

        if open then
          val members: List[Tree] = template.typeParams + template.params + template.body

          val keys: List[String] = members
            . filter: member => deferred(member) && !excluded(member)
            . map: member => keyOf(fullName, member, scope, info)

          val deferredKeys: List[String] = keys.sort

          uvarint(out, deferredKeys.size.toLong)
          deferredKeys.each: key => utf8(out, key)

        else
          uvarint(out, 0L)

        // The sealed/enum child list folds in declaration order: ordinals are behavior.
        if modifiers.has(Flag.Sealed) || modifiers.has(Flag.Enum) then
          val listed: List[String] = modifiers.annotations.bind: annotation =>
            Universe.annotationType(annotation.tree) match
              case Type.Applied(constructor, child :: Nil)
                if Universe.className(constructor).or("") == "scala.annotation.internal.Child" =>
                List(symbolOfType(child, "", scope).fullName)

              case _ => Nil

          val children: List[String] = listed.reverse

          uvarint(out, children.size.toLong)
          children.each: child => utf8(out, spelled(child))

        else
          uvarint(out, 0L)

        annotations(out, modifiers, scope)

      record(spelled(fullName), replaceable = false, encoded)

    // A constructor call's type carries a refinement for each tracked parameter of the
    // constructor (`effectiveResultType`), binding it to the argument passed.
    private def trackedRefinements(call: Tree, constructed: Type, scope: Scope): Type =
      // The clauses are gathered innermost first, as the call is unwound.
      def unwind(tree: Tree, clauses: List[List[Tree]]): (Tree, List[List[Tree]]) = tree match
        case Tree.Apply(function, arguments) => unwind(function, arguments :: clauses)
        case Tree.TypeApply(function, _)     => unwind(function, clauses)
        case Tree.Block(_, expression)       => unwind(expression, clauses)
        case other                           => (other, clauses)

      val (head, argumentClauses) = unwind(call, Nil)

      val tracked: List[(Text, Type)] = head match
        case Tree.SelectIn(name, Tree.New(_), owner) if name.unsigned.text == "<init>" =>
          universe.classOf(owner, scope).lay(Nil): info =>
            val constructors: List[Tree.DefDef] =
              info.scope.let(_.definition(info.address)).lay(Nil):
                case Tree.TypeDef(_, _, Tree.Template(_, _, _, _, body), _) =>
                  body.sweep:
                    case constructor @ Tree.DefDef(_, name, _, _, _, _)
                      if name.text == "<init>" =>
                      constructor

                case _ => Nil

            def termClauses(constructor: Tree.DefDef): List[List[Tree]] =
              constructor.clauses.filter: clause =>
                clause.head match
                  case Tree.Param(_, _, _, _) => true
                  case _                      => false

            val sizes: List[Int] = argumentClauses.map(_.size)

            constructors.seek { c => termClauses(c).map(_.size) == sizes }.lay(Nil): constructor =>
              termClauses(constructor).zip(argumentClauses).bind: (params, arguments) =>
                params.zip(arguments).sweep:
                  case (Tree.Param(_, paramName, _, modifiers), argument)
                    if modifiers.has(Flag.Tracked) =>
                    (paramName.text, Universe.termType(argument))

        case _ => Nil

      tracked.fold(constructed): (result, refinement) =>
        Type.Refined(result, refinement(0), refinement(1))

    private def isTerm(tree: Tree): Boolean = tree match
      case Tree.DefDef(_, _, _, _, _, _) | Tree.ValDef(_, _, _, _, _) | Tree.Param(_, _, _, _) =>
        true

      case _ => false

    // --- roots --------------------------------------------------------------------------------
    def file(scope: Scope): Unit =
      def walk(tree: Tree): Unit = tree match
        case Tree.Package(_, statements)                              => statements.each(walk)

        case typeDef @ Tree.TypeDef(_, _, template: Tree.Template, _) =>
          classAtoms(typeDef, template, scope)

        case _                                                        => ()

      scope.file.statements.each(walk)

    // The rows of `Degustation.methods` for one file.
    def methods(scope: Scope): List[ScalaMethod] =
      def compiled(modifiers: Modifiers): Boolean =
        !modifiers.has(Flag.Inline) && !modifiers.has(Flag.Macro) && !modifiers.has(Flag.Erased)

      // `outer` is the class an instance of this one is made within, if it is made within
      // one: the class it is nested in, unless that is an object which is itself in nothing
      // but objects. Its constructors take that instance before their own parameters, which
      // only the back end's descriptor shows.
      def inClass(tree: Tree.TypeDef, template: Tree.Template, outer: Optional[Text])
      :   List[ScalaMethod] =

        val fullName = scope.names.at(tree.address).or(throw Unencodable("unnamed class"))
        val ownerKey = ownerKeyOf(tree.address, scope)
        val info = universe.classOf(fullName)
        val binary = info.let(universe.binaryName(_)).or(fullName)

        // An inline method which implements another is compiled after all, from the copy of
        // its body the compiler keeps beside it under this name.
        val retained: List[Text] = template.body.sweep:
          case Tree.DefDef(_, name, _, _, _, _) if Primitive.endsWith(name.text, "$retainedBody") =>
            name.text.stdlib.stripSuffix("$retainedBody")
        val isTrait = tree.modifiers.has(Flag.Trait)
        val static = outer.absent && tree.modifiers.has(Flag.Object)
        val within: Optional[Text] = if static then Unset else binary

        def instantiated(descriptor: Text): Text = outer.lay(descriptor): outer =>
          t"(L${Primitive.replace(outer, '.', '/')};${Primitive.substring(descriptor, 1)}"

        template.body.bind:
          case nested @ Tree.TypeDef(_, _, inner: Tree.Template, _) =>
            inClass(nested, inner, within)

          case method @ Tree.DefDef(_, name, _, _, _, modifiers) =>
            val constructor = name.text == "<init>"

            val kept = modifiers.has(Flag.Inline) && !modifiers.has(Flag.Macro)
              && retained.has(name.text)

            val copy = Primitive.endsWith(name.text, "$retainedBody")

            if copy || !(compiled(modifiers) || kept) || constructor && isTrait then Nil else
              // A method is compiled under its `@targetName`, if it has one.
              val compiledName =
                if constructor then name.text
                else Universe.encode(universe.targetName(method, scope).or(name.text))

              val descriptor = erasure.descriptor(method, scope)

              List:
                ScalaMethod
                  ( binary,
                    compiledName,
                    if constructor then instantiated(descriptor) else descriptor,
                    keyOf(ownerKey, method, scope, info),
                    signatureText(method, scope, info) )

          case _ => Nil

      def walk(tree: Tree): List[ScalaMethod] = tree match
        case Tree.Package(_, statements) => statements.bind(walk)

        case typeDef @ Tree.TypeDef(_, _, template: Tree.Template, _) =>
          inClass(typeDef, template, Unset)

        case _ => Nil

      scope.file.statements.bind(walk)

    // References were collected as bare keys; those matching an atom of this module are `Own`,
    // the rest `Foreign`, resolved against dependencies at assembly time.
    def result: List[ScalaAtom] =
      atoms(_.values).map: atom =>
        val classified = atom.references.map:
          case ScalaReference.Own(key) if !atoms(_.defines(key)) => ScalaReference.Foreign(key)
          case reference                                         => reference

        atom.copy(references = classified)
