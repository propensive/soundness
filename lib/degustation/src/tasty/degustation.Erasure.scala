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

import anticipation.*
import gossamer.*
import murmuration.*
import symbolism.*
import vacuous.*

import Pickled.*
import denominative.{nil, size}
import proscenium.dysasymptotics.linearSize
import rudiments.{all, at, head}

object Erasure:
  enum Erased:
    case Ref(name: Text)
    case Array(element: Erased)

  case class Unresolved(detail: Text) extends RuntimeException(detail.s)

  private val Object: Text = t"java.lang.Object"

  private val universal: Set[Text] =
    Set(t"scala.Any", t"scala.AnyVal", t"scala.Matchable", t"scala.Singleton")

  private val specialErasure: Map[Text, Text] = Map(
    t"scala.Any"            -> Object,
    t"scala.Matchable"      -> Object,
    t"scala.caps.Pure"      -> Object,
    t"scala.AnyVal"         -> Object,
    t"scala.Singleton"      -> Object,
    t"scala.Tuple"          -> t"scala.Product",
    t"scala.NonEmptyTuple"  -> t"scala.Product",
    t"scala.*:"             -> Object,
    t"scala.Unit"           -> t"scala.runtime.BoxedUnit")

  private val boxed: Map[Text, Text] = Map(
    t"scala.Boolean" -> t"java.lang.Boolean",
    t"scala.Byte"    -> t"java.lang.Byte",
    t"scala.Short"   -> t"java.lang.Short",
    t"scala.Char"    -> t"java.lang.Character",
    t"scala.Int"     -> t"java.lang.Integer",
    t"scala.Long"    -> t"java.lang.Long",
    t"scala.Float"   -> t"java.lang.Float",
    t"scala.Double"  -> t"java.lang.Double",
    t"scala.Unit"    -> t"scala.runtime.BoxedUnit")

  private def functionClass(arity: Int): Text =
    if arity > 22 then t"scala.runtime.FunctionXXL" else t"scala.Function$arity"

  // The letters the JVM has for the primitive types.
  private val primitiveCodes: Map[Text, Text] = Map(
    t"scala.Boolean" -> t"Z",
    t"scala.Byte"    -> t"B",
    t"scala.Short"   -> t"S",
    t"scala.Char"    -> t"C",
    t"scala.Int"     -> t"I",
    t"scala.Long"    -> t"J",
    t"scala.Float"   -> t"F",
    t"scala.Double"  -> t"D",
    t"scala.Unit"    -> t"V")

  // The classes which stand at run time for the two types that have no values of their own.
  private val bottoms: Map[Text, Text] = Map(
    t"scala.Nothing" -> t"scala.runtime.Nothing$$",
    t"scala.Null"    -> t"scala.runtime.Null$$")

// Scala 3's type erasure, as far as the spelling of an erased signature needs it: the rules of the
// compiler's `TypeErasure` and `Signature` (for Scala 3 source, value classes semi-erased, in
// signature-name mode) over the `Pickled` model, with the universe answering what every name is.
// A member's key disambiguator is `(paramSigs)resultSig`, each a fully-qualified erased class
// name or a type-parameter count — the spelling a consumer's `SIGNED` reference carries, so that
// the two sides of a reference agree by construction.
class Erasure(universe: Universe):
  import Erasure.*

  // The erased signature of a definition: for a method, its clauses' parameters and its result;
  // for anything else — a value, a parameterless method — the signature the compiler gives a
  // non-method, `()`.
  def signature(tree: Tree, scope: Optional[Scope], owner: Optional[Universe.ClassInfo]): Text =
    tree match
      case Tree.DefDef(_, name, clauses, returns, _, _) =>
        def typeClause(clause: List[Tree]): Boolean = clause.head match
          case Tree.TypeParam(_, _, _, _) => true
          case _                          => false

        // An erased parameter — by modifier, or by having an `erased class` as its type — has no
        // place in the signature.
        val parts: List[Text] = clauses.bind: clause =>
          if typeClause(clause) then List(clause.size.tt)
          else clause.sweep:
            case Tree.Param(_, _, tpt, modifiers)
              if !modifiers.has(Flag.Erased) && !erasedParam(Universe.typeOf(tpt), scope) =>
              sigName(Universe.typeOf(tpt), scope)

        // A method with no clause at all has an expression type, whose signature names no result;
        // one with type parameters only is a polymorphic type over its result, which does.
        val result =
          if clauses.nil then t""
          else if name.text == t"<init>" then
            // A constructor's result is its class applied to its own type parameters, which
            // erases as the class does — to its underlying type for a value class, to `Object` for
            // `Array`.
            owner.lay(t"scala.Unit"): info =>
              // A class read from TASTy is referred to by its address; `classRef` spells a binary
              // name.
              val reference =
                if info.address >= 0 then Type.TypeRefDirect(info.address)
                else Universe.classRef(info.fullName)

              val self =
                if info.typeParamAddresses.nil then reference
                else Type.Applied(reference, info.typeParamAddresses.map(Type.TypeRefDirect(_)))

              render(erase(self, info.scope, vc = true))
          else
            resultSigName(Universe.typeOf(returns), scope)

        t"(${parts.join(t",")})$result"

      case _ => t"()"

  // The form of an erased signature, for whoever must write the same text from another source
  // — the compiler's own `Signature`, say, which holds these same names.
  //
  // It is `(p1,p2,…)r`: the parameters between brackets, separated by commas with no space,
  // then the result with nothing before it.
  //
  //  - A clause of type parameters is one entry, the count of them in decimal (`2`), where the
  //    clause stands; the clauses of term parameters are run together, so that
  //    `def f[a, b](x: a)(y: Int): b` is `(2,java.lang.Object,scala.Int)java.lang.Object`.
  //  - A type is the fully qualified name of the class it erases to, with dots throughout: a
  //    nested class by the class it is in (`scala.collection.immutable.Map.Map1`), or that
  //    class's module class, which ends in a dollar, if it is in an object
  //    (`verona.Feud$.Duel`). A primitive is its Scala class (`scala.Int`).
  //  - A type parameter, or an abstract type, is what its upper bound erases to:
  //    `java.lang.Object` if it has none.
  //  - An array is its element and then `[]` (`scala.Int[]`, `java.lang.String[][]`), and an
  //    array whose element may be a primitive or a reference is `java.lang.Object`.
  //  - A value class is what the value it wraps erases to; a repeated parameter is
  //    `scala.collection.immutable.Seq`, and a by-name parameter `scala.Function0`.
  //  - `Unit` is `scala.runtime.BoxedUnit` as a parameter and `scala.Unit` as a result.
  //  - A function type is `scala.FunctionN`, whatever kind of function it is, so a method whose
  //    result is a context function `A ?=> B` ends `scala.Function1`: the parameters the result
  //    takes are not among the method's.
  //  - An erased parameter has no entry.
  //  - A constructor is named `<init>`, and its result is its class, as a type of that class
  //    would be written (so the value it wraps, for a value class).
  //  - A method declared with no parameter clause at all is `()`, with no result; and so is a
  //    value. A method with an empty clause is `()` and its result.
  //
  // A method's `@targetName` is no part of this, though overloads may differ by it alone:
  // `ScalaAtom#signature` and a key have it before the signature, in square brackets.

  // The JVM descriptor of a definition as the compiler's back end emits it: the same erasure
  // as its signature, written in the JVM's letters, with these differences.
  //
  //  - A clause of type parameters has no place in it.
  //  - A constructor returns `V`, where its signature names its class. The constructor of a
  //    class nested in a class takes the enclosing instance first, which is not written here:
  //    `Degustation.methods` adds it.
  //  - A method whose result is `Unit` returns `V`; a value of type `Unit` is read through a
  //    getter which returns `Lscala/runtime/BoxedUnit;`.
  //  - A method whose result is a context function, and whose body is the function itself —
  //    as it is for every one a programmer writes — takes the function's parameters after its
  //    own and returns the function's result, for as many levels as the result has; a method
  //    with no body returns the function.
  //  - `Nothing` and `Null` are the classes `scala.runtime.Nothing$` and `scala.runtime.Null$`.
  //
  // This is the descriptor of the method the definition is compiled to. The compiler may emit
  // others beside it which no definition corresponds to and which have descriptors of their
  // own: a bridge, where the method overrides one whose erasure differs; a static forwarder
  // for an object's method, in the class the object is the companion of; `name$` for a trait's
  // method, taking the instance first; and `name$extension` in a value class's companion,
  // likewise.
  def descriptor(tree: Tree, scope: Optional[Scope]): Text = tree match
    case Tree.DefDef(_, name, clauses, returns, rhs, _) =>
      val own: List[Erased] = clauses.bind: clause =>
        clause.sweep:
          case Tree.Param(_, _, tpt, modifiers)
            if !modifiers.has(Flag.Erased) && !erasedParam(Universe.typeOf(tpt), scope) =>
            erase(Universe.typeOf(tpt), scope, vc = true)

      if name.text == t"<init>" then t"(${own.map(field).join})V" else
        val (context, result, resultScope) = flattened(Universe.typeOf(returns), scope, rhs)

        val returned =
          if refersToUnit(result, resultScope) then t"V"
          else field(erase(result, resultScope, vc = true))

        t"(${(own + context).map(field).join})$returned"

    case Tree.ValDef(_, _, tpt, _, _) =>
      t"()${field(erase(Universe.typeOf(tpt), scope, vc = true))}"

    case _ => t"()V"

  // An erased type in the JVM's letters.
  def field(erased: Erased): Text = erased match
    case Erased.Array(element) => t"[${field(element)}"

    case Erased.Ref(name) =>
      primitiveCodes.at(name).or:
        val binary = bottoms.at(name).or(universe.classOf(name).let(universe.binaryName(_)).or(name))
        t"L${binary.s.replace('.', '/').nn};"

  // The parameters a method takes from the context functions its result is, and what is left
  // of the result: the compiler's `contextResultCount`, which counts a level of the result for
  // as long as the body is a closure, and its `integrateContextResults`.
  private def flattened(tpe: Type, scope: Optional[Scope], rhs: Optional[Tree])
  :   (List[Erased], Type, Optional[Scope]) =

    rhs.let(closure(_)).lay((Nil, tpe, scope)): method =>
      contextual(tpe, scope).lay((Nil, tpe, scope)): (params, result, resultScope) =>
        val (more, last, lastScope) = flattened(result, resultScope, method.rhs)

        val taken = params.filter(!erasedParam(_, resultScope)).map: param =>
          erase(param, resultScope, vc = true)

        (taken + more, last, lastScope)

  // The method of the closure a tree is, as the compiler's `closureDef` finds it.
  private def closure(tree: Tree): Optional[Tree.DefDef] = tree match
    case Tree.Block((method: Tree.DefDef) :: Nil, Tree.Lambda(_, _)) => method
    case Tree.Block(Nil, expression)                                 => closure(expression)
    case Tree.Inlined(expression, _, Nil)                            => closure(expression)
    case _                                                           => Unset

  // The parameters and the result of a type which is a context function, seen through
  // transparent aliases, and the scope they are read in.
  private def contextual(tpe: Type, scope: Optional[Scope])
  :   Optional[(List[Type], Type, Optional[Scope])] =

    def named(name: Text): Boolean =
      name.s.startsWith("scala.ContextFunction") || name.s.startsWith("scala.ImpureContextFunction")

    tpe match
      case Type.Annotated(underlying, _) => contextual(underlying, scope)
      case Type.Foreign(path, inner)     => contextual(inner, universe.scope(path))

      case Type.Applied(constructor, arguments) => universe.resolve(constructor, scope) match
        case Resolution.Alias(arity, apply, aliasScope, _, false) if arity == arguments.size =>
          contextual(apply(Universe.pin(arguments, scope)), aliasScope.or(scope))

        case Resolution.Class(info, _, _) if named(info.fullName) =>
          arguments.reverse match
            case result :: params => (params.reverse, result, scope)
            case Nil              => Unset

        case _ => Unset

      case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefPkg(_)
        | Type.TypeRefDirect(_) | Type.TypeRefLocal(_, _) =>
        universe.resolve(tpe, scope) match
          case Resolution.Alias(0, apply, aliasScope, _, false) =>
            contextual(apply(List()), aliasScope.or(scope))

          case _ => Unset

      case _ => Unset

  // The signature of a pickled methodic type — a refinement's method, say — spelled as a
  // declaration's would be.
  def signatureOf(tpe: Type, scope: Optional[Scope]): Text =
    def parts(tpe: Type): (List[Text], Type) = tpe match
      case Type.Poly(_, names, _, result) =>
        val (rest, last) = parts(result)
        (names.size.tt :: rest, last)

      case Type.Method(_, _, params, result, _) =>
        val (rest, last) = parts(result)
        (params.filter(!erasedParam(_, scope)).map(sigName(_, scope)) + rest, last)

      case other => (Nil, other)

    tpe match
      case Type.Poly(_, _, _, _) | Type.Method(_, _, _, _, _) =>
        val (names, result) = parts(tpe)
        t"(${names.join(t",")})${resultSigName(result, scope)}"

      case _ => t"()"

  // The signature of a member found by lookup: a Java member's is read off its descriptor; a
  // Scala member's from its declaration in its class's file.
  def signature(owner: Universe.ClassInfo, member: Member): Text =
    member.erased.or:
      owner.scope.let: scope => scope.definition(member.address).let(signature(_, scope, owner))
      . or(t"()")

  // A Java member's signature from its descriptor types, which are already erased: a generic
  // method's begins with how many type parameters it has, as a Scala method's does, and each
  // class is spelled as `spelling` has its binary name.
  def javaSignature(typeParams: Int, params: List[Type], result: Type, spelling: Text => Text)
  :   Text =

    def render(tpe: Type): Text = tpe match
      case Type.Applied(_, argument :: Nil) =>
        t"${render(argument)}[]"

      case other =>
        Universe.className(other).let(spelling).or(t"java.lang.Object")

    val counted: List[Text] = if typeParams > 0 then List(typeParams.tt) else Nil
    t"(${(counted + params.map(render)).join(t",")})${render(result)}"

  def sigName(tpe: Type, scope: Optional[Scope]): Text = render(erase(tpe, scope, vc = true))

  // A result type erases as a parameter does, except that a reference to `Unit` stays
  // `scala.Unit`.
  def resultSigName(tpe: Type, scope: Optional[Scope]): Text =
    if refersToUnit(tpe, scope) then t"scala.Unit" else sigName(tpe, scope)

  // The compiler's `isRef(defn.UnitClass)`: `Unit` itself, or what leads to it through
  // transparent aliases, refinements and annotations alone. Anything else which erases as `Unit`
  // does — an opaque type which stands for it, an abstract type it bounds, a term of that type
  // — is no reference to it, and its signature is `Unit`'s as a parameter's would be.
  private def refersToUnit(tpe: Type, scope: Optional[Scope]): Boolean = tpe match
    case Type.Annotated(underlying, _) => refersToUnit(underlying, scope)
    case Type.Refined(parent, _, _)    => refersToUnit(parent, scope)
    case Type.Recursive(_, parent)     => refersToUnit(parent, scope)
    case Type.Foreign(path, inner)     => refersToUnit(inner, universe.scope(path))

    case Type.Applied(constructor, arguments) => universe.resolve(constructor, scope) match
      case Resolution.Alias(arity, apply, aliasScope, _, false) if arity == arguments.size =>
        refersToUnit(apply(Universe.pin(arguments, scope)), aliasScope.or(scope))

      case _ => false

    case Type.TypeRef(_, _) | Type.TypeRefIn(_, _, _) | Type.TypeRefPkg(_) | Type.TypeRefDirect(_)
      | Type.TypeRefLocal(_, _) =>
      universe.resolve(tpe, scope) match
        case Resolution.Class(info, _, _) => info.fullName == t"scala.Unit"

        case Resolution.Alias(0, apply, aliasScope, _, false) =>
          refersToUnit(apply(List()), aliasScope.or(scope))

        case _ => false

    case _ => false

  def render(erased: Erased): Text = erased match
    case Erased.Ref(name)      => name
    case Erased.Array(element) => t"${render(element)}[]"

  // The erasure |T| of a type. `vc` is the compiler's `semiEraseVCs`: whether a value class
  // erases to its underlying type (as a parameter does) or stays itself (as an array element
  // or the underlying of another value class does).
  def erase(tpe: Type, scope: Optional[Scope], vc: Boolean): Erased = tpe match
    case Type.Applied(constructor, arguments) =>
      // Resolution has pinned the arguments to this file and expanded any alias, so the class
      // and the arguments it is really applied to are the resolution's.
      // An applied alias erases as its expansion does — the expansion whole, so a refinement
      // (a polymorphic function type) is not reduced to its parent class on the way.
      val aliased: Optional[Erased] = universe.resolve(constructor, scope) match
        case Resolution.Alias(arity, apply, aliasScope, _, false) if arity == arguments.size =>
          erase(apply(Universe.pin(arguments, scope)), aliasScope.or(scope), vc)

        case _ => Unset

      aliased.or(universe.resolve(tpe, scope) match
        case Resolution.Class(info, arguments, _) => info.fullName.s match
          case "scala.Array" =>
            arguments.head.lay(Erased.Ref(Object)): element =>
              if isGenericArrayElement(element, scope) then Erased.Ref(Object)
              else Erased.Array(erase(element, scope, vc = false))

          case "scala.*:"         => Erased.Ref(tupleErasure(tpe, scope))
          case "scala.<repeated>" => Erased.Ref(t"scala.collection.immutable.Seq")

          case "scala.&" => arguments match
            case left :: right :: Nil => erase(Type.And(left, right), scope, vc)
            case _                    => Erased.Ref(Object)

          case "scala.|" => arguments match
            case left :: right :: Nil => erase(Type.Or(left, right), scope, vc)
            case _                    => Erased.Ref(Object)

          case _ => classErasure(info, arguments, vc)

        case Resolution.Alias(_, apply, aliasScope, _, _) => erase(apply(List()), aliasScope, vc)
        case Resolution.Abstract(high, boundScope)        => erase(high, boundScope, vc)
        case Resolution.Term(underlying, termScope)       => erase(underlying, termScope, vc)

        case Resolution.Package(path) =>
          throw Unresolved(t"package $path applied")

        case Resolution.Unknown(reason)                   => throw Unresolved(reason))

    case Type.ByName(_)                => Erased.Ref(t"scala.Function0")
    case Type.Annotated(underlying, _) => erase(underlying, scope, vc)
    case Type.Flexible(underlying)     => erase(underlying, scope, vc)
    case Type.Super(_, underlying)     => erase(underlying, scope, vc)
    case Type.Recursive(_, parent)     => erase(parent, scope, vc)

    case Type.Match(bound, scrutinee, cases) =>
      erase(reduceMatch(bound, scrutinee, cases, scope), scope, vc)

    case Type.Bounds(low, high, _)         => erase(high.or(low), scope, vc)
    case Type.Bind(_, _, bounds)           => erase(Universe.upper(bounds), scope, vc)
    case Type.Opaque(alias, _)             => erase(alias, scope, vc)
    case Type.Foreign(path, inner)         => erase(inner, universe.scope(path), vc)
    case Type.Poly(_, _, _, result)        => erase(result, scope, vc)
    case Type.Method(_, _, _, result, _)   => erase(result, scope, vc)
    case Type.Lambda(_, _, _, result)      => erase(result, scope, vc)
    case Type.Abstraction(_, _, _, result) => erase(result, scope, vc)

    case Type.RecursiveThis(address) =>
      scope.let(_.binder(address)).lay(Erased.Ref(Object)):
        case Type.Recursive(_, parent) => erase(parent, scope, vc)
        case _                         => Erased.Ref(Object)

    case Type.And(left, right) =>
      if isPure(left, scope) then erase(right, scope, vc)
      else if isPure(right, scope) then erase(left, scope, vc)
      else erasedGlb(erase(left, scope, vc), erase(right, scope, vc))

    case Type.Or(left, right) =>
      erasedLub(erase(left, scope, vc), erase(right, scope, vc))

    case Type.Refined(parent, name, info) =>
      val polyFunction = universe.classOf(parent, scope).lay(false): info =>
        info.fullName == t"scala.PolyFunction"

      if polyFunction && name == t"apply" then refinedApply(info, scope, vc)
      else erase(parent, scope, vc)

    case Type.Literal(constant) =>
      val unresolved = Erased.Ref(constant.className)
      universe.classOf(constant.className).lay(unresolved)(classErasure(_, List(), vc))

    case other => universe.resolve(other, scope) match
      case Resolution.Class(info, arguments, _) => classErasure(info, arguments, vc)

      case Resolution.Alias(arity, apply, aliasScope, _, _) =>
        // An unapplied alias of a type lambda erases as its body does, with its parameters
        // standing for themselves.
        val any = Type.TypeRef(t"Any", Type.TermRefPkg(t"scala"))
        erase(apply(List.fill(arity)(any)), aliasScope, vc)

      case Resolution.Abstract(high, boundScope)  => erase(high, boundScope, vc)
      case Resolution.Term(underlying, termScope) => erase(underlying, termScope, vc)
      case Resolution.Package(path)               => throw Unresolved(t"package $path as a type")
      case Resolution.Unknown(reason)             => throw Unresolved(reason)

  // The erasure of a reference to a class: the special classes that erase to `Object` or
  // `Product`, the synthetic function classes, `Unit` as a parameter, a value class to its
  // underlying type, and every other class to itself.
  private def classErasure(info: Universe.ClassInfo, arguments: List[Type], vc: Boolean): Erased =
    val name = info.fullName

    specialErasure.at(name).let(Erased.Ref(_)).or:
      Universe.functionArity(name.s) match
        case arity: Int if arity >= 0 => Erased.Ref(functionClass(arity))

        case _ =>
          if vc && info.isValueClass then valueClassErasure(info, arguments) else Erased.Ref(name)

  // A derived value class erases to the erasure of its underlying type, with the class's type
  // arguments substituted; a primitive underlying that the class declares generically is boxed.
  private def valueClassErasure(info: Universe.ClassInfo, arguments: List[Type]): Erased =
    info.valueParam.lay(Erased.Ref(info.fullName)): underlying =>
      val substituted =
        Universe.replace(underlying, info.typeParamAddresses, arguments)

      val erased = erase(substituted, info.scope, vc = false)

      val genericPrimitive = universe.classOf(underlying, info.scope).lay(false): cls =>
        Universe.primitives.contains(cls.fullName)

      val genericArray = universe.classOf(underlying, info.scope).lay(false): cls =>
        cls.fullName == t"scala.Array"

      erased match
        case Erased.Ref(name) if Universe.primitives.contains(name) && !genericPrimitive =>
          Erased.Ref(boxed.at(name).or(name))

        case _ if genericArray => erase(underlying, info.scope, vc = false)
        case other             => other

  // Whether an array of `element` erases to `Object`: an abstract element type whose bound admits
  // both primitives and references cannot be stored in any one JVM array.
  private def isGenericArrayElement(element: Type, scope: Optional[Scope]): Boolean =
    // `scala.&` and `scala.|` applied as type constructors are the intersection and union they
    // spell (the compiler's `AndType`/`OrType` have no other pickled form through an alias).
    def andOr(tpe: Type, scope: Optional[Scope]): Optional[Type] = tpe match
      case Type.Applied(head, arguments) => arguments match
        case left :: right :: Nil => universe.resolve(head, scope) match
          case Resolution.Class(info, _, _) if info.fullName == t"scala.&" => Type.And(left, right)
          case Resolution.Class(info, _, _) if info.fullName == t"scala.|" => Type.Or(left, right)
          case _                                                           => Unset

        case _ => Unset

      case _ => Unset

    def arrayUpperBound(tpe: Type, scope: Optional[Scope]): Optional[Text] =
      andOr(tpe, scope).lay(arrayUpperBound0(tpe, scope))(arrayUpperBound0(_, scope))

    def arrayUpperBound0(tpe: Type, scope: Optional[Scope]): Optional[Text] = tpe match
      case Type.Foreign(path, inner) => arrayUpperBound(inner, universe.scope(path))

      case Type.And(left, right) =>
        val first = arrayUpperBound(left, scope)
        val second = arrayUpperBound(right, scope)
        if first == second then first else first.or(second)

      case Type.Or(left, right) =>
        val first = arrayUpperBound(left, scope)
        val second = arrayUpperBound(right, scope)
        if first == second then first else Unset

      case Type.Annotated(underlying, _) => arrayUpperBound(underlying, scope)
      case Type.Flexible(underlying)     => arrayUpperBound(underlying, scope)

      // An application is judged by its constructor: an applied alias, opaque or not, by its
      // expansion (the compiler's `translucentSuperType`), never by what the expansion resolves to.
      case Type.Applied(constructor, arguments) => universe.resolve(constructor, scope) match
        case Resolution.Alias(arity, apply, aliasScope, _, _) if arity == arguments.size =>
          arrayUpperBound(apply(Universe.pin(arguments, scope)), aliasScope)

        case Resolution.Abstract(high, boundScope) => arrayUpperBound(high, boundScope)
        case Resolution.Class(info, _, _)          => classBound(info)
        case _                                     => Unset

      case other => universe.resolve(other, scope) match
        case Resolution.Class(info, _, _) => classBound(info)

        case Resolution.Alias(arity, apply, aliasScope, _, _) =>
          val arguments = List.fill(arity)(Type.TypeRef(t"Any", Type.TermRefPkg(t"scala")))
          arrayUpperBound(apply(arguments), aliasScope)

        case Resolution.Abstract(high, boundScope)  => arrayUpperBound(high, boundScope)
        case Resolution.Term(underlying, termScope) => arrayUpperBound(underlying, termScope)
        case _                                      => Unset

    def classBound(info: Universe.ClassInfo): Optional[Text] =
      if universal.contains(info.fullName) then Unset
      else if Universe.primitives.contains(info.fullName) then info.fullName
      else Object

    def fits(tpe: Type, scope: Optional[Scope]): Boolean = arrayUpperBound(tpe, scope).present

    // The compiler's `isGenericArrayElement`: an abstract type is generic unless one JVM array
    // can hold whatever it stands for; an intersection, if both its parts are; and a union, if
    // either is — each part judged by its own bound, not the whole type's.
    def generic(tpe: Type, scope: Optional[Scope]): Boolean =
      andOr(tpe, scope).lay(generic0(tpe, scope))(generic0(_, scope))

    def generic0(tpe: Type, scope: Optional[Scope]): Boolean = tpe match
      case Type.Foreign(path, inner)     => generic(inner, universe.scope(path))
      case Type.Annotated(underlying, _) => generic(underlying, scope)
      case Type.Flexible(underlying)     => generic(underlying, scope)
      case Type.And(left, right)         => generic(left, scope) && generic(right, scope)
      case Type.Or(left, right)          => generic(left, scope) || generic(right, scope)
      case Type.Bounds(_, _, _)          => !fits(tpe, scope)
      case Type.Param(_, _)              => !fits(tpe, scope)

      // An applied opaque type constructor is a higher-kinded abstraction to the compiler
      // (`isLambdaSub`), generic unless its expansion fits a JVM array; an applied transparent
      // alias is judged by its expansion, and an applied abstract constructor is abstract.
      case Type.Applied(constructor, arguments) => universe.resolve(constructor, scope) match
        case Resolution.Alias(arity, _, _, _, true) if arity == arguments.size => !fits(tpe, scope)

        case Resolution.Alias(arity, apply, aliasScope, _, _) if arity == arguments.size =>
          generic(apply(Universe.pin(arguments, scope)), aliasScope)

        case Resolution.Abstract(_, _) => !fits(tpe, scope)
        case _                         => false

      // An alias by itself is what it stands for, opaque or not.
      case other => universe.resolve(other, scope) match
        case Resolution.Class(_, _, _) => false

        case Resolution.Alias(arity, apply, aliasScope, _, _) =>
          val arguments = List.fill(arity)(Type.TypeRef(t"Any", Type.TermRefPkg(t"scala")))
          generic(apply(arguments), aliasScope)

        case Resolution.Abstract(_, _)              => !fits(tpe, scope)
        case Resolution.Term(underlying, termScope) => generic(underlying, termScope)
        case _                                      => false

    generic(element, scope)

  // `*:` chains ending in `EmptyTuple` erase to the tuple class of their arity; other chains to
  // `Product`.
  private def tupleErasure(tpe: Type, scope: Optional[Scope]): Text =
    def arity(tpe: Type, count: Int): Int = tpe match
      case Type.Applied(constructor, List(_, tail)) =>
        universe.classOf(constructor, scope) match
          case info: Universe.ClassInfo if info.fullName == t"scala.*:" => arity(tail, count + 1)
          case _                                                        => -1

      case other =>
        universe.classOf(other, scope) match
          case info: Universe.ClassInfo if info.fullName == t"scala.EmptyTuple$$" => count
          case info: Universe.ClassInfo if info.fullName == t"scala.EmptyTuple"   => count
          case _                                                                  => -1

    arity(tpe, 0) match
      case -1                   => t"scala.Product"
      case count if count <= 22 => t"scala.Tuple$count"
      case _                    => t"scala.runtime.TupleXXL"

  // The compiler normalizes a match type before erasing it. Full reduction needs subtyping; this
  // reduces the nominal case — a scrutinee that is a class type, matched against class patterns
  // by inheritance — and otherwise falls back to the bound, as the compiler does for an
  // irreducible match.
  private def reduceMatch(bound: Type, scrutinee: Type, cases: List[Type], scope: Optional[Scope])
  :   Type =

    def pattern(matchCase: Type): Optional[(Type, Type)] = matchCase match
      case Type.MatchCase(pattern, rhs)      => (pattern, rhs)
      case Type.Lambda(_, _, _, result)      => pattern(result)
      case Type.Abstraction(_, _, _, result) => pattern(result)
      case _                                 => Unset

    def classOf(tpe: Type): Optional[Universe.ClassInfo] = tpe match
      case Type.Bind(_, _, bounds)       => classOf(Universe.upper(bounds))
      case Type.Param(_, _)              => Unset
      case Type.Annotated(underlying, _) => classOf(underlying)
      case other                         => universe.classOf(other, scope)

    // The classes a scrutinee is known to be of: its own, or those of each part of an
    // intersection.
    def subjects(tpe: Type, scope: Optional[Scope]): List[Universe.ClassInfo] = tpe match
      case Type.And(left, right)         => subjects(left, scope) + subjects(right, scope)
      case Type.Annotated(underlying, _) => subjects(underlying, scope)
      case Type.Foreign(path, inner)     => subjects(inner, universe.scope(path))

      // `&` applied as a type constructor is the intersection it spells, and may be named
      // through an alias, as `proscenium`'s is.
      case Type.Applied(constructor, arguments) => universe.resolve(constructor, scope) match
        case Resolution.Class(info, _, _) if info.fullName == t"scala.&" =>
          arguments.bind(subjects(_, scope))

        case Resolution.Alias(arity, apply, aliasScope, _, false) if arity == arguments.size =>
          subjects(apply(Universe.pin(arguments, scope)), aliasScope.or(scope))

        case _ => universe.classOf(tpe, scope).lay(Nil)(List(_))

      case other => universe.classOf(other, scope).lay(Nil)(List(_))

    val known = subjects(scrutinee, scope)

    if known.nil then bound else
      def isAbstract(tpe: Type): Boolean = universe.owner(tpe, scope) match
        case Resolution.Class(_, _, _) => false
        case _                         => true

      // What a case decides: its right-hand side if it matches, `Unset` if it ends the attempt,
      // and nothing if it is skipped.
      def outcome(pattern: Type, rhs: Type): Option[Optional[Type]] =
        val stripped = pattern match
          case Type.Bind(_, _, bounds) => Universe.upper(bounds)
          case other                   => other

        // A case matches when its pattern's class is one a class of the scrutinee derives from,
        // and is skipped when one of those is unrelated to it; anything else — a pattern that is
        // a subclass of the scrutinee, or an abstract one — ends the attempt, since whether it
        // matches cannot be decided here.
        classOf(stripped) match
          case candidate: Universe.ClassInfo if !isAbstract(stripped) =>
            if known.exists(universe.derivesFrom(_, candidate.fullName)) then Some(rhs)
            else if known.exists { subject => !universe.derivesFrom(candidate, subject.fullName) }
            then None
            else Some(Unset)

          case _ => Some(Unset)

      // The cases are tried in order, and no further than the first which decides.
      def reduced(todo: List[Type]): Optional[Type] = todo match
        case head :: tail =>
          pattern(head).lay(reduced(tail)): (pattern, rhs) =>
            outcome(pattern, rhs) match
              case Some(decided) => decided
              case None          => reduced(tail)

        case Nil =>
          Unset

      reduced(cases).or(bound)

  // What a polymorphic function type erases to: the function class of its `apply`'s arity, or,
  // for an `apply` which takes type parameters alone — `[field] => field -> Text` under capture
  // checking, pickled as `def apply[field]: Function1[field, Text]` — whatever its result does:
  // a function type as that one, or the dependent function type `[field] => (field: field) ->
  // Text` is pickled as, a refinement of one.
  private def refinedApply(info: Type, scope: Optional[Scope], vc: Boolean): Erased = info match
    case Type.Poly(_, _, _, Type.Method(_, _, _, _, _)) | Type.Method(_, _, _, _, _) =>
      Erased.Ref(functionClass(arity(info, scope)))

    case Type.Poly(_, _, _, result) => refinedApply(result, scope, vc)
    case Type.Foreign(path, inner)  => refinedApply(inner, universe.scope(path), vc)
    case _                          => erase(info, scope, vc)

  private def isPure(tpe: Type, scope: Optional[Scope]): Boolean =
    universe.classOf(tpe, scope).lay(false)(_.fullName == t"scala.caps.Pure")

  // The parameter count of a pickled method type, without its erased parameters.
  private def arity(methodic: Type, scope: Optional[Scope]): Int = methodic match
    case Type.Poly(_, _, _, result)      => arity(result, scope)
    case Type.Method(_, _, params, _, _) => params.count(!erasedParam(_, scope))
    case _                               => 0

  // Whether a parameter of this type is erased: the compiler marks one by annotating its type
  // `@ErasedParam`, and a parameter whose type is an `erased class` is erased by that alone.
  private def erasedParam(tpe: Type, scope: Optional[Scope]): Boolean = tpe match
    case Type.Annotated(underlying, annotation) =>
      val erasedAnnotation = Universe.className(Universe.parentType(annotation)).lay(false): name =>
        name == t"scala.annotation.internal.ErasedParam"

      erasedAnnotation || erasedParam(underlying, scope)

    case other =>
      // An erased class: declared `erased`, or extending the `scala.compiletime.Erased` marker.
      universe.classOf(other, scope).lay(false): info =>
        info.flags.contains(Flag.Erased) || universe.derivesFrom(info, t"scala.compiletime.Erased")

  // --- the erased lattice -----------------------------------------------------------------
  private def isTrait(name: Text): Boolean = universe.classOf(name).lay(false)(_.isTrait)

  private def isSubClass(name: Text, base: Text): Boolean =
    name == base || universe.classOf(name).lay(false)(universe.derivesFrom(_, base))

  private def baseClasses(name: Text): List[Text] =
    universe.classOf(name).lay(List(name))(universe.linearization)

  // The erased greatest lower bound picks one of its two arguments by the compiler's total order:
  // arrays before non-arrays, primitives before others, classes before traits, subclasses before
  // superclasses, then by name.
  def erasedGlb(left: Erased, right: Erased): Erased =
    if compareGlb(left, right) <= 0 then left else right

  private def compareGlb(left: Erased, right: Erased): Int = (left, right) match
    case (Erased.Array(first), Erased.Array(second)) => compareGlb(first, second)
    case (Erased.Array(_), _)                        => -1
    case (_, Erased.Array(_))                        => 1

    case (Erased.Ref(first), Erased.Ref(second)) =>
      def compareClasses: Int =
        if isSubClass(first, second) then -1
        else if isSubClass(second, first) then 1
        else first.s.compareTo(second.s)

      val primitive1 = Universe.primitives.contains(first)
      val primitive2 = Universe.primitives.contains(second)

      if primitive1 && primitive2 then compareClasses
      else if primitive1 then -1
      else if primitive2 then 1
      else
        val real1 = !isTrait(first)
        val real2 = !isTrait(second)

        if real1 && real2 then compareClasses
        else if real1 then -1
        else if real2 then 1
        else compareClasses

  // The erased least upper bound: `Nothing` and `Null` vanish against reference types, arrays
  // join elementwise, and two classes join at the last minimal common base class, preferring
  // classes over traits — or `Object`.
  def erasedLub(left: Erased, right: Erased): Erased = (left, right) match
    case (Erased.Ref(first), other) if first == t"scala.Nothing"                            => other
    case (other, Erased.Ref(second)) if second == t"scala.Nothing"                          => other
    // `Null | C` is `C` only for a `C` that derives from `Object`: a universal trait does not.
    case (Erased.Ref(first), other) if first == t"scala.Null" && derivesFromObject(other)   => other
    case (other, Erased.Ref(second)) if second == t"scala.Null" && derivesFromObject(other) => other

    case (Erased.Array(first), Erased.Array(second)) =>
      (first, second) match
        case (Erased.Ref(a), Erased.Ref(b))
          if Universe.primitives.contains(a) || Universe.primitives.contains(b) =>
          if a == b then Erased.Array(first) else Erased.Ref(Object)

        case _ => Erased.Array(erasedLub(first, second))

    case (Erased.Array(_), _) | (_, Erased.Array(_)) => Erased.Ref(Object)

    case (Erased.Ref(first), Erased.Ref(second)) =>
      val superclasses =
        baseClasses(first).filter(_ != t"scala.caps.Pure").filter(isSubClass(second, _))

      // The candidates are the leading classes and the first trait: the compiler's `takeUntil`
      // keeps going only through non-traits, and stops after the first trait it meets.
      def takeUntil(remaining: List[Text], taken: List[Text]): List[Text] = remaining match
        case head :: tail =>
          if isTrait(head) then (head :: taken).reverse else takeUntil(tail, head :: taken)

        case Nil =>
          taken.reverse

      val candidates = takeUntil(superclasses, Nil)

      val minimums = candidates.filter: candidate =>
        candidate != t"scala.*:" && candidates.all: x => !isSubClass(x, candidate) || x == candidate

      // The last of the minimums is the first of them reversed.
      minimums.reverse match
        case lub :: _ =>
          universe.classOf(lub).lay(Erased.Ref(lub))(classErasure(_, List(), vc = true))

        case Nil =>
          Erased.Ref(Object)

  private def derivesFromObject(erased: Erased): Boolean = erased match
    case Erased.Array(_)  => true

    case Erased.Ref(name) =>
      isReference(erased) && (name == Object || baseClasses(name).has(Object))

  private def isReference(erased: Erased): Boolean = erased match
    case Erased.Array(_)  => true

    case Erased.Ref(name) =>
      !Universe.primitives.contains(name) && name != t"scala.Nothing" && name != t"scala.Null"
