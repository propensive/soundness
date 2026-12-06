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
package xenophile

import scala.collection.immutable.List
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

// The declared arity is compared against the argument count, so `List#size` is genuinely
// required; the list is a single prototype's parameters.
import denominative.dysasymptotics.linearSize
import denominative.size

// The terminal materializer for the native (C) ecosystem when the *target platform is Scala
// Native*, and the counterpart of `ForeignLibrary` (which lowers the same navigation to a JVM
// Panama downcall). It turns a fully-applied `Foreign` navigation into a real Scala Native call:
// the C symbol is resolved at runtime with `dlsym`, wrapped as a `CFuncPtr`, and invoked.
//
// As with `WasmInvoke`/`JsInvoke`, every Scala Native entry point is looked up in the *downstream*
// classpath by name (`Symbol.Method.named`, `Symbol.Class.named`), so this module compiles for the
// JVM (where the macro itself runs) without any dependency on the Native runtime; the call it
// emits is only ever expanded — and linked — at a downstream `.native` call site.
//
// Materializes a call of any arity whose parameters and result are C primitives (`int`, `long`,
// `short`, `char`, `double`, `float`, `bool`, `void`) or C strings (`char*` ↔ `Text`): each Scala
// argument, recovered from the `Foreign.converter` `Conversion` the navigation applied, is passed
// to a `CFuncPtr` of the matching arity, with `Text` arguments marshalled to a `CString` in a
// `Zone` and a `Text` result read back with `fromCString`. General pointers/structs are next.
object NativeInvoke extends Materializer:
  private def required(name: Text)(using Quotes): Symbol.Class =
    Symbol.Class.named(name).or(halt(m"the class $name is not on the classpath"))

  private def module(name: Text)(using Quotes): Symbol.Module =
    Symbol.Module.named(name).or(halt(m"the object $name is not on the classpath"))

  // The method a name stands for where it is not overloaded: the first of those so named.
  private def first(name: Text, methods: proscenium.List[Symbol.Method])(using Quotes)
  :   Symbol.Method =

    proscenium.List.iterator(methods).nextOption().getOrElse:
      halt(m"the method $name is not on the classpath")

  // A method's parameters, clause by clause.
  private def parameters(method: Symbol.Method)(using Quotes): List[List[Symbol.Field]] =
    proscenium.List.iterator(method.parameters).map(proscenium.List.iterator(_).toList).toList

  private def cast(term: Term, tpe: Type)(using Quotes): Term =
    Term.TypeApply(term.select(t"asInstanceOf"), tpe)

  def materialize[result: Lucid](navigated: Term of Foreign)(using Quotes): Term of result =
    // The native runtime entry points, resolved from the downstream `nativelib`/`posixlib` so this
    // module needs no dependency on them (the macro runs on the JVM; the call links downstream).
    // `dlopen` is retained only for its `CString` parameter type (read off below); symbol
    // resolution itself goes through `xenophile.ForeignLibrary.resolve` (its native twin), which
    // searches the libraries loaded at runtime by `register` before the process-default lookup.
    val dlfcn = module(t"scala.scalanative.posix.dlfcn")
    val dlopen = first(t"dlopen", dlfcn.methods(t"dlopen"))

    val resolve = Symbol.Method.named(t"xenophile.ForeignLibrary.resolve").or:
      halt(m"xenophile.ForeignLibrary.resolve is not on the classpath")

    val cfuncPtr = module(t"scala.scalanative.unsafe.CFuncPtr")
    val fromPtr = first(t"fromPtr", cfuncPtr.methods(t"fromPtr"))
    val cquote = required(t"scala.scalanative.unsafe.CQuote")
    val cMethod = first(t"c", cquote.methods(t"c"))

    // The receiver carries the source language (`Origin`) in its refined type; the C function it
    // was reached through is recovered from the `Foreign.Expression` the navigation built.
    val (_, origin) = Xenophile.receiver(navigated)
    val (owner, function, _, argumentTerms) = Xenophile.navigation(navigated)

    // Validate the call against the parsed C header and read its parameter and result types.
    val allDefinitions = Xenophile.definitions(origin, Xenophile.locusOf(origin))

    val members = allDefinitions(owner).or:
      halt(m"the foreign type $owner is not defined")

    val prototype = members(function).or:
      halt(m"the foreign type $owner has no member $function")

    val parameterTypes: proscenium.List[Foreign.Type] = prototype.parameters.or(proscenium.Nil)

    if argumentTerms.length != parameterTypes.size then
      halt(m"wrong number of arguments for $owner.$function")

    // Each C type maps to the Scala type of identical ABI: a primitive (`int`→`Int`; Scala Native's
    // `CInt` etc. are aliases), `CString` (`char*`) for a `Text`, or `Ptr[Byte]` for any other
    // pointer (`T*`/`void*`/opaque handle, whose Scala value is the raw-address `Address`). `cType`
    // returns the `CFuncPtr` slot type and the marshalling `Kind` it needs. The `CString` type is
    // read off `dlopen`'s own `CString` parameter, so no Native type is named here.
    val cstringType = parameters(dlopen).head.head.info
    val ptrByteType = Type.Applied(required(t"scala.scalanative.unsafe.Ptr").tpe, Type[Byte])

    enum Kind:
      case Plain, Str, Address

    def cType(tpe: Foreign.Type): (Type, Kind) = tpe match
      case Foreign.Type.Named(t"int")    => (Type[Int], Kind.Plain)
      case Foreign.Type.Named(t"long")   => (Type[Long], Kind.Plain)
      case Foreign.Type.Named(t"short")  => (Type[Short], Kind.Plain)
      case Foreign.Type.Named(t"char")   => (Type[Byte], Kind.Plain)
      case Foreign.Type.Named(t"double") => (Type[Double], Kind.Plain)
      case Foreign.Type.Named(t"float")  => (Type[Float], Kind.Plain)
      case Foreign.Type.Named(t"bool")   => (Type[Boolean], Kind.Plain)
      case Foreign.Type.Named(t"void")   => (Type[Unit], Kind.Plain)
      case Foreign.Type.Named(t"string") => (cstringType, Kind.Str)

      case Foreign.Type.Applied(t"ptr", _) =>
        (ptrByteType, Kind.Address)

      case _ =>
        halt(m"$owner.$function uses a struct type, unsupported on native")

    // A stdlib view: the list is zipped against the arguments, and read by position, below.
    val paramInfo = parameterTypes.stdlib.map(cType)
    val (resultCtype, resultKind) = cType(prototype.result)
    val hasStringArg = paramInfo.exists(_._2 == Kind.Str)
    val arity = paramInfo.length

    // The `Ptr`↔`Long` bridges for `Address` arguments and results: `fromRawPtr`/`toRawPtr` (from
    // the `scala.scalanative.runtime` package object, whose members are the package's own) and
    // the `Intrinsics` casts.
    val runtimePackage = Symbol.Package.named(t"scala.scalanative.runtime").or:
      halt(m"the package scala.scalanative.runtime is not on the classpath")

    val fromRawPtr = first(t"fromRawPtr", runtimePackage.methods(t"fromRawPtr"))
    val toRawPtr = first(t"toRawPtr", runtimePackage.methods(t"toRawPtr"))
    val intrinsics = module(t"scala.scalanative.runtime.Intrinsics")
    val castLongToRawPtr = first(t"castLongToRawPtr", intrinsics.methods(t"castLongToRawPtr"))
    val castRawPtrToLong = first(t"castRawPtrToLong", intrinsics.methods(t"castRawPtrToLong"))

    // `CFuncPtr<arity>[param…, result]`.
    val cfuncPtrN = required(t"scala.scalanative.unsafe.CFuncPtr${arity.toString}")
    val funcType = Type.Applied(cfuncPtrN.tpe, (paramInfo.map(_._1) :+ resultCtype)*)

    // `new CQuote(StringContext("function")).c()` — the interned C string of the symbol name. The
    // `StringContext` is built with a quote (it is plain stdlib, so its varargs are spread by the
    // quote compiler correctly) and only the Scala Native `CQuote`/`c` around it are name-resolved.
    val context: Term = '{_root_.scala.StringContext(${Term(function.s)})}
    val symbolName = Term.Apply(Term.construct(cquote.tpe, context).select(cMethod))

    // `ForeignLibrary.resolve(c"function")` — the symbol pointer from the registered libraries (or
    // the default lookup), panicking if unbound rather than returning NULL. This replaces a bare
    // `dlsym(dlopen(null, RTLD_NOW), …)`, whose default-only lookup found a symbol just when some
    // *other* reachable code had statically linked its library (`@link`), and crashed otherwise.
    val symbol = Term.Apply(resolve.ref, symbolName)

    // `CFuncPtr.fromPtr[CFuncPtr0[result]](symbol)` — summon the required `Tag` implicit (present
    // downstream, where the Native runtime is on the classpath) and pass it explicitly. Its type
    // is that of the one parameter of the method's second clause, once the method is applied to
    // the function-pointer type.
    val applied = Term.Apply(Term.TypeApply(fromPtr.ref, funcType), symbol)

    val tagType = Type.Applied(fromPtr.info, funcType) match
      case Type.Method(_, tagged: Type.Method) =>
        proscenium.List.iterator(tagged.parameters).nextOption().getOrElse:
          halt(m"could not resolve the Scala Native function-pointer tag")

      case _ =>
        halt(m"could not resolve the Scala Native function-pointer tag")

    val tag = Term.summon(tagType).or:
      halt(m"could not resolve the Scala Native function-pointer tag")

    val funcPtr = Term.Apply(applied, tag)

    // The `Text`/`CString` marshallers, from the same `scala.scalanative.unsafe` package object as
    // `CQuote`. `toCString(str)(zone)` needs a `Zone` (the `(String)` overload is picked out by its
    // shape); `fromCString(cstr, charset)` reads one back — the default charset built with a quote,
    // since `java.*` resolves on both platforms.
    def marshallers(name: Text): proscenium.List[Symbol.Method] = cquote.owner match
      case Symbol.Module(unsafe)  => unsafe.methods(name)
      case Symbol.Package(unsafe) => unsafe.methods(name)
      case _                      => halt(m"the method $name is not on the classpath")

    val toCStrings = proscenium.List.iterator(marshallers(t"toCString")).filter: method =>
      parameters(method) match
        case List(List(parameter), List(_)) => parameter.info =:= Type[String]
        case _                              => false

    val toCString = toCStrings.nextOption().getOrElse:
      halt(m"the method toCString is not on the classpath")

    val fromCString = first(t"fromCString", marshallers(t"fromCString"))
    val charset: Term = '{_root_.java.nio.charset.Charset.defaultCharset().nn}

    // The invocation: each argument is unwrapped from the navigation's `Literal` (the cast unboxes
    // it from `Any`); a `string` one is marshalled to a `CString` in `zone`, and a `pointer` one
    // (a raw-address `Long`, since `Address` is opaquely a `Long`) to a `Ptr[Byte]` with
    // `fromRawPtr(castLongToRawPtr(_))`. A `string` result is read back with `fromCString`, and a
    // pointer result lowered to its raw address with `castRawPtrToLong(toRawPtr(_))`.
    def invocation(zone: Optional[Term]): Term =
      val callArgs: List[Term] = argumentTerms.to(List).zip(paramInfo).map: (term, info) =>
        val (tpe, kind) = info
        val value = Xenophile.convertedValue(term)

        kind match
          case Kind.Str =>
            val place = zone.or(halt(m"no zone for a string argument"))
            Term.Apply(Term.Apply(toCString.ref, cast(value, Type[String])), place)

          case Kind.Address =>
            val raw = Term.Apply(castLongToRawPtr.ref, cast(value, Type[Long]))
            Term.Apply(Term.TypeApply(fromRawPtr.ref, Type[Byte]), raw)

          case Kind.Plain =>
            cast(value, tpe)

      val raw =
        Term.Apply(funcPtr.select(first(t"apply", cfuncPtrN.methods(t"apply"))), callArgs*)

      resultKind match
        case Kind.Str => Term.Apply(fromCString.ref, raw, charset)

        case Kind.Address =>
          val rawPtr = Term.Apply(Term.TypeApply(toRawPtr.ref, Type[Byte]), raw)
          Term.Apply(castRawPtrToLong.ref, rawPtr)

        case Kind.Plain => raw

    val innerType: Type = resultKind match
      case Kind.Str     => Type[String]
      case Kind.Address => Type[Long]
      case Kind.Plain   => resultCtype

    // A string argument's `CString` lives in a `Zone`, so wrap the call in `Zone.acquire { zone =>
    // … }` when (and only when) there is one; otherwise emit the call directly.
    val call =
      if !hasStringArg then invocation(Unset)
      else
        val zoneType = required(t"scala.scalanative.unsafe.Zone").tpe
        val zoneModule = module(t"scala.scalanative.unsafe.Zone")
        val acquire = first(t"acquire", zoneModule.methods(t"acquire"))
        val lambda = Term.lambda((t"zone", zoneType))(innerType)(invocation(_))

        Term.Apply(Term.TypeApply(acquire.ref, innerType), lambda)

    // Coerce the result (a Scala primitive, or the `String` from `fromCString`) to `result` — for a
    // `string` result, the `String` to the `Text` it opaquely is.
    cast(call, Type[result]).narrow[result]
