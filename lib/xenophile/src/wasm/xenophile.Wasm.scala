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

import scala.quoted.Quotes

import anticipation.*
import denominative.*
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import vacuous.*

// The uniform form of a value marshalled across a WIT function boundary (see the `Wasm` class). A
// single form lets a codec be summoned for any Scala type without knowing its carrier in advance;
// the concrete carrier (a type the scala-wasm compiler accepts in a WIT signature) is recovered
// from the codec's `Carrier` member. `Encodable in Wasm` / `Decodable in Wasm` are summoned per WIT
// parameter/result by the emission backend; a value lacking a codec cannot cross a WIT boundary,
// which is reported at compile time.
object Wasm:
  // The terminal materializer for the WIT ecosystem: turns a fully-applied `Foreign` invocation
  // into a real Wasm Component Model import call (`scala.scalajs.wit.witImportCall`, lowered by the
  // scala-wasm compiler). Unlike querencia's runtime `Javascript.serialize`, this runs at compile
  // time, so it is a macro that deconstructs the inline navigation (the `invoke` extension in the
  // module's package object must be applied directly to an inline chain — not to a `val`).
  object Invoke extends Materializer:
    import scala.collection.immutable as sci
    import scala.collection.immutable.{List, Nil}

    // A class of the scala-wasm library, or of the facades generated from a WIT world, by its
    // name: they are on the classpath of the code the macro is expanded in, and not on this
    // module's own.
    private def required(name: Text)(using Quotes): Symbol.Class =
      Symbol.Class.named(name).or(halt(m"the class $name is not on the classpath"))

    private def companion(symbol: Symbol.Class)(using Quotes): Symbol.Module =
      symbol.companion.or(halt(m"the class ${symbol.fullName} has no companion object"))

    private def cases(symbol: Symbol.Class)(using Quotes): List[Symbol] =
      proscenium.List.iterator(symbol.children).toList

    private def cast(term: Term, tpe: Type)(using Quotes): Term =
      Term.TypeApply(term.select("asInstanceOf"), tpe)

    def materialize[result: Lucid](navigated: Term of Foreign): Macro[result] =
      // The receiver carries the source language (`Origin`) in its refined type; the WIT function
      // it was reached through is recovered from the `Foreign.Expression` the navigation built.
      val (_, origin) = Xenophile.receiver(navigated)
      val (owner, function, receiverNode, argumentTerms) = Xenophile.navigation(navigated)

      // Look up the function's module id (e.g. `wasi:random/random@0.2.0`) from the definitions.
      val allDefinitions = Xenophile.definitions(origin, Xenophile.locusOf(origin))

      val members = allDefinitions(owner).or:
        halt(m"the foreign type $owner is not defined")

      val prototype = members(function).or:
        halt(m"the foreign type $owner has no member $function")

      val module = prototype.module.or:
        halt(m"$owner.$function is not addressable as a WIT import (it has no module id)")

      // The module in which a named WIT type is defined: for a resource, taken from its methods;
      // for other named types (variants, records), the referencing function's own module — WASI
      // types are used within the interface that declares them.
      def definingModule(name: Text): Optional[Text] =
        allDefinitions(name).let(_.values.head.let(_.module).or(Unset)).or(module)

      def facadeOf(name: Text): Symbol.Class =
        facadeClass(definingModule(name).or(halt(m"$name has no defining module")), name)

      // The requested result type determines both the WIT carrier the import returns (told to
      // `witImportCall` as `classOf[Carrier]`) and how that carrier is decoded. The derivation is
      // driven by the WIT result type, recursing structurally so that wrapped shapes compose (the
      // WASI HTTP response flow yields e.g. `option<result<result<incoming-response,
      // error-code>>>`):
      //
      //  - -  A WIT `result<…>` crosses as a `scala.scalajs.wit.Result` and is checked: an `Err`
      //    raises an exception; an `Ok` becomes `()` or its recursively-decoded payload.
      //  - -  A WIT `option<T>` (read as `T | none`) crosses as a `java.util.Optional` and becomes
      //    `Unset` or its recursively-decoded payload.
      //  - -  A named WIT type requested as a `Wasm.Handle of topic` is a resource: its carrier is
      //    the resource's facade class, and the raw handle is wrapped in a `Wasm.Handle`.
      //  - -  A WIT `tuple<…>` (or a record, which shares its ABI) crosses as the scala-wasm
      //    `TupleN` of its recursively-derived element carriers and becomes the corresponding Scala
      //    tuple; a `list<T>` crosses as an `Array` of `T`'s carrier and becomes a `List`. The
      //    scala-wasm class names are resolved here, downstream, so they never appear in this
      //    module's own compilation.
      //  - -  Anything else is a leaf, derived from the requested Scala type's codec
      //    (`deriveResult`).
      val optionClass = required("java.util.Optional")

      // The payload type of an `option`, whichever way the dialect rendered it.
      def optionPayload(witType: Foreign.Type): Optional[Foreign.Type] = witType match
        case Foreign.Type.Union(proscenium.List(inner, Foreign.Type.Named(none)))
          if none == "none" =>
          inner

        case Foreign.Type.Applied(constructor, proscenium.List(inner))
          if constructor == "option" =>
          inner

        case _ =>
          Unset

      // The mandatory part of an `Optional[T]` (a plain `Unset | T` union).
      def scalaPayload(scala: Type): Optional[Type] = scala.dealias match
        case Type.Union(left, right) if left =:= Type[Unset]  => right
        case Type.Union(left, right) if right =:= Type[Unset] => left
        case _                                                => Unset

      def isHandle(scala: Type): Boolean = scala.dealias match
        case Type.Refinement(base, "Topic", _) => base =:= Type[Wasm.Handle]
        case _                                 => false

      def isCase(scala: Type): Boolean = scala.dealias match
        case Type.Refinement(base, "Topic", _) => base =:= Type[Wasm.Case]
        case _                                 => false

      // Whether a type's own definition, unseen through any alias, is a given class.
      def defined(tpe: Type, symbol: Symbol): Boolean = tpe.symbol.lay(false)(_ == symbol)

      def isTuple(scala: Type, arity: Int): Boolean = scala.dealias match
        case Type.Applied(tuple, arguments*) =>
          val tupleClass = Symbol.Class.named(t"scala.Tuple$arity")
          arguments.size == arity && tupleClass.lay(false)(defined(tuple, _))

        case _ =>
          false

      // The element WIT types of a `tuple<…>` parameter (a WIT record, whose ABI it shares, may be
      // declared as its structural tuple), or `Unset` for any other parameter shape.
      // A stdlib `List`, because the caller discriminates the result with the type pattern
      // `case elements: List[Foreign.Type]`: the opaque `List` erases to the same class, so a type
      // test could not tell it from `Unset`'s alternative.
      def parameterTuple(parameter: Foreign.Type): Optional[List[Foreign.Type]] = parameter match
        case Foreign.Type.Applied(constructor, elements) if constructor == "tuple" =>
          elements.stdlib

        case _ => Unset

      val listClass = required("scala.collection.immutable.List")

      // The opaque `proscenium.List` is not a standard-library list, and its type does not dealias
      // outside its defining module, so match its symbol too.
      val opaqueList: Optional[Symbol] = Type[proscenium.List[Any]] match
        case Type.Applied(list, _*) => list.symbol
        case tpe                    => tpe.symbol

      def isList(scala: Type): Boolean = scala.dealias match
        case Type.Applied(list, _) =>
          defined(list, listClass) || opaqueList.lay(false)(defined(list, _))

        case _ => false

      def handleDecode(name: Text, scala: Type): (Type, Term -> Term) =
        val facade = facadeOf(name)

        val decode: Term -> Term = call =>
          val handle: Term = '{new Wasm.Handle($call)}
          cast(handle, scala)

        (facade.tpe, decode)

      def decodeFor(witType: Foreign.Type, scala: Type): (Type, Term -> Term) =
        witType match
          case Foreign.Type.Applied(constructor, arguments) if constructor == "result" =>
            val resultClass = required("scala.scalajs.wit.Result")
            val okType = Type.Applied(required("scala.scalajs.wit.Ok").tpe, Type.Bounds())

            def isOk(outcome: Term): Term of Boolean =
              Term.TypeApply(outcome.select("isInstanceOf"), okType).narrow[Boolean]

            val errType = Type.Applied(required("scala.scalajs.wit.Err").tpe, Type.Bounds())
            def payload(outcome: Term, tpe: Type): Term = cast(outcome, tpe).select("value")

            // An `Err` raises a `Wasm.Error` carrying the error value (e.g. an `error-code` case),
            // so callers can recover which failure occurred (`Wasm.Error.name`) and translate it.
            // The `canThrowAny` import supplies the `CanThrow` capability a checked `throw` needs
            // in the expansion.
            def raiseError(outcome: Term): Term of Nothing =
              '{  import _root_.scala.unsafeExceptions.canThrowAny
                  throw new Wasm.Error(${payload(outcome, errType)})  }

            val decode: Term -> Term =
              if scala =:= Type[Unit] then call =>
                '{  val outcome = $call
                    if !${isOk('outcome)} then ${raiseError('outcome)}  }
              else
                // A positional read at the arity `result<…>` fixes.
                val (_, payloadDecode) = decodeFor(arguments.stdlib.head, scala)

                call =>
                  '{  val outcome = $call

                      if ${isOk('outcome)} then ${payloadDecode(payload('outcome, okType))}
                      else ${raiseError('outcome)}  }

            (resultClass.tpe, decode)

          // A `tuple<…>` (or a record, whose ABI it shares) with the matching Scala tuple type:
          // element-wise recursion, carried as the scala-wasm `TupleN` of the element carriers.
          case Foreign.Type.Applied(constructor, elements)
          if constructor == "tuple" && isTuple(scala, elements.size) =>
            val fields = proscenium.List.iterator(scala.dealias.arguments).toList
            // Macro-time only: mapping with a lambda would let the decoders' minted quote
            // capabilities leak into the closure's capture set, so the traversal is an
            // explicit loop with each pair laundered (macro-under-cc precedent,
            // rep/DECISIONS.md).
            val derivedBuffer = List.newBuilder[(Type, Term -> Term)]

            elements.zip(fields).each: (element, field) =>
              val (carrier, decode) = decodeFor(element, field)
              derivedBuffer += ((carrier, decode))

            val derived = derivedBuffer.result()
            val carriers = derived.map(_(0))
            val arity = elements.size

            val tupleCarrier =
              Type.Applied(required(t"scala.scalajs.wit.Tuple$arity").tpe, carriers*)

            val scalaTuple = Symbol.Module.named(t"scala.Tuple$arity").or:
              halt(m"there is no tuple of $arity elements")

            val decode: Term -> Term = call =>
              val carried = cast(call, tupleCarrier)

              // Explicit loop like `derived` above (macro-under-cc precedent).
              val decodedBuffer = List.newBuilder[Term]

              val indexed = derived.zipWithIndex.iterator

              while indexed.hasNext do
                val (derivation, index) = indexed.next()
                decodedBuffer += derivation(1)(carried.select(t"_${index + 1}"))

              val decoded = decodedBuffer.result()

              Term.Apply(Term.TypeApply(scalaTuple.ref.select("apply"), fields*), decoded*)

            (tupleCarrier, decode)

          // A `list<T>` with a Scala `List[T]`: carried as an `Array` of `T`'s carrier, decoded
          // element-wise (reflectively, since the element carrier may not be nameable here).
          case Foreign.Type.Applied(constructor, proscenium.List(element))
          if constructor == "list" && isList(scala) =>
            val elementType = proscenium.List.iterator(scala.dealias.arguments).next()
            val (elementCarrier, elementDecode) = decodeFor(element, elementType)
            val arrayCarrier = Type.Applied(required("scala.Array").tpe, elementCarrier)

            val decode: Term -> Term = call =>
              val mapper = Term.lambda(("element", Type[Any]))(elementType)(elementDecode(_))
              val elements = '{Universal.cast[_root_.scala.Array[Any]]($call)}

              val wrapped: Term =
                '{_root_.scala.collection.immutable.ArraySeq.unsafeWrapArray($elements)}

              val mapped: Term = wrapped.call("map", elementType)(mapper)

              // A `proscenium.List` is made of its own cells, so it is built from the elements; a
              // standard-library list is what `toList` gives. Either is then cast to the target
              // type, which the checked `narrow[result]` expects.
              val proscenic: Boolean = scala.dealias match
                case Type.Applied(list, _) => opaqueList.lay(false)(defined(list, _))
                case _                     => false

              val list: Term =
                if proscenic then
                  val sequence: Term =
                    '{Universal.cast[_root_.scala.collection.immutable.Seq[Any]]($mapped)}

                  val typed = sequence.narrow[_root_.scala.collection.immutable.Seq[Any]]
                  '{proscenium.List.from[Any]($typed)}
                else
                  mapped.select("toList")

              cast(list, scala)

            (arrayCarrier, decode)

          case _ =>
            // A def, not a closure: the alternative is shared by two absence paths below, and a
            // tuple-resulted lambda here trips capture checking's freshness in the macro context.
            def opaque(): (Type, Term -> Term) = witType match
              case Foreign.Type.Named(name) if isHandle(scala) =>
                handleDecode(name, scala)

              // A variant (or enum) result requested as a `Wasm.Case of topic`: the facade case
              // object arrives, and its lower-kebab-case name is recovered at runtime.
              // Payload-carrying cases lose their payload.
              case Foreign.Type.Named(name) if isCase(scala) =>
                val facade = facadeOf(name)

                val decode: Term -> Term = call =>
                  val witCase: Term = '{new Wasm.Case(Wasm.Case.caseName($call))}
                  cast(witCase, scala)

                (facade.tpe, decode)

              // A genuinely void function (`block: func()`): nothing to check or decode.
              case Foreign.Type.Named(name) if name == "unit" && scala =:= Type[Unit] =>
                val decode: Term -> Term = call => '{val _ = $call}
                (Type[Unit], decode)

              case _ =>
                if scala =:= Type[Unit]
                then halt(m"`invoke[Unit]` requires a WIT `result<…>` or void function")
                else scala.absolve match
                  case '[scala] => deriveResult[scala]

            optionPayload(witType).absolve match
              case Unset => opaque()

              case payloadWit: Foreign.Type =>
                scalaPayload(scala).lay(opaque()): payloadScala =>
                  val (innerCarrier, innerDecode) = decodeFor(payloadWit, payloadScala)

                  // `java.util.Optional` is nameable here, so ordinary quotes suffice; an absent
                  // value becomes `Unset`.
                  val decode: Term -> Term = call =>
                    '{  val option = Universal.cast[java.util.Optional[Any]]($call)
                        if option.isPresent then ${innerDecode('{option.get})} else Unset  }

                  (Type.Applied(optionClass.tpe, innerCarrier), decode)

      val (carrier, decode) = decodeFor(prototype.result, Type[result].dealias)

      // Emit `<decode>(witImportCall(module, function, classOf[Carrier]))`. The import call is
      // built by looking up `witImportCall` in the *downstream* classpath (the scala-wasm library),
      // so this macro needs no dependency on it.
      val witImportCall = marker("witImportCall")

      // A raw class literal (not a quoted `classOf[T]`, which arrives at the backend wrapped in
      // adaptation nodes that its literal-`classOf` check rejects).
      val classOfCarrier = Term.classOf(carrier)

      // The WIT result type as a structured descriptor, straight from the `.wit` definition, so the
      // backend has the full shape (e.g. `list<tuple<string, string>>`) that `classOf` cannot
      // carry: `classOf` erases nested type arguments, collapsing a `tuple<string, string>` to a
      // fieldless tuple. The descriptor is a tree of calls to the `wit*` markers in
      // `scala.scalajs.wit` (resolved here, downstream, like `witImportCall` itself), which the
      // backend deconstructs by symbol; `classOf` still supplies the (erasure-safe) IR result type.
      val primitives =
        Set("bool", "u8", "u16", "u32", "u64", "s8", "s16", "s32", "s64", "f32", "f64", "char",
            "string")

      def descriptor(witType: Foreign.Type): Term = witType match
        case Foreign.Type.Named(name) if name == "unit" || name == "_" =>
          marker("witUnit")

        case Foreign.Type.Named(name) if primitives.has(name) =>
          Term.Apply(marker("witPrim"), Term(name))

        // A non-primitive name is a WIT resource, variant, record, flags or enum, conveyed by its
        // facade class, from which the backend derives the WIT type (via the class's annotations).
        case Foreign.Type.Named(name) =>
          Term.Apply(marker("witNamed"), Term.classOf(facadeOf(name).tpe))

        case Foreign.Type.Union(proscenium.List(inner, Foreign.Type.Named(none)))
          if none == "none" =>
          Term.Apply(marker("witOption"), descriptor(inner))

        case Foreign.Type.Applied(constructor, arguments) =>
          // One documented stdlib view for the whole group: every read below is positional at an
          // arity the WIT type constructor fixes.
          val args = arguments.stdlib

          constructor match
            case "list" =>
              Term.Apply(marker("witList"), descriptor(args.head))

            case "option" =>
              Term.Apply(marker("witOption"), descriptor(args.head))

            // The argument is a repeated one, of the tree-level repeated type
            // (`scala.<repeated>[Any]` — not `Seq[Any]`, which reads as a single sequence value and
            // gets re-wrapped as one vararg element).
            case "tuple" =>
              val elements = args.map(descriptor).to(proscenium.List)
              Term.Apply(marker("witTuple"), Term.variadic(Type[Any], elements))

            case "result" =>
              def arm(tpe: Foreign.Type): Term = tpe match
                case Foreign.Type.Named(name) if name == "_" => marker("witUnit")
                case other                                   => descriptor(other)

              Term.Apply(marker("witResult"), arm(args.head), arm(args(1)))

            case other =>
              halt(m"the WIT type constructor $other cannot cross a WIT boundary yet")

        case other =>
          halt(m"the WIT type ${other.text} cannot cross a WIT boundary yet")

      // A resource method is imported under its Component Model name, `[method]resource.function`,
      // and takes the resource's handle — the underlying value of the `Wasm.Handle` receiver — as
      // its first (borrow) parameter. A constructor or static function is addressed through the
      // resource (`[constructor]resource`, `[static]resource.function`) but takes no receiver.
      val importName: Text = prototype.resource.lay(function): resource =>
        if prototype.static then
          if function == "constructor" then t"[constructor]$resource"
          else t"[static]$resource.$function"
        else
          t"[method]$resource.$function"

      val receiverPair: List[Term] = prototype.resource.lay(List[Term]()): resource =>
        if prototype.static then List() else
          val facade = facadeOf(resource)

          // The receiver's handle is recovered at runtime from the `Foreign` value's expression — a
          // converted `Wasm.Handle` is an `Expression.Literal` wrapping it — so the receiver may be
          // a bound `val`, not only an inline chain.
          val handle: Term =
            '{  ${receiverNode.narrow[Foreign.Expression]} match
                  case Foreign.Expression.Literal(handle: Wasm.Handle) =>
                    handle.value

                  case _ =>
                    throw new RuntimeException("not a WIT resource handle")  }

          List(Term.classOf(facade.tpe), handle)

      // Each declared argument crosses the boundary through its `Encodable in Wasm` codec, passed
      // as a `(witParam(classOf[Carrier], <descriptor>), encoded)` pair: the carrier class gives
      // the IR-level type the argument is lowered as, and the structured descriptor the exact WIT
      // type (which `classOf` alone erases, e.g. `option<string>`'s payload). An `Optional[T]`
      // argument (WIT `option<T>`) crosses as a `java.util.Optional` of `T`'s carrier. A stdlib
      // view: the list is zipped against `argumentTerms` in the same shape below.
      val parameterTypes = prototype.parameters.let(_.stdlib).or(Nil)

      val arity = parameterTypes.length

      if arity != argumentTerms.length then
        halt(m"$owner.$function takes $arity parameters, not ${argumentTerms.length}")

      // A facade child's WIT case name: its lower-kebab-case simple name (`DnsTimeout` matches
      // `dns-timeout`). Case objects loaded from Scala 2 classfiles (rather than Tasty) report
      // their module-class name, with a trailing `$` to strip.
      def caseNameOf(child: Symbol): Text = child.name.stdlib.stripSuffix("$").uncamel.kebab

      // A payload-less `variant` case argument (a `Wasm.Case of topic`): the facade case object,
      // selected by name at runtime from the sealed facade trait's children.
      def caseArgument(topic: Text, value: Term): (Type, Term) =
        val facade = facadeOf(topic)
        val selector: Term = '{Universal.cast[Wasm.Case]($value).name}

        val named: List[Term.Case] = cases(facade).flatMap:
          case child @ Symbol.Module(module) =>
            List(Term.Case(Pattern.Value(Term(caseNameOf(child))), module.ref))

          case _ =>
            List()

        val missing =
          Term.Case
            ( Pattern.Wildcard(),
              '{throw new RuntimeException("not a case of " + ${Term(topic)})} )

        (facade.tpe, Term.Match(selector, (named :+ missing).to(proscenium.List)))

      // The base class a (possibly multiply-)refined type refines, and the constant string /
      // aliased type a named refinement member is set to — used to read `Wasm.Variant`'s
      // `Topic`/`Case`/ `Payload` phantom members regardless of the order the compiler nests them.
      // `.dealias` at each step because the phantom members are carried through `of` — a type alias
      // (`X of topic` = `of[X, topic]` = `X { type Topic = topic }`) — so a `Wasm.Variant` argument
      // reads as `of[Wasm.Variant[payload], topic] { type Case = … }`, whose base and `Topic`
      // member are hidden inside the unexpanded `of` until dealiased.
      def refinementBase(tpe: Type): Type = tpe.dealias match
        case Type.Refinement(parent, _, _) => refinementBase(parent)
        case other                         => other

      def refinedString(tpe: Type, name: Text): Optional[Text] = tpe.dealias match
        case Type.Refinement(_, `name`, Type.Constant(text: String)) => text
        case Type.Refinement(parent, _, _)                           => refinedString(parent, name)
        case _                                                       => Unset

      val witVariantClass = required("xenophile.Wasm.Variant")
      val witRecordAnnotation = required("scala.scalajs.wit.annotation.WitRecord")

      def record(symbol: Symbol): Boolean =
        proscenium.List.iterator(symbol.annotations).exists: annotation =>
          defined(annotation.tpe, witRecordAnnotation)

      // Constructs a scala-wasm facade value of WIT type `target` from a Scala `value`, recursing
      // structurally: a scala-wasm `TupleN` and a `@WitRecord` class are each built element-wise
      // via their companion `apply` (a record shares the tuple ABI, so its fields map to the Scala
      // tuple's positionally); a leaf is encoded through its `Encodable in Wasm` codec, whose
      // carrier is the facade field's type (the `scala.scalajs.wit.unsigned` types are aliases of
      // the boxed primitives). The facade classes are resolved here, downstream, so they never
      // appear in this module's own compilation.
      def buildFacade(target: Type, value: Term): Term = target.symbol match
        case Symbol.Class(symbol)
            if Primitive.startsWith(symbol.fullName, "scala.scalajs.wit.Tuple") =>

          val elements = proscenium.List.iterator(target.arguments).toList
          val applier = companion(symbol).ref.select("apply")

          val built = elements.zipWithIndex.map: (element, index) =>
            buildFacade(element, value.select(t"_${index + 1}"))

          Term.Apply(Term.TypeApply(applier, elements*), built*)

        case Symbol.Class(symbol) if record(symbol) =>
          // Constructor-parameter order, not that of the class's fields (which does not preserve
          // it), so the record's fields line up with the Scala tuple's positions and the companion
          // `apply`.
          val parameters =
            proscenium.List.iterator(symbol.constructor.parameters)
            . flatMap(proscenium.List.iterator(_)).toList

          val built = parameters.zipWithIndex.map: (parameter, index) =>
            val field = symbol.value(parameter.name).or:
              halt(m"the record ${symbol.name} has no field ${parameter.name}")

            buildFacade(target.memberType(field), value.select(t"_${index + 1}"))

          Term.Apply(companion(symbol).ref.select("apply"), built*)

        case _ =>
          value.tpe.widen.dealias.absolve match
            case '[leaf] =>
              val encodable = Term.summon[leaf is Encodable in Wasm].or:
                halt(m"no `Encodable in Wasm` to build a WIT payload of ${value.tpe.show}")

              // `Wasm#value` is `Any`; cast it to the facade field's carrier type (`target`) so it
              // conforms to the record/tuple `apply`'s parameter.
              val encoded: Term = '{$encodable.encoded(${value.narrow[leaf]}).value}
              cast(encoded, target)

      // A payload-carrying `variant` case argument (a `Wasm.Variant`): the facade case class named
      // by `caseName` (fixed at compile time, so no runtime dispatch), constructed with its record/
      // tuple/primitive payload built from the `Wasm.Variant`'s payload — cast back to the Scala
      // type `payloadType` the phantom `Payload` carried — and encoded element-wise.
      def variantArgument(topic: Text, caseName: Text, payloadType: Type, value: Term)
      :   (Type, Term) =

        val facade = facadeOf(topic)

        val child = cases(facade).find(caseNameOf(_) == caseName).getOrElse:
          halt(m"the variant $topic has no case $caseName")

        // The payload is the case class's one field, which is its constructor's one parameter.
        val (caseClass, valueField) = child match
          case Symbol.Class(caseClass) =>
            val parameters = proscenium.List.iterator(caseClass.constructor.parameters)
            val first = parameters.flatMap(proscenium.List.iterator(_)).nextOption()

            val field = first.flatMap { first => caseClass.value(first.name).option }.getOrElse:
              halt(m"the variant case $topic.$caseName carries no payload")

            (caseClass, field)

          case _ =>
            halt(m"the variant case $topic.$caseName carries no payload")

        val caseValueType = caseClass.tpe.memberType(valueField)
        val payload: Term = '{Universal.cast[Wasm.Variant[Any]]($value).payload}
        val built = buildFacade(caseValueType, cast(payload, payloadType))
        (facade.tpe, Term.Apply(companion(caseClass).ref.select("apply"), built))

      def encodedArgument(value: Term, parameter: Foreign.Type): (Type, Term) =
        // The non-tuple encodings, by the argument's Scala type.
        def nonTuple(valueType: Type): (Type, Term, Boolean) = valueType match
          // A statically-absent argument (a bare `Unset` against an `option<T>` parameter, e.g. the
          // `option<request-options>` of `wasi:http`'s `handle`) needs no payload codec at all.
          case tpe if tpe =:= Type[Unset] =>
            val empty: Term = '{java.util.Optional.empty[Any]().nn}
            (optionClass.tpe, empty, true)

          // A resource argument (a `Wasm.Handle of topic`, e.g. the `fields` passed to
          // `outgoing-request`'s constructor) crosses as its facade class, unwrapped to the raw
          // handle.
          case Type.Refinement(base, "Topic", Type.Constant(topic: String))
          if base =:= Type[Wasm.Handle] =>
            val encoded: Term = '{Universal.cast[Wasm.Handle]($value).value}
            (facadeOf(topic).tpe, encoded, false)

          case Type.Refinement(base, "Topic", Type.Constant(topic: String))
          if base =:= Type[Wasm.Case] =>
            val (carrier, encoded) = caseArgument(topic, value)
            (carrier, encoded, false)

          // A payload-carrying `variant` case argument (a `Wasm.Variant`, e.g. the
          // `ip-socket-address`
          // passed to `start-connect`): read its `Topic`/`Case` phantom members and payload type
          // argument, and build the named facade case around its payload.
          case tpe if defined(refinementBase(tpe), witVariantClass) =>
            val topic = refinedString(tpe, "Topic").or(halt(m"Wasm.Variant has no Topic"))
            val caseName = refinedString(tpe, "Case").or(halt(m"Wasm.Variant has no Case"))
            val payloadType = proscenium.List.iterator(refinementBase(tpe).arguments).next()
            val (carrier, encoded) = variantArgument(topic, caseName, payloadType, value)
            (carrier, encoded, false)

          case Type.Union(left, right) if left =:= Type[Unset] || right =:= Type[Unset] =>
            val inner0 = if left =:= Type[Unset] then right else left

            inner0.absolve match
              case '[inner] =>
                val encodable = Term.summon[inner is Encodable in Wasm].or:
                  halt(m"no way to pass a ${inner0.show} across a WIT boundary")

                val optional = value.narrow[Optional[inner]]

                // `match`, not `let`/`lay`: `Optional`'s inline combinators crash `pickleQuotes`
                // inside staged code.
                val encoded: Term =
                  '{  $optional match
                        case Unset => java.util.Optional.empty[Any]().nn

                        case value =>
                          java.util.Optional.of
                            ($encodable.encoded(Universal.cast[inner](value)).value)

                          . nn  }

                (Type.Applied(optionClass.tpe, carrierType(encodable)), encoded, true)

          case other => other.absolve match
            case '[argument] =>
              val encodable = Term.summon[argument is Encodable in Wasm].or:
                halt(m"no way to pass a ${other.show} across a WIT boundary")

              val encoded: Term = '{$encodable.encoded(${value.narrow[argument]}).value}
              (carrierType(encodable), encoded, false)

        val (carrier, encoded, alreadyOption) = parameterTuple(parameter) match
          // A `tuple<…>` (or a record, whose ABI it shares) parameter with a matching Scala tuple:
          // element-wise recursion, constructed as the scala-wasm `TupleN` of the element carriers
          // — the mirror of the decode path. Nested tuples, `option<T>` and `Wasm.Case` elements
          // are handled by the per-element recursion into `encodedArgument`.
          case elements: List[Foreign.Type @unchecked]
            if isTuple(value.tpe.widen.dealias, elements.length) =>
            // Explicit loop, not a mapping lambda: minted quote capabilities must not leak into a
            // closure's capture set (macro-under-cc precedent, rep/DECISIONS.md).
            val encodedBuffer = List.newBuilder[(Type, Term)]
            val indexed = elements.iterator.zipWithIndex

            while indexed.hasNext do
              val (element, index) = indexed.next()
              encodedBuffer += encodedArgument(value.select(t"_${index + 1}"), element)

            val encodedElements = encodedBuffer.result()
            val carriers = encodedElements.map(_(0))
            val tupleClass = required(t"scala.scalajs.wit.Tuple${elements.length}")
            val applier = Term.TypeApply(companion(tupleClass).ref.select("apply"), carriers*)
            val constructed: Term = Term.Apply(applier, encodedElements.map(_(1))*)

            (Type.Applied(tupleClass.tpe, carriers*): Type, constructed, false)

          case _ =>
            nonTuple(value.tpe.widen.dealias)

        // A plain (always-present) value against an `option<T>` parameter crosses as a present
        // `java.util.Optional`, and one against a `result<T, E>` parameter as an `Ok` (used by
        // `wasi:http`'s `response-outparam.set`), matching the parameter's descriptor.
        if optionPayload(parameter).present && !alreadyOption then
          val wrapped: Term = '{java.util.Optional.of($encoded).nn}
          (Type.Applied(optionClass.tpe, carrier), wrapped)
        else
          parameter match
            case Foreign.Type.Applied(constructor, _) if constructor == "result" =>
              val ok = Type.Applied(required("scala.scalajs.wit.Ok").tpe, Type[Any])
              (required("scala.scalajs.wit.Result").tpe, Term.construct(ok, encoded))

            case _ =>
              (carrier, encoded)

      val argumentPairs: List[Term] =
        argumentTerms.to(sci.List).zip(parameterTypes).flatMap: (argument, parameter) =>
          val (carrierType, encoded) =
            encodedArgument(Xenophile.convertedValue(argument), parameter)

          val slot =
            Term.Apply(marker("witParam"), Term.classOf(carrierType), descriptor(parameter))

          List(slot, encoded)

      // The `sigAndArgs` argument is a repeated one, as a `tuple`'s descriptors are.
      val operands =
        List[Term](classOfCarrier, descriptor(prototype.result)) ++ receiverPair ++ argumentPairs

      val varargs = Term.variadic(Type[Any], operands.to(proscenium.List))

      decode(Term.Apply(witImportCall, Term(module), Term(importName), varargs))
      . narrow[result]

    // A method of `scala.scalajs.wit`, the scala-wasm library's package, as the term which refers
    // to it: `witImportCall`, and the `wit*` markers its descriptors are made of.
    private def marker(name: Text)(using Quotes): Term =
      val method = Symbol.Method.named(t"scala.scalajs.wit.$name").or:
        halt(m"scala.scalajs.wit.$name is not on the classpath")

      method.ref

    // Releases a WIT resource: emits the `[resource-drop]<resource>` Component Model import for the
    // handle's resource type, passing the handle as its only parameter.
    def dispose(self: Term of (? <: Wasm.Handle)): Macro[Unit] =
      val topic: Text = self.tpe.widen.dealias match
        case Type.Refinement(_, "Topic", Type.Constant(name: String)) => name

        case _ =>
          halt(m"the handle does not have a known WIT resource type")

      val origin = Type[Wit]
      val definitions = Xenophile.definitions(origin, Xenophile.locusOf(origin))

      val module = definitions(topic).let(_.values.head.let(_.module).or(Unset)).or:
        halt(m"the WIT resource $topic has no known module")

      val facade = facadeClass(module, topic)

      val operands =
        proscenium.List[Term]
          ( Term.classOf(Type[Unit]),
            marker("witUnit"),
            Term.classOf(facade.tpe),
            self.select("value") )

      val call =
        Term.Apply
          ( marker("witImportCall"),
            Term(module),
            Term(s"[resource-drop]$topic"),
            Term.variadic(Type[Any], operands) )

      '{  $call
          ()  }

    // The facade class representing a named WIT type on the downstream classpath, following
    // scala-wasm's layout: module `wasi:io/streams@0.2.0` and name `output-stream` give
    // `scala.scalajs.wasi.io.streams.OutputStream` (kebab-case package path → snake_case, type
    // name → UpperCamelCase).
    private def facadeClass(definedIn: Text, name: Text)(using Quotes): Symbol.Class =
      def camel(part: String): String =
        if Primitive.isEmpty(part)
        then part
        else Primitive.toUpperCase(Primitive.substring(part, 0, 1)) + Primitive.substring(part, 1)

      val base = Primitive.split(definedIn, "@").head.nn
      val namespace = Primitive.split(base, ":").head.nn

      val path =
        Primitive.replace(Primitive.replace(Primitive.split(base, ":").last.nn, "/", "."), "-", "_")

      val parts = Primitive.split(name, "-")
      val className = TextBuilder()
      var index = 0

      while index < parts.length do
        className.append(camel(parts(index).nn))
        index += 1

      required(s"scala.scalajs.$namespace.$path.${className()}")

    // The WIT carrier a leaf result type crosses the boundary as, paired with a function decoding
    // that carrier (an `Any`, the erased `witImportCall` result) back to the result, using its
    // `Decodable in Wasm` codec. Structured shapes (tuples, lists, options, results, resources) are
    // derived recursively — and WIT-driven — by `decodeFor` in `invoke`; this is its base case.
    private def deriveResult[result: Lucid](using Quotes): (Type, Term -> Term) =
      val decodable = Term.summon[result is Decodable in Wasm].or:
        halt(m"no way to read a ${Type[result].show} from a WIT boundary")

      // Ascribed: the call's own type is `codec.Self`, a member of the codec's path, which the
      // check of a macro's expansion does not take for the result type it is an alias of.
      val decode: Term -> Term = call => '{Universal.cast[result]($decodable.decoded(Wasm($call)))}
      (carrierType(decodable), decode)

    // The `Carrier` type of a summoned `Encodable`/`Decodable in Wasm` codec, read from the
    // `Carrier` refinement member of the codec's (precise) type.
    private def carrierType(codec: Term)(using Quotes): Type =
      def find(tpe: Type): Optional[Type] = tpe.dealias match
        case Type.Refinement(_, "Carrier", carrier) => carrier
        case Type.Refinement(parent, _, _)          => find(parent)
        case Type.Intersection(left, right)         => find(left).or(find(right))
        case _                                      => Unset

      find(codec.tpe.widen).or:
        halt(m"the WIT codec does not expose a `Carrier` type")

  def apply(value: Any): Wasm = new Wasm(value)

  extension (wasm: Wasm) def as[carrier]: carrier = Universal.cast[carrier](wasm.value)

  // Builds an `Encodable in Wasm` that also exposes the `Carrier` type the value is passed as.
  // The conversion is a pure function (`->`): the anonymous codec instance retains it, and a
  // capturing lambda would make the codec itself a capability, which `Encodable`'s pure self
  // type (rightly) forbids.
  private def enc[self, carrier0](lambda: self -> carrier0)
  :   (self is Encodable in Wasm) { type Carrier = carrier0 } =

    new Encodable:
      type Self = self
      type Form = Wasm
      type Carrier = carrier0
      def encoded(value: self): Wasm = Wasm(lambda(value))

  private def dec[self, carrier0](lambda: carrier0 -> self)
  :   (self is Decodable in Wasm) { type Carrier = carrier0 } =

    new Decodable:
      type Self = self
      type Form = Wasm
      type Carrier = carrier0
      type Locus = Text
      def decoded(value: Wasm): self = lambda(value.as[carrier0])

  given s8Encodable: ((S8 is Encodable in Wasm) { type Carrier = Byte }) = enc(_.byte)
  given s8Decodable: ((S8 is Decodable in Wasm) { type Carrier = Byte }) = dec(_.bits.s8)
  given s16Encodable: ((S16 is Encodable in Wasm) { type Carrier = Short }) = enc(_.short)
  given s16Decodable: ((S16 is Decodable in Wasm) { type Carrier = Short }) = dec(_.bits.s16)
  given s32Encodable: ((S32 is Encodable in Wasm) { type Carrier = Int }) = enc(_.int)
  given s32Decodable: ((S32 is Decodable in Wasm) { type Carrier = Int }) = dec(_.bits.s32)
  given s64Encodable: ((S64 is Encodable in Wasm) { type Carrier = Long }) = enc(_.long)
  given s64Decodable: ((S64 is Decodable in Wasm) { type Carrier = Long }) = dec(_.bits.s64)
  given u8Encodable: ((U8 is Encodable in Wasm) { type Carrier = Byte }) = enc(_.byte)
  given u8Decodable: ((U8 is Decodable in Wasm) { type Carrier = Byte }) = dec(_.bits.u8)
  given u16Encodable: ((U16 is Encodable in Wasm) { type Carrier = Short }) = enc(_.bits.s16.short)
  given u16Decodable: ((U16 is Decodable in Wasm) { type Carrier = Short }) = dec(_.bits.u16)
  given u32Encodable: ((U32 is Encodable in Wasm) { type Carrier = Int }) = enc(_.bits.s32.int)
  given u32Decodable: ((U32 is Decodable in Wasm) { type Carrier = Int }) = dec(_.bits.u32)
  given u64Encodable: ((U64 is Encodable in Wasm) { type Carrier = Long }) = enc(_.bits.s64.long)
  given u64Decodable: ((U64 is Decodable in Wasm) { type Carrier = Long }) = dec(_.bits.u64)
  given boolEncodable: ((Boolean is Encodable in Wasm) { type Carrier = Boolean }) = enc(identity)
  given boolDecodable: ((Boolean is Decodable in Wasm) { type Carrier = Boolean }) = dec(identity)
  given charEncodable: ((Char is Encodable in Wasm) { type Carrier = Char }) = enc(identity)
  given charDecodable: ((Char is Decodable in Wasm) { type Carrier = Char }) = dec(identity)
  given textEncodable: ((Text is Encodable in Wasm) { type Carrier = String }) = enc: text => text
  given textDecodable: ((Text is Decodable in Wasm) { type Carrier = String }) = dec: text => text

  // The carrier is `Array[Byte]^{}` (which `Data` already is): its erasure is the same `byte[]`
  // the WIT bridge passes, and unlike a mutable `Array[Byte]` carrier it is pure under capture
  // checking, so the codec instances stay pure fields of this object.
  given dataEncodable: ((Data is Encodable in Wasm) { type Carrier = Array[Byte]^{} }) =
    enc[Data, Array[Byte]^{}](identity(_))

  given dataDecodable: ((Data is Decodable in Wasm) { type Carrier = Array[Byte]^{} }) =
    dec[Data, Array[Byte]^{}](identity(_))

  // WitError → Wasm.Error
  object Error:
    // The failing case's lower-kebab-case name (as a `Wasm.Case` would spell it), recovered from
    // the error value's class.
    private def nameOf(value: Any): Text =
      val simple = runtimeClass(value).getSimpleName.nn
      val stripped = if simple.ends("$") then simple.skip(1, Rtl) else simple
      stripped.uncamel.kebab

  // The `err` arm of a WIT `result<…>`, raised by `invoke`'s decoder. The error value (e.g. a case
  // of `wasi:filesystem`'s `error-code`) is held untyped, so this module never names its
  // (Wasm-only) class; `name` recovers which case it is — the case's lower-kebab-case name, as a
  // `Wasm.Case` would spell it — so callers can translate failures into their own error vocabulary.
  // Raised from generated code, where no `Diagnostics` can be summoned, so it supplies its own.
  case class Error(value: Any)
  extends fulminate.Error(m"the WIT import returned the error ${Error.nameOf(value)}")
    ( using errorDiagnostics.emptyDiagnostics ):

    def name: Text = Error.nameOf(value)

  // WitCase → Wasm.Case
  // A payload-less case of a WIT `variant` (or `enum`), named by its lower-kebab-case Scala-side
  // name (e.g. `get` or `dns-timeout`), for passing as an argument to a WIT function — such as the
  // `method` taken by `wasi:http`'s `outgoing-request.set-method`. The phantom `Topic` records the
  // variant type, so the value converts (via the `Interoperable` instance below) into an argument
  // of that foreign type; `invoke` selects the corresponding facade case object at runtime.
  object Case:
    def apply[topic <: Label](name: Text): Case of topic =
      Universal.cast[Case of topic](new Case(name))

    // The case's lower-kebab-case name, recovered from a facade case object's class (the same
    // spelling `apply` accepts, and the same derivation as `Wasm.Error.name`).
    def caseName(value: Any): Text =
      val simple = runtimeClass(value).getSimpleName.nn
      val stripped = if simple.ends("$") then simple.skip(1, Rtl) else simple
      stripped.uncamel.kebab

    given interoperable: [topic <: Label]
    =>  ( (Case of topic) is Interoperable in Wit of topic ) =
      Interoperable()

  final class Case(val name: Text) extends Topical

  // WitHandle → Wasm.Handle
  // An opaque handle to a WIT resource — a stateful foreign value such as an output stream or file
  // descriptor — obtained by `invoke`ing a resource-returning WIT function. The underlying value (a
  // `@WitResourceImport` facade instance, only meaningful in Wasm-compiled code) is held untyped,
  // so this module never names it; the phantom `Topic` records the WIT resource type, so the handle
  // can be navigated like any other foreign value (via the `Interoperable` instance below) to
  // invoke the resource's methods, and eventually `dispose()`d.
  object Handle:
    given interoperable: [topic <: Label]
    =>  ( (Handle of topic) is Interoperable in Wit of topic ) =
      Interoperable()

  final class Handle(val value: Any) extends Topical

  // WitVariant → Wasm.Variant
  // A payload-carrying case of a WIT `variant`, for passing as an argument to a WIT function — such
  // as the `ip-socket-address` (an `ipv4`/`ipv6` case wrapping a socket-address record) taken by
  // `wasi:sockets`'s `start-connect`. The phantom `Topic` records the variant type and `Case` the
  // selected case (both lower-kebab-case names, given as literal type arguments), while `Payload`
  // preserves the argument's Scala type so `invoke` can encode it; the case must be a compile-time
  // literal because the payload type differs per case, so the facade case is built with no runtime
  // dispatch. `Wasm.Case` is the payload-less counterpart.
  //
  // Written `Variant["ip-socket-address", "ipv4"](payload)`: the topic and case are explicit type
  // arguments, the payload is inferred. At the downstream Wasm-link site `invoke` resolves the
  // variant's facade, selects the named case, and constructs it — building any nested record/tuple
  // payload from `payload` element-wise.
  object Variant:
    transparent inline def apply[topic <: Label, name <: Label]: Applier[topic, name] =
      Applier()

    // The topic and case are fixed by the type arguments above; this second application infers the
    // payload's Scala type (which a single explicit type-argument list could not do alongside
    // them). `invoke` reads the payload type from the `Variant`'s type argument and the topic and
    // case from its phantom `Topic`/`Case` members.
    class Applier[topic <: Label, name <: Label]():
      transparent inline def apply[payload](payload: payload)
      :   (Variant[payload] of topic) { type Case = name } =

        Universal.cast[(Variant[payload] of topic) { type Case = name }](new Variant(payload))

    given interoperable: [topic <: Label, name <: Label, payload]
    =>  ( (Variant[payload] of topic) { type Case = name } is Interoperable in Wit of topic ) =
      Interoperable()

  final class Variant[payload](val payload: payload) extends Topical

  // TODO: `F32`/`F64` (need the `Float`/`Double`->`F32`/`F64` constructors) and a WIT `list<T>`
  // codec (crosses the boundary as an `Array` of the element carrier) are not yet provided.

// A value marshalled to the carrier type it crosses a WIT function boundary as.
final class Wasm(val value: Any)
