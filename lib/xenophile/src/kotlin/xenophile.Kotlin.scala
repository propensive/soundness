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

import java.lang.invoke as jli

import scala.jdk.CollectionConverters.*
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import kotlin.metadata.*
import kotlin.metadata.jvm.*
import murmuration.to
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import symbolism.*
import vacuous.*

// The Kotlin/JVM ecosystem: `Interoperable` markers associating Scala types with the Kotlin
// types `Kotlin.Dialect` resolves on demand from `@Metadata` in classfiles on the compile
// classpath. A nullable Kotlin type `T?` resolves as `T | "null"`, so `Optional` interop
// mirrors WIT's `option` (`T | "none"`) and TypeScript's `T | "undefined"`.
object Kotlin:
  // The terminal materializer for the Kotlin ecosystem: turns a fully-applied `Foreign`
  // navigation into a direct, statically-typed JVM call — no runtime reflection. The JVM owner,
  // method name and descriptor come from `Kotlin.Dialect`'s side-table (same module, so no
  // smuggling through the ecosystem-neutral `Prototype`); the method symbol is resolved from the
  // downstream compile classpath, so this module needs no dependency on the Kotlin libraries it
  // calls into. This v1 materializes calls to top-level (static) functions; instance receivers
  // and properties follow.
  object Invoke extends Materializer:
    import scala.collection.immutable.{List, Nil}

    def materialize[result: Lucid](self: Term of Foreign): Macro[result] =
      val (owner, function, _, argumentTerms) = Xenophile.navigation(self)

      val argumentValues = argumentTerms.to(List).map(Xenophile.convertedValue)

      // The parameter segment of a JVM method descriptor, split into one entry per parameter.
      def descriptorParameters(descriptor: Text): List[Text] =
        val inner = Primitive.substring(descriptor, 1, Primitive.indexOf(descriptor, ')'))
        var index = 0
        var result: List[Text] = Nil

        while index < inner.length do
          val start = index
          while Primitive.charAt(inner, index) == '[' do index += 1

          if Primitive.charAt(inner, index) == 'L'
          then index = Primitive.indexOf(inner, ';', index) + 1
          else index += 1

          result = Primitive.substring(inner, start, index) :: result

        result.reverse

      // Whether an argument's Scala type can satisfy a descriptor entry: primitives must match
      // exactly (so `Int` arguments select the `(III)I` overload, not `(JJJ)J`); reference
      // parameters accept any non-primitive argument, since the emission casts.
      def satisfies(argument: Type, parameter: Text): Boolean =
        parameter match
          case "I" => argument <:< Type[Int]
          case "J" => argument <:< Type[Long]
          case "Z" => argument <:< Type[Boolean]
          case "D" => argument <:< Type[Double]
          case "F" => argument <:< Type[Float]
          case "S" => argument <:< Type[Short]
          case "B" => argument <:< Type[Byte]
          case "C" => argument <:< Type[Char]
          case _   => !(argument <:< Type[AnyVal])

      val members: proscenium.List[Kotlin.Dialect.JvmMember] =
        Kotlin.Dialect.members(owner, function).filter: member =>
          val shapes = argumentValues.map(_.tpe.widen).zip(descriptorParameters(member.descriptor))
          member.arity == argumentTerms.length && shapes.forall(satisfies)

      // `prim`/`sec` replace the `List(one)`/`Nil`/`_` match: the stdlib `List` extractor is the
      // one in scope here.
      val member =
        members.head.lay(halt(m"$owner has no $function matching these arguments")):
          first =>
            import proscenium.dysasymptotics.linearAccess // the second element: a two-cell walk

            if members.at(Sec).present
            then halt(m"$owner.$function is overloaded; overloads are not yet supported")
            else first

      if !member.static
      then halt(m"$owner.$function is an instance member, which is not yet supported")

      // A Java static is a member of the class's companion module in the reflection model. The
      // owner is the *declaring* class: for a multi-file facade this is the part class, which
      // kotlin-stdlib makes package-private (parts-inheritance), so emission may be inaccessible
      // even though the JVM would resolve the call through the public facade; that limitation
      // stands until a facade-owned emission strategy exists.
      val module: Symbol.Module =
        Symbol.Class.named(member.owner).let(_.companion).or:
          halt(m"the class ${member.owner} is not on the classpath")

      val arity = argumentTerms.length

      def parameterCount(method: Symbol.Method): Int =
        proscenium.List.iterator(method.parameters).map(proscenium.List.size(_)).sum

      val method: Symbol.Method =
        proscenium.List.iterator(module.methods)
        . find { method => method.name == member.jvmName && parameterCount(method) == arity }
        . getOrElse(halt(m"no JVM method ${member.jvmName} on ${member.owner}"))

      val parameterTypes: List[Type] = module.ref.tpe.memberType(method) match
        case Type.Method(types, _) => proscenium.List.iterator(types).toList
        case _                     => halt(m"${member.jvmName} is not a plain method")

      // Arguments erase to their JVM shapes: an argument whose Scala type does not already
      // conform to the parameter (e.g. an opaque `Text` against `String`) is cast, which is free
      // at runtime.
      val arguments: List[Term] = argumentValues.zip(parameterTypes).map: (term, tpe) =>
        if term.tpe <:< tpe then term else Term.TypeApply(term.select("asInstanceOf"), tpe)

      val call = Term.Apply(module.ref.select(method), arguments.to(proscenium.List)*)

      Term.TypeApply(call.select("asInstanceOf"), Type[result]).narrow[result]

  // The macro engine behind `Facade`: resolves member accesses against `Kotlin.Dialect`'s
  // metadata, and materializes each access immediately as a direct JVM call on the unwrapped
  // underlying value. Generic precision comes free of charge from the compiler: the receiver is
  // cast to its full applied Scala type (`Pair[Text, Text]`), so member types substitute without
  // consulting the metadata — which instead contributes what Java signatures cannot say: which
  // members exist as Kotlin sees them (properties versus methods), and nullability, which turns
  // results into `Optional`s. `kotlin.String` results become `Text`; other Kotlin-typed results
  // wrap as further facades.
  object Facade:
    import scala.collection.immutable.{::, List, Nil, Seq}

    import proscenium.dysasymptotics.linearAccess
    import gossamer.collationComparable, gossamer.collations.codepointCollation
    import rudiments.sortingAlgorithms.timsort

    // A method's signature in a value of a given type: its parameters' names and their types, with
    // the type's own arguments in place of its class's parameters, and what the method gives.
    private case class Signature(names: List[Text], parameters: List[Type], result: Type)

    private def signature(tpe: Type, method: Symbol.Method)(using Quotes): Optional[Signature] =
      tpe.memberType(method) match
        case method: Type.Method =>
          Signature
            ( proscenium.List.iterator(method.names).toList,
              proscenium.List.iterator(method.parameters).toList,
              method.result )

        case _ =>
          Unset

    private def parameterTypes(tpe: Type, method: Symbol.Method)(using Quotes)
    :   Optional[List[Type]] =

      signature(tpe, method).let(_.parameters)

    // The one parameter of a method which takes exactly one: a setter's.
    private def parameterOf(tpe: Type, method: Symbol.Method)(using Quotes): Optional[Type] =
      parameterTypes(tpe, method).or(Nil) match
        case parameter :: Nil => parameter
        case _                => Unset

    // The methods of a JVM name which a class has, its own and those it inherits: every overload.
    private def overloads(classSymbol: Symbol.Class, name: Text)(using Quotes)
    :   List[Symbol.Method] =

      proscenium.List.iterator(classSymbol.methods(name)).toList

    // A static field of a JVM class, read: it is a value of the object the compiler gives every
    // Java class for its statics.
    private def static(classSymbol: Symbol.Class, name: Text)(using Quotes): Optional[Term] =
      classSymbol.companion.let: module => module.value(name).let(module.ref.select(_))

    private def cast(term: Term, tpe: Type)(using Quotes): Term =
      Term.TypeApply(term.select("asInstanceOf"), tpe)

    // The JVM class which a facade's underlying type is an instance of.
    private def jvmClass(tpe: Type)(using Quotes): Symbol.Class =
      tpe.classSymbol.or(halt(m"not a class type"))

    // The terms of the arguments of a `Dynamic` application, which are written out one by one.
    private def operands(arguments: Term of Variadic[Any])(using Quotes): List[Term] =
      arguments match
        case Term.Variadic(terms) => proscenium.List.iterator(terms).toList
        case _                    => halt(m"the arguments must be passed directly")

    private def literal(name: Term of String)(using Quotes): Text =
      name.value.or(halt(m"the member's name must be a literal"))

    // The full applied Scala type of the facade's underlying value, from its `Transport`.
    private def transport(self: Term)(using Quotes): Type =
      val recorded = Xenophile.refinements(self.tpe.widen).to(Map)("Transport").or:
        halt(m"the facade does not record its underlying type")

      // The companion of a Kotlin class, a nested Java class reached through a static field, can
      // be recorded as an intersection, `Outer#Companion & Outer.Companion`: the class itself and
      // the module the compiler gives every Java class for its statics. An intersection of the
      // two has no class symbol, so the side which names a class is taken, the class first.
      recorded.dealias match
        case Type.Intersection(left, right) if recorded.classSymbol.absent =>
          if left.classSymbol.present then left else right

        case _ =>
          recorded

    private def classNameOf(tpe: Type)(using Quotes): Text =
      // A nested Java class's owner may surface as the module class (`Regex$.Companion`);
      // normalizing to plain dots leaves `Kotlin.Dialect` to derive the `$`-separated binary name.
      tpe.dealias.classSymbol.let { value => Primitive.replace(value.fullName, "$.", ".") }.or:
        halt(m"${tpe.show} does not name a class")

    // Renders a foreign type in Kotlin syntax — simple names, `?` for nullability — for
    // diagnostics that quote the API as its author declared it.
    private[xenophile] def kotlinType(tpe: Foreign.Type): Text = tpe match
      case Foreign.Type.Union(members) =>
        // `filter` stays on the `stdlib` view because the `List(…)` extractor in scope here is
        // the stdlib's (this file slices and zips argument lists by position).
        members.stdlib.filter(_ != Foreign.Type.Named("null")) match
          case List(inner) if members.size == 2 => t"${kotlinType(inner)}?"
          case _                                => members.map(kotlinType).join(" | ")

      case Foreign.Type.Named(name) =>
        simple(name)

      case Foreign.Type.Applied(name, arguments) =>
        t"${simple(name)}<${arguments.map(kotlinType).join(", ")}>"

    private def simple(name: Text): Text =
      if Primitive.startsWith(name, "#")
      then "T"
      else Primitive.substring(name, Primitive.lastIndexOf(name, '.') + 1)

    private[xenophile] def rendered(name: Text, prototype: Prototype): Text =
      prototype.parameters.lay(t"val $name: ${kotlinType(prototype.result)}"): parameters =>
        t"fun $name(${parameters.map(kotlinType).join(", ")}): ${kotlinType(prototype.result)}"

    // Near misses among the type's members, rendered in Kotlin syntax, for `did you mean`.
    private def similar(className: Text, name: Text): proscenium.List[Text] =
      Kotlin.Dialect.resolve(className).lay(proscenium.Nil): members =>
        members.to[proscenium.List].filter: (memberName, _) =>
          val left = Primitive.toLowerCase(memberName)
          val right = Primitive.toLowerCase(name)

          Primitive.startsWith(left, right.stdlib.take(3)) ||
            Primitive.startsWith(right, left.stdlib.take(3))

        . order(_(0)).keep(4).map(rendered)

    // Kotlin value classes mangle their members' JVM names (`-impl` hashes); such members are
    // not yet callable, and say so rather than failing obscurely downstream.
    private def mangled(className: Text, member: Kotlin.Dialect.JvmMember)(using Quotes): Unit =
      if member.jvmName.contains("-") then
        val jvmName = member.jvmName
        halt(m"$jvmName of $className involves an unsupported Kotlin value class")

    private def missing(className: Text, name: Text)(using Quotes): Nothing =
      val candidates = similar(className, name)

      if candidates.nil then halt(m"$className has no member $name")
      else
        val listed = candidates.join("; ")
        halt(m"$className has no member $name; did you mean: $listed")

    // Whether the Kotlin-level result type is nullable, and its non-null form.
    private def denull(km: Foreign.Type): (Foreign.Type, Boolean) = km match
      case Foreign.Type.Union(members) =>
        // As `kotlinType` above: the `List(…)` extractor in scope is the stdlib's.
        members.stdlib.filter(_ != Foreign.Type.Named("null")) match
          case List(inner) => (inner, members.has(Foreign.Type.Named("null")))
          case _           => (km, false)

      case _ =>
        (km, false)

    // Strips the explicit-nulls artifacts from a Java-typed result so the facade's types are
    // definite: the runtime null case is handled by the `Optional` wrapping, driven by metadata.
    private def solid(tpe: Type)(using Quotes): Type = tpe.widen match
      case Type.Union(left, right) if right =:= Type[Null] => solid(left)
      case Type.Flexible(underlying)                       => solid(underlying)
      case Type.Annotated(underlying)                      => solid(underlying)
      case other                                           => other

    // The meaningful end of a wildcard type argument, and any other argument as it is. Java and
    // Kotlin emit use-site variance (`? super P`, `? extends R`), which reflects as bounds rather
    // than types: a wildcard collapses to its lower bound when it has one (the parameter position
    // of a consumer-like interface), otherwise to its upper bound.
    private def definite(argument: Type)(using Quotes): Type = argument match
      case Type.Bounds(low, high) => if low =:= Type[Nothing] then solid(high) else solid(low)
      case other                  => solid(other)

    // Whether a type is an application of the same type constructor as another. The blessed
    // aliases are opaque, so wildcard applications are unreducible and `<:<` cannot see through
    // them; a type is classified by its constructor's own definition instead.
    private def constructed(tpe: Type, like: Type)(using Quotes): Boolean =
      def constructor(tpe: Type): Optional[Symbol] = tpe match
        case Type.Applied(base, _*) => base.symbol
        case other                  => other.symbol

      constructor(like).lay(false): wanted => constructor(tpe).lay(false)(_ == wanted)

    // Wraps a raw value as a facade of `tpe`, carrying the same function-typed `Selectable`
    // refinement `make` produces — so a facade *returned from a method call* also lets bare lambdas
    // infer against its own functional-interface methods, not only a freshly-constructed one.
    private def refinedFacade(value: Term, tpe: Type)(using Quotes): Term =
      val facade: Term = tpe.absolve match
        case '[u] => '{xenophile.Facade[u](Universal.cast[u]($value))}

      // Cast to the refinement at term level: binding it as a type (`'[refined]`) would let its
      // function members' capture sets escape the nested quote.
      cast(facade, functionRefinement(tpe))

    // Refines a raw call into the facade-typed result: `kotlin.String` reads as `Text`, a
    // nullable result wraps as an `Optional`, primitives and substituted type parameters pass
    // through, and any other Kotlin-typed result wraps as a further `Facade`.
    private def refined(call: Term, km: Foreign.Type)(using Quotes): Term =
      val (inner, nullable) = denull(km)

      def passthrough(name: Text): Boolean =
        Primitive.startsWith(name, "#") || Set(
            "kotlin.Int", "kotlin.Long", "kotlin.Short", "kotlin.Byte", "kotlin.Boolean",
            "kotlin.Double", "kotlin.Float", "kotlin.Char", "kotlin.Unit", "kotlin.Any",
            "kotlin.Nothing").has(name)

      val underlying = solid(call.tpe)

      if nullable then inner match
        case Foreign.Type.Named("kotlin.String" | "kotlin.CharSequence") =>
          '{Optional(Universal.cast[Text | Null]($call))}

        // A nullable primitive arrives boxed; absence maps to `Unset` and presence unboxes.
        case Foreign.Type.Named("kotlin.Int") =>
          '{Optional(Universal.cast[java.lang.Integer | Null]($call)).let(_.intValue)}

        case Foreign.Type.Named("kotlin.Long") =>
          '{Optional(Universal.cast[java.lang.Long | Null]($call)).let(_.longValue)}

        case Foreign.Type.Named("kotlin.Short") =>
          '{Optional(Universal.cast[java.lang.Short | Null]($call)).let(_.shortValue)}

        case Foreign.Type.Named("kotlin.Byte") =>
          '{Optional(Universal.cast[java.lang.Byte | Null]($call)).let(_.byteValue)}

        case Foreign.Type.Named("kotlin.Boolean") =>
          '{Optional(Universal.cast[java.lang.Boolean | Null]($call)).let(_.booleanValue)}

        case Foreign.Type.Named("kotlin.Double") =>
          '{Optional(Universal.cast[java.lang.Double | Null]($call)).let(_.doubleValue)}

        case Foreign.Type.Named("kotlin.Float") =>
          '{Optional(Universal.cast[java.lang.Float | Null]($call)).let(_.floatValue)}

        case Foreign.Type.Named("kotlin.Char") =>
          '{Optional(Universal.cast[java.lang.Character | Null]($call)).let(_.charValue)}

        // A substituted type parameter is already the user's own Scala type: no facade wrapping.
        case Foreign.Type.Named(name) if passthrough(name) => underlying.absolve match
          case '[u] => '{Optional(Universal.cast[u | Null]($call))}

        case _ => underlying.absolve match
          case '[u] =>
            '{Optional(Universal.cast[u | Null]($call)).let { value => xenophile.Facade[u](value) }}

      else inner match
        case Foreign.Type.Named("kotlin.String" | "kotlin.CharSequence") =>
          '{Universal.cast[Text]($call)}

        // Cast to the definite (null-stripped) type: Kotlin declares the result non-nullable,
        // which the Java view of the signature cannot express.
        case Foreign.Type.Named(name) if passthrough(name) => underlying.absolve match
          case '[u] => '{Universal.cast[u]($call)}

        case _ =>
          refinedFacade(call, underlying)

    // The receiver, unwrapped and cast to its full applied Scala type, so that member selection
    // substitutes the class's type parameters (`getFirst` on a `Pair[Text, Text]` types as
    // `Text`) without consulting the metadata.
    private def receiver(self: Term of xenophile.Facade, tpe: Type)(using Quotes): Term =
      tpe.absolve match
        case '[u] => '{Universal.cast[u]($self.raw)}

    // Whether an argument can satisfy a JVM parameter type, given Kotlin's view of the boundary:
    // a conforming value always can; `Text` satisfies any parameter that accepts a `String` or
    // `CharSequence`; a `Facade` satisfies a parameter its underlying type conforms to.
    private def satisfies(argument: Term, parameter: Type)(using Quotes): Boolean =
      val target = solid(parameter)
      val textual = argument.tpe.widen <:< Type[Text]
      val stringy = Type[String] <:< target || target =:= Type[CharSequence]

      val transported =
        Xenophile.refinements(argument.tpe.widen).to(Map)("Transport").lay(false)(_ <:< target)

      val direct = argument.tpe.widen <:< target || (textual && stringy) || transported

      val functional = samCompatible(argument, target) || proxyCompatible(argument, target)

      val collection = collectionCompatible(argument.tpe.widen, target)
      val array = arrayCompatible(argument.tpe.widen, target)
      val bridged = functional || collection || array

      direct || bridged || converted(argument, target).present

    // Whether a Scala collection argument can satisfy a Java collection parameter through an
    // `asJava` view (constant-time, no copy).
    private def collectionCompatible(argument: Type, target: Type)(using Quotes): Boolean =
      val mapLike =
        target <:< Type[java.util.Map[?, ?]] && constructed(argument, Type[Map[Any, Any]])

      val setLike = target <:< Type[java.util.Set[?]] && constructed(argument, Type[Set[Any]])

      val seqLike =
        target <:< Type[java.util.Collection[?]] &&
          (argument <:< Type[Seq[?]] || constructed(argument, Type[proscenium.List[Any]]))

      mapLike || setLike || seqLike

    private def collectionAdapted(argument: Term, target: Type)(using Quotes): Optional[Term] =
      val tpe = argument.tpe.widen

      if !collectionCompatible(tpe, solid(target)) then Unset else
        val view: Term =
          if constructed(tpe, Type[Map[Any, Any]]) then
            ' {
                scala.jdk.javaapi.CollectionConverters.asJava
                  ( Universal.cast[scala.collection.immutable.Map[?, ?]]($argument) )
              }
          else if constructed(tpe, Type[Set[Any]]) then
            ' {
                scala.jdk.javaapi.CollectionConverters.asJava
                  ( Universal.cast[scala.collection.immutable.Set[?]]($argument) )
              }
          else
            ' {
                scala.jdk.javaapi.CollectionConverters.asJava
                  ( Universal.cast[scala.collection.immutable.Seq[?]]($argument) )
              }

        cast(view, solid(target))

    // A Java functional interface's single abstract method and its arity, when the parameter is
    // one (`Runnable`, `View.OnClickListener`, `java.util.function.*`, …). Kotlin's `FunctionN`
    // types are handled separately, since their adaptation implements a known interface directly.
    private def isJavaFunctionalInterface(symbol: Symbol.Class)(using Quotes): Boolean =
      symbol.interface && symbol.foreign &&
        !Primitive.startsWith(symbol.fullName, "kotlin.jvm.functions.")

    private def javaSam(target: Type)(using Quotes): Optional[(Symbol.Method, Int)] =
      // A Java method's parameter arrives as a flexible/nullable type (`Predicate[…] | Null`)
      // under explicit nulls; strip that first, or the interface's class symbol is invisible.
      solid(target).classSymbol match
        case Symbol.Class(symbol) if isJavaFunctionalInterface(symbol) =>
          // A functional interface has one abstract method — but, as Java's own rule allows, not
          // counting public `Object` methods it redeclares (`Comparator` redeclares `equals`).
          val objectMethods = Set("equals", "hashCode", "toString")

          val abstractMethods = proscenium.List.iterator(symbol.methods).filter: method =>
            method.deferred && !method.synthetic && !objectMethods.has(method.name)

          abstractMethods.toList match
            case List(method) =>
              val arity =
                proscenium.List.iterator(method.parameters).map(proscenium.List.size(_)).sum

              (method, arity)

            case _ =>
              Unset

        case _ =>
          Unset

    // Whether a *typed* Scala lambda can satisfy a functional parameter of a given arity. (An
    // untyped lambda never reaches the macro: `Dynamic` gives arguments no expected type, so a
    // lambda's parameter types must be written — `(_: View) => …` — though a `() => …` lambda is
    // always fully typed.)
    private def callable(argument: Term, arity: Int)(using Quotes): Boolean = arity match
      case 0 => argument.tpe.widen <:< Type.untyped[() => Any]
      case 1 => argument.tpe.widen <:< Type.untyped[Nothing => Any]
      case 2 => argument.tpe.widen <:< Type.untyped[(Nothing, Nothing) => Any]
      case _ => false

    private def proxyCompatible(argument: Term, target: Type)(using Quotes): Boolean =
      javaSam(target).lay(false): sam => callable(argument, sam(1))

    // Adapts a typed Scala lambda to a Java functional interface through a dynamic proxy: the
    // proxy answers `equals`/`hashCode`/`toString` itself and forwards the single abstract method
    // to the lambda, unwrapping any facade result. The `Proxy` machinery costs a reflective
    // dispatch per invocation — negligible for callbacks like click listeners.
    private def proxyAdapted(argument: Term, target: Type)(using Quotes): Optional[Term] =
      javaSam(target).let: sam =>
        val interface = solid(target)

        interface.absolve match
          case '[i] =>
            // The handler is a function, whose type captures, so it is a term known by a bound;
            // each quote gives the type of its parameter, which is not inferred from a bound. The
            // lambdas it calls are given their function types by a cast in a quote.
            type Arguments = scala.Array[Object | Null] | Null

            val handler: Term of (? <: Arguments => Object | Null) = sam(1) match
              case 0 =>
                val lambda = '{Universal.cast[() => Any]($argument)}
                '{(args: Arguments) => Kotlin.Runtime.dispatch($lambda())}

              case 1 =>
                val lambda = '{Universal.cast[Any => Any]($argument)}
                '{(args: Arguments) => Kotlin.Runtime.dispatch($lambda(args.nn(0)))}

              case 2 =>
                val lambda = '{Universal.cast[(Any, Any) => Any]($argument)}
                '{(args: Arguments) => Kotlin.Runtime.dispatch($lambda(args.nn(0), args.nn(1)))}

              case _ =>
                halt(m"functional interfaces above arity 2 are not yet supported")

            // `classOf[Interface]` reaches the interface's runtime `Class` from its type, avoiding
            // any reconstruction of the JVM binary name (a nested interface such as
            // `View.OnClickListener` mangles to `View$OnClickListener`).
            val samClass = Term.classOf(interface).narrow[Class[i]]

            val proxy: Term =
              ' {
                  val loader = $samClass.getClassLoader
                  val invocations = Kotlin.Runtime.forwarder($handler)

                  Universal.cast[i]:
                    java.lang.reflect.Proxy
                    . newProxyInstance(loader, scala.Array($samClass), invocations)
                }

            proxy

    // The Scala function type a Java functional-interface parameter maps to. Refining a method's
    // parameter to this — rather than leaving it `Any` under `Dynamic` — is what lets an untyped
    // lambda argument infer its parameter types: the refinement supplies the expected type.
    private def samFunctionType(target: Type)(using Quotes): Optional[Type] =
      // Resolve the interface's own wildcard type arguments to concrete types first
      // (`Predicate<? super Text>` → `Predicate[Text]`), so the single abstract method's
      // signature substitutes cleanly instead of leaving an unusable `Predicate[…]#T` projection.
      val concrete = solid(target).dealias match
        case Type.Applied(constructor, arguments*) =>
          Type.Applied(constructor, arguments.map(definite)*)

        case other =>
          other

      javaSam(concrete).let: sam =>
        signature(concrete, sam(0)).let: shape =>
          Type.function(shape.parameters.map(solid(_)).to(proscenium.List), solid(shape.result))

    // Refines `Facade over T` with those of T's methods that take a single functional-interface
    // parameter, typing that parameter as a Scala function. A `Selectable` structural member: the
    // refinement gives the call site a real function expected type (so a bare lambda infers),
    // while runtime dispatch stays with `applyDynamic`, which adapts the function to the interface.
    // Overloaded names are skipped (a refinement cannot express two members of one name).
    private def functionRefinement(tpe: Type)(using Quotes): Type =
      val base: Type = Type.Refinement(Type[xenophile.Facade], "Transport", tpe)

      tpe.classSymbol.lay(base): classSymbol =>
        // The refinement's declared result type must equal what `applyDynamic` returns at runtime,
        // or the two disagree. That holds for `Unit` and primitive/boolean results (which map to
        // themselves); a method returning a mapped reference type (a `Facade`, `Text`, `Optional`)
        // is left to the `Dynamic` path, where a bare lambda argument still cannot infer.
        def plainResult(result: Type): Boolean =
          val mapped = solid(result)
          mapped =:= Type[Unit] || mapped <:< Type[AnyVal]

        // Only members a caller could actually invoke are worth refining. A member restricted to
        // a scope is a package-private or protected-scoped Java member (e.g. JDK 25's internal
        // `Thread.uncaughtExceptionHandler(handler)`, scoped to `java.lang`); refining it both
        // exposes an inaccessible method and, worse, shadows the public `setX`-derived property of
        // the same name — so the `x = …` setter would silently never be generated.
        def accessible(method: Symbol.Method): Boolean =
          !method.synthetic && !method.restricted && method.within.absent

        // A method worth refining: it has at least one functional-interface parameter (so a lambda
        // argument benefits) and a plain result.
        def candidate(method: Symbol.Method): Boolean =
          accessible(method) && signature(tpe, method).lay(false): shape =>
            shape.parameters.exists(samFunctionType(_).present) && plainResult(shape.result)

        // One method per name (overrides and bridges duplicate a name among a class's methods);
        // among a name's candidates take the fewest-parameter one — the public convenience
        // overload, rather than an internal arity-padded variant (`removeIf(p, from, to)`).
        def arity(method: Symbol.Method): Int =
          parameterTypes(tpe, method).let(_.length).or(Int.MaxValue)

        val methods = proscenium.List.iterator(classSymbol.methods).toList

        val candidates =
          methods.filter(candidate).groupBy(_.name).values.map(_.minBy(arity(_))).to(List)

        // A functional-interface parameter becomes a Scala function (so a lambda there infers);
        // every other parameter stays `Any`, exactly as the `Dynamic` path accepts it (preserving
        // the argument adaptations — `Text` for `String`, facade unwrapping — for non-lambda args).
        def parameterType(parameter: Type): Type = samFunctionType(parameter).or(Type[Any])

        val withMethods = candidates.foldLeft(base): (accumulated, method) =>
          signature(tpe, method).lay(accumulated): shape =>
            val parameters = shape.names.zip(shape.parameters.map(parameterType))
            val member = Type.Method(parameters.to(proscenium.List), solid(shape.result))
            Type.Refinement.value(accumulated, method.name, member)

        // A `setX(SAM): void` method also becomes a `var`-like getter/setter pair (`x` and `x_=`)
        // typed with the interface's function, so a lambda *assigned* with `x = …` infers its
        // parameter types too (`button.onClickListener = view => …`), not only one passed to the
        // method. Runtime dispatch of the `_=` returns to `setX` in `applied`.
        val propertyNames = candidates.map(_.name).toSet

        // The function a setter takes, where it takes one and gives nothing.
        def assigned(method: Symbol.Method): Optional[Type] =
          signature(tpe, method).let: shape =>
            shape.parameters match
              case List(parameter) if solid(shape.result) =:= Type[Unit] =>
                samFunctionType(parameter)

              case _ =>
                Unset

        val setters =
          methods.filter: method =>
            val named = method.name.length > 3 && Primitive.startsWith(method.name, "set")
            accessible(method) && named && assigned(method).present

          . groupBy(_.name).values.map(_.head).to(List)

        setters.foldLeft(withMethods): (accumulated, method) =>
          val property = decapitalize(Primitive.substring(method.name, 3))

          // Skip a property whose name a refined method already occupies.
          if propertyNames.contains(property) then accumulated else
            assigned(method).lay(accumulated): function =>
              val getter = Type.Refinement.value(accumulated, property, function)
              val setter = Type.Method(proscenium.List(("value", function)), Type[Unit])
              Type.Refinement.value(getter, t"${property}_=", setter)

    private def samArity(target: Type)(using Quotes): Optional[Int] =
      target.classSymbol.let(_.fullName).or("") match
        case "kotlin.jvm.functions.Function0" => 0
        case "kotlin.jvm.functions.Function1" => 1
        case "kotlin.jvm.functions.Function2" => 2
        case _                                => Unset

    private def samCompatible(argument: Term, target: Type)(using Quotes): Boolean =
      samArity(target).lay(false)(callable(argument, _))

    // Adapts a Scala lambda to a Kotlin function-type parameter by implementing the
    // corresponding `kotlin.jvm.functions.FunctionN` interface around it. Inputs wrap as
    // `Facade`s when the lambda declares facade parameters, and a facade result unwraps, so the
    // lambda works in facade terms while Kotlin receives raw values.
    private def samAdapted(argument: Term, target: Type)(using Quotes): Optional[Term] =
      // The lambda's own declared parameter types, to decide which inputs expect facades. Scala
      // 3.10 types a lambda whose parameter is a refinement (`Facade over T`) as a refined function
      // type, `Function1[…] { def apply… }`, so the function type is read from under any
      // refinement.
      def functionType(tpe: Type): Type = tpe match
        case Type.Refinement(parent, _, _) => functionType(parent)
        case other                         => other

      val declared: List[Type] = functionType(solid(argument.tpe).dealias) match
        case Type.Applied(_, arguments*) => arguments.dropRight(1).toList
        case _                           => Nil

      def facaded(index: Int): Boolean =
        declared.lift(index).map(_ <:< Type[xenophile.Facade]).getOrElse(false)

      def inward[p: Lucid](index: Int, value: Term of p): Term =
        if facaded(index) then '{xenophile.Facade[p]($value)} else value

      def outward(value: Term): Term =
        ' {
            $value.absolve match
              case facade: xenophile.Facade => facade.raw
              case other                    => other
          }

      // Kotlin emits use-site variance (`? super P, ? extends R`), which reflects as bounds
      // rather than types; each is replaced by its meaningful end so the interface type is
      // concrete enough to implement.
      val concrete = solid(target).dealias match
        case Type.Applied(constructor, arguments*) =>
          Type.Applied(constructor, arguments.map(definite)*)

        case other =>
          other

      samArity(target).let: arity =>
        concrete.absolve match
          case '[kotlin.jvm.functions.Function0[r]] if arity == 0 =>
            val lambda = '{Universal.cast[() => Any]($argument)}

            val function: Term =
              ' {
                  new kotlin.jvm.functions.Function0[r]:
                    def invoke(): r | Null = Universal.cast[r](${outward('{$lambda()})})
                }

            function

          case '[kotlin.jvm.functions.Function1[p, r]] if arity == 1 =>
            val lambda = '{Universal.cast[Any => Any]($argument)}

            val function: Term =
              ' {
                  new kotlin.jvm.functions.Function1[p, r]:
                    def invoke(input: p | Null): r | Null =
                      Universal.cast[r]:
                        ${outward('{$lambda(${inward[p](0, '{Universal.cast[p](input)})})})}
                }

            function

          case '[kotlin.jvm.functions.Function2[p1, p2, r]] if arity == 2 =>
            val lambda = '{Universal.cast[(Any, Any) => Any]($argument)}

            val function: Term =
              ' {
                  new kotlin.jvm.functions.Function2[p1, p2, r]:
                    def invoke(input1: p1 | Null, input2: p2 | Null): r | Null =
                      val first = ${inward[p1](0, '{Universal.cast[p1](input1)})}
                      val second = ${inward[p2](1, '{Universal.cast[p2](input2)})}
                      Universal.cast[r](${outward('{$lambda(first, second)})})
                }

            function

          case _ =>
            Unset

    // An argument fitted to a parameter it does not directly conform to, when the gap is closable:
    // by primitive numeric widening (`45` to a `Long` parameter), or by an in-scope
    // `scala.Conversion`. `Unset` when no conversion applies. Used both to judge a candidate
    // overload and to emit the fitted argument, so the two never disagree.
    private def converted(argument: Term, parameter: Type)(using Quotes): Optional[Term] =
      val from = argument.tpe.widen
      val to = solid(parameter)

      // The rank of a primitive numeric type in the widening order (`Char` sits with `Short`).
      def rank(tpe: Type): Optional[Int] =
        if tpe =:= Type[Byte] then 0
        else if tpe =:= Type[Short] then 1
        else if tpe =:= Type[Char] then 1
        else if tpe =:= Type[Int] then 2
        else if tpe =:= Type[Long] then 3
        else if tpe =:= Type[Float] then 4
        else if tpe =:= Type[Double] then 5
        else Unset

      def conversionMethod(tpe: Type): Optional[Text] =
        if tpe =:= Type[Short] then "toShort"
        else if tpe =:= Type[Int] then "toInt"
        else if tpe =:= Type[Long] then "toLong"
        else if tpe =:= Type[Float] then "toFloat"
        else if tpe =:= Type[Double] then "toDouble"
        else Unset

      val widened: Optional[Term] =
        rank(from).let: low =>
          rank(to).let: high =>
            if low >= high then Unset else conversionMethod(to).let(argument.select(_))

      // Failing a numeric widening, an in-scope implicit conversion `from => to`.
      widened.or:
        (from, to).absolve match
          case ('[a], '[b]) =>
            Term.summon[Conversion[a, b]].let: conversion =>
              val fitted: Term = '{$conversion(${argument.narrow[a]})}
              fitted

    // The first letter uppercased (`color` -> `Color`), for bean getter/setter synthesis.
    private def capitalize(text: Text): Text =
      if Primitive.isEmpty(text) then text
      else
        t"${Primitive.toUpperCase(Primitive.substring(text, 0, 1))}${Primitive.substring(text, 1)}"

    // The first letter lowercased (`OnClickListener` -> `onClickListener`).
    private def decapitalize(text: Text): Text =
      if Primitive.isEmpty(text) then text
      else
        t"${Primitive.toLowerCase(Primitive.substring(text, 0, 1))}${Primitive.substring(text, 1)}"

    // The element type of a JVM array type (`Array[E]`), when the type is one.
    private def arrayElement(tpe: Type)(using Quotes): Optional[Type] = tpe.dealias match
      case array @ Type.Applied(_, element) if constructed(array, Type[scala.Array[Any]]) =>
        element

      case _ =>
        Unset

    // Whether a Scala array argument can satisfy a Java array parameter. Scala arrays are
    // invariant, so `Array[Text]` does not conform to `CharSequence[]` statically — but each is a
    // JVM `String[]`/`CharSequence[]`, covariantly assignable, so an element-compatible array is
    // accepted and cast.
    private def arrayCompatible(argument: Type, target: Type)(using Quotes): Boolean =
      arrayElement(argument).lay(false): element =>
        arrayElement(solid(target)).lay(false): wanted =>
          val textual = element <:< Type[Text]
          val stringy = Type[String] <:< wanted || wanted =:= Type[CharSequence]
          element <:< wanted || (textual && stringy)

    private def arrayAdapted(argument: Term, parameter: Type)(using Quotes): Optional[Term] =
      if !arrayCompatible(argument.tpe.widen, parameter) then Unset
      else cast(argument, solid(parameter))

    // A facade argument as the value it wraps, and any other argument as it is.
    private def bare(argument: Term)(using Quotes): Term =
      if argument.tpe.widen <:< Type[xenophile.Facade]
      then '{${argument.narrow[xenophile.Facade]}.raw}
      else argument

    // The argument term as passed to the JVM method: facades unwrap, and anything not already
    // conforming (an opaque `Text` against `String`) is cast, which is free at runtime.
    private def adapted(argument: Term, parameter: Type)(using Quotes): Term =
      val bridged =
        samAdapted(argument, solid(parameter))
        . or(proxyAdapted(argument, solid(parameter)))
        . or(collectionAdapted(argument, parameter))
        . or(arrayAdapted(argument, parameter))

      val fitted: Term = bridged.or(bare(argument))

      if fitted.tpe <:< parameter then fitted
      else converted(fitted, parameter).or(cast(fitted, solid(parameter)))

    // The method of a JVM name which takes no arguments, called on the receiver.
    private def nullary
      ( self: Term of xenophile.Facade, tpe: Type, classSymbol: Symbol.Class, name: Text )
      ( using Quotes )
    :   Optional[Term] =

      overloads(classSymbol, name).find(parameterTypes(tpe, _).lay(false)(_.isEmpty)) match
        case Some(method) => Term.Apply(receiver(self, tpe).select(method))
        case None         => Unset

    // A zero-argument method reached as a short property name: a Java bean getter (`x` reads
    // `getX()` or `isX()`), so accessing platform state reads the natural Scala way.
    private def beanGetter
      ( self:        Term of xenophile.Facade,
        tpe:         Type,
        className:   Text,
        classSymbol: Symbol.Class,
        field:       Text )
      ( using Quotes )
    :   Optional[Term] =

      val capital = capitalize(field)

      def getter(name: Text): Optional[Term] =
        // A stdlib view: the result is matched with `member :: _` below, and `::` in scope here is
        // the stdlib's.
        val members = Kotlin.Dialect.members(className, name).stdlib.filter: member =>
          !member.property && member.arity == 0

        (members, Kotlin.Dialect.memberPrototype(className, name)) match
          case (member :: _, prototype: Prototype) =>
            nullary(self, tpe, classSymbol, member.jvmName).let(refined(_, prototype.result))

          case _ =>
            Unset

      getter(t"get$capital").or(getter(t"is$capital"))

    def select(self: Term of xenophile.Facade, name: Term of String)(using Quotes): Term =
      val field = literal(name)
      val tpe = transport(self)
      val className = classNameOf(tpe)
      val classSymbol = jvmClass(tpe)

      // A stdlib view: matched with `Nil`/`member :: _`, whose extractors in scope are the
      // stdlib's.
      Kotlin.Dialect.members(className, field).stdlib.filter(_.property) match
        case Nil =>
          beanGetter(self, tpe, className, classSymbol, field).or(missing(className, field))

        case member :: _ =>
          val prototype =
            Kotlin.Dialect.memberPrototype(className, field).or(missing(className, field))

          // A `const`/`@JvmField` property is a bare field — static on the companion module for an
          // `object`'s members, or an instance field otherwise — read directly.
          if member.field then
            def instance: Term =
              classSymbol.value(member.jvmName).let(receiver(self, tpe).select(_)).or:
                halt(m"no JVM field ${member.jvmName} on $className")

            refined(static(classSymbol, member.jvmName).or(instance), prototype.result)

          else
            mangled(className, member)

            val getter = nullary(self, tpe, classSymbol, member.jvmName).or:
              halt(m"no getter ${member.jvmName} on $className")

            refined(getter, prototype.result)

    // A `setX(SAM)`-derived property assigned with `x = value` reaches this as `applyDynamic` of
    // the synthesized setter name (`x_$eq`), routing to `setX` — where the value, typed by the
    // refinement, is adapted (a lambda proxied to the interface).
    private def setterCall
      ( self: Term of xenophile.Facade, field: Text, arguments: Term of Variadic[Any] )
      ( using Quotes )
    :   Term =

      val suffix = if Primitive.endsWith(field, "_$eq") then 4 else 2
      val property = Primitive.substring(field, 0, field.length - suffix)
      val setterName = t"set${capitalize(property)}"
      val tpe = transport(self)
      val className = classNameOf(tpe)
      val classSymbol = jvmClass(tpe)

      val single: Optional[Term] = arguments match
        case Term.Variadic(values) =>
          proscenium.List.iterator(values).toList match
            case List(single) => single
            case _            => Unset

        case _ =>
          Unset

      val value = single.or(halt(m"an assignment takes a single value"))

      // Find the setter and its parameter type in one pass, so the parameter accompanying the
      // matched method is the very one the match examined.
      def search(remaining: List[Symbol.Method]): (Symbol.Method, Type) = remaining match
        case Nil => halt(m"$className has no mutable property $property")

        case method :: rest =>
          parameterOf(tpe, method).lay(search(rest)): parameter =>
            if satisfies(value, parameter) then (method, parameter) else search(rest)

      val (method, parameter) = search(overloads(classSymbol, setterName))
      val call = Term.Apply(receiver(self, tpe).select(method), adapted(value, parameter))

      '{$call; ()}

    def applied
      ( self: Term of xenophile.Facade, name: Term of String, arguments: Term of Variadic[Any] )
      ( using Quotes )
    :   Term =

      val field = literal(name)

      if Primitive.endsWith(field, "_$eq") || Primitive.endsWith(field, "_=")
      then return setterCall(self, field, arguments)

      val tpe = transport(self)
      val className = classNameOf(tpe)
      val args = operands(arguments)

      val candidates = Kotlin.Dialect.members(className, field).filter: member =>
        !member.property && member.arity == args.length

      val prototype = Kotlin.Dialect.memberPrototype(className, field).or:
        missing(className, field)

      // With no member of this arity, a member whose omitted trailing parameters all declare
      // defaults is called through its synthetic `$default` bridge instead.
      if candidates.nil then
        // As above: matched with `member :: _`/`Nil` below.
        val defaulted = Kotlin.Dialect.members(className, field).stdlib.filter: member =>
          val trailing = member.defaults.skip(args.length).all(identity)
          !member.property && member.arity > args.length && trailing

        defaulted match
          case member :: _ =>
            val provided = args.zipWithIndex.map(_.swap).toMap
            return bridgeCall(self, tpe, className, member, provided.to(Map), prototype)

          case Nil =>
            // `facade.property(x)` arrives as one Dynamic application; when the member is a
            // property, it reads as property access followed by Kotlin's `operator fun get`.
            if Kotlin.Dialect.members(className, field).exists(_.property) then
              val target = select(self, name)

              if target.tpe.widen <:< Type[xenophile.Facade] then
                val facade = target.narrow[xenophile.Facade]
                return applied(facade, Term[String, String]("get"), arguments)

            val declared = rendered(field, prototype)
            val count = args.length
            halt(m"$className declares $declared, which does not take $count arguments")

      invocation(self, tpe, className, field, args, prototype)

    // Resolves an ordered-argument call against the Scala view of the class and emits it.
    private def invocation
      ( self:      Term of xenophile.Facade,
        tpe:       Type,
        className: Text,
        field:     Text,
        args:      List[Term],
        prototype: Prototype )
      ( using Quotes )
    :   Term =

      val classSymbol = jvmClass(tpe)

      val candidates = Kotlin.Dialect.members(className, field).filter: member =>
        val fits = member.arity == args.length
        val variadic = member.vararg && args.length >= member.arity - 1
        !member.property && (fits || variadic)

      candidates.foreach(mangled(className, _))

      // The element type of a parameter list's repeated (vararg) tail in the Scala view, where
      // it ends in one.
      def repeated(types: List[Type]): Optional[Type] = types.lastOption match
        case Some(Type.Repeated(element)) => element
        case _                            => Unset

      // Resolution against the *Scala view* of the class: among the metadata's candidates, the
      // methods whose (substituted) parameter types every argument satisfies; a vararg tail
      // absorbs the surplus arguments, each checked against the element type.
      val resolved = candidates.flatMap: member =>
        val real = overloads(classSymbol, member.jvmName).filter(!_.synthetic)

        real.flatMap: method =>
          parameterTypes(tpe, method).lay(List[(Symbol.Method, List[Type])]()): types =>
            def plain: Boolean =
              val fits = args.zip(types).forall: (argument, parameter) =>
                satisfies(argument, parameter)

              types.length == args.length && fits

            val fits = repeated(types).lay(plain): element =>
              val fixed = types.init

              val front = args.take(fixed.length).zip(fixed).forall: (argument, parameter) =>
                satisfies(argument, parameter)

              val rest = args.drop(fixed.length).all(satisfies(_, element))
              args.length >= fixed.length && front && rest

            if fits then List((method, types)) else Nil

      // Each metadata candidate scans the same-named JVM methods, so a symbol satisfiable
      // through more than one candidate would repeat; overload identity is the symbol.
      // A stdlib view, because the result is matched with `List(one)`/`one :: _` against the
      // stdlib `List` this file imports.
      val distinct = resolved.deduplicate(_(0)).stdlib

      // Exact conformance outranks adaptation, so `Text` never makes two `String`-flavoured
      // overloads ambiguous when one matches the arguments as given.
      val exact = distinct.filter: (_, types) =>
        args.zip(types).forall: (argument, parameter) => argument.tpe.widen <:< solid(parameter)

      val (method, types) = (if exact.nonEmpty then exact else distinct) match
        case List(one) => one

        case Nil =>
          val declared = rendered(field, prototype)
          val supplied = args.map(_.tpe.widen.show).join(", ")
          halt(m"$className declares $declared, which cannot accept ($supplied)")

        case _ =>
          halt(m"the call to $className.$field is ambiguous between overloads")

      def ordinary: List[Term] =
        args.zip(types).map: (argument, parameter) => adapted(argument, parameter)

      val adaptedArgs = repeated(types).lay(ordinary): element =>
        val fixed = types.init

        val front = args.take(fixed.length).zip(fixed).map: (argument, parameter) =>
          adapted(argument, parameter)

        // The element type may carry capture-set variables that a pure argument conforms to
        // but a retype outside the inference context rejects; every element is cast to the
        // bare class type, which is free at runtime.
        val target = element.dealias match
          case Type.Applied(_, _*) => solid(element)
          case other               => other.classSymbol.let(_.tpe).or(solid(element))

        val rest = args.drop(fixed.length).map: argument => cast(bare(argument), target)

        front :+ Term.variadic(target, rest.to(proscenium.List))

      refined(Term.Apply(receiver(self, tpe).select(method), adaptedArgs*), prototype.result)

    def construct[kotlinType: Lucid](arguments: Term of Variadic[Any])(using Quotes): Term =
      val tpe = Type[kotlinType]
      val className = classNameOf(tpe)
      val args = operands(arguments)

      // Ensures the class resolves as Kotlin (it has metadata) before construction.
      if Kotlin.Dialect.resolve(className).absent
      then halt(m"$className is not a Kotlin class on the compile classpath")

      val classSymbol = jvmClass(tpe)

      // A generic class's constructor is polymorphic in the class's own type parameters, which
      // the type of the member does not substitute; applying the constructor's type to the
      // facade's type arguments first gives the substituted parameter types.
      val targs = proscenium.List.iterator(tpe.dealias.arguments).toList

      val declared = proscenium.List.iterator(classSymbol.constructors).toList

      val constructors = declared.flatMap: constructor =>
        Type.Applied(constructor.info, targs*) match
          case Type.Method(parameters, _) =>
            val types = proscenium.List.iterator(parameters).toList

            val fits =
              args.zip(types).forall: (argument, parameter) => satisfies(argument, parameter)

            if types.length == args.length && fits then List((constructor, types)) else Nil

          case _ =>
            Nil

      val (constructor, types) = constructors match
        case one :: _ => one
        case Nil      => halt(m"no constructor of $className accepts these arguments")

      val adaptedArgs = args.zip(types).map: (argument, parameter) => adapted(argument, parameter)
      val created = Term.construct(tpe.dealias, constructor, adaptedArgs*)

      // Refine the facade type with function-typed methods, so lambdas passed to them infer
      // (`list.removeIf(x => …)` with no ascription). The tree's `asInstanceOf[refined]` carries
      // the precise type out through `make`'s transparent inlining.
      functionRefinement(tpe).absolve match
        case '[refined] =>
          val facade = '{xenophile.Facade[kotlinType](Universal.cast[kotlinType]($created))}
          '{Universal.cast[refined]($facade)}

    def companion[kotlinType: Lucid](using Quotes): Term =
      val tpe = Type[kotlinType]
      val className = classNameOf(tpe)

      val name = Kotlin.Dialect.companionName(className).or:
        halt(m"$className has no companion object")

      val term = static(jvmClass(tpe), name).or:
        halt(m"the companion object of $className is not accessible")

      solid(term.tpe).absolve match
        case '[c] => '{xenophile.Facade[c](Universal.cast[c]($term))}

    // Calls a member through its synthetic `name$default` bridge: a static method taking the
    // receiver, every declared parameter (absent ones as zero values), a bitmask of the absent
    // positions, and a marker. The bridge is ACC_SYNTHETIC — invisible to the symbol table — so
    // the call goes through `Kotlin.Runtime`'s cached `MethodHandle` rather than a direct emission.
    private def bridgeCall
      ( self:      Term of xenophile.Facade,
        tpe:       Type,
        className: Text,
        member:    Kotlin.Dialect.JvmMember,
        provided:  Map[Int, Term],
        prototype: Prototype )
      ( using Quotes )
    :   Term =

      val classSymbol = jvmClass(tpe)
      val bridgeName = t"${member.jvmName}$$default"

      // The visible sibling: the real method, whose signature supplies the parameter types for
      // adaptation and zero-filling, and the precise result type.
      val method =
        overloads(classSymbol, member.jvmName)
        . find(parameterTypes(tpe, _).let(_.length).or(-1) == member.arity)
        . getOrElse(halt(m"no JVM method ${member.jvmName} on $className"))

      val shape = signature(tpe, method).or(halt(m"${member.jvmName} is unsupported"))
      val types = shape.parameters

      def zero(parameter: Type): Term =
        if parameter <:< Type[Int] then '{0}
        else if parameter <:< Type[Long] then '{0L}
        else if parameter <:< Type[Boolean] then '{false}
        else if parameter <:< Type[Double] then '{0.0}
        else if parameter <:< Type[Float] then '{0.0f}
        else if parameter <:< Type[Short] then '{0.toShort}
        else if parameter <:< Type[Byte] then '{0.toByte}
        else if parameter <:< Type[Char] then '{0.toChar}
        else '{null}

      val values: List[Term] = types.zipWithIndex.map: (parameter, index) =>
        provided(index).let(adapted(_, parameter)).or(zero(parameter))

      // Bit `i` set means parameter `i` takes its default.
      val mask: Int = types.indices.filter(!provided.defines(_)).foldLeft(0): (acc, index) =>
        acc | (1 << index)

      val ownerClass = Term.classOf(tpe.dealias match
        case Type.Applied(constructor, _*) => constructor
        case other                         => other)

      val trailer = List[Term](Term[Int, Int](mask), '{null})
      val boxed = (receiver(self, tpe) :: values ::: trailer).to(proscenium.List)
      val arguments = Term.variadic[Any | Null](boxed)

      val call: Term =
        ' {
            Kotlin.Runtime.invokeDefault
              ( $ownerClass,
                ${Term(bridgeName)},
                scala.Array[Any | Null]($arguments*) )
          }

      refined(cast(call, solid(shape.result)), prototype.result)

    // Assignment to a `var` property: `facade.name = value` emits the Kotlin setter.
    def update(self: Term of xenophile.Facade, name: Term of String, value: Term of Any)
    :   Macro[Unit] =

      val field = literal(name)
      val tpe = transport(self)
      val className = classNameOf(tpe)
      val classSymbol = jvmClass(tpe)

      // A Kotlin `var` setter, or — synthesized — a Java bean setter (`x = v` writes `setX(v)`).
      val jvmName: Text = Kotlin.Dialect.setter(className, field).let(_.jvmName).or:
        val capital = capitalize(field)

        val setter = Kotlin.Dialect.members(className, t"set$capital").seek: member =>
          !member.property && member.arity == 1

        setter.let(_.jvmName).or:
          halt(m"$className has no mutable property $field")

      // A setter may be overloaded (`Paint.setColor(int)` and `setColor(long)`); choose the one
      // whose parameter the assigned value fits, preferring an exact match over one reached by a
      // conversion, so an `Int` colour is not silently widened into a wide-gamut `long`.
      val candidates = overloads(classSymbol, jvmName).filter(parameterOf(tpe, _).present)
      val valueType = value.tpe.widen

      def fits(predicate: Type => Boolean)(method: Symbol.Method): Boolean =
        parameterOf(tpe, method).lay(false)(predicate(_))

      val chosen =
        candidates.find(fits(valueType <:< _))
        . orElse(candidates.find(fits(satisfies(value, _))))

      val method = chosen.getOrElse(halt(m"no JVM setter $jvmName on $className"))
      val parameter = parameterOf(tpe, method).or(halt(m"$jvmName is not a setter"))
      val call = Term.Apply(receiver(self, tpe).select(method), adapted(value, parameter))

      '{$call; ()}

    // The `facade(…) = value` form: Kotlin's `operator fun set`, its result discarded.
    def discarded
      ( self: Term of xenophile.Facade, name: Term of String, arguments: Term of Variadic[Any] )
    :   Macro[Unit] =

      '{${applied(self, name, arguments)}; ()}

    // The facade of a Kotlin `object` singleton, through its static `INSTANCE` field.
    def singleton[kotlinType: Lucid](using Quotes): Term =
      val tpe = Type[kotlinType]
      val className = classNameOf(tpe)

      if Kotlin.Dialect.resolve(className).absent
      then halt(m"$className is not a Kotlin class on the compile classpath")

      val term = static(jvmClass(tpe), "INSTANCE").or(halt(m"$className is not a Kotlin object"))

      '{xenophile.Facade[kotlinType](Universal.cast[kotlinType]($term))}

    // Named (and mixed) arguments: each named value is assigned to its declared parameter's
    // position; positional values fill the earliest unassigned positions. A full assignment
    // resolves as an ordinary call; missing positions must declare defaults, and route through
    // the `$default` bridge.
    def appliedNamed
      ( self:      Term of xenophile.Facade,
        name:      Term of String,
        arguments: Term of Variadic[(String, Any)] )
      ( using Quotes )
    :   Term =

      val field = literal(name)
      val tpe = transport(self)
      val className = classNameOf(tpe)

      val pairs: List[(Text, Term)] = arguments match
        case Term.Variadic(terms) => proscenium.List.iterator(terms).toList.map:
          case '{($key: String, $value: v)} => (literal(key), value.untyped)
          case other                        => ("", other)

        case _ =>
          halt(m"the arguments must be passed directly")

      val prototype = Kotlin.Dialect.memberPrototype(className, field).or:
        missing(className, field)

      val candidates = Kotlin.Dialect.members(className, field).filter: member =>
        !member.property && !member.parameters.nil

      val member = candidates.head.or(halt(m"$className.$field takes no named arguments"))

      val positions: Map[Text, Int] =
        member.parameters.indexed.map { (name, ordinal) => (name, ordinal.n0) }.to[Map]

      val provided: Map[Int, Term] =
        val assigned = Registry[Int, Term]()

        pairs.each: (key, term) =>
          val index =
            if key == "" then
              (0 until member.arity).find(!assigned.holds(_)).getOrElse:
                halt(m"too many arguments for $className.$field")
            else
              positions(key).or:
                val declared = member.parameters.join(", ")
                halt(m"$className.$field has no parameter $key; it declares: $declared")

          assigned(index) = term

        Map.freeze(assigned)

      // All-or-nothing: `entire` is present exactly when every position was provided.
      proscenium.List.range(0, member.arity).map(provided(_)).entire.lay:
        val absent =
          ((0 until member.arity).filter(!provided.defines(_)).toList).to(proscenium.List)

        val undefaulted = absent.filter: index =>
          // The `Optional` flag is bound to a typed local before it is read (`wildApprox`).
          val declared: Optional[Boolean] = member.defaults.at(index.z)
          !declared.or(false)

        if !undefaulted.nil then
          val names = undefaulted.map: index =>
            // Likewise; the candidate filter above admits only Kotlin members, whose `parameters`
            // has `arity` entries, so every index below `arity` is present.
            val parameter: Optional[Text] = member.parameters.at(index.z)
            parameter.or("")

          . join(", ")
          halt(m"$className.$field requires arguments for: $names")

        bridgeCall(self, tpe, className, member, provided, prototype)

      . apply: ordered =>
        // `invocation` takes the argument terms as a stdlib `List`: it slices and zips them
        // against the parameter lists, by position.
        invocation(self, tpe, className, field, ordered.stdlib, prototype)

    // The facade of an `enum class` entry, a static field of the enum's own type.
    def enumEntry[kotlinType: Lucid](name: Term of String)(using Quotes): Term =
      val tpe = Type[kotlinType]
      val className = classNameOf(tpe)
      val entryName = literal(name)

      val entries = Kotlin.Dialect.enumEntries(className)

      if !entries.nil && !entries.has(entryName) then
        val listed = entries.join(", ")
        halt(m"$className has no entry $entryName; its entries are: $listed")

      val term = static(jvmClass(tpe), entryName).or(halt(m"$className has no entry $entryName"))

      '{xenophile.Facade[kotlinType](Universal.cast[kotlinType]($term))}

    // A data class's components, as a Scala tuple with each component's facade-refined type.
    def tuple(self: Term of xenophile.Facade)(using Quotes): Term =
      val tpe = transport(self)
      val className = classNameOf(tpe)

      def components(index: Int, acc: List[Term]): List[Term] =
        val name = t"component$index"

        if Kotlin.Dialect.members(className, name).exists(!_.property) then
          val component =
            applied(self, Term[String, String](name), Term.variadic[Any](proscenium.Nil))

          components(index + 1, component :: acc)
        else
          acc.reverse

      components(1, Nil) match
        case Nil        => halt(m"$className declares no components to destructure")
        case components => Term.tuple(components.to(proscenium.List))

    // Copies a Kotlin/Java collection out to the corresponding immutable Scala collection, with
    // `String` elements reading as `Text`. The copy is explicit: facades themselves stay
    // zero-cost views.
    def scalaCollection(self: Term of xenophile.Facade)(using Quotes): Term =
      val tpe = transport(self)

      def textual(element: Type): Type =
        if solid(element) <:< Type[String] then Type[Text] else solid(element)

      val unwrapped = '{$self.raw}

      tpe.dealias match
        case Type.Applied(_, element) if tpe <:< Type[java.util.List[?]] =>
          textual(element).absolve match
            case '[e] =>
              ' {
                  proscenium.List.from[e]:
                    scala.jdk.javaapi.CollectionConverters
                    . asScala(Universal.cast[java.util.List[e]]($unwrapped))
                }

        case Type.Applied(_, element) if tpe <:< Type[java.util.Set[?]] =>
          textual(element).absolve match
            case '[e] =>
              ' {
                  proscenium.Set.from[e]:
                    scala.jdk.javaapi.CollectionConverters
                    . asScala(Universal.cast[java.util.Set[e]]($unwrapped))
                }

        case Type.Applied(_, key, value) if tpe <:< Type[java.util.Map[?, ?]] =>
          (textual(key), textual(value)).absolve match
            case ('[k], '[v]) =>
              ' {
                  proscenium.Map.from[k, v]:
                    scala.jdk.javaapi.CollectionConverters
                    . asScala(Universal.cast[java.util.Map[k, v]]($unwrapped))
                }

        case _ =>
          halt(m"${tpe.show} is not a collection type")

    // The underlying value at the facade's full recorded Scala type, so handing it to plain
    // Java-level code needs no cast.
    def unwrapped(self: Term of xenophile.Facade)(using Quotes): Term =
      // A concrete-scrutinee match rather than an Optional combinator: an inline lambda
      // whose arms are quote literals crashes pickleQuotes (the aviation.internal caveat).
      Xenophile.refinements(self.tpe.widen).get("Transport") match
        case scala.None => '{$self.raw}

        case scala.Some(transport) =>
          transport.absolve match
            case '[u] => '{Universal.cast[u]($self.raw)}

  // The Kotlin grammar: self-resolving, per foreign type name, from the `@Metadata` annotation of
  // the identically-named class on the compile classpath (which the macro classloader sees),
  // parsed with kotlin-metadata-jvm. Alongside the ecosystem-neutral `Prototype`s it retains a
  // side-table of each member's JVM-level identity — the declaring class (which, for a multi-file
  // facade, is the *part* class), the member's JVM name and descriptor, whether it is reached as
  // a method or (for a `const`/`@JvmField` property with no getter) directly as a field, and
  // which parameters declare default values — for the materializers (`Kotlin.Invoke`,
  // `Kotlin.Facade`) to emit direct JVM calls from. Functions, `val`/`var` properties (getters and
  // setters) and constructors (under the name `<init>`) are resolved; suspending functions are
  // deferred (their JVM shape takes a hidden continuation parameter), and omitted so the
  // diagnostic is `no member`.
  object Dialect extends xenophile.Dialect:
    case class JvmMember
      ( owner:      Text,
        jvmName:    Text,
        descriptor: Text,
        static:     Boolean,
        property:   Boolean,
        field:      Boolean,
        arity:      Int,
        defaults:   List[Boolean],
        parameters: List[Text],
        vararg:     Boolean = false )

    private case class Entry(name: Text, member: JvmMember, prototype: Prototype)

    private case class Resolution
      ( prototypes: Map[Text, Prototype],
        members:    Map[Text, List[JvmMember]],
        setters:    Map[Text, JvmMember],
        typeParams: List[Int],
        companion:  Optional[Text],
        entries:    List[Text] )

    // Never parses a text resource: this dialect exists only through `resolve`.
    def parse(source: Text): Map[Text, Map[Text, Prototype]] = Map()

    override def resolves: Boolean = true

    override def resolve(typeName: Text): Optional[Map[Text, Prototype]] =
      resolved(typeName).let(_.prototypes)

    private[xenophile] def members(typeName: Text, name: Text): List[JvmMember] =
      resolved(typeName).let(_.members(name)).or(Nil)

    private[xenophile] def memberPrototype(typeName: Text, name: Text): Optional[Prototype] =
      resolved(typeName).let(_.prototypes(name))

    // The setter of a `var` property, when the property is mutable.
    private[xenophile] def setter(typeName: Text, name: Text): Optional[JvmMember] =
      resolved(typeName).let(_.setters(name))

    // The declaration-order identifiers of a class's type parameters, for substituting a
    // `Facade`'s Scala type arguments into `#<id>` type-parameter references.
    private[xenophile] def typeParameters(typeName: Text): List[Int] =
      resolved(typeName).let(_.typeParams).or(Nil)

    // The simple name of the class's companion object, when it declares one.
    private[xenophile] def companionName(typeName: Text): Optional[Text] =
      resolved(typeName).let(_.companion)

    // The entry names of an `enum class`, in declaration order.
    private[xenophile] def enumEntries(typeName: Text): List[Text] =
      resolved(typeName).let(_.entries).or(Nil)

    // Cached per type name for the lifetime of a compilation run, like the core `parsed` cache.
    // A resolution is computed outside the cache's block, which it may enter again for another
    // type.
    private val cache: Registry.Shared[Text, Optional[Resolution]] = Registry.Shared()

    private def resolved(typeName: Text): Optional[Resolution] =
      if cache(_.defines(typeName)) then cache(_.fetch(typeName, Unset)) else
        val resolution = compute(typeName)
        cache(_(typeName) = resolution)
        resolution

    // Loads a class through this object's own classloader — the macro classloader, which sees the
    // unified downstream compile classpath — without running its static initializers. A nested
    // class arrives dot-separated (`Regex.Companion`); its binary name replaces the separators of
    // nesting levels with `$`, tried rightmost-first.
    private def loadable(name: Text): Optional[Class[?]] =
      def attempt(name: Text): Optional[Class[?]] =
        harmlessly:
          val loader = runtimeClass(Kotlin.Dialect).getClassLoader
          if loader == null then Unset else Optional(Class.forName(name, false, loader))

      def nested(name: Text): Optional[Class[?]] =
        attempt(name).or:
          val index = Primitive.lastIndexOf(name, '.')

          if index < 0 then Unset else
            nested
              ( t"${Primitive.substring(name, 0, index)}$$${Primitive.substring(name, index + 1)}" )

      nested(name)

    private def compute(typeName: Text): Optional[Resolution] =
      loadable(typeName).let: cls =>
        metadataOf(cls).let: metadata =>
          harmlessly:
            metadata match
              case metadata: KotlinClassMetadata.Class =>
                val kmClass = metadata.getKmClass.nn
                val identifiers = kmClass.getTypeParameters.nn.asScala.to(List).map(_.getId)
                val companion = Optional(kmClass.getCompanionObject)

                val declared = functions(typeName, kmClass.getFunctions.nn.asScala.to(List), false)
                val fields = properties(typeName, kmClass.getProperties.nn.asScala.to(List))
                val entries = declared + fields + constructors(typeName, kmClass)

                val setters = propertySetters(typeName, kmClass.getProperties.nn.asScala.to(List))

                val enumeration =
                  kmClass.getKmEnumEntries.nn.asScala.to(List).map(_.nn.getName.nn)

                collate(entries, setters, identifiers, companion, enumeration)

              case metadata: KotlinClassMetadata.FileFacade =>
                val kmPackage = metadata.getKmPackage.nn

                val entries =
                  functions(typeName, kmPackage.getFunctions.nn.asScala.to(List), true)

                collate(entries, Map(), Nil, Unset, Nil)

              case metadata: KotlinClassMetadata.MultiFileClassFacade =>
                // Members live in the part classes; each records its *own* class as the JVM owner.
                val parts = metadata.getPartClassNames.nn.asScala.to(List).map(_.nn)

                val entries = parts.flatMap: part =>
                  val binary = Primitive.replace(part, "/", ".")

                  loadable(binary).let(metadataOf(_)).let:
                    case metadata: KotlinClassMetadata.MultiFileClassPart =>
                      functions(binary, metadata.getKmPackage.nn.getFunctions.nn.asScala.to(List),
                          true)

                    case _ =>
                      Nil

                  . or(Nil)

                collate(entries, Map(), Nil, Unset, Nil)

              case _ =>
                Unset

        . or(javaResolution(typeName, cls))

    // The fallback for classes with no Kotlin `@Metadata` (`android.jar` and other plain Java):
    // the same member model, built by reflection over the public surface. Java declares no
    // nullability, so every reference type reads as definite; a later refinement could consult
    // `@Nullable` annotations.
    // Array traversal without `Predef`'s `ArrayOps` (this module compiles with `-Yno-predef`).
    private def listOf[element](array: scala.Array[element | Null] | Null): List[element] =
      val definite = array.nn

      def recur(index: Int, acc: List[element]): List[element] =
        if index < 0 then acc else recur(index - 1, definite(index).nn :: acc)

      recur(definite.length - 1, Nil)

    private def javaResolution(typeName: Text, cls: Class[?]): Optional[Resolution] =
      harmlessly:
        val methods = listOf(cls.getMethods).filter(!_.isSynthetic)

        val entries = methods.map: method =>
          val parameters = listOf(method.getParameterTypes)
          val static = java.lang.reflect.Modifier.isStatic(method.getModifiers)

          Entry
            ( method.getName.nn,
              JvmMember
                ( typeName, method.getName.nn, descriptorOf(method), static, false, false,
                  parameters.size, Nil, Nil, method.isVarArgs ),
              Prototype(parameters.map(javaType), javaType(method.getReturnType.nn)) )

        val fields = listOf(cls.getFields).filter(!_.isSynthetic)

        val fieldEntries = fields.map: field =>
          Entry
            ( field.getName.nn,
              JvmMember
                ( typeName, field.getName.nn, "", false, true, true, 0, Nil, Nil ),
              Prototype(Unset, javaType(field.getType.nn)) )

        val constructorEntries = listOf(cls.getConstructors).map: constructor =>
          val parameters = listOf(constructor.getParameterTypes)

          Entry
            ( "<init>",
              JvmMember
                ( typeName, "<init>", "", false, false, false, parameters.size, Nil, Nil,
                  constructor.isVarArgs ),
              Prototype(parameters.map(javaType), Foreign.Type.Named(typeName)) )

        collate(entries + fieldEntries + constructorEntries, Map(), Nil, Unset, Nil)

    private def descriptorOf(method: java.lang.reflect.Method): Text =
      def encode(cls: Class[?]): String =
        if cls == java.lang.Void.TYPE then "V"
        else if cls == java.lang.Integer.TYPE then "I"
        else if cls == java.lang.Long.TYPE then "J"
        else if cls == java.lang.Boolean.TYPE then "Z"
        else if cls == java.lang.Double.TYPE then "D"
        else if cls == java.lang.Float.TYPE then "F"
        else if cls == java.lang.Short.TYPE then "S"
        else if cls == java.lang.Byte.TYPE then "B"
        else if cls == java.lang.Character.TYPE then "C"
        else if cls.isArray then s"[${encode(cls.getComponentType.nn)}"
        else s"L${Primitive.replace(cls.getName.nn, '.', '/')};"

      val parameters: List[Text] = listOf(method.getParameterTypes).map(encode)
      val encoded: Text = parameters.join
      t"($encoded)${encode(method.getReturnType.nn)}"

    // Java types read through the same Kotlin-named model, so the rest of the machinery (`Text`
    // for strings, primitives, facade wrapping) applies uniformly.
    private def javaType(cls: Class[?]): Foreign.Type =
      if cls == java.lang.Void.TYPE then Foreign.Type.Named("kotlin.Unit")
      else if cls == java.lang.Integer.TYPE then Foreign.Type.Named("kotlin.Int")
      else if cls == java.lang.Long.TYPE then Foreign.Type.Named("kotlin.Long")
      else if cls == java.lang.Boolean.TYPE then Foreign.Type.Named("kotlin.Boolean")
      else if cls == java.lang.Double.TYPE then Foreign.Type.Named("kotlin.Double")
      else if cls == java.lang.Float.TYPE then Foreign.Type.Named("kotlin.Float")
      else if cls == java.lang.Short.TYPE then Foreign.Type.Named("kotlin.Short")
      else if cls == java.lang.Byte.TYPE then Foreign.Type.Named("kotlin.Byte")
      else if cls == java.lang.Character.TYPE then Foreign.Type.Named("kotlin.Char")
      else if cls == classOf[String] then Foreign.Type.Named("kotlin.String")
      else Foreign.Type.Named(Primitive.replace(cls.getName.nn, '$', '.'))

    private def metadataOf(cls: Class[?]): Optional[KotlinClassMetadata] =
      // Plain Java classes (android.jar et al.) carry no `@Metadata`; a reflection-based fallback
      // for them is deliberately deferred.
      Optional(cls.getAnnotation(classOf[kotlin.Metadata])).let: annotation =>
        // `readStrict` refuses metadata of a version it does not support, or which is malformed.
        try KotlinClassMetadata.readStrict(annotation).nn
        catch case _: IllegalArgumentException => Unset

    private def functions(owner: Text, functions: List[KmFunction], static: Boolean): List[Entry] =
      functions.flatMap: function =>
        if Attributes.isSuspend(function) then Nil else
          Optional(JvmExtensionsKt.getSignature(function)).let: signature =>
            val parameters = function.getValueParameters.nn.asScala.to(List)

            val types = parameters.map: parameter => foreignType(parameter.getType.nn)

            val defaults = parameters.map(Attributes.getDeclaresDefaultValue(_))
            val names = parameters.map(_.getName.nn)
            // The `Optional` final parameter is bound to a typed local before it is read
            // (`wildApprox`).
            val trailing: Optional[KmValueParameter] = parameters.last
            val vararg = trailing.let(_.getVarargElementType != null).or(false)

            List:
              Entry
                ( function.getName.nn,
                  JvmMember
                    ( owner, signature.getName.nn, signature.getDescriptor.nn, static,
                      false, false, parameters.size, defaults, names, vararg ),
                  Prototype(types, foreignType(function.getReturnType.nn)) )

          . or(Nil)

    // A property reads through its getter when it has one; a `const` or `@JvmField` property
    // compiles to a bare (frequently static) field instead, read directly.
    private def properties(owner: Text, properties: List[KmProperty]): List[Entry] =
      properties.flatMap: property =>
        val result = foreignType(property.getReturnType.nn)

        Optional(JvmExtensionsKt.getGetterSignature(property)).let: signature =>
          List:
            Entry
              ( property.getName.nn,
                JvmMember
                  ( owner, signature.getName.nn, signature.getDescriptor.nn, false, true,
                    false, 0, Nil, Nil ),
                Prototype(Unset, result) )

        . or:
            Optional(JvmExtensionsKt.getFieldSignature(property)).let: signature =>
              List:
                Entry
                  ( property.getName.nn,
                    JvmMember
                      ( owner, signature.getName.nn, signature.getDescriptor.nn, false, true,
                        true, 0, Nil, Nil ),
                    Prototype(Unset, result) )

            . or(Nil)

    private def propertySetters(owner: Text, properties: List[KmProperty])
    :   Map[Text, JvmMember] =

      properties.flatMap: property =>
        Optional(JvmExtensionsKt.getSetterSignature(property)).let: signature =>
          List:
            property.getName.nn ->
              JvmMember
                ( owner, signature.getName.nn, signature.getDescriptor.nn, false, true,
                  false, 1, Nil, Nil )

        . or(Nil)

      . to[Map]

    private def constructors(owner: Text, kmClass: KmClass): List[Entry] =
      kmClass.getConstructors.nn.asScala.to(List).flatMap: constructor =>
        Optional(JvmExtensionsKt.getSignature(constructor)).let: signature =>
          val parameters = constructor.getValueParameters.nn.asScala.to(List)

          val types = parameters.map: parameter => foreignType(parameter.getType.nn)

          val defaults = parameters.map(Attributes.getDeclaresDefaultValue(_))
          val names = parameters.map(_.getName.nn)
          // The `Optional` final parameter is bound to a typed local before it is read
          // (`wildApprox`).
          val trailing: Optional[KmValueParameter] = parameters.last
          val vararg = trailing.let(_.getVarargElementType != null).or(false)

          List:
            Entry
              ( "<init>",
                JvmMember
                  ( owner, signature.getName.nn, signature.getDescriptor.nn, false, false,
                    false, parameters.size, defaults, names, vararg ),
                Prototype(types, Foreign.Type.Named(owner)) )

        . or(Nil)

    private def collate
      ( entries:     List[Entry],
        setters:     Map[Text, JvmMember],
        identifiers: List[Int],
        companion:   Optional[Text],
        enumeration: List[Text] )
    :   Resolution =

      // First declaration wins per name, as `groupBy(_.name).mapValues(_.head)` did: a fold keeps
      // that without needing a non-emptiness proof for each group's head.
      val prototypes: Map[Text, Prototype] =
        val registry = Registry[Text, Prototype]()

        entries.each: entry =>
          if !registry.holds(entry.name) then registry(entry.name) = entry.prototype

        Map.freeze(registry)

      // `Map#map` maps values with the keys preserved.
      val jvmMembers: Map[Text, List[JvmMember]] = entries.group(_.name).map(_.map(_.member))

      Resolution(prototypes, jvmMembers, setters, identifiers, companion, enumeration)

    // Maps a Kotlin metadata type to the ecosystem-neutral foreign form: named classes by their
    // fully-qualified Kotlin name, generic applications through `Applied`, nullability as a union
    // with `"null"`, and a type-parameter reference as `#<id>` — resolved against the receiver's
    // type arguments by `Kotlin.Facade`, and satisfiable by no argument elsewhere.
    private def foreignType(tpe: KmType): Foreign.Type =
      val base: Foreign.Type = tpe.classifier match
        case classifier: KmClassifier.Class =>
          val name = Primitive.replace(classifier.getName.nn, "/", ".")

          val arguments = tpe.getArguments.nn.asScala.to(List).flatMap: projection =>
            Optional(projection.getType).let { tpe => List(foreignType(tpe)) }.or(Nil)

          if arguments.nil then Foreign.Type.Named(name) else Foreign.Type.Applied(name, arguments)

        case classifier: KmClassifier.TypeAlias =>
          Foreign.Type.Named(Primitive.replace(classifier.getName.nn, "/", "."))

        case classifier: KmClassifier.TypeParameter =>
          Foreign.Type.Named(t"#${classifier.getId}")

        case _ =>
          Foreign.Type.Named("*")

      if Attributes.isNullable(tpe)
      then Foreign.Type.Union(List(base, Foreign.Type.Named("null")))
      else base

  given int: (Int is Interoperable in Kotlin of "kotlin.Int") =
    Interoperable[Int, Kotlin, "kotlin.Int"]()

  given long: (Long is Interoperable in Kotlin of "kotlin.Long") =
    Interoperable[Long, Kotlin, "kotlin.Long"]()

  given short: (Short is Interoperable in Kotlin of "kotlin.Short") =
    Interoperable[Short, Kotlin, "kotlin.Short"]()

  given byte: (Byte is Interoperable in Kotlin of "kotlin.Byte") =
    Interoperable[Byte, Kotlin, "kotlin.Byte"]()

  given boolean: (Boolean is Interoperable in Kotlin of "kotlin.Boolean") =
    Interoperable[Boolean, Kotlin, "kotlin.Boolean"]()

  given double: (Double is Interoperable in Kotlin of "kotlin.Double") =
    Interoperable[Double, Kotlin, "kotlin.Double"]()

  given float: (Float is Interoperable in Kotlin of "kotlin.Float") =
    Interoperable[Float, Kotlin, "kotlin.Float"]()

  given char: (Char is Interoperable in Kotlin of "kotlin.Char") =
    Interoperable[Char, Kotlin, "kotlin.Char"]()

  given text: (Text is Interoperable in Kotlin of "kotlin.String") =
    Interoperable[Text, Kotlin, "kotlin.String"]()

  given unit: (Unit is Interoperable in Kotlin of "kotlin.Unit") =
    Interoperable[Unit, Kotlin, "kotlin.Unit"]()

  // Kotlin `null` (produced by reading `T?` as `T | null`) is the absent `Optional` value.
  given none: (Unset.type is Interoperable in Kotlin of "null") =
    Interoperable[Unset.type, Kotlin, "null"]()

  // A nullable Kotlin type `T?` (read as `T | null`) corresponds to a Scala `Optional`. The
  // `Mandatable` constraint identifies the mandatory type `inner`, so the instance applies only
  // to genuine optionals and never competes with `inner`'s instance.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner, topic]
  =>  ( inner is Interoperable in Kotlin of topic )
  =>  ( value is Interoperable in Kotlin of (topic | "null") ) =
    Interoperable[value, Kotlin, (topic | "null")]()

  // KotlinRuntime → Kotlin.Runtime
  // The one reflective edge of the Kotlin ecosystem: Kotlin's synthetic `$default` bridges (the
  // carriers of default-argument values) are marked ACC_SYNTHETIC, which the compiler's classfile
  // reader omits from the symbol table, so no direct call to one can be emitted. Instead, the
  // bridge is resolved once per call shape into a cached `MethodHandle` and invoked through it —
  // the same linkage-time trade the Panama backend makes for `dlsym`.
  object Runtime:
    // Filled one handle at a time, so it is a shared registry and not a map copied on each fill.
    private val handles: Registry.Shared[String, jli.MethodHandle] = Registry.Shared()

    // Unwraps a facade returned from an adapted lambda, so Kotlin/Java receives the raw value.
    def dispatch(result: Any | Null): Object | Null = result match
      case facade: xenophile.Facade => Universal.cast[Object | Null](facade.raw)
      case other                    => Universal.cast[Object | Null](other)

    // The invocation handler behind a functional-interface proxy: `equals`/`hashCode`/`toString`
    // answer locally; everything else (the single abstract method) forwards to the lambda.
    def forwarder(handler: (scala.Array[Object | Null] | Null) => Object | Null)
    :   java.lang.reflect.InvocationHandler^{handler} =

      (proxy, method, arguments) =>
        method.nn.getName match
          case "equals"   => java.lang.Boolean.valueOf(Universal.eq(proxy.nn, arguments.nn(0)))
          case "hashCode" => java.lang.Integer.valueOf(java.lang.System.identityHashCode(proxy))
          case "toString" => s"<function proxy>"
          case _          => handler(arguments)

    def invokeDefault(owner: Class[?], name: String, arguments: scala.Array[Any | Null])
    :   Any | Null =

      val key = s"${owner.getName}#$name#${arguments.length}"

      val handle = handles(_.at(key)).or:
        val found =
          owner.getMethods.nn.find: method =>
            method.nn.getName == name && method.nn.getParameterCount == arguments.length

          . map: method => jli.MethodHandles.lookup.nn.unreflect(method.nn).nn
          . getOrElse(throw IllegalStateException(s"no $name bridge on ${owner.getName}"))

        handles(_(key) = found)
        found

      // The `java.util.List` overload, not the varargs one: an array splice cannot flow into
      // the pure varargs formal under separation checking.
      val argumentList = java.util.ArrayList[AnyRef]()

      arguments.foreach: argument =>
        argumentList.add(Universal.cast[AnyRef](argument))
        ()

      handle.nn.invokeWithArguments(argumentList)

trait Kotlin extends Ecosystem:
  type Grammar = Kotlin.Dialect.type
  type Emission = "xenophile.Kotlin$Invoke"
