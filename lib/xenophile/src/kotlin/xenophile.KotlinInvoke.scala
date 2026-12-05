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

import scala.collection.immutable.{List, Nil, ::}
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import denominative.Sec
import gigantism.*
import prepositional.*
import rudiments.{filter, head, at}
import vacuous.*

// The terminal materializer for the Kotlin ecosystem: turns a fully-applied `Foreign`
// navigation into a direct, statically-typed JVM call — no runtime reflection. The JVM owner,
// method name and descriptor come from `KotlinDialect`'s side-table (same module, so no
// smuggling through the ecosystem-neutral `Prototype`); the method symbol is resolved from the
// downstream compile classpath, so this module needs no dependency on the Kotlin libraries it
// calls into. This v1 materializes calls to top-level (static) functions; instance receivers
// and properties follow.
object KotlinInvoke extends Materializer:
  def materialize[result: Lucid](self: Term of Foreign)(using Quotes): Term of result =
    val (owner, function, _, argumentTerms) = Xenophile.navigation(self)

    val argumentValues = argumentTerms.to(List).map(Xenophile.convertedValue)

    // The parameter segment of a JVM method descriptor, split into one entry per parameter.
    def descriptorParameters(descriptor: Text): List[Text] =
      val inner = descriptor.s.substring(1, descriptor.s.indexOf(')')).nn
      var index = 0
      var result: List[Text] = Nil

      while index < inner.length do
        val start = index
        while inner(index) == '[' do index += 1
        if inner(index) == 'L' then index = inner.indexOf(';', index) + 1 else index += 1
        result = inner.substring(start, index).nn.tt :: result

      result.reverse

    // Whether an argument's Scala type can satisfy a descriptor entry: primitives must match
    // exactly (so `Int` arguments select the `(III)I` overload, not `(JJJ)J`); reference
    // parameters accept any non-primitive argument, since the emission casts.
    def satisfies(argument: Type, parameter: Text): Boolean =
      parameter.s match
        case "I" => argument <:< Type[Int]
        case "J" => argument <:< Type[Long]
        case "Z" => argument <:< Type[Boolean]
        case "D" => argument <:< Type[Double]
        case "F" => argument <:< Type[Float]
        case "S" => argument <:< Type[Short]
        case "B" => argument <:< Type[Byte]
        case "C" => argument <:< Type[Char]
        case _   => !(argument <:< Type[AnyVal])

    val members: proscenium.List[KotlinDialect.JvmMember] =
      KotlinDialect.members(owner, function).filter: member =>
        val shapes = argumentValues.map(_.tpe.widen).zip(descriptorParameters(member.descriptor))
        member.arity == argumentTerms.length && shapes.forall(satisfies)

    // `prim`/`sec` replace the `List(one)`/`Nil`/`_` match: the stdlib `List` extractor is the
    // one in scope here.
    val member =
      members.head.lay(halt(m"$owner has no $function matching these arguments")):
        first =>
          import denominative.dysasymptotics.linearAccess // the second element: a two-cell walk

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
      if term.tpe <:< tpe then term else Term.TypeApply(term.select("asInstanceOf".tt), tpe)

    val call = Term.Apply(module.ref.select(method), arguments.to(proscenium.List)*)

    Term.TypeApply(call.select("asInstanceOf".tt), Type[result]).narrow[result]
