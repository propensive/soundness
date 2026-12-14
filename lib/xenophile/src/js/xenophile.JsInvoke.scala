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
import prepositional.*
import rudiments.*
import vacuous.*

// The terminal materializer for JavaScript ecosystems (WebIDL, TypeScript): turns a `Foreign`
// navigation into the Scala.js dynamic interop nodes which perform it, and decodes what it
// yields through the result's `Decodable in Js` codec. It is the JS analogue of `WasmInvoke`.
// The interop methods are looked up in the *downstream* classpath by name, so this module needs
// no dependency on `scalajs-library` and still compiles for the JVM (the macro runs there); the
// calls are lowered by Scala.js at link time.
//
// A navigation is a tree of `Foreign.Expression` constructions, which the macros that built it
// left in the code, and every step of it is emitted:
//
// - a `Reference` is a global of the script, `js.Dynamic.global.<name>`;
// - a `Select` reads a property, or calls a method which takes no arguments, according to
//   what the ecosystem's definitions say the member is;
// - an `Apply` calls a method, each operand crossing by its `Encodable in Js` codec, or being
//   a navigation of its own;
// - an `Index` reads an element;
// - and a `Foreign` which is not a navigation written here — a value bound earlier, or a
//   parameter — holds a live JavaScript value, which is used as it is.
object JsInvoke extends Materializer:
  def materialize[result: Lucid](navigated: Term of Foreign): Macro[result] =
    def absent(name: Text): Nothing = halt(m"$name is not on the classpath")

    // The method a name stands for where it is not overloaded: the first of those so named.
    def first(name: Text, methods: List[Symbol.Method]): Symbol.Method =
      List.iterator(methods).nextOption().getOrElse(absent(name))

    // The `js.Dynamic` interop entry points, resolved from the downstream Scala.js library.
    // `js.Dynamic.global` is an object, which is not itself a `js.Dynamic`: the property read
    // from it is selected with its own `selectDynamic`, and is one.
    val global = Symbol.Module.named("scala.scalajs.js.Dynamic.global".tt).or:
      absent("scala.scalajs.js.Dynamic.global".tt)

    val dynamic = Symbol.Class.named("scala.scalajs.js.Dynamic".tt).or:
      absent("scala.scalajs.js.Dynamic".tt)

    val globalSelect = first("selectDynamic".tt, global.methods("selectDynamic".tt))
    val selectDynamic = first("selectDynamic".tt, dynamic.methods("selectDynamic".tt))
    val applyDynamic = first("applyDynamic".tt, dynamic.methods("applyDynamic".tt))

    val jsAny =
      Symbol.Class.named("scala.scalajs.js.Any".tt).or(absent("scala.scalajs.js.Any".tt)).tpe

    // The repeated parameter type of `applyDynamic`, `js.Any*`: not `Seq[js.Any]`, which reads
    // as a single sequence value.
    val varargType =
      val clauses = List.iterator(applyDynamic.parameters).toList
      List.iterator(clauses.last).next().info

    val (_, origin) = Xenophile.receiver(navigated)

    def cast(term: Term, tpe: Type): Term = Term.TypeApply(term.select(t"asInstanceOf"), tpe)

    // A term without the wrappers inlining leaves around it, and, where it is a name which
    // inlining bound an argument or a receiver to, as what that name stands for. Each step of a
    // navigation is an inline call whose receiver is bound in that way.
    def strip(term: Term): Term = term.underlying match
      case Term.Inlined(_, body)                                  => strip(body)
      case Term.Typed(body, _)                                    => strip(body)
      case Term.Block(statements, body) if statements.all(bound)  => strip(body)
      case Term.TypeApply(Term.Select(body, t"asInstanceOf"), _*) => strip(body)
      case other                                                  => other

    // Whether a statement binds a receiver or an argument of an inline call to a name. Inlining
    // puts these before what a call expands to, and a name among them is read as what it
    // stands for, so they are passed over.
    def bound(statement: Statement): Boolean = statement match
      case definition: Definition.Val =>
        definition.name.ends(t"_this") || definition.name.contains(t"$$proxy")

      case _ =>
        false

    // `.tt` desugars to `tt("…")`; recover the string from the operand, or from a bare literal.
    def text(term: Term): Text = strip(term) match
      case Term.Apply(Term.Ident(t"tt"), argument) =>
        text(argument)

      case Term.Literal(string: String) =>
        string.tt

      case _ =>
        halt(m"the navigation names a member which is not a literal")

    // Whether a member of a foreign type is a method, which is called, and not a property,
    // which is read.
    def method(owner: Text, member: Text): Boolean =
      val (members, _) = Xenophile.prototypes(navigated, origin, owner)
      members(member).lay(false)(!_.parameters.absent)

    def literal(name: Text): Term = Term[String, String](name.s)(using Quotable.string)

    def property(receiver: Term, name: Term): Term =
      Term.Apply(receiver.select(selectDynamic), name)

    def invocation(receiver: Term, name: Text, operands: List[Term]): Term =
      Term.Apply
        ( Term.Apply(receiver.select(applyDynamic), literal(name)),
          Term.Typed(Term.Repeated(jsAny, operands*), varargType) )

    // A Scala value, as the JavaScript value its codec makes of it.
    def encoded(value: Term): Term =
      value.tpe.widen.absolve match
        case '[type value; value] =>
          val encodable = Term.summon[value is Encodable in Js].or:
            halt(m"no way to pass a ${value.tpe.widen.show} across a JavaScript boundary")

          val typed: Term of value = value.narrow[value]
          '{$encodable.encoded($typed).value}.term

    // The JavaScript value of a term which is a `Foreign`.
    def foreign(term: Term): Term = strip(term) match
      case Term.Apply(Term.Select(_, t"make"), construction) =>
        expression(strip(construction))

      case Term.Apply(Term.Select(qualifier, t"apply"), value)
      if qualifier.tpe <:< Type[Conversion[Nothing, Foreign]] =>
        cast(encoded(value), jsAny)

      case other =>
        val held: Term of Foreign = other.narrow[Foreign]
        cast('{Js.held($held)}.term, dynamic.tpe)

    // The JavaScript value of a term which is a `Foreign.Expression`: the `expr` of a `Foreign`,
    // or one constructed where it is written.
    def expression(term: Term): Term = strip(term) match
      case Term.Select(inner, t"expr") =>
        foreign(inner)

      case Term.Apply(Term.Select(companion, t"apply"), only) =>
        if companion.show.ends(t"Reference")
        then Term.Apply(global.ref.select(globalSelect), literal(text(only)))
        else only

      case Term.Apply(Term.Select(companion, t"apply"), target, second) =>
        if companion.show.ends(t"Index") then
          val index: Term of Int = expression(second).narrow[Int]
          property(cast(expression(target), dynamic.tpe), '{Integer.toString($index).nn}.term)
        else
          strip(target) match
            case Term.Apply(Term.Select(_, t"apply"), receiver, member, _) =>
              val operands: List[Term] = strip(second) match
                case Term.Apply(_, varargs) => strip(varargs) match
                  case Term.Repeated(elements*) =>
                    elements.map: element => cast(expression(element), jsAny)

                  case _ =>
                    Nil

                case _ =>
                  Nil

              invocation(cast(expression(receiver), dynamic.tpe), text(member), operands)

            case _ =>
              halt(m"only a member of a foreign value can be called")

      case Term.Apply(Term.Select(_, t"apply"), target, member, owner) =>
        val receiver = cast(expression(target), dynamic.tpe)
        val name = text(member)

        if method(text(owner), name) then invocation(receiver, name, Nil)
        else property(receiver, literal(name))

      case _ =>
        halt(m"the navigation is not one which was written here")

    val value = foreign(navigated)

    // The result crosses the boundary via its `Decodable in Js` codec, which reads the value at
    // its `Carrier` type (via `Js.as`) and lifts it to the Scala type.
    val decodable = Term.summon[result is Decodable in Js].or:
      halt(m"no way to read a ${Type[result].show} from a JavaScript boundary")

    // The instance found has a type of its own, whose `Self` is not seen to be `result`.
    ' {
        val decoder: result is Decodable in Js = $decodable
        decoder.decoded(Js($value))
      }
