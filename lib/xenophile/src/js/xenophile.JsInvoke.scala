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
import distillate.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

// The terminal materializer for JavaScript ecosystems (WebIDL, TypeScript): turns a fully-applied
// `Foreign` navigation into a real Scala.js dynamic call — `js.Dynamic.global.<owner>.<method>()` —
// decoded through the value's `Decodable in Js` codec. It is the JS analogue of `WasmInvoke`:
// where that emits a Wasm Component Model import (`witImportCall`), this emits the Scala.js dynamic
// interop nodes (`selectDynamic`/`applyDynamic` on `js.Dynamic`). Both are looked up in the
// *downstream* classpath by name, so this module needs no dependency on `scalajs-library` and still
// compiles for the JVM (the macro runs there); the call is lowered by Scala.js at link time.
//
// Like `WasmInvoke`, this v1 materializes nullary method calls (`receiver.method()`); argument
// marshalling through `Encodable in Js` is a follow-up, tracked alongside the `Wasm` form's.
object JsInvoke extends Materializer:
  def materialize[result: Lucid](navigated: Term of Foreign)(using Quotes): Term of result =
    def absent(name: Text): Nothing = halt(m"$name is not on the classpath")

    // The method a name stands for where it is not overloaded: the first of those so named.
    def first(name: Text, methods: List[Symbol.Method]): Symbol.Method =
      List.iterator(methods).nextOption().getOrElse(absent(name))

    // The `js.Dynamic` interop entry points, resolved from the downstream Scala.js library. Named
    // rather than referenced, so this module compiles without depending on `scalajs-library`.
    // `js.Dynamic.global` is an object, which is not itself a `js.Dynamic`: the property read
    // from it is selected with its own `selectDynamic`, and is one.
    val global = Symbol.Module.named("scala.scalajs.js.Dynamic.global".tt).or:
      absent("scala.scalajs.js.Dynamic.global".tt)

    val dynamic = Symbol.Class.named("scala.scalajs.js.Dynamic".tt).or:
      absent("scala.scalajs.js.Dynamic".tt)

    val selectDynamic = first("selectDynamic".tt, global.methods("selectDynamic".tt))
    val applyDynamic = first("applyDynamic".tt, dynamic.methods("applyDynamic".tt))

    // A concrete `js.Any` for the empty varargs element (an inferred one fails to resolve).
    val jsAny =
      Symbol.Class.named("scala.scalajs.js.Any".tt).or(absent("scala.scalajs.js.Any".tt)).tpe

    // `global.selectDynamic("name")`, yielding a `js.Dynamic`.
    def select(name: Text): Term = Term.Apply(global.ref.select(selectDynamic), Term(name.s))

    // `receiver.applyDynamic("method")()` — a nullary JS method call. The empty `js.Any*` argument
    // must be a `Term.Repeated` (concrete element type) ascribed with the method's own repeated
    // parameter type (`js.Any*`, not `Seq[js.Any]`, which reads as a single sequence value).
    val varargType =
      val clauses = List.iterator(applyDynamic.parameters).toList
      List.iterator(clauses.last).next().info

    def applyNullary(receiver: Term, method: Text): Term =
      Term.Apply
        ( Term.Apply(receiver.select(applyDynamic), Term(method.s)),
          Term.Typed(Term.Repeated(jsAny), varargType) )

    // The owner recorded on the navigation's `Select` names the type the method belongs to; for a
    // global JavaScript object (`Math`, `crypto`, …) that is the global property to read, so the
    // call is `global.<owner>.<method>()`.
    val (owner, function, _, _) = Xenophile.navigation(navigated)

    val call = applyNullary(select(owner), function)

    // The result crosses the boundary via its `Decodable in Js` codec, which reads the `js.Dynamic`
    // return value at its `Carrier` type (via `Js.as`) and lifts it to the Scala type.
    val decodable = Term.summon[result is Decodable in Js].or:
      halt(m"no way to read a ${Type[result].show} from a JavaScript boundary")

    '{$decodable.decoded(Js($call))}
