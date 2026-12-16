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
package querencia

import scala.language.dynamics

import anticipation.*
import hellenism.*
import honeycomb.*
import hypotenuse.*
import prepositional.*
import vacuous.*
import xenophile.*

// The `Browser` ecosystem: the web platform's foreign types, read with xenophile's
// `WebIdl.Dialect` from the WebIDL of its specifications (`/querencia/web.idl`, which
// `etc/update-web-idl.py` generates). `Browser` is a distinct ecosystem
// from the general `WebIdl` one so it owns the DOM's `Interface` (and so its `Foreign` values may
// render to JavaScript and serve as Honeycomb event handlers) without monopolising `WebIdl`.
//
// Everything that must be summonable lives here in `object Browser`: because `Browser` appears in
// each summoned type (`… in Browser`, `Foreign … from Browser`), this companion is in implicit
// scope at every use site, so no imports are needed to navigate the DOM or to render a handler.
//
// It is also where a new value of one of the platform's types is made, by that type's name:
// `Browser.Request(t"/macbeth")` is JavaScript's `new Request("/macbeth")`.
object Browser extends Dynamic:
  transparent inline def applyDynamic(name: String)(inline arguments: Any*): Foreign =
    ${Xenophile.constructed[Browser]('name, 'arguments)}

  // The object of a type's name, which has the members the type itself has:
  // `Browser.Notification.permission` is JavaScript's `Notification.permission`.
  transparent inline def selectDynamic(name: String): Foreign =
    ${Xenophile.statics[Browser]('name)}

  // `Interoperable` markers (mirroring `xenophile.WebIdl`, scoped to `Browser`) for the WebIDL
  // primitives, so Scala literal arguments convert to `Foreign` values of the right foreign type.
  given s8: (S8 is Interoperable in Browser of "s8") = Interoperable[S8, Browser, "s8"]()
  given s16: (S16 is Interoperable in Browser of "s16") = Interoperable[S16, Browser, "s16"]()
  given s32: (S32 is Interoperable in Browser of "s32") = Interoperable[S32, Browser, "s32"]()
  given s64: (S64 is Interoperable in Browser of "s64") = Interoperable[S64, Browser, "s64"]()
  given u8: (U8 is Interoperable in Browser of "u8") = Interoperable[U8, Browser, "u8"]()
  given u16: (U16 is Interoperable in Browser of "u16") = Interoperable[U16, Browser, "u16"]()
  given u32: (U32 is Interoperable in Browser of "u32") = Interoperable[U32, Browser, "u32"]()
  given u64: (U64 is Interoperable in Browser of "u64") = Interoperable[U64, Browser, "u64"]()
  given f32: (F32 is Interoperable in Browser of "f32") = Interoperable[F32, Browser, "f32"]()
  given f64: (F64 is Interoperable in Browser of "f64") = Interoperable[F64, Browser, "f64"]()

  // JavaScript has one type of number, and a Scala `Int` or `Double` is one.
  given int: (Int is Interoperable in Browser of "s32") = Interoperable[Int, Browser, "s32"]()

  given double: (Double is Interoperable in Browser of "f64") =
    Interoperable[Double, Browser, "f64"]()

  given boolean: (Boolean is Interoperable in Browser of "boolean") =
    Interoperable[Boolean, Browser, "boolean"]()

  // WebIDL's `DOMString`/`USVString`/`ByteString` all canonicalise to `string` in the dialect.
  given string: (Text is Interoperable in Browser of "string") =
    Interoperable[Text, Browser, "string"]()

  // A WebIDL `sequence<T>` corresponds to a Scala `List` of the element type.
  given sequence: [element, topic]
  =>  ( element is Interoperable in Browser of topic )
  =>  ( List[element] is Interoperable in Browser of ("sequence" over topic) ) =
    Interoperable[List[element], Browser, ("sequence" over topic)]()

  // WebIDL `null` (produced by reading a nullable `T?` as `T | null`) is the absent `Optional`.
  given nullable: (Unset.type is Interoperable in Browser of Unset) =
    Interoperable[Unset.type, Browser, Unset]()

  // A WebIDL nullable `T?` (read as `T | null`) corresponds to a Scala `Optional`. The `Mandatable`
  // constraint identifies the mandatory type `inner`, so the instance applies only to genuine
  // optionals and never competes with `inner`'s instance.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner, topic]
  =>  ( inner is Interoperable in Browser of topic )
  =>  ( value is Interoperable in Browser of Optional[topic] ) =
    Interoperable[value, Browser, Optional[topic]]()

  // An address is a `URL` to the browser, made of its text, and is passed as that text
  // where text is wanted, which is how the platform takes one: so the address of any
  // library which says what its text is may be given.
  given url: [url: Abstractable across Urls to Text]
  =>  ( url is Constructible in Browser of "URL" by Text ) =
    Constructible(_.generic)

  // The DOM definitions: the bundled WebIDL on the classpath. Summoned by the navigation macro.
  given interface: (Interface in Browser at "/querencia/web.idl") =
    Interface[Browser](cp"/querencia/web.idl")

  // The Honeycomb bridge: a foreign DOM expression is a valid scripting attribute value (e.g. for
  // `onclick`), rendered to JavaScript when the page is shown. Scoped to `Browser`, so a `Foreign`
  // from another ecosystem (TypeScript, WIT) cannot be used as an event handler.
  given scripting: ((Foreign from Browser) is Attributive to Whatwg.Scripting) =
    (key, value) => (key, Javascript.serialize(value.expr))

  // The browser globals, as foreign values rooted at their JavaScript identifiers (`document`,
  // `window` — lowercase, distinct from the WebIDL interface names `Document`/`Window`, which is
  // why they are constructed directly rather than via `Foreign["Document", Browser]`, whose
  // reference is the type name).
  //
  // They are inline so that a navigation from one of them is written out where it is used: a
  // script compiled for the browser makes each step of it as a JavaScript operation, and must
  // see which global it begins from.
  transparent inline def document: Foreign of "Document" from Browser =
    Universal.cast[Foreign of "Document" from Browser]:
      Foreign.make(Foreign.Expression.Reference("document".tt))

  transparent inline def window: Foreign of "Window" from Browser =
    Universal.cast[Foreign of "Window" from Browser]:
      Foreign.make(Foreign.Expression.Reference("window".tt))

  // The global of a service worker, which JavaScript names `self`. It is found only in a
  // script compiled for one, with `Javascript.worker`, as `document` and `window` are found
  // only in a script for a page.
  transparent inline def worker: Foreign of "ServiceWorkerGlobalScope" from Browser =
    Universal.cast[Foreign of "ServiceWorkerGlobalScope" from Browser]:
      Foreign.make(Foreign.Expression.Reference("self".tt))

  // A promise of the value of a block, which is run at once, as far as the first promise it
  // waits for. Within the block, and not within a function written in it, a promise may be
  // waited for with `await`.
  //
  // It is not named `async`, as the block which Parasite runs concurrently is, because both
  // are names of the `soundness` package, which has room for one.
  transparent inline def promise[result](inline body: result): Foreign =
    ${Xenophile.async[Browser, result]('body)}

trait Browser extends Ecosystem:
  type Grammar = WebIdl.Dialect.type

  // In a script compiled for the browser, a navigation is made with Scala.js's dynamic calls.
  type Emission = "xenophile.Js$Invoke"
