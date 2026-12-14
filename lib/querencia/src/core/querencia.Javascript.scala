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

import scala.quoted.*

import anticipation.*
import gesticulate.*
import gossamer.*
import prepositional.*
import turbulence.*
import xenophile.*
import zephyrine.*

object Javascript:
  // How a script is loaded: a classic script, which a `<script>` element or a service worker
  // loads with no further ceremony, or an ECMAScript module.
  enum Kind:
    case Script, Module

  // Compiles the quoted Scala to JavaScript with Scala.js, as the enclosing code is compiled,
  // so the script is a constant of the compiled program. The quote may refer only to
  // definitions of its own and to those of libraries which are compiled for Scala.js too: the
  // build passes their classpath with `-Xmacro-settings:querencia.manifest=…`, and the
  // compilation fails if it does not. Values cannot yet be spliced into the quote.
  inline def script(inline body: Quotes ?=> Expr[Unit]): Javascript =
    ${querencia.internal.compile('body, '{false})}

  inline def module(inline body: Quotes ?=> Expr[Unit]): Javascript =
    ${querencia.internal.compile('body, '{true})}

  // Serve a script as an HTTP `text/javascript` response body (paired with the `Streamable`
  // instance below).
  given media: Javascript is Media:
    extension (value: Javascript)
      def mediaType: MediaType = media"text/javascript"(charset = "UTF-8")

  given streamable: Javascript is Streamable by Text over Credit = script => Stream(script.source)

  // Renders a `Foreign.Expression` (built by navigating the DOM) to JavaScript source. The output
  // is intended to sit inside an HTML event-handler attribute, so string literals use single
  // quotes (to nest cleanly inside the attribute's double quotes).
  def serialize(expression: Foreign.Expression): Text = expression match
    case Foreign.Expression.Reference(name) =>
      name

    case Foreign.Expression.Select(target, member, _) =>
      t"${serialize(target)}.$member"

    case Foreign.Expression.Apply(target, arguments) =>
      t"${serialize(target)}(${arguments.map(serialize).join(t", ")})"

    case Foreign.Expression.Index(target, index) =>
      t"${serialize(target)}[${serialize(index)}]"

    case Foreign.Expression.Literal(value) =>
      literal(value)

  // A `Text`/`String` literal becomes a single-quoted JavaScript string; a `Boolean` becomes
  // `true`/`false`; numbers (including the Hypotenuse fixed-width types, boxed as `Int`/`Long`/…)
  // render verbatim through their `toString`.
  private def literal(value: Any): Text = value match
    case string: String   => quote(string.tt)
    case boolean: Boolean => if boolean then t"true" else t"false"
    case other            => Universal.toString(other).tt

  // A single-quoted JavaScript string literal, escaping backslash, single-quote and newlines.
  private def quote(text: Text): Text =
    val escaped =
      text.s.replace("\\", "\\\\").nn.replace("'", "\\'").nn.replace("\n", "\\n").nn
      . replace("\r", "\\r").nn.tt

    t"'$escaped'"

// A JavaScript program, as its source.
case class Javascript(kind: Javascript.Kind, source: Text)
