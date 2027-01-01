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
import distillate.*
import fulminate.*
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
  // compilation fails if it does not. A value of the code around the quote is spliced into it
  // with `embed`, and is written into the script when the script is made, not when it is
  // compiled.
  //
  // A script is compiled for where it is to run, and may call only what the platform has
  // there: `script` and `module` are for a page, whose global is a `Window`, and `worker`,
  // a classic script as `script` is, is for a service worker.
  inline def script(inline body: Quotes ?=> Expr[Unit]): Javascript =
    ${querencia.internal.compile('body, '{false}, '{"Window"})}

  inline def module(inline body: Quotes ?=> Expr[Unit]): Javascript =
    ${querencia.internal.compile('body, '{true}, '{"Window"})}

  inline def worker(inline body: Quotes ?=> Expr[Unit]): Javascript =
    ${querencia.internal.compile('body, '{false}, '{"ServiceWorker"})}

  // Splices a value of the code around a quote into a script: `${Javascript.embed(name)}`.
  // The value crosses as JSON which the browser parses itself, so the script carries no
  // parser. This is only ever read by `script` and `module`, which find it in the quote and
  // compile it away, so it is never called.
  def embed[value](value: value)
    ( using encodable: value is Encodable in Js,
            decodable: value is Decodable in Js,
            quotes:    Quotes )
  :   Expr[value] =

    panic(m"a value was embedded in a quote which was not compiled to JavaScript")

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

    // A member of `Optional` is a test for `null`, which `undefined` passes too.
    case Foreign.Expression.Select(target, member, "Optional") =>
      if member == "absent" then t"(${serialize(target)} == null)"
      else t"(${serialize(target)} != null)"

    case Foreign.Expression.Select(target, member, _) =>
      t"${serialize(target)}.$member"

    case Foreign.Expression.Apply(Foreign.Expression.Select(target, member, "Optional"), terms) =>
      val value: Text = serialize(target)

      // What is done with a value which is present is a function of it, called at once.
      def choice(absent: Text, present: Text): Text =
        t"(function (it) { return it == null ? $absent : $present; })($value)"

      if member == "or" then t"($value ?? ${serialize(terms(0))})"
      else if member == "let" then choice("null", applied(terms(0)))
      else choice(serialize(terms(0)), applied(terms(1)))

    case Foreign.Expression.Apply(target, arguments) =>
      t"${serialize(target)}(${arguments.map(serialize).join(", ")})"

    case Foreign.Expression.Index(target, index) =>
      t"${serialize(target)}[${serialize(index)}]"

    case Foreign.Expression.Literal(value) =>
      literal(value)

    case Foreign.Expression.Construct(name, arguments) =>
      t"new $name(${arguments.map(serialize).join(", ")})"

    case Foreign.Expression.Record(names, values) =>
      val members = names.zip(values).map: (name, value) => t"${quote(name)}: ${serialize(value)}"
      t"{${members.join(", ")}}"

  // What a function makes of a value which is present, where the value is the one the
  // script names `it`: the function is called here, with a foreign value of that name, and
  // what it navigates to from there is what is written.
  private def applied(function: Foreign.Expression): Text = function match
    case Foreign.Expression.Literal(lambda: scala.Function1[?, ?]) =>
      val subject: Foreign = Foreign.make(Foreign.Expression.Reference("it"))

      Universal.cast[Foreign => Any](lambda)(subject) match
        case foreign: Foreign => serialize(foreign.expr)
        case _: Unit          => "undefined"
        case other            => literal(other)

    case other =>
      serialize(other)

  // A `Text`/`String` literal becomes a single-quoted JavaScript string; a `Boolean` becomes
  // `true`/`false`; numbers (including the Hypotenuse fixed-width types, boxed as `Int`/`Long`/…)
  // render verbatim through their `toString`.
  private def literal(value: Any): Text = value match
    case string: String   => quote(string)
    case boolean: Boolean => if boolean then "true" else "false"
    case other            => Universal.toString(other)

  // A single-quoted JavaScript string literal, escaping backslash, single-quote and newlines.
  private def quote(text: Text): Text =
    val escaped =
      val escaped = Primitive.replace(Primitive.replace(text, "\\", "\\\\"), "'", "\\'")
      Primitive.replace(Primitive.replace(escaped, "\n", "\\n"), "\r", "\\r")

    t"'$escaped'"

// A JavaScript program, as its source.
case class Javascript(kind: Javascript.Kind, source: Text)

package embeddings:
  // Lets a value be spliced as `$name` rather than `${Javascript.embed(name)}`.
  given scriptEmbedding: [value]
  =>  ( encodable: value is Encodable in Js, decodable: value is Decodable in Js )
  =>  Quotes
  =>  Conversion[value, Expr[value]] =

    Javascript.embed(_)
