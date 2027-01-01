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
package contextual

import scala.language.dynamics
import scala.quoted.{Expr, Quotes}

import fulminate.*
import gigantism.*
import murmuration.*
import prepositional.*
import vacuous.*

object Interpolation:
  def buildMapping(sourceText: String, value: String): Int -> Int =
    val arr = Array.allocate[Int](Primitive.length(value) + 1)
    var srcIdx = 0
    var valIdx = 0

    while valIdx < Primitive.length(value) do
      arr(valIdx) = srcIdx

      val srcChar =
        if srcIdx < Primitive.length(sourceText)
        then Primitive.charAt(sourceText, srcIdx)
        else '\u0000'

      val valChar = Primitive.charAt(value, valIdx)

      val isDollarEscape =
        srcChar == '$' &&
          srcIdx + 1 < Primitive.length(sourceText) &&
          Primitive.charAt(sourceText, srcIdx + 1) == '$' &&
          valChar == '$'

      val isUnicodeEscape =
        srcChar == '\\' &&
          srcIdx + 5 < Primitive.length(sourceText) &&
          Primitive.charAt(sourceText, srcIdx + 1) == 'u' &&
          valChar != '\\'

      if isDollarEscape then srcIdx += 2
      else if isUnicodeEscape then srcIdx += 6
      else srcIdx += 1 // identity or defensive fallback

      valIdx += 1

    arr(Primitive.length(value)) = srcIdx
    val mapping: Array[Int]^{} = Array.freeze(arr)

    i =>
      if i < 0 then 0
      else if i < mapping.length then mapping.readUnchecked(i)
      else mapping.readUnchecked(mapping.length - 1)

  // Each literal part's (start, end) range in the source file. If there are not as many as
  // `count`, every part falls back to (0, 0), so errors land at the macro call site instead of
  // at random positions.
  def literalOrigins(context: Term of StringContext, count: Int)(using Quotes): List[(Int, Int)] =
    val origins = context.parts.map: part => (part.position.start, part.position.end)

    if List.size(origins) == count then origins else List.fill(count)((0, 0))

  // Decode a type-level `Transport` tuple of string-literal types back into the parts. The
  // tuple is built innermost-first by `transportType`, so it holds the parts in reverse;
  // prepend-accumulation restores source order.
  def decodeParts[parts <: Tuple: Lucid](using Quotes): List[String] =
    def recur(tuple: Type, parts: List[String]): List[String] = tuple match
      case '[head *: tail] => Type[head].dealias match
        case Type.Constant(part: String) => recur(Type[tail], part :: parts)

        case _ =>
          halt(m"an interpolator's parts are string-literal types")

      case _ =>
        parts

    recur(Type[parts], Nil)

  // Decode a type-level `Origins` tuple of (start, end) constant-integer pairs, as encoded by
  // `Interpolation.apply`. Like `Transport`, the tuple holds the origins in reverse.
  // Unrecognized elements decode as (0, 0), the "unknown origin" marker.
  def decodeOrigins[origins <: Tuple: Lucid](using Quotes): List[(Int, Int)] =
    def recur(tuple: Type, origins: List[(Int, Int)]): List[(Int, Int)] = tuple match
      case '[head *: tail] =>
        val pair = Type[head].dealias match
          case Type.Applied(_, Type.Constant(start: Int), Type.Constant(end: Int)) => (start, end)
          case _                                                                   => (0, 0)

        recur(Type[tail], pair :: origins)

      case _ =>
        origins

    recur(Type[origins], Nil)

  // Translate a parser character offset into an "assembled" input — the literal parts joined
  // with `substitutionWidth` characters standing in for each substitution — to a source-file
  // position of at least one character. Escape sequences whose source spelling is longer than
  // their value (`$$`, `\uHHHH`) are compensated for with `buildMapping`. Falls back to the
  // whole macro expansion when the offset lies in a substitution gap or the part's origin is
  // unknown.
  def sourcePosition
    ( parts:             List[String],
      origins:           List[(Int, Int)],
      substitutionWidth: Int,
      offset:            Int,
      length:            Int = 1 )
    ( using Quotes )
  :   Position =

    val expansion = Position.expansion
    val content: String | Null = expansion.content.lay[String | Null](null): text => text
    val partVector = List.iterator(parts).toVector
    val originVector = List.iterator(origins).toVector

    var acc = 0
    var i = 0

    while i < partVector.length && i < originVector.length do
      val part = partVector(i)
      val start = originVector(i)(0)

      if offset >= acc && offset < acc + Primitive.length(part) && start > 0 && content != null then
        val upper = (start + Primitive.length(part)*6 + 16).min(Primitive.length(content))
        val mapping = buildMapping(Primitive.substring(content, start, upper), part)
        val inPart = offset - acc
        val endIn = (inPart + length.max(1)).min(Primitive.length(part))
        val rawStart = (start + mapping(inPart)).max(start)
        val rawEnd = (start + mapping(endIn)).max(rawStart + 1)
        return expansion.span(rawStart, rawEnd)

      acc += Primitive.length(part) + substitutionWidth
      i += 1

    expansion

  def apply[topic: Lucid](context: Term of StringContext): Macro[Interpolation of topic] =
    val parts: List[String] =
      context.value.or(halt(m"the interpolated string is not a literal")).parts.to(List)

    val partOrigins: List[(Int, Int)] = literalOrigins(context, List.size(parts))

    // The tuple terminator must be `scala.EmptyTuple.type` itself. Bare `EmptyTuple.type` would
    // name the `proscenium` prelude's *export forwarder*, which is a (nullary) method, not the
    // `scala` object, so its singleton type is a `TermRef` to a method rather than the module's
    // singleton. A tuple ending in that type still conforms to `Tuple`, but `constValueTuple` (and
    // every other `EmptyTuple`-terminated match type) fails to see the end of the tuple, so call
    // sites report "Tuple element types must be known at compile time".
    def transportType(parts: List[String], tuple: Type = Type[scala.EmptyTuple.type]): Type =
      parts match
        case head :: tail =>
          transportType(tail, Type.Applied(Type[*:], Type.Constant(head), tuple))

        case _ =>
          tuple

    def originsType(origins: List[(Int, Int)], tuple: Type = Type[scala.EmptyTuple.type]): Type =
      origins match
        case (start, end) :: tail =>
          val pair = Type.Applied(Type[Tuple2], Type.Constant(start), Type.Constant(end))
          originsType(tail, Type.Applied(Type[*:], pair, tuple))

        case _ =>
          tuple

    transportType(parts).absolve match
      case '[type transport <: Tuple; transport] =>
        originsType(partOrigins).absolve match
          case '[type origins <: Tuple; origins] =>
            Universal.cast[Expr[Interpolation of topic]]:
              // The quoted instance's abstract type members (`topic`, `transport`, `origins`)
              // acquire spurious universal capture annotations under capture checking, so the
              // inferred `Expr` type does not match the declared return type. The generated code
              // is pure plumbing, so the `Expr` is re-typed to the expected interface.
              ' {
                  new Interpolation():
                    type Topic = topic
                    type Transport = transport
                    type Origins = origins
                }

trait Interpolation extends scala.caps.Pure:
  type Topic
  type Transport <: Tuple
  type Origins <: Tuple

  transparent inline def apply(inline insertions: Any*)(using Topic is Interpolable): Topic =
    summon[Topic is Interpolable].interpolate[Transport, Origins](insertions*)

  transparent inline def unapply(using extrapolable: Topic is Extrapolable)(scrutinee: Topic): Any =
    extrapolable.extrapolate[Transport, Origins](scrutinee)
