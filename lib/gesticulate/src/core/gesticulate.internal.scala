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
package gesticulate

import scala.collection.immutable.Seq
import scala.compiletime.asMatchable
import scala.quoted.{Type, *}

import anticipation.*
import contingency.*
import denominative.*
import denominative.dysasymptotics.linearSize
import fulminate.*
import gigantism.*
import gossamer.*
import rudiments.*
import vacuous.*

import caseSensitivity.caseInsensitive
import proximities.levenshteinProximity

object internal:
  // Validation runs at macro-expansion time, so it must not reflectively
  // touch other classes in this same Mill module — when zinc batches the
  // macro implementation, its caller, and any class it would call (here
  // `Media`) into one recompile, the macro classloader cannot resolve a
  // sibling class. Keep this self-contained: only depend on classes from
  // other modules (anticipation/gossamer/fulminate/vacuous), never on
  // gesticulate's own types.
  // The registered media types, from the string table compiled from the IANA registry at build
  // time (`MediaTypeData`).
  private lazy val systemMediaTypes: Set[Text] =
    scala.Range(0, MediaTypeData.registered.length)
    . map(MediaTypeData.registered.readUnchecked(_).tt)
    . to(Set)

  private val validGroups: Set[Text] =
    Set
      ( t"application", t"audio", t"image", t"message", t"multipart",
        t"text", t"video", t"font", t"example", t"model", t"haptics" )

  private val specials: Set[Char] =
    Set('(', ')', '<', '>', '@', ',', ';', ':', '\\', '"', '/', '[', ']', '?', '=', '+')

  def validateLiteral(text: Text): Optional[Message] =
    val parts: List[Text] = text.cut(t";").map(_.trim)

    parts.absolve match
      case Nil          => m"empty media type"
      case basic :: _   => validateBasic(basic)

  private def validateBasic(basic: Text): Optional[Message] =
    basic.cut(t"/").absolve match
      case List(group, subtype) =>
        val groupLower = group.lower

        if !validGroups.has(groupLower) then m"$group is not a valid media group"
        else validateSubtype(groupLower, subtype)

      case _ =>
        m"a media type must have exactly one '/' character"

  private def validateSubtype(group: Text, subtype: Text): Optional[Message] =
    // The full subtype may be a `main+suffix` (e.g. `svg+xml`); the
    // character check applies to each segment individually since `+`
    // is itself a separator, not a body character.
    val segments: List[Text] = subtype.cut(t"+")

    // `or` is by-name, so the scan stops at the first segment with an offending character.
    val badChar: Optional[Char] = segments.fuse(Unset: Optional[Char]):
      state.or(next.chars.seek { c => c.isWhitespace || c.isControl || specials.has(c) })

    badChar.absolve match
      case char: Char =>
        m"$char is not a valid character in a media-type subtype"

      case Unset =>
        val main: Text = segments.absolve match
          case segment :: _ => segment
        val isStandard =
          !main.starts(t"vnd.") && !main.starts(t"prs.") &&
            !main.starts(t"x.") && !main.starts(t"x-")

        if !isStandard then Unset
        else
          val canonical: Text = t"$group/${subtype.lower}"

          if systemMediaTypes.nil || systemMediaTypes.has(canonical) then Unset
          else
            // `minimize` is `Unset` only on an empty set, which the guard above excludes,
            // so this `let` always fires — and its `Optional` result is the branch's type.
            systemMediaTypes.minimize(_.proximity(canonical)).let: suggestion =>
              m"$canonical is not a registered media type; did you mean $suggestion?"

  // Checks the literal of a `Media["…"]` pattern as the `media"…"` interpolator checks its own.
  inline def check[label <: Label]: Unit = ${checkLabel[label]}

  def checkLabel[label <: Label: Type]: Macro[Unit] =
    import quotes.reflect.*

    validateLiteral(labelName[label]).let(halt(_))
    '{()}

  private def labelName[label <: Label: Type](using Quotes): Text =
    import quotes.reflect.*

    // Capture checking can wrap a singleton string type in an `@caps.internal.inferred`
    // `AnnotatedType`; strip any such annotations before reading the constant.
    def strip(repr: TypeRepr): TypeRepr = repr.asMatchable match
      case AnnotatedType(underlying, _) => strip(underlying)
      case other                        => other

    strip(TypeRepr.of[label].dealias).asMatchable match
      case ConstantType(StringConstant(value)) => value.tt
      case _                                   => halt(m"the media type must be a string literal")

  // Typed as an `Option`, not as `Nothing`, and not transparent: a pattern's `unapply` must have
  // an extractor's result type for the typer to accept it, and the error is then reported when
  // this is expanded.
  inline def undetectable[label <: Label, floor, access]: Option[Nothing] =
    ${undetectableMacro[label, floor, access]}

  def undetectableMacro[label <: Label: Type, floor: Type, access: Type]: Macro[Option[Nothing]] =
    import quotes.reflect.*

    val name: Text = labelName[label]
    val floor: Text = TypeRepr.of[floor].typeSymbol.name.tt

    val content: Text =
      if TypeRepr.of[access].typeSymbol.name == "Probe" then t"a stream"
      else t"random-access content"

    halt:
      m"""
        $name cannot be detected in $content here: no `Detectable` for it which establishes at
        least $floor is in scope
      """

  def mediaInterpolator[parts <: Tuple: Type](insertions: Expr[Seq[Any]]): Macro[MediaType] =
    import quotes.reflect.*

    def recur[tuple: Type](strings: List[String]): List[String] = Type.of[tuple] match
      case '[head *: tail] =>
        recur[tail]
          ( TypeRepr.of[head].literal[String]
            . or(halt(m"an interpolator's parts are string-literal types")) :: strings )

      case _               => strings

    val parts = recur[parts](Nil)
    if parts.size != 1 then halt(m"a media type literal cannot have substitutions")

    val raw: String = parts.absolve match
      case part :: _ => part

    internal.validateLiteral(raw.tt).let(halt(_))

    // `validateLiteral` checks the group, the subtype and the registry; the suffixes and the
    // parameters are checked only by the parser, so a literal it would reject halts here too.
    recover:
      case error: MediaType.Error => halt(error.message)

    . protect(Media.parse(raw.tt))

    '{Media.unsafeParse(${Expr(raw)}.tt)(using Unsafe)}
