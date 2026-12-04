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
package cataclysm

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import murmuration.Iterator
import murmuration.map
import nomenclature.*
import prepositional.*
import rudiments.{all, at}
import spectacular.*
import vacuous.*
import cataclysm.Css.Outcome

object internal:
  // A private-use sentinel marks each substitution. NUL would be removed by the
  // parser's `.trim` (it is ≤ space), so a non-whitespace char is needed.
  private val sentinel: Char = 0xe000.toChar
  private val placeholder: Text = sentinel.show

  // The macro behind the `css"…"` interpolator. The literal parts are joined with a
  // sentinel char at each `$substitution`, parsed at compile time, and the parsed
  // `Css` is rebuilt as an `Expr` — a declaration value that is a lone sentinel
  // becomes the (type-checked) substitution, everything else is literal. A literal
  // declaration is validated like one read at runtime, so neither an unknown property
  // (`css"a { colour: red }"`) nor a bad value (`css"a { width: wide }"`) compiles. Each such
  // substitution's type must have a `Css.Convertible` whose VDS type is valid for that
  // property, so `css"a { color: $length }"` does not compile.
  //
  // A substitution within a selector is also permitted, but only of a `Name[CssClass]`
  // or a `Name[DomId]`, which render as the simple selectors `.class` and `#id`
  // respectively; so `css"$button { … }"` is a rule for the class `button`. Anywhere
  // else (a property name, an at-rule prelude, or mixed with literal property text) is
  // a compile error.
  //
  // NB: `Optional`'s `let`/`lay`/… are inline and crash `pickleQuotes` when used
  // around the quotes below, so this file branches on `Optional` with plain `match`.
  def expand[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions0: Term of Seq[Any] )
    ( using Quotes )
  :   Term of (Css | Css.Style) =

    // The substitutions which have not yet been placed, in the order they were written.
    var pending: List[Term of Any] = insertions0 match
      case Term.Varargs(insertions) => insertions
      case _                        => Nil

    val parts = Interpolation.decodeParts[parts]
    val joined: Text = parts.map(_.tt).join(placeholder)

    val css: Css =
      given Diagnostics = Diagnostics.omit

      given HaltTactic[Css.Error, Css] = new HaltTactic[Css.Error, Css]:
        // A validation error is raised, not aborted, so that reading at runtime can
        // accumulate them all; at compiletime the first one stops the expansion.
        override def record(error: Diagnostics ?=> Css.Error): Unit = abort(error)

        override def abort(error: Diagnostics ?=> Css.Error): Nothing =
          val cssError = error

          // Convert the parser's (line, column) coordinates to a character offset into
          // `joined`, whose substitution sentinels are one character wide. End-of-input
          // errors (an unterminated string or comment, say) clamp onto the last character.
          def lineStart(line: Int, from: Int): Int =
            if line == 0 then from else
              val next = joined.s.indexOf('\n', from)
              if next < 0 then from else lineStart(line - 1, next + 1)

          val offset =
            (lineStart(cssError.line.n0, 0) + cssError.column.n0)
            . min(joined.length - 1)
            . max(0)

          val position =
            Interpolation.sourcePosition
              ( parts, Interpolation.decodeOrigins[origins], 1, offset )

          halt(m"${cssError.bolt.label} invalid CSS: ${cssError.reason}", position)

      // Literal declarations are validated as they are parsed; one with a substitution
      // is left for `hole`, which checks its property against the substitution's type.
      CssParser.parse(Iterator(joined), validating = true, placeholder)

    def has(text: Text): Boolean = text.contains(sentinel)
    def lift(value: Text): Term of Text = '{${Term(value.s)}.tt}

    def next(): Term of Any = pending match
      case term :: more =>
        pending = more
        term

      case _ =>
        halt(m"a substitution is only allowed as a property value or in a selector")

    // The rendered text of the next substitution, type-checked against `property`.
    def hole(property: Text): Term of Text =
      val term = next()
      val position = term.underlying.position

      term match
        case '{$value: tpe} =>
          val convertible = Term.summon[(? >: tpe) is Css.Convertible].or:
            halt(m"${Type[tpe].show} cannot be used as a CSS value", position)

          propertyIssue(property, topicOf(convertible)).let(halt(_, position))
          '{$convertible.value($value)}

        case _ =>
          halt(m"the substitution could not be read")

    // The selector fragment for the next substitution, which must be a name: a
    // `Name[CssClass]` renders as `.class` and a `Name[DomId]` as `#id`.
    def selectorFragment(): Term of Text =
      val term = next()
      val position = term.underlying.position

      if term.tpe <:< Type[Name[CssClass]] then '{(${Term(".")} + ${term.narrow[Text]}.s).tt}
      else if term.tpe <:< Type[Name[DomId]] then '{(${Term("#")} + ${term.narrow[Text]}.s).tt}
      else halt(m"only a CSS class or DOM id may be substituted in a selector", position)

    // Rebuild a selector containing substitutions: split its rendered text at each
    // sentinel and interleave the (name-typed) holes between the literal segments.
    def assembleSelector(text: Text): Term of SelectorList =
      // A single documented stdlib view: this macro walks the segments with the stdlib `head`
      // and `tail`, total here because `cut` always yields at least one segment.
      val segments = text.cut(placeholder).stdlib
      var acc: Term of String = Term(segments.head.s)

      for segment <- segments.tail do acc = '{$acc + ${selectorFragment()}.s + ${Term(segment.s)}}

      '{SelectorList.unsafeRead($acc.tt)(using Unsafe)}

    // The (type-checked) value of a declaration: a lone sentinel becomes the typed
    // substitution; a substitution mixed with literal text, or in the property name,
    // is an error. Shared by the stylesheet (`Css`) and inline-style (`Css.Style`) builds.
    def declarationValue(property: Text, value: Text): Term of Text =
      if has(property) then
        halt(m"a substitution may only be a property value, not a property name")
      else if value == placeholder then
        hole(property)
      else if has(value) then
        halt(m"a substitution must be a whole property value, not mixed with text")
      else
        lift(value)

    def listExpr(nodes: List[Css.Node]): Term of List[Css.Node] =
      Term.list(nodes.map(nodeExpr))

    def nodeExpr(node: Css.Node): Term of Css.Node = node match
      case Css.Node.Rule(selector, body) =>
        val selectorExpr: Term of SelectorList =
          if has(selector.show) then assembleSelector(selector.show)
          else '{SelectorList.unsafeRead(${lift(selector.show)})(using Unsafe)}

        '{Css.Node.Rule($selectorExpr, ${listExpr(body)})}

      case Css.Node.Declaration(property, value) =>
        '{Css.Node.Declaration(${lift(property)}, ${declarationValue(property, value)})}

      case Css.Node.At(name, prelude, body) =>
        if has(name) || has(prelude) then
          halt(m"a substitution may only be a property value, not part of an at-rule")

        (body: @unchecked) match
          case Unset =>
            '{Css.Node.At(${lift(name)}, ${lift(prelude)}, Unset)}

          case nodes: List[Css.Node] @unchecked =>
            '{Css.Node.At(${lift(name)}, ${lift(prelude)}, ${listExpr(nodes)})}

    def isDeclaration(node: Css.Node): Boolean = node match
      case Css.Node.Declaration(_, _) => true
      case _                          => false

    // A bare declaration in inline-style position, e.g. `("color", $value)`.
    def stylePair(node: Css.Node): Term of (Text, Text) = node match
      case Css.Node.Declaration(property, value) =>
        '{(${lift(property)}, ${declarationValue(property, value)})}

      case _ =>
        halt(m"only declarations may appear in an inline style")

    // Detect the kind of CSS from its content: top-level declarations with no selector
    // or at-rule are an inline style set (`Css.Style`); anything with a rule or at-rule
    // is a stylesheet (`Css`). The `transparent inline` interpolator returns whichever.
    val result: Term of (Css | Css.Style) =
      if !css.rules.nil && css.rules.all(isDeclaration)
      then '{Css.Style.of(${Term.list(css.rules.map(stylePair))})}
      else '{Css(${listExpr(css.rules)})}

    if !pending.nil
    then halt(m"a substitution is only allowed as a property value or in a selector")

    result

  // Compile-time machinery behind the `Css.Style(borderWidth = …, color = …)`
  // dynamic constructor. Each named parameter's camelCase label becomes a
  // kebab-case property name; the value's type must have a `Css.Convertible`
  // instance (which both renders it and tags it with a value-definition-syntax
  // type); and that type is checked against the property's grammar, so e.g.
  // `Css.Style(color = 4.0*Px)` and `Css.Style(notAProperty = …)` fail to compile.
  def style(properties: Term of Seq[(Label, Any)])(using Quotes): Term of Css.Style =
    def recur(terms: List[Term of (Label, Any)]): List[Term of (Text, Text)] = terms match
      case term :: more => term match
        case '{type key <: Label; ($key: key, $value: value)} =>
          val convertible = Term.summon[value is Css.Convertible].or:
            halt(m"no CSS value is available for this property's value")

          val name = key.term.value.or(halt(m"the property name must be a literal"))
          val property = name.tt.uncamel.kebab
          propertyIssue(property, topicOf(convertible)).let(halt(_))

          '{(${Term(property)}, $convertible.value($value))} :: recur(more)

        case _ =>
          Nil

      case _ =>
        Nil

    properties match
      case Term.Varargs(terms) => '{Css.Style.of(${Term.list(recur(terms))})}
      case _                   => '{Css.Style.of(Nil)}

  // The VDS type a `Css.Convertible` instance tags its values with (or "" if none).
  def topicOf(convertible: Term)(using Quotes): Text =
    def refinements(tpe: Type): Map[Text, Type] = tpe.dealias match
      case Type.Refinement(parent, name, member) =>
        Map.define(refinements(parent), name, member)

      case Type.Intersection(left, right) =>
        Map.concat(refinements(left), refinements(right))

      case _ =>
        Map()

    val members = Map.concat(refinements(convertible.tpe), refinements(convertible.tpe.widen))

    members.at(t"Topic").lay(t""):
      case Type.Constant(name: String) => name.tt
      case _                           => t""

  // A canonical instance of a value type, used to probe a property's grammar.
  private def sample(topic: Text): Optional[Text] = topic match
    case t"length"     => t"1px"
    case t"color"      => t"#000000"
    case t"percentage" => t"1%"
    case t"number"     => t"1.5"
    case t"integer"    => t"1"
    case t"time"       => t"1s"
    case t"angle"      => t"1deg"
    case t"flex"       => t"1fr"
    case _             => Unset

  // `Unset` if a value of VDS type `topic` is acceptable for `property`; otherwise
  // a `Message` describing why not (unknown property, or wrong value type).
  def propertyIssue(property: Text, topic: Text): Optional[Message] =
    PropertyDef.of(property).lay(m"$property is not a known CSS property"): definition =>
      // A wildcard topic (the CSS-wide keywords) is valid for any known property.
      if topic == t"*" then Unset
      else sample(topic).lay(Unset):
        sampleText =>
          val outcome = safely(Css.Syntax.Matcher.check(definition, sampleText))

          if outcome.or(Outcome.Unsupported(Nil)) == Outcome.Invalid
          then m"a $topic value is not valid for the $property property"
          else Unset
