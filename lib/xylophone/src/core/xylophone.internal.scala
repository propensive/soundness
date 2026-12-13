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
package xylophone

import java.lang as jl

import scala.collection.immutable.Seq
import scala.collection.immutable.VectorMap
import scala.language.dynamics
import scala.quoted.{Expr, Quotes}
import scala.{annotation, caps}

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import zephyrine.*
import murmuration.to

import rudiments.sortingAlgorithms.timsort

object internal:
  // What a rejected substitution is, and what an attribute takes, in words a reader can act on:
  // the type of the value as it would be written, without the name of the `val` it came from,
  // and the kind of the attribute by its name, not by the form the compiler prints of its type.
  private[xylophone] def described(tpe: Type)(using Quotes): Text =
    val name: String = tpe.widen.dealias.symbol.lay("")(_.name.s)

    val shown: String =
      if name.isEmpty || name.startsWith("<") || name.contains("$") then tpe.widen.show.s else name

    ((if "AEIOUaeiou".indexOf(shown.charAt(0)) >= 0 then "an " else "a ")+shown).tt

  private[xylophone] def kind(tpe: Type)(using Quotes): Text =
    tpe.dealias.symbol.lay("")(_.name.s) match
      case "Url"                           => t"a URL"
      case "Integral"                      => t"an integer"
      case "PositiveInt"                   => t"a positive integer"
      case "Decimal"                       => t"a number"
      case "Presence" | "Switch" | "Truth" => t"a Boolean"
      case "Textual"                       => t"text"
      case "Id"                            => t"an identifier"
      case "Ids"                           => t"identifiers"
      case "CssClassList"                  => t"CSS class names"
      case "Css"                           => t"CSS declarations"

      case name =>
        // The words of the kind's name, as `ButtonType` is `a button type`.
        val words = name.replaceAll("([a-z0-9])([A-Z])", "$1 $2").nn.toLowerCase.nn

        val article =
          if words.nonEmpty && "aeiou".indexOf(words.charAt(0)) >= 0 then "an " else "a "

        (if words.isEmpty then "another kind of value" else article+words).tt

  // The holes a parse reported, in the order of their positions. A position reported more than
  // once keeps the hole it was given last: the list has the latest first, and the sort is
  // stable, so the first hole of each position is the one to take.
  private def arranged(holes: List[(Ordinal, Xml.Hole)]): List[Xml.Hole] =
    def recur(todo: List[(Ordinal, Xml.Hole)], last: Optional[Ordinal]): List[Xml.Hole] =
      todo match
        case (ordinal, hole) :: tail =>
          if last == ordinal then recur(tail, last) else hole :: recur(tail, ordinal)

        case Nil =>
          Nil

    recur(holes.order(_(0)), Unset)

  def extractor[parts <: Tuple: Lucid, origins <: Tuple: Lucid](scrutinee: Term of Xml)
  :   Macro[Extrapolation[Xml]] =

    val parts: List[String] = Interpolation.decodeParts[parts]

    abortive:
      var holes: List[(Ordinal, Xml.Hole)] = Nil
      def capture(ordinal: Ordinal, hole: Xml.Hole) = holes ::= (ordinal, hole)

      given XmlSchema = XmlSchema.Freeform

      val generic: Tag = Tag.root(Set())
      val xml: Xml = Xml.parse(Iterator(parts.map(_.tt).join(t"\u0000")), generic, capture(_, _))

      // The holes yet to be met: the walk is shared by the local defs below.
      var pending: List[Xml.Hole] = arranged(holes)

      def nextHole(): Xml.Hole = pending match
        case hole :: rest => pending = rest; hole
        case Nil          => halt(m"too few holes")

      var index: Int = -1

      var types: List[Type] = Nil

      // The array of extracts is mutable, so its type captures: it is a term known by a bound.

      def checkText
        ( array: Term of (? <: scala.Array[Any]), pattern: Xml.Text, scrutinee: Term of Xml.Text )
      :   Term of Boolean =

        '{${Term(pattern.text)} == $scrutinee.text}

      def checkComment
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml.Comment,
          scrutinee: Term of Xml.Comment )
      :   Term of Boolean =

        '{${Term(pattern.text)} == $scrutinee.text}

      def checkCdata
        ( array: Term of (? <: scala.Array[Any]), pattern: Xml.Cdata, scrutinee: Term of Xml.Cdata )
      :   Term of Boolean =

        '{${Term(pattern.text)} == $scrutinee.text}

      def checkPi
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml.ProcessingInstruction,
          scrutinee: Term of Xml.ProcessingInstruction )
      :   Term of Boolean =

        '{${Term(pattern.target)} == $scrutinee.target && ${Term(pattern.data)} == $scrutinee.data}

      def checkHeader
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml.Header,
          scrutinee: Term of Xml.Header )
      :   Term of Boolean =

        val encoding: Term of Boolean =
          if pattern.encoding.absent then '{$scrutinee.encoding.absent}
          else '{$scrutinee.encoding == ${Term(Universal.cast[Text](pattern.encoding))}}

        val standalone: Term of Boolean =
          if pattern.standalone.absent then '{$scrutinee.standalone.absent}
          else '{$scrutinee.standalone == ${Term(Universal.cast[Boolean](pattern.standalone))}}

        '{${Term(pattern.version)} == $scrutinee.version && $encoding && $standalone}

      def checkFragment
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml.Fragment,
          scrutinee: Term of Xml.Fragment )
      :   Term of Boolean =

        val children = '{$scrutinee.nodes}

        def elements(index: Int)(expr: Term of Boolean): Term of Boolean =
          if index == pattern.nodes.length then expr else
            val expr2 =
              descend(array, pattern.nodes(index), '{$children(${Term(index)}): Xml}, '{true})

            elements(index + 1)('{$expr && $expr2})

        elements(0):
          '{$scrutinee.nodes.length == ${Term(pattern.nodes.length)}}

      def checkElement
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml.Element,
          scrutinee: Term of Xml.Element )
      :   Term of Boolean =

        def attributes(todo: List[Text])(expr: Term of Boolean): Term of Boolean = todo match
          case Nil => expr

          case "\u0000" :: tail =>
            index += 1
            types ::= Type[Map[Text, Text]]
            nextHole()
            val keys = pattern.attributes.keys.to[List].map(Term(_))
            val others: Term of Iterable[Text] = '{scala.List(${Term.variadic[Text](keys)}*)}

            ' {
                $expr &&
                  { $array(${Term(index)}) = (${scrutinee}.attributes -- $others).toMap; true }
              }

          case head :: tail =>
            attributes(tail):
              val picked = Attributes.pick(pattern.attributes, head).s

              val boolean: Term of Boolean = picked.absolve match
                case "\u0000" =>
                  index += 1
                  types ::= Type[Text]
                  nextHole()

                  // An element without the attribute does not match, so the attribute is looked
                  // for before it is read: `pick` throws for a key which is not there.
                  ' {
                      Attributes.holds
                        (Universal.cast[Attributes]($scrutinee.attributes), ${Term(head)}) &&
                        {
                          $array(${Term(index)}) =
                            Attributes.pick
                              ( Universal.cast[Attributes]($scrutinee.attributes), ${Term(head)} )

                          true
                        }
                    }

                case text: Text =>
                  ' {
                      Attributes.holds
                        (Universal.cast[Attributes]($scrutinee.attributes), ${Term(head)}) &&
                        Attributes.pick
                          ( Universal.cast[Attributes]($scrutinee.attributes),
                            ${Term(head)} ) ==
                        ${Term(text)}
                    }

              '{$expr && $boolean}

        val attributesChecked =
          attributes(Attributes.keys(pattern.attributes).to[List])('{true})

        // The children access is quoted in one piece: splicing a `val children` Expr gives
        // the frozen array a reach capture (`children*.rd`) that cannot subsume into the
        // read shim's `any.rd` receiver.
        def elements(index: Int)(expr: Term of Boolean): Term of Boolean =
          if index == pattern.children.length then expr else
            val expr2 =
              descend
                ( array,
                  pattern.children.readUnchecked(index),
                  '{$scrutinee.children.readUnchecked(${Term(index)}): Xml},
                  '{true} )

            elements(index + 1)('{$expr && $expr2})

        val elementsChecked = elements(0):
          ' {
              ${Term(pattern.label)} == $scrutinee.label &&
                $scrutinee.children.length == ${Term(pattern.children.length)}
            }

        '{$attributesChecked && $elementsChecked}

      def descend
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Xml,
          scrutinee: Term of Xml,
          expr:      Term of Boolean )
      :   Term of Boolean =

        pattern match
          case Xml.Comment("\u0000") =>
            // Comment, CDATA and processing-instruction holes are not emitted
            // by the parser's callback, so they have no `holes`/`iterator`
            // entry; only `index` advances to address the `extracts` slot.
            index += 1
            types ::= Type[Text]

            ' {
                $expr && $scrutinee.isInstanceOf[Xml.Comment] &&
                  {
                    $array(${Term(index)}) = Universal.cast[Xml.Comment]($scrutinee).text
                    true
                  }
              }

          case Xml.ProcessingInstruction("\u0000", t"") =>
            index += 1
            types ::= Type[Xml.ProcessingInstruction]

            ' {
                $expr && $scrutinee.isInstanceOf[Xml.ProcessingInstruction] &&
                  { $array(${Term(index)}) = $scrutinee; true }
              }

          case Xml.Cdata("\u0000") =>
            index += 1
            types ::= Type[Text]

            ' {
                $expr && $scrutinee.isInstanceOf[Xml.Cdata] &&
                  { $array(${Term(index)}) = Universal.cast[Xml.Cdata]($scrutinee).text; true }
              }

          case Xml.Text("\u0000") =>
            index += 1

            nextHole() match
              case Xml.Hole.Node(label) =>
                types ::= Type[Xml.Node]

              case _ =>
                panic(m"unexpected hole type")

            '{$expr && { $array(${Term(index)}) = $scrutinee; true }}

          case textual@Xml.Text(text) =>
            val checked = checkText(array, textual, '{Universal.cast[Xml.Text]($scrutinee)})
            '{$expr && $scrutinee.isInstanceOf[Xml.Text] && $checked}

          case comment@Xml.Comment(text) =>
            if text.contains("\u0000") then halt:
              m"""
                only the entire comment text can be matched; write the extractor as
                ${t"<!--$$text-->"}
              """

            val checked = checkComment(array, comment, '{Universal.cast[Xml.Comment]($scrutinee)})

            '{$expr && $scrutinee.isInstanceOf[Xml.Comment] && $checked}

          case cdata@Xml.Cdata(content) =>
            if content.contains("\u0000") then halt:
              m"""
                only the entire CDATA content can be matched; write the extractor as
                ${t"<![CDATA[$$text]]>"}
              """

            val checked = checkCdata(array, cdata, '{Universal.cast[Xml.Cdata]($scrutinee)})

            '{$expr && $scrutinee.isInstanceOf[Xml.Cdata] && $checked}

          case pi@Xml.ProcessingInstruction(target, data) =>
            if data.contains("\u0000") || target.contains("\u0000")
            then halt(m"only the entire data part of a processing instruction can be matched")

            val checked = checkPi(array, pi, '{Universal.cast[Xml.ProcessingInstruction]($scrutinee)})
            '{$expr && $scrutinee.isInstanceOf[Xml.ProcessingInstruction] && $checked}

          case Xml.Element("\u0000", _, _) =>
            index += 1

            nextHole() match
              case Xml.Hole.Element(label) =>
                types ::= Type[Xml.Element]

              case _ =>
                halt(m"unexpected hole type")

            '{$expr && { $array(${Term(index)}) = $scrutinee; true }}

          case element: Xml.Element =>
            def checked = checkElement(array, element, '{Universal.cast[Xml.Element]($scrutinee)})
            '{$expr && $scrutinee.isInstanceOf[Xml.Element] && $checked}

          case header: Xml.Header =>
            def checked = checkHeader(array, header, '{Universal.cast[Xml.Header]($scrutinee)})
            '{$expr && $scrutinee.isInstanceOf[Xml.Header] && $checked}

          case fragment@Xml.Fragment(nodes*) =>
            val checked = checkFragment(array, fragment, '{Universal.cast[Xml.Fragment]($scrutinee)})
            '{$expr && $scrutinee.isInstanceOf[Xml.Fragment] && $checked}

          case Xml.Doctype(_) =>
            halt(m"DOCTYPE patterns are not supported in extractors")

      // Every `$`-substitution in the pattern is one captured value, whether or
      // not the parser emitted a structural `Hole` for it (comment/CDATA/PI
      // holes are not captured). `holes.size` undercounts those, so the slot
      // count is the number of string parts minus one.
      val holeCount: Int =
        import dysasymptotics.linearSize
        parts.size - 1

      // The quote is given the type it is to have, which decides the type of the splice at
      // its end; the cases below then say which of its alternatives it is.
      val result: Term of Extrapolation[Xml] =
        ' {
            val extracts = new scala.Array[Any](${Term(holeCount)})
            val matches: Boolean = ${descend('extracts, xml, scrutinee, '{true})}

            val extracted: Extrapolation[Xml] =
              $ {
                  if holeCount == 0 then '{matches}
                  else if holeCount == 1
                  then '{if !matches then None else Some(Universal.cast[Xml](extracts(0)))}
                  else '{if !matches then None else Some(Tuple.fromArray(extracts))}
                }

            extracted
          }

      types match
        case Nil =>
          '{Universal.cast[Boolean]($result)}

        case only :: Nil => only.absolve match
          case '[type result <: Xml; result] =>
            '{Universal.cast[Option[result]]($result)}

          case _ =>
            halt:
              m"""
                a single text value cannot be captured on its own; capture it together with
                another value (so the result is a tuple), or capture the enclosing node
              """

        case _ =>
          Type.tuple(types.reverse*).absolve match
            case '[type result <: Tuple; result] =>
              '{Universal.cast[Option[result]]($result)}

  // Parses the literal at macro-expansion time with `XPathReader` (the same
  // parser the runtime `Decodable` uses, so the compile-time check can never
  // diverge from runtime behaviour); a failure's offset is mapped back to a
  // source position so the error points exactly at the offending character.
  // Substitutions are permitted wherever the grammar allows a primary
  // expression: each one becomes a NUL-marker hole in the parsed text, and
  // the parsed AST — with insertions grafted in place of the holes — is
  // lifted wholesale into the tree, so nothing is re-parsed at runtime.
  // The URI bound to each prefix by a `Namespace` given at the expansion site, for those
  // prefixes that have one; the reserved `xml` prefix is always bound.
  private def summonBindings(prefixes: List[Text])(using Quotes): List[(Text, Text)] =
    prefixes.distinct.order(_.s).bind: prefix =>
      if prefix == t"xml" then Nil else
        (Type.Constant(prefix.s): Type).absolve match
          case '[prefix] => Term.summon[Namespace { type Self = prefix }].option match
            case Some('{type uri <: Label; $namespace: Namespace { type Topic = uri }}) =>
              Type[uri].dealias match
                case Type.Constant(uri: String) => List((prefix, uri.tt))
                case _                          => Nil

            case _ =>
              Nil

  // A scope is a frozen array, which is no `Term`'s topic: it is held as an `Expr`.
  private def liftScope(bindings: List[(Text, Text)])(using Quotes): Expr[Scope] =
    val pairs = bindings.map[Term of (Text, Text)]: (prefix, uri) =>
      '{(${Term(prefix.s)}.tt, ${Term(uri.s)}.tt)}

    // [quote-wall] the opaque is transparent here, so the quoted literal re-mints `any.rd`
    Universal.cast[Expr[Scope]]:
      '{Scope(${Term.variadic[(Text, Text)](pairs)}*)}

  // Whether `namespaceOptions.lenientNamespaces` is in scope at the expansion site
  private def lenient(using Quotes): Boolean =
    Term.summon[Xml.Namespacing].lay(false):
      case '{Xml.Namespacing.Lenient} => true
      case found                      => found.symbol.lay(false)(_.name.s == "lenientNamespaces")

  def xpath[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions0: Term of Variadic[Any])
  :   Macro[XPath] =

    import XPath.{Axis, Expression, NodeTest, Origin, Step}

    val parts: List[String] = Interpolation.decodeParts[parts]

    val partOrigins: List[(Int, Int)] = Interpolation.decodeOrigins[origins]

    val macroPos = Position.expansion
    val sourceContent: Optional[String] = macroPos.content.let(_.s)

    // Per part, the value→source offset mapping (escape sequences in the source expand to
    // multiple characters). Unlike `Interpolation.sourcePosition`, an offset at the very end
    // of a part is taken to be in it: the path's reader reports an unexpected end there.
    val perPart: List[((String, Int), Int -> Int)] =
      parts.zip(partOrigins).map: (part, origin) =>
        val (srcStart, _) = origin

        val mapping: Int -> Int = sourceContent.lay[Int -> Int](identity): content =>
          if srcStart > 0 && srcStart < content.length then
            val upper = (srcStart + part.length * 6 + 16).min(content.length)
            Interpolation.buildMapping(content.substring(srcStart, upper).nn, part)
          else
            (i: Int) => i

        ((part, srcStart), mapping)

    def translate(parserOff: Int): Position =
      def recur(todo: List[((String, Int), Int -> Int)], acc: Int): Position = todo match
        case ((part, srcStart), mapping) :: tail =>
          if parserOff <= acc + part.length && srcStart > 0 then
            val inPart = (parserOff - acc).min(part.length)

            val at =
              (srcStart + mapping(inPart)).min((sourceContent.let(_.length).or(Int.MaxValue)) - 1)

            macroPos.span(at, at + 1)
          else
            recur(tail, acc + part.length + 1)

        case Nil =>
          macroPos

      recur(perPart, 0)

    val insertions: List[Term of Any] = insertions0.absolve match
      case Term.Variadic(insertions) => insertions

    // What is lifted is a case of an enumeration, so each term is known by a bound.
    // The substitutions are found by the index the path's reader gave each.
    val substitutions: Sequence[Term of (? <: Expression)] =
      insertions.map[Term of (? <: Expression)]: insertion =>
        insertion.absolve match
          case '{$text: Text}     => '{Expression.Literal($text)}
          case '{$string: String} => '{Expression.Literal($string.tt)}
          case '{$int: Int}       => '{Expression.Number($int.toDouble)}
          case '{$double: Double} => '{Expression.Number($double)}
          case '{$xpath: XPath}   => '{$xpath.expression}

          case other =>
            halt
              ( m"only Text, Int, Double and XPath values can be substituted into an XPath",
                other.position )

      . to[Sequence]

    def liftName(optional: Optional[Text]): Term of (? <: Optional[Text]) = optional match
      case text: Text => '{${Term(text.s)}.tt}
      case _          => '{Unset}

    def liftAxis(axis: Axis): Term of (? <: Axis) = axis match
      case Axis.Ancestor         => '{Axis.Ancestor}
      case Axis.AncestorOrSelf   => '{Axis.AncestorOrSelf}
      case Axis.Attribute        => '{Axis.Attribute}
      case Axis.Child            => '{Axis.Child}
      case Axis.Descendant       => '{Axis.Descendant}
      case Axis.DescendantOrSelf => '{Axis.DescendantOrSelf}
      case Axis.Following        => '{Axis.Following}
      case Axis.FollowingSibling => '{Axis.FollowingSibling}
      case Axis.Namespace        => '{Axis.Namespace}
      case Axis.Parent           => '{Axis.Parent}
      case Axis.Preceding        => '{Axis.Preceding}
      case Axis.PrecedingSibling => '{Axis.PrecedingSibling}
      case Axis.Self             => '{Axis.Self}

    def liftTest(test: NodeTest): Term of (? <: NodeTest) = test match
      case NodeTest.Name(prefix, local) =>
        '{NodeTest.Name(${liftName(prefix)}, ${Term(local.s)}.tt)}

      case NodeTest.Wildcard               => '{NodeTest.Wildcard}
      case NodeTest.PrefixWildcard(prefix) => '{NodeTest.PrefixWildcard(${Term(prefix.s)}.tt)}
      case NodeTest.Node                   => '{NodeTest.Node}
      case NodeTest.Textual                => '{NodeTest.Textual}
      case NodeTest.Comment                => '{NodeTest.Comment}
      case NodeTest.Instruction(target)    => '{NodeTest.Instruction(${liftName(target)})}

    def liftStep(step: Step): Term of (? <: Step) =
      '{Step(${liftAxis(step.axis)}, ${liftTest(step.test)}, ${liftExpressions(step.predicates)})}

    def liftSteps(steps: List[Step]): Term of List[Step] =
      Term.list[Step](steps.map(liftStep))

    def liftExpressions(expressions: List[Expression])
    :   Term of List[Expression] =

      Term.list[Expression](expressions.map(liftExpression))

    def liftOrigin(origin: Origin): Term of (? <: Origin) = origin match
      case Origin.Root => '{Origin.Root}
      case Origin.Here => '{Origin.Here}

      case Origin.Filter(expression, predicates) =>
        '{Origin.Filter(${liftExpression(expression)}, ${liftExpressions(predicates)})}

    def liftExpression(expression: Expression): Term of (? <: Expression) = expression match
      case Expression.Or(l, r) =>
        '{Expression.Or(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.And(l, r) =>
        '{Expression.And(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Equal(l, r) =>
        '{Expression.Equal(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Unequal(l, r) =>
        '{Expression.Unequal(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Less(l, r) =>
        '{Expression.Less(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.LessOrEqual(l, r) =>
        '{Expression.LessOrEqual(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Greater(l, r) =>
        '{Expression.Greater(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.GreaterOrEqual(l, r) =>
        '{Expression.GreaterOrEqual(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Add(l, r) =>
        '{Expression.Add(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Subtract(l, r) =>
        '{Expression.Subtract(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Multiply(l, r) =>
        '{Expression.Multiply(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Divide(l, r) =>
        '{Expression.Divide(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Modulo(l, r) =>
        '{Expression.Modulo(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Negate(operand) => '{Expression.Negate(${liftExpression(operand)})}

      case Expression.Union(l, r) =>
        '{Expression.Union(${liftExpression(l)}, ${liftExpression(r)})}

      case Expression.Literal(text) => '{Expression.Literal(${Term(text.s)}.tt)}
      case Expression.Number(value) => '{Expression.Number(${Term(value)})}

      case Expression.Variable(prefix, name) =>
        '{Expression.Variable(${liftName(prefix)}, ${Term(name.s)}.tt)}

      case Expression.Call(prefix, name, arguments) =>
        '{Expression.Call(${liftName(prefix)}, ${Term(name.s)}.tt, ${liftExpressions(arguments)})}

      case Expression.Route(origin, steps) =>
        '{Expression.Route(${liftOrigin(origin)}, ${liftSteps(steps)})}

      case Expression.Substitution(index) =>
        substitutions.at(index.z).or(halt(m"a substitution is missing from the path"))

    val joined: Text = parts.map(_.tt).join(t"\u0000")

    val expression: Expression =
      recover:
        case error: Parse.Error => halt(error.unlocated, translate(error.span.offset.lay(0)(_.n0)))

      . protect(XPathReader.parse(joined, holes = true))

    // The prefixes of every name test in the path, bound through the `Namespace` givens here
    def prefixesOf(expression: Expression): List[Text] = expression match
      case Expression.Route(origin, steps) =>
        val originPrefixes: List[Text] = origin match
          case Origin.Filter(filtered, predicates) =>
            prefixesOf(filtered) + predicates.bind(prefixesOf(_))

          case _ =>
            Nil

        originPrefixes + steps.bind: step =>
          val own: List[Text] = step.test match
            case NodeTest.Name(prefix, _)        => prefix.let(List(_)).or(Nil)
            case NodeTest.PrefixWildcard(prefix) => List(prefix)
            case _                               => Nil

          own + step.predicates.bind(prefixesOf(_))

      case Expression.Or(l, r)             => prefixesOf(l) + prefixesOf(r)
      case Expression.And(l, r)            => prefixesOf(l) + prefixesOf(r)
      case Expression.Equal(l, r)          => prefixesOf(l) + prefixesOf(r)
      case Expression.Unequal(l, r)        => prefixesOf(l) + prefixesOf(r)
      case Expression.Less(l, r)           => prefixesOf(l) + prefixesOf(r)
      case Expression.LessOrEqual(l, r)    => prefixesOf(l) + prefixesOf(r)
      case Expression.Greater(l, r)        => prefixesOf(l) + prefixesOf(r)
      case Expression.GreaterOrEqual(l, r) => prefixesOf(l) + prefixesOf(r)
      case Expression.Add(l, r)            => prefixesOf(l) + prefixesOf(r)
      case Expression.Subtract(l, r)       => prefixesOf(l) + prefixesOf(r)
      case Expression.Multiply(l, r)       => prefixesOf(l) + prefixesOf(r)
      case Expression.Divide(l, r)         => prefixesOf(l) + prefixesOf(r)
      case Expression.Modulo(l, r)         => prefixesOf(l) + prefixesOf(r)
      case Expression.Union(l, r)          => prefixesOf(l) + prefixesOf(r)
      case Expression.Negate(operand)      => prefixesOf(operand)
      case Expression.Call(_, _, args)     => args.bind(prefixesOf(_))
      case _                               => Nil

    val bindings = summonBindings(prefixesOf(expression))

    if bindings.nil then '{XPath(${liftExpression(expression)})}
    else '{XPath(${liftExpression(expression)}, ${liftScope(bindings)})}

  def interpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions0: Term of Variadic[Any])
  :   Macro[Xml] =

    import Xml.Hole

    val nativeParts = Interpolation.decodeParts[parts]
    val parts: List[String] = nativeParts

    // The (start, end) source offsets of each part.
    val partOrigins = Interpolation.decodeOrigins[origins]
    val macroPos = Position.expansion

    val insertions: List[Term of Any] = insertions0.absolve match
      case Term.Variadic(insertions) => insertions

    var holes: List[(Ordinal, Xml.Hole)] = Nil
    def capture(ordinal: Ordinal, hole: Hole) = holes ::= (ordinal, hole)

    given XmlSchema = XmlSchema.Freeform

    // Custom HaltTactic: when Xml.parse raises Parse.Error, translate the parser
    // offset/length to a source-file Position and pass it to halt, so editors
    // underline the precise span inside the literal.
    val xml: Xml =
      given diagnostics: Diagnostics = Diagnostics.omit

      given parseTactic: HaltTactic[Parse.Error, Xml] = new HaltTactic[Parse.Error, Xml]:
        override def abort(error: Diagnostics ?=> Parse.Error): Nothing =
          val pe = error
          val off = pe.position.offset.or(0)
          val length = pe.position.length.or(0)
          halt(pe.unlocated, Interpolation.sourcePosition(nativeParts, partOrigins, 1, off, length))

      Xml.parse(Iterator(parts.map(_.tt).join(t"\u0000")), XmlSchema.generic, capture(_, _))

    abortive:

      // What is substituted for each hole, yet to be taken: the walk is shared by the local defs
      // below.
      var pending: List[Term of (? <: Any)] =
        arranged(holes).zip(insertions).map[Term of (? <: Any)]: (hole, expr) =>
          def position: Position = expr.underlying.position

          expr.absolve match
            case '{$expr: value} => hole match
              case Hole.Attribute(tag, attribute) =>
                (Type.Constant(tag.s): Type).absolve match
                  case '[tag] => (Type.Constant(attribute.s): Type).absolve match
                    case '[attribute] =>
                      Term.summon[attribute is Xml.XmlAttribute].option match
                        case
                          Some
                            ( ' {
                                  type result
                                  $typeclass: Xml.XmlAttribute { type Topic = result }
                                } ) =>

                          val attributive = Term.summon[(? >: value) is Attributive to result].or:
                            halt
                              ( m"""
                                  ${described(Type[value])} cannot be the value of the
                                  attribute $attribute, which takes ${kind(Type[result])}
                                """,
                                position )

                          '{$attributive.attribute(${Term(attribute)}, $expr).let(_(1))}

                        case _ =>
                          // A test of the types rather than a `'{$x: Text}` quoted pattern: CC
                          // stamps `^` on the matched `Expr` types of quoted patterns.
                          if expr.term.tpe <:< Type[Text] then expr.term.narrow[Text & value]
                          else
                            halt
                              ( m"the attribute $attribute cannot be used on the element <$tag>",
                                position )

              case Hole.Element(tag) =>
                (Type.Constant(tag.s): Type).absolve match
                  case '[tag] => Term.summon[(? >: value) is Encodable in Xml].option match
                    case Some('{$encodable: Encodable}) =>
                      '{$encodable.encode($expr)}

                    case _ =>
                      halt
                        ( m"""
                            a value of ${Type[value].show} is not encodable inside a <$tag>
                            element
                          """,
                          position )

              case Hole.Node(tag) =>
                (Type.Constant(tag.s): Type).absolve match
                  case '[tag] =>
                    Term.summon[(? >: value) is Renderable in (? >: tag)].option match
                      case Some(renderable) =>
                        '{$renderable.render($expr)}

                      case _ =>
                        Term.summon[(? >: value) is Showable].option match
                          case Some('{$showable: Showable}) =>
                            '{Xml.Text($showable.text($expr))}

                          case _ =>
                            halt
                              ( m"""
                                  a value of ${Type[value].show} is not renderable or showable
                                  inside a <$tag> element
                                """,
                                position )

              case Hole.Comment | Hole.Text =>
                val showable = Term.summon[(? >: value) is Showable].or:
                  halt
                    ( m"""
                        ${described(Type[value])} cannot be shown as text, so it cannot be
                        substituted here
                      """,
                      position )

                '{$showable.text($expr)}

              case Hole.Tagbody =>
                if Type[value] <:< Type[Map[Text, Text]] then expr.term else
                  halt
                    ( m"only a ${Type[Map[Text, Text]].show} can be applied in a tag body",
                      position )

      def substitution(): Term of (? <: Any) = pending match
        case term :: rest => pending = rest; term
        case Nil          => halt(m"too few substitutions")

      // The prefixes the literal's elements and attributes use without a declaration on an
      // ancestor within the literal, which the `Namespace` givens at the call site must bind
      import Scope.{binds, bindings}

      def undeclaredPrefixes(node: Xml, scope: Scope): List[Text] = node match
        case fragment: Xml.Fragment =>
          fragment.nodes.to(List).bind(undeclaredPrefixes(_, scope))

        case element: Xml.Element =>
          val inner =
            if element.attributes.declaresNamespace then Scope.declared(scope, element.attributes)
            else scope

          val (prefix, _) = Xml.Name.split(element.label)
          val used: List[Text] = prefix.let(List(_)).or(Nil)

          val attributePrefixes = Attributes.keys(element.attributes).to[List].bind: key =>
            val (prefix, _) = Xml.Name.split(key)
            prefix.let(List(_)).or(Nil)

          val here = (used + attributePrefixes).bind: prefix =>
            if prefix != t"xmlns" && !inner.binds(prefix) then List(prefix) else Nil

          here + element.children.to[List].bind(undeclaredPrefixes(_, inner))

        case _ =>
          Nil

      val undeclared = undeclaredPrefixes(xml, Scope.xml)
      val bindings = summonBindings(undeclared)
      val bound: List[Text] = bindings.map(_(0))

      if !lenient then undeclared.order(_.s).seek(!bound.has(_)).let: prefix =>
        halt(m"the prefix $prefix is not bound to a namespace here", macroPos)

      val literalScope: Scope = Scope.xml + Scope(bindings*)

      def serialize(xml: Xml, scope: Scope = literalScope): List[Term of (? <: Xml.Node)] =
        xml match
          case fragment: Xml.Fragment => fragment.nodes.to(List).bind(serialize(_, scope))

          case Xml.Header(version, encoding, standalone, _) =>
            val encoding2: Term of (? <: Optional[Text]) =
              if encoding.absent then '{Unset} else Term(Universal.cast[Text](encoding))

            val standalone2: Term of (? <: Optional[Boolean]) =
              if standalone.absent then '{Unset} else Term(Universal.cast[Boolean](standalone))

            List[Term of (? <: Xml.Node)]:
              '{Xml.Header(${Term(version)}, $encoding2, $standalone2)}

          case Xml.Element(label, attributes, children) =>
            val pairs =
              Attributes.iterator(attributes).to[List].map[Term of (Text, Text)]:
                (key, value) =>
                  val content: Term of Text =
                    if value == "\u0000".tt then substitution().narrow[Text] else Term(value)

                  '{(${Term(key)}, $content)}

            val map = '{Map(${Term.variadic[(Text, Text)](pairs)}*)}

            // The element's scope: the literal's bindings, extended by declarations on the
            // element and its ancestors within the literal, as the parser would have recorded
            val own =
              if attributes.declaresNamespace then Scope.declared(scope, attributes) else scope

            // The array is frozen, which is no `Term`'s topic: the quote stays an `Expr`.
            val elements =
              val serialized = children.to[List].bind(serialize(_, own))
              '{Array(${Term.variadic[Xml.Node](serialized)}*)}

            val scopeExpr: Expr[Scope] =
              if own.bindings.nil then '{Scope.empty}
              else liftScope(own.bindings.map { (prefix, uri) => (prefix.or(t""), uri) })

            List[Term of (? <: Xml.Node)]:
              '{Xml.Element(${Term(label)}, Attributes.from($map), $elements, $scopeExpr)}

          case Xml.Comment(text) =>
            List[Term of (? <: Xml.Node)]('{Xml.Comment(${substituted(text)}.tt)})

          case Xml.Cdata(text) =>
            List[Term of (? <: Xml.Node)]('{Xml.Cdata(${substituted(text)}.tt)})

          case Xml.ProcessingInstruction(target, data) =>
            val content = substituted(data)

            List[Term of (? <: Xml.Node)]:
              '{Xml.ProcessingInstruction(${Term(target)}, $content.tt)}

          case Xml.Text("\u0000") =>
            List[Term of (? <: Xml.Node)](substitution().narrow[Xml.Node])

          case Xml.Text(text) =>
            List[Term of (? <: Xml.Node)]('{Xml.Text(${substituted(text)}.tt)})

          case Xml.Doctype(text) =>
            List[Term of (? <: Xml.Node)]('{Xml.Doctype(${Term(text)})})

      // The text of a comment, a CDATA section, a processing instruction or a text node, with
      // whatever is substituted into it.
      def substituted(text: Text): Term of String =
        def recur(parts: List[String], term: Term of String): Term of String = parts match
          case Nil => term

          case head :: tail =>
            recur(tail, '{$term+${substitution().narrow[Text]}+${Term(head)}})

        text.cut(t"\u0000").map(_.s) match
          case head :: tail => recur(tail, Term(head))
          case Nil          => Term("")

      def resultType(xml: Xml): List[String] = xml match
        case Xml.Text(_)            => List("#text")
        case Xml.Element(tag, _, _) => List(tag.s)
        case Xml.Fragment(values*)  => values.to(List).bind(resultType(_))
        case _                      => Nil

      val topic: Type =
        resultType(xml).distinct.fold(Type[Nothing]: Type): (left, right) =>
          Type.Union(left, Type.Constant(right))

      topic.absolve match
        case '[type topic <: Label; topic] =>
          // Each alternative is an `Expr` of its own type, so that the splice has the type
          // which is their union.
          ' {
              $ {
                  serialize(xml).absolve match
                    case one :: Nil =>
                      one.narrow[Xml].expr

                    case many =>
                      '{Xml.Fragment(${Term.variadic[Xml.Node](many)}*)}
                }

              . of[topic]
            }


  def attributes[result: Lucid, thisType <: Tag to result: Lucid]
    ( tag: Term of Tag, attributes0: Term of Variadic[(String, Any)] )
  :   Macro[result] =

    val arguments: List[Term of (String, Any)] = attributes0.absolve match
      case Term.Variadic(arguments) => arguments

    val attributes: List[Term of Optional[(Text, Text)]] =
      Type[thisType].absolve match
        case
          ' [
              type topic <: Label;
              type form;
              Tag { type Topic = topic; type Form = form }
            ] =>

          val topic: String = Type[topic] match
            case Type.Constant(topic: String) => topic
            case _                            => halt(m"unexpected type")

          arguments.map[Term of Optional[(Text, Text)]]: argument =>
            argument.absolve match
              case '{($key, $value: value)} => key.term match
                case Term.Literal(key: String) =>
                  if key == "" then panic(m"Empty key")
                  else (Type.Constant(key): Type).absolve match
                    case '[type key <: Label; key] =>
                      val found: Optional[Term] =
                        Term.summon[key is Xml.XmlAttribute in form on (? >: topic)].or:
                          Term.summon[key is Xml.XmlAttribute in form]

                      found.option match
                        case
                          Some
                            ( ' {
                                  type result
                                  $expr: Xml.XmlAttribute { type Topic = result }
                                } ) =>

                          val attributive =
                            Term.summon[(? >: value) is Attributive to result].or:
                              halt:
                                m"""
                                  ${described(Type[value])} cannot be the value of the attribute
                                  $key, which takes ${kind(Type[result])}
                                """

                          attributive.absolve match
                            case '{$converter: Attributive} =>
                              '{$converter.attribute(${Term(key.tt)}, $value)}

                        case _ =>
                          halt(m"the attribute $key cannot be used on the element <$topic>")

                case _ =>
                  halt(m"unable to determine attribute key type")

    val list = Term.list[Optional[(Text, Text)]](attributes)
    '{$tag.node(Attributes.from($list.compact.to[Map]))}.term.narrow[result]

  // The frozen `Array[String]^{}` itself: pure under `-Zfrozen-pure`, which classifies an
  // opaque alias over a frozen array as deriving from no capability class.
  opaque type Attributes = Array[String]^{}

  object Attributes:
    val empty: Attributes = Array.empty[String]

    // The pairs in document order, so `attributes.to[List]` (and `[Ledger]`, …) need no
    // hand-written conversion.
    given traversable: Attributes is Traversable by (Text, Text) = _.iterator

    // The number of attributes, which is half the storage: what backs the generic `size` and
    // `nil` for an `Attributes`, so that it needs none of its own.
    given countable: Attributes is Countable:
      def size(attrs: Attributes): Int = storage(attrs).length/2
      override def nil(attrs: Attributes): Boolean = storage(attrs).length == 0

    // The attributes render as they would appear in an element's start tag, braced and prefixed
    // `xml`: distinct from a `Map`'s `{k → v}` (whose keys and values would show as `t"…"`
    // literals) and from honeycomb's `html{…}`. The storage is read directly, since an accessor on
    // the opaque type is unavailable through a subtype of it.
    given inspectable: [attributes <: Attributes] => attributes is Inspectable = attributes =>
      val array = storage(attributes)
      val builder: TextBuilder = TextBuilder().append(t"xml{")
      var index = 0

      while index < array.length do
        if index > 0 then builder.append(t", ")
        builder.append(array(index).tt)
        builder.append(t"=\"")
        val value = array(index + 1)
        var offset = 0

        while offset < value.length do
          builder.append(Inspectable.escape(value.charAt(offset)))
          offset += 1

        builder.append('"')
        index += 2

      builder.append('}')()

    // `Attributes` is a `Text`-keyed map, so it indexes through the shared `at` (giving
    // `Optional`).
    given indexable: Attributes is Applicable:
      type Operand = Text
      type Result = Text

      def contains(attrs: Attributes, key: Text): Boolean = attrs.contains(key)
      def access(attrs: Attributes, key: Text): Text = attrs(key)

    def apply(pairs: (Text, Text)*): Attributes =
      if pairs.nil then empty else
        // The pairs are counted once, to allocate the storage they fill.
        import dysasymptotics.linearSize
        val n = pairs.size
        val buffer = Array.allocate[String](n*2)
        var i = 0

        pairs.each: (key, value) =>
          buffer(i*2) = key.s
          buffer(i*2 + 1) = value.s
          i += 1

        Array.freeze(buffer)

    def from(map: Map[Text, Text]): Attributes =
      if map.nil then empty else
        val n = map.size
        val buffer = Array.allocate[String](n*2)
        var i = 0

        map.each: (key, value) =>
          buffer(i*2) = key.s
          buffer(i*2 + 1) = value.s
          i += 1

        Array.freeze(buffer)

    // Construct an `Attributes` directly from an interleaved frozen array. The
    // caller guarantees the array's length is even and that every key slot
    // (even index) holds a non-null `String`. Used by the parser, which
    // assembles the interleaved array as it tokenizes attributes.
    private[xylophone] inline def fromInterleaved(array: Array[String]^{}): Attributes =
      array

    // Unwrap to the raw `Array[String]` for hot-path internal access. Safe
    // within the package: the storage is shared but never mutated outside
    // construction.
    // Not `inline`: an inline proxy over the transparent opaque re-types its argument with a
    // `.rd` capability the frozen array does not carry.
    private[xylophone] def storage(attrs: Attributes): scala.Array[String] =
      Array.unsafeJvm(attrs)

    // The throwing lookup as a plain method: inside this file the opaque is transparent, so
    // the frozen array's own extensions intercept the extension forms; internal call sites
    // (and the quotes compiled here) go through this instead.
    // Any readable reference: a frozen-typed parameter is read as `attrs.rd`, which its own
    // `^{}` cannot absorb; callers in this file, where the opaque is transparent, conform.
    // Whether the attribute is there, for a caller which must not have `pick` throw.
    private[xylophone] def holds(attrs: Array[String]^{caps.any.rd}, key: Text): Boolean =
      val a = Array.unsafeJvm(attrs)
      val keyStr: String = key.s
      var i = 0
      var found = false

      while !found && i < a.length do
        found = a(i) == keyStr
        i += 2

      found

    private[xylophone] def pick(attrs: Array[String]^{caps.any.rd}, key: Text): Text =
      val a = Array.unsafeJvm(attrs)
      val keyStr: String = key.s
      val n = a.length
      var i = 0
      var found: String | Null = null

      while found == null && i < n do
        if a(i) == keyStr then found = a(i + 1)
        i += 2

      if found == null then throw new NoSuchElementException(s"key not found: $key")
      else Universal.cast[Text](found.nn)

    extension (attrs: Attributes)
      def apply(key: Text): Text =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var i = 0

        while i < n do
          if a(i) == keyStr then return Universal.cast[Text](a(i + 1))
          i += 2

        throw new NoSuchElementException(s"key not found: $key")

      // `at` without the `Applicable` detour, whose resolution is ambiguous
      // against the array instance under the opaque bound — used by
      // staged parsers' generated `@attribute` steps.
      def fetch(key: Text): Optional[Text] =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var i = 0

        while i < n do
          if a(i) == keyStr then return Universal.cast[Text](a(i + 1))
          i += 2

        Unset

      // Whether any attribute is an `xmlns` or `xmlns:prefix` declaration
      def declaresNamespace: Boolean =
        val a = storage(attrs)

        def recur(i: Int): Boolean =
          if i >= a.length then false else if a(i).startsWith("xmlns") then true else recur(i + 2)

        recur(0)

      def contains(key: Text): Boolean =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var i = 0

        while i < n do
          if a(i) == keyStr then return true
          i += 2

        false

      // The keys at the even slots, the values at the odd ones, read in place through the
      // immutable view of the storage.
      def keys: Iterator[Text]^ =
        val a = Universal.cast[Array[AnyRef | Null]^{}](storage(attrs))

        new Iterator[Text]:
          private var i: Int = -2
          update def advance(): Boolean = { i += 2; i < a.length }
          def current: Text = Universal.cast[Text](a.readUnchecked(i))

      def values: Iterator[Text]^ =
        val a = Universal.cast[Array[AnyRef | Null]^{}](storage(attrs))

        new Iterator[Text]:
          private var i: Int = -1
          update def advance(): Boolean = { i += 2; i < a.length }
          def current: Text = Universal.cast[Text](a.readUnchecked(i))

      def iterator: Iterator[(Text, Text)]^ =
        val a = Universal.cast[Array[AnyRef | Null]^{}](storage(attrs))

        new Iterator[(Text, Text)]:
          private var i: Int = -2
          update def advance(): Boolean = { i += 2; i < a.length }

          def current: (Text, Text) =
            (Universal.cast[Text](a.readUnchecked(i)), Universal.cast[Text](a.readUnchecked(i + 1)))

      def toMap: Map[Text, Text] =
        val a = storage(attrs)

        // `VectorMap` (the `Ledger` substrate), so the wrapped `Map` still iterates its
        // attributes in document order.
        if a.length == 0 then Map.from(VectorMap.empty[Text, Text]) else
          val b = VectorMap.newBuilder[Text, Text]
          var i = 0

          while i < a.length do
            b += ((Universal.cast[Text](a(i)), Universal.cast[Text](a(i + 1))))
            i += 2

          Map.from(b.result())

      // Named `eachPair` (not `each`): rudiments' generic one-parameter `each` extension
      // otherwise wins resolution and rejects the two-parameter lambda.
      inline def eachPair(inline action: (Text, Text) => Unit): Unit =
        val a = storage(attrs)
        var i = 0

        while i < a.length do
          action(Universal.cast[Text](a(i)), Universal.cast[Text](a(i + 1)))
          i += 2

      def map[B](f: ((Text, Text)) => B): Iterable[B] =
        val a = storage(attrs)
        val b = scala.collection.immutable.List.newBuilder[B]
        var i = 0

        while i < a.length do
          b += f((Universal.cast[Text](a(i)), Universal.cast[Text](a(i + 1))))
          i += 2

        b.result()

      def removed(key: Text): Attributes =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var idx = -1
        var i = 0

        while idx < 0 && i < n do
          if a(i) == keyStr then idx = i
          i += 2

        if idx < 0 then attrs else
          val nu = Array.allocate[String](n - 2)
          if idx > 0 then nu.place(attrs, 0, 0, idx)
          if idx < n - 2 then nu.place(attrs, idx + 2, idx, n - 2 - idx)
          Array.freeze(nu)

      inline def `-`(key: Text): Attributes = removed(key)

      def `--`(others: Iterable[Text]): Attributes =
        if storage(attrs).length == 0 then attrs else
          var result: Attributes = attrs
          others.foreach: k => result = result.removed(k)
          result

      def updated(key: Text, value: Text): Attributes =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var idx = -1
        var i = 0

        while idx < 0 && i < n do
          if a(i) == keyStr then idx = i
          i += 2

        if idx >= 0 then
          val nu = Array.allocate[String](n)
          nu.place(attrs, 0, 0, n)
          nu(idx + 1) = value.s
          Array.freeze(nu)
        else
          val nu = Array.allocate[String](n + 2)
          nu.place(attrs, 0, 0, n)
          nu(n) = keyStr
          nu(n + 1) = value.s
          Array.freeze(nu)

      def `++`(other: Attributes): Attributes =
        val a = storage(attrs)
        val b = storage(other)

        if b.length == 0 then attrs
        else if a.length == 0 then other
        else
          val total = a.length + b.length
          val nu = Array.allocate[String](total)
          var written = 0
          var i = 0

          while i < a.length do
            val k = a(i)
            var bi = 0
            var found = -1

            while found < 0 && bi < b.length do
              if b(bi) == k then found = bi
              bi += 2

            nu(written) = k
            nu(written + 1) = if found >= 0 then b(found + 1) else a(i + 1)
            written += 2
            i += 2

          var j = 0

          while j < b.length do
            val k = b(j)
            var ai = 0
            var found = false

            while !found && ai < a.length do
              if a(ai) == k then found = true
              ai += 2

            if !found then
              nu(written) = k
              nu(written + 1) = b(j + 1)
              written += 2

            j += 2

          val frozen = Array.freeze(nu)

          if written == total then frozen else
            val tu = Array.allocate[String](written)
            tu.place(frozen, 0, 0, written)
            Array.freeze(tu)

      def `++`(other: Map[Text, Text]): Attributes =
        if other.nil then attrs else attrs ++ Attributes.from(other)

      // Same set of (key, value) pairs (order-insensitive). Iterates the left,
      // looks up each key in the right.
      def equalsAttributes(other: Attributes): Boolean =
        val a = storage(attrs)
        val b = storage(other)
        val n = a.length

        if n != b.length then false else
          var i = 0
          var ok = true

          while ok && i < n do
            val k = a(i)
            val va = a(i + 1)
            var j = 0
            var found = -1

            while found < 0 && j < n do
              if b(j) == k then found = j
              j += 2

            if found < 0 then ok = false else if va != b(found + 1) then ok = false

            i += 2

          ok

      def hashAttributes: Int =
        // Order-independent: XOR of (key.hash * 31 ^ value.hash).
        val a = storage(attrs)
        var h = 0
        var i = 0

        while i < a.length do
          h = h ^ (a(i).hashCode*31 ^ a(i + 1).hashCode)
          i += 2

        h

  // ── Staged parser generation ──────────────────────────────────────────────
  // Generates a monomorphic `Xml.Parsable` for a case class: field values
  // live in typed locals, child elements dispatch through packed-`Long`
  // literal comparisons (with a linear text step for unpackable names),
  // builtin primitives read through direct static calls, `@attribute` fields
  // fill from the open tag before the child loop, and the record is built by
  // a direct constructor call — no `Array[Any]` buffer, no `Mirror`, no
  // per-field boxing. Field types beyond the builtins resolve through
  // `Xml.Field` instances (summoned at expansion, initialized lazily so
  // recursive references stay deferred), so semantics — wire names,
  // gathering of repeatable fields, first-match-wins duplicates, defaults,
  // absents, error foci — are identical to `ParsableDerivation`. Like the
  // derived engine (and unlike jacinta's staged parser), no `Tactic` or
  // `Foci` is captured at expansion: both come from the reader at the read
  // site. The body is assembled from reflection trees with only small,
  // immediately-scoped quotes: chained quotes carrying `Type` bindings
  // through closures are unpicklable.

  private enum StagedKind:
    case IntK, LongK, DoubleK, FloatK, BooleanK, TextK, StringK, InstanceK

  // The namespace bindings in scope at an element: prefixes paired with URIs, interleaved
  // `[p0, u0, p1, u1, ...]`, with `""` as the prefix of the default namespace and `""` as the URI
  // of an undeclared namespace (`xmlns=""`). A later binding of a prefix shadows an earlier
  // one, so a child's scope is its parent's with its own declarations appended, and a scope
  // resolves by searching from the end. A frozen array, as `Attributes` is: pure under
  // `-Zfrozen-pure`, so the field it backs on `Element` adds no capture. Reached as `Xml.Scope`
  // outside the package, since the umbrella already exports orthodoxy's `Scope`.
  opaque type Scope = Array[String]^{}

  object Scope:
    val xmlNamespace: Text = t"http://www.w3.org/XML/1998/namespace"
    val xmlnsNamespace: Text = t"http://www.w3.org/2000/xmlns/"

    val empty: Scope = Array.empty[String]

    // The reserved `xml` prefix is bound in every document without a declaration
    val xml: Scope = Array("xml", xmlNamespace.s)

    // The scope a document is parsed in, and in which a prefixed name is selected, unless
    // another is in scope: only the reserved binding.
    given default: Scope = xml

    given inspectable: [scope <: Scope] => scope is Inspectable = scope =>
      val array = storage(scope)
      val builder: TextBuilder = TextBuilder().append(t"xmlns{")

      array.indices.by(2).foreach: index =>
        if index > 0 then builder.append(t", ")
        val prefix = array(index)
        builder.append(if prefix.isEmpty then t"\"\"" else prefix.tt)
        builder.append(t"=\"")
        builder.append(array(index + 1).tt)
        builder.append('"')

      builder.append('}')()

    def apply(bindings: (Text, Text)*): Scope =
      if bindings.nil then empty else
        // The bindings are counted once, to allocate the storage they fill.
        import dysasymptotics.linearSize
        val buffer = Array.allocate[String](bindings.size*2)
        var index = 0

        bindings.each: (prefix, uri) =>
          buffer(index*2) = prefix.s
          buffer(index*2 + 1) = uri.s
          index += 1

        Array.freeze(buffer)

    // The scope binding each prefix in the tuple through its `Namespace` given, over the
    // reserved binding: `Scope["svg", "xlink"]`.
    inline def apply[prefixes <: Tuple]: Scope = bindAll[prefixes](xml)

    private inline def bindAll[prefixes <: Tuple](scope: Scope): Scope =
      inline scala.compiletime.erasedValue[prefixes] match
        case _: EmptyTuple => scope

        case _: (head *: tail) =>
          val namespace = scala.compiletime.summonInline[Namespace { type Self = head }]
          bindAll[tail](scope.bind(namespace.prefix, namespace.uri))

    private[xylophone] inline def fromInterleaved(array: Array[String]^{}): Scope = array

    // Bindings from attribute pairs keyed by prefix, the empty prefix for the default namespace
    private[xylophone] def fromAttributes(attributes: Attributes): Scope =
      Scope(Attributes.iterator(attributes).to[List]*)

    // The parent scope extended by the `xmlns` and `xmlns:prefix` declarations among the
    // attributes, in their order
    private[xylophone] def declared(parent: Scope, attributes: Attributes): Scope =
      import Attributes.eachPair
      val buffer = scala.collection.mutable.ArrayBuffer[String]()

      attributes.eachPair: (key, value) =>
        val keyStr = key.s

        if keyStr == "xmlns" then
          buffer += ""
          buffer += value.s
        else if keyStr.startsWith("xmlns:") then
          buffer += keyStr.substring(6).nn
          buffer += value.s

      if buffer.isEmpty then parent else parent + (Array.from(buffer): Scope)

    // The first prefix used by the label or, if `checkAttributes`, by an attribute, which the
    // scope does not bind; `xmlns` is not a prefix
    private[xylophone] def unbound
      ( scope: Scope, label: Text, attributes: Attributes, checkAttributes: Boolean )
    :   Optional[Text] =

      import Attributes.eachPair

      def check(name: String): Optional[Text] =
        val colon = name.indexOf(':')

        if colon < 0 then Unset else
          val prefix = name.substring(0, colon).nn
          if prefix == "xmlns" || scope.binds(prefix.tt) then Unset else prefix.tt

      check(label.s).or:
        if !checkAttributes then Unset else
          var found: Optional[Text] = Unset
          attributes.eachPair: (key, _) => if found.absent then found = check(key.s)
          found

    private[xylophone] inline def storage(scope: Scope): scala.Array[String] =
      Universal.cast[scala.Array[String]](scope)

    // The index of the last key slot holding `prefix`, or -1; searched from the end so that
    // a later binding shadows an earlier one.
    private def lastIndex(array: scala.Array[String], prefix: String): Int =
      def recur(index: Int): Int =
        if index < 0 then -1 else if array(index) == prefix then index else recur(index - 2)

      recur(array.length - 2)

    // The number of bindings, which is half the storage: what backs the generic `size` and
    // `nil` for a `Scope`.
    given countable: Scope is Countable:
      def size(scope: Scope): Int = storage(scope).length/2
      override def nil(scope: Scope): Boolean = storage(scope).length == 0

    extension (scope: Scope)
      // Whether the two scopes hold the same bindings in the same order: the serializer's test
      // that an element needs no declarations written for it. The parser shares one scope
      // between an element and each child that declares nothing, so the identity test usually
      // decides it.
      private[xylophone] def same(other: Scope): Boolean =
        val left = storage(scope)
        val right = storage(other)

        val leftObjects = Universal.cast[scala.Array[AnyRef | Null]](left)
        val rightObjects = Universal.cast[scala.Array[AnyRef | Null]](right)
        Universal.eq(leftObjects, rightObjects)
        || java.util.Arrays.equals(leftObjects, rightObjects)

      // The URI bound to the prefix (`Unset` for the default namespace), or `Unset` if it is
      // unbound or has been undeclared with an empty URI.
      def resolve(prefix: Optional[Text]): Optional[Text] =
        val array = storage(scope)
        val index = lastIndex(array, prefix.let(_.s).or(""))

        if index < 0 then Unset else
          val uri = array(index + 1)
          if uri.isEmpty then Unset else uri.tt

      // Whether the prefix has a binding, including an undeclaring one
      def binds(prefix: Optional[Text]): Boolean =
        lastIndex(storage(scope), prefix.let(_.s).or("")) >= 0

      // The most recently bound prefix for the URI (`Unset` for the default namespace), or
      // `Unset` if no prefix is bound to it; used to write a name in a namespace.
      def prefixOf(uri: Text): Optional[Optional[Text]] =
        val array = storage(scope)

        def recur(index: Int): Optional[Optional[Text]] =
          if index < 0 then Unset
          else if array(index + 1) != uri.s then recur(index - 2)
          else
            val prefix = array(index)
            if prefix.isEmpty then Optional(Unset) else Optional(prefix.tt)

        recur(array.length - 2)

      def bind(prefix: Optional[Text], uri: Text): Scope =
        val array = storage(scope)
        val buffer = Array.allocate[String](array.length + 2)
        if array.length > 0 then buffer.place(scope, 0, 0, array.length)
        buffer(array.length) = prefix.let(_.s).or("")
        buffer(array.length + 1) = uri.s
        Array.freeze(buffer)

      // This scope with the other's bindings appended, so the other's shadow this one's
      def ++ (that: Scope): Scope =
        if storage(that).length == 0 then scope else if storage(scope).length == 0 then that else
          val left = storage(scope)
          val right = storage(that)
          val buffer = Array.allocate[String](left.length + right.length)
          buffer.place(scope, 0, 0, left.length)
          buffer.place(that, 0, left.length, right.length)
          Array.freeze(buffer)

      // The bindings in order, later bindings shadowing earlier ones of the same prefix
      def bindings: List[(Optional[Text], Text)] =
        val array = storage(scope)

        def recur(index: Int, done: List[(Optional[Text], Text)]): List[(Optional[Text], Text)] =
          if index < 0 then done else
            val prefix = array(index)

            val binding: (Optional[Text], Text) =
              (if prefix.isEmpty then Unset else prefix.tt, array(index + 1).tt)

            recur(index - 2, binding :: done)

        recur(array.length - 2, Nil)

  def stagedParsable[value: Lucid](renames: Term of Map[Text, Text]): Macro[value is Xml.Parsable] =
    import StagedKind.*

    val tpe = Type[value].dealias
    val classSymbol = tpe.classSymbol.or(halt(m"staged parsing requires a case class"))

    if !classSymbol.caseClass then
      halt:
        m"""
          staged parsing requires a case class; sums and other types use `Xml.Parsable.derived`
        """

    // A class which a method or a value owns is local to it.
    classSymbol.owner match
      case Symbol.Method(_) | Symbol.Field(_) =>
        halt:
          m"""
            staged parsing requires a top-level or object-nested case class; method-local classes
            use `Xml.Parsable.derived`
          """

      case _ =>
        ()

    val parameters: List[Symbol.Field] = classSymbol.constructor.parameters match
      case clause :: Nil =>
        clause

      case _ =>
        halt(m"staged parsing requires a single parameter list; use `Xml.Parsable.derived`")

    def kindOf(fieldType: Type): StagedKind =
      if fieldType =:= Type[Int] then IntK
      else if fieldType =:= Type[Long] then LongK
      else if fieldType =:= Type[Double] then DoubleK
      else if fieldType =:= Type[Float] then FloatK
      else if fieldType =:= Type[Boolean] then BooleanK
      else if fieldType =:= Type[Text] then TextK
      else if fieldType =:= Type[String] then StringK
      else InstanceK

    // A name packs when it is at most sixteen printable ASCII characters.
    def packedName(name: String): Optional[(Long, Long)] =
      val length = name.length

      val packs = length > 0 && length <= 16 && name.forall: char => char >= '!' && char < 127

      if !packs then Unset else
        var low = 0L
        var high = 0L
        var position = 0

        while position < length do
          val byte = name.charAt(position).toLong & 0xFF
          if position < 8 then low |= byte << (position*8) else high |= byte << ((position - 8)*8)
          position += 1

        (low, high)

    // What the derivation knows of one field. `index` is the position the generated tables
    // hold it at, and is only ever written into the generated code: the derivation itself
    // traverses its fields and reads none by position. An `@attribute` field fills from the
    // open tag and never matches a child; a field with an `@name` annotation is `renamed`.
    case class Member
      ( index:     Int,
        name:      String,
        fieldType: Type,
        kind:      StagedKind,
        attribute: Boolean,
        renamed:   Boolean,
        packed:    Optional[(Long, Long)] )

    val members: List[Member] =
      classSymbol.fields.zip(parameters).indexed.map:
        case ((field, parameter), ordinal) =>
          val annotations: List[Term] = parameter.annotations + field.annotations
          val fieldType = tpe.memberType(field).dealias

          Member
            ( ordinal.n0,
              field.name.s,
              fieldType,
              kindOf(fieldType),
              annotations.exists(_.tpe <:< Type[Xml.attribute]),
              annotations.exists(_.tpe <:< Type[adversaria.name[?]]),
              packedName(field.name.s) )

    // Names compile to literal packed-word comparisons when no `@name`
    // annotation can rename them (renames resolve at runtime, so annotated
    // classes keep the linear text step for every child). A field name that
    // cannot pack still parses: it always arrives as `NameOpaque` and takes
    // the general text step, which matches all fields by string.
    val literalKeys: Boolean = !members.exists(_.renamed)

    def summonField(member: Member): Term of (? <: Xml.Field | Null) =
      if member.kind != InstanceK then '{null}
      else member.fieldType.absolve match
        case '[fieldType] =>
          Term.summon[fieldType is Xml.Field].or:
            halt:
              m"no Xml.Field instance for field ${member.name}: ${member.fieldType.show}"

    def declaredDefault(member: Member): Term of Any = member.fieldType.absolve match
      case '[fieldType] =>
        '{wisteria.internal.default[value, fieldType](${Term(member.index)}): Any}

    def zero(fieldType: Type): Term =
      if fieldType =:= Type[Int] then Term(0)
      else if fieldType =:= Type[Long] then Term(0L)
      else if fieldType =:= Type[Double] then Term(0.0)
      else if fieldType =:= Type[Float] then Term(0.0f)
      else if fieldType =:= Type[Boolean] then Term(false)
      else fieldType.absolve match
        case '[fieldType] => '{Universal.cast[fieldType](null)}

    def construct(arguments: List[Term]): Term of value =
      Term.construct(tpe, arguments*).narrow[value]

    def block(statements: Statement*)(result: Term): Term = Term.Block(statements, result)

    // The reader, the foci and the tactic are capabilities, each a term known by its bound. The
    // arrays are frozen, and stay `Expr`s: each is passed as the quote of a value in a quote,
    // which is known only to be readable, and that does not conform to a bound which is frozen
    // unless it is boxed, as it is in an `Expr`. Every quoted table read below is
    // `readUnchecked`: the arrays are constructed with exactly one entry per member, in the
    // members' order, and every index is a member's own, so the reads are in bounds by
    // construction. The branded read cannot be used here because a spliced frozen array
    // would need a `val` binding in the quote, whose reach capture (`*.rd`) cannot subsume into
    // the shared read's receiver.

    // The key of a field, as the tables have it.
    def keyOf(keys: Expr[Array[String]^{}], index: Int): Term of Text =
      '{$keys.readUnchecked(${Term(index)}).tt}

    // What a field which never arrived takes, where it has no declared default: its instance's
    // absent value, or a raise and the zero of its type.
    def missing[fieldType: Lucid]
      ( member:    Member,
        tactic:    Term of (? <: Tactic[Xml.Error]),
        foci:      Term of (? <: Foci[Xml.Focus]),
        instances: Expr[Array[Xml.Field | Null]^{}] )
    :   Term of fieldType =

      val absent: Term = member.kind match
        case InstanceK =>
          ' {
              Universal.cast[fieldType is Xml.Field]:
                $instances.readUnchecked(${Term(member.index)})

              . absent()(using $tactic, $foci)
            }

        case IntK     => '{Xml.Parsable.missing[Int](0)(using $tactic)}
        case LongK    => '{Xml.Parsable.missing[Long](0L)(using $tactic)}
        case DoubleK  => '{Xml.Parsable.missing[Double](0.0)(using $tactic)}
        case FloatK   => '{Xml.Parsable.missing[Float](0.0f)(using $tactic)}
        case BooleanK => '{Xml.Parsable.missing[Boolean](false)(using $tactic)}
        case TextK    => '{Xml.Parsable.missing[Text](t"")(using $tactic)}
        case StringK  => '{Xml.Parsable.missing[String]("")(using $tactic)}

      absent.narrow[fieldType]

    // A field's declared default, or else what it takes when it is missing.
    def declared[fieldType: Lucid]
      ( member:    Member,
        tactic:    Term of (? <: Tactic[Xml.Error]),
        foci:      Term of (? <: Foci[Xml.Focus]),
        keys:      Expr[Array[String]^{}],
        instances: Expr[Array[Xml.Field | Null]^{}],
        fallbacks: Expr[Array[Any]^{}] )
    :   Term of fieldType =

      ' {
          val declared =
            Universal.cast[Optional[fieldType]]:
              $fallbacks.readUnchecked(${Term(member.index)})

          if !declared.absent then Universal.cast[fieldType](declared)
          else
            Xml.Parsable.focusing($foci, ${keyOf(keys, member.index)})
              ( ${missing[fieldType](member, tactic, foci, instances)} )
        }

    def body
      ( reader:      Term of (? <: Xml.Reader),
        keys:        Expr[Array[String]^{}],
        attrs:       Expr[Array[Boolean]^{}],
        instances:   Expr[Array[Xml.Field | Null]^{}],
        repeatables: Expr[Array[Boolean]^{}],
        fallbacks:   Expr[Array[Any]^{}] )
    :   Term of value =

      // `@attribute` fields are read from the element's open tag.
      // [quote-wall] the opaque is transparent here, so its synthesized `Type` re-mints `any.rd`
      given Lucid[Attributes] =
        Universal.cast[Lucid[Attributes]](scala.quoted.Type.of[Array[String]^{}])

      // The read-site capabilities, bound once per record.
      ' {
          val foci = $reader.foci
          val tactic = $reader.errorTactic
          val attributes = Universal.cast[Attributes]($reader.attributes())

          $ {
              record
                ( reader, 'foci, 'tactic, 'attributes, keys, attrs, instances, repeatables,
                  fallbacks )
            }
        }

    def record
      ( reader:      Term of (? <: Xml.Reader),
        foci:        Term of (? <: Foci[Xml.Focus]),
        tactic:      Term of (? <: Tactic[Xml.Error]),
        attributes:  Expr[Attributes],
        keys:        Expr[Array[String]^{}],
        attrs:       Expr[Array[Boolean]^{}],
        instances:   Expr[Array[Xml.Field | Null]^{}],
        repeatables: Expr[Array[Boolean]^{}],
        fallbacks:   Expr[Array[Any]^{}] )
    :   Term of value =

      type Buffer = scala.collection.mutable.ListBuffer[Any]

      // A member with the variables the generated code keeps for it: its slot, whether it
      // has been seen, and, for a field which may gather (a repeatable instance), a buffer of
      // its occurrences, allocated lazily on the first. A slot, its definition and its
      // reference are one value.
      case class Cell
        ( member: Member,
          slot:   Definition.Val,
          seen:   Definition.Val,
          buffer: Optional[Definition.Val] )

      val cells: List[Cell] = members.map: member =>
        Cell
          ( member,
            Definition.Var(("slot"+member.index).tt, member.fieldType, zero(member.fieldType)),
            Definition.Var(("seen"+member.index).tt, Type[Boolean], Term(false)),
            if member.kind != InstanceK then Unset
            else Definition.Var(("gather"+member.index).tt, Type[Buffer | Null], '{null}) )

      val unit: Term = '{()}
      val miss: Term of Int = Term(-1)

      def assigned(cell: Cell, read: Term): Term =
        block
          ( Term.Assign(cell.slot.ref, read), Term.Assign(cell.seen.ref, Term(true)) )
          ( unit )

      // `@attribute` fields first: they are available from the element's
      // open tag, before any child is consumed.
      val attributeSteps: List[Term] = cells.bind: cell =>
        val member = cell.member
        val index = member.index

        if !member.attribute then Nil else member.fieldType.absolve match
          case '[fieldType] =>
            val keyText = keyOf(keys, index)

            // The generated code tests presence and names the value with a single
            // concrete-scrutinee match (the sanctioned check-then-extract shape),
            // so each per-kind reader below takes the bound `Text` directly — no
            // per-arm re-read of the slot. The match is inside the quote (runtime
            // code), so no inline Optional combinator runs in macro position, and
            // no closure is allocated on the parse path.
            def step(value: Term of Text): Term of Unit =
              val raw: Term = member.kind match
                case IntK     => '{Xml.intParsable.attribute($value)(using $tactic, $foci)}
                case LongK    => '{Xml.longParsable.attribute($value)(using $tactic, $foci)}
                case DoubleK  => '{Xml.doubleParsable.attribute($value)(using $tactic, $foci)}
                case FloatK   => '{Xml.floatParsable.attribute($value)(using $tactic, $foci)}
                case BooleanK => '{Xml.booleanParsable.attribute($value)(using $tactic, $foci)}
                case TextK    => value
                case StringK  => '{$value.s}

                case InstanceK =>
                  ' {
                      Universal.cast[fieldType is Xml.Field]
                        ( $instances.readUnchecked(${Term(index)}) )
                      . attribute($value)(using $tactic, $foci)
                    }

              val read = raw.narrow[fieldType]

              assigned(cell, '{Xml.Parsable.focusing($foci, $keyText)($read)}).narrow[Unit]

            List[Term]:
              ' {
                  Attributes.fetch($attributes)($keyText) match
                    case value: Text => ${step('{value})}
                    case _           => ()
                }

      // One dispatch arm per child-matching field: read the value (with
      // focus bookkeeping), honoring the derived engine's semantics — a
      // repeatable field gathers every occurrence, a non-repeatable one
      // keeps its first and skips the rest.
      val arms: List[Term.Case] = cells.map: cell =>
        val member = cell.member
        val index = member.index
        val keyText = keyOf(keys, index)

        def firstWins(read: Term): Term =
          Term.If(cell.seen.ref, '{$reader.skipElement()}, assigned(cell, read))

        val rhs: Term = member.fieldType.absolve match
          case '[fieldType] =>
            member.kind match
              case IntK =>
                firstWins:
                  '{Xml.Parsable.focusing($foci, $keyText)(Xml.intParsable.parse($reader))}

              case LongK =>
                firstWins:
                  '{Xml.Parsable.focusing($foci, $keyText)(Xml.longParsable.parse($reader))}

              case DoubleK =>
                firstWins:
                  '{Xml.Parsable.focusing($foci, $keyText)(Xml.doubleParsable.parse($reader))}

              case FloatK =>
                firstWins:
                  '{Xml.Parsable.focusing($foci, $keyText)(Xml.floatParsable.parse($reader))}

              case BooleanK =>
                firstWins:
                  '{Xml.Parsable.focusing($foci, $keyText)(Xml.booleanParsable.parse($reader))}

              case TextK =>
                firstWins:
                  ' {
                      Xml.Parsable.focusing($foci, $keyText):
                        $reader.text()
                        . or { $reader.fault(Xml.Error.Reason.Untextual(t"Text")); t"" }
                    }

              case StringK =>
                firstWins:
                  ' {
                      Xml.Parsable.focusing($foci, $keyText):
                        ( $reader.text()
                          . or { $reader.fault(Xml.Error.Reason.Untextual(t"String")); t"" } )

                        . s
                    }

              case InstanceK =>
                val buffer = cell.buffer.or(panic(m"a field read by an instance has a buffer"))
                val bufferRef = buffer.ref.narrow[Buffer | Null]

                val ensure: Term =
                  Term.If
                    ( '{$bufferRef == null},
                      Term.Assign(buffer.ref, '{scala.collection.mutable.ListBuffer.empty[Any]}),
                      unit )

                val append: Term =
                  ' {
                      Universal.cast[Buffer]($bufferRef).addOne
                        ( Xml.Parsable.focusing($foci, $keyText):
                            Xml.Parsable.parseElement
                              ( Universal.cast[Xml.Parsing]($instances.readUnchecked(${Term(index)})),
                                $reader ) )
                    }

                val read: Term =
                  ' {
                      Xml.Parsable.focusing($foci, $keyText):
                        Universal.cast[fieldType is Xml.Field]:
                          $instances.readUnchecked(${Term(index)})
                        . parse($reader)
                    }

                Term.If
                  ( '{$repeatables.readUnchecked(${Term(index)})},
                    block(ensure, append)(unit),
                    firstWins(read) )

        Term.Case(Pattern.Value(Term(index)), rhs)

      val fallthrough = Term.Case(Pattern.Wildcard(), '{$reader.skipElement()})

      // The child loop. With literal names, each step compares the packed
      // words against the field names as immediate constants, resolving an
      // opaque name through the linear text step; otherwise (runtime
      // renames) every child resolves through the text step.
      val run = Definition.Var("run".tt, Type[Boolean], Term(true))
      val word = Definition.Val("word".tt, Type[Long], '{$reader.childWord()})
      val high = Definition.Val("high".tt, Type[Long], '{$reader.childWordHigh})
      val wordRef = word.ref.narrow[Long]
      val highRef = high.ref.narrow[Long]

      def chain(members: List[Member]): Term = members match
        case Nil =>
          miss

        case member :: rest =>
          if member.attribute then chain(rest) else member.packed match
            case (lowWord: Long, highWord: Long) =>
              val low: Term of Long = Term(lowWord)
              val high: Term of Long = Term(highWord)

              Term.If
                ( '{$wordRef == $low && $highRef == $high}, Term(member.index), chain(rest) )

            case _ =>
              chain(rest)

      // With enough child fields, a perfect hash of their packed names in place of the chain.
      // `PerfectHash` takes and gives `Expr`s.
      def dispatch: Term =
        val entries: List[(Int, Long, Long)] = members.bind: member =>
          if member.attribute then Nil else member.packed match
            case (low: Long, high: Long) => List((member.index, low, high))
            case _                       => Nil

        val hashed =
          PerfectHash.dispatch(List.iterator(entries), wordRef.expr, highRef.expr, miss.expr)

        if hashed == null then chain(members) else hashed.nn.term

      val textStep: Term = '{Xml.Parsable.childIndex($keys, $attrs, $reader.childLabel)}

      val resolve: Term =
        if literalKeys
        then Term.If('{$wordRef == Xml.Reader.NameOpaque}, textStep, block(high)(dispatch))
        else textStep

      val found = Definition.Val("found".tt, Type[Int], resolve)

      val step: Term =
        block(word):
          Term.If
            ( '{$wordRef == Xml.Reader.NameEnd},
              Term.Assign(run.ref, Term(false)),
              block(found)(Term.Match(found.ref, arms + List(fallthrough))) )

      val loop: List[Statement] = List(run, Term.While(run.ref, step))

      // Fields whose names never arrived — and repeatable fields, whose
      // collection is always built from the gathered occurrences (zero
      // occurrences build the empty collection; a repeatable field never
      // consults the declared default), exactly as the derived engine does.
      val absents: List[Term] = cells.map: cell =>
        val member = cell.member
        val index = member.index

        member.fieldType.absolve match
          case '[fieldType] =>
            val keyText = keyOf(keys, index)
            val seen = cell.seen.ref.narrow[Boolean]

            val resolveAbsent: Term =
              Term.Assign
                ( cell.slot.ref,
                  declared[fieldType](member, tactic, foci, keys, instances, fallbacks) )

            val whenUnseen: Term = Term.If('{!$seen}, resolveAbsent, unit)

            cell.buffer match
              case buffer: Definition.Val =>
                val bufferRef = buffer.ref.narrow[Buffer | Null]

                val gatherFinish: Term =
                  Term.Assign
                    ( cell.slot.ref,
                      ' {
                          Xml.Parsable.focusing($foci, $keyText):
                            Xml.Parsable.gathered[fieldType]
                              ( Universal.cast[Xml.Parsing]($instances.readUnchecked(${Term(index)})),
                                $bufferRef match
                                  case null   => Nil
                                  case buffer => buffer.toList.to(List) )
                        } )

                Term.If('{$repeatables.readUnchecked(${Term(index)})}, gatherFinish, whenUnseen)

              case _ =>
                whenUnseen

      val slots: List[Statement] = cells.map(_.slot)
      val seens: List[Statement] = cells.map(_.seen)
      val buffers: List[Statement] = cells.map(_.buffer).compact
      val statements: List[Statement] = slots + seens + buffers + attributeSteps + loop + absents

      Term.Block(statements, construct(cells.map(_.slot.ref))).narrow[value]

    // The absent-build: what a missing (or wrong-shape) occurrence of this
    // record yields when no user-supplied `Default` collapses it — every
    // sub-field takes its declared default or raises at its own focus,
    // mirroring the derived engine's `absentBuild`.
    def absentBody(tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]))
      ( keys:        Expr[Array[String]^{}],
        instances:   Expr[Array[Xml.Field | Null]^{}],
        repeatables: Expr[Array[Boolean]^{}],
        fallbacks:   Expr[Array[Any]^{}] )
    :   Term of value =

      val arguments: List[Term] = members.map: member =>
        val index = member.index

        member.fieldType.absolve match
          case '[fieldType] =>
            val fallback = declared[fieldType](member, tactic, foci, keys, instances, fallbacks)

            val argument: Term of fieldType = member.kind match
              case InstanceK =>
                ' {
                    if $repeatables.readUnchecked(${Term(index)}) then
                      Xml.Parsable.focusing($foci, ${keyOf(keys, index)}):
                        Xml.Parsable.gathered[fieldType]
                          ( Universal.cast[Xml.Parsing]($instances.readUnchecked(${Term(index)})),
                            Nil )
                    else
                      $fallback
                  }

              case _ =>
                fallback

            argument

      construct(arguments)

    val names = members.map[Term of String]: member => Term(member.name)
    val flags = members.map[Term of Boolean]: member => Term(member.attribute)
    val fieldInstances = members.map(summonField)
    val defaults = members.map(declaredDefault)

    // A user-supplied `Default[value]` collapses a missing nested value to a
    // single error, exactly as the derived engine's `fallback` does. Its type is a function's,
    // which captures, so it is a term known by a bound.
    val defaultExpr: Term of (? <: Optional[() => value]) =
      Term.summon[Default[value]].lay[Term of (? <: Optional[() => value])]('{Unset}): default =>
        '{Optional({ () => $default() }: () => value)}

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // field parsers the instance array resolves may capture resolution-
        // scoped capabilities (the AST bridge does). The instance and default
        // arrays are single lazy vals, so recursive self-references stay
        // deferred until the first parse.
        // [quote-wall] generated product parser inside quote
        caps.unsafe.unsafeAssumePure[value is Xml.Parsable]:
          val keys: Array[String]^{} =
            Xml.Parsable.wireNames(Array[String](${Term.variadic[String](names)}*), $renames)

          val attrs: Array[Boolean]^{} = Array[Boolean](${Term.variadic[Boolean](flags)}*)

          lazy val instances: Array[Xml.Field | Null]^{} =
            Array[Xml.Field | Null](${Term.variadic[Xml.Field | Null](fieldInstances)}*)

          lazy val repeatables: Array[Boolean]^{} =
            instances.remap: instance => instance != null && Xml.Parsable.repeats(instance)

          lazy val fallbacks: Array[Any]^{} = Array[Any](${Term.variadic[Any](defaults)}*)
          val fallback: Optional[() => value] = $defaultExpr

          new Xml.Parsable:
            type Self = value

            def parse(reader: Xml.Reader^): value =
              $ {
                  body
                    ( '{reader}, '{keys}, '{attrs}, '{instances}, '{repeatables}, '{fallbacks} )
                }

            override def absent()(using tactic: Tactic[Xml.Error], foci: Foci[Xml.Focus]): value =
              raise(Xml.Error(Xml.Error.Reason.Missing))

              fallback.lay
                ( $ {
                      absentBody('{tactic}, '{foci})
                        ( '{keys}, '{instances}, '{repeatables}, '{fallbacks} )
                    } )
                { instantiate => instantiate() }
      }
