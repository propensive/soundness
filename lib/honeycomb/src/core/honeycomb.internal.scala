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
package honeycomb

import java.lang as jl

import scala.collection.immutable.IndexedSeq
import scala.collection.immutable.Seq
import scala.collection.immutable.VectorMap
import scala.collection.immutable.{List, Nil, ::}
import scala.language.dynamics
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import nomenclature.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import zephyrine.*

object internal:
  // Whether an attribute's instance is for particular elements: its type fixes the `Plane` the
  // attribute is `on`. A global attribute, such as `title`, leaves it open. An attribute which
  // is not found `on` an element may still be a global one, but one which is for other elements
  // is not an attribute of this one (#2423).
  private def placed(tpe: Type)(using Quotes): Boolean = tpe.widen.dealias match
    case Type.Refinement(parent, name, _) => name.s == "Plane" || placed(parent)
    case Type.Intersection(left, right)   => placed(left) || placed(right)
    case _                                => false

  // What a rejected substitution is, and what an attribute takes, in words a reader can act on:
  // the type of the value as it would be written, without the name of the `val` it came from,
  // and the kind of the attribute by its name, not by the form the compiler prints of its type.
  private[honeycomb] def described(tpe: Type)(using Quotes): Text =
    val name: String = tpe.widen.dealias.symbol.lay("")(_.name.s)

    val shown: String =
      if name.isEmpty || name.startsWith("<") || name.contains("$") then tpe.widen.show.s else name

    ((if "AEIOUaeiou".indexOf(shown.charAt(0)) >= 0 then "an " else "a ")+shown).tt

  private[honeycomb] def kind(tpe: Type)(using Quotes): Text =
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

  // The names of a `ClassList[name]()`: each label of the type is checked against `CssClass`'s
  // rules here, so an invalid class name halts the expansion, and the names the expansion
  // yields need no check when the list is made.
  def classList[name <: Label: Lucid](using Quotes): Term of (? <: (ClassList of name)) =
    def labels(tpe: Type): List[String] = tpe.dealias match
      case Type.Union(left, right)     => labels(left) ++ labels(right)
      case Type.Constant(text: String) => List(text)

      case other =>
        halt(m"the class names should be string literals, not ${other.show}")

    val nominative = Term.summon[CssClass is Nominative].or:
      halt(m"the rules for a CSS class name were not found")

    val limit: Type = nominative.absolve match
      case '{type limit; $nominative: (Nominative { type Limit = limit })} => Type[limit]

    val names: List[Term of Name[CssClass]] = labels(Type[name]).map: label =>
      if !nomenclature.protointernal.planeAccepts(label.tt, limit)
      then halt(m"${label.tt} is not a valid CSS class name")

      '{${Term(label)}.tt.asInstanceOf[Name[CssClass]]}

    val varargs = Term.varargs[Name[CssClass]](names.to(proscenium.List))
    '{new ClassList(Set($varargs*)) { type Topic = name }}

  // The lists of this file are the stdlib's, taken apart by `::`; the parts and origins which
  // Contextual decodes, and the lists Gigantism takes, are native, and are converted where
  // they meet.
  def extractor[parts <: Tuple: Lucid, origins <: Tuple: Lucid](scrutinee: Term of Html)
    ( using Quotes )
  :   Term of (? <: Extrapolation[Html]) =

    import htmlDoms.whatwg

    val parts: List[String] = proscenium.List.iterator(Interpolation.decodeParts[parts]).toList

    def intersect(parts: List[String], tpe: Type = Type[Nothing]): Type = parts match
      case head :: tail => intersect(tail, Type.Union(tpe, Type.Constant(head)))
      case Nil          => tpe

    abortive:
      var holes: scala.collection.immutable.Map[Ordinal, Html.Hole] =
        scala.collection.immutable.Map()

      def capture(ordinal: Ordinal, hole: Html.Hole) = holes = holes.updated(ordinal, hole)

      val html: Html =
        Html.parse(Iterator(parts.mkString("\u0000").tt), whatwg.generic, capture(_, _))

      val holes2 = holes.to(List).sortBy(_(0).n0).map(_(1))
      // The holes are walked through the stdlib's iterator: this is the quotes API's own list, and
      // the walk is shared by the local defs below (a reflect boundary).
      val iterator = holes2.iterator
      def nextHole() = if iterator.hasNext then iterator.next() else halt(m"too few holes")
      var index: Int = -1

      var types: List[Type] = Nil

      // The array of extracts is mutable, so its type captures: it is a term known by a bound.
      def checkText
        ( array: Term of (? <: scala.Array[Any]), pattern: Html.Text, scrutinee: Term of Html.Text )
      :   Term of Boolean =

        '{${Term(pattern.text)} == $scrutinee.text}

      def checkComment
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Html.Comment,
          scrutinee: Term of Html.Comment )
      :   Term of Boolean =

        '{${Term(pattern.text)} == $scrutinee.text}

      def checkFragment
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Html.Fragment,
          scrutinee: Term of Html.Fragment )
      :   Term of Boolean =

        val children = '{$scrutinee.nodes}

        def elements(index: Int)(expr: Term of Boolean): Term of Boolean =
          if index == pattern.nodes.length then expr else
            val expr2 =
              descend(array, pattern.nodes(index), '{$children(${Term(index)}): Html}, '{true})

            elements(index + 1)('{$expr && $expr2})

        elements(0):
          '{$scrutinee.nodes.length == ${Term(pattern.nodes.length)}}

      def checkElement
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Html.Element,
          scrutinee: Term of Html.Element )
      :   Term of Boolean =

        def attributes(todo: List[Text])(expr: Term of Boolean): Term of Boolean = todo match
          case Nil => expr

          case "\u0000" :: tail =>
            index += 1
            types ::= Type[Map[Text, Optional[Text]]]
            nextHole()

            val keys = pattern.attributes.keys.stdlib.toList.map(Term(_)).to(proscenium.List)
            val others: Term of Iterable[Text] = '{scala.List(${Term.varargs[Text](keys)}*)}

            ' {
                $expr &&
                  { $array(${Term(index)}) = (${scrutinee}.attributes -- $others).toMap; true }
              }

          case head :: tail =>
            attributes(tail):
              val boolean: Term of Boolean = pattern.attributes(head).let(_.s).absolve match
                case Unset      => '{$scrutinee.attributes(${Term(head)}) == Unset}

                case "\u0000" =>
                  index += 1
                  types ::= Type[Text]
                  nextHole()
                  '{$array(${Term(index)}) = $scrutinee.attributes(${Term(head)}); true}

                // The scrutinee is an `Optional[String]`, which the variable's type keeps
                // (`-Zscrutinee-binders`), so the type to lift at is given.
                case text: Text =>
                  '{$scrutinee.attributes(${Term(head)}) == ${Term[Text, Text](text)}}

              '{$expr && $boolean}

        val attributesChecked = attributes(pattern.attributes.keys.stdlib.toList)('{true})

        // The children access is quoted in one piece: splicing a `val children` Expr gives
        // the frozen array a reach capture (`children*.rd`) that cannot subsume into the
        // read shim's `any.rd` receiver.
        def elements(index: Int)(expr: Term of Boolean): Term of Boolean =
          if index == pattern.children.length then expr else
            val expr2 =
              descend
                ( array, pattern.children.readUnchecked(index),
                  '{$scrutinee.children.readUnchecked(${Term(index)}): Html}, '{true} )

            elements(index + 1)('{$expr && $expr2})

        val elementsChecked = elements(0):
          ' {
              ${Term(pattern.label)} == $scrutinee.label &&
                $scrutinee.children.length == ${Term(pattern.children.length)}
            }

        '{$attributesChecked && $elementsChecked}

      def descend
        ( array:     Term of (? <: scala.Array[Any]),
          pattern:   Html,
          scrutinee: Term of Html,
          expr:      Term of Boolean )
      :   Term of Boolean =

        pattern match
          case Html.Comment("\u0000") =>
            index += 1
            nextHole()
            types ::= Type[Text]

            ' {
                $expr &&
                  $scrutinee.isInstanceOf[Html.Comment] &&
                  { $array(${Term(index)}) = $scrutinee.asInstanceOf[Html.Comment].text; true }
              }

          case Html.Text("\u0000") =>
            index += 1

            nextHole() match
              case Html.Hole.Node(label) =>
                val tpe = whatwg.elements(label).lay[Type](Type[Html.Node]): tag =>
                  // Deliberate stdlib opt-out: this file's lists are the stdlib's.
                  intersect(tag.admissible.stdlib.map(_.s).toList).absolve match
                    case '[type children <: Label; children] => Type[Html.Node of children]

                types = tpe :: types

              case _ =>
                panic(m"unexpected hole type")

            '{$expr && { $array(${Term(index)}) = $scrutinee; true }}

          case textual@Html.Text(text) =>
            val checked = checkText(array, textual, '{$scrutinee.asInstanceOf[Html.Text]})
            '{$expr && $scrutinee.isInstanceOf[Html.Text] && $checked}

          case comment@Html.Comment(text) =>
            if text.contains("\u0000") then halt:
              m"""
                only the entire comment text can be matched; write the extractor as
                ${t"<!--$$text-->"}
              """

            val checked = checkComment(array, comment, '{$scrutinee.asInstanceOf[Html.Comment]})
            '{$expr && $scrutinee.isInstanceOf[Html.Comment] && $checked}

          case Html.Doctype(_) =>
            halt(m"cannot match against a document type declaration")

          case Html.Element("\u0000", _, _, _) =>
            index += 1

            nextHole() match
              case Html.Hole.Element(label) =>
                val tpe = whatwg.elements(label).lay[Type](Type[Html.Element]): tag =>
                  // Deliberate stdlib opt-out: this file's lists are the stdlib's.
                  intersect(tag.admissible.stdlib.map(_.s).toList).absolve match
                    case '[type children <: Label; children] =>
                      Type[Html.Element of children]

                types = tpe :: types

              case _ =>
                halt(m"unexpected hole type")

            '{$expr && { $array(${Term(index)}) = $scrutinee; true }}

          case element: Html.Element =>
            def checked = checkElement(array, element, '{$scrutinee.asInstanceOf[Html.Element]})
            '{$expr && $scrutinee.isInstanceOf[Html.Element] && $checked}

          case fragment@Html.Fragment(nodes*) =>
            val checked = checkFragment(array, fragment, '{$scrutinee.asInstanceOf[Html.Fragment]})
            '{$expr && $scrutinee.isInstanceOf[Html.Fragment] && $checked}

      // The quote is given the type it is to have, which decides the type of the splice at
      // its end; the cases below then say which of its alternatives it is.
      val result: Term of Extrapolation[Html] =
        ' {
            val extracts = new scala.Array[Any](${Term(holes.size)})
            val matches: Boolean = ${descend('extracts, html, scrutinee, '{true})}

            ( $ {
                  if holes.size == 0 then '{matches}
                  else if holes.size == 1
                  then '{if !matches then None else Some(extracts(0).asInstanceOf[Html])}
                  else '{if !matches then None else Some(Tuple.fromArray(extracts))}
                }: Extrapolation[Html] )
          }

      types match
        case Nil =>
          '{$result.asInstanceOf[Boolean]}

        case only :: Nil => only.absolve match
          case '[type result <: Html; result] =>
            '{$result.asInstanceOf[Option[result]]}

        case _ =>
          Type.tuple(types.reverse.to(proscenium.List)*).absolve match
            case '[type result <: Tuple; result] =>
              '{$result.asInstanceOf[Option[result]]}

  def interpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions0: Term of Seq[Any])
    ( using Quotes )
  :   Term of (? <: Html) =

    import htmlDoms.whatwg
    import Html.Hole

    val parts: List[String] = proscenium.List.iterator(Interpolation.decodeParts[parts]).toList

    // The (start, end) source offsets of each part.
    val partOrigins: List[(Int, Int)] =
      proscenium.List.iterator(Interpolation.decodeOrigins[origins]).toList

    // Map a parser char-offset (within the joined input) back to a source-file
    // Position. Uses Interpolation.buildMapping so escape sequences in the
    // source (\n, \t, \uHHHH, $$, etc.) correctly resolve to the longer
    // source span. The Scala compiler's lit.pos.end is unreliable for parts
    // containing $$, so we walk forward from lit.pos.start instead.
    val macroPos = Position.expansion
    val sourceContent: Optional[String] = macroPos.content.let(_.s)

    val perPart: IndexedSeq[((String, Int), Int -> Int)] =
      parts.zip(partOrigins).map: (part, origin) =>
        val (srcStart, _) = origin

        val mapping: Int -> Int =
          sourceContent.lay[Int -> Int](identity(_)): content =>
            if srcStart > 0 && srcStart < content.length then
              val upper = (srcStart + part.length * 6 + 16).min(content.length)
              val sourceText = content.substring(srcStart, upper).nn
              Interpolation.buildMapping(sourceText, part)
            else
              (i: Int) => i

        ((part, srcStart), mapping)

      . toIndexedSeq

    def translateOffset(parserOff: Int, len: Int): Position =
      var acc = 0
      var i = 0

      while i < perPart.length do
        val ((part, srcStart), mapping) = perPart(i)
        val partLen = part.length

        if parserOff < acc + partLen && srcStart > 0 then
          val inPart = parserOff - acc
          val endIn = (inPart + len.max(1)).min(part.length)
          val rawStart = (srcStart + mapping(inPart)).max(srcStart)
          val rawEnd = (srcStart + mapping(endIn)).max(rawStart + 1)
          return macroPos.span(rawStart, rawEnd)

        acc += partLen + 1
        i += 1

      macroPos

    val insertions: Seq[Term of Any] = insertions0.absolve match
      case Term.Varargs(insertions) => proscenium.List.iterator(insertions).toList

    var holes: scala.collection.immutable.Map[Ordinal, Html.Hole] =
      scala.collection.immutable.Map()

    def capture(ordinal: Ordinal, hole: Hole) = holes = holes.updated(ordinal, hole)

    // Custom HaltTactic: translate parser Parse.Error positions to source-file ranges.
    val html: Html =
      given diagnostics: Diagnostics = Diagnostics.omit

      given parseTactic: HaltTactic[Parse.Error, Html] = new HaltTactic[Parse.Error, Html]:
        override def abort(error: Diagnostics ?=> Parse.Error): Nothing =
          val pe = error
          val off = pe.position.offset.or(0)
          val length = pe.position.length.or(0)
          halt(pe.unlocated, translateOffset(off, length))

      Html.parse(Iterator(parts.mkString("\u0000").tt), whatwg.generic, capture(_, _))

    abortive:

      // A type member of a refined type, by name: the `Topic` of a piece of HTML, or the `Form`
      // of a renderer, each of which is the elements the HTML may be.
      def member(tpe: Type, name: String): Optional[Type] = tpe.dealias match
        case refinement @ Type.Refinement(parent, label, _) => refinement.info match
          case Type.Bounds(_, upper) if label.s == name => upper
          case _                                        => member(parent, name)

        case Type.Intersection(left, right) =>
          member(left, name).or(member(right, name))

        case _ => Unset

      // Refuses HTML which may be an element the parent does not admit, given the type which
      // lists the elements it may be. Nothing is refused where that type does not say, or where
      // the parent takes its content model from its own parent, as `<a>` does.
      def admit(tag: Text, elements: Optional[Type], position: Position): Unit =
        def labels(tpe: Type): Optional[scala.List[String]] = tpe.dealias match
          case Type.Constant(label: String) => scala.List(label)

          case Type.Union(left, right) =>
            labels(left).let: left => labels(right).let(left ++ _)

          case _ =>
            Unset

        whatwg.elements(tag).let: parent =>
          if !parent.foreign && !parent.transparent then
            elements.let(labels(_)).let: labels =>
              labels.filter(!_.startsWith("#")).foreach: label =>
                if !parent.admissible.has(label.tt)
                then halt(m"<${label.tt}> cannot be a child of <$tag>", position)

      // The renderer of a type, if it has one whose HTML the parent admits: what it renders is
      // the elements of its `Form`, and each must be a child the parent takes (#2450). The form
      // was asked to include the parent's own tag, which is true of no renderer of children, so
      // a renderable value was shown as text.
      def renderer[value: Lucid](tag: Text, position: Position): Optional[Term of Renderable] =
        Term.summon[(? >: value) is Renderable].let: (found: Term) =>
          found.absolve match
            case '{$renderable: Renderable} =>
              admit(tag, member(renderable.term.tpe.widen, "Form"), position)
              renderable.term

      // The HTML of a list whose elements are HTML, or are renderable as HTML for this parent:
      // a fragment of each element's nodes, in order. `Unset` for anything else.
      def elements(tag: Text, tpe: Type, list: Term): Optional[Term of (? <: Html)] =
        val position = list.underlying.position

        // The type of a list's elements. A list written out has the type of a list which is
        // known to have an element, an intersection, so each side is looked at.
        def element(tpe: Type): Optional[Type] = tpe.dealias match
          case wide @ Type.Applied(_, element) if wide <:< Type[proscenium.List[Any]] => element
          case Type.Intersection(left, right) => element(left).or(element(right))
          case Type.Refinement(parent, _, _)  => element(parent)
          case _                              => Unset

        element(tpe.widen).let[Optional[Term of (? <: Html)]]: element =>
          element.absolve match
            case '[element] =>
              val items = list.narrow[proscenium.List[element]]

              if element <:< Type[Html] then
                admit(tag, member(element.widen, "Topic"), position)
                '{Html.Fragment(Html.nodes($items.asInstanceOf[proscenium.List[Html]])*)}
              else
                renderer[element](tag, position).let[Term of (? <: Html)]: renderable =>
                  ' {
                      val renderer = $renderable

                      Html.Fragment
                        ( Html.nodes
                            ( $items.map: item =>
                                renderer.render(item.asInstanceOf[renderer.Self]): Html )* )
                    }

      // The quotes API's own lists are walked through the stdlib's iterator (a reflect boundary).
      val iterator: scala.collection.Iterator[Term of (? <: Any)] =
        val pairs = holes.to(List).sortBy(_(0).n0).map(_(1)).zip(insertions)

        pairs.map[Term of (? <: Any)]: (hole, expr) =>
          def position: Position = expr.underlying.position

          expr.absolve match
            case '{$expr: value} => hole match
              case Hole.Attribute(tag, attribute) =>
                (Type.Constant(tag.s): Type).absolve match
                  case '[tag] => (Type.Constant(attribute.s): Type).absolve match
                    case '[attribute] =>
                      val found: Optional[Term] =
                        Term.summon[attribute is Attribute in Whatwg on (? >: tag)].or:
                          Term.summon[attribute is Attribute in Whatwg].let: global =>
                            if placed(global.tpe) then Unset else global

                      val typeclass = found.or:
                        halt
                          ( m"the attribute $attribute cannot be used on the element <$tag>",
                            position )

                      typeclass.absolve match
                        case
                          ' {
                              type result
                              $typeclass: Attribute { type Topic = result }
                            } =>

                          val attributive = Term.summon[(? >: value) is Attributive to result].or:
                            halt
                              ( m"""
                                  ${described(Type[value])} cannot be the value of the
                                  attribute $attribute, which takes ${kind(Type[result])}
                                """,
                                position )

                          '{$attributive.attribute(${Term(attribute)}, $expr).let(_(1))}

              case Hole.Element(tag) =>
                (Type.Constant(tag.s): Type).absolve match
                  case '[tag] =>
                    val found = Term.summon[(? >: value) is Renderable in (? >: tag)].or:
                      halt
                        ( m"""
                            a value of ${Type[value].show} is not renderable inside a <$tag>
                            element
                          """,
                          position )

                    found.absolve match
                      case '{$renderable: Renderable} => '{$renderable.render($expr)}

              // A value which is already HTML is put in as the nodes it is. Its type says which
              // elements it may be, and each must be one the parent admits, as it would have to
              // be were it written in the literal (#2576).
              case Hole.Node(tag) if Type[value] <:< Type[Html] =>
                admit(tag, member(Type[value].widen, "Topic"), position)
                expr.term.narrow[Html]

              // A list is put in element by element, where its elements are HTML or can be
              // rendered as HTML for this parent; without this, the list as a whole was shown,
              // and its text put in as one text node (#2450).
              case Hole.Node(tag) if elements(tag, Type[value], expr).present =>
                elements(tag, Type[value], expr).or(halt(m"the list cannot be rendered"))

              case Hole.Node(tag) =>
                renderer[value](tag, position).lay[Term of (? <: Any)]
                  ( Term.summon[(? >: value) is Showable].lay[Term of (? <: Any)]
                      ( halt
                          ( m"""
                              ${described(Type[value])} is not renderable or showable
                              inside a <$tag> element
                            """,
                            position ) ):
                      found =>
                        found.absolve match
                          case '{$showable: Showable} => '{Html.Text($showable.text($expr))} ):
                  renderable =>
                    ' {
                        val renderer = $renderable
                        renderer.render($expr.asInstanceOf[renderer.Self]): Html
                      }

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
                // A reflection-level test rather than a quoted type pattern
                // (`case '[Map[Text, Optional[Text]]]`), which fails to unify
                // against the capture-decorated scrutinee under capture checking.
                if Type[value] <:< Type[Map[Text, Optional[Text]]] then expr.term else
                  halt
                    ( m"""
                        only a ${Type[Map[Text, Optional[Text]]].show} can be applied in a
                        tag body
                      """,
                      position )

        . iterator

      // The nodes of a list of pieces of HTML. Each is a node, unless it was substituted, when it
      // may be a fragment of several: then the nodes are gathered when the code runs.
      def nodes(pieces: Seq[Term of (? <: Html)]): Expr[Array[Html.Node]^{}] =
        // Cast-erased: both arrays are frozen, though as the result of a quote each has a type
        // which says only that it can be read.
        val array: Expr[Any] =
          if pieces.forall(_.tpe <:< Type[Html.Node]) then
            val terms = pieces.map(_.narrow[Html.Node]).to(proscenium.List)
            '{Array[Html.Node](${Term.varargs[Html.Node](terms)}*)}
          else
            '{Html.nodes(proscenium.List[Html](${Term.varargs[Html](pieces.to(proscenium.List))}*))}

        array.asInstanceOf[Expr[Array[Html.Node]^{}]]

      def serialize(html: Html): Seq[Term of (? <: Html)] = html match
        case Html.Fragment(children*) => children.flatMap(serialize(_))

        case Html.Element(label, attributes, children, foreign) =>
          val pairs = attributes.iterator.stdlib.toList.map[Term of (Text, Optional[Text])]:
            (key, value) =>
              // The text is lifted as a `String` and ascribed: under capture checking
              // the code which `Text`'s own lifting makes is not taken for an
              // `Optional[Text]`, and a literal attribute did not compile (#2574).
              val content: Term of Optional[Text] =
                if value == "\u0000".tt then iterator.next().narrow[Optional[Text]]
                else if value == Unset then '{Unset: Optional[Text]}
                else '{(${Term(value.asInstanceOf[Text].s)}.tt: Optional[Text])}

              '{(${Term(key)}, $content)}

          val list = Term.list[(Text, Optional[Text])](pairs.to(proscenium.List))
          val attrs = '{Attributes($list*)}
          // Cast-erased: the per-element `Expr` types are fresh-decorated, which an
          // outer seal cannot reach.
          val elements = nodes(children.stdlib.toList.flatMap(serialize(_)))

          List[Term of (? <: Html)]:
            '{Html.Element(${Term(label)}, $attrs, $elements, ${Term(foreign)})}

        case Html.Doctype(text) =>
          if text.contains(t"\u0000")
          then halt(m"cannot substitute into a document type declaration")
          else List[Term of (? <: Html)]('{Html.Doctype(${Term(text)})})

        case Html.Comment(text) =>
          List[Term of (? <: Html)]('{Html.Comment(${substituted(text)}.tt)})

        case Html.Text("\u0000") =>
          List[Term of (? <: Html)](iterator.next().narrow[Html])

        case Html.Text(text) =>
          List[Term of (? <: Html)]('{Html.Text(${substituted(text)}.tt)})

      // The text of a comment or of a text node, with whatever is substituted into it.
      def substituted(text: Text): Term of String =
        // Deliberate stdlib opt-out: `recur` below walks this file's stdlib `List`.
        val parts = text.cut(t"\u0000").stdlib.map(_.s)

        def recur(parts: List[String], term: Term of String): Term of String = parts match
          case Nil => term

          case head :: tail =>
            recur(tail, '{$term+${iterator.next().narrow[Text]}+${Term(head)}})

        recur(parts.tail, Term(parts.head))

      def resultType(html: Html): scala.collection.immutable.Set[String] = html match
        case Html.Text(_)               => scala.collection.immutable.Set("#text")
        case Html.Element(tag, _, _, _) => scala.collection.immutable.Set(tag.s)
        case Html.Fragment(values*)     => values.toSet.flatMap(resultType(_))
        case Html.Comment(_)            => scala.collection.immutable.Set()
        case Html.Doctype(_)            => scala.collection.immutable.Set()

      val topic: Type =
        resultType(html).toList.foldLeft(Type[Nothing]: Type): (left, right) =>
          Type.Union(left, Type.Constant(right))

      topic.absolve match
        case '[type topic <: Label; topic] =>
          // Each alternative is an `Expr` of its own type, so that the splice has the type
          // which is their union: a term which is only bounded would be spliced as `Any`.
          ' {
              $ {
                  serialize(html).absolve match
                    case Seq(one) if one.tpe <:< Type[Html.Node] => html.absolve match
                      case _: Html.Text    => one.narrow[Html.Text].expr
                      case _: Html.Element => one.narrow[Html.Element].expr
                      case _: Html.Comment => one.narrow[Html.Comment].expr
                      case _: Html.Doctype => one.narrow[Html.Doctype].expr

                    case many => '{Html.Fragment(${nodes(many)}*)}
                }

              . of[topic]
              . in[Whatwg]
            }


  def attributes[result: Lucid, thisType <: Tag to result: Lucid]
    ( tag:         Term of Tag,
      presets:     Term of Map[Text, Text],
      attributes0: Term of Seq[(String, Any)] )
    ( using Quotes )
  :   Term of result =

    val arguments: Seq[Term of (String, Any)] = attributes0.absolve match
      case Term.Varargs(arguments) => proscenium.List.iterator(arguments).toList

    val attributes: Seq[Term of Optional[(Text, Optional[Text])]] =
      Type[thisType].absolve match
        case
          ' [
              type topic <: Label
              type form
              Tag { type Topic = topic; type Form = form }
            ] =>

          val topic: String = Type[topic] match
            case Type.Constant(topic: String) => topic
            case _                            => halt(m"unexpected type")

          arguments.map[Term of Optional[(Text, Optional[Text])]]: argument =>
            argument.absolve match
              case '{($key, $value: value)} => key.term match
                case Term.Literal(key: String) =>
                  if key == "" then halt(m"HTML tag attributes must be named")
                  else (Type.Constant(key): Type).absolve match
                    case '[type key <: Label; key] =>
                      val found: Optional[Term] =
                        Term.summon[key is Attribute in form on (? >: topic)].or:
                          Term.summon[key is Attribute in form].let: global =>
                            if placed(global.tpe) then Unset else global

                      val typeclass = found.or:
                        halt(m"the attribute $key cannot be used on the element <$topic>")

                      typeclass.absolve match
                        case '{type result; $expr: Attribute { type Topic = result }} =>
                          val attributive =
                            Term.summon[(? >: value) is Attributive to result].or:
                              halt:
                                m"""
                                  ${described(Type[value])} cannot be the value of the attribute
                                  $key, which takes ${kind(Type[result])}
                                """

                          attributive.absolve match
                            case '{$converter: Attributive} =>
                              // Lift the key as a `String` and reconstruct the `Text` at
                              // runtime (`.tt`): splicing a lifted opaque `Text` literal into a
                              // capture-checked consumer would demand a spurious `Text^` on it.
                              '{$converter.attribute(${Term(key)}.tt, $value)}

                case _ =>
                  halt(m"unable to determine attribute key type")

    // The presets are widened to the attribute map's value type so that the concatenation's
    // two operands agree; it is right-biased, so a supplied attribute overrides a preset.
    val presets2 = '{$presets: Map[Text, Optional[Text]]}
    val list = Term.list[Optional[(Text, Optional[Text])]](attributes.to(proscenium.List))
    val supplied = '{$list.compact.to[Map]}
    val attrsExpr = '{Attributes.from($presets2 + $supplied)}
    '{$tag.node($attrsExpr)}.term.narrow[result]

  // The frozen `Array[String | Null]^{}` itself: pure under `-Zfrozen-pure`, which classifies
  // an opaque alias over a frozen array as deriving from no capability class.
  opaque type Attributes = Array[String | Null]^{}

  object Attributes:
    val empty: Attributes = Array.empty[String | Null]

    // The attributes render as they would appear in an element's start tag, braced and prefixed
    // `html`: distinct from a `Map`'s `{k → v}` (whose keys and values would show as `t"…"`
    // literals) and from xylophone's `xml{…}`. A valueless attribute shows as a bare name, as it
    // does in HTML source. The storage is read directly, since an accessor on the opaque type is
    // unavailable through a subtype of it.
    given inspectable: [attributes <: Attributes] => attributes is Inspectable = attributes =>
      val array = storage(attributes)
      val builder: StringBuilder = new StringBuilder("html{")
      var index = 0

      while index < array.length do
        if index > 0 then builder.append(", ")
        builder.append(array(index))
        val value = array(index + 1)

        if value != null then
          builder.append("=\"")
          var offset = 0

          while offset < value.length do
            builder.append(Inspectable.escape(value.charAt(offset)).s)
            offset += 1

          builder.append('"')

        index += 2

      builder.append('}').toString.tt

    def apply(pairs: (Text, Optional[Text])*): Attributes =
      if proscenium.List.nil(pairs) then empty else
        val n = proscenium.List.size(pairs)
        val buffer = Array.allocate[String | Null](n*2)
        var i = 0

        proscenium.List.iterator(pairs).foreach: pair =>
          buffer(i*2) = pair._1.s
          buffer(i*2 + 1) = pair._2.lay(null: String | Null)(_.s)
          i += 1

        Array.freeze(buffer)

    def from(map: Map[Text, Optional[Text]]): Attributes =
      // The stdlib view is taken once: `Attributes` defines its own `nil`, `size` and
      // `foreach` extensions, which shadow the generic ones for every receiver in this scope.
      val entries = map.stdlib

      if entries.isEmpty then empty else
        val n = entries.size
        val buffer = Array.allocate[String | Null](n*2)
        var i = 0

        entries.foreach: (k, v) =>
          buffer(i*2) = k.s
          buffer(i*2 + 1) = v.lay(null: String | Null)(_.s)
          i += 1

        Array.freeze(buffer)

    // Construct an `Attributes` directly from an interleaved frozen array. The
    // caller guarantees the array's length is even and that every key slot
    // (even index) holds a non-null `String`. Used by the parser, which
    // assembles the interleaved array as it tokenizes attributes.
    private[honeycomb] inline def fromInterleaved(array: Array[String | Null]^{}): Attributes =
      array

    // Unwrap to the raw `Array[String | Null]` for hot-path internal access.
    // Safe within the package: the storage is shared but never mutated outside
    // construction.
    private[honeycomb] inline def storage(attrs: Attributes): scala.Array[String | Null] =
      attrs.asInstanceOf[scala.Array[String | Null]]

    // The pairs in document order, so `attributes.to[List]` (and `[Ledger]`, …) need no
    // hand-written conversion; a valueless attribute pairs its name with `Unset`.
    given traversable: Attributes is Traversable by (Text, Optional[Text]) = _.iterator

    extension (attrs: Attributes)
      // Not `inline`: expansion outside this file re-typechecks the body where the opaque
      // is abstract, so the array operations no longer resolve.
      def size: Int = storage(attrs).length/2
      def isEmpty: Boolean = storage(attrs).length == 0
      def nonEmpty: Boolean = storage(attrs).length > 0
      def nil: Boolean = storage(attrs).length == 0

      def apply(key: Text): Optional[Text] =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var i = 0

        while i < n do
          if a(i) == keyStr then
            val value = a(i + 1)
            return if value == null then Unset else value.asInstanceOf[Text]

          i += 2

        Unset

      def contains(key: Text): Boolean =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var i = 0

        while i < n do
          if a(i) == keyStr then return true
          i += 2

        false

      // The keys at the even slots of the storage, read in place.
      def keys: Iterator[Text]^ =
        val a = storage(attrs)

        new Iterator[Text]:
          private var i: Int = -2
          update def advance(): Boolean = { i += 2; i < a.length }
          def current: Text = a(i).asInstanceOf[Text]

      def iterator: Iterator[(Text, Optional[Text])]^ =
        val a = storage(attrs)

        new Iterator[(Text, Optional[Text])]:
          private var i: Int = -2
          update def advance(): Boolean = { i += 2; i < a.length }

          def current: (Text, Optional[Text]) =
            val v = a(i + 1)
            (a(i).asInstanceOf[Text], if v == null then Unset else v.asInstanceOf[Text])

      def toMap: Map[Text, Optional[Text]] =
        val a = storage(attrs)

        // `VectorMap` (the `Ledger` substrate), so the wrapped `Map` still iterates its
        // attributes in document order.
        if a.length == 0 then Map.from(VectorMap.empty[Text, Optional[Text]]) else
          val b = VectorMap.newBuilder[Text, Optional[Text]]
          var i = 0

          while i < a.length do
            val v = a(i + 1)
            b += ((a(i).asInstanceOf[Text], if v == null then Unset else v.asInstanceOf[Text]))
            i += 2

          Map.from(b.result())

      def each(action: (Text, Optional[Text]) => Unit): Unit =
        val a = storage(attrs)
        var i = 0

        while i < a.length do
          val v = a(i + 1)
          action(a(i).asInstanceOf[Text], if v == null then Unset else v.asInstanceOf[Text])
          i += 2

      // O(N): finds and excludes the matching index, returning a new `Attributes`
      // whose backing array is two slots shorter. If the key is absent, returns
      // `attrs` unchanged so callers don't allocate gratuitously.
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
          val nu = Array.allocate[String | Null](n - 2)
          if idx > 0 then nu.place(attrs, 0, 0, idx)
          if idx < n - 2 then nu.place(attrs, idx + 2, idx, n - 2 - idx)
          Array.freeze(nu)

      inline def `-`(key: Text): Attributes = removed(key)

      def `--`(others: Iterable[Text]): Attributes =
        if isEmpty then attrs else
          var result: Attributes = attrs

          others.foreach: k => result = result.removed(k)

          result

      // Updates an existing key in place (preserving order) or appends a new pair
      // at the end. Always returns a new `Attributes` (the storage is immutable).
      def updated(key: Text, value: Optional[Text]): Attributes =
        val a = storage(attrs)
        val keyStr: String = key.s
        val n = a.length
        var idx = -1
        var i = 0

        while idx < 0 && i < n do
          if a(i) == keyStr then idx = i
          i += 2

        if idx >= 0 then
          val nu = Array.allocate[String | Null](n)
          nu.place(attrs, 0, 0, n)
          nu(idx + 1) = value.lay(null: String | Null)(_.s)
          Array.freeze(nu)
        else
          val nu = Array.allocate[String | Null](n + 2)
          nu.place(attrs, 0, 0, n)
          nu(n) = keyStr
          nu(n + 1) = value.lay(null: String | Null)(_.s)
          Array.freeze(nu)

      // Combines two `Attributes`, with the right-hand side overriding duplicate
      // keys (matching `Map ++` semantics). Order: left's keys first (preserving
      // their order), then any new keys from the right.
      def `++`(other: Attributes): Attributes =
        val a = storage(attrs)
        val b = storage(other)

        if b.length == 0 then attrs
        else if a.length == 0 then other
        else
          val total = a.length + b.length
          val nu = Array.allocate[String | Null](total)
          var written = 0
          var i = 0

          while i < a.length do
            val k = a(i).asInstanceOf[String]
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
            val k = b(j).asInstanceOf[String]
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
            val tu = Array.allocate[String | Null](written)
            tu.place(frozen, 0, 0, written)
            Array.freeze(tu)

      def `++`(other: Map[Text, Optional[Text]]): Attributes =
        // The stdlib view, as in `from` above: `Attributes` shadows the generic `nil`.
        if other.stdlib.isEmpty then attrs else attrs ++ Attributes.from(other)

      // Structural equality: same key/value pairs in the same order. Provided
      // explicitly because `Object.equals` on the underlying array would
      // give reference equality.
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
            val k = a(i).asInstanceOf[String]
            val va = a(i + 1)
            // Locate key in `b`.
            var j = 0
            var found = -1

            while found < 0 && j < n do
              if b(j) == k then found = j
              j += 2

            if found < 0 then ok = false
            else
              val vb = b(found + 1)
              if va != vb then ok = false

            i += 2

          ok

      def hashAttributes: Int =
        // Order-independent: XOR of (key.hash * 31 ^ value.hash) — matches the
        // previous `Attributes.hashCode` contract.
        val a = storage(attrs)
        var h = 0
        var i = 0

        while i < a.length do
          val k = a(i)
          val v = a(i + 1)
          val kh = if k == null then 0 else k.hashCode
          val vh = if v == null then Unset.## else v.hashCode
          h = h ^ (kh*31 ^ vh)
          i += 2

        h

      def showAttributes: String =
        val a = storage(attrs)
        val sb = new jl.StringBuilder("Attributes(")
        var i = 0

        while i < a.length do
          if i > 0 then sb.append(", ")
          sb.append(a(i).asInstanceOf[String])
          sb.append(" -> ")
          val v = a(i + 1)
          sb.append(if v == null then Unset.toString else v.toString)
          i += 2

        sb.append(")").toString
