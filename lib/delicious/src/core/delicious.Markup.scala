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
package delicious

import scala.collection.mutable

import anticipation.*
import distillate.*
import gossamer.*
import rudiments.*
import vacuous.*

object Markup:
  private final val Start    = '\uE000'
  private final val End      = '\uE001'
  private final val AttrsSep = '\uE002'
  private final val TextSep  = '\uE003'
  private final val AttrSep  = '\u001F'

  def marked(text: Text): Boolean = text.exists: char => char >= Start && char <= TextSep

  private[delicious] def decode(text: Text): Text =
    if !text.contains('%') then text else
      val builder = TextBuilder()
      var index = 0

      while index < text.length do
        val char = Primitive.charAt(text, index)

        if char == '%' && index + 4 < text.length then
          val code = Numerals.int(Primitive.substring(text, index + 1, index + 5), 16)(-1)

          if code < 0 then
            builder.append(char)
            index += 1
          else
            builder.append(code.toChar)
            index += 5
        else
          builder.append(char)
          index += 1

      builder()

  private def reserved(char: Char): Boolean =
    char == '%' || (char >= Start && char <= TextSep) || char < ' '

  private def encode(text: Text): Text =
    if !text.exists(reserved) then text else
      val builder = TextBuilder()

      text.foreach: char =>
        if reserved(char)
        then builder.append(String.format("%%%04x", Integer.valueOf(char.toInt)).nn)
        else builder.append(char)

      builder()

  // Wrap `body` in a marker of the given kind, as the compiler's
  // `DiagnosticMarkup.wrap` does. `body` may itself contain balanced markers.
  // A macro uses this to write a message whose structure survives the compiler:
  // under `-Zsemantic-diagnostics` the markers reach `parse` intact, and every
  // other consumer sees them stripped, leaving `body`'s visible text.
  def wrap(kind: Text, attributes: List[(Text, Text)], body: Text): Text =
    val pairs = attributes.map: (key, value) => t"$key=${encode(value)}"
    val header = pairs.join(AttrSep.tt)
    t"$Start$kind$AttrsSep$header$TextSep$body$End"

  object Role:
    def apply(word: Text): Optional[Role] = values.find(_.word == word).getOrElse(Unset)

  // The part a node plays in the tree which explains a failed contextual resolution.
  enum Role(val glyph: Text) derives Discernible:
    case Resolving extends Role("■")
    case Candidate extends Role("▪")
    case Requires  extends Role("✗")
    case Propose   extends Role("▸")
    case Prohibits extends Role("⊘")
    case Found     extends Role("✓")

    def word: Text = this.identifier.lower

  private def typed(kind: Text, attrs: List[(Text, Text)], children: List[Markup]): Markup =
    def attr(name: Text): Optional[Text] =
      attrs.seek(_(0) == name).let(_(1))

    val rendition = Rendition(attr("style"))

    kind match
      case "type" =>
        val marked: List[(Text, Text)] = attrs.filter(_(0) == "p")

        val decoded: List[Optional[Placeholder]] =
          marked.map: (_, value) => Placeholder.decode(value)

        val placeholders: List[Placeholder] =
          decoded.sweep { case placeholder: Placeholder => placeholder }

        Typed(attr("tasty"), placeholders, rendition, children)

      case "sym"  => Symbolic(attr("name").or(""), attr("full").or(""), rendition, children)
      case "name" => Named(attr("isType").let(_ == "true").or(false), rendition, children)
      case "code" => Code(rendition, children)

      case "tree" =>
        val omitted: Int = attr("omitted").lay(0)(Numerals.int(_)(0))

        Tree(omitted, children)

      case "node" =>
        attr("role").let(Role(_)).lay(Spanned(kind, rendition, children)): role =>
          Node(role, attr("name").or(""), attr("note"), attr("repeated") == "true", children)

      case _      => Spanned(kind, rendition, children)

  // Parse a marked-up string into a tree, following the compiler's
  // `DiagnosticMarkup.parse` semantics exactly: anything that does not form a
  // complete marker is dropped and the surrounding content treated as plain
  // text; the children of an unterminated marker are spliced into its parent.
  def parse(text: Text): List[Markup] =
    val input: String = text

    final class Frame(val kind: Text, val attrs: List[(Text, Text)]):
      val children = mutable.ListBuffer[Markup]()

    // The text read since the last marker, which belongs to the innermost open frame: it is
    // flushed into that frame before another is opened or it is closed, so one builder serves
    // every frame.
    val pending: TextBuilder^ = TextBuilder()

    def flush(frame: Frame^): Unit =
      if !pending.nil then
        frame.children += Textual(pending())
        pending.clear()

    val root = Frame("", Nil)
    var stack: List[Frame^] = List(root)

    // How many frames are on the stack: the root, and one for each marker which is open.
    var depth = 1
    var index = 0

    while index < input.length do
      val char = Primitive.charAt(input, index)

      if char == Start then
        val kindEnd = Primitive.indexOf(input, AttrsSep, index + 1)
        val attrsEnd = if kindEnd < 0 then -1 else Primitive.indexOf(input, TextSep, kindEnd + 1)

        val headerOk = kindEnd > 0 && attrsEnd > 0 &&
          !Primitive.substring(input, index + 1, attrsEnd).exists: char =>
            char == Start || char == End

        if !headerOk then index += 1 else
          stack match
            case top :: _ => flush(top)
            case _        => ()

          val attrs = Primitive.substring(input, kindEnd + 1, attrsEnd).absolve match
            case ""         => Nil

            case attributes =>
              attributes.cut(AttrSep).map: keyValue =>
                keyValue.cut("=", 2) match
                  case List(key, value) => (key, decode(value))
                  case _                => (keyValue, "")

          stack = Frame(Primitive.substring(input, index + 1, kindEnd), attrs) :: stack
          depth += 1
          index = attrsEnd + 1

      else if char == End then
        // A stray `End` at the top level closes nothing. The parent is not bound beside `top`
        // (`case top :: parent :: _`): that binds two `Frame^`s drawn from the same stack,
        // which the separation checker cannot prove distinct. The depth says that there is a
        // parent, `top` is finished with, and only then is the parent matched out of the
        // rest, so one frame is live at a time.
        if depth > 1 then
          stack match
            case top :: rest =>
              flush(top)
              val node = typed(top.kind, top.attrs, top.children.to(List))
              stack = rest
              depth -= 1

              rest match
                case parent :: _ => parent.children += node
                case _           => ()

            case _ =>
              ()

        index += 1

      else if char == AttrsSep || char == TextSep then
        index += 1

      else
        stack match
          case _ :: _ => pending.append(char)
          case _      => ()

        index += 1

    // splice the children of any unterminated markers into their parents
    while depth > 1 do
      stack match
        // As above: one frame live at a time.
        case top :: rest =>
          flush(top)
          val orphans = top.children.toList
          stack = rest

          rest match
            case parent :: _ => parent.children ++= orphans
            case _           => ()

        case _ =>
          ()

      depth -= 1

    flush(root)
    root.children.to(List)

  // The string with all markers removed, keeping only the visible text.
  def plain(text: Text): Text =
    if !marked(text) then text else parse(text).map(_.plain).join

enum Markup derives Discernible:
  case Textual(text: Text)

  case Typed
    ( tasty:        Optional[Text],
     placeholders: List[Placeholder],
     rendition:    Rendition,
     children:     List[Markup] )

  case Symbolic(name: Text, full: Text, rendition: Rendition, children: List[Markup])
  case Named(isType: Boolean, rendition: Rendition, children: List[Markup])
  case Code(rendition: Rendition, children: List[Markup])
  case Spanned(kind: Text, rendition: Rendition, children: List[Markup])

  // A tree, as the explanation of a failed contextual resolution is. Its children are its
  // root `Node`s interleaved with `Textual`s: the line breaks and box-drawing which draw the
  // same tree for a reader of plain text, and which a structured consumer ignores, taking
  // `nodes` instead. `omitted` counts the nodes left out because the tree was too long.
  case Tree(omitted: Int, children: List[Markup])

  // One node of a `Tree`: `name` is what was sought, found or proposed, `note` a remark on
  // it, and `repeated` says its subtree was shown earlier in the tree and is left out here.
  // Its children are the text of its own line, then its child `Node`s, interleaved as in `Tree`.
  case Node
    ( role:     Markup.Role,
      name:     Text,
      note:     Optional[Text],
      repeated: Boolean,
      children: List[Markup] )

  // The child nodes of a `Tree` or a `Node`, without the text that draws them.
  def nodes: List[Markup.Node] = this match
    case Tree(_, children)          => children.sweep { case node: Node => node }
    case Node(_, _, _, _, children) => children.sweep { case node: Node => node }
    case _                          => Nil

  def plain: Text = this match
    case Textual(text)               => text
    case Typed(_, _, _, children)    => children.map(_.plain).join
    case Symbolic(_, _, _, children) => children.map(_.plain).join
    case Named(_, _, children)       => children.map(_.plain).join
    case Code(_, children)           => children.map(_.plain).join
    case Spanned(_, _, children)     => children.map(_.plain).join
    case Tree(_, children)           => children.map(_.plain).join
    case Node(_, _, _, _, children)  => children.map(_.plain).join
