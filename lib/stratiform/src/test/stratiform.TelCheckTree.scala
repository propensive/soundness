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
package stratiform

import anticipation.*
import gossamer.*
import rudiments.*
import vacuous.*
import murmuration.to

import CheckFormat.CheckTree

// Projects a Scala Tel.Document into the cross-language CheckTree that the
// upstream `.check` fixtures parse to. The Rust reference implementation
// uses snake_case field names; Scala uses camelCase. Field-name keys here
// follow the Rust naming so the comparison is symmetric.

object TelCheckTree:

  def of(tel: Tel): CheckTree = tel.document.lay(CheckTree.Variant("<no-doc>", Unset)): doc =>
    of(doc)

  def of(document: Tel.Document): CheckTree =
    CheckTree.Struct
      ( "Document",
        List
         ( "interpreter_directive" -> ofOptional(document.interpreterDirective)(s => CheckTree.Str(s)),
           "pragma"                -> ofOptional(document.pragma)(ofPragma),
           "line_endings"          -> ofLineEndings(document.lineEndings),
           "children"              -> ofArray(document.children)(ofBlock) ) )

  // The reference is projected as its canonical flat rendering
  // (`domain/name[:selector]`), the shape the Rust reference
  // implementation's dumps use since it adopted the LIRA pragma grammar.
  private def ofPragma(p: Tel.Pragma): CheckTree =
    val (major, minor) = p.version
    CheckTree.Struct
      ( "Pragma",
        List
         ( "version"   -> CheckTree.Tuple(List(CheckTree.Num(major), CheckTree.Num(minor))),
           "reference" -> ofOptional(p.reference)(r => CheckTree.Str(r.text)),
           "layers"    -> CheckTree.Sequence((p.layers.map(l => CheckTree.Str(l))).to[List]),
           "signature" -> ofOptional(p.signature)(s => CheckTree.Str(s)),
           "sigil"     -> ofOptional(p.sigil)(c => CheckTree.Str(Text(c.tt))),
           "children"  -> ofArray(p.children)(ofBlock) ) )

  private def ofLineEndings(lineEndings: Tel.LineEndings): CheckTree = lineEndings match
    case Tel.LineEndings.Lf   => CheckTree.Variant("LF", Unset)
    case Tel.LineEndings.Crlf => CheckTree.Variant("CRLF", Unset)

  private def ofBlock(block: Tel.Block): CheckTree =
    CheckTree.Struct
      ( "Block",
        List
         ( "comments"             -> ofArray(block.comments)(ofComment),
           "tabulation"           -> ofOptional(block.tabulation)(ofTabulation),
           "compounds"            -> ofArray(block.compounds)(ofCompound),
           "trailing_blank_lines" -> CheckTree.Num(block.trailingBlankLines) ) )

  private def ofComment(comment: Tel.Comment): CheckTree =
    CheckTree.Struct("Comment", List("text" -> CheckTree.Str(comment.text)))

  private def ofTabulation(tabulation: Tel.Tabulation): CheckTree =
    CheckTree.Struct
      ( "Tabulation",
        List
         ( "marker_offsets" -> CheckTree.Sequence(tabulation.markerOffsets.to[List].map(CheckTree.Num(_))),
           "headings"       -> CheckTree.Sequence(tabulation.headings.to[List].map(h => CheckTree.Str(h))) ) )

  private def ofCompound(compound: Tel.Compound): CheckTree =
    CheckTree.Struct
      ( "Compound",
        List
         ( "keyword"  -> CheckTree.Str(compound.keyword),
           "atoms"    -> ofArray(compound.atoms)(ofAtom),
           "remark"   -> ofOptional(compound.remark)(s => CheckTree.Str(s)),
           "children" -> ofArray(compound.children)(ofBlock) ) )

  private def ofAtom(atom: Tel.Atom): CheckTree = atom match
    case Tel.Atom.Inline(text, precedingSpaces) =>
      CheckTree.Struct
        ( "Inline",
          List
           ( "text"             -> CheckTree.Str(text),
             "preceding_spaces" -> CheckTree.Num(precedingSpaces) ) )

    case Tel.Atom.Source(text) =>
      CheckTree.Struct("Source", List("text" -> CheckTree.Str(text)))

    case Tel.Atom.Literal(delimiter, text) =>
      CheckTree.Struct
        ( "Literal",
          List
           ( "delimiter" -> CheckTree.Str(delimiter),
             "text"      -> CheckTree.Str(text) ) )

  private def ofOptional[value](opt: Optional[value])(f: value => CheckTree): CheckTree =
    opt.lay(CheckTree.Variant("None", Unset))(v => CheckTree.Variant("Some", f(v)))

  private def ofArray[value](items: Array[value])(f: value => CheckTree): CheckTree =
    CheckTree.Sequence(items.to[List].map(f))
