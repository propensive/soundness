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

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import hellenism.*
import denominative.*
import murmuration.{bind, to}
import rudiments.*
import prepositional.*
import turbulence.*
import vacuous.*

// A TEL document which is known as its reader is compiled, as the code which constructs the
// value it describes: `cp"/plays.tel".embed[List[Play] in Tel]` is the list itself, written
// out, in whatever calls it, and nothing of the document, nor anything which reads TEL, is in
// what is compiled.
//
// How a type is followed through a document is `Embeddable.Structural`'s to say, for every
// format; here a document is only read as what that follows. A document is its compounds, each
// under its keyword, and so is a compound which has children; its atoms are its parts without
// a name, which are the first fields of a case class, in order. A compound which is one atom
// and nothing else is that atom's text. A field's keyword is its name in kebab-case, and a
// field which is a list is every compound of its keyword.
//
// No schema is asked for, so nothing is read by a schema's rules: an atom is a field by its
// position alone, and a keyword with no atom is no flag.
object embedding:
  import Embeddable.Datum

  val embeddable: Tel is Embeddable = new Embeddable.Structural:
    type Self = Tel

    def datum(content: Text, locus: Text)(using Quotes): Datum =
      abortive:
        import hieroglyph.codepages.utf8Codepage
        Datum.Entries(Nil, members(Tel.parse(content.in[Data]).subtree.children))

  private def members(blocks: Array[Tel.Block]^{}): List[(Text, Datum)] =
    blocks.to[List].bind: block =>
      block.compounds.to[List].map: compound =>
        (compound.keyword, read(compound))

  private def read(compound: Tel.Compound): Datum =
    val atoms: List[Datum] =
      compound.atoms.to[List].map { atom => Datum.Words(Positional.text(atom)) }

    val children: List[(Text, Datum)] = members(compound.children)

    atoms match
      case atom :: Nil if children.nil    => atom
      case _                              => Datum.Entries(atoms, children)
