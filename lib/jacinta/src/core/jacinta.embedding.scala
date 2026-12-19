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
package jacinta

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import fulminate.*
import gigantism.*
import gossamer.*
import hellenism.*
import hieroglyph.*
import murmuration.to
import prepositional.*
import rudiments.*
import vacuous.*

// A JSON document which is known as its reader is compiled, as the code which constructs the
// value it describes: `cp"/cataclysm/properties.json".embed[Map[Text, Property] in Json]` is the
// map itself, written out, in whatever calls it.
//
// The document is a resource on the classpath of the compilation, and need be nowhere else:
// what is compiled has the value and no trace of the document, and nothing parses JSON when it
// runs, on any platform. Nor does it need Jacinta, which is asked for only by the compiler.
//
// How a type is followed through a document is `Embeddable.Structural`'s to say, for every
// format; here a document is only read as what that follows. An object is its members, an
// array its items, and a number is an integer where it is written as one.
object embedding:
  import Embeddable.Datum

  val embeddable: Json is Embeddable = new Embeddable.Structural:
    type Self = Json

    def datum(content: Text, locus: Text)(using Quotes): Datum =
      abortive:
        import hieroglyph.codepages.utf8Codepage
        read(Json.Ast.parse(content.in[Data], false))

  private def read(ast: Json.Ast)(using Tactic[Json.Error]): Datum =
    if ast.isString then Datum.Words(ast.string)
    else if ast.isBoolean then Datum.Flag(ast.boolean)
    else if ast.isLong then Datum.Whole(ast.long)
    else if ast.isNumber then Datum.Real(ast.double)
    else if ast.isArray then Datum.Items(ast.array.to[List].map(read(_)))
    else if ast.isObject then
      val (names, members) = ast.obj

      Datum.Entries(Nil, names.to[List].zip(members.to[List]).map { (name, item) => (name.tt, read(item)) })
    else Datum.Absent
