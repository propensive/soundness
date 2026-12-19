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
package ypsiloid

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import hellenism.*
import murmuration.map
import prepositional.*
import vacuous.*

// A YAML document which is known as its reader is compiled, as the code which constructs the
// value it describes: `cp"/plays.yaml".embed[List[Play] in Yaml]` is the list itself, written
// out, in whatever calls it, and nothing of the document, nor anything which reads YAML, is in
// what is compiled.
//
// How a type is followed through a document is `Embeddable.Structural`'s to say, for every
// format; here a document is only read as what that follows. A mapping is its entries, each
// under the text of its key, a sequence its items, and a scalar what YAML resolves it to: an
// integer, a number, a boolean or text. An alias is the node it refers to.
object embedding:
  import Embeddable.Datum
  import Yaml.Form

  val embeddable: Yaml is Embeddable = new Embeddable.Structural:
    type Self = Yaml

    def datum(content: Text, locus: Text)(using Quotes): Datum =
      abortive(read(Yaml.form(Yaml.Parser.parse(content), false)))

  private def read(form: Form): Datum = form match
    case Form.Whole(value)    => Datum.Whole(value)
    case Form.Real(value)     => Datum.Real(value)
    case Form.Integer(value)  => Datum.Words(value.tt)
    case Form.Fraction(value) => Datum.Words(value.tt)
    case Form.Decimal(digits) => Datum.Words(digits.tt)
    case Form.Words(value)    => Datum.Words(value.tt)
    case Form.Flag(value)     => Datum.Flag(value)
    case Form.Null            => Datum.Absent
    case Form.Absent          => Datum.Absent
    case Form.Items(values)   => Datum.Items(values.map(read(_)))
    case Form.Mapping(values) => Datum.Absent
    case Form.Entries(values) => Datum.Entries(Nil, entries(values))

  // The entries of a mapping, which are its keys and values in turn.
  private def entries(values: List[Form]): List[(Text, Datum)] = values match
    case key :: value :: more => (label(key), read(value)) :: entries(more)
    case _                    => Nil

  private def label(key: Form): Text = read(key) match
    case Datum.Words(text)  => text
    case Datum.Whole(value) => java.lang.Long.toString(value).nn.tt
    case Datum.Real(value)  => java.lang.Double.toString(value).nn.tt
    case Datum.Flag(value)  => (if value then "true" else "false").tt
    case _                  => "".tt
