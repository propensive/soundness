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
package probably

import anticipation.*
import gossamer.*
import nomenclature.*
import prepositional.*
import rudiments.*
import spectacular.*

// The naming plane for tags: `Name[Tagging]`. A tag is constrained to identifier characters
// and `-`, so it can be typed unquoted on a command line (`tag:slow`, `not:tag:network`)
// and completed by a shell without escaping.
object Tagging:
  inline given nominative: Tagging is Nominative under MustMatch["[A-Za-z_][A-Za-z0-9_-]*"] = !!

sealed trait Tagging

@unexported
object Tag:
  given showable: Tag is Showable = _.text
  given inspectable: Tag is Inspectable = tag => t"Tag(${tag.text})"

  // A validated name IS a tag wherever a tag is expected: `test(m"…", n"slow")` reads as it
  // should, with the literal checked at compile time against the `Tagging` rule. (With
  // `Probing`'s plane also in scope, a literal that is a valid Java identifier infers to the
  // intersection of the two planes, which is a `Name[Tagging]` by covariance.)
  given conversion: Conversion[Name[Tagging], Tag] = Tag(_)

// A label on a test, benchmark, stress test or profile, orthogonal to its name, moniker and
// kind: `slow`, `network`, `nightly`. A selection admits by tag (`tag:slow,network`: any of)
// and excludes by tag (`not:tag:slow`), and a host can enumerate the tags a classpath carries.
// Its own type rather than a bare `Text`, so a declaration cannot mistake a description for a
// tag, and validated at compile time through nomenclature, like a moniker. An `into` type, so
// a `Name[Tagging]` literal is accepted directly (via `Tag.conversion`).
into case class Tag(name: Name[Tagging]) derives Discernible:
  def text: Text = name
