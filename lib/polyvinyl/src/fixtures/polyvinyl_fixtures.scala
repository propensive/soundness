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
package polyvinyl

import anticipation.*
import gossamer.*
import polyvinyl.Specification.Member

// Specification objects for the tests. Each lives in this module, compiled before `test`, so the
// `record` macro can evaluate it while the call sites are being compiled.

object PersonRecords extends TreeProvider(List(
  "name"   -> Member.Value("text"),
  "size"   -> Member.Value("length"),
  "active" -> Member.Value("flag"),
  "raw"    -> Member.Value("tree"),
  "extras" -> Member.Value("params", List("alpha", "beta")),
  "count"  -> Member.Value("counted")))

object NestedRecords extends TreeProvider(List(
  "owner" -> Member.Record(List(
    "name"    -> Member.Value("text"),
    "address" -> Member.Record(List("city" -> Member.Value("text"))))),
  "tags"  -> Member.Record(List("label" -> Member.Value("text"))).many))

object TitleRecords extends TreeProvider(List("title" -> Member.Value("text")))

// Unions chosen by the value's kind, and keyed members read as maps
object ShapeRecords extends TreeProvider(List(
  "id"     -> Member.Union(List(
    "leaf" -> Member.Value("text"),
    "node" -> Member.Record(List("name" -> Member.Value("text"))))),
  "tags"   -> Member.Union(List(
    "leaf"  -> Member.Value("text"),
    "items" -> Member.Value("text").many)),
  "sizes"  -> Member.Union(List(
    "leaf"  -> Member.Value("length"),
    "items" -> Member.Value("length").many)).optional,
  "labels" -> Member.Value("text").keyed,
  "owners" -> Member.Record(List("name" -> Member.Value("text"))).keyed,
  "rows"   -> Member.Union(List("items" -> Member.Value("text").many)).many))

// Fields which fail as they are read, through the reader's `Tactic`
object CountRecords extends TreeProvider(List(
  "first"  -> Member.Value("number"),
  "second" -> Member.Value("number"),
  "third"  -> Member.Value("number").many,
  "kind"   -> Member.Union(List("leaf" -> Member.Value("number")))))

// The remaining specifications are ill-formed: each compiles, but expanding its `record` macro
// fails, which the compiletime tests check.

object UnknownValueRecords extends TreeProvider(List("mystery" -> Member.Value("mystery")))

// A member under each multiplicity, scalar and record
object MultiplicityRecords extends TreeProvider(List(
  "nickname" -> Member.Value("text").optional,
  "aliases"  -> Member.Value("text").many,
  "partner"  -> Member.Record(List("name" -> Member.Value("text"))).optional,
  "pets"     -> Member.Record(List("name" -> Member.Value("text"))).many))

// Instances are keyed by the exact label: `"Text"` is not `"text"`
object MiscasedRecords extends TreeProvider(List("name" -> Member.Value("Text")))

// A field read by an instance raising an error which is not the specification's `Failure`
object MismatchedRecords extends TreeProvider(List("odd" -> Member.Value("mismatched")))
