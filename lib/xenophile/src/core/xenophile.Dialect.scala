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
package xenophile

import anticipation.*
import vacuous.*

// The prototype of a member of a foreign type: a field has no parameters (`Unset`); a method
// records its parameter types. `result` is the foreign type the member produces. `module`, when
// set, qualifies the member with the fully-qualified module it belongs to — used by ecosystems
// (such as WIT) whose members must be addressed by a module identifier at the point of invocation;
// it is `Unset` for grammars that need no such qualifier. `resource`, when set, names the stateful
// foreign type (a WIT `resource`) the member is a method of, so an invocation can address it (e.g.
// `[method]output-stream.blocking-write-and-flush`) and thread the receiver's handle. A `static`
// member of a resource (a WIT `static` function or `constructor`) is addressed through the
// resource but takes no receiver. `optional` is how many of a method's parameters, counted from
// the last, need not be given. `alternatives` are the other prototypes a method of the same name
// has, where a name is overloaded: a call is made by the first which its arguments suit.
case class Prototype
  ( parameters: Optional[List[Foreign.Type]],
    result:     Foreign.Type,
    module:     Optional[Text] = Unset,
    resource:   Optional[Text] = Unset,
    static:     Boolean = false,
    writable:   Boolean = false,
    optional:     Int             = 0,
    alternatives: List[Prototype] = Nil )

// A grammar for a particular foreign type system: parses a definitions source into a map from each
// foreign type name to its members' prototypes. Keyed on an ecosystem so the macro stays agnostic.
//
// A dialect whose definitions live in compiled artefacts on the classpath (such as Kotlin
// `@Metadata` in classfiles) rather than in a text resource declares itself self-resolving
// (`resolves`) and answers `resolve` on demand, per foreign type name; such an ecosystem needs
// no `Interface` (there is no `Locus`), and an `Unset` resolution means the type is unknown.
object Dialect:
  // The name the prototype of indexing a value of a foreign type is defined under, for a
  // type whose values are indexed as an array is, and which is not one.
  val Index: Text = "[]".tt

trait Dialect:
  def parse(source: Text): Map[Text, Map[Text, Prototype]]

  // The foreign types each foreign type may stand in for: those it inherits from, however
  // distantly. A value of a type is accepted where one of these is the parameter's type. A
  // grammar with no inheritance has none.
  def ancestors(source: Text): Map[Text, List[Text]] = Map()

  // The function types the definitions declare, by name: the types of the values a function
  // is given when it is passed where one of them is wanted, and the type of what it is to
  // yield. A grammar with no function types has none.
  def callbacks(source: Text): Map[Text, Prototype] = Map()

  // The foreign types a new value can be made of, by name, with the parameters each is made
  // from. A grammar with no constructors has none.
  def constructors(source: Text): Map[Text, Prototype] = Map()

  // The foreign types which are records, whose values are written out as named values, each
  // with the names of the members a value must have. The members themselves, and their
  // types, are among the definitions. A grammar with no records has none.
  def records(source: Text): Map[Text, List[Text]] = Map()

  // The scopes each foreign type is to be found in, for a type which is not found in them
  // all: the kinds of program whose globals it is among. A grammar with no scopes has none.
  def exposure(source: Text): Map[Text, List[Text]] = Map()

  // The name the members of a foreign type which belong to the type itself, and not to a
  // value of it, are defined under.
  def statics(name: Text): Text = name

  // The foreign type the length of an array is read as, for a grammar whose arrays have a
  // length which can be read. One which has none says nothing of it.
  def length: Optional[Foreign.Type] = Unset
  def resolves: Boolean = false
  def resolve(typeName: Text): Optional[Map[Text, Prototype]] = Unset
