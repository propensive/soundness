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
package frontier

import dotty.tools.dotc.core

import anticipation.*
import gossamer.*
import prepositional.*
import proscenium.*
import rudiments.*
import vacuous.*

// The givens of a classpath: every public `given`, and every implicit value, which can be
// reached through packages and objects alone, and so imported. They are read from the TASTy of
// each jar and each directory of classes, by the compiler which is on the classpath of whoever
// asks, and the index of each entry is kept in the user's cache directory, so that an entry
// which has not changed is read in milliseconds wherever it is asked for again.
//
// Making an index which is not in the cache takes seconds, and is done by the thread which
// asks: a tool which knows a classpath before it needs its givens asks for them then, in a task
// of its own, and whatever asks afterwards finds them made.
object Givens:
  // The givens of a classpath, which is the whole of what a compiler would be given: the
  // classes of the standard library are needed to read the others.
  def apply[path: Abstractable across Paths to Text](classpath: List[path]): Givens =
    val separator: Text = java.io.File.pathSeparator.nn.tt
    new Givens(Indexer.index(classpath.map(_.generic).join(separator).s))

  // The givens of the classpath a compiler was given, which are read once for each of its
  // runs: for a tool which drives the compiler itself.
  def of(compiler: core.Contexts.Context): Givens = new Givens(Indexer.of(using compiler))

  // A given: the package or object it is imported from, by the path it is written with; its
  // name; the classes it is an instance of; and the class its `Self` is, if it has one and it
  // is a class. An anonymous given has the name the compiler gave it.
  final class Instance private[frontier] (private val entry: Indexer.Entry):
    val scope: Text = entry.scope.tt
    val name: Text = entry.label.tt
    val typeclasses: List[Text] = entry.keys.to(List).map(_.tt)
    val self: Optional[Text] = if entry.self.isEmpty then Unset else entry.self.tt

    // What an `import` of the given names.
    def path: Text = if entry.scope.isEmpty then name else t"$scope.$name"

    // The given as a compiler has it: a reference to it as a member of the object it is
    // imported from, which is not the one it is defined in where the object inherits it. There
    // is none if the compiler's classpath does not have it, and more than one if its name is
    // overloaded.
    def references(using core.Contexts.Context): List[core.Types.TermRef] =
      Indexer.resolve(entry).to(List).map(_.reference)

final class Givens private[frontier] (private val index: Indexer.Index):
  // Every given of the classpath, in the order of its entries.
  lazy val instances: List[Givens.Instance] = index.entries.to(List).map(Givens.Instance(_))

  // The givens which are instances of a typeclass, named by the path it is written with
  // (`gossamer.Decimalizer`), and which are for a `Self` of another class, if one is named. A
  // class or an opaque type is named where it is defined, and not by an alias or an export of
  // it: `Text` is `anticipation.internal.Text`. A given whose `Self` is no class — a type
  // parameter, above all — is for any.
  def apply(typeclass: Text, self: Optional[Text] = Unset): List[Givens.Instance] =
    index(typeclass.s, self.or(t"").s).to(List).map(Givens.Instance(_))

  // The givens which are for a type as a compiler has it: the instances of its class, for its
  // `Self` if it has one.
  def lookup(target: core.Types.Type)(using core.Contexts.Context): List[Givens.Instance] =
    Indexer.matching(index, target).to(List).map(Givens.Instance(_))
