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
package gigantism

import scala.quoted.*

// What a macro gives: a term whose type is `result` or narrower, made where the compiler's
// `Quotes` are at hand. A macro is declared with it as its result, `def twice(value: Term of
// Int): Macro[Int]`, and so needs no `using` clause for the `Quotes`, which are in scope in its
// body, are passed on to another macro it calls, and are supplied by the splice it is called
// from. The body may give a term of a narrower type than it declares, and a `Macro[Int]` is a
// `Macro[Any]`. What one macro gives is passed to a parameter which is known by a bound, a
// `Term of (? <: Int)`, since its type is not known exactly.
type Macro[+result] = Quotes ?=> Term { type Topic <: result }

// The compiler takes the standard library's lists, and gives them. These two are the only
// places in Gigantism where a list of ours becomes one of the compiler's, each element made
// into what the compiler knows it as on the way.
private[gigantism] def lowered[element, raw](list: List[element])(lambda: element => raw)
:   scala.collection.immutable.List[raw] =

  List.iterator(list).map(lambda).toList

private[gigantism] def lowered[element](list: List[element])
:   scala.collection.immutable.List[element] =

  List.iterator(list).toList

inline def every[value]: Every[value] = ${Every.summonAll[value]}

// The compiler's symbols, names and contexts, told apart by which object they are: a symbol is
// unique to its definition, a name is interned, and a context is never rebuilt equal to
// another. They have no companions of ours, so these are given here, for this library alone.
private[gigantism] given compilerSymbolDiscernible
:   [ symbol <: dotty.tools.dotc.core.Symbols.Symbol ] => (symbol is Discernible) =

  scala.Universal.cast[symbol is Discernible](proscenium.equalities.identityEquality[AnyRef])

private[gigantism] given compilerNameDiscernible
:   [ name <: dotty.tools.dotc.core.Names.Name ] => (name is Discernible) =

  scala.Universal.cast[name is Discernible](proscenium.equalities.identityEquality[AnyRef])

private[gigantism] given compilerContextDiscernible
:   [ context <: dotty.tools.dotc.core.Contexts.Context ] => (context is Discernible) =

  scala.Universal.cast[context is Discernible](proscenium.equalities.identityEquality[AnyRef])

inline def metaprogramming(using quotes: Quotes): Metaprogramming(quotes) =
  Metaprogramming(quotes)

case class Metaprogramming(tracked val quotes: Quotes):
  import dotty.tools.dotc.core.*
  import quotes.reflect.*

  private val context: Contexts.Context = Universal.cast[runtime.impl.QuotesImpl](quotes).ctx

  case class Import(wildcard: Boolean, term: quotes.reflect.TermRef)

  def imports: List[Import] =
    def recur(context: Contexts.Context, found: List[Import]): List[Import] =
      if context == dotty.tools.dotc.core.Contexts.NoContext then found else

        val found2 = if !context.isImportContext then found else
          val info = context.importInfo.nn
          val termRef = Universal.cast[quotes.reflect.TermRef](info.site(using context))

          Import(info.isWildcardImport, termRef) :: found

        recur(context.outer, found2)

    recur(context, Nil)
