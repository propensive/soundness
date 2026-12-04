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

import prepositional.*

type Macro[result] = Quotes ?=> Expr[result]

// The native-typed counterparts of `Expr.ofList` and `Varargs`: macro code holding a native
// `List` of already-lifted expressions builds the lifted native list (or a varargs splice)
// directly, with the stdlib hop confined here. `Lifts.Varargs` is the extractor counterpart,
// yielding a varargs argument's element expressions as a native `List`. (Named `Lifts`, not
// `Exprs`: the wildcard `scala.quoted.*` import would shadow an `Exprs` here at use sites.)
object Lifts:
  def list[element: Type](elements: List[Expr[element]])(using Quotes): Expr[List[element]] =
    List.quoted(elements)

  def varargs[element: Type](elements: List[Expr[element]])(using Quotes)
  :   Expr[scala.Seq[element]] =

    // stdlib bridge: `Varargs` takes a stdlib `Seq`; this is the confined hop.
    scala.quoted.Varargs(elements.stdlib)

  object Varargs:
    def unapply[element](expr: Expr[scala.Seq[element]])(using Quotes)
    :   Option[List[Expr[element]]] =

      scala.quoted.Varargs.unapply(expr).map(List.from(_))

inline def every[value]: Every[value] = ${Every.summonAll[value]}

// The `scala.quoted.Type` which a quote needs for a type it mentions, from a `Type of topic` in
// scope. It is at the top level, to be imported, since the companion of `Type` is not in the
// implicit scope of a `scala.quoted.Type`. And it is in this file, not beside `Type`: a splice
// which the compiler interprets cannot load the top-level definitions of a file whose name has a
// dot in it.
given quotedTypeWitness: [topic <: AnyKind] => (tpe: gigantism.Type of topic) => Quotes
=>  scala.quoted.Type[topic] =
  gigantism.Type.quoted(tpe)

// A type the compiler inferred, where a macro expected one which was written, can arrive marked
// `@scala.caps.internal.inferred` (Scala 3.11, as Proscala 1.3.0 builds it): the type argument
// `"library"` as `"library" @inferred`, or an `Optional[value]` as `(Unset | value) @inferred`.
// The annotation says nothing a macro which reads the type's shape wants to know, and hides the
// shape from a pattern such as `ConstantType(_)` or `OrType(_, _)`. `uninferred` is the type
// beneath it, and the type itself where there is no such annotation; a macro applies it to any
// type whose shape it is about to match on. Other annotations are left in place.
extension (using quotes: Quotes)(repr: quotes.reflect.TypeRepr)
  def uninferred: quotes.reflect.TypeRepr =
    import quotes.reflect.*

    repr match
      case AnnotatedType(underlying, annotation) =>
        val symbol = annotation.tpe.typeSymbol

        if symbol.name == "inferred" && symbol.owner.fullName.startsWith("scala.caps.internal")
        then underlying.uninferred
        else repr

      case _ =>
        repr

inline def metaprogramming(using quotes: Quotes): Metaprogramming(quotes) =
  Metaprogramming(quotes)

case class Metaprogramming(tracked val quotes: Quotes):
  import dotty.tools.dotc.core.*
  import quotes.reflect.*

  private val context: Contexts.Context = quotes.asInstanceOf[runtime.impl.QuotesImpl].ctx

  case class Import(wildcard: Boolean, term: quotes.reflect.TermRef)

  def imports: List[Import] =
    def recur(context: Contexts.Context, found: List[Import]): List[Import] =
      if context == dotty.tools.dotc.core.Contexts.NoContext then found else

        val found2 = if !context.isImportContext then found else
          val info = context.importInfo.nn
          val termRef = info.site(using context).asInstanceOf[quotes.reflect.TermRef]

          Import(info.isWildcardImport, termRef) :: found

        recur(context.outer, found2)

    recur(context, Nil)
