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
package vacuous

import scala.collection.immutable.List
import scala.quoted.{Expr, Quotes, quotes}

import fulminate.*
import gigantism.*
import prepositional.*

object internal:
  def check[value: Lucid](using Quotes): Term of Optionality[value] =
    if Type[Unset.type] <:< Type[value].widen
    then '{null.asInstanceOf[Optionality[value]]}
    else halt(20, 3, m"the type ${Type[value].widen.show} is not an `Optional`")

  def concrete[typeRef: Lucid](using Quotes): Term of (typeRef is Concrete) =
    Type[typeRef].symbol match
      case Symbol.Abstract(_) => halt(20, 5, m"type ${Type[typeRef].show} is abstract")
      case _                  => '{Concrete[typeRef]()}

  def distinct[typeRef: Lucid, union: Lucid](using Quotes)
  :   Term of (typeRef is Distinct from union) =

    concrete[typeRef]

    if Type[typeRef] <:< Type[union] then
      halt
        ( 20, 2,
          m"""
            type ${Type[typeRef].show} cannot be proven distinct from ${Type[union].show}
          """ )
    else
      '{Distinct[typeRef, union]()}

  def mandatable[typeRef: Lucid](using Quotes): Term of (typeRef is Mandatable) =
    var seen = false

    def recur(tpe: Type): Type = tpe match
      case Type.Union(left, right) =>
        if left <:< Type[Unset] then
          seen = true
          recur(right)
        else if right <:< Type[Unset] then
          seen = true
          recur(left)
        else
          Type.Union(recur(left), recur(right))

      case other =>
        other

    recur(Type[typeRef]).absolve match case '[type result <: typeRef; result] =>
      if seen then '{Mandatable[typeRef, result]()}
      else halt(20, 1, m"the value is not an `Optional`")

  // Not converted. It implements `or`, so it can use neither that nor `let` and `lay` (their
  // evidence is `check`, above, in this file) on the `Optional`s which Gigantism returns; and
  // it rebuilds an `Inlined` node around its call, which Gigantism has no constructor for.
  def optimizeOr[value: Lucid](optional: Expr[Optional[value]], default: Expr[value])
  :   Macro[value] =

    import quotes.reflect.*

    optional.absolve match case '{$optional: optionalType} => check[optionalType]

    // `Expr` is invariant, so when `value` is inferred with a refinement or capture
    // annotation that the `default` argument's own type lacks (common in macro
    // contexts, e.g. an abstract `Relative` type with `^`-annotated members), splicing
    // `default` into a `value`-typed position fails. Drop it to an untyped `Expr[Any]`
    // so its splice carries no constraint, and cast each branch to `value` instead;
    // the result is cast to `value` at the boundary anyway.
    val anyOptional: Expr[Optional[Any]] = optional.asTerm.asExprOf[Optional[Any]]
    val anyDefault: Expr[Any] = default.asTerm.asExpr

    def fallback: Term =
      ' {
          $anyOptional match
            case Unset => $anyDefault
            case other => other
        }

      . asTerm

    // The receiver with its default spliced into an `optimizable` call it ends in, or nothing
    // if it does not end in one. It is all or nothing: the fallback embeds the whole receiver,
    // so it stands in place of the whole receiver, and never inside one of the receiver's own
    // `Inlined` nodes, whose bindings (the receiver's arguments) would then be evaluated once
    // for the node and once more for the copy within it.
    def optimize(term: Term): Option[Term] = term match
      case
        ( inlined@Inlined
            ( call@Some(Apply(TypeApply(Ident("optimizable"), _), _)), bindings, term ) ) =>

        term match
          case Typed(Apply(select, List(_)), typeTree) =>
            Some(Inlined(call, bindings, Typed(Apply(select, List(default.asTerm)), typeTree)))

          case term =>
            None

      case Inlined(call, bindings, term) =>
        optimize(term).map(Inlined(call, bindings, _))

      case term =>
        None

    val optimized: Term = optimize(optional.asTerm).getOrElse(fallback)

    '{${optimized.asExpr}.asInstanceOf[value]}.asExprOf[value]
