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
import scala.quoted.{Expr, Quotes}

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*

object internal:
  def check[value: Lucid]: Macro[Optionality[value]] =
    if Type[Unset.type] <:< Type[value].widen
    then '{Universal.cast[Optionality[value]](null)}
    else halt(20, 3, m"the type ${Type[value].widen.show} is not an `Optional`")

  def concrete[typeRef: Lucid]: Macro[typeRef is Concrete] =
    Type[typeRef].symbol match
      case Symbol.Abstract(_) => halt(20, 5, m"type ${Type[typeRef].show} is abstract")
      case _                  => '{Concrete[typeRef]()}

  def distinct[typeRef: Lucid, union: Lucid]: Macro[typeRef is Distinct from union] =
    concrete[typeRef]

    if Type[typeRef] <:< Type[union] then
      halt
        ( 20, 2,
          m"""
            type ${Type[typeRef].show} cannot be proven distinct from ${Type[union].show}
          """ )
    else
      '{Distinct[typeRef, union]()}

  def mandatable[typeRef: Lucid]: Macro[typeRef is Mandatable] =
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

  // It implements `or`, so it can use neither that nor `let` and `lay` (their evidence is
  // `check`, above, in this file): an `Optional` which Gigantism returns is matched by its
  // shape instead, which an absent one does not have. Its parameters stay `Expr`s, so that
  // nothing is asked of the types at the thousands of places `or` is called.
  def optimizeOr[value: Lucid](optional: Expr[Optional[value]], default: Expr[value])
  :   Macro[value] =

    optional.absolve match case '{$optional: optionalType} => check[optionalType]

    // A `Term` is invariant in its type, so when `value` is inferred with a refinement or
    // capture annotation that the `default` argument's own type lacks (common in macro
    // contexts, e.g. an abstract `Relative` type with `^`-annotated members), splicing
    // `default` into a `value`-typed position fails. Drop it to a term of `Any`
    // so its splice carries no constraint, and cast each branch to `value` instead;
    // the result is cast to `value` at the boundary anyway.
    val anyOptional: Term of Optional[Any] = optional.term.narrow[Optional[Any]]
    val anyDefault: Term of Any = default.term.narrow[Any]

    def fallback: Term =
      ' {
          $anyOptional match
            case Unset => $anyDefault
            case other => other
        }

    // The receiver with its default spliced into an `optimizable` call it ends in, or nothing
    // if it does not end in one. It is all or nothing: the fallback embeds the whole receiver,
    // so it stands in place of the whole receiver, and never inside one of the receiver's own
    // `Inlined` nodes, whose bindings (the receiver's arguments) would then be evaluated once
    // for the node and once more for the copy within it.
    def optimize(term: Term): Optional[Term] = term match
      case inlined: Term.Inlined => inlined.call match
        case Term.Apply(Term.Apply(Term.TypeApply(Term.Ident(name), _*), _*), _*)
        if name.s == "optimizable" =>
          inlined.body match
            case Term.Typed(Term.If(present, value, _), tpe) =>
              inlined.wrap(Term.Typed(Term.If(present, value, default.term), tpe))

            case Term.If(present, value, _) =>
              inlined.wrap(Term.If(present, value, default.term))

            case _ =>
              Unset

        case _ =>
          optimize(inlined.body) match
            case optimized: Term => inlined.wrap(optimized)
            case _               => Unset

      case _ =>
        Unset

    val optimized: Term of Any = optimize(optional.term) match
      case optimized: Term => optimized.narrow[Any]
      case _               => fallback.narrow[Any]

    '{Universal.cast[value]($optimized)}
