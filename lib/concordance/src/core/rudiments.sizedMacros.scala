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
package rudiments

import scala.caps
import scala.quoted.Quotes

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import murmuration.*
import prepositional.*
import vacuous.*

// The read on a `Sized` array. A literal ordinal — `156.z`, or one of the ordinal literals
// `Prim` … `Sept`, recognised by symbol — is compared with the proven
// length here, in the macro, so the read is total and an out-of-range literal is a compile
// error. A variable ordinal has no literal to check and takes the ordinary `at` route, which
// yields `Optional`. The types are read from the trees rather than from refinements on the
// ordinal, so an ordinal literal keeps its plain type everywhere else (a refined literal type
// infers into every `val` and `var` that binds it, and defeats exact-type typeclass lookups).
object sizedMacros:
  // The array is known by a bound: its type has a capture set, and the set a quote gives it
  // need only be within the one written here, where an exact `Topic` would have to equal it.
  def read[element: Lucid, length <: Int: Lucid]
    ( array:   Term of (? <: Array[element]^{caps.any.rd} & Sized[length]),
      ordinal: Term of Ordinal )
    ( using Quotes )
  :   Term of Any =

    val length: Int = Type[length].dealias match
      case Type.Constant(length: Int) => length
      case other => halt(m"the array's proven length ${other.show} is not a literal")
    // The seven ordinal literals are `final val`s (patterns need a stable identifier), so they
    // are known here by symbol rather than by value.
    val ordinalLiterals: Map[Text, Int] =
      Map
        ( "Prim".tt -> 0,
          "Sec".tt  -> 1,
          "Ter".tt  -> 2,
          "Quat".tt -> 3,
          "Quin".tt -> 4,
          "Sen".tt  -> 5,
          "Sept".tt -> 6 )

    // The literal may be named through the umbrella's export forwarder (`soundness.Quat`) as
    // well as directly (`denominative.Quat`): a separate compiler run — larceny's, or a
    // consumer's — sees the forwarder's symbol, whose owner is the umbrella package.
    def named(symbol: Symbol): Optional[Int] =
      symbol.owner.let(_.fullName.s).let: owner =>
        if owner.startsWith("denominative") || owner.startsWith("soundness")
        then ordinalLiterals.at(symbol.name)
        else Unset
    // Inlining binds an inline parameter to a proxy `val` (`Inlined`'s bindings, or a `Block`'s
    // statements) and refers to it by name, so the walk carries those bindings and follows an
    // identifier to its right-hand side.
    def literal(term: Term, bindings: Map[Symbol, Term]): Optional[Int] =
      def extend(statements: List[Statement]): Map[Symbol, Term] =
        statements.fold(bindings): (bindings, statement) =>
          statement match
            case Definition.Val(symbol, body) =>
              body.lay(bindings)(Map.define(bindings, symbol, _))

            case _ =>
              bindings

      // Inside a lambda the argument arrives before its own inline calls are expanded, as
      // `z(156)` or `Ordinal.zerary(156)`; both pass their integer through unchanged.
      def passes(function: Term): Boolean = function.symbol.lay(false): symbol =>
        symbol.inline && (symbol.name == "z".tt || symbol.name == "zerary".tt)

      term match
        case Term.Inlined(inner, expansion) => literal(expansion, extend(inner))
        case Term.Typed(inner, _)           => literal(inner, bindings)
        case Term.Block(statements, inner)  => literal(inner, extend(statements))
        case Term.Literal(value: Int)       => value

        case Term.Apply(function, argument) if passes(function) =>
          literal(argument, bindings)

        case ident: Term.Ident =>
          ident.symbol.let: symbol =>
            bindings.at(symbol).lay(named(symbol))(literal(_, bindings))

        case select: Term.Select =>
          select.symbol.let(named(_))

        case _ =>
          Unset
    // A plain `match`, not `lay`: a quote inside an inline by-name argument crashes the quote
    // pickler (`Inlines.inlineCallTrace`). The quotes read the JVM array through casts rather
    // than `readUnchecked`/`n0`/`at`, which are inline and would meet the same assertion. What
    // is cast is spliced as an `Any`: a splice takes a term's bound for its type, and a quote
    // cannot hold a value of this one, which has a capture set, unboxed.
    val untracked: Term of (? <: Any) = array

    literal(ordinal, Map()).absolve match
      case Unset =>
        ' {
            val jvm = $untracked.asInstanceOf[scala.Array[element]]
            val index = $ordinal.asInstanceOf[Int]
            if index >= 0 && index < jvm.length then jvm(index) else Unset
          }

      case index: Int =>
        if index >= 0 && index < length
        then '{$untracked.asInstanceOf[scala.Array[element]]($ordinal.asInstanceOf[Int])}
        else
          halt(m"the ordinal $index is beyond the array's proven length of $length")
