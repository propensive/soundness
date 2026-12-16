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
package contingency

import scala.collection.immutable as sci
import scala.collection.immutable.{List, Nil, ::}
import scala.compiletime.*
import scala.quoted.{Expr, Quotes}

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*

// A capability here — a `Tactic`, a `Diagnostics`, a handler — is a term known by a bound,
// `Term of (? <: Tactic[error])`, since its type cannot be the exact `Topic` of a `Term`. A
// parameter whose type is a context function stays an `Expr`: the quote which is passed for it
// must be expected to be one, or the compiler would apply it where the macro is called. It is
// read as a `Term` (`handler.term`) wherever its tree is what matters.
object internal:
  // The body of a function literal: of a block which only defines the one method.
  private def lambdaBody(term: Term)(using Quotes): Optional[Term] = term match
    case Term.Block(statements, _) => proscenium.List.iterator(statements).toList match
      case Definition.Method(_, body) :: Nil => body
      case _                                 => Unset

    case _ =>
      Unset

  // A typed `recover[…]`/`mitigate[…]`/… expands to the same constructor call as the
  // transparent form, under a `Typed` ascription from its declared result type.
  def unwrap(term: Term)(using Quotes): Term = term match
    case Term.Inlined(_, inner) => unwrap(inner)
    case Term.Typed(inner, _)   => unwrap(inner)

    case other => lambdaBody(other) match
      case Term.Inlined(_, block) => unwrap(block)
      case _                      => other


  private def cases(handler: Term)(using Quotes): List[Term.Case] =
    val function = unwrap(handler)

    lambdaBody(function) match
      case Term.Match(_, cases) => proscenium.List.iterator(cases).toList.filter(_.guard.absent)
      case _                    => halt(24, 2, m"unexpected AST: ${function.show}")

  // The fields of the case class a type refers to, in the order of its parameters.
  private def fields(tpe: Type)(using Quotes): List[Symbol.Field] =
    tpe.classSymbol.lay(Nil)(symbol => proscenium.List.iterator(symbol.fields).toList)

  // The type a definition is, by its name alone.
  private def nominal(symbol: Symbol)(using Quotes): Type =
    symbol.reference.or(halt(24, 10, m"${symbol.name} is not a distinct `Error` type"))

  // The error each case of a handler matches, and the type it is mapped to, in the order of the
  // cases. A `ListMap`, since the context function type which each of `track`, `validate`,
  // `accrue` and `handle` makes takes its parameters in the order of this map's keys, and a hashed
  // map of five or more symbols has the order of their numbers, which follows the order in which
  // the compiler was given its sources. `error` is the type of what the handler's extractors
  // are given to match.
  private def mapping(handler: Term, error: Type)(using Quotes)
  :   sci.ListMap[Symbol, Optional[Type]] =

    def repeated(field: Symbol.Field): Boolean = field.info match
      case Type.Repeated(_) => true
      case _                => false

    // The type of a field, as its class's name alone refers to it.
    def fieldType(field: Symbol.Field): Type = field.info.symbol.let(_.reference).or(field.info)

    // Whether a pattern matches any value at all: a wildcard, or a name for one.
    def irrefutable(pattern: Pattern): Boolean = pattern match
      case Pattern.Wildcard()     => true
      case Pattern.Bind(_, inner) => irrefutable(inner)
      case _                      => false

    // Whether a pattern matches every value of `patternType`. A literal or a stable identifier
    // matches some values only, so a case which names one refines its error type: it is allowed,
    // so long as another case matches the rest (see `mapping`'s check below).
    def exhaustive(pattern: Pattern, patternType: Type): Boolean = pattern match
      case Pattern.Wildcard() => true

      // Destructured by its accessors, not as `Pattern.Extractor(function, parameters*)`:
      // Proscala 1.8.0 crashes capture-checking a named rest binder on a tuple-shaped extractor.
      case Pattern.Typed(extractor: Pattern.Extractor, _) =>
        val parameters = extractor.patterns
        extractor.function match
          case Term.Select(_, _) =>
            val types = fields(patternType)
            val repetition = types.exists(repeated)

            val total = parameters.zip(types).all: (parameter, field) =>
              if !repeated(field) then exhaustive(parameter, fieldType(field)) else parameter match
                case Pattern.Bind(_, Pattern.Sequence()) => true
                case Pattern.Gathered(inner)             => irrefutable(inner)
                case _                                   => false

            if !total && repetition
            then halt(24, 6, m"the pattern (which involves repeated parameters) is not exhaustive")
            else total

          case _ =>
            halt(24, 8, m"bad pattern")

      case Pattern.Typed(_, matchType)     => patternType <:< matchType
      case Pattern.Bind(_, inner)          => exhaustive(inner, patternType)
      case alternatives: Pattern.Alternatives =>
        alternatives.patterns.exists(exhaustive(_, patternType))
      case Pattern.Value(_)                => false

      case extractor@Pattern.Extractor(Term.Select(_, _), _*) =>
        val parameters = extractor.patterns
        // TODO: Check that extractor is exhaustive
        val types = fields(patternType).map(fieldType)

        parameters.zip(types).all(exhaustive)
        || halt(24, 7, m"this type of pattern is not recognized")

      case _ =>
        halt(24, 8, m"bad pattern")

    // The error types a case handles, each with whether the case matches every value of it.
    def patternType(pattern: Pattern): List[(Type, Boolean)] = pattern match
      case Pattern.Typed(Pattern.Extractor(function, _*), tpe) => function match
        case Term.Select(_, _) => List(tpe -> exhaustive(pattern, tpe))
        case _                 => unrecognized()

      // A union-typed pattern (`case _: (AlphaError | BetaError)`) covers each member of the
      // union, so it contributes one handler per member; taken whole, the union refers to no
      // definition at all, and the handler would silently register nothing (issue #1793).
      case Pattern.Typed(_, matchType)     => unpack(matchType).map(_ -> true)
      case Pattern.Bind(_, inner)          => patternType(inner)
      case Pattern.Wildcard()              => halt(24, 13, m"wildcard")

      case alternatives: Pattern.Alternatives =>
        alternatives.patterns.fuse(List[(Type, Boolean)]())(state ++ patternType(next))

      case Pattern.Extractor(function, _*) =>
        if exhaustive(pattern, error) then List(error -> true)
        else halt(24, 14, m"Unapply ${function.show}")

      case _ =>
        unrecognized()

    def unrecognized(): Nothing =
      halt(24, 10, m"this pattern could not be recognized as a distinct `Error` type")

    val handled: List[(Symbol, Optional[Type], Boolean)] = cases(handler).flatMap: clause =>
      val result: Optional[Type] = clause.body.tpe.widen.symbol.let(_.reference)

      patternType(clause.pattern).map: (tpe, total) =>
        (tpe.symbol.or(unrecognized()), result, total)

    // The handler is given every error of each type it names, so the cases for a type must
    // together match every value of it: a case which matches only some values (`case
    // Http.Error(Http.NotFound, _)`) needs another which matches the rest, or the error it does
    // not match would be a `MatchError` when the code runs (issue #2603).
    handled.map(_(0)).distinct.foreach: symbol =>
      if !handled.exists { (covered, _, total) => covered == symbol && total } then
        val name = symbol.name

        halt
          ( 24, 9,
            m"""
              the cases for $name match only some of its values; add a case which matches the
              rest, such as `case error: $name`
            """ )

    handled.map { (symbol, result, _) => symbol -> result }.to(sci.ListMap)

  // Dealiased first, so an alias of a union (`type Both = AlphaError | BetaError`) decomposes
  // the same way as the union written inline.
  def unpack(tpe: Type)(using Quotes): List[Type] = tpe.dealias match
    case Type.Union(left, right) => unpack(left) ++ unpack(right)
    case other                   => List(other)

  // The type lambda `[result] =>> (Wrapper[E1], …, Wrapper[En]) ?=> result` over the error
  // types a handler handles, so `.protect` injects one tactic, or one `Emit`, for each.
  private def contextLambda(wrapper: Type, errors: sci.ListMap[Symbol, Optional[Type]])
    ( using Quotes )
  :   Type =

    val parameters = errors.keys.toList.map { error => Type.Applied(wrapper, nominal(error)) }

    Type.Lambda("result".tt): arguments =>
      Type.contextual(parameters.to(proscenium.List), proscenium.List.iterator(arguments).next())


  def track[accrual <: Hazard: Lucid, focus: Lucid]
    ( accrual: Term of accrual,
      handler: Expr[(Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual] )
  :   Macro[Tracking[accrual, ?, focus]] =

    contextLambda(Type[Tactic], mapping(handler.term, Type[Nothing])).absolve match
      case '[type typeLambda[_]; typeLambda] =>
        ' {
            Tracking[accrual, typeLambda, focus]
              ( $accrual, (priorFocus, acc) ?=> $handler(using priorFocus, acc) )
          }


  def validate[accrual: Lucid, focus: Lucid]
    ( accrual: Term of accrual,
      handler: Expr[(Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual] )
  :   Macro[Any] =

    contextLambda(Type[Tactic], mapping(handler.term, Type[Nothing])).absolve match
      case '[type typeLambda[_]; typeLambda] =>
        ' {
            Validate[accrual, typeLambda, focus]
              ( $accrual, (priorFocus, acc) ?=> $handler(using priorFocus, acc) )
          }

  // The cases of the handler which a `track` or a `validate` was made with: its second
  // argument, a function literal over the partial function.
  private def within(name: Text, tracking: Term)(using Quotes)
  :   sci.ListMap[Symbol, Optional[Type]] =

    def unreadable(): Nothing =
      halt(m"argument to `$name` should be a partial function implemented as match cases")

    unwrap(tracking) match
      case Term.Apply(_, _, function) => lambdaBody(function) match
        case block: Term => mapping(unwrap(block), Type[Nothing])
        case _           => unreadable()

      case _ =>
        unreadable()


  def trackWithin[accrual <: Hazard: Lucid, context[_]: Lucid, result: Lucid, focus: Lucid]
    ( track:       Term of (? <: Tracking[accrual, context, focus]),
      lambda:      Expr[Foci[focus] ?=> context[result]],
      tactic:      Term of (? <: Tactic[accrual]),
      diagnostics: Term of (? <: Diagnostics) )
  :   Macro[result] =

    ' {
        val foci: Foci[focus] = TrackFoci()

        val result: Option[result] = boundary[Option[result]]: label ?=>
          $ {
              val tactics: List[Term] = within("track".tt, track).toList.map: _ =>
                '{Tactic.Track(label, $track.initial, foci)(using $diagnostics)}.untyped

              val value = applyTactics[context, result]('{$lambda(using foci)}.term, tactics)
              '{Some($value)}
            }

        result match
          case None =>
            $tactic.abort:
              foci.fold[accrual]($track.initial): (priorFocus, acc) =>
                $track.lambda(using priorFocus.aka["prior"], acc.aka["accrual"])

          case Some(value) =>
            if foci.success then value
            else
              $tactic.abort:
                foci.fold[accrual]($track.initial): (priorFocus, acc) =>
                  $track.lambda(using priorFocus.aka["prior"], acc.aka["accrual"])
      }


  def validateWithin[accrual: Lucid, context[_]: Lucid, focus: Lucid]
    ( validate:    Term of (? <: Validate[accrual, context, focus]),
      lambda:      Expr[Foci[focus] ?=> context[Any]],
      diagnostics: Term of (? <: Diagnostics) )
  :   Macro[accrual] =

    ' {
        val foci: Foci[focus] = TrackFoci()

        boundary[Any]: label ?=>
          $ {
              val tactics: List[Term] = within("validate".tt, validate).toList.map: _ =>
                '{Tactic.Track(label, $validate.initial, foci)(using $diagnostics)}.untyped

              applyTactics[context, Any]('{$lambda(using foci)}.term, tactics)
            }

        foci.fold[accrual]($validate.initial): (priorFocus, acc) =>
          $validate.lambda(using priorFocus.aka["prior"], acc.aka["accrual"])

      }

  // The type lambda `[result] =>> (Tactic[E1], …, Tactic[En]) ?=> result` capturing the handled
  // error types of a `recover`/`mitigate`/`accrue` handler, so `.protect` injects one tactic each.
  private def tacticLambda(handler: Term)(using Quotes): Type =
    contextLambda(Type[Tactic], mapping(handler, Type[Exception]))


  def recoverBuild(handler: Term of PartialFunction[Exception, Any]): Macro[Recovery[?]] =
    tacticLambda(handler).absolve match
      case '[type typeLambda[_]; typeLambda] => '{Recovery[typeLambda]($handler)}


  def mitigateBuild(handler: Term of PartialFunction[Exception, Any]): Macro[Mitigation[?]] =
    tacticLambda(handler).absolve match
      case '[type typeLambda[_]; typeLambda] => '{Mitigation[typeLambda]($handler)}


  def accrueBuild[accrual <: Hazard: Lucid]
    ( initial: Term of accrual,
      combine: Term of ((accrual, Exception) -> accrual),
      handler: Term of PartialFunction[Exception, Any] )
  :   Macro[Accrual[accrual, ?]] =

    tacticLambda(handler).absolve match
      case '[type typeLambda[_]; typeLambda] =>
        '{Accrual[accrual, typeLambda]($handler, $initial, $combine)}


  def handleBuild(handler: Term of PartialFunction[Exception, Unit]): Macro[Handler[?]] =
    contextLambda(Type[Emit], mapping(handler, Type[Exception])).absolve match
      case '[type typeLambda[_]; typeLambda] => '{Handler[typeLambda]($handler)}

  // The `apply` method of the context function which a `.protect` body is.
  private def contextMethod[context[_]: Lucid, result: Lucid](using Quotes): Symbol.Method =
    def unusable(): Nothing = halt(m"the body of `protect` is not a context function")
    Type[context[result]].dealias.classSymbol.or(unusable()).method("apply".tt).or(unusable())

  // The error types a `.protect` body's context function takes, one per `Tactic[…]`/`Emit[…]`
  // parameter of `context[result]`'s `apply`: the transparent forms give one parameter per handler
  // case, the `defer…` forms a single parameter over the union named in the type argument.
  private def contextErrors[context[_]: Lucid, result: Lucid](using Quotes): List[Type] =
    Type[context[result]].memberType(contextMethod[context, result]).absolve match
      case Type.Method(parameters, _) => proscenium.List.iterator(parameters).toList.map:
        _.dealias.absolve match
          case Type.Applied(_, error) => error

  // Every member of each context parameter's error set must be matched by a case of the handler,
  // or the partial function would fail at runtime on an error the type argument admitted. For the
  // transparent forms the parameters *are* the case types, so this holds by construction.
  private def checkCoverage
    ( name: Text, cases: sci.ListMap[Symbol, Optional[Type]], errors: List[Type] )
    ( using Quotes )
  :   Unit =

    for
      error  <- errors
      member <- unpack(error)
    do
      if !cases.keys.exists { covered => member <:< nominal(covered) } then
        halt
          ( 24, 15,
            m"the `$name` handler has no case for ${member.show}, which its type argument names" )

  // Select `apply` on a `.protect` body and pass it one tactic per context parameter.
  private def applyTactics[context[_]: Lucid, result: Lucid](using Quotes)
    ( body: Term, tactics: List[Term] )
  :   Term of result =

    Term.Apply(body.select(contextMethod[context, result]), tactics.to(proscenium.List)*)
    . narrow[result]

  // The partial function a handler was made with: the argument of its constructor.
  private def partialFunction(handler: Term)(using Quotes): Optional[Term] =
    unwrap(handler) match
      case Term.Apply(_, Term.Inlined(_, matches), _*) => matches
      case _                                           => Unset


  def protectBody[context[_]: Lucid, result: Lucid]
    ( handler:     Term of (? <: Handler[context]),
      body:        Expr[context[result]],
      diagnostics: Term of (? <: Diagnostics) )
  :   Macro[result] =

    val matches = partialFunction(handler).or:
      halt(24, 12, m"argument to `handle` should be a partial function implemented as match cases")

    val function = matches.narrow[PartialFunction[Exception, Unit]]
    val errors = contextErrors[context, result]
    checkCoverage("handle".tt, mapping(matches, Type[Exception]), errors)

    val emits: List[Term] = errors.map: error =>
      error.absolve match
        case '[type errorType <: Hazard; errorType] =>
          val handler = '{(error: errorType) => $function(error)}
          '{Emit($handler)(using $diagnostics)}.untyped

    applyTactics[context, result](body.term, emits)


  def mitigateBody[context[_]: Lucid, result: Lucid]
    ( mitigation: Term of Any, body: Expr[context[result]] )
  :   Macro[result] =

    val matches = partialFunction(mitigation).or:
      halt(24, 12, m"argument to `mitigate` should be a partial function written as match cases")

    val function = matches.narrow[PartialFunction[Exception, Any]]
    val cases = mapping(matches, Type[Exception])
    val errors = contextErrors[context, result]
    checkCoverage("mitigate".tt, cases, errors)

    // Each context parameter's tactic is the outer tactic for what its cases map *to*: the
    // transparent form pairs each parameter with its own case; the typed form's single
    // parameter takes the outer tactic for the union of every case's result type.
    val tactics: List[Term] = errors.map: error =>
      val results: List[Type] = unpack(error).flatMap: member =>
        member.symbol.lay(Nil)(cases.get(_).toList).flatMap(_.lay(Nil)(List(_)))

      val outer: Type = results.reduceOption[Type](Type.Union(_, _)).getOrElse(Type[Nothing])

      outer.absolve match
        case '[type errorType <: Hazard; errorType] =>
          val tactic = Term.summon[Tactic[errorType]].or:
            halt(24, 11, m"There is no available handler for ${Type[errorType].show}")

          '{$tactic.contramap(error => Universal.cast[errorType]($function(error)))}.untyped

    applyTactics[context, result](body.term, tactics)


  def recoverBody[context[_]: Lucid, result: Lucid]
    ( recovery: Term of Any, body: Expr[context[result]] )
  :   Macro[result] =

    ' {
        scala.util.boundary[result]: label ?=>
          val tactic: Tactic[Recovery.Escape[result]] = Recovery.EscapeTactic(label)

          $ {
              val matches = partialFunction(recovery).or:
                halt
                  ( 24, 1,
                    m"""
                      argument to `recover` should be a partial function implemented as match
                      cases
                    """ )

              val function = matches.narrow[PartialFunction[Exception, Any]]
              val errors = contextErrors[context, result]
              checkCoverage("recover".tt, mapping(matches, Type[Exception]), errors)

              val tactics: List[Term] = errors.map: _ =>
                ' {
                    tactic.contramap: error =>
                      Recovery.Escape[result](Universal.cast[result]($function(error)))
                  }

                . untyped

              applyTactics[context, result](body.term, tactics)
            }
      }


  def accrueBody[accrual <: Hazard: Lucid, context[_]: Lucid, result: Lucid]
    ( accrual:     Term of Any,
      initial:     Term of accrual,
      combine:     Term of ((accrual, Exception) -> accrual),
      body:        Expr[context[result]],
      outer:       Term of (? <: Tactic[accrual]),
      diagnostics: Term of (? <: Diagnostics) )
    ( using quotes: Quotes )
  :   Term of result =

    val matches = partialFunction(accrual).or:
      halt(24, 4, m"argument to `accrue` should be a partial function implemented as match cases")

    val errors = contextErrors[context, result]
    checkCoverage("accrue".tt, mapping(matches, Type[Exception]), errors)

    ' {
        val acc: Accrual.AccrueTactic[Hazard, accrual] =
          Accrual.AccrueTactic[Hazard, accrual]($initial, $combine)(using $diagnostics)

        val outcome: Either[accrual, result] =
          try Right:
            $ {
                // The splice is typed against the quote's own `Quotes`; the tactics are terms of
                // the outer one, so the application is made with it explicitly.
                applyTactics[context, result](using quotes)
                  ( body.term, errors.map { _ => '{acc}.untyped } )
              }
          catch case _: Exception => Left(acc.accumulated)

        outcome match
          case Right(value) if !acc.changed => value

          case _ =>
            $outer.record((_: Diagnostics) ?=> acc.accumulated)
            import scala.unsafeExceptions.canThrowAny
            throw acc.accumulated
      }
