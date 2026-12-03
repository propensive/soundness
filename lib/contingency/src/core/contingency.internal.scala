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
import scala.quoted.{Type, *}

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import rudiments.*
import vacuous.*

object internal:
  def unwrap(using Quotes)(term: quotes.reflect.Term): quotes.reflect.Term =
    import quotes.reflect.*

    // A typed `recover[…]`/`mitigate[…]`/… expands to the same constructor call as the transparent
    // form, under a `Typed` ascription from its declared result type.
    term match
      case Inlined(_, _, ast)                                          => unwrap(ast)
      case Typed(ast, _)                                               => unwrap(ast)
      case Block(List(DefDef(_, _, _, Some(Inlined(_, _, block)))), _) => unwrap(block)
      case ast                                                         => ast


  private def caseDefs[error <: Exception: Type](using Quotes)(handler: quotes.reflect.Term)
  :   List[quotes.reflect.CaseDef] =

    import quotes.reflect.*

    unwrap(handler) match
      case Block(List(DefDef(_, _, _, Some(Match(_, cases)))), _) =>
        cases.flatMap:
          case caseDef@CaseDef(pattern, None, rhs) => List(caseDef)
          case _                                   => Nil

      case other =>
        halt(24, 2, m"unexpected AST: ${other.toString}")


  // The error each case of a handler matches, and what it is mapped to, in the order of the
  // cases. A `ListMap`, since the context function type which each of `track`, `validate`,
  // `accrue` and `handle` makes takes its parameters in the order of this map's keys, and a hashed
  // map of five or more symbols has the order of their numbers, which follows the order in which
  // the compiler was given its sources.
  private def mapping[error <: Exception: Type](using Quotes)(handler: quotes.reflect.Term)
  :   sci.ListMap[quotes.reflect.Symbol, quotes.reflect.Symbol] =

    import quotes.reflect.*

    object RepeatedParam:
      def unapply(using quotes: Quotes)(param: quotes.reflect.Symbol)
      :   Option[quotes.reflect.TypeRepr] =

        import quotes.reflect.*

        param.info match
          case AnnotatedType(repr, Apply(Select(New(annotation), _), _))
          if annotation.symbol == defn.RepeatedAnnot =>
            Some(repr)

          case _ => None

    // Whether a pattern matches every value of `patternType`. A literal or a stable identifier
    // matches some values only, so a case which names one refines its error type: it is allowed,
    // so long as another case matches the rest (see `mapping`'s check below).
    def exhaustive(pattern: Tree, patternType: TypeRepr): Boolean = pattern match
      case Wildcard()             => true
      case Typed(_, matchType)    => patternType <:< matchType.tpe
      case Bind(_, pattern)       => exhaustive(pattern, patternType)
      case Alternatives(patterns) => patterns.exists(exhaustive(_, patternType))
      case Literal(_)             => false
      case Ident(_)               => false
      case Select(_, _)           => false

      case TypedOrTest(Unapply(Select(target, method), _, params), _) =>
        val types = patternType.typeSymbol.caseFields

        val repetition = types.exists:
          case RepeatedParam(_) => true
          case _                => false

        val isExhaustive = params.zip(types).all:
          case (param, pattern@RepeatedParam(patternType)) => param match
            case Bind(_, Typed(Ident("_*"), bound)) => true
            case other                              => false

          case (param, pattern) =>
            exhaustive(param, pattern.info.typeSymbol.typeRef)

        if !isExhaustive && repetition
        then halt(24, 6, m"the pattern (which involves repeated parameters) is not exhaustive")
        else isExhaustive

      case Unapply(Select(target, method), _, params) =>
        // TODO: Check that extractor is exhaustive
        val types = patternType.typeSymbol.caseFields.map(_.info.typeSymbol.typeRef)
        params.zip(types).all(exhaustive) || halt(24, 7, m"this type of pattern is not recognized")

      case other =>
        halt(24, 8, m"bad pattern")

    // The error types a case handles, each with whether the case matches every value of it.
    def patternType(pattern: Tree): List[(TypeRepr, Boolean)] = pattern match
      // A union-typed pattern (`case _: (AlphaError | BetaError)`) covers each member of the
      // union, so it contributes one handler per member; taken whole, the `OrType`'s
      // `typeSymbol` is no symbol at all, and the handler would silently register nothing
      // (issue #1793).
      case Typed(_, matchType)   => internal.unpack(matchType.tpe).map(_ -> true)
      case Bind(_, pattern)      => patternType(pattern)
      case Alternatives(patters) => patters.flatMap(patternType)
      case Wildcard()            => halt(24, 13, m"wildcard")

      case Unapply(select, _, _) =>
        if exhaustive(pattern, TypeRepr.of[error]) then List(TypeRepr.of[error] -> true)
        else halt(24, 14, m"Unapply ${select.symbol.declaredType.toString}")

      case TypedOrTest(Unapply(Select(target, method), _, _), typeTree) =>
        List(typeTree.tpe -> exhaustive(pattern, typeTree.tpe))

      case other =>
        halt(24, 10, m"this pattern could not be recognized as a distinct `Error` type")

    val handled: List[(Symbol, Symbol, Boolean)] = caseDefs(handler).flatMap:
      case CaseDef(pattern, _, rhs) => rhs.asExpr.absolve match
        case '{$rhs: rhsType} =>
          patternType(pattern).map: (repr, total) =>
            (repr.typeSymbol, TypeRepr.of[rhsType].typeSymbol, total)

    // The handler is given every error of each type it names, so the cases for a type must
    // together match every value of it: a case which matches only some values (`case
    // Http.Error(Http.NotFound, _)`) needs another which matches the rest, or the error it does
    // not match would be a `MatchError` when the code runs (issue #2603).
    handled.map(_(0)).distinct.each: symbol =>
      if !handled.exists { (covered, _, total) => covered == symbol && total } then
        val name = symbol.name.tt

        halt
          ( 24, 9,
            m"""
              the cases for $name match only some of its values; add a case which matches the
              rest, such as `case error: $name`
            """ )

    handled.map { (symbol, result, _) => symbol -> result }.to(sci.ListMap)


  // Dealiased first, so an alias of a union (`type Both = AlphaError | BetaError`) decomposes
  // the same way as the union written inline.
  def unpack(using Quotes)(repr: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] =
    repr.dealias.asMatchable match
      case quotes.reflect.OrType(left, right) => unpack(left) ++ unpack(right)
      case other                              => List(other)


  def track[accrual <: Hazard: Type, focus: Type]
    ( accrual: Expr[accrual],
      handler: Expr[(Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual] )
  :   Macro[Tracking[accrual, ?, focus]] =

    import quotes.reflect.*

    val errors = mapping(handler.asTerm)
    val tactics = errors.keys.toList.map(_.typeRef).map(TypeRepr.of[Tactic].appliedTo(_))
    val functionType = defn.FunctionClass(errors.size, true).typeRef

    val typeLambda =
      TypeLambda
        ( List("result"),
          void => List(TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])),
          typeLambda => functionType.appliedTo(tactics :+ typeLambda.param(0)) )

    typeLambda.asType.absolve match
      case '[type typeLambda[_]; typeLambda] =>
        ' {
            Tracking[accrual, typeLambda, focus]
              ( $accrual, (priorFocus, acc) ?=> $handler(using priorFocus, acc) )
          }


  def validate[accrual: Type, focus: Type]
    ( accrual: Expr[accrual],
      handler: Expr[(Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual] )
  :   Macro[Any] =

    import quotes.reflect.*

    val errors = mapping(handler.asTerm)
    val tactics = errors.keys.toList.map(_.typeRef).map(TypeRepr.of[Tactic].appliedTo(_))
    val functionType = defn.FunctionClass(errors.size, true).typeRef

    val typeLambda =
      TypeLambda
        ( List("result"),
          void => List(TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])),
          typeLambda => functionType.appliedTo(tactics :+ typeLambda.param(0)) )

    typeLambda.asType.absolve match
      case '[type typeLambda[_]; typeLambda] =>
        ' {
            Validate[accrual, typeLambda, focus]
              ( $accrual, (priorFocus, acc) ?=> $handler(using priorFocus, acc) )
          }


  def trackWithin[accrual <: Hazard: Type, context[_]: Type, result: Type, focus: Type]
    ( track:       Expr[Tracking[accrual, context, focus]],
      lambda:      Expr[Foci[focus] ?=> context[result]],
      tactic:      Expr[Tactic[accrual]],
      diagnostics: Expr[Diagnostics] )
  :   Macro[result] =

    ' {
        val foci: Foci[focus] = TrackFoci()

        val result: Option[result] = boundary[Option[result]]: label ?=>
          $ {
              import quotes.reflect.*

              val cases = unwrap(track.asTerm) match
                case Apply(_, List(_, Block(List(DefDef(_, _, _, Some(block))), _))) =>
                  mapping(unwrap(block))

                case other =>
                  halt:
                    m"argument to `track` should be a partial function implemented as match cases"

              val tactics = cases.map: (_, _) =>
                '{TrackTactic(label, $track.initial, foci)(using $diagnostics)}.asTerm

              val contextTypeRepr = TypeRepr.of[context[result]]
              val method = contextTypeRepr.typeSymbol.declaredMethod("apply").head

              val term =
                '{$lambda(using foci)}.asTerm.select(method).appliedToArgs(tactics.to(List))

              val expr = term.asExprOf[result]

              '{Some($expr)}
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


  def validateWithin[accrual: Type, context[_]: Type, focus: Type]
    ( validate:    Expr[Validate[accrual, context, focus]],
      lambda:      Expr[Foci[focus] ?=> context[Any]],
      diagnostics: Expr[Diagnostics] )
  :   Macro[accrual] =

    ' {
        val foci: Foci[focus] = TrackFoci()

        boundary[Any]: label ?=>
          $ {
              import quotes.reflect.*

              val cases = unwrap(validate.asTerm) match
                case Apply(_, List(_, Block(List(DefDef(_, _, _, Some(block))), _))) =>
                  mapping(unwrap(block))

                case other =>
                  halt:
                    m"""
                      argument to `validate` should be a partial function implemented as match cases
                    """

              val tactics = cases.map: (_, _) =>
                '{TrackTactic(label, $validate.initial, foci)(using $diagnostics)}.asTerm

              val contextTypeRepr = TypeRepr.of[context[Any]]
              val method = contextTypeRepr.typeSymbol.declaredMethod("apply").head

              val term =
                '{$lambda(using foci)}.asTerm.select(method).appliedToArgs(tactics.to(List))

              term.asExpr
            }

        foci.fold[accrual]($validate.initial): (priorFocus, acc) =>
          $validate.lambda(using priorFocus.aka["prior"], acc.aka["accrual"])

      }

  // The type lambda `[result] => (Tactic[E1], …, Tactic[En]) ?=> result` capturing the handled
  // error types of a `recover`/`mitigate`/`accrue` handler, so `.protect` injects one tactic each.
  private def tacticLambda(using Quotes)(handler: Expr[PartialFunction[Exception, Any]])
  :   quotes.reflect.TypeLambda =

    import quotes.reflect.*

    val errors = mapping[Exception](handler.asTerm)
    val tactics = errors.keys.toList.map(_.typeRef).map(TypeRepr.of[Tactic].appliedTo(_))
    val functionType = defn.FunctionClass(errors.size, true).typeRef

    TypeLambda
      ( List("result"),
        void => List(TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])),
        typeLambda => functionType.appliedTo(tactics :+ typeLambda.param(0)) )


  def recoverBuild(handler: Expr[PartialFunction[Exception, Any]])(using Quotes)
  :   Expr[Recovery[?]] =

    tacticLambda(handler).asType.absolve match
      case '[type typeLambda[_]; typeLambda] => '{Recovery[typeLambda]($handler)}


  def mitigateBuild(handler: Expr[PartialFunction[Exception, Any]])(using Quotes)
  :   Expr[Mitigation[?]] =

    tacticLambda(handler).asType.absolve match
      case '[type typeLambda[_]; typeLambda] => '{Mitigation[typeLambda]($handler)}


  def accrueBuild[accrual <: Hazard: Type]
    ( initial: Expr[accrual],
      combine: Expr[(accrual, Exception) -> accrual],
      handler: Expr[PartialFunction[Exception, Any]] )
    ( using Quotes )
  :   Expr[Accrual[accrual, ?]] =

    tacticLambda(handler).asType.absolve match
      case '[type typeLambda[_]; typeLambda] =>
        '{Accrual[accrual, typeLambda]($handler, $initial, $combine)}


  def handleBuild(handler: Expr[PartialFunction[Exception, Unit]])(using Quotes): Expr[Handler[?]] =
    import quotes.reflect.*

    val errors = mapping[Exception](handler.asTerm)
    val emits = errors.keys.to(List).map(_.typeRef).map(TypeRepr.of[Emit].appliedTo(_))
    val functionType = defn.FunctionClass(errors.size, true).typeRef

    val typeLambda =
      TypeLambda
        ( List("result"),
          void => List(TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])),
          typeLambda => functionType.appliedTo(emits :+ typeLambda.param(0)) )

    typeLambda.asType.absolve match
      case '[type typeLambda[_]; typeLambda] =>
        '{Handler[typeLambda]($handler)}

  // The error types a `.protect` body's context function takes, one per `Tactic[…]`/`Emit[…]`
  // parameter of `context[result]`'s `apply`: the transparent forms give one parameter per handler
  // case, the `defer…` forms a single parameter over the union named in the type argument.
  private def contextErrors[context[_]: Type, result: Type](using Quotes)
  :   List[quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    val contextTypeRepr = TypeRepr.of[context[result]]
    val method = contextTypeRepr.typeSymbol.declaredMethod("apply").head

    contextTypeRepr.memberType(method).absolve match
      case MethodType(_, paramTypes, _) => paramTypes.map:
        _.dealias.absolve match
          case AppliedType(_, List(error)) => error

  // Every member of each context parameter's error set must be matched by a case of the handler,
  // or the partial function would fail at runtime on an error the type argument admitted. For the
  // transparent forms the parameters *are* the case types, so this holds by construction.
  private def checkCoverage(using Quotes)
    ( name:   Text,
      cases:  sci.Map[quotes.reflect.Symbol, quotes.reflect.Symbol],
      errors: List[quotes.reflect.TypeRepr] )
  :   Unit =

    for
      error  <- errors
      member <- unpack(error)
    do
      if !cases.keys.exists { covered => member <:< covered.typeRef } then
        halt
          ( 24, 15,
            m"the `$name` handler has no case for ${member.show}, which its type argument names" )

  // Select `apply` on a `.protect` body and pass it one tactic per context parameter.
  private def applyTactics[context[_]: Type, result: Type](using Quotes)
    ( body: Expr[context[result]], tactics: List[quotes.reflect.Term] )
  :   Expr[result] =

    import quotes.reflect.*

    val method = TypeRepr.of[context[result]].typeSymbol.declaredMethod("apply").head
    body.asTerm.select(method).appliedToArgs(tactics).asExprOf[result]


  def protectBody[context[_]: Type, result: Type]
    ( handler: Expr[Handler[context]], body: Expr[context[result]], diagnostics: Expr[Diagnostics] )
    ( using Quotes )
  :   Expr[result] =

    import quotes.reflect.*

    val emits = unwrap(handler.asTerm) match
      case Apply(_, List(Inlined(_, _, matches))) =>
        val partialFunction = matches.asExprOf[PartialFunction[Exception, Unit]]
        val errors = contextErrors[context, result]
        checkCoverage("handle".tt, mapping[Exception](matches), errors)

        errors.map: errorType =>
          errorType.asType.absolve match
            case '[type errorType <: Hazard; errorType] =>
              val handler = '{(error: errorType) => $partialFunction(error)}
              '{Emit($handler)(using $diagnostics)}.asTerm

      case _ =>
        halt
          ( 24,
            12,
            m"argument to `handle` should be a partial function implemented as match cases" )

    applyTactics[context, result](body, emits)


  def mitigateBody[context[_]: Type, result: Type]
    ( w: Expr[Any], body: Expr[context[result]] )
    ( using Quotes )
  :   Expr[result] =

    import quotes.reflect.*

    val tactics = unwrap(w.asTerm) match
      case Apply(_, List(Inlined(_, _, matches))) =>
        val partialFunction = matches.asExprOf[PartialFunction[Exception, Any]]
        val cases = mapping[Exception](matches)
        val errors = contextErrors[context, result]
        checkCoverage("mitigate".tt, cases, errors)

        // Each context parameter's tactic is the outer tactic for what its cases map *to*: the
        // transparent form pairs each parameter with its own case; the typed form's single
        // parameter takes the outer tactic for the union of every case's result type.
        errors.map: error =>
          val outer =
            unpack(error).map(_.typeSymbol).flatMap(cases.get).map[TypeRepr](_.typeRef)
            . reduceOption(OrType(_, _)).getOrElse(TypeRepr.of[Nothing])

          outer.asType.absolve match
            case '[type errorType <: Hazard; errorType] =>
              Expr.summon[Tactic[errorType]] match
                case Some(errorTactic) =>
                  '{$errorTactic.contramap($partialFunction(_).asInstanceOf[errorType])}.asTerm

                case None =>
                  halt
                    ( 24, 11,
                      m"There is no available handler for ${TypeRepr.of[errorType].show}" )

      case _ =>
        halt(24, 12, m"argument to `mitigate` should be a partial function written as match cases")

    applyTactics[context, result](body, tactics)


  def recoverBody[context[_]: Type, result: Type]
    ( w: Expr[Any], body: Expr[context[result]] )
    ( using Quotes )
  :   Expr[result] =

    ' {
        scala.util.boundary[result]: label ?=>
          val tactic: Tactic[Recovery.Escape[result]] = Recovery.EscapeTactic(label)

          $ {
              import quotes.reflect.*

              val partialFunction = unwrap(w.asTerm) match
                case Apply(_, List(Inlined(_, _, matches))) => matches

                case _ =>
                  halt
                    ( 24, 1,
                      m"""
                        argument to `recover` should be a partial function implemented as match
                        cases
                      """ )

              val pfExpr = partialFunction.asExprOf[PartialFunction[Exception, Any]]
              val errors = contextErrors[context, result]
              checkCoverage("recover".tt, mapping[Exception](partialFunction), errors)

              val tactics = errors.map: _ =>
                ' {
                    tactic.contramap: error =>
                      Recovery.Escape[result]($pfExpr(error).asInstanceOf[result])
                  }

                . asTerm

              applyTactics[context, result](body, tactics)
            }
      }


  def accrueBody[accrual <: Hazard: Type, context[_]: Type, result: Type]
    ( w:           Expr[Any],
      initial:     Expr[accrual],
      combine:     Expr[(accrual, Exception) -> accrual],
      body:        Expr[context[result]],
      outer:       Expr[Tactic[accrual]],
      diagnostics: Expr[Diagnostics] )
    ( using quotes: Quotes )
  :   Expr[result] =

    import quotes.reflect.*

    val cases = unwrap(w.asTerm) match
      case Apply(_, Inlined(_, _, matches) :: _) =>
        mapping[Exception](matches)

      case _ =>
        halt(24, 4, m"argument to `accrue` should be a partial function implemented as match cases")

    val errors = contextErrors[context, result]
    checkCoverage("accrue".tt, cases, errors)

    ' {
        val acc: Accrual.AccrueTactic[Hazard, accrual] =
          Accrual.AccrueTactic[Hazard, accrual]($initial, $combine)(using $diagnostics)

        val outcome: Either[accrual, result] =
          try Right:
            $ {
                // The splice is typed against the quote's own `Quotes`; the tactics are terms of
                // the outer one, so the application is made with it explicitly.
                applyTactics[context, result](using quotes)
                  ( body, errors.map { _ => '{acc}.asTerm } )
              }
          catch case _: Exception => Left(acc.accumulated)

        outcome match
          case Right(value) if !acc.changed => value

          case _ =>
            $outer.record((_: Diagnostics) ?=> acc.accumulated)
            import scala.unsafeExceptions.canThrowAny
            throw acc.accumulated
      }
