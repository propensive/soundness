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

import soundness.*
import contingency.strategies.throwUnsafely

import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

case class VarargsError(arguments: Text*)(using Diagnostics) extends Error(m"varargs error")
case class VarargsError2(argument: Text, arguments: Text*)(using Diagnostics) extends Error(m"varargs error 2")

case class ErrorA(value: Int)(using Diagnostics) extends Error(m"error a: $value") derives Discernible
case class ErrorB(value: Int)(using Diagnostics) extends Error(m"error b: $value")
case class ErrorC(value: Int)(using Diagnostics) extends Error(m"error c: $value")

enum Omen:
  case Storm, Eclipse

case class OmenError(omen: Omen, hour: Int)(using Diagnostics) extends Error(m"an omen at $hour")

case class Accumulated(values: List[Int])(using Diagnostics)
extends Error(m"accumulated ${values.size} errors")

// A validation accumulator need not be an error: it is only ever returned, never raised.
case class Count(values: List[Int])

object Tests extends Suite("errors", m"Contingency"):

  def action(): Unit raises VarargsError = ()

  def succeed(s: Text): Text raises ErrorA = s
  def succeedStr(s: String): String raises ErrorA = s

  def failA(n: Int): String raises ErrorA =
    raise(ErrorA(n))
    "fallback"

  def omen(omen: Omen): String raises OmenError =
    raise(OmenError(omen, 3))
    "fair weather"

  def failB(n: Int): String raises ErrorB =
    raise(ErrorB(n))
    "fallback"

  def run(): Unit =
    suite(m"recover / mitigate / accrue"):
      test(m"Ensure varargs parameter is handled exhaustively"):
        demilitarize:
          recover:
            case VarargsError(arguments) => ()
          . protect(action())

      . assert(!_.nil)

      test(m"Varargs are handled safely"):
        recover:
          case VarargsError(arguments*) => ()
        . protect(action())
      . assert()

      test(m"a case naming a literal recovers that value alone"):
        recover:
          case ErrorA(7) => "seven"
          case ErrorA(n) => s"other:$n"
        . protect(failA(7))
      . assert(_ == "seven")

      test(m"a case naming a literal leaves other values to the next case"):
        recover:
          case ErrorA(7) => "seven"
          case ErrorA(n) => s"other:$n"
        . protect(failA(3))
      . assert(_ == "other:3")

      test(m"a case naming a stable identifier recovers that value alone"):
        recover:
          case OmenError(Omen.Eclipse, _) => "eclipse"
          case error: OmenError          => "another omen"
        . protect(omen(Omen.Eclipse))
      . assert(_ == "eclipse")

      test(m"a case naming a stable identifier leaves the rest to a typed case"):
        recover:
          case OmenError(Omen.Eclipse, _) => "eclipse"
          case error: OmenError          => "another omen"
        . protect(omen(Omen.Storm))
      . assert(_ == "another omen")

      test(m"a case naming a stable identifier needs a case for the rest"):
        demilitarize:
          recover:
            case OmenError(Omen.Eclipse, _) => "eclipse"
          . protect(omen(Omen.Storm))
      . assert(_.exists(_.message.contains("the cases for OmenError match only some of its values")))

      test(m"a case naming a literal needs a case for the rest"):
        demilitarize:
          recover:
            case ErrorA(7) => "seven"
          . protect(failA(7))
      . assert(_.exists(_.message.contains("such as case error: ErrorA")))

      test(m"recover substitutes a value for a raised error"):
        recover:
          case ErrorA(n) => s"recovered:$n"
        . protect(failA(7))
      . assert(_ == "recovered:7")

      test(m"recover passes through the body value when no error"):
        recover:
          case ErrorA(_) => "recovered"
        . protect(succeedStr("ok"))
      . assert(_ == "ok")

      test(m"recover handles the correct case among alternatives"):
        recover:
          case ErrorA(n) => s"a:$n"
          case ErrorB(n) => s"b:$n"
        . protect(failB(3))
      . assert(_ == "b:3")

      // Issue #1793: a union-typed pattern must register a handler for each member of the
      // union, discharging both obligations in the protected block.
      test(m"a union-typed pattern registers a handler for each member"):
        recover:
          case error: (ErrorA | ErrorB) => "union"
        . protect:
            failA(1)
            failB(2)
      . assert(_ == "union")

      test(m"a union-typed pattern recovers its second member alone"):
        recover:
          case error: (ErrorA | ErrorB) => "union"
        . protect(failB(3))
      . assert(_ == "union")

      test(m"an alias of a union decomposes like the union written inline"):
        type EitherError = ErrorA | ErrorB

        recover:
          case error: EitherError => "union"
        . protect(failA(4))
      . assert(_ == "union")

      test(m"mitigate transforms an inner error to an outer type"):
        recover:
          case ErrorB(n) => n
        . protect:
            mitigate:
              case ErrorA(n) => ErrorB(n + 100)
            . protect:
                raise(ErrorA(5))
                0
      . assert(_ == 105)

      test(m"Mitigation chain: A becomes B becomes C"):
        recover:
          case ErrorC(n) => n
        . protect:
            mitigate:
              case ErrorB(n) => ErrorC(n + 10)
            . protect:
                mitigate:
                  case ErrorA(n) => ErrorB(n + 1)
                . protect:
                    raise(ErrorA(4))
                    0
      . assert(_ == 15)

      test(m"accrue folds multiple raises into one accrual error"):
        capture[Accumulated]:
          accrue(Accumulated(Nil)) { (sum, ex) => ex match
            case ErrorA(n) => Accumulated(sum.values :+ n)
            case _         => sum
          } { case ErrorA(_) => () }
          . protect:
              raise(ErrorA(1))
              raise(ErrorA(2))
              ()

        . values
      . assert(_ == List(1, 2))

      // Inside an `inline def` a transparent call is not expanded while the body is typed, so
      // the untyped `recover` is `Recovery[?]` there and `.protect`'s body cannot resolve its
      // tactics (#534). The `defer…` forms name the error set instead, so the body's expected type
      // is known at definition; one tactic of the union serves every raise.
      test(m"the untyped recover still cannot be used inside an `inline def` (#534)"):
        demilitarize:
          inline def inlineRecover: String =
            recover:
              case ErrorA(n) => s"recovered:$n"
            . protect(failA(7))
          inlineRecover
      . assert(!_.nil)

      test(m"a deferRecover works inside an `inline def`"):
        inline def inlineRecover: String =
          deferRecover[ErrorA]:
            case ErrorA(n) => s"recovered:$n"
          . protect(failA(7))
        inlineRecover
      . assert(_ == "recovered:7")

      test(m"a deferRecover over a union handles either member inside an `inline def`"):
        inline def inlineRecover(inline which: Boolean): String =
          deferRecover[ErrorA | ErrorB]:
            case ErrorA(n) => s"a:$n"
            case ErrorB(n) => s"b:$n"
          . protect(if which then failA(1) else failB(2))
        (inlineRecover(true), inlineRecover(false))
      . assert(_ == ("a:1", "b:2"))

      test(m"a deferRecover is also usable in a plain def"):
        deferRecover[ErrorA]:
          case ErrorA(n) => s"recovered:$n"
        . protect(failA(3))
      . assert(_ == "recovered:3")

      test(m"a deferRecover rejects a handler missing a case for a named error"):
        demilitarize:
          inline def inlineRecover: String =
            deferRecover[ErrorA | ErrorB]:
              case ErrorA(n) => s"recovered:$n"
            . protect(failA(8))
          inlineRecover
        . exists { error => error.message.contains("has no case for") && error.message.contains("ErrorB") }
      . assert(_ == true)

      test(m"a deferMitigate works inside an `inline def`"):
        inline def inlineMitigate: Int =
          deferMitigate[ErrorA]:
            case ErrorA(n) => ErrorB(n + 100)
          . protect:
              raise(ErrorA(5))
              0
        recover:
          case ErrorB(n) => n
        . protect(inlineMitigate)
      . assert(_ == 105)

      test(m"a deferAccrue works inside an `inline def`"):
        inline def inlineAccrue: Unit =
          deferAccrue[Accumulated, ErrorA](Accumulated(Nil)) { (sum, ex) => ex match
            case ErrorA(n) => Accumulated(sum.values :+ n)
            case _         => sum
          } { case ErrorA(_) => () }
          . protect:
              raise(ErrorA(1))
              raise(ErrorA(2))
              ()
        capture[Accumulated](inlineAccrue).values
      . assert(_ == List(1, 2))

      test(m"a deferHandle works inside an `inline def`"):
        var caught = 0
        inline def inlineHandle: Unit =
          deferHandle[ErrorA]:
            case ErrorA(n) => caught = n
          . protect:
              raise(ErrorA(42))
        inlineHandle
        caught
      . assert(_ == 42)

      test(m"recover works inside an `inline def` via a non-inline helper"):
        def helperRecover: String =
          recover:
            case ErrorA(n) => s"recovered:$n"
          . protect(failA(7))

        inline def inlineRecover: String = helperRecover
        inlineRecover
      . assert(_ == "recovered:7")

    suite(m"raise / abort / raises type"):
      test(m"Method with raises is callable under an in-scope Tactic"):
        recover:
          case ErrorA(_) => t"unused"
        . protect(succeed(t"hello"))
      . assert(_ == t"hello")

      test(m"val without ascription gets the result type, not Tactic ?=> T"):
        val s = succeed(t"present")
        s == t"present"
      . assert(_ == true)

      test(m"abort terminates with Nothing return type"):
        def alwaysFail: Int raises ErrorA = abort(ErrorA(99))
        capture[ErrorA](alwaysFail).value
      . assert(_ == 99)

      test(m"raise in statement position returns Unit"):
        def raisedStatement: Unit raises ErrorA = raise(ErrorA(1))
        capture[ErrorA](raisedStatement).value
      . assert(_ == 1)

    suite(m"handle / protect"):
      test(m"A handled error runs its case body in place"):
        var caught = 0
        handle:
          case ErrorA(n) => caught = n
        . protect:
            raise(ErrorA(42))

        caught
      . assert(_ == 42)

      test(m"Control returns after a handled emit (record, not abort)"):
        var steps = 0
        handle:
          case ErrorA(_) => ()
        . protect:
            raise(ErrorA(1))
            steps += 1
            raise(ErrorA(2))
            steps += 1

        steps
      . assert(_ == 2)

      test(m"A case may re-emit a different error to an outer handler"):
        var outer = 0
        handle:
          case ErrorB(n) => outer = n
        . protect:
            handle:
              case ErrorA(n) => raise(ErrorB(n + 1))
            . protect:
                raise(ErrorA(10))

        outer
      . assert(_ == 11)

    suite(m"pacify"):
      test(m"pacify returns the value when nothing is thrown"):
        pacify(7)
      . assert(_ == 7)

      test(m"pacify raises a failed assertion as a Disturbance"):
        capture[Disturbance](pacify(throw AssertionError("not so"))).throwable.getMessage
      . assert(_ == "not so")

      test(m"pacify raises a linkage error as a Disturbance"):
        capture[Disturbance](pacify(throw NoClassDefFoundError("illyria/Duke"))).throwable.getMessage
      . assert(_ == "illyria/Duke")

      test(m"pacify raises a foreign exception as a Disturbance"):
        capture[Disturbance](pacify(throw IllegalStateException("adrift"))).throwable.getMessage
      . assert(_ == "adrift")

      test(m"a Disturbance keeps the throwable as its cause"):
        val thrown = IllegalStateException("adrift")
        Universal.eq(capture[Disturbance](pacify(throw thrown)).getCause.nn, thrown)
      . assert(_ == true)

      test(m"a Disturbance names what was thrown"):
        capture[Disturbance](pacify(throw AssertionError("not so"))).message.text
      . assert(_ == t"foreign code threw java.lang.AssertionError with the message, not so")

      test(m"safely gives Unset for a disturbed block"):
        safely(pacify[Int](throw AssertionError("not so")))
      . assert(_ == Unset)

      test(m"a Soundness error passes through pacify untouched"):
        capture[ErrorA](pacify(failA(3))).value
      . assert(_ == 3)

      test(m"an error raised to an enclosing safely passes through pacify"):
        safely(pacify(failA(2)))
      . assert(_ == Unset)

      test(m"pacify does not capture an exhausted heap"):
        try
          safely(pacify[Int](throw OutOfMemoryError("spent")))
          t"captured"
        catch case error: OutOfMemoryError => t"propagated"
      . assert(_ == t"propagated")

    suite(m"Survivable / harmlessly / rescind / insulate"):
      test(m"a linkage error is survivable"):
        Survivable.unapply(NoClassDefFoundError("illyria/Duke")).isDefined
      . assert(_ == true)

      test(m"an interrupt is not survivable"):
        Survivable.unapply(InterruptedException()).isDefined
      . assert(_ == false)

      test(m"an exhausted heap is not survivable"):
        Survivable.unapply(OutOfMemoryError("spent")).isDefined
      . assert(_ == false)

      test(m"harmlessly returns the value when nothing is thrown"):
        harmlessly(succeed(t"present"))
      . assert(_ == t"present")

      test(m"harmlessly gives Unset for a raised error"):
        harmlessly(failA(2))
      . assert(_ == Unset)

      test(m"harmlessly gives Unset for a linkage error"):
        harmlessly((throw NoClassDefFoundError("illyria/Duke")): Int)
      . assert(_ == Unset)

      test(m"harmlessly does not capture an exhausted heap"):
        try
          harmlessly((throw OutOfMemoryError("spent")): Int)
          t"captured"
        catch case error: OutOfMemoryError => t"propagated"
      . assert(_ == t"propagated")

      test(m"rescind does not undo a block which completes"):
        var undone = false
        rescind { undone = true } (7)
        undone
      . assert(_ == false)

      test(m"rescind undoes a block which throws, and rethrows"):
        var undone = false
        val outcome = try rescind { undone = true } (throw IllegalStateException("adrift"))
        catch case error: IllegalStateException => error.getMessage

        (undone, outcome)
      . assert(_ == (true, "adrift"))

      test(m"rescind undoes a block which aborts"):
        var undone = false
        safely(rescind { undone = true } (failA(4)))
        undone
      . assert(_ == true)

      test(m"a failure to undo does not hide the block's own"):
        val outcome =
          try rescind(throw IllegalStateException("undo"))(throw IllegalStateException("block"))
          catch case error: IllegalStateException => error.getMessage

        outcome
      . assert(_ == "block")

      test(m"insulate returns the value when nothing is thrown"):
        insulate(7)(_ => 0)
      . assert(_ == 7)

      test(m"insulate passes a survivable throwable to its handler"):
        insulate[Text](throw AssertionError("not so"))(_.getMessage.nn.tt)
      . assert(_ == t"not so")

      test(m"insulate lets an interrupt through"):
        try
          insulate[Text](throw InterruptedException())(_ => t"handled")
        catch case error: InterruptedException => t"propagated"
      . assert(_ == t"propagated")

    suite(m"safely / unsafely"):
      test(m"safely returns the value when no error is raised"):
        safely(succeed(t"present"))
      . assert(_ == t"present")

      test(m"safely returns Unset on a raised error"):
        safely(failA(2))
      . assert(_ == Unset)

      test(m"unsafely yields the value when no error is raised"):
        unsafely(succeed(t"plain"))
      . assert(_ == t"plain")

      test(m"unsafely throws when an error is raised"):
        try { unsafely(failA(5)); "no-throw".tt } catch case _: Exception => t"threw"
      . assert(_ == t"threw")

    suite(m"capture / attempt / amalgamate"):
      test(m"capture returns the raised error"):
        capture[ErrorA](failA(11))
      . assert(_.value == 11)

      test(m"capture aborts via Expectation.Error if body succeeds"):
        safely[Expectation.Error[String]]:
          capture[ErrorA](succeedStr("clean"))
        . absent
      . assert(_ == true)

      test(m"attempt yields Success on a clean body"):
        attempt[ErrorA](succeed(t"x"))
      . assert:
          case Attempt.Success(value) => value == t"x"
          case _                      => false

      test(m"attempt yields Failure on a raised error"):
        attempt[ErrorA](failA(13)) match
          case Attempt.Failure(error) => error.value
          case _                      => -1
      . assert(_ == 13)

      test(m"amalgamate returns the body value when no error"):
        amalgamate[ErrorA](succeedStr("ok"))
      . assert(_ == "ok")

      test(m"amalgamate returns the error in a union when raised"):
        amalgamate[ErrorA](failA(21)) match
          case ErrorA(n) => n
          case other     => -1
      . assert(_ == 21)

      test(m"throwErrors runs the body under CanThrow scope"):
        import unsafeExceptions.canThrowAny

        try
          throwErrors[ErrorA](unsafely(failA(8)))
          "no-throw"
        catch case _: ErrorA => "threw"
      . assert(_ == "threw")

      test(m"certify is a no-op for Tactic.Throw"):
        try
          certify[ErrorA]()
          "ok"
        catch case _: Exception => "threw"
      . assert(_ == "ok")

    suite(m"Attempt methods"):
      test(m"Attempt.Success.failure is false"):
        Attempt.Success(1).failure
      . assert(_ == false)

      test(m"Attempt.Failure.failure is true"):
        Attempt.Failure(ErrorA(1)).failure
      . assert(_ == true)

      test(m"Attempt.Success.success is true"):
        Attempt.Success(1).success
      . assert(_ == true)

      test(m"Attempt.Failure.success is false"):
        Attempt.Failure(ErrorA(1)).success
      . assert(_ == false)

      test(m"Attempt.map transforms Success value"):
        Attempt.Success[Int, ErrorA](5).map(_ * 2)
      . assert:
          case Attempt.Success(value) => value == 10
          case _                      => false

      test(m"Attempt.map passes Failure through unchanged"):
        Attempt.Failure[Int, ErrorA](ErrorA(7)).map(_ * 2)
      . assert:
          case Attempt.Failure(value) => value == ErrorA(7)
          case _                      => false

      test(m"Attempt.handle transforms a failure exception"):
        Attempt.Failure[Int, ErrorA](ErrorA(3)).handle:
          case ErrorA(n) => ErrorB(n + 1)
        . match
          case Attempt.Failure(ErrorB(n)) => n
          case _                          => -1
      . assert(_ == 4)

      test(m"Attempt.handle leaves Success unchanged"):
        Attempt.Success[Int, ErrorA](9).handle { case _ => ErrorB(0) }
      . assert:
          case Attempt.Success(value) => value == 9
          case _                      => false

      test(m"Attempt.acknowledge runs side-effect on Failure"):
        var seen: Int = -1
        Attempt.Failure[Int, ErrorA](ErrorA(4)).acknowledge { case ErrorA(n) => seen = n }
        seen
      . assert(_ == 4)

      test(m"Attempt.acknowledge is a no-op on Success"):
        var seen: Int = -1
        Attempt.Success[Int, ErrorA](6).acknowledge { case ErrorA(n) => seen = n }
        seen
      . assert(_ == -1)

      test(m"Attempt.recover handles Failure with handler value"):
        Attempt.Failure[Int, ErrorA](ErrorA(2)).recover { case ErrorA(n) => n * 10 }
      . assert(_ == 20)

      test(m"Attempt.recover returns Success value when present"):
        Attempt.Success[Int, ErrorA](5).recover { case _ => -1 }
      . assert(_ == 5)

      test(m"Attempt.apply yields value of Success"):
        Attempt.Success[Int, ErrorA](7).apply()
      . assert(_ == 7)

      test(m"Attempt.apply aborts on Failure"):
        capture[ErrorA](Attempt.Failure[Int, ErrorA](ErrorA(8)).apply()).value
      . assert(_ == 8)

    suite(m"Optional extensions"):
      test(m"lest returns the value when Optional is set"):
        val opt: Optional[Int] = 42
        opt.lest(ErrorA(0))
      . assert(_ == 42)

      test(m"lest aborts when Optional is Unset"):
        val opt: Optional[Int] = Unset
        capture[ErrorA](opt.lest(ErrorA(99))).value
      . assert(_ == 99)

      test(m"dare returns Unset when block raises"):
        val opt: Optional[Int] = 5
        opt.dare[ErrorA] { v => raise(ErrorA(v)); 0 }
      . assert(_ == Unset)

      test(m"dare returns the result when block succeeds"):
        val opt: Optional[Int] = 5
        opt.dare[ErrorA](v => v * 2)
      . assert(_ == 10)

      test(m"dare on Unset returns Unset"):
        val opt: Optional[Int] = Unset
        opt.dare[ErrorA](v => v * 2)
      . assert(_ == Unset)

      test(m"survive filters errors from a sequence"):
        List(1, 2, 3, 4).survive[Int]: n =>
          if n % 2 == 0 then n else raise(ErrorA(n)) yet 0
      . assert(_ == List(2, 4))

    suite(m"Foci / Pointer / track / validate / focus"):
      test(m"Pointer.Self has empty text"):
        Pointer.Self.text
      . assert(_ == t"")

      test(m"Pointer with single label encodes that label"):
        Pointer(t"x").text
      . assert(_ == t"x")

      test(m"Pointer chains labels with dots"):
        Pointer(t"a")(t"b")(t"c").text
      . assert(_ == t"a.b.c")

      test(m"Pointer.apply with no args is Self"):
        Pointer() == Pointer.Self
      . assert(_ == true)

      test(m"Foci.default has length 0"):
        summon[Foci[Pointer]].length
      . assert(_ == 0)

      test(m"Foci.default success is false (no recorded errors)"):
        summon[Foci[Pointer]].success
      . assert(_ == false)

      test(m"Foci.default tainted is false"):
        summon[Foci[Pointer]].tainted
      . assert(_ == false)

      test(m"Foci.default register is a no-op"):
        val foci = summon[Foci[Pointer]]
        foci.register(ErrorA(1))
        foci.length
      . assert(_ == 0)

      test(m"Foci.default fold returns initial"):
        summon[Foci[Pointer]].fold(t"start")((_, acc) => _ => acc)
      . assert(_ == t"start")

      test(m"TrackFoci records errors"):
        val foci = TrackFoci[Pointer]()
        foci.register(ErrorA(1))
        foci.register(ErrorA(2))
        foci.length
      . assert(_ == 2)

      test(m"TrackFoci success after registers is false"):
        val foci = TrackFoci[Pointer]()
        foci.register(ErrorA(1))
        foci.success
      . assert(_ == false)

      test(m"TrackFoci fold visits each error"):
        val foci = TrackFoci[Pointer]()
        foci.register(ErrorA(10))
        foci.register(ErrorA(20))
        foci.fold(0)((_, acc) => { case ErrorA(n) => acc + n })
      . assert(_ == 30)

      test(m"track collects accrued errors into accrual"):
        recover:
          case Accumulated(values) => values
        . protect:
            track[Pointer](Accumulated(Nil)):
              case ErrorA(n) => Accumulated(accrual.values :+ n)
            . protect:
                raise(ErrorA(1))
                raise(ErrorA(2))
                List.empty[Int]
      . assert(_ == List(1, 2))

      test(m"focus supplements registered errors with a focus"):
        val foci = TrackFoci[Pointer]()
        given Foci[Pointer] = foci
        focus[Pointer, Unit](prior.or(Pointer.Self)(t"field")):
          foci.register(ErrorA(0))
        foci.length
      . assert(_ == 1)

      test(m"validate yields the accrual when errors are raised"):
        val v: Accumulated = validate[Pointer](Accumulated(Nil)):
          case ErrorA(n) => Accumulated(accrual.values :+ n)
        . protect:
            raise(ErrorA(7))
            raise(ErrorA(8))
        v.values
      . assert(_ == List(7, 8))

      test(m"validate accrues into a value that is not an error"):
        val count: Count = validate[Pointer](Count(Nil)):
          case ErrorA(n) => Count(accrual.values :+ n)
        . protect:
            raise(ErrorA(3))
            raise(ErrorA(4))
        count.values
      . assert(_ == List(3, 4))

    suite(m"tolerate"):
      test(m"tolerate yields the block's value when nothing is raised"):
        summon[Tactic[ErrorA]].tolerate(42)
      . assert(_ == 42)

      test(m"tolerate discards an error thrown by a fail-fast tactic"):
        summon[Tactic[ErrorA]].tolerate(failA(1))
      . assert(_ == Unset)

      test(m"tolerate under accrue returns Unset and accrues nothing"):
        accrue(Accumulated(Nil)) { (sum, ex) => ex match
          case ErrorA(n) => Accumulated(sum.values :+ n)
          case _         => sum
        } { case ErrorA(_) => () }
        . protect:
            summon[Tactic[ErrorA]].tolerate:
              raise(ErrorA(2))
              5
      . assert(_ == Unset)

      test(m"tolerate under accrue keeps the raises outside the block"):
        capture[Accumulated]:
          accrue(Accumulated(Nil)) { (sum, ex) => ex match
            case ErrorA(n) => Accumulated(sum.values :+ n)
            case _         => sum
          } { case ErrorA(_) => () }
          . protect:
              raise(ErrorA(1))
              summon[Tactic[ErrorA]].tolerate(raise(ErrorA(2)))
              raise(ErrorA(3))
              ()

        . values
      . assert(_ == List(1, 3))

      test(m"tolerate under track drops the errors the block registered"):
        recover:
          case Accumulated(values) => values
        . protect:
            track[Pointer](Accumulated(Nil)):
              case ErrorA(n) => Accumulated(accrual.values :+ n)
            . protect:
                raise(ErrorA(1))
                summon[Tactic[ErrorA]].tolerate(raise(ErrorA(2)))
                raise(ErrorA(3))
                List.empty[Int]
      . assert(_ == List(1, 3))

    suite(m"Errors / Validation / Expectation.Error"):
      test(m"Errors with no entries communicates the count"):
        Errors().message.text.starts(t"0 accrued errors")
      . assert(_ == true)

      test(m"Errors with one entry includes focus and message"):
        val errs = Errors(t"field" -> ErrorA(5))
        errs(t"field").let { case e: Error => e.message.text.contains(t"error a") }.or(false)
      . assert(_ == true)

      test(m"Errors lookup returns Unset for absent focus"):
        val errs = Errors(t"x" -> ErrorA(1))
        errs(t"missing")
      . assert(_.absent)

      test(m"Errors + adds a focus/error pair"):
        val errs = Errors() + (t"field", ErrorA(7))

        errs(t"field").lay(-1): error =>
          (error: @unchecked) match
            case e: ErrorA => e.value
      . assert(_ == 7)

      test(m"Validation with no messages renders 'no messages'"):
        Validation().text.text
      . assert(_ == "no messages")

      test(m"Validation with one message renders 'one message'"):
        (Validation() + (Pointer(t"f"), m"bad")).text.text.starts(t"one message")
      . assert(_ == true)

      test(m"Validation.apply returns Unset when pointer absent"):
        Validation()(Pointer(t"x"))
      . assert(_ == Unset)

      test(m"Validation.apply returns the message when present"):
        val v = Validation() + (Pointer(t"f"), m"bad")
        v(Pointer(t"f")).let { case m: Message => m.text }.or(t"")
      . assert(_ == t"bad")

      test(m"Expectation.Error communicates the result type"):
        Expectation.Error("anything").message.text.contains(t"expected to fail")
      . assert(_ == true)

    suite(m"Mitigable / Fatal / Unchecked / strategies"):
      test(m"Mitigable instance can transform via contramap"):
        import unsafeExceptions.canThrowAny
        given mitigable: ErrorA is Mitigable to ErrorB = a => ErrorB(a.value + 1)
        given outer: Tactic[ErrorB] = strategies.throwUnsafely
        import strategies.mitigation
        try { raise(ErrorA(40)); 0 }
        catch case e: ErrorB => e.value
      . assert(_ == 41)

      test(m"throwSafely requires CanThrow and throws on record"):
        import unsafeExceptions.canThrowAny
        val tactic: Tactic[ErrorA] = strategies.throwSafely[ErrorA]
        try { tactic.record(ErrorA(55)); -1 }
        catch case e: ErrorA => e.value
      . assert(_ == 55)

      test(m"uncheckedErrors: erased Unchecked given enables raise → throw"):
        erased given uncheckedErrorA: ErrorA is Unchecked =
          new Unchecked { type Self = ErrorA }
        import strategies.uncheckedErrors
        try { raise(ErrorA(99)); -1 }
        catch case e: ErrorA => e.value
      . assert(_ == 99)


    suite(m"Tactic shape"):
      test(m"Tactic.Throw.certify is a no-op"):
        import unsafeExceptions.canThrowAny
        val t = new Tactic.Throw[ErrorA]()
        t.certify()
        "ok"
      . assert(_ == "ok")

      test(m"Tactic.Throw.record throws the error immediately"):
        import unsafeExceptions.canThrowAny
        val t = new Tactic.Throw[ErrorA]()
        try { t.record(ErrorA(2)); -1 } catch case e: ErrorA => e.value
      . assert(_ == 2)

      test(m"Tactic.contramap routes records through the transform"):
        import unsafeExceptions.canThrowAny
        val outer = Tactic.Throw[ErrorB]()
        val inner = outer.contramap[ErrorA](a => ErrorB(a.value + 100))
        try { inner.record(ErrorA(5)); -1 } catch case e: ErrorB => e.value
      . assert(_ == 105)

    suite(m"Recovery and Accrual internals"):
      test(m"Recovery.Escape carries a value and has no stack trace"):
        val e = Recovery.Escape(t"payload")
        e.value == t"payload" && Universal.eq(e.fillInStackTrace(), e)
      . assert(_ == true)

      test(m"Accrual.AccrueTactic.changed is false before any record"):
        val acc = Accrual.AccrueTactic[ErrorA, Accumulated]
          (Accumulated(Nil), (sum, ex) => ex match
            case ErrorA(n) => Accumulated(sum.values :+ n)
            case _         => sum)
          (using errorDiagnostics.stackTracesDiagnostics)
        acc.changed
      . assert(_ == false)

      test(m"Accrual.AccrueTactic.accumulated reflects records"):
        val acc = Accrual.AccrueTactic[ErrorA, Accumulated]
          (Accumulated(Nil), (sum, ex) => ex match
            case ErrorA(n) => Accumulated(sum.values :+ n)
            case _         => sum)
          (using errorDiagnostics.stackTracesDiagnostics)
        acc.record(ErrorA(1))
        acc.record(ErrorA(2))
        acc.accumulated.values
      . assert(_ == List(1, 2))

    suite(m"Diagnostics (errorDiagnostics.emptyDiagnostics vs stackTraces)"):
      // Whether the platform gives an exception of its own a trace at all: a WebAssembly
      // component has no stack it can read, and an error there has no frames to be given.
      val traced: Boolean = Exception().getStackTrace.nn.length > 0

      test(m"empty produces an error with no stack frames"):
        val err: ErrorA =
          given Diagnostics = errorDiagnostics.emptyDiagnostics
          ErrorA(1)
        err.getStackTrace.nn.length
      . assert(_ == 0)

      test(m"stackTraces produces an error with at least one stack frame"):
        val err: ErrorA =
          given Diagnostics = errorDiagnostics.stackTracesDiagnostics
          ErrorA(2)
        err.getStackTrace.nn.length > 0
      . assert(_ == traced)

      test(m"empty: fillInStackTrace is a no-op (no-trace exception stays no-trace)"):
        given Diagnostics = errorDiagnostics.emptyDiagnostics
        val err = ErrorA(3)
        err.fillInStackTrace()
        err.getStackTrace.nn.length
      . assert(_ == 0)

      // By its class, since only the JVM is sure to know a frame's file
      test(m"stackTraces: a frame originates in this suite"):
        val err: ErrorA =
          given Diagnostics = errorDiagnostics.stackTracesDiagnostics
          ErrorA(4)
        err.getStackTrace.nn.exists(_.nn.getClassName.nn.contains("contingency.Tests"))
      . assert(_ == traced)

      test(m"Diagnostics.capture is distinct from Diagnostics.omit"):
        !Equatable.Universal.equal(Diagnostics.capture, Diagnostics.omit)
      . assert(_ == true)

      test(m"captured-trace error still serialises its message correctly"):
        val err: ErrorA =
          given Diagnostics = errorDiagnostics.stackTracesDiagnostics
          ErrorA(99)
        err.message.text
      . assert(_ == t"error a: 99")

      test(m"empty-trace error still serialises its message correctly"):
        val err: ErrorA =
          given Diagnostics = errorDiagnostics.emptyDiagnostics
          ErrorA(99)
        err.message.text
      . assert(_ == t"error a: 99")

