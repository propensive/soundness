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
package probably

import scala.quoted.{Quotes, quotes}

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import vacuous.*

object internal:
  // The type of the test captures, and the predicate's and the action's are functions': none
  // can be the exact `Topic` of a `Term`, so each is a term known by a bound. The action is
  // written below as the quote of a function literal, which gives its parameter's type: a
  // bound is not expected of a quote, so the type would not be inferred.
  private def handle[test: Lucid, result: Lucid]
    ( test:         Term of (? <: Test[test]^),
      predicate:    Term of (? <: test => Boolean),
      action:       Term of (? <: Trial[test] => result),
      discard:      Boolean,
      verified:     Boolean )
  :   Macro[result] =

    val discardTerm: Term of Boolean = Term(discard)
    val verifiedTerm: Term of Boolean = Term(verified)

    Term.summon[Runner[?]].or(halt(m"No `Runner` instance is available")).absolve match
      case '{$runner: Runner[report]} =>

        val inclusion = Term.summon[Inclusion[report, Verdict]].or:
          halt(m"Can't embed test verdicts in ${Type[report].show}")

        val inclusion2 = Term.summon[Inclusion[report, Verdict.Detail]].or:
          halt(m"Can't embed test details in ${Type[report].show}")

        // Nothing about how a failure would be rendered is resolved here: that would be paid
        // for at every assertion on every compilation, to serve the few which ever fail. The
        // site records only WHERE its predicate is written — the top-level class enclosing
        // it and the predicate's offsets in the source, which are its offsets in that class's
        // TASTy — and the predicate's text. A `Diagnostician` recovers the rest, if the
        // assertion fails (see `Diagnosis`).
        def unwrap(term: Term): Term = term match
          case Term.Inlined(bindings, term) if bindings.nil => unwrap(term)
          case term                                         => term

        val lambda: Term = unwrap(predicate)
        val position: Position = lambda.position

        def enclosing(symbol: Symbol): Symbol = symbol.owner match
          case Symbol.Package(_) => symbol
          case owner: Symbol     => enclosing(owner)
          case _                 => symbol

        val owner: Symbol = enclosing(Symbol.enclosing)

        // The name of the class the owner is compiled to: an object's ends in a `$`, which is
        // how a `Diagnostician` knows it for one.
        val className: Optional[Text] = owner match
          case Symbol.Class(owner)  => owner.fullName
          case Symbol.Module(owner) => (owner.fullName.s+"$").tt
          case _                    => Unset

        // A predicate which is not written at the assertion — `assert()`'s — has no site.
        val located: Boolean =
          className.present && owner.position.lay(false): ownerPosition =>
            ownerPosition.path == position.path && position.end > position.start

        val ownerName: Term of String = Term(if located then className.lay("")(_.s) else "")
        val start: Term of Int = Term(if located then position.start else -1)
        val end: Term of Int = Term(if located then position.end else -1)
        val source: Term of String = Term(if located then position.source.lay("")(_.s) else "")

        // What a diagnosis is compiled with must be what the predicate was compiled with, so
        // the site records that too: one constant, which every site of a class shares.
        val options: Term of String = Term(if located then compilationOptions else "")

        // The locals the predicate closes over — values defined in an enclosing method, and
        // so not reachable from anywhere else — are what a diagnosis cannot recover from the
        // class alone. They are gathered by a thunk which only a failure calls, keyed by
        // name: no two free locals of one predicate can share a name. A predicate with none,
        // which is most of them, gets no thunk.
        //
        // What the predicate itself defines — including the bindings of any inline call
        // already expanded within it, which are positioned in the inline method's source,
        // not here — is not free in it.
        val defined: List[Symbol] = if !located then Nil else lambda.sweep:
          case Definition.Val(symbol, _) => symbol
          case Pattern.Bind(symbol, _)   => symbol

        def local(symbol: Symbol.Field): Boolean = !symbol.lazyValue && symbol.owner.match
          case Symbol.Method(_) | Symbol.Field(_) => true
          case _                                  => false

        // Each free local once, by name, in the order the predicate first uses them.
        val locals: List[Symbol.Field] = if !located then Nil else
          lambda.fold(List[Symbol.Field]()): (found, tree) =>
            tree match
              case ident: Term.Ident => ident.symbol match
                case Symbol.Field(symbol)
                  if local(symbol) && !defined.has(symbol)
                    && !found.map(_.name).has(symbol.name) =>

                  symbol :: found

                case _ =>
                  found

              case _ =>
                found

          . reverse

        val names: Term of String = Term(locals.map(_.name).join(t",").s)

        // A function's type captures, so this is a term known by a bound.
        val captures: Term of (? <: Optional[() => List[Any]]) =
          if locals.nil then '{Unset} else
            val values: Term of List[Any] = '{List[Any](${Term.variadic[Any](locals.map(_.ref))}*)}
            '{() => $values}

        ' {
            assertion[test, report, result]
              ( $runner,
                $test,
                $predicate,
                $action,
                $inclusion,
                $inclusion2,
                Nil,
                $discardTerm,
                $verifiedTerm,
                $ownerName.tt,
                $start,
                $end,
                $source.tt,
                $options.tt,
                $names.tt,
                $captures )
          }


  // `check` returns its value into subsequent test code, so an unselected `check` still
  // executes (it just records nothing); `assert` results are discardable, so unselected ones
  // never run at all.
  def check[test: Lucid]
    ( test: Term of (? <: Test[test]^), predicate: Term of (? <: test => Boolean) )
  :   Macro[test] =

    handle[test, test](test, predicate, '{(t: Trial[test]) => t.get}, false, false)

  // `assert` takes a pure `Test` (see `Test.assert`); `handle` accepts a capturing one, to
  // which a pure one conforms, so the runtime path is shared with `check`. The
  // receiver passes through `pure`, a method that is NOT inline: the capture checker does not
  // hold an inline method's arguments to its parameter types (the call has been expanded by
  // then), so `assert`'s own signature would not reject a capturing test. A call to a plain
  // method inside the expansion does, at the assertion site.
  //
  // The gate only bites where the unit is capture checked. Whether it was is recorded in the
  // expansion (`verified`): a runner defers only assertions the compiler has actually seen to
  // be pure, so a suite compiled without capture checking keeps running inline, in order —
  // its assertions may close over anything, and one queued past its scope could hang a run.
  def assert[test: Lucid]
    ( test: Term of (? <: Test[test]), predicate: Term of (? <: test => Boolean) )
  :   Macro[Unit] =

    handle[test, Unit]('{pure[test]($test)}, predicate, '{(trial: Trial[test]) => ()}, true, captureChecked)

  private def captureChecked(using Quotes): Boolean =
    val context = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
    dotty.tools.dotc.config.Feature.ccEnabled(using context)

  // The options of the compilation a macro is expanded in which decide what code it generates,
  // or how an inline method expands, one to a line: Proscala's opt-in behaviours (`-Z…`), the
  // language features, and the few others which change what a tree means. They are read from
  // the compiler itself, so they are those of whoever compiles the assertion, whatever build
  // that is. An option which only changes how a diagnostic is reported is left out, as a
  // recompilation reports to nobody, and so is one which only checks.
  private def compilationOptions(using Quotes): String =
    val context = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
    val state = context.settingsState
    val builder = java.lang.StringBuilder()

    def add(option: String): Unit =
      if builder.length > 0 then builder.append('\n')
      builder.append(option)

    def semantic(name: String): Boolean = name match
      case "-experimental" | "-preview" | "-Yno-flexible-types" | "-Yexplicit-nulls" => true
      case "-Z" | "-Zsemantic-diagnostics" | "-Zbolt-codes"                          => false
      case name                                                                      => name.startsWith("-Z")

    // Capture checking and separation checking generate nothing: they are checks, which the
    // code was held to when it was compiled, and which code made from it need not pass again.
    def checking(feature: String): Boolean = feature match
      case "experimental.captureChecking" | "experimental.separationChecking" => true
      case _                                                                  => false

    context.settings.allSettings.foreach: setting =>
      val name: String = setting.name

      Universal.cast[Matchable](setting.valueIn(state)) match
        case true =>
          if semantic(name) then add(name)

        case features: scala.collection.immutable.List[?] =>
          if name == "-language" then features.foreach: feature =>
            val chosen: String = Universal.cast[Matchable](feature) match
              case choice: dotty.tools.dotc.config.Settings.Setting.ChoiceWithHelp[?] =>
                Universal.toString(choice.name)

              case other =>
                Universal.toString(other)

            if !checking(chosen) then add("-language:"+chosen)

        case _ =>
          ()

    Universal.toString(builder)

  def pure[test](test: Test[test]): Test[test] = test

  def succeed: Any => Boolean = (value: Any) => true


  def assertion[test, report, result]
    ( runner:       Runner[report],
      test:         Test[test]^,
      predicate:    test => Boolean,
      result:       Trial[test] => result,
      inc:          Inclusion[report, Verdict],
      inc2:         Inclusion[report, Verdict.Detail],
      coordinates:  List[(Axis.Spec, Axis.Value)],
      discard:      Boolean,
      verified:     Boolean,
      owner:        Text,
      start:        Int,
      end:          Int,
      source:       Text,
      options:      Text,
      names:        Text,
      captures:     Optional[() => List[Any]] )
  :   result =

    val selected = !runner.skip(test.id, Entry.Kind.Check, coordinates)

    // Within an `aspirationally` block, every verdict is recorded as an aspiration.
    val aspirational = runner.aspirational

    // What a failure of the predicate on `value` is found to be, when the host asked for
    // failures to be diagnosed: the installed `Diagnostician`'s account of it, or, with no
    // engine to ask (or none that could say anything), the value as it prints itself.
    def diagnose(value: test): Unit =
      val request = runner.diagnosis

      if !request.nil then
        val stated: List[Text] = if options == "".tt then Nil else options.cut("\n".tt)
        val site = Diagnosis.Site(owner, start, end, source, stated)

        val details: List[Verdict.Detail] =
          harmlessly:
            Diagnostician().lay(Nil): diagnostician =>
              val locals: List[(Text, Any)] = captures.lay(Nil): thunk =>
                names.cut(",".tt).zip(thunk())

              diagnostician.diagnose(site, value, locals, request)

          . or(Nil)

        val details2: List[Verdict.Detail] =
          if !details.nil then details
          else List(Verdict.Detail.Message(java.lang.String.valueOf(value).nn.tt))

        details2.each: detail => inc2.include(runner.report, test.id, coordinates, detail)

    // A discardable, unselected assertion never runs; an unselected `check` must still run
    // (its value flows onward) but records nothing. The cast is sound: `discard` is true
    // only for `assert` (and spreads), whose `result` is `Unit`.
    //
    def execute(): result =
      runner.run(test).pipe: run =>
        val verdict = run match
          case Trial.Throws(err, duration, map) =>
            val exception: Exception = try err() catch case exc: Exception => exc

            if !map.nil && selected
            then inc2.include(runner.report, test.id, coordinates, Verdict.Detail.Captures(map))

            if aspirational then Verdict.AspireFail(duration)
            else Verdict.Throws(exception, duration)

          case Trial.Returns(value, duration, map) =>
            try
              if predicate(value) then
                if aspirational then Verdict.AspirePass(duration) else Verdict.Pass(duration)
              else
                if selected then
                  diagnose(value)

                  if !map.nil
                  then
                    inc2.include(runner.report, test.id, coordinates, Verdict.Detail.Captures(map))

                if aspirational then Verdict.AspireFail(duration) else Verdict.Fail(duration)
            catch case error: Exception =>
              if selected then diagnose(value)

              if aspirational then Verdict.AspireFail(duration)
              else Verdict.CheckThrows(error, duration)

        if selected then inc.include(runner.report, test.id, coordinates, verdict)
        result(run)

    // A selected, discardable assertion — an `assert`, aspirational or not, whose body the
    // compiler has VERIFIED pure (see `Test.assert` and `internal.assert`) — is QUEUED when
    // the runner has workers: the traversal carries on and a worker runs it later. `check`
    // (its value flows onward) and an assertion from a unit compiled without capture checking
    // always run inline.
    if discard && !selected then Universal.cast[result](())
    else if discard && verified && runner.queued then
      runner.defer(test.id, () => execute())
      Universal.cast[result](())
    else
      execute()
