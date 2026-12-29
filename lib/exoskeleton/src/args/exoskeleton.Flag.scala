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
package exoskeleton

import scala.caps
import scala.compiletime.*
import scala.language.experimental.pureFunctions

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object Flag:
  // Raised inside an `execute` block, where the requisite guard has already run and a failure
  // can no longer be accrued, so it propagates to the executive's backstop: by `require()` on an
  // absent flag (`Missing`), or by `validate()` on a present flag whose operand cannot be
  // decoded (`Invalid`). In the pure section neither call fails: each records the fault on the
  // `Cli`, and `execute` reports every missing or invalid flag together.
  object Error:
    enum Reason derives Discernible:
      case Missing
      case Invalid(detail: Text)

  case class Error(flag: Flag, reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error
    ( reason match
        case Error.Reason.Missing =>
          m"the required flag ${serialize(flag.name)} was not specified"

        case Error.Reason.Invalid(detail) =>
          m"the value of ${serialize(flag.name)} is not valid: $detail" )

  def serialize(name: Text | Char): Text = name.absolve match
    case char: Char => t"-$char"
    case text: Text => t"--$text"

  given showable: Flag is Showable = _.name.absolve match
    case name: Text => t"--$name"
    case name: Char => t"-$name"

  // The `Showable` shows the flag's canonical form alone, which is what a usage message needs;
  // inspection keeps that form as the leading field — it is how the flag is written on a
  // command line — and adds the state which decides how the flag is parsed and listed: its
  // aliases, in the same form, and whether it is repeatable, variadic or secret. The description
  // is the help text, so it is shown as an inspected `Text`.
  given inspectable: [flag <: Flag] => flag is Inspectable = flag =>
    val names: List[Text] = flag.aliases.map(serialize(_))
    val aliases: Text = t"[${names.join(t", ")}]"
    val description = flag.description.lay(t"○")(_.inspect)

    val fields =
      t"aliases:$aliases ╱ repeatable:${flag.repeatable.inspect} ╱ " +
        t"variadic:${flag.variadic.inspect} ╱ secret:${flag.secret.inspect}"

    t"Flag(${serialize(flag.name)} ╱ $fields ╱ description:$description)"

  @targetName("make")
  def apply[topic]
    ( name:        Text | Char,
      repeatable:  Boolean           = false,
      aliases:     List[Text | Char] = Nil,
      description: Optional[Text]    = Unset,
      secret:      Boolean           = false,
      variadic:    Boolean           = false )
    ( using erased defaulting: topic is Defaulting to Text )
  :   Flag of topic =

    new Flag(name, repeatable, aliases, description, secret, variadic):
      type Topic = topic


// A flag which is given several values may be either of two things, or both. A `repeatable`
// flag may appear more than once, and takes one word each time (`--tag a --tag b`); a `variadic`
// one takes every word which follows an occurrence of it, up to the next flag or `--`
// (`--files a b c`). That is what the flag is; how many words an application's flags take is
// decided by its `Interpreter`, which is handed this declaration (`Interpreter#uptake`).
case class Flag
  ( name:        Text | Char,
    repeatable:  Boolean,
    aliases:     List[Text | Char],
    description: Optional[Text],
    secret:      Boolean,
    variadic:    Boolean )
extends Topical derives Discernible:
  def suggest(using interpretable: Topic is Interpretable, discoverable: Topic is Discoverable)
    ( using cli: Cli )
  :   Unit =

    cli.register(this, discoverable, interpretable.operandName)


  def matches(key: Argument): Boolean =
    val flag: Optional[Text | Char] =
      if key().starts(t"--") then key().skip(2) else if key().starts(t"-")
      then key()(Sec) else Unset

    flag.let { flag => flag == name || aliases.has(flag) }.or(false)

  // Plain readers for code which cannot use `apply()`: inside another `inline def`, a
  // `transparent inline` call is not expanded when the body is typed, so its result has the
  // declared union type `Prospective[Topic] | Optional[Topic]`. That union has no `present`
  // member, and vacuous's `present` extension on `Optional` accepts it — the union contains
  // `Unset.type` — and answers `true` for every handle, whether or not the flag was given
  // (#2032). Neither method is inline, so each reads the flag directly; both register it, as
  // `apply()` does, so a flag read this way is still offered and documented. `value` is gated on
  // `Effectful`, as applying a `Prospective` is: the value is for `execute` alone.
  def present
    ( using cli:           Cli,
            interpreter:   Interpreter,
            interpretable: Topic is Interpretable,
            suggestions:   (? <: Topic) is Discoverable = Discoverable.noSuggestions )
  :   Boolean =

    cli.register(this, suggestions, interpretable.operandName)
    cli.parameter[Topic](this).present


  def value
    ( using cli:           Cli,
            interpreter:   Interpreter,
            interpretable: Topic is Interpretable,
            suggestions:   (? <: Topic) is Discoverable = Discoverable.noSuggestions )
    ( using erased effectful: Effectful )
  :   Optional[Topic] =

    cli.register(this, suggestions, interpretable.operandName)
    cli.parameter[Topic](this)


  // Both `apply` and `require` dispatch on the erased `Effectful` capability, which only an
  // `execute` block provides. In the pure section they return a handle — a `Prospective` or a
  // `Requisite` — resolved eagerly from the arguments; inside `execute` they resolve directly,
  // to an `Optional` value and to the value itself respectively.
  transparent inline def apply()
    ( using cli:           Cli,
            interpreter:   Interpreter,
            interpretable: Topic is Interpretable,
            suggestions:   (? <: Topic) is Discoverable = Discoverable.noSuggestions )
  :   Prospective[Topic] | Optional[Topic] =

    cli.register(this, suggestions, interpretable.operandName)

    summonFrom:
      case _: Effectful => cli.parameter[Topic](this)
      case _            => Prospective(this, cli.parameter[Topic](this))


  // Requiring a flag in the pure section never fails fast: there may be several missing
  // requirements, and they are accrued on the `Cli` so that `execute` can report them all in
  // one friendly message. Inside `execute`, where the guard has already run, a missing flag
  // raises a `Flag.Error` immediately instead, for the backstop to handle.
  transparent inline def require()
    ( using cli:           Cli,
            interpreter:   Interpreter,
            interpretable: Topic is Interpretable,
            suggestions:   (? <: Topic) is Discoverable = Discoverable.noSuggestions )
  :   Requisite[Topic] | Topic =

    cli.register(this, suggestions, interpretable.operandName)
    val value = cli.parameter[Topic](this)
    cli.demand(this, value.present)

    summonFrom:
      case _: Effectful =>
        // Unchecked deliberately: the failure is a user error, reported by the backstop, not a
        // condition for the application to handle.
        import scala.unsafeExceptions.canThrowAny
        import fulminate.errorDiagnostics.emptyDiagnostics
        value.or(throw Flag.Error(this, Flag.Error.Reason.Missing))

      case _ =>
        Requisite(this, value)


  // Validating a flag checks both its presence and its format: the operand arguments are
  // interpreted with the `Topic`'s `Interpretable` — the typeclass specialized for command-line
  // parameters — summoned at the expansion site as a context function over the tactic its
  // decoding may raise through, so that no `Tactic` is needed at the call site; interpretation
  // runs against a tactic conjured for it alone. (The summoned context function must be applied
  // within a single expression each time — capture checking cannot name the instance's fresh
  // capture in any storable type — hence the two separate summons below.) Like `require`,
  // failures in the pure section are accrued — as missing or as faults, with the interpreter's
  // own explanation where it raises one — and reported together by `execute`; inside `execute`,
  // a missing flag raises a `Missing` `Flag.Error` and a malformed one an `Invalid` one,
  // immediately.
  transparent inline def validate()
    ( using cli:         Cli,
            interpreter: Interpreter,
            suggestions: (? <: Topic) is Discoverable = Discoverable.noSuggestions )
  :   Requisite[Topic] | Topic =

    given Diagnostics = Diagnostics.omit

    // Reading the operand name cannot raise, so the deferred tactic is conjured trivially; the
    // union in `Optional[Optional[Text]]` flattens to `Optional[Text]`.
    val operandName: Optional[Text] =
      safely[Hazard]:
        summonInline
          [ (tactic: Tactic[Hazard]^) ?=> (Topic is Interpretable)^{tactic, caps.any} ]

        . operandName

    cli.register(this, suggestions, operandName)

    val located = cli.locate(this)

    // A present flag whose interpretation yields no value without raising an error gets a
    // generic explanation, distinguishing an operand which was never given from one which
    // could not be interpreted.
    val bland =
      if located.or(Nil).nil then t"a value is required but none was given"
      else t"the value is not valid"

    // The plain conditionals below (rather than `let`/`or` chains) are deliberate: an `or`
    // default which touches the `cli` would be a by-name closure capturing a capability, which
    // `Optional#or` does not admit.
    summonFrom:
      case _: Effectful =>
        // Unchecked deliberately: the failure is a user error, reported by the backstop, not a
        // condition for the application to handle.
        import scala.unsafeExceptions.canThrowAny

        if located.absent then throw Flag.Error(this, Flag.Error.Reason.Missing)
        else
          attempt[Hazard]:
            summonInline
              [ (tactic: Tactic[Hazard]^) ?=> (Topic is Interpretable)^{tactic, caps.any} ]

            . interpret(located.or(Nil))

          . match
            case Attempt.Success(value) =>
              value.or(throw Flag.Error(this, Flag.Error.Reason.Invalid(bland)))

            case Attempt.Failure(error) =>
              throw Flag.Error(this, Flag.Error.Reason.Invalid(Error(error).message.text))

      case _ =>
        if located.absent then
          cli.demand(this, false)
          Requisite[Topic](this, Unset)
        else
          cli.present(this)
          cli.demand(this, true)

          attempt[Hazard]:
            summonInline
              [ (tactic: Tactic[Hazard]^) ?=> (Topic is Interpretable)^{tactic, caps.any} ]

            . interpret(located.or(Nil))

          . match
            case Attempt.Success(value) =>
              if value.absent then cli.fault(this, bland)
              Requisite[Topic](this, value)

            case Attempt.Failure(error) =>
              cli.fault(this, Error(error).message.text)
              Requisite[Topic](this, Unset)


  transparent inline def select(options: Iterable[Topic])
    ( using cli: Cli, interpreter: Interpreter, suggestible: Topic is Suggestible )
  :   Prospective[Topic] | Optional[Topic] =

    val mapping: Map[Text, Topic] =
      (options.map { option => (suggestible.suggest(option).text, option) }).to(Map)

    given interpretable: Topic is Interpretable =
      case List(value) => mapping(value())
      case _           => Unset

    // Marked as operand values, not subcommands: they are candidates for this flag's operand, so
    // the help tree must not descend into them (see `Suggestion.operand`).
    given suggestions: Topic is Discoverable =
      (_, _) => options.map(suggestible.suggest(_).copy(operand = true)).to(List)

    this()
