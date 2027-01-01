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
package serpentine

import anticipation.*
import contingency.*
import nomenclature.*
import prepositional.*

// A literal which breaks a rule of its plane is refused by `Admissible.text`, which has precedence,
// and is then found here. This given is expanded only once the search is over, so what is reported
// is the rule which was broken, and not that there is no given.
transparent trait Admissible2:
  inline given admissible: [string <: Text, filesystem] => (nominative: filesystem is Nominative)
  =>  string is Admissible on filesystem =

    Admissible[string, filesystem]: void => Name.verifyLiteral[string, filesystem]

object Admissible extends Admissible2:
  def unchecked[child, filesystem]: child is Admissible on filesystem = new Admissible:
    type Self = child
    type Plane = filesystem

    def check(name: Text): Unit = ()

  // Checks one name of a path as it is moved onto a plane. A name written as a literal, on a
  // plane which has rules for its names, is verified directly, as the code compiles, so that
  // the error is the rule the name broke; found through a given, the same failure would be
  // reported only as a given which is missing.
  inline def admit[name, filesystem](text: Text): Unit = scala.compiletime.summonFrom:
    case nominative: (`filesystem` is Nominative) =>
      inline scala.compiletime.constValueOpt[name] match
        case Some(literal: String) => Name.verifyLiteral[name, filesystem]
        case _                     => infer[name is Admissible on filesystem].check(text)

    case _ =>
      infer[name is Admissible on filesystem].check(text)

  inline def apply[self, filesystem](fn: Text -> Unit): self is Admissible on filesystem =
    text => fn(text)

  // A text which is not known to be a name is checked against the plane's rules when the path
  // is made, and a name they forbid is raised as a `Path.Error` whose reason is `InvalidName`:
  // whether a name is added to a path or read as part of one, code which makes a path from
  // text has one kind of error to answer for.
  transparent inline given text: [text <: Text, filesystem] => text is Admissible on filesystem =
    inline scala.compiletime.erasedValue[text] match
      case _: Name[`filesystem`] =>
        unchecked[text, filesystem]

      case _ =>
        inline scala.compiletime.constValueOpt[text] match
          case Some(_) =>
            Name.verifyLiteral[text, filesystem]
            unchecked[text, filesystem]

          case _ =>
            scala.compiletime.summonFrom:
              case tactic: Tactic[Path.Error] =>
                val admissible: (text is Admissible on filesystem)^{tactic} = name =>
                  if !Name.admits[filesystem](name)
                  then abort(Path.Error(_.InvalidName, name))(using tactic)

                admissible

  // The platform-specific `uuid` instance (a `Uuid` is an admissible name on any OS filesystem)
  // lives with the OS platform types in galilei's `object Os`.

trait Admissible extends Typeclass, Planar:
  def check(name: Text): Unit
