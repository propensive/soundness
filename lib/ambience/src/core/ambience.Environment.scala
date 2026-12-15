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
package ambience

import scala.caps
import scala.language.dynamics

import anticipation.*
import beneficence.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

object Environment extends Dynamic:
  trait Protovariable:
    given generic: [label <: Label] => Variable[label, Text] = identity(_)

    given decoder: [label <: Label, variable: Decodable in Text] => Variable[label, variable] =
      variable.decoded(_)

  object Variable extends Protovariable:
    // Each path-typed `Variable` retains its `Instantiable` evidence, which shares the
    // instance's given-resolution lifetime; laundered pure per the codec-thunk seal pattern
    // (see rep/DECISIONS.md). A capturing result would flow into `Environment`'s reader
    // parameter, which must stay pure: it is summoned inside staged quotes (ethereal daemon
    // `cli` blocks). These two helpers hold that laundering once for all the givens below.
    private def pathVariable[name <: Label, path]
      ( instantiable: (path is Instantiable across Paths from Text)^ )
    :   Variable[name, path] =

      // [quote-wall] variable given must stay pure; summoned in staged quotes
      caps.unsafe.unsafeAssumePure(instantiable(_))

    private def pathListVariable[name <: Label, path]
      ( instantiable: (path is Instantiable across Paths from Text)^, system: System )
    :   Variable[name, List[path]] =

      // [quote-wall]
      caps.unsafe.unsafeAssumePure(_.cut(system(t"path.separator").or(t":")).map(instantiable(_)))

    given path: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^, system: System )
    =>  Variable["path", List[path]] =

      pathListVariable(instantiable, system)

    given xdgDataDirs: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^, system: System )
    =>  Variable["xdgDataDirs", List[path]] =

      pathListVariable(instantiable, system)

    given xdgConfigDirs: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^, system: System )
    =>  Variable["xdgConfigDirs", List[path]] =

      pathListVariable(instantiable, system)

    given xdgDataHome: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgDataHome", path] =

      pathVariable(instantiable)

    given xdgConfigHome: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgConfigHome", path] =

      pathVariable(instantiable)

    given xdgBinHome: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgBinHome", path] =

      pathVariable(instantiable)

    given xdgStateHome: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgStateHome", path] =

      pathVariable(instantiable)

    given xdgCacheHome: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgCacheHome", path] =

      pathVariable(instantiable)

    given xdgRuntimeDir: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["xdgRuntimeDir", path] =

      pathVariable(instantiable)

    given home: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["home", path] =

      pathVariable(instantiable)

    given mail: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["mail", path] =

      pathVariable(instantiable)

    given shell: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["shell", path] =

      pathVariable(instantiable)

    given oldpwd: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["oldpwd", path] =

      pathVariable(instantiable)

    given windowid: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["windowid", path] =

      pathVariable(instantiable)

    given editor: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["editor", path] =

      pathVariable(instantiable)

    given pager: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["pager", path] =

      pathVariable(instantiable)

    given sshAuthSock: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["sshAuthSock", path] =

      pathVariable(instantiable)

    given manpager: [path]
    =>  ( instantiable: (path is Instantiable across Paths from Text)^ )
    =>  Variable["manpager", path] =

      pathVariable(instantiable)

    given columns: (decodable: (Int is Decodable in Text)^)
    =>  ( (Variable["columns", Int])^{decodable} ) =
      _.as[Int]

    given lang: Variable["lang", Text] = identity(_)
    given display: Variable["display", Text] = identity(_)
    given term: Variable["term", Text] = identity(_)

  trait Variable[alias <: Label, +variable]:
    inline def defaultName: Text = name.or(valueOf[alias].tt.uncamel.snake.upper)
    def name: Optional[Text] = Unset
    def read(value: Text): variable

  // A source of a canonical `Environment`, such as a CLI invocation. In the companion of the
  // searched type, so no import is needed: an ambient `Cli` makes the environment summonable
  // directly.
  trait Provider:
    def environment: Environment

  given provided: (provider: Provider^) => Environment = provider.environment

  def apply[variable]
    ( variable: Text )
    ( using environment: Environment, reader: Variable[Label, variable] )
  :   variable raises Environment.Error =

    environment.variable(variable).let(reader.read).or:
      abort(Environment.Error(variable))


  inline def selectDynamic[variable](key: String)
    ( using environment:      Environment,
            reader:           Variable[key.type, variable]^,
            environmentError: Tactic[Environment.Error] )
  :   variable =

    environment.variable(reader.defaultName).let(reader.read(_)).or:
      // The error message reads only the reader's name; no aliased writer.
      abort(Environment.Error(reader.defaultName))

  // EnvironmentError → Environment.Error
  case class Error(variable: Text)(using Diagnostics)
  extends fulminate.Error(62, 2, 0)(m"the environment variable ${variable} was not defined")

trait Environment extends Findable:
  def variable(name: Text): Optional[Text]

  // Every variable, where the environment can enumerate them; `Unset` for one which can only
  // answer for a name it is asked about, such as a lambda. A child process started under an
  // environment which can be enumerated is given exactly these variables.
  def entries: Optional[Map[Text, Text]] = Unset
