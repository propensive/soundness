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

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here
import soundness.collationComparable
import soundness.collations.codepointCollation
import soundness.sortingAlgorithms.timsort

// The suite's own classloader for the `Enclave` rig: under fume the suite lives in an
// isolating classloader, and the system loader knows only fume.
given testClassloader: Classloader = Classloader[Tests.type]
// The JVM's environment, with `XEK` naming the builder this checkout pins: under fume, the suite
// runs in a daemon whose environment is sanitized and whose working directory is `/`.
given testEnvironment: Environment = Enclave.environment(Workspace.xek.tt)
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import workingDirectories.javaBaseWorkingDirectory
import logging.silentLogging
import threads.platformThreads
import probates.cancelProbate

import strategies.throwUnsafely
import backstops.silentBackstop

import Shell.*

import filesystemBackends.javaBaseFilesystem

// Statuses must be declared at the top level: capture checking rejects
// `value.type <: value.type | other.type` for singletons of method-local definitions
// (soundness#1811), which would stop the union of statuses from forming.
object CannotConnect extends Status(1, t"the server could not be reached")
object BadConfig extends Status(2, t"the configuration file was invalid")

object Tests extends Suite("cli", m"Exoskeleton Tests") uses soundness.threads:
  def run(): Unit =
    supervise:
      val greeting: Text = "hello"
      Enclave(t"abcd").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            val Alpha = Subcommand("alpha", e"a command to run")
            val Beta = Subcommand("beta", e"another command to run")
            val Gamma = Subcommand("gamma", e"a third command to run", hidden = true)
            val Distribution = Subcommand("distribution", e"a different command to run")
            val RedHat = Subcommand("red hat", e"Red Hat Linux")
            val Ubuntu = Subcommand("ubuntu", e"Ubuntu")
            val Gentoo = Subcommand("gentoo", e"Gentoo Linux")
            val Tree = Subcommand("tree", e"path-segment completion", hidden = true)
            val Files = Subcommand("files", e"path completion", hidden = true)
            val Verify = Subcommand("verify", e"verify a file")
            val Home = Subcommand("home", e"check a path against the home directory", hidden = true)

            class Hue(name: Text)
            class Segment(name: Text)
            class Node(name: Text)

            cli:
              arguments match
                case Alpha() :: _ => execute(Exit.Ok)
                case Beta() :: _  => execute(Exit.Ok)

                case Gamma() :: _ =>
                  given Hue is Discoverable = (_, _) => List(Suggestion(t"red"), Suggestion(t"green"), Suggestion(t"blue"))
                  given Hue is Interpretable =
                    case argument :: Nil => Hue(argument())
                    case _               => Hue(t"unknown")

                  Flag[Hue]("colors", repeatable = true, aliases = List('c'), description = "multiple reds, greens or blues")()
                  execute(Exit.Ok)

                case Distribution() :: distribution =>
                  distribution match
                    case RedHat() :: _ =>
                      Flag("one", description = t"there is only one")()
                      execute(Exit.Ok)
                    case Ubuntu() :: _ =>
                      Flag("one", description = t"the first one")()
                      Flag("two", description = t"the second one")()
                      execute(Exit.Ok)
                    case Gentoo() :: _ =>
                      given Hue is Discoverable = (_, _) => List(Suggestion(t"red"), Suggestion(t"green"), Suggestion(t"blue"))
                      given Hue is Interpretable =
                        case argument :: Nil => Hue(argument())
                        case _               => Hue(t"unknown")

                      Flag[Hue]("color", aliases = List('f'), description = "red, green or blue")()
                      execute(Exit.Ok)

                    case _             => execute(Exit.Ok)

                case Tree() :: _ =>
                  given Segment is Discoverable = (_, _) => List(Suggestion(t"src/", incomplete = true))
                  given Segment is Interpretable =
                    case argument :: Nil => Segment(argument())
                    case _               => Segment(t"")

                  given Node is Discoverable = (_, _) => List(Suggestion(t"key.", incomplete = true))
                  given Node is Interpretable =
                    case argument :: Nil => Node(argument())
                    case _               => Node(t"")

                  Flag[Segment]("at", description = t"path segment")()
                  Flag[Node]("node", description = t"node prefix")()
                  execute(Exit.Ok)

                case Files() :: rest =>
                  import systems.javaBaseSystem
                  given WorkingDirectory = summon[Cli].workingDirectory

                  rest match
                    // Issue #1807: a leading `~` must name the home directory, so the exit
                    // status reports where the argument actually resolved to.
                    case Home() :: Pathname(file) :: _ =>
                      execute(if file.encode == Directories.homeText then Exit.Ok else Exit.Fail(2))

                    case Verify() :: Pathname(file) :: _ => execute(Exit.Ok)
                    case Pathname(file) :: Nil           => execute(Exit.Ok)
                    case _                               => execute(Exit.Fail(1))

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      . sandbox:
          // Warmup runs to avoid timing issues in CI. A missing shell binary on the host
          // should not abort the suite — individual tests will surface a `Pane.Error`.
          safely(Bash.pane()(Pane.completions(t"")))
          safely(Zsh.pane()(Pane.completions(t"")))
          safely(Fish.pane(width = 120)(Pane.completions(t"")))
          safely(Powershell.pane()(Pane.completions(t"")))

          test(m"Test subcommands on bash"):
            Bash.pane()(Pane.completions(t""))
          . check(_ == t"alpha         beta          distribution")

          test(m"Test subcommands on zsh"):
            Zsh.pane()(Pane.completions(t""))
          . check(_ == t"alpha          -- a command to run\nbeta           -- another command to run\ndistribution   -- a different command to run")

          test(m"Test subcommands on fish"):
            Fish.pane(width = 120)(Pane.completions(t""))
          . check(_ == t"alpha  (a command to run)  beta  (another command to run)  distribution  (a different command to run)")

          test(m"Test subcommands with spaces on bash"):
            Bash.pane()(Pane.completions(t"distribution "))
          . check(_ == t"gentoo   red hat  ubuntu")

          test(m"Test subcommands with spaces on zsh"):
            Zsh.pane()(Pane.completions(t"distribution "))
          . check(_ == t"gentoo    -- Gentoo Linux\nred hat   -- Red Hat Linux\nubuntu    -- Ubuntu")

          test(m"Test subcommands with spaces on fish"):
            Fish.pane(width = 120)(Pane.completions(t"distribution "))
          . check(_ == t"gentoo  (Gentoo Linux)  red hat  (Red Hat Linux)  ubuntu  (Ubuntu)")

          test(m"Test subcommands on powershell"):
            Powershell.pane()(Pane.completions(t""))
          . check(_ == t"alpha  (a command to run)  beta  (another command to run)  distribution  (a different command to run)")

          test(m"Test subcommands with spaces on powershell"):
            Powershell.pane()(Pane.completions(t"distribution "))
          . check(_ == t"gentoo  (Gentoo Linux)  red hat  (Red Hat Linux)  ubuntu  (Ubuntu)")

          test(m"Test flags on bash"):
            Bash.pane()(Pane.completions(t"distribution ubuntu "))
          . check(_ == t"--one  --two")

          test(m"Test flags on fish"):
            Fish.pane(width = 120)(Pane.completions(t"distribution ubuntu "))
          . check(_ == t"--one  (the first one)  --two  (the second one)")

          test(m"Test flags on powershell"):
            Powershell.pane()(Pane.completions(t"distribution ubuntu "))
          . check(_ == t"--one  (the first one)  --two  (the second one)")

          test(m"Autocomplete progress for flag in Fish"):
            Fish.pane(width = 120)(Pane.progress(t"distribution ubuntu "))
          . check(_ == t"distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Bash"):
            Bash.pane()(Pane.progress(t"distribution ubuntu "))
          . check(_ == t"distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Zsh"):
            Zsh.pane()(Pane.progress(t"distribution ubuntu "))
          . check(_ == t"distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Powershell"):
            Powershell.pane()(Pane.progress(t"distribution ubuntu "))
          . check(_ == t"distribution ubuntu --^")

          test(m"Test flags on zsh"):
            Zsh.pane()(Pane.completions(t"distribution ubuntu --"))
          . check(_ == t"--one   -- the first one\n--two   -- the second one")

          test(m"Test capture 1"):
            summon[Enclave.Tool].completions:
              Zsh.pane()(Pane.completions(t"distribution ubuntu "))

          . check()

          test(m"Test capture 2"):
            Zsh.pane()(Pane.completions(t"distribution "))

          . check()

          test(m"flag parameter on zsh"):
            Zsh.pane()(Pane.completions(t"distribution gentoo --color "))
          . check(_ == t"blue   green  red")

          test(m"flag parameter on bash"):
            Bash.pane()(Pane.completions(t"distribution gentoo --color "))
          . check(_ == t"blue   green  red")

          test(m"flag parameter on fish"):
            Fish.pane()(Pane.completions(t"distribution gentoo --color "))
          . check(_ == t"blue  green  red")

          test(m"flag parameter on zsh is not repeatable"):
            Zsh.pane()(Pane.progress(t"distribution gentoo --color red "))
          . check(_ == t"distribution gentoo --color red ^")

          test(m"flag parameter on bash is not repeatable"):
            Bash.pane()(Pane.progress(t"distribution gentoo --color red "))
          . check(_ == t"distribution gentoo --color red ^")

          test(m"flag parameter on fish is not repeatable"):
            Fish.pane()(Pane.progress(t"distribution gentoo --color red "))
          . check(_ == t"distribution gentoo --color red ^")

          test(m"repeatable flag parameter on zsh is repeatable"):
            Zsh.pane()(Pane.progress(t"gamma --colors red "))
          . check(_ == t"gamma --colors red --colors ^")

          test(m"repeatable flag parameter on bash is repeatable"):
            Bash.pane()(Pane.progress(t"gamma --colors red "))
          . check(_ == t"gamma --colors red -^")

          test(m"repeatable flag parameter on fish is repeatable"):
            Fish.pane()(Pane.progress(t"gamma --colors red "))
          . check(_ == t"gamma --colors red -^")

          test(m"flag parameter with `=` on zsh"):
            Zsh.pane()(Pane.completions(t"distribution gentoo --color="))
          . check(_ == t"blue   green  red")

          test(m"flag parameter with `=` on bash"):
            Bash.pane()(Pane.completions(t"distribution gentoo --color="))
          . check(_ == t"blue   green  red")

          test(m"flag parameter with `=` on fish"):
            Fish.pane()(Pane.completions(t"distribution gentoo --color="))
          . check(_ == t"--color=blue  --color=green  --color=red")

          test(m"completion of flag parameter with `=` on zsh"):
            Zsh.pane()(Pane.progress(t"distribution gentoo --color=b"))
          . check(_ == t"distribution gentoo --color=blue ^")

          test(m"completion of flag parameter with `=` on bash"):
            Bash.pane()(Pane.progress(t"distribution gentoo --color=b"))
          . check(_ == t"distribution gentoo --color=blue ^")

          test(m"completion of flag parameter with `=` on fish"):
            Fish.pane()(Pane.progress(t"distribution gentoo --color=b"))
          . check(_ == t"distribution gentoo --color=blue ^")

          test(m"short flag options on zsh"):
            Zsh.pane()(Pane.progress(t"distribution gentoo -"))
          . check(_ == t"distribution gentoo -f ^")

          test(m"short flag options on fish"):
            Fish.pane()(Pane.completions(t"distribution gentoo -"))
          . check(_ == t"-f  --color  (red, green or blue)")

          test(m"short flag options on bash"):
            Bash.pane()(Pane.completions(t"distribution gentoo -"))
          . check(_ == t"--color  -f")

          test(m"flag options on zsh"):
            Zsh.pane()(Pane.progress(t"distribution gentoo --"))
          . check(_ == t"distribution gentoo --color ^")

          test(m"flag options on fish"):
            Fish.pane()(Pane.progress(t"distribution gentoo --"))
          . check(_ == t"distribution gentoo --color ^")

          test(m"flag options on bash"):
            Bash.pane()(Pane.progress(t"distribution gentoo --"))
          . check(_ == t"distribution gentoo --color ^")

          test(m"completion of short flag parameter on zsh"):
            Zsh.pane()(Pane.progress(t"distribution gentoo -fb"))
          . check(_ == t"distribution gentoo -fblue ^")

          test(m"completion of short flag parameter on bash"):
            Bash.pane()(Pane.progress(t"distribution gentoo -fb"))
          . check(_ == t"distribution gentoo -fblue ^")

          test(m"completion of short flag parameter on fish"):
            Fish.pane()(Pane.progress(t"distribution gentoo -fb"))
          . check(_ == t"distribution gentoo -fblue ^")

          test(m"flag parameter on powershell"):
            Powershell.pane()(Pane.completions(t"distribution gentoo --color "))
          . check(_ == t"red  green  blue")

          test(m"flag parameter on powershell is not repeatable"):
            Powershell.pane()(Pane.progress(t"distribution gentoo --color red "))
          . check(_ == t"distribution gentoo --color red ^")

          test(m"repeatable flag parameter on powershell is repeatable"):
            Powershell.pane()(Pane.progress(t"gamma --colors red "))
          . check(_ == t"gamma --colors red -^")

          test(m"flag parameter with `=` on powershell"):
            Powershell.pane()(Pane.completions(t"distribution gentoo --color="))
          . check(_ == t"--color=red  --color=green  --color=blue")

          test(m"completion of flag parameter with `=` on powershell"):
            Powershell.pane()(Pane.progress(t"distribution gentoo --color=b"))
          . check(_ == t"distribution gentoo --color=blue ^")

          test(m"short flag options on powershell"):
            Powershell.pane()(Pane.completions(t"distribution gentoo -"))
          . check(_ == t"--color  (red, green or blue)  -f  (red, green or blue)")

          test(m"flag options on powershell"):
            Powershell.pane()(Pane.progress(t"distribution gentoo --"))
          . check(_ == t"distribution gentoo --color ^")

          test(m"completion of short flag parameter on powershell"):
            Powershell.pane()(Pane.progress(t"distribution gentoo -fb"))
          . check(_ == t"distribution gentoo -fblue ^")

          suite(m"Admin commands"):
            val tool = summon[Enclave.Tool].path

            test(m"'{admin}' pid returns a positive integer"):
              sh"$tool '{admin}' pid".exec[Text]().trim.as[Int]
            .check(_ > 0)

            test(m"'{admin}' pid is stable across invocations"):
              val pid1 = sh"$tool '{admin}' pid".exec[Text]().trim
              val pid2 = sh"$tool '{admin}' pid".exec[Text]().trim
              pid1 == pid2
            . check(_ == true)

            test(m"'{admin}' pid exits with status 0"):
              sh"$tool '{admin}' pid".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"'{admin}' install exits with status 0"):
              sh"$tool '{admin}' install".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"'{admin}' install output lines are existing files"):
              val output = sh"$tool '{admin}' install".exec[Text]()
              val paths = output.trim.lines.filter(_.length > 0)
              paths.all: path =>
                safely(path.as[Path on Local]).let(_.existent()).or(false)
            . check(_ == true)

            test(m"'{admin}' kill terminates the daemon"):
              supervise:
                val pid = sh"$tool '{admin}' pid".exec[Text]().trim
                sh"$tool '{admin}' kill".exec[Unit]()
                snooze(0.2*Second)
                sh"kill -0 $pid".exec[Exit]()
            . check(_ == Exit.Fail(1))

          suite(m"Raw completion invocation"):
            val tool = summon[Enclave.Tool].path

            test(m"completion with bash args returns alpha"):
              sh"$tool '{completions}' bash 1 0 /dev/null -- abcd ''".exec[Text]()
            .check(_.contains(t"alpha"))

            test(m"completion with zsh args returns alpha"):
              sh"$tool '{completions}' zsh 2 0 /dev/null -- abcd ''".exec[Text]()
            .check(_.contains(t"alpha"))

            test(m"completion with fish args returns alpha"):
              sh"$tool '{completions}' fish 1 0 /dev/null -- abcd ''".exec[Text]()
            .check(_.contains(t"alpha"))

            // Regression check for #1086 / #1116: mid-word completion in fish. Position
            // arguments match what fish 4.6 actually sends: `count (commandline --tokenize
            // --cut-at-cursor)` returns 2 (fish cuts *before* the partial — the partial is
            // not counted) and `commandline -C -t` returns 1 (non-zero indicates mid-word).
            test(m"fish mid-word completion suggests focused subcommand"):
              sh"$tool '{completions}' fish 2 1 /dev/null -- abcd distribution g".exec[Text]()
            .check(_.contains(t"gentoo"))

            // #1086 rendered `Suggestion.incomplete` on fish as a trailing-space twin of
            // every candidate, forcing fish's LCP no-trailing-space behaviour; #1783 showed
            // the twin doubles the visible menu. Fish already inserts a `/`-terminated
            // candidate without a trailing space, so a slash-terminated candidate must
            // appear exactly once...
            test(m"fish slash-terminated incomplete suggestion is not duplicated"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd tree --at ".exec[Text]()
            . check(_.cut(t"\n").count(_.starts(t"src/")) == 1)

            // ...and the twin survives only where fish needs it: a sole incomplete
            // candidate with no slash of its own.
            test(m"fish sole non-slash incomplete suggestion keeps its LCP twin"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd tree --node ".exec[Text]()
            .check(_.cut(t"\n").count(_.starts(t"key.")) == 2)

            // Regression check for #1109: with focus0 = 0 and position0 = 0 the
            // completions executive previously hit a `.get` on an empty Option in
            // `Completion.focusText`. With the `stackTrace` backstop in user
            // deployments that dumped the Java stack trace to stdout (which fish
            // then displayed as completion candidates); under the test suite's
            // `silent` backstop the daemon exits non-zero instead. Either way,
            // the focusText call should not throw, so the daemon should exit
            // cleanly.
            test(m"fish focus=0 exits cleanly"):
              sh"$tool '{completions}' fish 0 0 /dev/null -- abcd".exec[Exit]()
            . check(_ == Exit.Ok)

          suite(m"Pathname completions"):
            import pathInterfaces.pathOnLinux

            val tool = summon[Enclave.Tool].path

            // A directory of known content, used as the working directory of each completion
            // invocation below so `Pathname`'s listings are deterministic.
            val fixture: Path on Linux = unsafely:
              val dir: Path on Linux = temporaryDirectory[Path on Linux]/t"exoskeleton-${Uuid()(using capricious.Random.global)}"
              dir.create[Directory]()
              (dir/t"one.txt").create[File]()
              (dir/t"two.txt").create[File]()
              (dir/t"src").create[Directory]()
              dir

            given WorkingDirectory = () => fixture.encode

            // Issue #1783: the fish/powershell branch renders `Suggestion.incomplete` as a
            // second candidate line with a trailing space, so every path entry shows twice
            // in the menu, and selecting the twin inserts a stray trailing space.
            test(m"fish lists a file candidate exactly once"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut(t"\n").count(_.starts(t"one.txt")) == 1)

            test(m"fish lists a directory candidate exactly once"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut(t"\n").count(_.starts(t"src/")) == 1)

            test(m"powershell lists a file candidate exactly once"):
              val line = t"abcd files verify "
              sh"$tool '{completions}' powershell ${line.length} 0 '' -- $line".exec[Text]()
            . check(_.cut(t"\n").count(_.starts(t"one.txt")) == 1)

            // Issue #1783, `incomplete` too broad: `Pathname` marks every candidate that
            // differs from the argument as incomplete, so even plain files get zsh's
            // suffix-suppressing `compadd` twin; only directories should.
            test(m"zsh emits no suffix-suppressing twin for a plain file"):
              sh"$tool '{completions}' zsh 4 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut(t"\n").count(_.contains(t"one.txt")) == 1)

            test(m"zsh still emits the suffix-suppressing twin for a directory"):
              sh"$tool '{completions}' zsh 4 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut(t"\n").count(_.contains(t"src/")) == 2)

            // Issue #1782: `Pathname` discards the `prior` suggestions, so a subcommand and
            // a path matched against the same argument should offer the union, but the
            // extractor evaluated last erases the other's suggestions.
            test(m"subcommands and paths at one position combine on fish"):
              sh"$tool '{completions}' fish 2 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains(t"verify") && out.contains(t"one.txt") }

            test(m"subcommands and paths at one position combine on bash"):
              sh"$tool '{completions}' bash 2 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains(t"verify") && out.contains(t"one.txt") }

            // Issue #1807: a leading `~` was resolved as an ordinary relative name, so it
            // named a nonexistent `~` entry in the working directory instead of the home
            // directory, and offered no completions beneath it.
            test(m"a bare tilde resolves to the home directory"):
              sh"$tool files home '~'".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"a tilde with a trailing slash resolves to the home directory"):
              sh"$tool files home '~/'".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"tilde completions list the home directory and keep the tilde"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd files verify '~/'".exec[Text]()
            .assert: output =>
                val lines = output.cut(t"\n").filter(!_.nil)
                !lines.nil && lines.all(_.starts(t"~/"))

            test(m"subcommands and paths at one position combine on zsh"):
              sh"$tool '{completions}' zsh 3 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains(t"verify") && out.contains(t"one.txt") }

            // Issue #1782, worst case: a partial word matching no file must still offer the
            // subcommand it matches, not an empty list.
            test(m"a partial word matching no file still offers the subcommand"):
              sh"$tool '{completions}' fish 2 3 /dev/null -- abcd files ver".exec[Text]()
            . check(_.contains(t"verify"))

            // Issue #1086 guard, end-to-end: a unique directory candidate must complete
            // progressively — inserted without a trailing space, not advancing to the next
            // argument.
            test(m"fish inserts a unique directory without advancing"):
              Fish.pane():
                Pane.enter(t"cd ${fixture.encode}")
                Pane.enter('\r')
                Pane.progress(t"files verify sr")
            .check(_ == t"files verify src/^")

            test(m"fish menu shows each path entry once"):
              Fish.pane(width = 120):
                Pane.enter(t"cd ${fixture.encode}")
                Pane.enter('\r')
                Pane.completions(t"files verify ")
            .check { out => out.cut(t"one.txt").size == 2 && out.cut(t"src/").size == 2 }

          // yossarian, which renders the panes on a pseudo-terminal the tests above use, checked
          // against tmux, an independent terminal emulator: each scenario is typed into a pane of
          // each kind, under the same configuration, and the screens must be identical. tmux is
          // not otherwise needed, so the comparison is skipped where it is absent.
          suite(m"Panes render as tmux renders"):
            val tmuxInstalled: Boolean = safely(sh"tmux -V".exec[Exit]()) == Exit.Ok

            // The whole screen once the shell has listed the completions of `keys`, as
            // `Pane.completions` asks for them: with Tab, or in PowerShell, whose Tab inserts only
            // a common prefix, with the rig's `_completions` function.
            def screen(keys: Text)(using Pane): Text =
              Pane.completions(keys)
              Pane.screenshot()()

            // A suite's own output does not reach the report, so the skip is reported as a test.
            if !tmuxInstalled then
              test(m"tmux is not installed, so the comparison with tmux is skipped")(tmuxInstalled)
              . check(_ == false)
            else
              List(Shell.Bash, Shell.Zsh, Shell.Fish, Shell.Powershell).each: shell =>
                List(t"", t"distribution ", t"distribution gentoo -").each: keys =>
                  // Both screens when they differ, so that a failure shows what each showed.
                  val name = Universal.toString(shell).tt

                  test(m"$name renders the completions of $keys as tmux does"):
                    val pane = shell.pane(width = 120)(screen(keys))
                    val tmux = shell.tmux(width = 120)(screen(keys))
                    if pane == tmux then t"" else t"pane:\n$pane\ntmux:\n$tmux"
                  . check(_ == t"")

      object HelpApp:
        import interpreters.posixInterpreter
        import stdios.muteStdio

        val admin = CommandGroup(t"Admin commands", t"Commands for user administration.")

        class Delay(text: Text)

        given Delay is Interpretable:
          override def placeholder: Optional[Text] = t"seconds"

          def interpret(arguments: List[Argument]): Optional[Delay] = arguments match
            case argument :: _ => Delay(argument())
            case _             => Unset

        val Alpha = Subcommand(t"alpha", e"a command to run")
        val Beta = Subcommand(t"beta", e"another command to run")
        val Gamma = Subcommand(t"gamma", e"a hidden command", hidden = true)
        val Distribution = Subcommand(t"distribution", e"a different command to run")
        val Ubuntu = Subcommand(t"ubuntu", e"Ubuntu")
        val RedHat = Subcommand(t"red hat", e"Red Hat Linux")
        val UserAdd = Subcommand(t"useradd", e"add a user account", group = admin)
        val UserDel = Subcommand(t"userdel", e"remove a user account", group = admin)

        def app(using cli: Cli): Execution =
          Flag(t"verbose", description = t"verbose output")()

          arguments match
            case Alpha() :: _ => execute(Exit.Ok)
            case Beta() :: rest => execute(if rest == Nil then CannotConnect else Exit.Fail(3))
            case Gamma() :: _ => execute(Exit.Ok)

            case Distribution() :: rest => rest match
              case Ubuntu() :: _ =>
                Flag(t"one", description = t"the first one")()
                Flag(t"two", description = t"the second one")()
                execute(Exit.Ok)

              case RedHat() :: _ =>
                Flag(t"only", description = t"there is only one")()
                execute(Exit.Ok)

              case _ => execute(Exit.Ok)

            case UserAdd() :: _ =>
              Flag(t"home", description = t"specify the home directory")()
              Flag(t"groups", repeatable = true, description = t"add the user to a group")()
              Flag(t"force", description = t"do not ask for confirmation")()

              // Read outside the `execute` block, so a help-tree probe observes it.
              val config = cli.environment.variable(t"MYTOOL_CONFIG")

              execute:
                if config.absent then CannotConnect else BadConfig

            case UserDel() :: _ =>
              Flag(t"force", description = t"do not ask for confirmation")()
              Flag[Delay](t"wait", description = t"delay the deletion")()
              cli.environment.variable(t"MYTOOL_HOME")
              execute(CannotConnect)

            case _ => execute(Exit.Fail(1))

        lazy val tree: Help =
          helpTree
           (t"mytool",
            summon[Environment],
            summon[WorkingDirectory],
            summon[Stdio],
            Login(t"tester", Unset))
           (app)

        // Run the application for real (in invocation mode, not completion mode) and return the
        // spent invocation, so its recorded state can be inspected.
        def invoke(textArguments: Text*): Invocation =
          val invocation =
            Invocation
              (Cli.arguments(textArguments),
               summon[Environment],
               summon[WorkingDirectory],
               summon[Stdio],
               true,
               Login(t"tester", Unset))

          app(using invocation)
          invocation

      test(m"Messages logged from several threads at once are all awaited"):
        Cli.prepare()

        val clients: List[Thread] = (0 until 8).to(List).map: index =>
          val runnable: Runnable = () => (0 until 500).each { _ => Cli.log(t"Enter Puck") }
          Thread(runnable).tap(_.start())

        clients.each(_.join())
        Cli.done()
        supervise(Cli.await()).size
      . check(_ == 4000)

      test(m"Help root lists visible subcommands"):
        HelpApp.tree.subcommands.map(_.command)
      . check(_ == List(t"alpha", t"beta", t"distribution", t"useradd", t"userdel"))

      test(m"Flags checked before subcommand dispatch are global root parameters"):
        HelpApp.tree.parameters
      . check(_ == List(Help.Param(t"--verbose", Nil, t"verbose output", false, true, t"value")))

      test(m"Operand placeholders are derived from the operand type"):
        HelpApp.tree.subcommands
         .filter(_.command == t"userdel").bind(_.parameters)
         .filter(_.name == t"--wait").map(_.operand)
      . check(_ == List(t"seconds"))

      test(m"Global flags are not repeated in subcommand nodes"):
        HelpApp.tree.subcommands.bind(_.parameters).map(_.name).has(t"--verbose")
      . check(_ == false)

      test(m"Subcommands carry their command group"):
        HelpApp.tree.subcommands.filter(_.command == t"useradd").map(_.group)
      . check(_ == List(HelpApp.admin))

      test(m"Help excludes hidden subcommands"):
        HelpApp.tree.subcommands.map(_.command).has(t"gamma")
      . check(_ == false)

      test(m"Help descends into nested subcommands"):
        HelpApp.tree.subcommands.filter(_.command == t"distribution").bind: distribution =>
          distribution.subcommands.map(_.command)
      . check(_ == List(t"red hat", t"ubuntu"))

      test(m"Help captures a leaf subcommand's flags"):
        HelpApp.tree.subcommands
         .filter(_.command == t"distribution").bind(_.subcommands)
         .filter(_.command == t"ubuntu").bind(_.parameters.map(_.name))
      . check(_ == List(t"--one", t"--two"))

      test(m"Statuses a subcommand can return are discovered from its execute block"):
        HelpApp.tree.subcommands.filter(_.command == t"useradd").bind(_.statuses).map(_.code)
         .order(identity)
      . check(_ == List(1, 2))

      test(m"A single status is discovered without widening to Status"):
        HelpApp.tree.subcommands.filter(_.command == t"userdel").bind(_.statuses).map(_.code)
      . check(_ == List(1))

      test(m"A status unioned with a plain Exit is discovered, and the Exit is skipped"):
        HelpApp.tree.subcommands.filter(_.command == t"beta").bind(_.statuses).map(_.code)
      . check(_ == List(1))

      test(m"A command returning a plain Exit contributes no statuses"):
        HelpApp.tree.subcommands.filter(_.command == t"alpha").bind(_.statuses)
      . check(_ == Nil)

      test(m"Status descriptions are carried through to the help tree"):
        HelpApp.tree.subcommands.filter(_.command == t"userdel").bind(_.statuses)
         .map(_.description)
      . check(_ == List(t"the server could not be reached"))

      test(m"Environment variables read before execute are discovered"):
        HelpApp.tree.subcommands.filter(_.command == t"useradd").bind(_.variables)
      . check(_.has(t"MYTOOL_CONFIG"))

      test(m"Environment variables are attributed to the command that reads them"):
        HelpApp.tree.subcommands.filter(_.command == t"alpha").bind(_.variables)
      . check(_ == Nil)

      test(m"Help renders as Printable text mentioning a subcommand"):
        summon[Help is Printable].print(HelpApp.tree, stdios.muteStdio.termcap)
      . check(_.contains(t"alpha"))

      test(m"Help wraps descriptions at the terminal width, aligned to the description column"):
        val narrow: Termcap = new Termcap:
          def ansi: Boolean = false
          def color: ColorDepth = ColorDepth.NoColor
          override def width: Int = 45

        summon[Help is Printable].print(HelpApp.tree, narrow).cut(t"\n")
      .assert: lines =>
        lines.has(t"    --force <value>      do not ask for")
          && lines.has(t"                         confirmation")

      test(m"Help renders in aligned man-page style"):
        summon[Help is Printable].print(HelpApp.tree, stdios.muteStdio.termcap)
      .assert:
        _.cut(t"\n") == List
              (t"Usage: mytool [--verbose <value>] <command> [options]",
               t"",
               t"Global options:",
               t"  --verbose <value>      verbose output",
               t"",
               t"Commands:",
               t"  alpha                  a command to run",
               t"  beta                   another command to run",
               t"",
               t"  distribution           a different command to run",
               t"",
               t"    red hat              Red Hat Linux",
               t"      --only <value>     there is only one",
               t"",
               t"    ubuntu               Ubuntu",
               t"      --one <value>      the first one",
               t"      --two <value>      the second one",
               t"",
               t"Admin commands:",
               t"  Commands for user administration.",
               t"",
               t"  useradd                add a user account",
               t"    --home <value>       specify the home directory",
               t"    --groups <value>...  add the user to a group",
               t"",
               t"  userdel                remove a user account",
               t"    --wait <seconds>     delay the deletion",
               t"",
               t"  Common options:",
               t"    --force <value>      do not ask for confirmation",
               t"",
               t"Exit statuses:",
               t"  1                      the server could not be reached",
               t"  2                      the configuration file was invalid")

      test(m"A matched subcommand is recorded on the invocation"):
        HelpApp.invoke(t"useradd", t"--home", t"/home/x").matches
      . check(_ == List(t"useradd"))

      test(m"Nested matched subcommands are recorded in order"):
        HelpApp.invoke(t"distribution", t"ubuntu").matches
      . check(_ == List(t"distribution", t"ubuntu"))

      test(m"A hidden subcommand still matches when typed"):
        HelpApp.invoke(t"gamma").matches
      . check(_ == List(t"gamma"))

      test(m"An unrecognized subcommand records no matches"):
        HelpApp.invoke(t"bogus").matches
      . check(_ == Nil)

      test(m"An empty invocation records no matches"):
        HelpApp.invoke().matches
      . check(_ == Nil)

      test(m"A local view selects the subtree for a matched prefix"):
        HelpApp.tree.local(List(t"useradd")).let(_.command)
      . check(_ == t"mytool useradd")

      test(m"A local view carries ancestor flags as global options"):
        HelpApp.tree.local(List(t"useradd")).let(_.parameters.filter(_.global).map(_.name))
         .or(Nil)
      . check(_ == List(t"--verbose"))

      test(m"A local view keeps the subcommand's own flags local"):
        HelpApp.tree.local(List(t"useradd"))
         .let(_.parameters.filter(!_.global).map(_.name).sort).or(Nil)
      . check(_ == List(t"--force", t"--groups", t"--home"))

      test(m"A nested local view joins the full command path"):
        HelpApp.tree.local(List(t"distribution", t"ubuntu")).let(_.command)
      . check(_ == t"mytool distribution ubuntu")

      test(m"A local view of an unknown path is unset"):
        HelpApp.tree.local(List(t"bogus"))
      . check(_ == Unset)

      test(m"A local view of the empty path is the whole tree"):
        HelpApp.tree.local(Nil)
      . check(_ == HelpApp.tree)

      test(m"An invocation's matched prefix selects its local help"):
        HelpApp.tree.local(HelpApp.invoke(t"useradd", t"extra").matches).let(_.command)
      . check(_ == t"mytool useradd")

      test(m"Local help for a leaf renders its section with ancestor globals"):
        HelpApp.tree.local(List(t"useradd")).let: local =>
          summon[Help is Printable].print(local, stdios.muteStdio.termcap).cut(t"\n"): List[Text]
        . or(Nil)
      .assert:
        _ == List
              (t"Usage: mytool useradd [--verbose <value>] [options]",
               t"",
               t"add a user account",
               t"",
               t"Global options:",
               t"  --verbose <value>    verbose output",
               t"",
               t"Options:",
               t"  --home <value>       specify the home directory",
               t"  --groups <value>...  add the user to a group",
               t"  --force <value>      do not ask for confirmation",
               t"",
               t"Exit statuses:",
               t"  1                    the server could not be reached",
               t"  2                    the configuration file was invalid")

      test(m"Local help for a non-leaf renders its subcommands"):
        HelpApp.tree.local(List(t"distribution")).let: local =>
          summon[Help is Printable].print(local, stdios.muteStdio.termcap).cut(t"\n"): List[Text]
        . or(Nil)
      .assert:
        _ == List
              (t"Usage: mytool distribution [--verbose <value>] <command> [options]",
               t"",
               t"a different command to run",
               t"",
               t"Global options:",
               t"  --verbose <value>  verbose output",
               t"",
               t"Commands:",
               t"  red hat            Red Hat Linux",
               t"    --only <value>   there is only one",
               t"",
               t"  ubuntu             Ubuntu",
               t"    --one <value>    the first one",
               t"    --two <value>    the second one")

      // Clustered short flags (#1888). The `Interpreter` that completion consults is resolved
      // where the `Cli` is built, not per subcommand, so exercising clustering needs an
      // application of its own. Three single-character flags, so typing `-ab` leaves exactly
      // `-c` to offer.
      Enclave(t"clstr").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixClusteringInterpreter

            cli:
              Flag('a', description = t"the first flag")()
              Flag('b', description = t"the second flag")()
              Flag('c', description = t"the third flag")()
              execute(Exit.Ok)

            t"finished"
          }

      . sandbox:
          val tool = summon[Enclave.Tool].path

          // Typing `-ab` and choosing `-c` must extend the word to `-abc`, not replace it with
          // `-c`, and must not terminate the word — the next letter may follow. Each shell is
          // driven through the completions executive directly, so these assert on exactly what
          // the shell is told.
          suite(m"Clustered short-flag completion"):
            // Each `compadd` invocation is one line of NUL-separated arguments.
            def zsh(text: Text): List[List[Text]] =
              sh"$tool '{completions}' zsh 2 3 /dev/null -- clstr $text".exec[Text]()
              . cut(t"\n").filter(_.length > 0)
              . map(_.cut(t"\u0000")).to[List]

            def adjacent(line: List[Text], first: Text, second: Text): Boolean =
              line.stdlib.sliding(2).exists: pair =>
                pair.headOption == Some(first) && pair.lastOption == Some(second)

            // `compadd -p <prefix>` is zsh's *hidden* prefix: inserted, but neither displayed
            // nor matched against, so the word grows by the single new character.
            test(m"zsh takes the typed cluster as a hidden prefix"):
              zsh(t"-ab").exists(adjacent(_, t"-p", t"-ab"))
            . check(_ == true)

            test(m"zsh inserts only the character being added"):
              zsh(t"-ab").exists(adjacent(_, t"--", t"c"))
            . check(_ == true)

            // The menu still names the flag, rather than showing the bare letter.
            test(m"zsh names the flag in full in the menu"):
              zsh(t"-ab").head.let(_.head).or(t"").starts(t"-c ")
            . check(_ == true)

            test(m"zsh offers a no-trailing-space variant, so the cluster can grow"):
              zsh(t"-ab").exists(adjacent(_, t"-S", t""))
            . check(_ == true)

            // Fish and bash insert whole words, so the candidate is the extended cluster. Both
            // shells index the current word without counting the command (`1` here), unlike
            // zsh's `CURRENT`; a `2` would put the cursor on a new, empty word after `-ab`,
            // which is not an extension of the cluster (#1964).
            test(m"fish offers the extended cluster"):
              sh"$tool '{completions}' fish 1 3 /dev/null -- clstr -ab".exec[Text]()
              . cut(t"\n").map(_.cut(t"\t").head)
            . check(_.has(t"-abc"))

            test(m"bash offers the extended cluster"):
              sh"$tool '{completions}' bash 1 3 /dev/null -- clstr -ab".exec[Text]()
              . cut(t"\n")
            . check(_.has(t"-abc"))

            // A two-character argument is not a cluster: the interpreter only expands beyond
            // two characters, so `-a` still completes as an ordinary short flag.
            test(m"a two-character flag is completed without a prefix"):
              zsh(t"-a").exists(adjacent(_, t"-p", t"-a"))
            . check(_ == false)

      suite(m"Manpage tests"):
        val manual = Manpages.Manual
          ( version  = v"1.2.3",
            authors  = List(t"Jon Pretty"),
            examples = List(Manpages.Manual.Example(t"Run the tool", t"demo --verbose")),
            seeAlso  = List(Manpages.Manual.Reference(t"bash")),
            homepage = url"https://soundness.dev/" )

        val leafHelp = Help
          ( t"demo",
            t"a demonstration tool",
            List(Help.Param(t"--verbose", List(t"-v"), t"print more detail", false, false,
                t"value")),
            Nil )

        test(m"A leaf command renders as a complete manpage"):
          leafHelp.roff(using manual).serialize.cut(t"\n")
        . check(_ == List
                       (t".TH \"DEMO\" \"1\" \"\" \"demo 1.2.3\" \"User Commands\"",
                        t".SH \"NAME\"",
                        t"demo \\- a demonstration tool",
                        t".SH \"SYNOPSIS\"",
                        t"\\fBdemo\\fP [\\-\\-verbose <value>]",
                        t".SH \"DESCRIPTION\"",
                        t"a demonstration tool",
                        t".SH \"OPTIONS\"",
                        t".TP",
                        t"\\fB\\-\\-verbose, \\-v <value>\\fP",
                        t"print more detail",
                        t".SH \"EXAMPLES\"",
                        t"Run the tool",
                        t".EX",
                        t"demo \\-\\-verbose",
                        t".EE",
                        t".SH \"AUTHORS\"",
                        t"Jon Pretty",
                        t".SH \"SEE ALSO\"",
                        t"\\fBbash\\fP(1)",
                        t".P",
                        t"Homepage: https://soundness.dev/",
                        t""))

        test(m"The discovered help tree renders global options and grouped commands"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(t".TH \"MYTOOL\" \"1\" \"\" \"\" \"User Commands\"")
              && page.contains(t".SH \"GLOBAL OPTIONS\"")
              && page.contains(t"\\fB\\-\\-verbose <value>\\fP")
              && page.contains(t".SS \"Admin commands\"")
              && page.contains(t"\\fBuseradd\\fP")

        test(m"A hidden subcommand is omitted from the manual page"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            !page.contains(t"gamma") && !page.contains(t"a hidden command")

        test(m"Discovered statuses render as an EXIT STATUS section"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(t".SH \"EXIT STATUS\"")
              && page.contains(t"\\fB1\\fP")
              && page.contains(t"the server could not be reached")

        test(m"Discovered environment variables render as an ENVIRONMENT section"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(t".SH \"ENVIRONMENT\"")
              && page.contains(t"\\fBMYTOOL_CONFIG\\fP")
              && page.contains(t"\\fBMYTOOL_HOME\\fP")

        test(m"A hand-written description overrides a discovered status's"):
          val overridden =
            Manpages.Manual
              ( exitStatuses = List(Manpages.Manual.ExitStatus(1, t"could not reach the daemon")) )

          HelpApp.tree.roff(using overridden).serialize
        . check: page =>
            page.contains(t"could not reach the daemon")
              && !page.contains(t"the server could not be reached")

        test(m"A hand-written environment description is attached to a discovered variable"):
          val described =
            Manpages.Manual
              ( environment =
                  List(Manpages.Manual.EnvironmentVariable(t"MYTOOL_HOME", t"the home dir")) )

          HelpApp.tree.roff(using described).serialize.cut(t"\n")
        . check(_.has(t"the home dir"))

        test(m"The manpage synopsis matches the help text usage line"):
          HelpApp.tree.roff.serialize.cut(t"\n")
        . check(_.has(t"\\fBmytool\\fP [\\-\\-verbose <value>] <command> [options]"))

        // The page lands where the environment *given* says — the invocation's, not the JVM's
        // (#2034) — so two installs under different environments land in different places.
        def installUnder(dataHome: Path on Linux): Optional[Text] =
          import errorDiagnostics.stackTracesDiagnostics
          given Environment = name => if name == t"XDG_DATA_HOME" then dataHome.encode else Unset
          effectful(Manpages.install(leafHelp.roff(using manual))).pathname

        def freshDataHome(): Path on Linux =
          temporaryDirectory[Path on Linux]/t"exoskeleton-man-${Uuid()(using capricious.Random.global)}"

        test(m"Manpages.install follows the XDG_DATA_HOME of the given environment"):
          val first = freshDataHome()
          val second = freshDataHome()

          List(installUnder(first), installUnder(second)) ==
            List(first, second).map { dir => (dir/t"man"/t"man1"/t"demo.1").encode }
        . check(_ == true)

      suite(m"Asking shells where completions live"):
        val marker = Completions.marker

        test(m"An answer is read from between its marker lines"):
          Completions.sections(t"noise\n$marker\n/a\n/b\n$marker\nc\n$marker\ntrailing\n")
        . assert(_ == List(List(t"/a", t"/b"), List(t"c")))

        test(m"Output with no marker lines is no answer"):
          Completions.sections(t"noise\nmore noise\n")
        . assert(_ == Unset)

        test(m"A shell that does not answer in time is abandoned"):
          given Environment = _ => Unset
          val start = java.lang.System.nanoTime
          val query = Completions.ask(List(t"sleep", t"30"))
          val answer = Completions.answer(query, start + 500_000_000L)
          (answer, java.lang.System.nanoTime - start < 10_000_000_000L)
        . assert(_ == (Unset, true))

        test(m"A shell is asked under the invocation's variables"):
          given Environment = name =>
            if name == t"XDG_CONFIG_HOME" then t"/elsewhere/config" else Unset

          val script = t"echo $marker; echo $$XDG_CONFIG_HOME; echo $marker"
          val query = Completions.ask(List(t"sh", t"-c", script))
          Completions.answer(query, java.lang.System.nanoTime + 10_000_000_000L)
        . assert(_ == List(List(t"/elsewhere/config")))

      // A missing `Inspectable` is never a compile error — `derived` always succeeds and
      // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
      // only be held in place by asserting on the renderings themselves.
      suite(m"Native-rendering coverage"):
        test(m"exoskeleton's types inspect natively"):
          Inspectable.fallbacks
           ( Flag[Text](t"count").inspect,
             Flag[Text]('c', aliases = List(t"count"), description = t"how many").inspect )
        . check(_ == Nil)

        test(m"a flag inspects with the state which governs its parsing"):
          Flag[Text](t"count", repeatable = true, aliases = List('c')).inspect
        . assert:
            _ == Text
                  ( "Flag(--count ╱ aliases:[-c] ╱ repeatable:true ╱ variadic:false ╱ "
                    +"secret:false ╱ description:○)" )

      suite(m"Prospective and requisite flags"):
        import interpreters.posixInterpreter
        import stdios.muteStdio

        // Run the application in invocation mode and return its exit status along with the
        // spent invocation, so accrued state can be inspected.
        def invoke(app: Cli ?=> Execution)(textArguments: Text*): (Exit, Invocation) =
          val invocation =
            Invocation
              (Cli.arguments(textArguments),
               summon[Environment],
               summon[WorkingDirectory],
               summon[Stdio],
               true,
               Login(t"tester", Unset))

          (app(using invocation).exitStatus, invocation)

        test(m"An optional Int flag reads its operand purely"):
          def app(using cli: Cli): Execution =
            execute:
              val port: Optional[Int] = Flag[Optional[Int]](t"port")()
              if port == 8080 then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--port", t"8080")(0)
        . check(_ == Exit.Ok)

        test(m"A malformed optional Int flag is unset rather than an error"):
          def app(using cli: Cli): Execution =
            execute:
              val port: Optional[Int] = Flag[Optional[Int]](t"port")()
              if port.absent then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--port", t"80x")(0)
        . check(_ == Exit.Ok)

        test(m"A list flag reads every occurrence of a repeatable flag"):
          def app(using cli: Cli): Execution =
            execute:
              val tags: Optional[List[Text]] = Flag[List[Text]](t"tag", repeatable = true)()
              if tags == List(t"a", t"b") then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--tag", t"a", t"--tag", t"b")(0)
        . check(_ == Exit.Ok)

        test(m"A list of optional Ints is unset if any operand is malformed"):
          def app(using cli: Cli): Execution =
            execute:
              val sizes: Optional[List[Optional[Int]]] =
                Flag[List[Optional[Int]]](t"size", repeatable = true)()

              if sizes.absent then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--size", t"1", t"--size", t"x")(0)
        . check(_ == Exit.Ok)

        test(m"A flag applied in the pure section yields a prospective handle"):
          def app(using cli: Cli): Execution =
            val count: Prospective[Text] = Flag[Text](t"count")()
            execute(if count().let(_ == t"4").or(false) then Exit.Ok else Exit.Fail(1))

          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"A prospective flag's presence is visible in the pure section"):
          def app(using cli: Cli): Execution =
            val count = Flag[Text](t"count")()
            if count.present then execute(Exit.Ok) else execute(Exit.Fail(1))

          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        // Inside an `inline def`, `Flag#apply()` is not expanded when the body is typed, so
        // `.present` on its result resolves against the declared union type and answers `true`
        // for every handle (#2032). The plain `present` and `value` members read the flag
        // directly, so they are what inline code must use.
        inline def gated(using Cli): Execution =
          if Flag[Text](t"count").present then execute(Exit.Ok) else execute(Exit.Fail(1))

        inline def reading(using Cli): Execution =
          execute(if Flag[Text](t"count").value == t"4" then Exit.Ok else Exit.Fail(1))

        test(m"Flag#present in an inline body is true when the flag is given"):
          def app(using cli: Cli): Execution = gated
          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"Flag#present in an inline body is false when the flag is absent"):
          def app(using cli: Cli): Execution = gated
          invoke(app)()(0)
        . check(_ == Exit.Fail(1))

        test(m"Flag#value in an inline body reads the operand inside execute"):
          def app(using cli: Cli): Execution = reading
          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"A flag applied inside execute resolves directly to an optional value"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Optional[Text] = Flag[Text](t"count")()
              if count == t"4" then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"A required flag which is present yields its value inside execute"):
          def app(using cli: Cli): Execution =
            val count: Requisite[Text] = Flag[Text](t"count").require()
            execute(if count() == t"4" then Exit.Ok else Exit.Fail(1))

          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"A missing required flag precludes execution with a usage error"):
          def app(using cli: Cli): Execution =
            Flag[Text](t"count").require()
            execute(Exit.Ok)

          invoke(app)()(0)
        . check(_ == Exit.Fail(2))

        test(m"All missing required flags are accrued in order"):
          def app(using cli: Cli): Execution =
            Flag[Text](t"alpha").require()
            Flag[Text](t"beta").require()
            execute(Exit.Ok)

          invoke(app)()(1).missingRequisites.map(_.name)
        . check(_ == List(t"alpha", t"beta"))

        test(m"Requiring a present flag inside execute yields the value directly"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Text = Flag[Text](t"count").require()
              if count == t"4" then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--count", t"4")(0)
        . check(_ == Exit.Ok)

        test(m"Requiring a missing flag inside execute raises a missing Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Text](t"count").require() yet Exit.Ok)

          try invoke(app)() yet t"returned" catch case error: Flag.Error =>
            if error.reason == Flag.Error.Reason.Missing then t"raised" else t"other"
        . check(_ == t"raised")

        class Wait(val text: Text)

        given Wait is Interpretable:
          override def placeholder: Optional[Text] = t"seconds"

          def interpret(arguments: List[Argument]): Optional[Wait] = arguments match
            case argument :: _ => Wait(argument())
            case _             => Unset

        val requiredTree: Help =
          helpTree
           (t"reqtool",
            summon[Environment],
            summon[WorkingDirectory],
            summon[Stdio],
            Login(t"tester", Unset)):
            Flag[Text](t"home", description = t"the home directory").require()
            Flag[Wait](t"wait", description = t"how long to wait").validate()
            execute(Exit.Ok)

        test(m"Required flags are marked in the help tree"):
          requiredTree.parameters.filter(_.name == t"--home").map(_.required)
        . check(_ == List(true))

        test(m"Required flags are annotated in rendered help"):
          summon[Help is Printable].print(requiredTree, stdios.muteStdio.termcap)
        . check(_.contains(t"the home directory (required)"))

        test(m"A validated flag's operand placeholder is taken from its Interpretable"):
          requiredTree.parameters.filter(_.name == t"--wait").map(_.operand)
        . check(_ == List(t"seconds"))

        test(m"A validated flag is marked required in the help tree"):
          requiredTree.parameters.filter(_.name == t"--wait").map(_.required)
        . check(_ == List(true))

        test(m"A validated flag with a well-formed value yields it inside execute"):
          def app(using cli: Cli): Execution =
            val count: Requisite[Int] = Flag[Int](t"count").validate()
            execute(if count() == 42 then Exit.Ok else Exit.Fail(1))

          invoke(app)(t"--count", t"42")(0)
        . check(_ == Exit.Ok)

        test(m"A validated flag's decoded value is visible in the pure section"):
          def app(using cli: Cli): Execution =
            val count = Flag[Int](t"count").validate()
            if count.value == 42 then execute(Exit.Ok) else execute(Exit.Fail(1))

          invoke(app)(t"--count", t"42")(0)
        . check(_ == Exit.Ok)

        test(m"A malformed value precludes execution with a usage error"):
          def app(using cli: Cli): Execution =
            Flag[Int](t"count").validate()
            execute(Exit.Ok)

          invoke(app)(t"--count", t"4x")(0)
        . check(_ == Exit.Fail(2))

        test(m"A malformed value accrues a fault with the decoder's explanation"):
          def app(using cli: Cli): Execution =
            Flag[Int](t"count").validate()
            execute(Exit.Ok)

          invoke(app)(t"--count", t"4x")(1).faults.map(_(1))
        . check(_.head.let(_.contains(t"not a valid int")).or(false))

        test(m"A missing validated flag is accrued as missing, not as a fault"):
          def app(using cli: Cli): Execution =
            Flag[Int](t"count").validate()
            execute(Exit.Ok)

          val (exit, invocation) = invoke(app)()
          (exit, invocation.missingRequisites.map(_.name), invocation.faults)
        . check(_ == (Exit.Fail(2), List(t"count"), List()))

        test(m"Validating a well-formed flag inside execute yields the value directly"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Int = Flag[Int](t"count").validate()
              if count == 42 then Exit.Ok else Exit.Fail(1)

          invoke(app)(t"--count", t"42")(0)
        . check(_ == Exit.Ok)

        test(m"Validating a malformed flag inside execute raises an invalid Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Int](t"count").validate() yet Exit.Ok)

          try invoke(app)(t"--count", t"4x") yet t"returned"
          catch case error: Flag.Error =>
            error.reason match
              case Flag.Error.Reason.Invalid(_) => t"raised"
              case _                           => t"other"
        . check(_ == t"raised")

        test(m"Validating a missing flag inside execute raises a missing Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Int](t"count").validate() yet Exit.Ok)

          try invoke(app)() yet t"returned"
          catch case error: Flag.Error =>
            if error.reason == Flag.Error.Reason.Missing then t"raised" else t"other"
        . check(_ == t"raised")

      suite(m"Pathname operand completion"):
        import pathInterfaces.pathOnLinux
        import interpreters.posixInterpreter
        import stdios.muteStdio

        // A directory of known content, used as the working directory below so that
        // `Pathname.complete`'s listings are deterministic.
        val fixture: Path on Linux = unsafely:
          val dir: Path on Linux =
            temporaryDirectory[Path on Linux]/t"exoskeleton-operand-${Uuid()(using capricious.Random.global)}"

          dir.create[Directory]()
          (dir/t"one.txt").create[File]()
          (dir/t"two.txt").create[File]()
          (dir/t"src").create[Directory]()
          (dir/t"src"/t"inner.txt").create[File]()
          dir

        given WorkingDirectory = () => fixture.encode

        test(m"An empty operand lists the working directory's visible entries"):
          Pathname.complete(t"", Prim).map(_.core).sort
        . check(_ == List(t"one.txt", t"src/", t"two.txt"))

        test(m"A partial name narrows the candidates"):
          Pathname.complete(t"on", Prim).map(_.core)
        . check(_ == List(t"one.txt"))

        test(m"A directory operand descends into the directory"):
          Pathname.complete(t"src/", Prim).map { s => t"${s.prefix}${s.core}" }
        . check(_ == List(t"src/inner.txt"))

        test(m"The pathname Discoverable offers the extractor's candidates for a flag operand"):
          pathnameDiscoverable.discover(t"src/", Prim).map(_.core)
        . check(_ == List(t"inner.txt"))

        test(m"A flag operand's partial text reaches its Discoverable"):
          val args = Cli.arguments(List(t"--hue", t"re"), 1, 2)

          val completion =
            Completion
              (args,
               args,
               summon[Environment],
               summon[WorkingDirectory],
               Shell.Zsh,
               1,
               2,
               summon[Stdio],
               t"",
               Prim,
               Login(t"tester", Unset))

          given Text is Discoverable = (operand, _) => List(Suggestion(t"[$operand]"))

          def app(using cli: Cli): Unit = Flag[Text](t"hue")() yet ()
          app(using completion)
          completion.cursorSuggestions.map(_.core)
        . check(_ == List(t"[re]"))

      // Completions constructed in-process, so the focus and the candidates offered for it can
      // be inspected directly rather than through a shell.
      suite(m"Completion focus and flag fallback"):
        import interpreters.posixInterpreter
        import stdios.muteStdio

        def completing(shell: Shell, texts: List[Text], focus: Int, position: Optional[Int])
          ( app: Cli ?=> Unit )
        :   Completion =

          val args = Cli.arguments(texts, focus, position)

          val completion =
            Completion
              ( args,
                args,
                summon[Environment],
                summon[WorkingDirectory],
                shell,
                focus,
                position,
                summon[Stdio],
                t"",
                Prim,
                Login(t"tester", Unset) )

          app(using completion)
          completion

        // An application which tries its subcommands before it reads its flags: the shape that
        // used to hide the flag list behind the subcommand names for a word typed as a flag
        // (#2035).
        val Run = Subcommand(t"run", t"run it")

        def tool(using cli: Cli): Unit = cli.arguments match
          case Run() :: _ => ()
          case _          => Flag[Text](t"verbose")() yet Flag[Text](t"version")() yet ()

        test(m"A word typed as a flag falls back to the flag list past subcommand candidates"):
          completing(Shell.Bash, List(t"--ver"), 0, Unset)(tool).serialize.sort
        . check(_ == List(t"--verbose", t"--version"))

        test(m"A word not typed as a flag still offers the subcommand candidates"):
          completing(Shell.Bash, List(t"r"), 0, Unset)(tool).serialize
        . check(_ == List(t"run"))

        // Two value-taking flags: the operand under the cursor must reach the Discoverable of
        // the flag it belongs to, wherever that flag stands on the line (#1964).
        given Text is Discoverable = (operand, _) => List(Suggestion(t"[$operand]"))

        def suites(using cli: Cli): Unit = Flag[Text](t"suite")() yet Flag[Text]('c')() yet ()

        test(m"A flag's operand completes when another flag follows it"):
          completing(Shell.Zsh, List(t"list", t"--suite", t"su", t"-c", t"x"), 2, 2)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"[su]"))

        test(m"A --flag=operand spelling completes when another flag follows it"):
          completing(Shell.Zsh, List(t"list", t"--suite=su", t"-c", t"x"), 1, 10)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"[su]"))

        test(m"A flag's operand completes when the flag is last"):
          completing(Shell.Zsh, List(t"list", t"-c", t"x", t"--suite", t"su"), 4, 2)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"[su]"))

        test(m"A flag's operand completes without a cursor position, as bash reports it"):
          completing(Shell.Bash, List(t"list", t"--suite", t"su", t"-c", t"x"), 2, Unset)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"[su]"))

        // A command which reads a switch and a flag, and offers the names of what it runs for
        // each of its operands: the words which are neither a flag nor a flag's value (#2955).
        def running(using cli: Cli): Unit =
          Switch(t"fail-fast")() yet Flag[Text](t"suite")() yet ()
          cli.arguments.operands.each(_.suggest(List(Suggestion(t"Suite.test"))))

        test(m"A word after a switch is completed as an operand"):
          completing(Shell.Bash, List(t"--fail-fast", t"Sui"), 1, Unset)(running).serialize
        . check(_ == List(t"Suite.test"))

        test(m"A word after a flag's value is completed as an operand"):
          completing(Shell.Bash, List(t"--suite", t"su", t"Sui"), 2, Unset)(running).serialize
        . check(_ == List(t"Suite.test"))

        test(m"A flag's value is not completed as an operand"):
          completing(Shell.Zsh, List(t"--suite", t"Sui"), 1, 3)(running)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"[Sui]"))

        // Every word a variadic flag takes is one of its values, and is completed as one.
        given List[Text] is Discoverable = (operand, _) => List(Suggestion(t"<$operand>"))

        def gathering(using cli: Cli): Unit =
          Flag[List[Text]](t"files", variadic = true)() yet ()

        test(m"A variadic flag completes a value which is not its first"):
          completing(Shell.Zsh, List(t"--files", t"a", t"b"), 2, 1)(gathering)
          . cursorSuggestions.map(_.core)
        . check(_ == List(t"<b>"))

        // A subcommand which is accepted but not suggested, as an `upgrade` is until there is
        // something to upgrade to.
        val Secret = Subcommand(t"secret", t"kept quiet", hidden = true)

        def hiding(using cli: Cli): Unit = cli.arguments match
          case Run() :: _    => ()
          case Secret() :: _ => ()
          case _             => Flag[Text](t"verbose")() yet ()

        test(m"A hidden subcommand is omitted from bash completions"):
          completing(Shell.Bash, List(t""), 0, Unset)(hiding).serialize
        . check(_ == List(t"run"))

        test(m"A hidden subcommand is omitted from fish completions"):
          completing(Shell.Fish, List(t""), 0, Unset)(hiding).serialize
        . check(_ == List(t"run\trun it"))

        test(m"A hidden subcommand is omitted from PowerShell completions"):
          completing(Shell.Powershell, List(t""), 0, Unset)(hiding).serialize
        . check(_ == List(t"run\trun it"))

        test(m"A hidden subcommand is offered to zsh only to match, not to list"):
          completing(Shell.Zsh, List(t""), 0, 0)(hiding).serialize
          . filter(_.contains(t"secret"))
          . map(_.cut(t"\u0000").has(t"-n"))
        . check(_ == List(true))

        test(m"A hidden subcommand is not completed from a typed prefix in bash"):
          completing(Shell.Bash, List(t"sec"), 0, Unset)(hiding).serialize
        . check(_ == Nil)

        // Where every candidate is hidden, the flags are what is left to offer.
        def hidden(using cli: Cli): Unit = cli.arguments match
          case Secret() :: _ => ()
          case _             => Flag[Text](t"verbose")() yet ()

        test(m"Flags are offered where every subcommand candidate is hidden"):
          completing(Shell.Bash, List(t""), 0, Unset)(hidden).serialize
        . check(_ == List(t"--verbose"))

