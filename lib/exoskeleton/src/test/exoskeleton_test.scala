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
given testEnvironment: Environment = Enclave.environment(Workspace.xek)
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
object CannotConnect extends Status(1, "the server could not be reached")
object BadConfig extends Status(2, "the configuration file was invalid")

object Tests extends Suite("cli", m"Exoskeleton Tests") uses soundness.threads:
  def run(): Unit =
    supervise:
      val greeting: Text = "hello"
      Enclave("abcd").dispatch:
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
                  given Hue is Discoverable = (_, _) => List(Suggestion("red"), Suggestion("green"), Suggestion("blue"))
                  given Hue is Interpretable =
                    case argument :: Nil => Hue(argument())
                    case _               => Hue("unknown")

                  Flag[Hue]("colors", repeatable = true, aliases = List('c'), description = "multiple reds, greens or blues")()
                  execute(Exit.Ok)

                case Distribution() :: distribution =>
                  distribution match
                    case RedHat() :: _ =>
                      Flag("one", description = "there is only one")()
                      execute(Exit.Ok)
                    case Ubuntu() :: _ =>
                      Flag("one", description = "the first one")()
                      Flag("two", description = "the second one")()
                      execute(Exit.Ok)
                    case Gentoo() :: _ =>
                      given Hue is Discoverable = (_, _) => List(Suggestion("red"), Suggestion("green"), Suggestion("blue"))
                      given Hue is Interpretable =
                        case argument :: Nil => Hue(argument())
                        case _               => Hue("unknown")

                      Flag[Hue]("color", aliases = List('f'), description = "red, green or blue")()
                      execute(Exit.Ok)

                    case _             => execute(Exit.Ok)

                case Tree() :: _ =>
                  given Segment is Discoverable = (_, _) => List(Suggestion("src/", incomplete = true))
                  given Segment is Interpretable =
                    case argument :: Nil => Segment(argument())
                    case _               => Segment("")

                  given Node is Discoverable = (_, _) => List(Suggestion("key.", incomplete = true))
                  given Node is Interpretable =
                    case argument :: Nil => Node(argument())
                    case _               => Node("")

                  Flag[Segment]("at", description = "path segment")()
                  Flag[Node]("node", description = "node prefix")()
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

            "finished"
          }

      . sandbox:
          // Warmup runs to avoid timing issues in CI. A missing shell binary on the host
          // should not abort the suite — individual tests will surface a `Pane.Error`.
          safely(Bash.pane()(Pane.completions("")))
          safely(Zsh.pane()(Pane.completions("")))
          safely(Fish.pane(width = 120)(Pane.completions("")))
          safely(Powershell.pane()(Pane.completions("")))

          test(m"Test subcommands on bash"):
            Bash.pane()(Pane.completions(""))
          . check(_ == "alpha         beta          distribution")

          test(m"Test subcommands on zsh"):
            Zsh.pane()(Pane.completions(""))
          . check(_ == "alpha          -- a command to run\nbeta           -- another command to run\ndistribution   -- a different command to run")

          test(m"Test subcommands on fish"):
            Fish.pane(width = 120)(Pane.completions(""))
          . check(_ == "alpha  (a command to run)  beta  (another command to run)  distribution  (a different command to run)")

          test(m"Test subcommands with spaces on bash"):
            Bash.pane()(Pane.completions("distribution "))
          . check(_ == "gentoo   red hat  ubuntu")

          test(m"Test subcommands with spaces on zsh"):
            Zsh.pane()(Pane.completions("distribution "))
          . check(_ == "gentoo    -- Gentoo Linux\nred hat   -- Red Hat Linux\nubuntu    -- Ubuntu")

          test(m"Test subcommands with spaces on fish"):
            Fish.pane(width = 120)(Pane.completions("distribution "))
          . check(_ == "gentoo  (Gentoo Linux)  red hat  (Red Hat Linux)  ubuntu  (Ubuntu)")

          test(m"Test subcommands on powershell"):
            Powershell.pane()(Pane.completions(""))
          . check(_ == "alpha  (a command to run)  beta  (another command to run)  distribution  (a different command to run)")

          test(m"Test subcommands with spaces on powershell"):
            Powershell.pane()(Pane.completions("distribution "))
          . check(_ == "gentoo  (Gentoo Linux)  red hat  (Red Hat Linux)  ubuntu  (Ubuntu)")

          test(m"Test flags on bash"):
            Bash.pane()(Pane.completions("distribution ubuntu "))
          . check(_ == "--one  --two")

          test(m"Test flags on fish"):
            Fish.pane(width = 120)(Pane.completions("distribution ubuntu "))
          . check(_ == "--one  (the first one)  --two  (the second one)")

          test(m"Test flags on powershell"):
            Powershell.pane()(Pane.completions("distribution ubuntu "))
          . check(_ == "--one  (the first one)  --two  (the second one)")

          test(m"Autocomplete progress for flag in Fish"):
            Fish.pane(width = 120)(Pane.progress("distribution ubuntu "))
          . check(_ == "distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Bash"):
            Bash.pane()(Pane.progress("distribution ubuntu "))
          . check(_ == "distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Zsh"):
            Zsh.pane()(Pane.progress("distribution ubuntu "))
          . check(_ == "distribution ubuntu --^")

          test(m"Autocomplete progress for flag in Powershell"):
            Powershell.pane()(Pane.progress("distribution ubuntu "))
          . check(_ == "distribution ubuntu --^")

          test(m"Test flags on zsh"):
            Zsh.pane()(Pane.completions("distribution ubuntu --"))
          . check(_ == "--one   -- the first one\n--two   -- the second one")

          test(m"Test capture 1"):
            summon[Enclave.Tool].completions:
              Zsh.pane()(Pane.completions("distribution ubuntu "))

          . check()

          test(m"Test capture 2"):
            Zsh.pane()(Pane.completions("distribution "))

          . check()

          test(m"flag parameter on zsh"):
            Zsh.pane()(Pane.completions("distribution gentoo --color "))
          . check(_ == "blue   green  red")

          test(m"flag parameter on bash"):
            Bash.pane()(Pane.completions("distribution gentoo --color "))
          . check(_ == "blue   green  red")

          test(m"flag parameter on fish"):
            Fish.pane()(Pane.completions("distribution gentoo --color "))
          . check(_ == "blue  green  red")

          test(m"flag parameter on zsh is not repeatable"):
            Zsh.pane()(Pane.progress("distribution gentoo --color red "))
          . check(_ == "distribution gentoo --color red ^")

          test(m"flag parameter on bash is not repeatable"):
            Bash.pane()(Pane.progress("distribution gentoo --color red "))
          . check(_ == "distribution gentoo --color red ^")

          test(m"flag parameter on fish is not repeatable"):
            Fish.pane()(Pane.progress("distribution gentoo --color red "))
          . check(_ == "distribution gentoo --color red ^")

          test(m"repeatable flag parameter on zsh is repeatable"):
            Zsh.pane()(Pane.progress("gamma --colors red "))
          . check(_ == "gamma --colors red --colors ^")

          test(m"repeatable flag parameter on bash is repeatable"):
            Bash.pane()(Pane.progress("gamma --colors red "))
          . check(_ == "gamma --colors red -^")

          test(m"repeatable flag parameter on fish is repeatable"):
            Fish.pane()(Pane.progress("gamma --colors red "))
          . check(_ == "gamma --colors red -^")

          test(m"flag parameter with `=` on zsh"):
            Zsh.pane()(Pane.completions("distribution gentoo --color="))
          . check(_ == "blue   green  red")

          test(m"flag parameter with `=` on bash"):
            Bash.pane()(Pane.completions("distribution gentoo --color="))
          . check(_ == "blue   green  red")

          test(m"flag parameter with `=` on fish"):
            Fish.pane()(Pane.completions("distribution gentoo --color="))
          . check(_ == "--color=blue  --color=green  --color=red")

          test(m"completion of flag parameter with `=` on zsh"):
            Zsh.pane()(Pane.progress("distribution gentoo --color=b"))
          . check(_ == "distribution gentoo --color=blue ^")

          test(m"completion of flag parameter with `=` on bash"):
            Bash.pane()(Pane.progress("distribution gentoo --color=b"))
          . check(_ == "distribution gentoo --color=blue ^")

          test(m"completion of flag parameter with `=` on fish"):
            Fish.pane()(Pane.progress("distribution gentoo --color=b"))
          . check(_ == "distribution gentoo --color=blue ^")

          test(m"short flag options on zsh"):
            Zsh.pane()(Pane.progress("distribution gentoo -"))
          . check(_ == "distribution gentoo -f ^")

          test(m"short flag options on fish"):
            Fish.pane()(Pane.completions("distribution gentoo -"))
          . check(_ == "-f  --color  (red, green or blue)")

          test(m"short flag options on bash"):
            Bash.pane()(Pane.completions("distribution gentoo -"))
          . check(_ == "--color  -f")

          test(m"flag options on zsh"):
            Zsh.pane()(Pane.progress("distribution gentoo --"))
          . check(_ == "distribution gentoo --color ^")

          test(m"flag options on fish"):
            Fish.pane()(Pane.progress("distribution gentoo --"))
          . check(_ == "distribution gentoo --color ^")

          test(m"flag options on bash"):
            Bash.pane()(Pane.progress("distribution gentoo --"))
          . check(_ == "distribution gentoo --color ^")

          test(m"completion of short flag parameter on zsh"):
            Zsh.pane()(Pane.progress("distribution gentoo -fb"))
          . check(_ == "distribution gentoo -fblue ^")

          test(m"completion of short flag parameter on bash"):
            Bash.pane()(Pane.progress("distribution gentoo -fb"))
          . check(_ == "distribution gentoo -fblue ^")

          test(m"completion of short flag parameter on fish"):
            Fish.pane()(Pane.progress("distribution gentoo -fb"))
          . check(_ == "distribution gentoo -fblue ^")

          test(m"flag parameter on powershell"):
            Powershell.pane()(Pane.completions("distribution gentoo --color "))
          . check(_ == "red  green  blue")

          test(m"flag parameter on powershell is not repeatable"):
            Powershell.pane()(Pane.progress("distribution gentoo --color red "))
          . check(_ == "distribution gentoo --color red ^")

          test(m"repeatable flag parameter on powershell is repeatable"):
            Powershell.pane()(Pane.progress("gamma --colors red "))
          . check(_ == "gamma --colors red -^")

          test(m"flag parameter with `=` on powershell"):
            Powershell.pane()(Pane.completions("distribution gentoo --color="))
          . check(_ == "--color=red  --color=green  --color=blue")

          test(m"completion of flag parameter with `=` on powershell"):
            Powershell.pane()(Pane.progress("distribution gentoo --color=b"))
          . check(_ == "distribution gentoo --color=blue ^")

          test(m"short flag options on powershell"):
            Powershell.pane()(Pane.completions("distribution gentoo -"))
          . check(_ == "--color  (red, green or blue)  -f  (red, green or blue)")

          test(m"flag options on powershell"):
            Powershell.pane()(Pane.progress("distribution gentoo --"))
          . check(_ == "distribution gentoo --color ^")

          test(m"completion of short flag parameter on powershell"):
            Powershell.pane()(Pane.progress("distribution gentoo -fb"))
          . check(_ == "distribution gentoo -fblue ^")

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
            .check(_.contains("alpha"))

            test(m"completion with zsh args returns alpha"):
              sh"$tool '{completions}' zsh 2 0 /dev/null -- abcd ''".exec[Text]()
            .check(_.contains("alpha"))

            test(m"completion with fish args returns alpha"):
              sh"$tool '{completions}' fish 1 0 /dev/null -- abcd ''".exec[Text]()
            .check(_.contains("alpha"))

            // Regression check for #1086 / #1116: mid-word completion in fish. Position
            // arguments match what fish 4.6 actually sends: `count (commandline --tokenize
            // --cut-at-cursor)` returns 2 (fish cuts *before* the partial — the partial is
            // not counted) and `commandline -C -t` returns 1 (non-zero indicates mid-word).
            test(m"fish mid-word completion suggests focused subcommand"):
              sh"$tool '{completions}' fish 2 1 /dev/null -- abcd distribution g".exec[Text]()
            .check(_.contains("gentoo"))

            // #1086 rendered `Suggestion.incomplete` on fish as a trailing-space twin of
            // every candidate, forcing fish's LCP no-trailing-space behaviour; #1783 showed
            // the twin doubles the visible menu. Fish already inserts a `/`-terminated
            // candidate without a trailing space, so a slash-terminated candidate must
            // appear exactly once...
            test(m"fish slash-terminated incomplete suggestion is not duplicated"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd tree --at ".exec[Text]()
            . check(_.cut("\n").count(_.starts("src/")) == 1)

            // ...and the twin survives only where fish needs it: a sole incomplete
            // candidate with no slash of its own.
            test(m"fish sole non-slash incomplete suggestion keeps its LCP twin"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd tree --node ".exec[Text]()
            .check(_.cut("\n").count(_.starts("key.")) == 2)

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
              (dir/"one.txt").create[File]()
              (dir/"two.txt").create[File]()
              (dir/"src").create[Directory]()
              dir

            given WorkingDirectory = () => fixture.encode

            // Issue #1783: the fish/powershell branch renders `Suggestion.incomplete` as a
            // second candidate line with a trailing space, so every path entry shows twice
            // in the menu, and selecting the twin inserts a stray trailing space.
            test(m"fish lists a file candidate exactly once"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut("\n").count(_.starts("one.txt")) == 1)

            test(m"fish lists a directory candidate exactly once"):
              sh"$tool '{completions}' fish 3 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut("\n").count(_.starts("src/")) == 1)

            test(m"powershell lists a file candidate exactly once"):
              val line = "abcd files verify "
              sh"$tool '{completions}' powershell ${line.length} 0 '' -- $line".exec[Text]()
            . check(_.cut("\n").count(_.starts("one.txt")) == 1)

            // Issue #1783, `incomplete` too broad: `Pathname` marks every candidate that
            // differs from the argument as incomplete, so even plain files get zsh's
            // suffix-suppressing `compadd` twin; only directories should.
            test(m"zsh emits no suffix-suppressing twin for a plain file"):
              sh"$tool '{completions}' zsh 4 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut("\n").count(_.contains("one.txt")) == 1)

            test(m"zsh still emits the suffix-suppressing twin for a directory"):
              sh"$tool '{completions}' zsh 4 0 /dev/null -- abcd files verify ''".exec[Text]()
            . check(_.cut("\n").count(_.contains("src/")) == 2)

            // Issue #1782: `Pathname` discards the `prior` suggestions, so a subcommand and
            // a path matched against the same argument should offer the union, but the
            // extractor evaluated last erases the other's suggestions.
            test(m"subcommands and paths at one position combine on fish"):
              sh"$tool '{completions}' fish 2 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains("verify") && out.contains("one.txt") }

            test(m"subcommands and paths at one position combine on bash"):
              sh"$tool '{completions}' bash 2 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains("verify") && out.contains("one.txt") }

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
                val lines = output.cut("\n").filter(!_.nil)
                !lines.nil && lines.all(_.starts("~/"))

            test(m"subcommands and paths at one position combine on zsh"):
              sh"$tool '{completions}' zsh 3 0 /dev/null -- abcd files ''".exec[Text]()
            .assert { out => out.contains("verify") && out.contains("one.txt") }

            // Issue #1782, worst case: a partial word matching no file must still offer the
            // subcommand it matches, not an empty list.
            test(m"a partial word matching no file still offers the subcommand"):
              sh"$tool '{completions}' fish 2 3 /dev/null -- abcd files ver".exec[Text]()
            . check(_.contains("verify"))

            // Issue #1086 guard, end-to-end: a unique directory candidate must complete
            // progressively — inserted without a trailing space, not advancing to the next
            // argument.
            test(m"fish inserts a unique directory without advancing"):
              Fish.pane():
                Pane.enter(t"cd ${fixture.encode}")
                Pane.enter('\r')
                Pane.progress("files verify sr")
            .check(_ == "files verify src/^")

            test(m"fish menu shows each path entry once"):
              Fish.pane(width = 120):
                Pane.enter(t"cd ${fixture.encode}")
                Pane.enter('\r')
                Pane.completions("files verify ")
            .check { out => out.cut("one.txt").size == 2 && out.cut("src/").size == 2 }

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
                List("", "distribution ", "distribution gentoo -").each: keys =>
                  // Both screens when they differ, so that a failure shows what each showed.
                  val name = Universal.toString(shell)

                  test(m"$name renders the completions of $keys as tmux does"):
                    val pane = shell.pane(width = 120)(screen(keys))
                    val tmux = shell.tmux(width = 120)(screen(keys))
                    if pane == tmux then "" else t"pane:\n$pane\ntmux:\n$tmux"
                  . check(_ == "")

      object HelpApp:
        import interpreters.posixInterpreter
        import stdios.muteStdio

        val admin = CommandGroup("Admin commands", "Commands for user administration.")

        class Delay(text: Text)

        given Delay is Interpretable:
          override def placeholder: Optional[Text] = "seconds"

          def interpret(arguments: List[Argument]): Optional[Delay] = arguments match
            case argument :: _ => Delay(argument())
            case _             => Unset

        val Alpha = Subcommand("alpha", e"a command to run")
        val Beta = Subcommand("beta", e"another command to run")
        val Gamma = Subcommand("gamma", e"a hidden command", hidden = true)
        val Distribution = Subcommand("distribution", e"a different command to run")
        val Ubuntu = Subcommand("ubuntu", e"Ubuntu")
        val RedHat = Subcommand("red hat", e"Red Hat Linux")
        val UserAdd = Subcommand("useradd", e"add a user account", group = admin)
        val UserDel = Subcommand("userdel", e"remove a user account", group = admin)

        def app(using cli: Cli): Execution =
          Flag("verbose", description = "verbose output")()

          arguments match
            case Alpha() :: _ => execute(Exit.Ok)
            case Beta() :: rest => execute(if rest == Nil then CannotConnect else Exit.Fail(3))
            case Gamma() :: _ => execute(Exit.Ok)

            case Distribution() :: rest => rest match
              case Ubuntu() :: _ =>
                Flag("one", description = "the first one")()
                Flag("two", description = "the second one")()
                execute(Exit.Ok)

              case RedHat() :: _ =>
                Flag("only", description = "there is only one")()
                execute(Exit.Ok)

              case _ => execute(Exit.Ok)

            case UserAdd() :: _ =>
              Flag("home", description = "specify the home directory")()
              Flag("groups", repeatable = true, description = "add the user to a group")()
              Flag("force", description = "do not ask for confirmation")()

              // Read outside the `execute` block, so a help-tree probe observes it.
              val config = cli.environment.variable("MYTOOL_CONFIG")

              execute:
                if config.absent then CannotConnect else BadConfig

            case UserDel() :: _ =>
              Flag("force", description = "do not ask for confirmation")()
              Flag[Delay]("wait", description = "delay the deletion")()
              cli.environment.variable("MYTOOL_HOME")
              execute(CannotConnect)

            case _ => execute(Exit.Fail(1))

        lazy val tree: Help =
          helpTree
           ("mytool",
            summon[Environment],
            summon[WorkingDirectory],
            summon[Stdio],
            Login("tester", Unset))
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
               Login("tester", Unset))

          app(using invocation)
          invocation

      test(m"Messages logged from several threads at once are all awaited"):
        Cli.prepare()

        val clients: List[Thread] = (0 until 8).to(List).map: index =>
          val runnable: Runnable = () => (0 until 500).each { _ => Cli.log("Enter Puck") }
          Thread(runnable).tap(_.start())

        clients.each(_.join())
        Cli.done()
        supervise(Cli.await()).size
      . check(_ == 4000)

      test(m"Help root lists visible subcommands"):
        HelpApp.tree.subcommands.map(_.command)
      . check(_ == List("alpha", "beta", "distribution", "useradd", "userdel"))

      test(m"Flags checked before subcommand dispatch are global root parameters"):
        HelpApp.tree.parameters
      . check(_ == List(Help.Param("--verbose", Nil, "verbose output", false, true, "value")))

      test(m"Operand placeholders are derived from the operand type"):
        HelpApp.tree.subcommands
         .filter(_.command == "userdel").bind(_.parameters)
         .filter(_.name == "--wait").map(_.operand)
      . check(_ == List("seconds"))

      test(m"Global flags are not repeated in subcommand nodes"):
        HelpApp.tree.subcommands.bind(_.parameters).map(_.name).has("--verbose")
      . check(_ == false)

      test(m"Subcommands carry their command group"):
        HelpApp.tree.subcommands.filter(_.command == "useradd").map(_.group)
      . check(_ == List(HelpApp.admin))

      test(m"Help excludes hidden subcommands"):
        HelpApp.tree.subcommands.map(_.command).has("gamma")
      . check(_ == false)

      test(m"Help descends into nested subcommands"):
        HelpApp.tree.subcommands.filter(_.command == "distribution").bind: distribution =>
          distribution.subcommands.map(_.command)
      . check(_ == List("red hat", "ubuntu"))

      test(m"Help captures a leaf subcommand's flags"):
        HelpApp.tree.subcommands
         .filter(_.command == "distribution").bind(_.subcommands)
         .filter(_.command == "ubuntu").bind(_.parameters.map(_.name))
      . check(_ == List("--one", "--two"))

      test(m"Statuses a subcommand can return are discovered from its execute block"):
        HelpApp.tree.subcommands.filter(_.command == "useradd").bind(_.statuses).map(_.code)
         .order(identity)
      . check(_ == List(1, 2))

      test(m"A single status is discovered without widening to Status"):
        HelpApp.tree.subcommands.filter(_.command == "userdel").bind(_.statuses).map(_.code)
      . check(_ == List(1))

      test(m"A status unioned with a plain Exit is discovered, and the Exit is skipped"):
        HelpApp.tree.subcommands.filter(_.command == "beta").bind(_.statuses).map(_.code)
      . check(_ == List(1))

      test(m"A command returning a plain Exit contributes no statuses"):
        HelpApp.tree.subcommands.filter(_.command == "alpha").bind(_.statuses)
      . check(_ == Nil)

      test(m"Status descriptions are carried through to the help tree"):
        HelpApp.tree.subcommands.filter(_.command == "userdel").bind(_.statuses)
         .map(_.description)
      . check(_ == List("the server could not be reached"))

      test(m"Environment variables read before execute are discovered"):
        HelpApp.tree.subcommands.filter(_.command == "useradd").bind(_.variables)
      . check(_.has("MYTOOL_CONFIG"))

      test(m"Environment variables are attributed to the command that reads them"):
        HelpApp.tree.subcommands.filter(_.command == "alpha").bind(_.variables)
      . check(_ == Nil)

      test(m"Help renders as Printable text mentioning a subcommand"):
        summon[Help is Printable].print(HelpApp.tree, stdios.muteStdio.termcap)
      . check(_.contains("alpha"))

      test(m"Help wraps descriptions at the terminal width, aligned to the description column"):
        val narrow: Termcap = new Termcap:
          def ansi: Boolean = false
          def color: ColorDepth = ColorDepth.NoColor
          override def width: Int = 45

        summon[Help is Printable].print(HelpApp.tree, narrow).cut("\n")
      .assert: lines =>
        lines.has("    --force <value>      do not ask for")
          && lines.has("                         confirmation")

      test(m"Help renders in aligned man-page style"):
        summon[Help is Printable].print(HelpApp.tree, stdios.muteStdio.termcap)
      .assert:
        _.cut("\n") == List
              ("Usage: mytool [--verbose <value>] <command> [options]",
               "",
               "Global options:",
               "  --verbose <value>      verbose output",
               "",
               "Commands:",
               "  alpha                  a command to run",
               "  beta                   another command to run",
               "",
               "  distribution           a different command to run",
               "",
               "    red hat              Red Hat Linux",
               "      --only <value>     there is only one",
               "",
               "    ubuntu               Ubuntu",
               "      --one <value>      the first one",
               "      --two <value>      the second one",
               "",
               "Admin commands:",
               "  Commands for user administration.",
               "",
               "  useradd                add a user account",
               "    --home <value>       specify the home directory",
               "    --groups <value>...  add the user to a group",
               "",
               "  userdel                remove a user account",
               "    --wait <seconds>     delay the deletion",
               "",
               "  Common options:",
               "    --force <value>      do not ask for confirmation",
               "",
               "Exit statuses:",
               "  1                      the server could not be reached",
               "  2                      the configuration file was invalid")

      test(m"A matched subcommand is recorded on the invocation"):
        HelpApp.invoke("useradd", "--home", "/home/x").matches
      . check(_ == List("useradd"))

      test(m"Nested matched subcommands are recorded in order"):
        HelpApp.invoke("distribution", "ubuntu").matches
      . check(_ == List("distribution", "ubuntu"))

      test(m"A hidden subcommand still matches when typed"):
        HelpApp.invoke("gamma").matches
      . check(_ == List("gamma"))

      test(m"An unrecognized subcommand records no matches"):
        HelpApp.invoke("bogus").matches
      . check(_ == Nil)

      test(m"An empty invocation records no matches"):
        HelpApp.invoke().matches
      . check(_ == Nil)

      test(m"A local view selects the subtree for a matched prefix"):
        HelpApp.tree.local(List("useradd")).let(_.command)
      . check(_ == "mytool useradd")

      test(m"A local view carries ancestor flags as global options"):
        HelpApp.tree.local(List("useradd")).let(_.parameters.filter(_.global).map(_.name))
         .or(Nil)
      . check(_ == List("--verbose"))

      test(m"A local view keeps the subcommand's own flags local"):
        HelpApp.tree.local(List("useradd"))
         .let(_.parameters.filter(!_.global).map(_.name).sort).or(Nil)
      . check(_ == List("--force", "--groups", "--home"))

      test(m"A nested local view joins the full command path"):
        HelpApp.tree.local(List("distribution", "ubuntu")).let(_.command)
      . check(_ == "mytool distribution ubuntu")

      test(m"A local view of an unknown path is unset"):
        HelpApp.tree.local(List("bogus"))
      . check(_ == Unset)

      test(m"A local view of the empty path is the whole tree"):
        HelpApp.tree.local(Nil)
      . check(_ == HelpApp.tree)

      test(m"An invocation's matched prefix selects its local help"):
        HelpApp.tree.local(HelpApp.invoke("useradd", "extra").matches).let(_.command)
      . check(_ == "mytool useradd")

      test(m"Local help for a leaf renders its section with ancestor globals"):
        HelpApp.tree.local(List("useradd")).let: local =>
          summon[Help is Printable].print(local, stdios.muteStdio.termcap).cut("\n"): List[Text]
        . or(Nil)
      .assert:
        _ == List
              ("Usage: mytool useradd [--verbose <value>] [options]",
               "",
               "add a user account",
               "",
               "Global options:",
               "  --verbose <value>    verbose output",
               "",
               "Options:",
               "  --home <value>       specify the home directory",
               "  --groups <value>...  add the user to a group",
               "  --force <value>      do not ask for confirmation",
               "",
               "Exit statuses:",
               "  1                    the server could not be reached",
               "  2                    the configuration file was invalid")

      test(m"Local help for a non-leaf renders its subcommands"):
        HelpApp.tree.local(List("distribution")).let: local =>
          summon[Help is Printable].print(local, stdios.muteStdio.termcap).cut("\n"): List[Text]
        . or(Nil)
      .assert:
        _ == List
              ("Usage: mytool distribution [--verbose <value>] <command> [options]",
               "",
               "a different command to run",
               "",
               "Global options:",
               "  --verbose <value>  verbose output",
               "",
               "Commands:",
               "  red hat            Red Hat Linux",
               "    --only <value>   there is only one",
               "",
               "  ubuntu             Ubuntu",
               "    --one <value>    the first one",
               "    --two <value>    the second one")

      // Clustered short flags (#1888). The `Interpreter` that completion consults is resolved
      // where the `Cli` is built, not per subcommand, so exercising clustering needs an
      // application of its own. Three single-character flags, so typing `-ab` leaves exactly
      // `-c` to offer.
      Enclave("clstr").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixClusteringInterpreter

            cli:
              Flag('a', description = "the first flag")()
              Flag('b', description = "the second flag")()
              Flag('c', description = "the third flag")()
              execute(Exit.Ok)

            "finished"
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
              . cut("\n").filter(_.length > 0)
              . map(_.cut("\u0000")).to[List]

            def adjacent(line: List[Text], first: Text, second: Text): Boolean =
              line.stdlib.sliding(2).exists: pair =>
                pair.headOption == Some(first) && pair.lastOption == Some(second)

            // `compadd -p <prefix>` is zsh's *hidden* prefix: inserted, but neither displayed
            // nor matched against, so the word grows by the single new character.
            test(m"zsh takes the typed cluster as a hidden prefix"):
              zsh("-ab").exists(adjacent(_, "-p", "-ab"))
            . check(_ == true)

            test(m"zsh inserts only the character being added"):
              zsh("-ab").exists(adjacent(_, "--", "c"))
            . check(_ == true)

            // The menu still names the flag, rather than showing the bare letter.
            test(m"zsh names the flag in full in the menu"):
              zsh("-ab").head.let(_.head).or("").starts("-c ")
            . check(_ == true)

            test(m"zsh offers a no-trailing-space variant, so the cluster can grow"):
              zsh("-ab").exists(adjacent(_, "-S", ""))
            . check(_ == true)

            // Fish and bash insert whole words, so the candidate is the extended cluster. Both
            // shells index the current word without counting the command (`1` here), unlike
            // zsh's `CURRENT`; a `2` would put the cursor on a new, empty word after `-ab`,
            // which is not an extension of the cluster (#1964).
            test(m"fish offers the extended cluster"):
              sh"$tool '{completions}' fish 1 3 /dev/null -- clstr -ab".exec[Text]()
              . cut("\n").map(_.cut("\t").head)
            . check(_.has("-abc"))

            test(m"bash offers the extended cluster"):
              sh"$tool '{completions}' bash 1 3 /dev/null -- clstr -ab".exec[Text]()
              . cut("\n")
            . check(_.has("-abc"))

            // A two-character argument is not a cluster: the interpreter only expands beyond
            // two characters, so `-a` still completes as an ordinary short flag.
            test(m"a two-character flag is completed without a prefix"):
              zsh("-a").exists(adjacent(_, "-p", "-a"))
            . check(_ == false)

      suite(m"Manpage tests"):
        val manual = Manpages.Manual
          ( version  = v"1.2.3",
            authors  = List("Jon Pretty"),
            examples = List(Manpages.Manual.Example("Run the tool", "demo --verbose")),
            seeAlso  = List(Manpages.Manual.Reference("bash")),
            homepage = url"https://soundness.dev/" )

        val leafHelp = Help
          ( "demo",
            "a demonstration tool",
            List(Help.Param("--verbose", List("-v"), "print more detail", false, false,
                "value")),
            Nil )

        test(m"A leaf command renders as a complete manpage"):
          leafHelp.roff(using manual).serialize.cut("\n")
        . check(_ == List
                       (".TH \"DEMO\" \"1\" \"\" \"demo 1.2.3\" \"User Commands\"",
                        ".SH \"NAME\"",
                        "demo \\- a demonstration tool",
                        ".SH \"SYNOPSIS\"",
                        "\\fBdemo\\fP [\\-\\-verbose <value>]",
                        ".SH \"DESCRIPTION\"",
                        "a demonstration tool",
                        ".SH \"OPTIONS\"",
                        ".TP",
                        "\\fB\\-\\-verbose, \\-v <value>\\fP",
                        "print more detail",
                        ".SH \"EXAMPLES\"",
                        "Run the tool",
                        ".EX",
                        "demo \\-\\-verbose",
                        ".EE",
                        ".SH \"AUTHORS\"",
                        "Jon Pretty",
                        ".SH \"SEE ALSO\"",
                        "\\fBbash\\fP(1)",
                        ".P",
                        "Homepage: https://soundness.dev/",
                        ""))

        test(m"The discovered help tree renders global options and grouped commands"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(".TH \"MYTOOL\" \"1\" \"\" \"\" \"User Commands\"")
              && page.contains(".SH \"GLOBAL OPTIONS\"")
              && page.contains("\\fB\\-\\-verbose <value>\\fP")
              && page.contains(".SS \"Admin commands\"")
              && page.contains("\\fBuseradd\\fP")

        test(m"A hidden subcommand is omitted from the manual page"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            !page.contains("gamma") && !page.contains("a hidden command")

        test(m"Discovered statuses render as an EXIT STATUS section"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(".SH \"EXIT STATUS\"")
              && page.contains("\\fB1\\fP")
              && page.contains("the server could not be reached")

        test(m"Discovered environment variables render as an ENVIRONMENT section"):
          HelpApp.tree.roff.serialize
        . assert: page =>
            page.contains(".SH \"ENVIRONMENT\"")
              && page.contains("\\fBMYTOOL_CONFIG\\fP")
              && page.contains("\\fBMYTOOL_HOME\\fP")

        test(m"A hand-written description overrides a discovered status's"):
          val overridden =
            Manpages.Manual
              ( exitStatuses = List(Manpages.Manual.ExitStatus(1, "could not reach the daemon")) )

          HelpApp.tree.roff(using overridden).serialize
        . check: page =>
            page.contains("could not reach the daemon")
              && !page.contains("the server could not be reached")

        test(m"A hand-written environment description is attached to a discovered variable"):
          val described =
            Manpages.Manual
              ( environment =
                  List(Manpages.Manual.EnvironmentVariable("MYTOOL_HOME", "the home dir")) )

          HelpApp.tree.roff(using described).serialize.cut("\n")
        . check(_.has("the home dir"))

        test(m"The manpage synopsis matches the help text usage line"):
          HelpApp.tree.roff.serialize.cut("\n")
        . check(_.has("\\fBmytool\\fP [\\-\\-verbose <value>] <command> [options]"))

        // The page lands where the environment *given* says — the invocation's, not the JVM's
        // (#2034) — so two installs under different environments land in different places.
        def installUnder(dataHome: Path on Linux): Optional[Text] =
          import errorDiagnostics.stackTracesDiagnostics
          given Environment = name => if name == "XDG_DATA_HOME" then dataHome.encode else Unset
          effectful(Manpages.install(leafHelp.roff(using manual))).pathname

        def freshDataHome(): Path on Linux =
          temporaryDirectory[Path on Linux]/t"exoskeleton-man-${Uuid()(using capricious.Random.global)}"

        test(m"Manpages.install follows the XDG_DATA_HOME of the given environment"):
          val first = freshDataHome()
          val second = freshDataHome()

          List(installUnder(first), installUnder(second)) ==
            List(first, second).map { dir => (dir/"man"/"man1"/"demo.1").encode }
        . check(_ == true)

      suite(m"Asking shells where completions live"):
        val marker = Completions.marker

        test(m"An answer is read from between its marker lines"):
          Completions.sections(t"noise\n$marker\n/a\n/b\n$marker\nc\n$marker\ntrailing\n")
        . assert(_ == List(List("/a", "/b"), List("c")))

        test(m"Output with no marker lines is no answer"):
          Completions.sections("noise\nmore noise\n")
        . assert(_ == Unset)

        test(m"A shell that does not answer in time is abandoned"):
          given Environment = _ => Unset
          val start = java.lang.System.nanoTime
          val query = Completions.ask(List("sleep", "30"))
          val answer = Completions.answer(query, start + 500_000_000L)
          (answer, java.lang.System.nanoTime - start < 10_000_000_000L)
        . assert(_ == (Unset, true))

        test(m"A shell is asked under the invocation's variables"):
          given Environment = name =>
            if name == "XDG_CONFIG_HOME" then "/elsewhere/config" else Unset

          val script = t"echo $marker; echo $$XDG_CONFIG_HOME; echo $marker"
          val query = Completions.ask(List("sh", "-c", script))
          Completions.answer(query, java.lang.System.nanoTime + 10_000_000_000L)
        . assert(_ == List(List("/elsewhere/config")))

      // A missing `Inspectable` is never a compile error — `derived` always succeeds and
      // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
      // only be held in place by asserting on the renderings themselves.
      suite(m"Native-rendering coverage"):
        test(m"exoskeleton's types inspect natively"):
          Inspectable.fallbacks
           ( Flag[Text]("count").inspect,
             Flag[Text]('c', aliases = List("count"), description = "how many").inspect )
        . check(_ == Nil)

        test(m"a flag inspects with the state which governs its parsing"):
          Flag[Text]("count", repeatable = true, aliases = List('c')).inspect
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
               Login("tester", Unset))

          (app(using invocation).exitStatus, invocation)

        test(m"An optional Int flag reads its operand purely"):
          def app(using cli: Cli): Execution =
            execute:
              val port: Optional[Int] = Flag[Optional[Int]]("port")()
              if port == 8080 then Exit.Ok else Exit.Fail(1)

          invoke(app)("--port", "8080")(0)
        . check(_ == Exit.Ok)

        test(m"A malformed optional Int flag is unset rather than an error"):
          def app(using cli: Cli): Execution =
            execute:
              val port: Optional[Int] = Flag[Optional[Int]]("port")()
              if port.absent then Exit.Ok else Exit.Fail(1)

          invoke(app)("--port", "80x")(0)
        . check(_ == Exit.Ok)

        test(m"A list flag reads every occurrence of a repeatable flag"):
          def app(using cli: Cli): Execution =
            execute:
              val tags: Optional[List[Text]] = Flag[List[Text]]("tag", repeatable = true)()
              if tags == List("a", "b") then Exit.Ok else Exit.Fail(1)

          invoke(app)("--tag", "a", "--tag", "b")(0)
        . check(_ == Exit.Ok)

        test(m"A list of optional Ints is unset if any operand is malformed"):
          def app(using cli: Cli): Execution =
            execute:
              val sizes: Optional[List[Optional[Int]]] =
                Flag[List[Optional[Int]]]("size", repeatable = true)()

              if sizes.absent then Exit.Ok else Exit.Fail(1)

          invoke(app)("--size", "1", "--size", "x")(0)
        . check(_ == Exit.Ok)

        test(m"A flag applied in the pure section yields a prospective handle"):
          def app(using cli: Cli): Execution =
            val count: Prospective[Text] = Flag[Text]("count")()
            execute(if count().let(_ == "4").or(false) then Exit.Ok else Exit.Fail(1))

          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"A prospective flag's presence is visible in the pure section"):
          def app(using cli: Cli): Execution =
            val count = Flag[Text]("count")()
            if count.present then execute(Exit.Ok) else execute(Exit.Fail(1))

          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        // Inside an `inline def`, `Flag#apply()` is not expanded when the body is typed, so
        // `.present` on its result resolves against the declared union type and answers `true`
        // for every handle (#2032). The plain `present` and `value` members read the flag
        // directly, so they are what inline code must use.
        inline def gated(using Cli): Execution =
          if Flag[Text]("count").present then execute(Exit.Ok) else execute(Exit.Fail(1))

        inline def reading(using Cli): Execution =
          execute(if Flag[Text]("count").value == "4" then Exit.Ok else Exit.Fail(1))

        test(m"Flag#present in an inline body is true when the flag is given"):
          def app(using cli: Cli): Execution = gated
          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"Flag#present in an inline body is false when the flag is absent"):
          def app(using cli: Cli): Execution = gated
          invoke(app)()(0)
        . check(_ == Exit.Fail(1))

        test(m"Flag#value in an inline body reads the operand inside execute"):
          def app(using cli: Cli): Execution = reading
          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"A flag applied inside execute resolves directly to an optional value"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Optional[Text] = Flag[Text]("count")()
              if count == "4" then Exit.Ok else Exit.Fail(1)

          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"A required flag which is present yields its value inside execute"):
          def app(using cli: Cli): Execution =
            val count: Requisite[Text] = Flag[Text]("count").require()
            execute(if count() == "4" then Exit.Ok else Exit.Fail(1))

          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"A missing required flag precludes execution with a usage error"):
          def app(using cli: Cli): Execution =
            Flag[Text]("count").require()
            execute(Exit.Ok)

          invoke(app)()(0)
        . check(_ == Exit.Fail(2))

        test(m"All missing required flags are accrued in order"):
          def app(using cli: Cli): Execution =
            Flag[Text]("alpha").require()
            Flag[Text]("beta").require()
            execute(Exit.Ok)

          invoke(app)()(1).missingRequisites.map(_.name)
        . check(_ == List("alpha", "beta"))

        test(m"Requiring a present flag inside execute yields the value directly"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Text = Flag[Text]("count").require()
              if count == "4" then Exit.Ok else Exit.Fail(1)

          invoke(app)("--count", "4")(0)
        . check(_ == Exit.Ok)

        test(m"Requiring a missing flag inside execute raises a missing Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Text]("count").require() yet Exit.Ok)

          try invoke(app)() yet "returned" catch case error: Flag.Error =>
            if error.reason == Flag.Error.Reason.Missing then "raised" else "other"
        . check(_ == "raised")

        class Wait(val text: Text)

        given Wait is Interpretable:
          override def placeholder: Optional[Text] = "seconds"

          def interpret(arguments: List[Argument]): Optional[Wait] = arguments match
            case argument :: _ => Wait(argument())
            case _             => Unset

        val requiredTree: Help =
          helpTree
           ("reqtool",
            summon[Environment],
            summon[WorkingDirectory],
            summon[Stdio],
            Login("tester", Unset)):
            Flag[Text]("home", description = "the home directory").require()
            Flag[Wait]("wait", description = "how long to wait").validate()
            execute(Exit.Ok)

        test(m"Required flags are marked in the help tree"):
          requiredTree.parameters.filter(_.name == "--home").map(_.required)
        . check(_ == List(true))

        test(m"Required flags are annotated in rendered help"):
          summon[Help is Printable].print(requiredTree, stdios.muteStdio.termcap)
        . check(_.contains("the home directory (required)"))

        test(m"A validated flag's operand placeholder is taken from its Interpretable"):
          requiredTree.parameters.filter(_.name == "--wait").map(_.operand)
        . check(_ == List("seconds"))

        test(m"A validated flag is marked required in the help tree"):
          requiredTree.parameters.filter(_.name == "--wait").map(_.required)
        . check(_ == List(true))

        test(m"A validated flag with a well-formed value yields it inside execute"):
          def app(using cli: Cli): Execution =
            val count: Requisite[Int] = Flag[Int]("count").validate()
            execute(if count() == 42 then Exit.Ok else Exit.Fail(1))

          invoke(app)("--count", "42")(0)
        . check(_ == Exit.Ok)

        test(m"A validated flag's decoded value is visible in the pure section"):
          def app(using cli: Cli): Execution =
            val count = Flag[Int]("count").validate()
            if count.value == 42 then execute(Exit.Ok) else execute(Exit.Fail(1))

          invoke(app)("--count", "42")(0)
        . check(_ == Exit.Ok)

        test(m"A malformed value precludes execution with a usage error"):
          def app(using cli: Cli): Execution =
            Flag[Int]("count").validate()
            execute(Exit.Ok)

          invoke(app)("--count", "4x")(0)
        . check(_ == Exit.Fail(2))

        test(m"A malformed value accrues a fault with the decoder's explanation"):
          def app(using cli: Cli): Execution =
            Flag[Int]("count").validate()
            execute(Exit.Ok)

          invoke(app)("--count", "4x")(1).faults.map(_(1))
        . check(_.head.let(_.contains("not a valid int")).or(false))

        test(m"A missing validated flag is accrued as missing, not as a fault"):
          def app(using cli: Cli): Execution =
            Flag[Int]("count").validate()
            execute(Exit.Ok)

          val (exit, invocation) = invoke(app)()
          (exit, invocation.missingRequisites.map(_.name), invocation.faults)
        . check(_ == (Exit.Fail(2), List("count"), List()))

        test(m"Validating a well-formed flag inside execute yields the value directly"):
          def app(using cli: Cli): Execution =
            execute:
              val count: Int = Flag[Int]("count").validate()
              if count == 42 then Exit.Ok else Exit.Fail(1)

          invoke(app)("--count", "42")(0)
        . check(_ == Exit.Ok)

        test(m"Validating a malformed flag inside execute raises an invalid Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Int]("count").validate() yet Exit.Ok)

          try invoke(app)("--count", "4x") yet "returned"
          catch case error: Flag.Error =>
            error.reason match
              case Flag.Error.Reason.Invalid(_) => "raised"
              case _                           => "other"
        . check(_ == "raised")

        test(m"Validating a missing flag inside execute raises a missing Flag.Error"):
          def app(using cli: Cli): Execution =
            execute(Flag[Int]("count").validate() yet Exit.Ok)

          try invoke(app)() yet "returned"
          catch case error: Flag.Error =>
            if error.reason == Flag.Error.Reason.Missing then "raised" else "other"
        . check(_ == "raised")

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
          (dir/"one.txt").create[File]()
          (dir/"two.txt").create[File]()
          (dir/"src").create[Directory]()
          (dir/"src"/"inner.txt").create[File]()
          dir

        given WorkingDirectory = () => fixture.encode

        test(m"An empty operand lists the working directory's visible entries"):
          Pathname.complete("", Prim).map(_.core).sort
        . check(_ == List("one.txt", "src/", "two.txt"))

        test(m"A partial name narrows the candidates"):
          Pathname.complete("on", Prim).map(_.core)
        . check(_ == List("one.txt"))

        test(m"A directory operand descends into the directory"):
          Pathname.complete("src/", Prim).map { s => t"${s.prefix}${s.core}" }
        . check(_ == List("src/inner.txt"))

        test(m"The pathname Discoverable offers the extractor's candidates for a flag operand"):
          pathnameDiscoverable.discover("src/", Prim).map(_.core)
        . check(_ == List("inner.txt"))

        test(m"A flag operand's partial text reaches its Discoverable"):
          val args = Cli.arguments(List("--hue", "re"), 1, 2)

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
               "",
               Prim,
               Login("tester", Unset))

          given Text is Discoverable = (operand, _) => List(Suggestion(t"[$operand]"))

          def app(using cli: Cli): Unit = Flag[Text]("hue")() yet ()
          app(using completion)
          completion.cursorSuggestions.map(_.core)
        . check(_ == List("[re]"))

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
                "",
                Prim,
                Login("tester", Unset) )

          app(using completion)
          completion

        // An application which tries its subcommands before it reads its flags: the shape that
        // used to hide the flag list behind the subcommand names for a word typed as a flag
        // (#2035).
        val Run = Subcommand("run", "run it")

        def tool(using cli: Cli): Unit = cli.arguments match
          case Run() :: _ => ()
          case _          => Flag[Text]("verbose")() yet Flag[Text]("version")() yet ()

        test(m"A word typed as a flag falls back to the flag list past subcommand candidates"):
          completing(Shell.Bash, List("--ver"), 0, Unset)(tool).serialize.sort
        . check(_ == List("--verbose", "--version"))

        test(m"A word not typed as a flag still offers the subcommand candidates"):
          completing(Shell.Bash, List("r"), 0, Unset)(tool).serialize
        . check(_ == List("run"))

        // Two value-taking flags: the operand under the cursor must reach the Discoverable of
        // the flag it belongs to, wherever that flag stands on the line (#1964).
        given Text is Discoverable = (operand, _) => List(Suggestion(t"[$operand]"))

        def suites(using cli: Cli): Unit = Flag[Text]("suite")() yet Flag[Text]('c')() yet ()

        test(m"A flag's operand completes when another flag follows it"):
          completing(Shell.Zsh, List("list", "--suite", "su", "-c", "x"), 2, 2)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List("[su]"))

        test(m"A --flag=operand spelling completes when another flag follows it"):
          completing(Shell.Zsh, List("list", "--suite=su", "-c", "x"), 1, 10)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List("[su]"))

        test(m"A flag's operand completes when the flag is last"):
          completing(Shell.Zsh, List("list", "-c", "x", "--suite", "su"), 4, 2)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List("[su]"))

        test(m"A flag's operand completes without a cursor position, as bash reports it"):
          completing(Shell.Bash, List("list", "--suite", "su", "-c", "x"), 2, Unset)(suites)
          . cursorSuggestions.map(_.core)
        . check(_ == List("[su]"))

        // A command which reads a switch and a flag, and offers the names of what it runs for
        // each of its operands: the words which are neither a flag nor a flag's value (#2955).
        def running(using cli: Cli): Unit =
          Switch("fail-fast")() yet Flag[Text]("suite")() yet ()
          cli.arguments.operands.each(_.suggest(List(Suggestion("Suite.test"))))

        test(m"A word after a switch is completed as an operand"):
          completing(Shell.Bash, List("--fail-fast", "Sui"), 1, Unset)(running).serialize
        . check(_ == List("Suite.test"))

        test(m"A word after a flag's value is completed as an operand"):
          completing(Shell.Bash, List("--suite", "su", "Sui"), 2, Unset)(running).serialize
        . check(_ == List("Suite.test"))

        test(m"A flag's value is not completed as an operand"):
          completing(Shell.Zsh, List("--suite", "Sui"), 1, 3)(running)
          . cursorSuggestions.map(_.core)
        . check(_ == List("[Sui]"))

        // Every word a variadic flag takes is one of its values, and is completed as one.
        given List[Text] is Discoverable = (operand, _) => List(Suggestion(t"<$operand>"))

        def gathering(using cli: Cli): Unit =
          Flag[List[Text]]("files", variadic = true)() yet ()

        test(m"A variadic flag completes a value which is not its first"):
          completing(Shell.Zsh, List("--files", "a", "b"), 2, 1)(gathering)
          . cursorSuggestions.map(_.core)
        . check(_ == List("<b>"))

        // A subcommand which is accepted but not suggested, as an `upgrade` is until there is
        // something to upgrade to.
        val Secret = Subcommand("secret", "kept quiet", hidden = true)

        def hiding(using cli: Cli): Unit = cli.arguments match
          case Run() :: _    => ()
          case Secret() :: _ => ()
          case _             => Flag[Text]("verbose")() yet ()

        test(m"A hidden subcommand is omitted from bash completions"):
          completing(Shell.Bash, List(""), 0, Unset)(hiding).serialize
        . check(_ == List("run"))

        test(m"A hidden subcommand is omitted from fish completions"):
          completing(Shell.Fish, List(""), 0, Unset)(hiding).serialize
        . check(_ == List("run\trun it"))

        test(m"A hidden subcommand is omitted from PowerShell completions"):
          completing(Shell.Powershell, List(""), 0, Unset)(hiding).serialize
        . check(_ == List("run\trun it"))

        test(m"A hidden subcommand is offered to zsh only to match, not to list"):
          completing(Shell.Zsh, List(""), 0, 0)(hiding).serialize
          . filter(_.contains("secret"))
          . map(_.cut("\u0000").has("-n"))
        . check(_ == List(true))

        test(m"A hidden subcommand is not completed from a typed prefix in bash"):
          completing(Shell.Bash, List("sec"), 0, Unset)(hiding).serialize
        . check(_ == Nil)

        // Where every candidate is hidden, the flags are what is left to offer.
        def hidden(using cli: Cli): Unit = cli.arguments match
          case Secret() :: _ => ()
          case _             => Flag[Text]("verbose")() yet ()

        test(m"Flags are offered where every subcommand candidate is hidden"):
          completing(Shell.Bash, List(""), 0, Unset)(hidden).serialize
        . check(_ == List("--verbose"))

