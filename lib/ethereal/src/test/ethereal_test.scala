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
package ethereal

import java.lang as jl
import java.io as ji
import java.nio.file as jnf
import java.util.concurrent as juc

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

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

// Reads a path as the invocation sees it: through galilei, with the resident's fd table
// in scope, so a path naming one of the client's descriptors reaches the client's. Compiled
// here rather than staged in the fixture, whose quoted body cannot carry galilei's
// capture-annotated types.
object Readers:
  def read(path: Text)(using resident: Resident): Optional[Text] =
    import charsets.utf8Charset
    import textSanitizers.skipSanitizer
    safely(path.as[Path on Local].read[Text])

  // The bytes of argument `index` as the client gave them, in hex, or `(text)` when the text
  // carried them exactly; compiled here for the same reason.
  def rawArgument(index: Int)(using resident: Resident): Text =
    resident.rawArgument(index) match
      case bytes: Data => bytes.to[List].map(b => f"${b & 0xff}%02x".tt).join
      case _           => t"(text)"

  // A resident whose clients exchange `Text` messages: `over` fixes the type `broadcast` takes and
  // `bus` yields (#2161).
  def announce(message: Text)(using resident: Resident over Text): Chain[Text] =
    resident.broadcast(message)
    resident.bus

  // Runs `script` with `sh -c` on the client's terminal; compiled here for the same reason.
  def terminal(script: Text)(using resident: Resident): Int =
    resident.terminal(t"sh", List(t"-c", script))

// Self-upgrade, as an application drives it; compiled here for the same reason.
object Upgrades:
  import errorDiagnostics.emptyDiagnostics

  // Reports whether the upgrade is pending once staged: it is only until the next invocation,
  // whose launcher handles it before the daemon hears of it.
  def stage(path: Text): Text =
    safely:
      Upgrade.stage(path.as[Path on Local])
      if Upgrade.pending then t"pending" else t"absent"

    . or(t"failed")

  def outcome: Text = Upgrade.outcome.lay(t"none"): outcome =>
    t"${Universal.toString(outcome.result).tt} ${outcome.candidate} ${outcome.previous}"

  def pending: Text = Upgrade.pending.tt
  def enabled: Text = Upgrade.enabled.tt
  def build(using resident: Resident): Text = resident.buildId.show
  def acknowledge(): Unit = Upgrade.acknowledge()

object Tests extends Suite("daemon", m"Ethereal Tests") uses soundness.threads:
  def run(): Unit =
    supervise:

      // Unique per-run names so that concurrently-running suites (or daemons left
      // over from an earlier run) never collide on process names, state
      // directories, or `pkill`/`killall` targets — a collision corrupts the
      // daemon handshake and makes these tests flaky under load.
      val name:        Text = t"e${Uuid()(using capricious.Random.global).text.cut(t"-").head}"
      val upgradeName: Text = t"u${Uuid()(using capricious.Random.global).text.cut(t"-").head}"
      val selfuName:   Text = t"s${Uuid()(using capricious.Random.global).text.cut(t"-").head}"
      val dispName:    Text = t"d${Uuid()(using capricious.Random.global).text.cut(t"-").head}"

      safely(sh"pkill $name".exec[Exit]())
      snooze(0.1*Second)

      val stateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / name

      safely:
        val oldPid = sh"cat $stateDir/pid".exec[Text]().trim.as[Pid]
        Process(oldPid).abort()
      snooze(0.2*Second)
      sh"rm -f $stateDir/pid $stateDir/build $stateDir/socket $stateDir/fail".exec[Unit]()

      val launcher = Enclave(name).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter
            import systems.javaBaseSystem

            cli:
              arguments match
                case Nil =>
                  execute(Out.print(t"ready") yet Exit.Ok)

                case Argument("args") :: arguments =>
                  execute:
                    Out.print(arguments.map(_()).join(t"\n")) yet Exit.Ok

                case Argument("lines") :: arguments =>
                  execute:
                    Out.print(arguments.map(_()).join(t"\n") + t"\n") yet Exit.Ok

                case Argument("echo") :: text :: Nil =>
                  execute(Out.print(text()) yet Exit.Ok)

                case Argument("exit") :: Argument(As[Int](status)) :: Nil =>
                  execute(Exit.Fail(status))

                // A `java.lang.Error`, not an `Exception`: the kind of failure a stale class
                // file produces, which must settle the client's exit rather than hang it (#2033).
                case Argument("error") :: Nil =>
                  execute:
                    throw jl.IllegalAccessError("stale class file")
                    Exit.Ok

                case Argument("stderr") :: text :: Nil =>
                  execute(Err.println(text()) yet Exit.Ok)

                // Writes until it cannot: with its reader gone (`| head -1`) the invocation
                // must end, as a process writing a pipe would, rather than run forever.
                case Argument("spew") :: Nil =>
                  execute:
                    def spew(count: Int): Exit =
                      Out.println(t"line $count")
                      spew(count + 1)

                    spew(0)

                case Argument("invoked") :: Nil =>
                  execute(Out.print(resident.invokedAs.or(t"(unset)")) yet Exit.Ok)

                case Argument("umask") :: Nil =>
                  execute(Out.print(resident.umask.let(_.octal).or(t"(unset)")) yet Exit.Ok)

                case Argument("size") :: Nil =>
                  execute:
                    Out.print(resident.windowSize.let(size => t"${size(0)}x${size(1)}").or(t"(unset)"))
                    Exit.Ok

                case Argument("sleep") :: Argument(As[Int](seconds)) :: Nil =>
                  execute:
                    snooze(seconds*Second) yet Exit.Ok

                case Argument("env") :: Argument(variable) :: Nil =>
                  execute:
                    Out.print(Environment[Text](variable)) yet Exit.Ok

                case Argument("pid") :: Nil =>
                  execute:
                    Out.print(Process().pid.value.show) yet Exit.Ok

                // The daemon's own process state, which no invocation's should leak into: the
                // directory it runs in, a variable of its own environment and of the one it was
                // launched with, and the permissions a file it creates is given.
                case Argument("daemon-pwd") :: Nil =>
                  execute(Out.print(jl.System.getProperty("user.dir").nn.tt) yet Exit.Ok)

                case Argument("daemon-env") :: Argument(variable) :: Nil =>
                  execute:
                    val value: Optional[Text] = Optional(jl.System.getenv(variable.s)).let(_.tt)
                    Out.print(value.or(t"(unset)")) yet Exit.Ok

                case Argument("launch-env") :: Argument(variable) :: Nil =>
                  execute:
                    Out.print(DaemonEnvironment.variable(variable).or(t"(unset)")) yet Exit.Ok

                case Argument("daemon-umask") :: Nil =>
                  execute:
                    import filesystemBackends.javaBaseFilesystem

                    // Created by the JDK, not galilei, so that only the process's mask applies.
                    val mode =
                      temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
                        // `jnf` rather than serpentine's `/`, which the staging compiler of
                        // this daemon's body cannot resolve.
                        val path = jnf.Path.of(scratch.stem.encode.s, "file").nn
                        jnf.Files.getPosixFilePermissions(jnf.Files.createFile(path)).nn

                    Out.print(jnf.attribute.PosixFilePermissions.toString(mode).nn.tt) yet Exit.Ok

                case Argument("pwd") :: Nil =>
                  execute:
                    Out.print(workingDirectory[Path on Local].encode) yet Exit.Ok

                case Argument("cat") :: Nil =>
                  execute:
                    val line: Text = In.readLine().or(t"")
                    Out.print(line) yet Exit.Ok

                case Argument("cooked") :: Nil =>
                  execute:
                    resident.cooked:
                      val line: Text = In.readLine().or(t"")
                      Out.print(t"[$line]")

                    Exit.Ok

                // A line read with nothing echoed, as a password is: the driver's line editing
                // without the driver's echo.
                case Argument("concealed") :: Nil =>
                  execute:
                    resident.concealed:
                      val line: Text = In.readLine().or(t"")
                      Out.print(t"[$line]")

                    Exit.Ok

                // One byte of stdin, read in the launcher's raw mode: the keyboard, when stdin
                // is a terminal.
                case Argument("key") :: Nil =>
                  execute:
                    val byte: Int = summon[Stdio].in.read()
                    Out.print(t"key=${byte.show}") yet Exit.Ok

                // A cooked line, and then a long time doing nothing with the keyboard.
                case Argument("cooked-then-sleep") :: Nil =>
                  execute:
                    resident.cooked:
                      val line: Text = In.readLine().or(t"")
                      Out.println(t"[$line]")

                    snooze(30*Second) yet Exit.Ok

                // The bytes of the argument after `raw`, where its text could not carry them.
                case Argument("raw") :: _ =>
                  execute(Out.print(Readers.rawArgument(1)) yet Exit.Ok)

                // A command run on the client's terminal, and the status it ended with.
                case Argument("terminal") :: rest =>
                  execute:
                    val code = Readers.terminal(rest.map(_()).join(t" "))
                    Out.print(t"exit=$code") yet Exit.Ok

                case Argument("signal") :: Nil =>
                  execute:
                    val received: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

                    trap:
                      case Signal(sig: UnixSignal, _, _, _) =>
                        received.offer(sig.shortName)
                        Signal.Response.Accept

                      case Signal(sig: WindowsSignal, _, _, _) =>
                        received.offer(sig.shortName)
                        Signal.Response.Accept

                    val raw: Text | Null = received.poll(2L, juc.TimeUnit.SECONDS)
                    val text: Text = if raw == null then t"(timeout)" else raw
                    Out.print(text) yet Exit.Ok

                case Argument("trap-reject") :: Nil =>
                  execute:
                    trap { case Signal(_: UnixSignal, _, _, _) => Signal.Response.Reject }
                    snooze(5*Second) yet Exit.Ok

                case Argument("trap-defer") :: Nil =>
                  execute:
                    val received: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

                    trap:
                      case Signal(Interrupt.Int, _, _, _) =>
                        received.offer(t"outer")
                        Signal.Response.Accept

                    trap { case Signal(_: UnixSignal, _, _, _) => Signal.Response.Defer }

                    val raw: Text | Null = received.poll(2L, juc.TimeUnit.SECONDS)
                    val text: Text = if raw == null then t"(timeout)" else raw
                    Out.print(text) yet Exit.Ok

                case Argument("trap-undefined") :: Nil =>
                  execute:
                    trap { case Signal(Interrupt.Winch, _, _, _) => Signal.Response.Accept }
                    snooze(5*Second) yet Exit.Ok

                case Argument("trap-slow") :: Nil =>
                  execute:
                    trap:
                      case Signal(_: UnixSignal, _, _, _) =>
                        snooze(2*Second)
                        Signal.Response.Accept

                    snooze(5*Second) yet Exit.Ok

                // A trap which was set before a terminal session, and a signal which comes
                // while the session is open.
                case Argument("session-trapped") :: Nil =>
                  execute:
                    val received: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

                    trap:
                      case Signal(Interrupt.Int, _, _, _) =>
                        received.offer(t"trap")
                        Signal.Response.Accept

                    val heard: Text = interactive: terminal ?=>
                      val raw: Text | Null = received.poll(3L, juc.TimeUnit.SECONDS)
                      if raw == null then t"(timeout)" else raw

                    Out.print(heard) yet Exit.Ok

                // A terminal session in a program with no trap: the signal is the session's
                // to read, as one of its events.
                case Argument("session-untrapped") :: Nil =>
                  execute:
                    val heard: Text = interactive: terminal ?=>
                      val events = terminal.eventIterator()

                      def signal(): Text = events.next() match
                        case Interrupt.Int      => t"event"
                        case Iterator.Exhausted => t"(ended)"
                        case _                  => signal()

                      signal()

                    Out.print(heard) yet Exit.Ok

                // A terminal session which has ended, and then some time with no trap at all.
                case Argument("session-over") :: Nil =>
                  execute:
                    interactive { terminal ?=> () }
                    snooze(5*Second) yet Exit.Ok

                // A key read in a terminal session, and then a long time with the session
                // over and nothing reading the keyboard.
                case Argument("session-then-sleep") :: Nil =>
                  execute:
                    interactive: terminal ?=>
                      val events = terminal.eventIterator()

                      def key(): Unit = events.next() match
                        case Keypress.CharKey(_) | Iterator.Exhausted => ()
                        case _                                        => key()

                      Out.println(t"ready")
                      key()
                      Out.println(t"read")

                    snooze(30*Second) yet Exit.Ok

                // The file named by the argument, copied to standard output: a path naming
                // one of the *client's* descriptors (`/dev/stdin`, `<(…)`) reaches the
                // client's, through the session, rather than the daemon's own.
                case Argument("read") :: path :: Nil =>
                  execute:
                    Readers.read(path()) match
                      case text: Text => Out.print(text) yet Exit.Ok
                      case _          => Err.println(t"cannot read ${path()}") yet Exit.Fail(1)

                case Argument("install") :: dir :: Nil =>
                  execute:
                    import logging.silentLogging
                    import errorDiagnostics.stackTracesDiagnostics
                    import strategies.throwUnsafely

                    Installer.install(force = true, target = dir().as[Path on Local])
                    Out.print(t"installed")
                    Exit.Ok

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      sh"rm -f $stateDir/fail".exec[Unit]()

      launcher.sandbox:
          val tool = summon[Enclave.Tool].path
          suite(m"Basic invocation"):
            test(m"first invocation prints expected output"):
              sh"$tool echo hello".exec[Text]()
            . check(_ == t"hello")

            test(m"second invocation reuses the daemon"):
              sh"$tool echo hello".exec[Text]()
              sh"$tool echo world".exec[Text]()
            . check(_ == t"world")

            // The launcher's path as `dir/../dir/tool`, which the client passes on as written.
            test(m"a launcher started through a path with `..` is served"):
              val path: String = tool.encode.s
              val name: Int = path.lastIndexOf('/')
              val directory: Int = path.lastIndexOf('/', name - 1)
              val dotted: Text = (path.substring(0, name).nn+"/.."+path.substring(directory).nn).tt
              sh"$dotted echo dotted".exec[Text]()
            . check(_ == t"dotted")

            test(m"exit code 0 is returned on success"):
              sh"$tool".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"nonzero exit code is forwarded"):
              sh"$tool exit 42".exec[Exit]()
            . check(_ == Exit.Fail(42))

            test(m"exit code 1 is forwarded"):
              sh"$tool exit 1".exec[Exit]()
            . check(_ == Exit.Fail(1))

            test(m"a java.lang.Error in an invocation exits with status 2, not a hang"):
              sh"$tool error".exec[Exit]()
            . check(_ == Exit.Fail(2))

            test(m"the daemon still serves after an invocation threw an Error"):
              sh"$tool echo after".exec[Text]()
            . check(_ == t"after")

          suite(m"Argument passing"):
            test(m"single argument is passed through"):
              sh"$tool args one".exec[Text]()
            . check(_ == t"one")

            test(m"multiple arguments are passed through"):
              sh"$tool args one two three".exec[Text]()
            . check(_ == t"one\ntwo\nthree")

            test(m"argument with spaces is preserved"):
              val arg = t"hello world"
              sh"$tool args $arg".exec[Text]()
            . check(_ == t"hello world")

            test(m"empty argument is preserved"):
              sh"$tool args '' something".exec[Text]()
            . check(_ == t"\nsomething")

            test(m"trailing newline in output is preserved"):
              sh"$tool lines one two three".exec[Text]()
            . check(_ == t"one\ntwo\nthree\n")

          suite(m"Environment forwarding"):
            test(m"environment variable is forwarded"):
              val env = t"TEST_ETHEREAL_VAR=hello_ethereal"
              sh"env $env $tool env TEST_ETHEREAL_VAR".exec[Text]()
            . check(_ == t"hello_ethereal")

          suite(m"Working directory"):
            test(m"working directory is forwarded"):
              sh"$tool pwd".exec[Text]()
            .check(_.length > 0)

          // The launcher starts the daemon in fixed process state, whichever invocation starts it.
          suite(m"Daemon process state"):
            test(m"the daemon runs in the root directory"):
              sh"$tool daemon-pwd".exec[Text]()
            . check(_ == t"/")

            test(m"the daemon's own environment keeps PATH"):
              sh"$tool daemon-env PATH".exec[Text]()
            . check(_ != t"(unset)")

            test(m"the daemon's own environment drops the launching variables"):
              sh"$tool daemon-env XEK".exec[Text]()
            . check(_ == t"(unset)")

            test(m"the launching environment is recorded for the daemon"):
              sh"$tool launch-env XEK".exec[Text]()
            . check(_ == Workspace.xek.tt)

            test(m"the daemon creates files under a umask of 077"):
              sh"$tool daemon-umask".exec[Text]()
            . check(_ == t"rw-------")

          suite(m"Stderr forwarding"):
            test(m"stderr output is forwarded"):
              sh"$tool stderr 'error message'".exec[Stderr]().text.trim
            . check(_ == t"error message")

          suite(m"Invocation context"):
            test(m"a write to stdout with no reader ends the invocation"):
              supervise:
                val t0 = jl.System.currentTimeMillis
                sh"sh -c '$tool spew | head -1'".exec[Text]()
                jl.System.currentTimeMillis - t0
            . check(_ < 5000L)

            test(m"the daemon still serves after an invocation lost its reader"):
              sh"$tool echo after".exec[Text]()
            . check(_ == t"after")

            val alias = temporaryDirectory[Path on Local]/t"alias-$name"

            test(m"the name the executable was invoked as is reported"):
              sh"ln -sf $tool $alias".exec[Unit]()
              try sh"$alias invoked".exec[Text]() finally safely(sh"rm -f $alias".exec[Unit]())
            . check(_ == alias.encode)

            test(m"the invocation's umask is reported"):
              sh"sh -c 'umask 027; $tool umask'".exec[Text]()
            . check(_ == t"027")

            test(m"no terminal size is reported when no stream is a terminal"):
              sh"$tool size".exec[Text]()
            . check(_ == t"(unset)")

          suite(m"Interrupt forwarding"):
            test(m"SIGTERM causes the launcher to exit"):
              supervise:
                val t0 = jl.System.currentTimeMillis
                val proc = sh"$tool sleep 1".fork[Exit]()
                snooze(0.1*Second)
                sh"kill -TERM ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)
                jl.System.currentTimeMillis - t0
            . check(_ < 750L)

            test(m"SIGWINCH is forwarded to the application"):
              supervise:
                val proc = sh"$tool signal".fork[Text]()
                snooze(0.1*Second)
                sh"kill -WINCH ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)
            . check(_ == t"WINCH")

            test(m"SIGUSR1 is forwarded to the application"):
              supervise:
                val proc = sh"$tool signal".fork[Text]()
                snooze(0.1*Second)
                sh"kill -USR1 ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ == t"USR1")

            test(m"SIGUSR2 is forwarded to the application"):
              supervise:
                val proc = sh"$tool signal".fork[Text]()
                snooze(0.1*Second)
                sh"kill -USR2 ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ == t"USR2")

            test(m"SIGHUP is forwarded to the application"):
              supervise:
                val proc = sh"$tool signal".fork[Text]()
                snooze(0.1*Second)
                sh"kill -HUP ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ == t"HUP")

            test(m"SIGINT is forwarded to the application"):
              supervise:
                val proc = sh"$tool signal".fork[Text]()
                snooze(0.1*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ == t"INT")

            test(m"trap returning Reject lets the launcher fall back to OS default"):
              supervise:
                val proc = sh"$tool trap-reject".fork[Exit]()
                snooze(0.1*Second)
                sh"kill -TERM ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)
            . check(_ != Exit.Ok)

            test(m"Defer cascades to a previously-defined trap"):
              supervise:
                val proc = sh"$tool trap-defer".fork[Text]()
                snooze(0.1*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ == t"outer")

            // A terminal session's own trap is for the window's size. Any other signal is
            // the program's before it is the session's, and is nobody's once the session is
            // over (#2957).
            test(m"a trap set before a terminal session runs while the session is open"):
              supervise:
                val proc = sh"$tool session-trapped".fork[Text]()
                snooze(0.5*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(5*Second)

            . check(_ == t"trap")

            test(m"a terminal session reads a signal which no trap claims"):
              supervise:
                val proc = sh"$tool session-untrapped".fork[Text]()
                snooze(0.5*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(5*Second)

            . check(_ == t"event")

            test(m"a terminal session which has ended claims no signal"):
              supervise:
                val proc = sh"$tool session-over".fork[Exit]()
                snooze(1*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ != Exit.Ok)

            test(m"signal not matched by any trap PF causes launcher to fall back"):
              supervise:
                val proc = sh"$tool trap-undefined".fork[Exit]()
                snooze(0.1*Second)
                sh"kill -INT ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)

            . check(_ != Exit.Ok)

            test(m"slow handler past timeout causes launcher to fall back"):
              supervise:
                val t0 = jl.System.currentTimeMillis
                val proc = sh"$tool trap-slow".fork[Exit]()
                snooze(0.1*Second)
                sh"kill -TERM ${proc.pid.value}".exec[Unit]()
                proc.await(3*Second)
                jl.System.currentTimeMillis - t0

            . check(elapsed => elapsed > 200L && elapsed < 1500L)

            test(m"WINCH with no matching trap does not kill the launcher"):
              supervise:
                val proc = sh"$tool trap-undefined".fork[Exit]()
                snooze(0.1*Second)
                sh"kill -WINCH ${proc.pid.value}".exec[Unit]()
                snooze(0.3*Second)
                val alive = safely(Process(proc.pid).alive).or(false)
                safely(sh"kill -KILL ${proc.pid.value}".exec[Unit]())
                safely(proc.await(2*Second))
                alive

            . check(_ == true)

          suite(m"State file monitoring"):
            test(m"daemon restarts after pid file is deleted"):
              supervise:
                val oldPid = sh"$tool '{admin}' pid".exec[Text]().trim
                sh"rm -f $stateDir/pid".exec[Unit]()
                snooze(0.1*Second)
                val newPid = sh"$tool '{admin}' pid".fork[Text]().await().trim
                newPid != oldPid

            . check(_ == true)

            test(m"daemon restarts after socket file is deleted"):
              supervise:
                val oldPid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                sh"rm -f $stateDir/socket".exec[Unit]()
                val deadline = jl.System.currentTimeMillis + 10000
                while safely(Process(oldPid).alive).or(false) && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                sh"rm -f $stateDir/fail".exec[Unit]()
                val newPid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                newPid != oldPid

            . check(_ == true)

            test(m"metadata-only touch of the launcher does not restart the daemon"):
              supervise:
                val oldPid = sh"$tool '{admin}' pid".exec[Text]().trim
                sh"touch $tool".exec[Unit]()
                // Long enough for the pid-watcher to see the event and (correctly)
                // ignore it, and for a subsequent launcher staleness check to run.
                snooze(1*Second)
                val newPid = sh"$tool '{admin}' pid".exec[Text]().trim
                newPid == oldPid

            . check(_ == true)

            test(m"daemon terminates when its launcher is rewritten in place"):
              supervise:
                val oldPid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                val backup = temporaryDirectory[Path on Local]/t"backup-$name"
                sh"cp $tool $backup".exec[Unit]()
                // Appending the launcher to itself changes its content in place, as a
                // rebuild targeting the installed path would.
                sh"sh -c 'cat $backup >> $tool'".exec[Unit]()
                val deadline = jl.System.currentTimeMillis + 10000
                while safely(Process(oldPid).alive).or(false) && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                val died = !safely(Process(oldPid).alive).or(false)
                sh"mv $backup $tool".exec[Unit]()
                sh"rm -f $stateDir/fail".exec[Unit]()
                val newPid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                died && newPid != oldPid

            . check(_ == true)

          suite(m"Daemon lifecycle"):
            test(m"pid file is present while daemon is running"):
              sh"$tool".exec[Unit]()
              sh"test -f $stateDir/pid".exec[Exit]()

            . check(_ == Exit.Ok) // daemon persists between invocations

            test(m"'{admin}' shutdown ends the daemon once the invocation is done"):
              supervise:
                val pid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                sh"$tool '{admin}' shutdown".exec[Exit]()
                val deadline = jl.System.currentTimeMillis + 5000
                while safely(Process(pid).alive).or(false) && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                !safely(Process(pid).alive).or(false)

            . check(_ == true)

            // The limit is two seconds for this daemon alone. Its one invocation lasts longer
            // than that, as an editor's language server outlasts the six hours.
            test(m"a daemon with a client outlives its idle limit"):
              sh"rm -f $stateDir/fail".exec[Unit]()
              sh"env JAVA_TOOL_OPTIONS=-Dethereal.idle=2 $tool sleep 5".exec[Exit]()
            . check(_ == Exit.Ok)

            test(m"a daemon with no client ends once its idle limit has passed"):
              supervise:
                val pid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                val deadline = jl.System.currentTimeMillis + 10000
                while safely(Process(pid).alive).or(false) && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                !safely(Process(pid).alive).or(false)

            . check(_ == true)

            test(m"the next invocation after a shutdown starts a fresh daemon"):
              sh"rm -f $stateDir/fail".exec[Unit]()
              sh"$tool echo fresh".exec[Text]()
            . check(_ == t"fresh")

            test(m"the socket admits only its owner"):
              sh"stat -f %Lp $stateDir/socket".exec[Text]().trim
            . check(_ == t"600")

            test(m"recovery after daemon is killed with SIGKILL"):
              supervise:
                sh"rm -f $stateDir/fail".exec[Unit]()
                val pid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                Process(pid).abort()
                snooze(0.1*Second)
                sh"$tool echo recovered".exec[Text]()

            . check(_ == t"recovered")

            test(m"stale pid file is cleaned up"):
              supervise:
                sh"$tool echo pretest".exec[Text]()
                val daemonPid = sh"cat $stateDir/pid".exec[Text]().trim.as[Pid]
                Process(daemonPid).abort()
                val deadline = jl.System.currentTimeMillis + 3000
                while safely(Process(daemonPid).alive).or(false)
                  && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                sh"rm -f $stateDir/fail".exec[Unit]()
                sh"$tool echo fresh".exec[Text]()

            . check(_ == t"fresh")

            test(m"fail file is removed after 2 seconds"):
              supervise:
                sh"mkdir -p $stateDir".exec[Unit]()
                sh"touch $stateDir/fail".exec[Unit]()
                sh"rm -f $stateDir/pid $stateDir/build $stateDir/socket".exec[Unit]()
                snooze(2.5*Second)
                sh"$tool echo after-fail".exec[Text]()

            . check(_ == t"after-fail")

          suite(m"Concurrent invocations"):
            test(m"parallel invocations share the same daemon"):
              val proc1 = sh"$tool pid".fork[Text]()
              val proc2 = sh"$tool pid".fork[Text]()
              val proc3 = sh"$tool pid".fork[Text]()
              val pid1 = proc1.await()
              val pid2 = proc2.await()
              val pid3 = proc3.await()
              Set(pid1, pid2, pid3).size

            . check(_ == 1)

            test(m"rapid sequential invocations succeed"):
              val results = (1 to 5).map: i =>
                sh"$tool echo $i".exec[Text]()
              List.from(results).map(_.trim)

            . check(_ == List(t"1", t"2", t"3", t"4", t"5"))

          suite(m"Forced kill and cleanup"):
            test(m"daemon survives launcher SIGKILL"):
              supervise:
                val proc = sh"$tool sleep 30".fork[Exit]()
                snooze(0.1*Second)
                val launcherPid = proc.pid.value
                sh"kill -9 $launcherPid".exec[Unit]()
                snooze(0.1*Second)
                sh"$tool echo still-alive".exec[Text]()

            . check(_ == t"still-alive")

            test(m"launcher exits when daemon is killed"):
              supervise:
                val proc = sh"$tool sleep 30".fork[Exit]()
                snooze(0.1*Second)
                val pid = sh"$tool '{admin}' pid".exec[Text]().trim
                sh"kill -9 $pid".exec[Unit]()
                val exit = proc.await()
                exit != Exit.Ok

            . check(_ == true)

            test(m"new daemon starts after previous was killed"):
              sh"$tool echo restarted".exec[Text]()

            . check(_ == t"restarted")

          suite(m"State file integrity"):
            test(m"build file records build id, size and mtime"):
              sh"$tool echo probe".exec[Unit]()
              val content = sh"cat $stateDir/build".exec[Text]().trim
              val fields = content.cut(t" ").stdlib

              fields.length == 3
                && safely(fields(0).as[Long]).let(_ => true).or(false)
                && safely(fields(1).as[Long]).let(_ => true).or(false)
                && safely(fields(2).as[Long]).let(_ => true).or(false)

            . check(_ == true)

            test(m"socket file is a UNIX domain socket"):
              sh"$tool echo probe".exec[Unit]()
              sh"test -S $stateDir/socket".exec[Exit]()

            . check(_ == Exit.Ok)

            test(m"pid file contains a valid running PID"):
              sh"$tool".exec[Unit]()
              val pid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
              safely(Process(pid).alive).or(false)

            . check(_ == true)

          suite(m"Installation"):
            val installDir: Path on Local = temporaryDirectory[Path on Local]/t"install-$name"
            sh"mkdir -p $installDir".exec[Unit]()

            test(m"installed launcher is byte-identical to the source"):
              sh"$tool install $installDir".exec[Text]()
              sh"cmp -s $tool $installDir/$name".exec[Exit]()

            . check(_ == Exit.Ok)

            test(m"reinstallation replaces the target's inode"):
              val inode1 = sh"ls -i $installDir/$name".exec[Text]().trim.cut(t" ").head
              sh"$tool install $installDir".exec[Text]()
              val inode2 = sh"ls -i $installDir/$name".exec[Text]().trim.cut(t" ").head
              inode1 != inode2

            . check(_ == true)

            sh"rm -rf $installDir".exec[Unit]()

          suite(m"Pipe mode"):
            test(m"pipe input is forwarded to the application"):
              (sh"echo 'piped input'" | sh"$tool cat").exec[Text]()

            . check(_ == t"piped input")

            // No terminal: the launcher refuses to run anything, with 127, at once.
            test(m"a command on the terminal is refused without one"):
              (sh"echo" | sh"$tool terminal true").exec[Text]()
            . check(_ == t"exit=127")

          suite(m"Client descriptors"):
            val file = temporaryDirectory[Path on Local]/t"input-$name"

            test(m"a process substitution is readable in the daemon"):
              sh"bash -c '$tool read <(printf substituted)'".exec[Text]()
            . check(_ == t"substituted")

            test(m"/dev/stdin on a pipe is readable in the daemon"):
              (sh"printf piped" | sh"$tool read /dev/stdin").exec[Text]()
            . check(_ == t"piped")

            test(m"/dev/stdin on a regular file is readable in the daemon"):
              sh"sh -c 'printf fromfile > $file; $tool read /dev/stdin < $file'".exec[Text]()
            . check(_ == t"fromfile")

            test(m"a literal /dev/fd/38 is an ordinary argument"):
              sh"$tool args /dev/fd/38".exec[Text]()
            . check(_ == t"/dev/fd/38")

            test(m"a literal /dev/stdin is an ordinary argument"):
              sh"$tool args /dev/stdin".exec[Text]()
            . check(_ == t"/dev/stdin")

            // An argument that is not UTF-8 arrives with U+FFFD in its text, and its bytes
            // beside it; one the text carries exactly has no bytes beside it.
            // The byte 0xff cannot be spelled in a command line of `Text`, so a script spells it.
            val rawScript = temporaryDirectory[Path on Local]/t"raw-$name.sh"

            test(m"a non-UTF-8 argument's bytes reach the daemon"):
              import codepages.utf8Codepage
              rawScript.write("exec \"$1\" raw $'a\\xffb'\n".tt)
              sh"bash $rawScript $tool".exec[Text]()
            . check(_ == t"61ff62")

            test(m"a UTF-8 argument has no raw form"):
              sh"$tool raw plain".exec[Text]()
            . check(_ == t"(text)")

            test(m"a descriptor the client does not hold names nothing, whatever the daemon holds"):
              sh"$tool read /dev/fd/38".exec[Exit]()
            . check(_ == Exit.Fail(1))

            test(m"a megabyte of stdin round-trips through the session"):
              sh"sh -c 'head -c 1000000 /dev/zero | tr \\\\0 a | $tool read /dev/stdin | wc -c'".exec[Text]().trim
            . check(_ == t"1000000")

          suite(m"Cooked terminal mode"):
            // These need a real terminal, so they run in a pane on a pseudo-terminal. The launcher
            // raw-modes any terminal stdin; `resident.cooked` asks it, over the control
            // channel, to hand canonical mode back for the duration of the block, which is
            // observable as the driver's own echo and line editing.
            val command: Text = summon[Enclave.Tool].command

            def awaitScreen(predicate: Text => Boolean)(using Pane): Boolean =
              Pane.waitFor(predicate, 10000L)

            test(m"typed characters are echoed in a cooked block"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command cooked")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"kestrel")
                awaitScreen(_.contains(t"kestrel"))

            . check(_ == true)

            test(m"a cooked line is delivered to the application"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command cooked")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"osprey")
                Pane.enter('\r')
                awaitScreen(_.contains(t"[osprey]"))

            . check(_ == true)

            test(m"backspace edits the line rather than reaching the application"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command cooked")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"merlix")
                Pane.enter(t"BSpace")
                Pane.enter(t"n")
                Pane.enter('\r')
                awaitScreen(_.contains(t"[merlin]"))

            . check(_ == true)

            test(m"a concealed line is delivered but not echoed"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command concealed")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"kittiwake")
                Pane.enter('\r')
                val delivered = awaitScreen(_.contains(t"[kittiwake]"))
                val echoed = Pane.screenshot().screen.filter(_.contains(t"kittiwake")).size > 1
                (delivered, echoed)

            . check(_ == (true, false))

            // The daemon has the launcher run `sh -c` on the terminal: its output lands on the
            // screen, and its exit status comes back to the application.
            test(m"a command runs on the client's terminal and its status comes back"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command terminal 'echo from-child; exit 3'")
                Pane.enter('\r')
                val shown = awaitScreen(_.contains(t"from-child"))
                val status = awaitScreen(_.contains(t"exit=3"))
                (shown, status)

            . check(_ == (true, true))

            test(m"a command on the terminal reads the terminal, not the session"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command terminal 'read word; echo got-$$word'")
                Pane.enter('\r')
                snooze(1*Second)
                Pane.enter(t"gannet")
                Pane.enter('\r')
                awaitScreen(_.contains(t"got-gannet"))

            . check(_ == true)

            test(m"a command without a cooked block still gets raw, unechoed input"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command cat")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"harrier")
                snooze(0.5*Second)
                Pane.screenshot().screen.filter(_.contains(t"harrier")).size > 0

            . check(_ == false)

          suite(m"The interrupt key"):
            // On a real terminal, as above. A launcher which holds the `interrupts` layer puts
            // the terminal into a guarded raw mode, in which Ctrl-C is still a signal, and the
            // daemon asks for the key only when the application reads its keyboard. So an
            // invocation that is not reading it can always be interrupted, and one that is
            // still gets Ctrl-C as the byte it typed.
            val command: Text = summon[Enclave.Tool].command

            def awaitScreen(predicate: Text => Boolean)(using Pane): Boolean =
              Pane.waitFor(predicate, 10000L)

            test(m"Ctrl-C interrupts an invocation that is not reading its keyboard"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command sleep 30")
                Pane.enter('\r')
                snooze(1*Second)
                Pane.enter(t"C-c")
                snooze(1*Second)
                // Typed to the shell, if the launcher has gone; to the invocation, if not.
                Pane.enter(t"echo status-$$?")
                Pane.enter('\r')
                awaitScreen(_.contains(t"status-130"))

            . check(_ == true)

            test(m"Ctrl-C is a byte to an invocation that is reading its keyboard"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command key")
                Pane.enter('\r')
                snooze(1*Second)
                Pane.enter(t"C-c")
                awaitScreen(_.contains(t"key=3"))

            . check(_ == true)

            test(m"a cooked block leaves the key with the terminal afterwards"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command cooked-then-sleep")
                Pane.enter('\r')
                snooze(0.5*Second)
                Pane.enter(t"plover")
                Pane.enter('\r')
                val read = awaitScreen(_.contains(t"[plover]"))
                snooze(0.5*Second)
                Pane.enter(t"C-c")
                snooze(1*Second)
                Pane.enter(t"echo status-$$?")
                Pane.enter('\r')
                (read, awaitScreen(_.contains(t"status-130")))

            . check(_ == (true, true))

            // The key was the session's while it read the keyboard, and the session closed
            // its input when it ended: nothing reads a key after that (#2957).
            test(m"a terminal session which has ended gives the key back"):
              sh"$tool echo probe".exec[Unit]()

              Shell.Bash.pane():
                Pane.enter(t"$command session-then-sleep")
                Pane.enter('\r')
                val ready = awaitScreen(_.contains(t"ready"))
                Pane.enter('a')
                val read = awaitScreen(_.contains(t"read"))
                snooze(0.5*Second)
                Pane.enter(t"C-c")
                snooze(1*Second)
                Pane.enter(t"echo status-$$?")
                Pane.enter('\r')
                (ready, read, awaitScreen(_.contains(t"status-130")))

            . check(_ == (true, true, true))

          suite(m"Process renaming"):
            // The JVM is still named `java`; the killable process is its parent
            // wrapper, which the runner re-invoked under the client name.
            test(m"daemon JVM's parent process is reported under the client name"):
              sh"$tool".exec[Unit]()
              val jvmPid = sh"$tool '{admin}' pid".exec[Text]().trim
              val parent = sh"ps -p $jvmPid -o ppid=".exec[Text]().trim
              sh"ps -p $parent -o comm=".exec[Text]().trim.cut(t"/").last

            . check(_ == name)

            test(m"killall on the client name terminates the daemon"):
              supervise:
                sh"$tool".exec[Unit]()
                val jvmPid = sh"$tool '{admin}' pid".exec[Text]().trim.as[Pid]
                sh"killall $name".exec[Exit]()
                val deadline = jl.System.currentTimeMillis + 3000
                while safely(Process(jvmPid).alive).or(false)
                  && jl.System.currentTimeMillis < deadline
                do snooze(0.05*Second)
                safely(Process(jvmPid).alive).or(false)

            . check(_ == false)

      val upgradeStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / upgradeName

      sh"rm -f $upgradeStateDir/pid $upgradeStateDir/build $upgradeStateDir/socket $upgradeStateDir/fail".exec[Unit]()
      safely(sh"pkill $upgradeName".exec[Exit]())
      snooze(0.2*Second)

      val launcherV1 = Enclave(upgradeName, buildId = 1).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil =>
                  execute(Out.print(t"v1") yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      val toolV1 = launcherV1.path

      val launcherV2 = Enclave(upgradeName, buildId = 2).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil =>
                  execute(Out.print(t"v2 (upgraded build)") yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      val toolV2 = launcherV2.path

      // The v2 output is deliberately longer than v1's: the launcher decides whether a
      // running daemon is stale by comparing its own file size against the size the
      // daemon recorded, and only falls back to asking the daemon to re-hash *its own*
      // launcher when the sizes match. Two launchers built at different paths with
      // identical sizes therefore look like a mere mtime change to the v1 daemon, which
      // finds its own file unchanged and stays. In practice an upgrade replaces the
      // launcher in place, so that path is sound; the test just has to make the jars
      // differ by more than a byte of deflate output.
      // A daemon's first invocation can momentarily return no output while it
      // cold-starts — or while the old daemon is being swapped out — under load, so
      // retry the `version` call until it serves the expected build (or a deadline
      // passes). This mirrors the deadline loops used elsewhere in this suite.
      def serves(tool: Path on Local, build: Text): Text =
        var output: Text = sh"$tool version".exec[Text]()
        val deadline = jl.System.currentTimeMillis + 10000
        while output != build && jl.System.currentTimeMillis < deadline do
          snooze(0.1*Second)
          output = sh"$tool version".exec[Text]()
        output

      suite(m"Daemon upgrade"):
        test(m"v1 daemon starts and returns v1 output"):
          serves(toolV1, t"v1")
        .check(_ == t"v1")

        test(m"v1 daemon is still running before upgrade"):
          serves(toolV1, t"v1")
        .check(_ == t"v1")

        test(m"v2 launcher replaces v1 daemon and returns v2 output"):
          serves(toolV2, t"v2 (upgraded build)")
        .check(_ == t"v2 (upgraded build)")

        test(m"v1 daemon is no longer running after upgrade"):
          serves(toolV2, t"v2 (upgraded build)") == t"v2 (upgraded build)"
        .check(_ == true)

      safely(sh"$toolV2 '{admin}' kill".exec[Exit]())
      snooze(0.2*Second)
      safely(sh"pkill $upgradeName".exec[Exit]())
      sh"rm -rf $upgradeStateDir".exec[Unit]()

      // Two builds of the same tool with the SAME build id but different content: only
      // the content comparison (size, then mtime, then hash) can tell them apart. This
      // is the exact configuration of #1836, where every downstream application
      // resolved the classpath placeholder and was "build 1" forever, so a rebuilt
      // launcher never displaced its stale daemon.
      val dispStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / dispName

      sh"rm -f $dispStateDir/pid $dispStateDir/build $dispStateDir/socket $dispStateDir/fail".exec[Unit]()
      safely(sh"pkill $dispName".exec[Exit]())
      snooze(0.2*Second)

      val dispV1 = Enclave(dispName, buildId = 1).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil =>
                  execute(Out.print(t"s1") yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      val dispV2 = Enclave(dispName, buildId = 1).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil =>
                  execute(Out.print(t"s2") yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      suite(m"Content-based staleness"):
        test(m"first build's daemon starts and serves it"):
          serves(dispV1.path, t"s1")
        .check(_ == t"s1")

        // A rebuild lands at the launcher's own path, so the daemon's check of its launcher
        // sees the new content. The second build is moved over the first rather than
        // invoked from its own path: the two jars can be the same size, and a launcher
        // elsewhere of the same size is not what the content check detects. Moved, not
        // copied: a rebuild replaces the file, and overwriting a Mach-O binary in place
        // makes macOS kill every later exec of it (its cached code signature no longer
        // matches), so with `cp` the outcome depended on the old daemon dying first.
        test(m"a same-build-id rebuild displaces the resident daemon"):
          sh"mv ${dispV2.path} ${dispV1.path}".exec[Unit]()
          serves(dispV1.path, t"s2")
        .check(_ == t"s2")

      safely(sh"${dispV2.path} '{admin}' kill".exec[Exit]())
      snooze(0.2*Second)
      safely(sh"pkill $dispName".exec[Exit]())
      sh"rm -rf $dispStateDir".exec[Unit]()

      val selfuStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / selfuName
      val selfuDataDir: Path on Local = Xdg.dataHome[Path on Local] / selfuName
      val selfuWork: Path on Local = temporaryDirectory[Path on Local]/t"selfu-$selfuName"
      sh"rm -rf $selfuStateDir $selfuDataDir $selfuWork".exec[Unit]()
      sh"mkdir -p $selfuWork".exec[Unit]()
      safely(sh"pkill $selfuName".exec[Exit]())
      snooze(0.1*Second)

      // Two key pairs the executables carry, and a third neither does.
      val (releaseSeed, releaseKey) = Enclave.keygen(selfuWork/t"release")
      val (recoverySeed, recoveryKey) = Enclave.keygen(selfuWork/t"recovery")
      val (strangerSeed, _) = Enclave.keygen(selfuWork/t"stranger")
      val selfuApp: Text = t"soundness/selfu"

      def selfu(build: Long, appId: Optional[Text]): Enclave^{parasite.threads} =
        if appId.absent then Enclave(selfuName, buildId = build)
        else Enclave(selfuName, build, releaseKey, recoveryKey, appId)

      // Each build's commands are the same but for the version it prints; the upgrade
      // operations go through `Upgrades`, so that they are the application's own.
      val selfuV1 = selfu(1L, selfuApp).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil => execute(Out.print(t"v1") yet Exit.Ok)
                case Argument("stage") :: path :: Nil =>
                  execute(Out.print(Upgrades.stage(path())) yet Exit.Ok)

                case Argument("outcome") :: Nil => execute(Out.print(Upgrades.outcome) yet Exit.Ok)
                case Argument("pending") :: Nil => execute(Out.print(Upgrades.pending) yet Exit.Ok)
                case Argument("enabled") :: Nil => execute(Out.print(Upgrades.enabled) yet Exit.Ok)
                case Argument("build") :: Nil   => execute(Out.print(Upgrades.build) yet Exit.Ok)
                case Argument("acknowledge") :: Nil =>
                  execute(Upgrades.acknowledge() yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      val selfuV2 = selfu(2L, selfuApp).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil => execute(Out.print(t"v2") yet Exit.Ok)
                case Argument("stage") :: path :: Nil =>
                  execute(Out.print(Upgrades.stage(path())) yet Exit.Ok)

                case Argument("outcome") :: Nil => execute(Out.print(Upgrades.outcome) yet Exit.Ok)
                case Argument("pending") :: Nil => execute(Out.print(Upgrades.pending) yet Exit.Ok)
                case Argument("enabled") :: Nil => execute(Out.print(Upgrades.enabled) yet Exit.Ok)
                case Argument("build") :: Nil   => execute(Out.print(Upgrades.build) yet Exit.Ok)
                case Argument("acknowledge") :: Nil =>
                  execute(Upgrades.acknowledge() yet Exit.Ok)

                case _ =>
                  execute(Exit.Fail(1))

            t"finished"
          }

      // Build 2 of another application, signed with the same key.
      val selfuOther = selfu(2L, t"soundness/other").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil => execute(Out.print(t"v2") yet Exit.Ok)
                case _                          => execute(Exit.Fail(1))

            t"finished"
          }

      // Build 1 with no key, as a development build is.
      val selfuPlain = selfu(1L, Unset).dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            cli:
              arguments match
                case Argument("version") :: Nil => execute(Out.print(t"v1") yet Exit.Ok)
                case Argument("stage") :: path :: Nil =>
                  execute(Out.print(Upgrades.stage(path())) yet Exit.Ok)

                case Argument("outcome") :: Nil => execute(Out.print(Upgrades.outcome) yet Exit.Ok)
                case Argument("enabled") :: Nil => execute(Out.print(Upgrades.enabled) yet Exit.Ok)
                case _                          => execute(Exit.Fail(1))

            t"finished"
          }

      val signedV1 = selfuV1.sign(releaseSeed, selfuWork/t"v1.signed")
      val signedV2 = selfuV2.sign(releaseSeed, selfuWork/t"v2.signed")
      val recoveredV2 = selfuV2.sign(recoverySeed, selfuWork/t"v2.recovered")
      val otherV2 = selfuOther.sign(releaseSeed, selfuWork/t"other.signed")
      val strangeV2 = selfuV2.sign(strangerSeed, selfuWork/t"v2.strange", foreign = true)

      // Signed, then lengthened by a byte, which the signature covers.
      val tamperedV2: Path on Local = selfuWork/t"v2.tampered"
      sh"cp $signedV2 $tamperedV2".exec[Unit]()
      sh"sh -c ${t"printf x >> '${tamperedV2.encode}'"}".exec[Unit]()

      // The swap replaces an executable in place, so every case installs its own copy, under
      // the one name, so that all share a state and a data directory; they therefore run one
      // after another, each from a clean slate.
      def install(label: Text, executable: Path on Local): Path on Local =
        safely(sh"pkill $selfuName".exec[Exit]())
        snooze(0.2*Second)
        sh"rm -rf $selfuStateDir $selfuDataDir".exec[Unit]()
        val directory: Path on Local = selfuWork/label
        sh"mkdir -p $directory".exec[Unit]()
        sh"cp $executable $directory/$selfuName".exec[Unit]()
        sh"chmod +x $directory/$selfuName".exec[Unit]()
        directory/selfuName

      // Stages `candidate` from the installed executable's own daemon, then runs it once, which
      // is when its launcher handles the candidate; returns the version that run served and
      // the outcome it reported.
      def upgrade(tool: Path on Local, candidate: Path on Local): (Text, Text) =
        val staged = sh"$tool stage $candidate".exec[Text]()
        if staged != t"pending" then (t"not staged: $staged", t"none") else
          val version = sh"$tool version".exec[Text]()
          (version, sh"$tool outcome".exec[Text]())

      suite(m"Self-update"):
        test(m"a keyed executable may be upgraded"):
          sh"${install(t"enabled", selfuV1.path)} enabled".exec[Text]()

        . check(_ == t"true")

        test(m"a staged upgrade is pending until the next run"):
          sh"${install(t"pending", selfuV1.path)} stage $signedV2".exec[Text]()

        . check(_ == t"pending")

        test(m"a signed build 2 replaces build 1, under a new daemon"):
          val tool = install(t"applied", selfuV1.path)
          val before = sh"$tool '{admin}' pid".exec[Text]().trim
          val (version, outcome) = upgrade(tool, signedV2)
          val after = sh"$tool '{admin}' pid".exec[Text]().trim
          (version, outcome, before != after)

        . check(_ == (t"v2", t"Applied 2 1", true))

        test(m"the upgraded daemon reports its new build id"):
          sh"${selfuWork/t"applied"/selfuName} build".exec[Text]()

        . check(_ == t"2")

        test(m"the replaced executable is kept beside the new one"):
          sh"test -f ${selfuWork/t"applied"}/.$selfuName.old".exec[Exit]()

        . check(_ == Exit.Ok)

        test(m"nothing is pending once an upgrade is applied"):
          sh"${selfuWork/t"applied"/selfuName} pending".exec[Text]()

        . check(_ == t"false")

        test(m"an acknowledged outcome is not reported again"):
          val tool = selfuWork/t"applied"/selfuName
          sh"$tool acknowledge".exec[Text]()
          sh"$tool outcome".exec[Text]()

        . check(_ == t"none")

        test(m"a tampered build 2 is rejected, and build 1 still runs"):
          upgrade(install(t"tampered", selfuV1.path), tamperedV2)

        . check(_ == (t"v1", t"BadSignature 2 1"))

        test(m"an unsigned build 2 is rejected"):
          upgrade(install(t"unsigned", selfuV1.path), selfuV2.path)

        . check(_ == (t"v1", t"BadSignature 2 1"))

        test(m"a build 2 signed with a key build 1 lacks is rejected"):
          upgrade(install(t"stranger", selfuV1.path), strangeV2)

        . check(_ == (t"v1", t"BadSignature 2 1"))

        test(m"a build 2 for another application is rejected"):
          upgrade(install(t"other", selfuV1.path), otherV2)

        . check(_ == (t"v1", t"WrongApplication 2 1"))

        test(m"a build 2 signed with the recovery key is applied"):
          upgrade(install(t"recovered", selfuV1.path), recoveredV2)

        . check(_ == (t"v2", t"Applied 2 1"))

        test(m"a signed build 1 offered to build 2 is rejected"):
          upgrade(install(t"older", signedV2), signedV1)

        . check(_ == (t"v2", t"NotNewer 1 2"))

        test(m"an executable built without a key may not be upgraded"):
          sh"${install(t"plain", selfuPlain.path)} enabled".exec[Text]()

        . check(_ == t"false")

        test(m"an executable built without a key refuses a signed build 2"):
          upgrade(install(t"disabled", selfuPlain.path), signedV2)

        . check(_ == (t"v1", t"Disabled 2 1"))

      safely(sh"pkill $selfuName".exec[Exit]())
      sh"rm -rf $selfuStateDir $selfuDataDir $selfuWork".exec[Unit]()

      suite(m"Session input"):
        // The result of a read which is blocked on `stream` when `close` runs, or
        // `Int.MinValue` if the read, or the close, has not returned five seconds later. Each
        // has a thread of its own, so that neither can hang the suite.
        def blockedRead(stream: ji.InputStream)(close: -> Unit): Int =
          val result: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(Int.MinValue)
          val reader: jl.Thread = Session.thread(t"blocked-read")(result.set(stream.read()))
          // Long enough for the read to block; a `snooze` would hold the suite's monitor.
          jl.Thread.sleep(200L)
          val closer: jl.Thread = Session.thread(t"blocked-close")(close)
          closer.join(5000L)
          reader.join(5000L)
          if closer.isAlive then Int.MinValue else result.get()

        test(m"closing a session's input ends a read blocked on it"):
          val input = SessionInput(t"stdin", _ => ())
          blockedRead(input)(input.close())
        . assert(_ == -1)

        // A console whose code page is not UTF-8 reads the session's input through a
        // `Transcoder`, whose reader holds its lock for as long as a read is blocked.
        test(m"closing a transcoded input ends a read blocked on it"):
          val input = SessionInput(t"stdin", _ => ())
          val transcoder = Transcoder(input, java.nio.charset.StandardCharsets.ISO_8859_1.nn)
          blockedRead(transcoder)(transcoder.close())
        . assert(_ == -1)

        test(m"input which arrived before the close is not read after it"):
          val input = SessionInput(t"stdin", _ => ())
          input.push(List(65.toByte).to[Array])
          input.close()
          input.read()
        . assert(_ == -1)

        test(m"input which arrives after the close is not read"):
          val input = SessionInput(t"stdin", _ => ())
          input.close()
          input.push(List(65.toByte).to[Array])
          input.read()
        . assert(_ == -1)

        test(m"input which arrived before the stream's end is still read"):
          val input = SessionInput(t"stdin", _ => ())
          input.push(List(65.toByte).to[Array])
          input.end()
          (input.read(), input.read())
        . assert(_ == (65, -1))

        test(m"a read asks for the keyboard, and a read of an ended input does not"):
          val asked: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
          val input = SessionInput(t"stdin", _ => (), () => { asked.incrementAndGet(); () })
          input.push(List(65.toByte).to[Array])
          input.read()
          input.close()
          input.read()
          asked.get()
        . assert(_ == 1)

        test(m"an input which is closed says so"):
          val closed: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)

          val input =
            SessionInput(t"stdin", _ => (), () => (), () => { closed.incrementAndGet(); () })

          input.close()
          closed.get()
        . assert(_ == 1)

        // What a session tells a launcher which has left the interrupt key with the terminal:
        // that the key is the application's when its stdin is first read, that it is the
        // terminal's again when the stdin is closed, and so of a raw mode asked for later.
        test(m"the interrupt key is taken by a read, and given back by a close"):
          val seen: ji.PipedInputStream = ji.PipedInputStream(65536)
          val out: ji.PipedOutputStream = ji.PipedOutputStream(seen)
          val in: ji.PipedInputStream = ji.PipedInputStream()
          // Held open, and never written to: the session's reader waits on it.
          val feed: ji.PipedOutputStream = ji.PipedOutputStream(in)
          val documents: juc.LinkedBlockingQueue[Launcher.Message] = juc.LinkedBlockingQueue()

          Session.thread(t"documents"):
            List(1, 2, 3).each: _ =>
              Launcher.readDocument(seen).let(Launcher.decode(_, Launcher.layered)).let: message =>
                documents.put(message)

          val session =
            Session
              ( Connection(in, out),
                in,
                Nil,
                _ => Signal.Response.Reject,
                _ => (),
                Launcher.layered,
                true )

          def next(): Optional[Launcher.Message] =
            Optional(documents.poll(5L, juc.TimeUnit.SECONDS))

          session.start()
          Session.thread(t"reads-a-key")(session.stdin.read())
          val taken = next()
          session.stdin.close()
          val returned = next()
          session.mode(Tty.Raw)
          val asked = next()
          feed.close()
          List(taken, returned, asked)
        . assert(_ == List
          ( Launcher.Message.Mode(false, false, false),
            Launcher.Message.Mode(false, false, true),
            Launcher.Message.Mode(false, false, true) ))

      suite(m"Launcher path"):
        test(m"a launcher's path with `..` resolves to the directory it names"):
          launcherPath(t"/usr/local/share/../bin/fuel").encode

        . assert(_ == t"/usr/local/bin/fuel")

        test(m"a launcher's path with `.` and repeated slashes resolves"):
          launcherPath(t"/usr/./local//bin/./fuel").encode

        . assert(_ == t"/usr/local/bin/fuel")

        test(m"a `..` at the root stays at the root"):
          launcherPath(t"/../usr/bin/fuel").encode

        . assert(_ == t"/usr/bin/fuel")

        test(m"a launcher's path without `.` or `..` is unchanged"):
          launcherPath(t"/opt/tools/fuel").encode

        . assert(_ == t"/opt/tools/fuel")

      suite(m"Launcher protocol"):
        // The wire contract shared with the Rust runner: `bintel.rs` pins the same
        // signature and frames, so the two implementations cannot drift apart silently.
        val signatureHex =
          t"55d18c247b88db8fc6af7a197c56ee2b680084d1800afe8947a2f613c70492e563"

        def hex(data: Data): Text = data.to[List].map(b => f"${b & 0xff}%02x".tt).join
        def bytes(values: Int*): Data = values.map(_.toByte).to[Array]

        test(m"the schema signature is pinned"):
          hex(Launcher.signature)
        . check(_ == signatureHex)

        // The `interrupts` layer, whose hash `bintel.rs` pins as it does the base's: a
        // composition with it has a signature four bytes longer, and its documents may carry
        // the layer's flag on `mode`.
        val layeredHex =
          t"55d18c24d8b76fbaa5dfa4689d91aa374183ed26234424b5e29dbdb8db80268bd18bc94860"

        test(m"the signature of the base with the interrupts layer is pinned"):
          hex(Launcher.layered.signature)
        . check(_ == layeredHex)

        test(m"the acceptance names the interrupts layer by four bytes of its hash"):
          hex(Launcher.acceptance)
        . check(_ == t"0100020021${signatureHex}0304a33fb435")

        test(m"a mode document under the layer carries the interrupts flag"):
          hex(Launcher.encode(Launcher.Message.Mode(false, false, true), Launcher.layered))
        . check(_ == t"b2c4b5bb2a25${layeredHex}01070102")

        test(m"a mode document under the base never carries the interrupts flag"):
          hex(Launcher.encode(Launcher.Message.Mode(false, false, true)))
        . check(_ == t"b2c4b5bb2521${signatureHex}010700")

        val guardedMode = Launcher.Message.Mode(true, false, true)

        test(m"a document is recognized under the composition it was written under"):
          val message = guardedMode

          ( Launcher.recognize(Launcher.encode(message, Launcher.layered)).let(_(1).interrupts),
            Launcher.recognize(Launcher.encode(Launcher.Message.Verify)).let(_(1).interrupts),
            Launcher.decode(Launcher.encode(message, Launcher.layered)).absent,
            Launcher.decode(Launcher.encode(message, Launcher.layered), Launcher.layered) )

        . check(_ == (true, false, true, guardedMode))

        test(m"an exit status frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.ExitStatus(42)))
        . check(_ == t"b2c4b5bb2921${signatureHex}01090100023432")

        test(m"a verify request is a variant with no fields"):
          hex(Launcher.encode(Launcher.Message.Verify))
        . check(_ == t"b2c4b5bb2521${signatureHex}010a00")

        test(m"a mode document carries the canonical flag"):
          hex(Launcher.encode(Launcher.Message.Mode(true)))
        . check(_ == t"b2c4b5bb2621${signatureHex}01070100")

        test(m"a mode document carries the echo flag after the canonical one"):
          hex(Launcher.encode(Launcher.Message.Mode(true, true)))
        . check(_ == t"b2c4b5bb2721${signatureHex}0107020001")

        // run: a command, two arguments, a directory. Body: 01 0d 04, then the four scalars.
        test(m"a run document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Run(t"vi", List(t"-R", t"notes.txt"), t"/home/hal")))
        . check(_ == t"b2c4b5bb4321${signatureHex}010d040002766901022d5201096e6f7465732e74787402092f686f6d652f68616c")

        test(m"an exited document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Exited(127)))
        . check(_ == t"b2c4b5bb2a21${signatureHex}010e010003313237")

        // A chunk's bytes go on the wire as they are: 0x00 and 0xff, which no UTF-8 text holds.
        test(m"a data document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Data(t"stdin", bytes(0x00, 0xff))))
        . check(_ == t"b2c4b5bb3021${signatureHex}0101020005737464696e010200ff")

        test(m"an end document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.End(t"stdin")))
        . check(_ == t"b2c4b5bb2c21${signatureHex}0102010005737464696e")

        test(m"a credit document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Credit(t"stdout", 65536L)))
        . check(_ == t"b2c4b5bb3421${signatureHex}01030200067374646f757401053635353336")

        test(m"a closed document frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Closed(t"stdout")))
        . check(_ == t"b2c4b5bb2d21${signatureHex}01080100067374646f7574")

        // A WINCH carries the terminal's size (fields 1 and 2); a Windows close, its deadline.
        test(m"a sized signal frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Signal(t"WINCH", 80, 24)))
        . check(_ == t"b2c4b5bb3421${signatureHex}010503000557494e43480102383002023234")

        test(m"a signal with a deadline frames as the pinned bytes"):
          hex(Launcher.encode(Launcher.Message.Signal(t"CTRL_CLOSE", deadline = 5000L)))
        . check(_ == t"b2c4b5bb3721${signatureHex}010502000a4354524c5f434c4f5345030435303030")

        // stdout deliberately not a terminal while stdin and stderr are: `command > file`
        // run from a terminal. An all-true fixture would not catch the three flags being
        // written in the wrong order or under the wrong indices. Two descriptors: a regular
        // file with its path, and a pipe without.
        val init =
          Launcher.Message.Init
            ( 7, t"501", t"hal", t"/usr/bin/x", t"/tmp", true, false, true, List(t"a", t"b c"),
              List(t"K=V"), invokedAs = t"x", umask = t"022",
              descriptors = List
                ( Launcher.Descriptor(0, t"r", t"file", t"/in"),
                  Launcher.Descriptor(63, t"r", t"pipe") ) )

        test(m"an init message frames as the pinned bytes"):
          hex(Launcher.encode(init))
        . check(_ == t"b2c4b5bb7d21${signatureHex}01000e0001370103353031020368616c030a2f7573722f62696e2f7804042f746d700507080161080362206309034b3d560a01780b033032321004000130010172020466696c6503032f696e100300023633010172020470697065")

        // Every optional field of `Init` set, so a field decoded under the wrong index shows.
        val fullInit =
          Launcher.Message.Init
            ( 7, t"S-1-5-21-1", t"hal", t"C:\\x.exe", t"C:\\", false, true, false, Nil, Nil,
              t"x", Unset, 132, 43, 437, 65001, Nil )

        test(m"every message round-trips"):
          val messages: List[Launcher.Message] =
            List
              ( init,
                fullInit,
                Launcher.Message.End(t"stdin"),
                Launcher.Message.Credit(t"63", 12345L),
                Launcher.Message.Open(t"63"),
                Launcher.Message.Signal(t"INT"),
                Launcher.Message.Signal(t"CONT", 80, 24),
                Launcher.Message.Signal(t"CTRL_LOGOFF", deadline = 5000L),
                Launcher.Message.SignalAck(true),
                Launcher.Message.SignalAck(false),
                Launcher.Message.Mode(false),
                Launcher.Message.Mode(true, false),
                Launcher.Message.Mode(true, true),
                Launcher.Message.Closed(t"stderr"),
                Launcher.Message.ExitStatus(3),
                Launcher.Message.Verify,
                Launcher.Message.Verdict(true),
                Launcher.Message.Shutdown,
                Launcher.Message.Run(t"less"),
                Launcher.Message.Run(t"vi", List(t"-R", t"notes.txt"), t"/home/hal"),
                Launcher.Message.Exited(3) )

          messages.map { message => Launcher.decode(Launcher.encode(message)) }
        . check(_ == List
          ( init,
            fullInit,
            Launcher.Message.End(t"stdin"),
            Launcher.Message.Credit(t"63", 12345L),
            Launcher.Message.Open(t"63"),
            Launcher.Message.Signal(t"INT"),
            Launcher.Message.Signal(t"CONT", 80, 24),
            Launcher.Message.Signal(t"CTRL_LOGOFF", deadline = 5000L),
            Launcher.Message.SignalAck(true),
            Launcher.Message.SignalAck(false),
            Launcher.Message.Mode(false),
            Launcher.Message.Mode(true, false),
            Launcher.Message.Mode(true, true),
            Launcher.Message.Closed(t"stderr"),
            Launcher.Message.ExitStatus(3),
            Launcher.Message.Verify,
            Launcher.Message.Verdict(true),
            Launcher.Message.Shutdown,
            Launcher.Message.Run(t"less"),
            Launcher.Message.Run(t"vi", List(t"-R", t"notes.txt"), t"/home/hal"),
            Launcher.Message.Exited(3) ))

        // A raw record round-trips with its bytes, which no text could carry.
        test(m"a raw record round-trips, bytes and all"):
          val raw = Launcher.Raw(t"argument", 1, bytes(0x61, 0xff, 0x62))
          Launcher.decode(Launcher.encode(init.copy(raws = List(raw)))) match
            case init2: Launcher.Message.Init => init2.raws.head match
              case raw2: Launcher.Raw => (raw2.kind, raw2.index, raw2.bytes.to[List].map(_ & 0xff))
              case _                  => (t"", Unset, List[Int]())
            case _ => (t"", Unset, List[Int]())
        . check(_ == (t"argument", 1, List(0x61, 0xff, 0x62)))

        // A chunk has no structural equality: its bytes are compared.
        test(m"a data document round-trips, bytes and all"):
          Launcher.decode(Launcher.encode(Launcher.Message.Data(t"7", bytes(0, 1, 127, 128, 255)))) match
            case Launcher.Message.Data(stream, chunk) => (stream, chunk.to[List].map(_ & 0xff))
            case other                                => (t"", List[Int]())
        . check(_ == (t"7", List(0, 1, 127, 128, 255)))

        test(m"a document of another schema is rejected"):
          val bytes = Launcher.encode(Launcher.Message.ExitStatus(7)).to[List].stdlib.toArray
          bytes(6) = (bytes(6) ^ 0x01).toByte
          Launcher.decode(Universal.cast[Array[Byte]](bytes)).absent
        . check(_ == true)

        test(m"readDocument takes exactly one document from a stream"):
          val document = Launcher.encode(Launcher.Message.ExitStatus(7))
          val stream = document.to[List] + List[Byte](1.toByte, 2.toByte, 3.toByte)
          val in = ji.ByteArrayInputStream(stream.stdlib.toArray)
          val read = Launcher.readDocument(in)
          (read.let(hex(_)), in.available())
        . check(_ == (hex(Launcher.encode(Launcher.Message.ExitStatus(7))), 3))

      val brokenStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / t"brokn"

      val brokenExe: Path on Local = Enclave("brokn").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            if jl.System.getProperty("ethereal.name") != null then jl.System.exit(1)

            cli:
              arguments match
                case _ => execute(Exit.Ok)

            t"unreachable"
          }
      . path

      suite(m"Timeout and launch failure"):

        test(m"launcher exits with error when daemon cannot start"):
          sh"rm -f $brokenStateDir/fail".exec[Unit]()
          safely(sh"$brokenExe echo hello".exec[Exit]()).or(Exit.Fail(1))

        . check(_ != Exit.Ok)

        test(m"fail file exists after failed daemon start"):
          sh"rm -f $brokenStateDir/fail".exec[Unit]()
          safely(sh"$brokenExe echo hello".exec[Exit]())
          sh"test -f $brokenStateDir/fail".exec[Exit]()

        . check(_ == Exit.Ok)

      sh"rm -rf $brokenStateDir".exec[Unit]()

      // A daemon that stands in for a Burdock bootstrap on a cold cache: before binding its
      // socket it keeps the launcher's progress file advancing for longer than the launcher's
      // 10s idle limit, so it may only start if that limit is measured from the last change
      // to the file (#1938). The stalled control binds just as late but reports nothing, and
      // must still be abandoned.
      val progressStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / t"prgrs"

      val stalledStateDir: Path on Local =
        Xdg.runtimeDir[Path on Local].or(Xdg.stateHome[Path on Local]) / t"stald"

      val progressExe: Path on Local = Enclave("prgrs").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            val progress: String | Null = jl.System.getProperty("burdock.progress")

            if jl.System.getProperty("ethereal.name") != null && progress != null then
              val path = _root_.java.nio.file.Paths.get(progress).nn
              val deadline = jl.System.currentTimeMillis + 13000
              var bytes: Long = 0

              while jl.System.currentTimeMillis < deadline do
                bytes += 4096
                _root_.java.nio.file.Files.writeString(path, "0 1 "+bytes+"\n")
                jl.Thread.sleep(500)

              _root_.java.nio.file.Files.deleteIfExists(path)

            cli:
              arguments match
                case _ => execute(Out.print(if progress == null then t"" else progress.tt) yet Exit.Ok)

            t"finished"
          }
      . path

      val stalledExe: Path on Local = Enclave("stald").dispatch:
        ' {
            import executives.completionsExecutive
            import interpreters.posixInterpreter

            if jl.System.getProperty("ethereal.name") != null then jl.Thread.sleep(13000)

            cli:
              arguments match
                case _ => execute(Out.print(t"stalled") yet Exit.Ok)

            t"finished"
          }
      . path

      // Staging a launcher runs it once, so each test below first kills whatever that left
      // behind and wipes its state: the cold start under test must be the test's own.
      def coldStart(name: Text, stateDir: Path on Local): Unit =
        safely(sh"pkill $name".exec[Exit]())
        snooze(0.3*Second)
        sh"rm -rf $stateDir".exec[Unit]()

      suite(m"Startup progress"):
        test(m"a daemon reporting progress may take longer than the idle limit to bind"):
          coldStart(t"prgrs", progressStateDir)
          sh"$progressExe hello".exec[Text]()
        . check(_ == t"$progressStateDir/progress")

        test(m"the progress file is gone once the daemon has started"):
          sh"test -e $progressStateDir/progress".exec[Exit]()
        . check(_ != Exit.Ok)

        test(m"a daemon binding late without reporting progress is abandoned"):
          coldStart(t"stald", stalledStateDir)
          safely(sh"$stalledExe hello".exec[Exit]()).or(Exit.Fail(1))
        . check(_ != Exit.Ok)

        test(m"the abandoned daemon leaves a fail file"):
          sh"test -f $stalledStateDir/fail".exec[Exit]()
        . check(_ == Exit.Ok)

      safely(sh"$progressExe '{admin}' kill".exec[Exit]())
      snooze(0.2*Second)
      safely(sh"pkill prgrs".exec[Exit]())
      safely(sh"pkill stald".exec[Exit]())
      sh"rm -rf $progressStateDir $stalledStateDir".exec[Unit]()
