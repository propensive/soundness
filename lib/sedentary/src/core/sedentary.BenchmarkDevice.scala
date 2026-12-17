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
package sedentary

import ambience.*
import anticipation.*
import aperture.*
import contingency.*
import eucalyptus.*
import fulminate.*
import galilei.*
import gossamer.*
import guillotine.*
import inimitable.*
import prepositional.*
import rudiments.*
import serpentine.*
import superlunary.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*

import environments.javaBaseEnvironment
import logging.silentLogging
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory
import beneficence.*

object BenchmarkDevice:
  import Bench.Error.Reason

  // Writes a staged input to a scratch file and lends its path to `block`, deleting the file
  // when `block` ends, however it ends. The input goes to the measurement JVM in a file, which
  // superlunary's `Executor` reads when it is given `Executor.InputFile` and the file's name,
  // and not on its command line: that has a limit (`ARG_MAX`, 1 MiB on macOS, and 128 KiB for
  // any one argument on Linux) which a body with a large value spliced into it exceeds, and a
  // command line over the limit cannot be started at all.
  private[sedentary] def staged[result](input: Text)(block: Path on Local => result)
    ( using tactic: Tactic[Bench.Error] )
  :   result =

    import hieroglyph.codepages.utf8Codepage
    import temporaryDirectories.javaBaseTemporaryDirectory

    given io: Tactic[Io.Error] = tactic.contramap: error =>
      Bench.Error(Reason.Input(error.message.text))(using Diagnostics.omit)

    given truncation: Tactic[Truncation.Error] = tactic.contramap: error =>
      Bench.Error(Reason.Input(error.message.text))(using Diagnostics.omit)

    given backend: (FilesystemBackend on Local) = filesystemBackends.javaBaseFilesystem[Local]

    temporaryDirectory[Path on Local].open[Scratch.File](Read & Write): file ?=>
      file.write(Chain(input.in[Data]))
      block(file.path)

  // Runs `command` to its end and returns its standard output. A command which cannot be
  // started, or which exits with a nonzero status, raises an error which says so, with the
  // operating system's reason for the first and the command's output for the second.
  //
  // It is launched directly rather than through `exec`. With `merged`, its standard error is
  // read with its standard output, for a command whose output is wanted only if it fails.
  // Without, its standard error is inherited: the measurement JVM's own diagnostics (a failed
  // worker's stack trace, say) then reach the user as they happen, and a child that writes
  // more than a pipe's worth of them cannot block on an undrained pipe and take the harness
  // with it — which is what a burst of uncaught worker exceptions once did.
  private[sedentary] def run(command: Command, merged: Boolean): Text raises Bench.Error =
    val name: Text = command.arguments.head
    val arguments = java.util.ArrayList[String]()
    command.arguments.ss.foreach(arguments.add(_))

    val builder =
      if merged then ProcessBuilder(arguments).redirectErrorStream(true).nn
      else ProcessBuilder(arguments).redirectError(ProcessBuilder.Redirect.INHERIT).nn

    val process =
      try builder.start().nn catch case error: java.io.IOException =>
        abort(Bench.Error(Reason.Launch(name, Optional(error.getMessage).or("").tt)))

    val output = String(process.getInputStream.nn.readAllBytes().nn, "UTF-8").nn.tt
    val status = process.waitFor()

    if status == 0 then output
    else abort(Bench.Error(Reason.Exit(name, status, Bench.Error.excerpt(output))))

  // The measurement JVM's options; see `BenchmarkDevice#invoke` for the meaning of `heap`,
  // `cpus` and `gc`.
  private[sedentary] def options(heap: Optional[Text], cpus: Optional[Int], gc: Optional[Text])
  :   List[Text] =

    val size = heap.or(t"1g")
    val collector = gc.or(t"Serial")
    val processors = cpus.lay(List[Text]()): n => List(t"-XX:ActiveProcessorCount=$n")

    t"-XX:+AlwaysPreTouch"
    :: t"-Xms$size"
    :: t"-Xmx$size"
    :: t"-XX:CICompilerCount=2"
    :: t"-XX:+Use${collector}GC"
    :: processors

trait BenchmarkDevice extends Findable:
  def deploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error

  // `heap` overrides the measurement JVM's fixed heap size (both `-Xms` and `-Xmx`), in
  // `-Xmx` syntax, e.g. `t"256m"`; when unset, the default of `1g` applies. Constrained-heap
  // stress tests use this to demonstrate what a workload sustains in a small, pinned heap.
  //
  // `cpus` limits the measurement JVM to that many processors. Everywhere it sets
  // `-XX:ActiveProcessorCount`, which sizes GC/JIT threads and every pool derived from
  // `Runtime.availableProcessors`; on a Linux device the process is additionally pinned to
  // that many cores with `taskset`. Note that without OS-level pinning (macOS localhost),
  // raw platform threads still schedule across all cores, so the limit is advisory there —
  // for hard CPU isolation, run against a Linux `NetworkDevice`.
  //
  // `gc` names the measurement JVM's collector, in `-XX:+Use<gc>GC` syntax (`t"G1"`,
  // `t"Parallel"`, `t"Z"`); when unset, `Serial` applies. Serial's single-threaded,
  // deterministic pauses suit microbenchmarks, but its stop-the-world pauses dominate tail
  // latency in saturated multi-threaded workloads, which should select `G1`.
  def invoke
    ( path: Path on Local, input: Text, heap: Optional[Text] = Unset,
      cpus: Optional[Int] = Unset, gc: Optional[Text] = Unset )
  :   Text raises Bench.Error

  def undeploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error

object NetworkDevice:
  import Bench.Error.Reason

  given sessional: (error: Tactic[Bench.Error]) => NetworkDeviceSessional =
    NetworkDeviceSessional()

  // One measurement on `user@host`, over an `ssh` and an `scp` given `options`: the input is
  // copied to a file beside the JAR, the JVM is run on it, and the file is removed, whether or
  // not the JVM ran. On a Linux device, `cpus` also pins the process with `taskset`.
  private[sedentary] def measure
    ( options: List[Text], user: Text, host: Hostname, path: Path on Local, input: Text,
      heap: Optional[Text], cpus: Optional[Int], gc: Optional[Text] )
  :   Text raises Bench.Error =

    val jar: Text = path.name
    val file: Text = t"$jar.${Uuid()(using capricious.Random.secure)}.input"
    val pin = cpus.lay(List[Text]()): n => List(t"taskset", t"-c", t"0-${n - 1}")
    val jvm = BenchmarkDevice.options(heap, cpus, gc)
    val command = sh"$pin java $jvm -jar $jar ${Executor.InputFile} $file"

    BenchmarkDevice.staged(input): local =>
      BenchmarkDevice.run(sh"scp $options $local $user@$host:$file", merged = true)

      try BenchmarkDevice.run(sh"ssh $options $user@$host ${command.escape}", merged = false)
      finally
        safely(BenchmarkDevice.run(sh"ssh $options $user@$host rm -f $file", merged = true))
        . let(_ => ())

  // A benchmark device multiplexing every operation over one OpenSSH ControlMaster
  // connection (`device.session`), so `deploy`, `invoke` and `undeploy` skip the per-call
  // SSH handshake the plain `NetworkDevice` pays.
  class Session private[sedentary] (device: NetworkDevice, socket: Text)
  extends BenchmarkDevice:
    private val options: List[Text] = List(t"-o", t"ControlPath=$socket")

    def deploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error =
      val user = device.user
      val host = device.host
      BenchmarkDevice.run(sh"scp $options $path $user@$host:$uuid.jar", merged = true)

    def invoke
      ( path: Path on Local, input: Text, heap: Optional[Text] = Unset,
        cpus: Optional[Int] = Unset, gc: Optional[Text] = Unset )
    :   Text raises Bench.Error =

      NetworkDevice.measure(options, device.user, device.host, path, input, heap, cpus, gc)

    def undeploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error =
      val user = device.user
      val host = device.host
      BenchmarkDevice.run(sh"ssh $options $user@$host rm $uuid.jar", merged = true)

class NetworkDevice(val user: Text, val host: Hostname) extends BenchmarkDevice:
  def deploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error =
    val user = this.user
    val host = this.host
    BenchmarkDevice.run(sh"scp $path $user@$host:$uuid.jar", merged = true)

  def invoke
    ( path: Path on Local, input: Text, heap: Optional[Text] = Unset,
      cpus: Optional[Int] = Unset, gc: Optional[Text] = Unset )
  :   Text raises Bench.Error =

    NetworkDevice.measure(Nil, user, host, path, input, heap, cpus, gc)

  def undeploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error =
    val user = this.user
    val host = this.host
    BenchmarkDevice.run(sh"ssh $user@$host rm $uuid.jar", merged = true)

// A scoped session on a `NetworkDevice`: an OpenSSH ControlMaster connection is opened
// (and authenticated) once, the multiplexing `Session` device is lent to the lambda, and
// the master connection is closed when the scope ends. A named instance class rather than
// an anonymous given, matching the capture-checked instances elsewhere; this module is
// not yet capture-checked, so the handle carries no capability annotations here.
class NetworkDeviceSessional(using error: Tactic[Bench.Error]) extends Sessional:
  import Bench.Error.Reason

  type Self = NetworkDevice
  type Result = NetworkDevice.Session

  def session[result](target: NetworkDevice)(lambda: (session: Result) ?=> result): result =
    val user = target.user
    val host = target.host
    val socket: Text = t"/tmp/sedentary-${Uuid()(using capricious.Random.secure)}.ssh"

    // Through `exec`, and not `BenchmarkDevice.run`: `-f` leaves the master running with the
    // pipes of the `ssh` which started it, so its output never ends.
    safely(sh"ssh -M -N -f -o ControlPath=$socket $user@$host".exec[Exit]()) match
      case Exit.Ok           => ()
      case Exit.Fail(status) => abort(Bench.Error(Reason.Exit(t"ssh", status, t"")))
      case _                 => abort(Bench.Error(Reason.Launch(t"ssh", t"it is not on the path")))

    try lambda(using NetworkDevice.Session(target, socket))
    finally safely(sh"ssh -O exit -o ControlPath=$socket $user@$host".exec[Exit]()).let(_ => ())

object LocalhostDevice extends BenchmarkDevice:
  def deploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error = ()

  def invoke
    ( path: Path on Local, input: Text, heap: Optional[Text] = Unset,
      cpus: Optional[Int] = Unset, gc: Optional[Text] = Unset )
  :   Text raises Bench.Error =

    val jvm = BenchmarkDevice.options(heap, cpus, gc)

    BenchmarkDevice.staged(input): file =>
      BenchmarkDevice.run(sh"java $jvm -jar $path ${Executor.InputFile} $file", merged = false)

  def undeploy(path: Path on Local, uuid: Uuid): Unit raises Bench.Error = ()
