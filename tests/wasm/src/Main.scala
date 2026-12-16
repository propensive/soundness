package e2e

import scala.scalajs.wit
import scala.scalajs.wit.annotation.*
import componentmodel.exports.wasi.cli.Run

import anticipation.*
import contingency.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

import strategies.throwUnsafely

// The wasm e2e component `etc/ci/wasm-e2e.sh` drives under wasmtime. One reachable `@WitExport`
// keeps the whole surface out of DCE: every scenario below goes through one `.wasi` backend's
// deferred `invoke` machinery, so linking this component (and running each scenario) regression-
// tests the WIT ABI of all seven backends. The scenario is selected with `--env SCENARIO=…`,
// which itself exercises ambience's environment backend.
@WitImplementation
object Main extends Run:

  private def scenarioEnv(): ambience.Environment =
    import ambience.wasiApis.wasiEnvironmentApi
    import ambience.environments.wasiEnvironment
    summon[ambience.Environment]

  private def stdio(scenario: Text): Unit =
    import turbulence.Stdio, turbulence.wasiApis.wasiCliApi
    import turbulence.stdios.wasiStdio
    import anticipation.termcapDefinitions.basicTermcap

    val io = summon[Stdio]
    val buffer = new scala.Array[Byte](256)
    val count = io.in.read(buffer, 0, buffer.length)
    val received = if count <= 0 then "<no input>" else new String(buffer, 0, count, "UTF-8").trim.nn
    io.print(("echo: " + received + "\n").tt)
    io.printErr(("stderr: " + received + "\n").tt)

  private def clock(): Unit =
    import aviation.monotonic, aviation.wasiApis.wasiClockApi
    import aviation.clocks.wasiMonotonicClock

    val first = monotonic()
    val second = monotonic()
    System.out.nn.println("clock: ok")

  private def random(): Unit =
    import capricious.{arbitrary, stochastic}, capricious.wasiApis.wasiRandomApi
    import proscenium.!=
    import capricious.randomization.wasiRandomization

    stochastic:
      val first = arbitrary[Long]()
      val second = arbitrary[Long]()
      System.out.nn.println(if first != second then "random: ok" else "random: suspicious")

  private def fs(): Unit =
    import galilei.{FilesystemBackend, Linux, OpenFlag}, galilei.wasiApis.wasiFilesystemApi
    import galilei.filesystemBackends.wasiFilesystem
    import serpentine.*

    val backend: FilesystemBackend on Linux = galilei.filesystemBackends.wasiFilesystem[Linux]

    // This app is compiled without the `proscenium` root import, so the instance its repeated
    // parameter is received through is named here.
    import proscenium.listGatherable

    def path(parts: Text*): Path on Linux = Path[Linux, Text, Tuple](t"/", parts.reverse)

    backend.createDirectory(path(t"work", t"sub"), Unset)
    val file = path(t"work", t"sub", t"probe.txt")
    val payload: Data = proscenium.Array.unsafeFrozen("wasm e2e probe".getBytes("UTF-8").nn)

    backend.open(file, proscenium.List(OpenFlag.Write, OpenFlag.Create), Unset): handle =>
      handle.writer(proscenium.Chain(payload))

    val content: Text = backend.open(file, proscenium.List(OpenFlag.Read), Unset): handle =>
      handle.reader().map(_.utf8).join

    System.out.nn.println("fs: " + content.s)

  private def tcp(environment: ambience.Environment): Unit =
    import coaxial.Socket, coaxial.wasiApis.wasiSocketsApi
    import coaxial.socketBackends.wasiSockets
    import urticose.{Endpoint, Port, Tcp}

    val port = environment.variable(t"PORT").or(t"9099").s.toInt
    val backend = summon[Socket.Backend]
    val endpoint = Endpoint("127.0.0.1".tt, Port.unsafe[Tcp](port))

    val exchange = backend.dialTcp(endpoint, Unset, proscenium.Nil)
    System.out.nn.println("tcp: connected")
    backend.hangUp(exchange)

  private def http(environment: ambience.Environment): Unit =
    import telekinesis.Http, telekinesis.wasiApis.wasiHttpApi
    import telekinesis.httpBackends.wasiHttp
    import zephyrine.Stream

    val url = environment.variable(t"URL").or(t"http://example.com/")
    val backend = summon[Http.Backend]
    val empty: zephyrine.Stream.Source[anticipation.Data] = new zephyrine.Stream.Source[anticipation.Data]:
      def apply()(using contingency.Tactic[zephyrine.Truncation.Error])
      :   (Stream[anticipation.Data] over zephyrine.Credit)^ =

        Stream(Iterator.empty[anticipation.Data])

    val response = backend.request(url, Http.Get, proscenium.Nil, empty)
    System.out.nn.println("http: " + response.status.code)

  @WitExport("wasi:cli/run@0.2.0", "run")
  def run(): wit.Result[Unit, Unit] =
    try
      val environment = scenarioEnv()
      val scenario = environment.variable(t"SCENARIO").or(t"none")

      scenario.s match
        case "stdio"  => stdio(scenario)
        case "clock"  => clock()
        case "random" => random()
        case "fs"     => fs()
        case "tcp"    => tcp(environment)
        case "http"   => http(environment)
        case other    => System.out.nn.println("unknown scenario: " + other)

      new wit.Ok(())
    catch
      case throwable: Throwable =>
        System.out.nn.println("EXCEPTION: " + scala.Universal.getClass(throwable).getName + ": " + throwable.getMessage)
        throwable.getStackTrace.nn.take(12).foreach { e => System.out.nn.println("  at " + e) }
        new wit.Err(())
