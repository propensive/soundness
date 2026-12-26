package platformtests

import scala.scalajs.wit
import scala.scalajs.wit.annotation.*
import componentmodel.exports.wasi.cli.Run

import anticipation.*
import contingency.*
import gossamer.*
import murmuration.*
import vacuous.*
import xenophile.*
import soundness.call

import strategies.throwUnsafely

// A component which exports `wasi:cli/run` has no `main` to be given arguments, and no status
// but whether its `run` succeeded. Its arguments are asked of `wasi:cli/environment`: those
// wasmtime was given after the component, or else the lines of the variable
// `SUITES_ARGUMENTS`. It fails if any suite did not pass.
@WitImplementation
object Main extends Run:
  // The component's standard output, through turbulence's WASI backend: a write there is
  // `blocking-write-and-flush`, which has left the component when it returns, and which takes
  // no more than 4096 bytes at once, so a longer frame is written in parts.
  private def frames(): Data => Unit =
    import turbulence.wasiApis.wasiCliApi
    import turbulence.stdios.wasiStdio
    import termcapDefinitions.basicTermcap

    val output: java.io.PrintStream = summon[turbulence.Stdio].out
    java.lang.System.setOut(java.lang.System.err)

    frame =>
      val bytes: scala.Array[Byte] = Array.unsafeJvm(frame)
      var offset: Int = 0

      while offset < bytes.length do
        val count: Int = (bytes.length - offset).min(4096)
        output.write(bytes, offset, count)
        offset += count

  @WitExport("wasi:cli/run@0.2.0", "run")
  // `scala.Unit` by its own name: the prelude's is an alias, which the WIT code generator
  // does not see through
  def run(): wit.Result[scala.Unit, scala.Unit] =
    import ambience.wasiApis.wasiEnvironmentApi
    import ambience.environments.wasiEnvironment

    val environment: ambience.Environment = summon[ambience.Environment]

    // What follows the component on wasmtime's command line, after the component's own name;
    // or, with nothing there, the lines of the variable
    val passed: List[Text] =
      Foreign["environment", Wit].`get-arguments`.call[List[Text]]() match
        case _ :: rest => rest
        case _         => Nil

    val arguments: List[Text] = passed match
      case _ :: _ => passed
      case _      => environment.variable(t"SUITES_ARGUMENTS").or(t"").cut(t"\n").filter(_ != t"")

    val status: Int = arguments match
      case t"--frames" :: _ =>
        scala.Console.withOut(java.lang.System.err.nn)(Runner(arguments, List.from(Roster.suites), frames))

      case _ =>
        Runner(arguments, List.from(Roster.suites), frames)

    if status == 0 then new wit.Ok(()) else new wit.Err(())
