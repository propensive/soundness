package platformtests

import scala.scalajs.wit
import scala.scalajs.wit.annotation.*
import componentmodel.exports.wasi.cli.Run

import anticipation.*
import contingency.*
import gossamer.*
import murmuration.*
import vacuous.*

import strategies.throwUnsafely

// A component which exports `wasi:cli/run` is given no arguments as a program is, and has no
// status but whether its `run` succeeded. Its arguments are the lines of the variable
// `SUITES_ARGUMENTS`, which is read through ambience's WASI backend, and it fails if any suite
// did not pass.
@WitImplementation
object Main extends Run:
  @WitExport("wasi:cli/run@0.2.0", "run")
  // `scala.Unit` by its own name: the prelude's is an alias, which the WIT code generator
  // does not see through
  def run(): wit.Result[scala.Unit, scala.Unit] =
    import ambience.wasiApis.wasiEnvironmentApi
    import ambience.environments.wasiEnvironment

    val environment: ambience.Environment = summon[ambience.Environment]
    val words: Text = environment.variable(t"SUITES_ARGUMENTS").or(t"")
    val arguments: List[Text] = words.cut(t"\n").filter(_ != t"")

    if Runner(arguments, List.from(Roster.suites)) == 0 then new wit.Ok(()) else new wit.Err(())
