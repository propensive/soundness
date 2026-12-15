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
package anthology

import anticipation.*
import digression.*
import fulminate.*
import murmuration.fold

object Link:
  object Event:
    given communicable: Link.Event is Communicable =
      case Start            => m"starting linking"
      case Message(message) => m"the linker reported: $message"
      case Linked(path)     => m"linked output written to $path"

  enum Event:
    case Start extends Link.Event, Log.Compiler
    case Message(message: Text) extends Link.Event, Log.Compiler
    case Linked(path: Text) extends Link.Event, Log.Compiler

  // LinkError → Link.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Failed(trace: StackTrace)                  extends Reason(1)
      case NoEntryPoint                               extends Reason(3)
      case ManyEntryPoints                            extends Reason(4)
      case NoPath(source: Text, target: Text)         extends Reason(5)
      case AmbiguousPath(source: Text, target: Text)  extends Reason(6)
      case InapplicableSetting                        extends Reason(7)
      case DuplicateEdge(source: Text, target: Text)  extends Reason(8)
      case CyclicToolchain                            extends Reason(9)
      case UnexpectedInput(format: Text)              extends Reason(10)
      case CompilationFailed(notices: List[Compiler.Notice])   extends Reason(11)
      case MissingSetting(name: Text)                 extends Reason(12)
      case Packaging(detail: Text)                    extends Reason(13)
      case CompilerCrash                              extends Reason(14)
      case CompilerUnusable(detail: Text)             extends Reason(15)

    given communicable: Reason is Communicable =
      case Reason.Failed(_)       => m"the linker terminated abnormally"
      case Reason.NoEntryPoint    => m"the artifact requires exactly one entry point"
      case Reason.ManyEntryPoints => m"an executable JAR permits at most one entry point"

      case Reason.NoPath(source, target) =>
        m"the toolchain has no path from $source to $target"

      case Reason.AmbiguousPath(source, target) =>
        m"""
          the toolchain has several shortest paths from $source to $target, so an intermediate
          format must be produced explicitly
        """

      case Reason.InapplicableSetting =>
        m"a setting applies to no format produced on the path"

      case Reason.DuplicateEdge(source, target) =>
        m"the toolchain declares more than one edge from $source to $target"

      case Reason.CyclicToolchain => m"the toolchain's edges form a cycle"

      case Reason.UnexpectedInput(format) =>
        m"the tool producing $format cannot consume the content it was given"

      case Reason.CompilationFailed(notices) =>
        val errors: Int = notices.fold(0): (count, notice) =>
          if notice.importance == Compiler.Importance.Error then count + 1 else count

        m"compilation failed with $errors errors"

      case Reason.MissingSetting(name)      => m"the setting $name is required but unspecified"
      case Reason.Packaging(detail)         => m"packaging failed: $detail"
      case Reason.CompilerCrash             => m"the compiler crashed"
      case Reason.CompilerUnusable(detail)  => m"the compiler could not be run: $detail"

  case class Error(reason: Link.Error.Reason)(using Diagnostics)
  extends fulminate.Error(137, 1, reason.number)(m"linking failed because $reason")
