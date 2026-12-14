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
package eucalyptus

import scala.caps
import scala.language.experimental.pureFunctions

import ambience.Vm
import anticipation.*
import denominative.*
import digression.*
import parasite.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*
import zephyrine.*

object Logger:
  // Every construction site (a `Codepoint`) owns exactly one spool + writer daemon for each
  // destination it is given, so a `given` re-evaluated on each summon (a context-parameterised
  // given is a method, not a lazy val) reuses the same resource instead of leaking a fresh thread
  // per log call, while a site which makes loggers for several destinations gets one spool each.
  //
  // A destination may be of any type, so it is keyed by its own `equals`.
  private val registry: Registry.Shared[(Codepoint, Any), Relay[?]] =
    given destination: (Any is Discernible) =
      scala.Universal.cast[Any is Discernible](proscenium.Equatable.Universal)

    Registry.Shared()

  def apply[eventType, loggingType, format, target]
    ( destination: target,
      level:       Log.Level               = Log.Level.Info,
      name:        Optional[Text]      = Unset,
      categories:  Set[Log.Category]   = Set() )
    ( using inscribable: (loggingType is Inscribable in format)^,
            writable:    (target is Writable by (Array[format]^{}))^,
            addressable: (Array[format]^{}) is Addressable,
            buffering:   Buffering,
            monitor:     Monitor,
            codepoint:   Codepoint,
            probate:     Probate )
  :   Logger[eventType, loggingType] =

    val spool: Relay[format] =
      Universal.cast[Relay[format]]:
        registry: registry =>
          registry.establish((codepoint, destination)):
            establish[format, target](destination)
              ( using writable, addressable, buffering, monitor, codepoint, probate )

    // The enqueue closure retains the formatter and writer, whose lifetime is the global
    // spool registry's (application-wide, by design of the shared-spool scheme); laundered
    // pure so `Logger` instances remain plain values.
    val enqueue: (loggingType, Log.Level, Long) -> Unit =
      // [registry-lifetime] enqueue closure retains writer of global spool registry
      caps.unsafe.unsafeAssumePure: (message, level, timestamp) =>
        spool.put(inscribable.formatter(message, level, timestamp))

    new Logger(level, categories, enqueue)

  // The write runs in a fire-and-forget daemon. A daemon body is hygienic — it cannot capture an
  // enclosing handler to discharge a write failure — so it handles its own errors: a
  // `Truncation.Error` ends the current stream, and the loop re-establishes a fresh `spool.stream`
  // from the same queue, so one failure does not permanently silence the logger. The loop ends only
  // once the spool is stopped.
  private def establish[format, target]
    ( destination: target )
    ( using writable:    (target is Writable by (Array[format]^{}))^,
            addressable: (Array[format]^{}) is Addressable,
            buffering:   Buffering,
            monitor:   Monitor,
            codepoint: Codepoint,
            probate:   Probate )
  :   Relay[format] =

    val stopped: Atomic[Boolean] = Atomic(false)

    // The daemon body must stay capture-free (hygienic, see above); the writer's lifetime is
    // the global spool registry's, so it is laundered pure for use inside the daemon.
    // [registry-lifetime] writer laundered for daemon; lifetime of global spool registry
    val writable0: target is Writable by (Array[format]^{}) = caps.unsafe.unsafeAssumePure(writable)
    val addressable0: (Array[format]^{}) is Addressable = addressable

    Relay[format]().tap: spool =>
      daemon:
        while !stopped() do
          try writable0.write(destination, spool.stream(using addressable0))
          catch case _: Truncation.Error => ()

      Vm.intercept[Shutdown]:
        stopped() = true
        spool.stop()

class Logger[-eventType, loggingType] private
  ( threshold:  Log.Level,
    categories: Set[Log.Category],
    enqueue:    (loggingType, Log.Level, Long) -> Unit )
extends LogSink[eventType, loggingType]:

  def accepts(level: Log.Level): Boolean = level.ordinal >= threshold.ordinal

  // With no categories configured, record everything (the level threshold is the only filter);
  // otherwise record only events whose runtime type mixes in one of the selected categories.
  override def admits(event: eventType): Boolean =
    categories.nil || categories.exists(_.reference.isInstance(event))

  def submit(level: Log.Level, timestamp: Long, message: loggingType): Unit =
    enqueue(message, level, timestamp)
