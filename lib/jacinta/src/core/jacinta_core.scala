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
package jacinta

import scala.language.dynamics
import scala.language.experimental.pureFunctions

import anticipation.*
import contextual.*
import gossamer.*
import prepositional.*
import vacuous.*
import wisteria.*

// `Bcd` lives in hypotenuse now; re-exported so every file in package `jacinta` still sees it.
export hypotenuse.Bcd

extension (inline context: StringContext)
  transparent inline def j: Interpolation = interpolation[Json](context)
  transparent inline def jp: Interpolation = interpolation[JsonPointer](context)

package formatting:
  given indentedJsonFormatting: Json.Formatting =
    Json.Formatting(t"  ", trailingNewline = false)

  given compactJsonFormatting: Json.Formatting = Json.Formatting(Unset, trailingNewline = false)

package discriminables:
  given jsonByTypeDiscriminable: [value] => value is Discriminable in Json =
    Json.discriminatedUnion[value]("type")

  given jsonByKindDiscriminable: [value] => value is Discriminable in Json =
    Json.discriminatedUnion[value]("kind")

  // `{"Circle": {"radius": 1.0}}` — the streaming-friendliest shape: the
  // tag is always the first token of the value.
  given jsonWrapperDiscriminable: [value] => value is Discriminable in Json =
    Json.DiscriminantWrapper[value]()

  // `{"type": "Circle", "value": {"radius": 1.0}}`
  given jsonEnvelopeDiscriminable: [value] => value is Discriminable in Json =
    Json.DiscriminantEnvelope[value]("type", "value")

// Whether the JSON parser searches what is left of a long string with vectors (see
// `Json.Tuning`). Scalar is the default; `scalarJsonParsing` restores it within a scope which
// has imported `simdJsonParsing`.
package performanceTuning:
  given simdJsonParsing:   Json.Tuning = Json.Tuning.Simd
  given scalarJsonParsing: Json.Tuning = Json.Tuning.Scalar

  // Whether a large document which is all in memory is read by several threads at once (see
  // `Json.Parallelism`). It is not, by default; `parallelJsonParsing` divides one among the
  // processors, as tasks of the `Monitor` in scope, and `sequentialJsonParsing` restores the
  // default within a scope which has imported it.
  given parallelJsonParsing: (monitor: parasite.Monitor^, probate: parasite.Probate.Shared)
  =>  ( Json.Parallelism^{monitor, probate} ) =
    Json.Parallelism()

  given sequentialJsonParsing: Json.Parallelism = Json.Parallelism.Sequential

// How two `Json` values are compared, other than as the JSON values they are.
package equalities:
  // A number is what it is held as — an integer, a floating-point number, or the digits it
  // was written with — and an object is its members in the order they are in.
  given representationalJsonEquality: Json is Discernible =
    Discernible.by[Json]: json => Json.form(json.root, false)

package numberModes:
  given fullNumberMode:   Json.NumberMode = Json.NumberMode.Full
  given bcdNumberMode:    Json.NumberMode = Json.NumberMode.Bcd
  given doubleNumberMode: Json.NumberMode = Json.NumberMode.Double

// How an `Optional` or `Option` field reads an absent key, a JSON `null`, or a value its inner
// decoder rejects: lenient yields `Unset`/`None`, strict raises `Json.Error`. Absent keys and
// nulls are lenient by default; faults are strict.
package optionalityOptions:
  import distillate.Decodable.{Absence, Nullity, Fault}

  given strictJsonAbsence:  Absence in Json = Absence(true)
  given lenientJsonAbsence: Absence in Json = Absence(false)
  given strictJsonNulls:    Nullity in Json = Nullity(true)
  given lenientJsonNulls:   Nullity in Json = Nullity(false)
  given strictJsonFaults:   Fault in Json   = Fault(true)
  given lenientJsonFaults:  Fault in Json   = Fault(false)
