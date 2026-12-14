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
package gesticulate

import anticipation.*
import prepositional.*
import turbulence.*
import vacuous.*
import zephyrine.*

// What a successful `Media["…"](detection)` pattern binds: evidence of what was established about
// the content that was matched. A `Detection of "image/gif" under Detection.Likely to (Raster in
// Gif)` says that the content was detected as `image/gif`, with a certainty of `Likely`, and
// that it is read as a `Raster in Gif`. A method may demand a certainty of its parameter:
// `Detection of "application/json" under (? <: Detection.Likely)`.
//
// The content itself stays with the code that matched it, at the position where it was found: a
// cursor is exclusive, so a detection cannot hold a second way to read it. `read` decodes the
// cursor as the type the detection names.
object Detection:
  // How much a detection has established, as a lattice in which a stronger claim is a subtype of
  // a weaker one, so "at least `Likely`" is written `under (? <: Detection.Likely)`.
  //
  // The level is fixed by what was examined:
  //
  // - `Plausible`: what was examined is merely consistent with the format — either because the
  //   format designates no identifying structure (a leading `{` opens JSON, but other formats
  //   legitimately begin the same way), or because it does but the access at hand cannot reach
  //   it (a ZIP file's index is at its end, out of a forward stream's reach).
  // - `Likely`: the structure which the format's specification designates as identifying was
  //   examined, where the specification locates it, and found — a reserved signature at a fixed
  //   offset, or a ZIP file's end-of-central-directory record. A false positive needs
  //   coincidence or forgery. Nothing is claimed about the rest of the content being well-formed.
  // - `Certain`: the whole content was validated.
  sealed trait Plausible
  sealed trait Likely extends Plausible
  sealed trait Certain extends Likely

  final class Bound[media <: Label, limit <: Plausible, result](name: Text) extends Detection:
    type Topic = media
    type Limit = limit
    type Result = result

    def mediaType: MediaType = Media.unsafeParse(name)(using Unsafe)

trait Detection extends Topical, Limited, Resultant:
  type Topic <: Label
  type Limit <: Detection.Plausible

  def mediaType: MediaType

  // Reads the whole of `cursor`, from where it stands, as the type this detection names.
  def read(cursor: Cursor[Data, {}]^)(using aggregable: (Result is Aggregable by Data)^): Result =
    aggregable.accept(streamOf(cursor))
