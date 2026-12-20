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
package galilei

import anticipation.*
import aperture.*
import gossamer.*
import rudiments.*
import vacuous.*

// The process-global register of open directory scopes, acquired when a directory is opened
// and released when its scope ends. Conflicts are detected on the real (symlink-resolved)
// path, over subtree overlap: any number of overlapping `Read` and `Write` opens may coexist,
// but an `Exclusive` open conflicts with any other open of an overlapping subtree. No type
// system can see that two independently-opened handles denote overlapping trees, so this is
// checked at runtime, at the `open` call — the one place a conflict can be acted upon.
//
// This arbitrates only between scopes within one JVM: it says nothing about other processes
// (OS advisory locks may complement it later), and file opens do not yet participate.
@unexported
object AccessRegister:
  // `range` is the locked byte range for a `Slice` open; a whole-entry registration has none,
  // and overlaps every range.
  private case class Registration(real: Text, atoms: Set[Mode], range: Optional[(Long, Long)])
  derives Discernible

  private val mutex: Mutex = Mutex()
  // A registration has been released, so a conflict may be gone.
  private val released: Mutex.Condition = mutex.condition()

  // [synchronized] object-level registration list
  @scala.caps.unsafe.untrackedCaptures
  private var registrations: List[Registration] = Nil

  // The registered form of a file's path: its real path, so that two routes to one file register
  // as the same file; a file about to be created cannot be resolved, so it falls back to its
  // normalized absolute form.
  private[galilei] def key(path: java.nio.file.Path): Text =
    try pathText(path.toRealPath().nn)
    catch case _: Exception => pathText(path.toAbsolutePath.nn.normalize.nn)

  // The filesystem root would defeat the `+ "/"` prefix test, so it is normalized to empty.
  private def normalize(real: Text): Text = if real == t"/" then t"" else real

  private def overlapping(left: Text, right: Text): Boolean =
    left == right || left.starts(t"$right/") || right.starts(t"$left/")

  private def rangesOverlap(left: Optional[(Long, Long)], right: Optional[(Long, Long)])
  :   Boolean =

    left.lay(true): (leftOffset, leftSize) =>
      right.lay(true): (rightOffset, rightSize) =>
        leftOffset < rightOffset + rightSize && rightOffset < leftOffset + leftSize

  def acquire(real: Text, atoms: Set[Mode], range: Optional[(Long, Long)] = Unset): Boolean =
    mutex:
      val real2 = normalize(real)

      val conflict = registrations.exists: registration =>
        overlapping(real2, registration.real) &&
          rangesOverlap(range, registration.range) &&
          (atoms.has(Exclusive) || registration.atoms.has(Exclusive))

      if conflict then false else
        registrations ::= Registration(real2, atoms, range)
        true

  // The blocking variant (issue #566): waits until no conflicting registration remains,
  // rather than failing. In-process waiters are woken by `release`; fairness is the
  // mutex's, which suffices for scope-shaped holds.
  def acquireAwait(real: Text, atoms: Set[Mode], range: Optional[(Long, Long)] = Unset)
  :   Unit =

    mutex:
      released.until(acquire(real, atoms, range))

  def release(real: Text, atoms: Set[Mode], range: Optional[(Long, Long)] = Unset): Unit =
    mutex:
      val real2 = normalize(real)

      def remove(list: List[Registration]): List[Registration] = list.absolve match
        case Nil                                                       => Nil
        case head :: tail if head == Registration(real2, atoms, range) => tail
        case head :: tail                                              => head :: remove(tail)

      registrations = remove(registrations)
      released.broadcast()
