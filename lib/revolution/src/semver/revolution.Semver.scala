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
package revolution

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import kaleidoscope.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import errorDiagnostics.stackTracesDiagnostics

object Semver:
  // Two versions which differ only in their build metadata are one version, as the
  // specification has it. An identifier is told from another by whether it is a number.
  given discernible: Semver is Discernible =
    Discernible.by[Semver](_.major, _.minor, _.patch, _.prerelease.map(identifier))

  private def identifier(element: Long | Text): (Boolean, Long, Text) = element.absolve match
    case number: Long => (true, number, "".tt)
    case text: Text   => (false, 0L, text)

  given encodable: Semver is Encodable in Text =
    semver =>
      extension (element: Long | Text) def text: Text = element.absolve match
        case text: Text => text
        case long: Long => long.show

      val prerelease =
        if semver.prerelease.nil then t"" else t"-"+semver.prerelease.map(_.text).join(t".")

      val build = if semver.build.nil then t"" else t"+"+semver.build.map(_.text).join(t".")

      t"${semver.major}.${semver.minor}.${semver.patch}$prerelease$build"

  given showable: Semver is Showable = encodable.encoded(_)

  given decodable: (tactic: Tactic[Semver.Error]) => ((Semver is Decodable in Text)^{tactic}) =
    text =>
      text match
        case r"$major([0-9]+)\.$minor([0-9]+)\.$patch([0-9]+)$prerelease(-[^\+]+)?$build(\+.+)?" =>
          val prerelease2: List[Text] = prerelease.let(_.skip(1).cut(t".")).or(Nil)
          val build2: List[Text] = build.let(_.skip(1).cut(t".")).or(Nil)

          if prerelease == t"-" || build == t"+" then
            raise(Semver.Error(text, Semver.Error.Reason.EmptyIdentifier))

          for
            extra   <- List(prerelease2, build2)
            element <- extra
          do element match
            case r"0[0-9]+"       => raise(Semver.Error(text, Semver.Error.Reason.LeadingZero))
            case r"[0-9A-Za-z-]+" => ()
            case _                => raise(Semver.Error(text, Semver.Error.Reason.InvalidCharacter))

          val prerelease3: List[Text | Long] = prerelease2.map: element =>
            safely(element.as[Long]).or(element)

          val build3: List[Text | Long] = build2.map: element =>
            safely(element.as[Long]).or(element)

          mitigate:
            case Number.Error(_, _, _) => Semver.Error(text, Semver.Error.Reason.BadFormat)

          . protect:
              val major2 = major.as[Long]

              if major.starts(t"0") && major2 != 0
              then raise(Semver.Error(text, Semver.Error.Reason.LeadingZero))

              val minor2 = minor.as[Long]

              if minor.starts(t"0") && minor2 != 0
              then raise(Semver.Error(text, Semver.Error.Reason.LeadingZero))

              val patch2 = patch.as[Long]

              if patch.starts(t"0") && patch2 != 0
              then raise(Semver.Error(text, Semver.Error.Reason.LeadingZero))

              new Semver(major2, minor2, patch2, prerelease3, build3)

        case _ =>
          abort(Semver.Error(text, Semver.Error.Reason.BadFormat))

  given comparable: Semver is Comparable = Comparable.less: (left, right) =>
    def compare(left0: List[Long | Text], right0: List[Long | Text]): Boolean =
      val left = left0.stdlib
      val right = right0.stdlib

      if left.isEmpty && right.isEmpty then false
      else if left.isEmpty then true
      else if right.isEmpty then false
      else
        val lh = left.head
        val rh = right.head
        val lts = left.tail.to(List)
        val rts = right.tail.to(List)

        lh.absolve match
          case lh: Text => rh.absolve match
            case rh: Long => false
            case rh: Text => if lh == rh then compare(lts, rts) else lh.s.compareTo(rh.s) < 0

          case lh: Long => rh.absolve match
            case rh: Text => true
            case rh: Long => if lh == rh then compare(lts, rts) else lh < rh

    if left.major == right.major then
      if left.minor == right.minor then
        if left.patch == right.patch then
          if left.prerelease.nil then false
          else if right.prerelease.nil then true
          else compare(left.prerelease, right.prerelease)
        else
          left.patch < right.patch
      else
        left.minor < right.minor
    else
      left.major < right.major

  // SemverError → Semver.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case BadFormat        extends Reason(1)
      case EmptyIdentifier  extends Reason(2)
      case LeadingZero      extends Reason(3)
      case InvalidCharacter extends Reason(4)
      case Negative         extends Reason(5)

    given communicable: Reason is Communicable =
      case Reason.BadFormat        => m"the string did not match the SemVer 2.0 grammar"
      case Reason.EmptyIdentifier  => m"a prerelease or build identifier was empty"
      case Reason.LeadingZero      => m"a numeric identifier had a leading zero"
      case Reason.InvalidCharacter => m"an identifier contained a character outside `[0-9A-Za-z-]`"
      case Reason.Negative         => m"a version number or a numeric identifier was negative"

  case class Error(version: Text, reason: Semver.Error.Reason)(using Diagnostics)
  extends fulminate.Error(97, 1, reason.number)
    ( m"$version is not a valid semantic version because $reason" )

  // A version is valid by construction: its numbers are not negative, and each identifier is
  // one the grammar admits. The decoder and the `v"…"` literal have checked as much already, and
  // construct theirs with `unchecked`.
  def apply
    ( major:      Long,
      minor:      Long,
      patch:      Long,
      prerelease: List[Long | Text] = Nil,
      build:      List[Long | Text] = Nil )
  :   Semver raises Semver.Error =

    val semver = new Semver(major, minor, patch, prerelease, build)
    def fail(reason: Error.Reason): Unit = raise(Error(encodable.encoded(semver), reason))

    if major < 0 || minor < 0 || patch < 0 then fail(Error.Reason.Negative)

    for
      identifiers <- List(prerelease, build)
      identifier  <- identifiers
    do identifier.absolve match
      case number: Long => if number < 0 then fail(Error.Reason.Negative)

      case text: Text => text match
        case r"0[0-9]+"       => fail(Error.Reason.LeadingZero)
        case r"[0-9A-Za-z-]+" => ()
        case r""              => fail(Error.Reason.EmptyIdentifier)
        case _                => fail(Error.Reason.InvalidCharacter)

    semver

  private[revolution] def unchecked
    ( major:      Long,
      minor:      Long,
      patch:      Long,
      prerelease: List[Long | Text],
      build:      List[Long | Text] )
  :   Semver =

    new Semver(major, minor, patch, prerelease, build)

case class Semver private[revolution]
  ( major:      Long,
    minor:      Long,
    patch:      Long,
    prerelease: List[Long | Text],
    build:      List[Long | Text] ):

  def development: Boolean = major == 0
  def release: Semver = new Semver(major, minor, patch, Nil, Nil)

  def compatibility(right: Semver): Compatibility =
    if !prerelease.nil || !right.prerelease.nil then Compatibility.Breaking
    else if major == 0 || right.major == 0 || major != right.major then Compatibility.Breaking
    else if minor < right.minor then Compatibility.Additions
    else if minor > right.minor then Compatibility.Breaking
    else if patch != right.patch then Compatibility.Internal
    else Compatibility.Unchanged

  def next(api: Compatibility): Semver =
    import Compatibility.*

    api match
      case Breaking =>
        if major == 0 then new Semver(0, minor + 1, 0, Nil, Nil)
        else new Semver(major + 1, 0, 0, Nil, Nil)

      case Additions => new Semver(major, minor + 1, 0, Nil, Nil)
      case Internal  => new Semver(major, minor, patch + 1, Nil, Nil)
      case Unchanged => new Semver(major, minor, patch + 1, Nil, Nil)
