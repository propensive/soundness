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
package urticose

import scala.compiletime.*

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import serpentine.*
import spectacular.*
import symbolism.*
import vacuous.*

object Url:
  given abstractable: HttpUrl is Abstractable across Urls to Text = _.show

  given showable: [scheme <: Label] => Url[scheme] is Showable = url =>
    val auth = url.authority.lay(t"")(t"//"+_.show)
    val rest = t"${url.query.lay(t"")(t"?"+_)}${url.fragment.lay(t"")(t"#"+_)}"
    t"${url.scheme}:$auth${url.location}$rest"

  given encodable: [scheme <: Label] => Url[scheme] is Encodable in Text = _.show

  // `Url` is a plain class, not a case class, so there is no reflection to derive from and no
  // instance would leave it rendering as its `toString`. The canonical URL text shows every
  // part the type carries — scheme, authority, location, query and fragment.
  given inspectable: [scheme <: Label, url <: Url[scheme]] => url is Inspectable =
    showable.text(_)

  given decodable: [scheme <: Label] => (tactic: Tactic[Url.Error])
  =>  ( (Url[scheme] is Decodable in Text)^{tactic} ) =
    value =>
      import Url.Error.Expectation.*

      safely(value.pinpoint(_ == ':')).asMatchable match
        case Zerary(colon) =>
          val text = value.before(colon)
          val scheme = Scheme(text)

          val (pathStart, auth) =
            if value.after(colon).keep(2) == t"//" then
              mitigate:
                case error@Hostname.Error(hostname, reason) =>
                  import error.diagnostics
                  Url.Error(value, colon + 3, Url.Error.Reason.BadHostname(hostname, reason))

                case error@IpAddress.Error(reason) =>
                  import error.diagnostics
                  Url.Error(value, colon + 3, Url.Error.Reason.BadIpv6(reason))

              . protect:
                  val authEnd = safely:
                    value.pinpoint(c => c == '/' || c == '?' || c == '#', colon + 3)

                  . or(value.limit)
                  val hostname = value.segment((colon + 3) till authEnd)
                  (authEnd, hostname.as[Authority])

            else
              (colon + 1, Unset)

          safely(value.pinpoint(_ == '?', pathStart)).asMatchable match
            case Zerary(qmark) =>
              safely(value.pinpoint(_ == '#', qmark + 1)).asMatchable match
                case Zerary(hash) =>
                  Url
                    ( Origin(scheme, auth),
                      value.segment(pathStart till qmark),
                      value.segment((qmark + 1) till hash),
                      value.after(hash) )

                case _ =>
                  Url
                    ( Origin(scheme, auth),
                      value.segment(pathStart till qmark),
                      value.after(qmark),
                      Unset )

            case _ => safely(value.pinpoint(_ == '#', pathStart)).asMatchable match
              case Zerary(hash) =>
                Url
                  ( Origin(scheme, auth),
                    value.segment(pathStart till hash),
                    Unset,
                    value.after(hash) )

              case _ =>
                Url(Origin(scheme, auth), value.from(pathStart), Unset, Unset)

        case _ =>
          abort(Url.Error(value, value.limit - 1, Url.Error.Reason.Expected(Colon)))

  given instantiable: (tactic: Tactic[Url.Error])
  =>  ( (HttpUrl is Instantiable across Urls from Text)^{tactic} ) =
    _.as[HttpUrl]

  // The five components of a URL or of a reference to one, as the pattern of RFC 3986 Appendix B
  // divides it: scheme, authority, path, query and fragment. All but the path may be absent.
  private def components(text: Text)
  :   (Optional[Text], Optional[Text], Text, Optional[Text], Optional[Text]) =

    val hash = text.offsetOf(t"#")
    val fragment: Optional[Text] = hash.let(text.after(_))
    val unfragmented: Text = hash.lay(text)(text.before(_))
    val qmark = unfragmented.offsetOf(t"?")
    val query: Optional[Text] = qmark.let(unfragmented.after(_))
    val hierarchy: Text = qmark.lay(unfragmented)(unfragmented.before(_))
    val slash = hierarchy.offsetOf(t"/")

    // A colon names a scheme only if something precedes it, and no slash does
    val scheme: Optional[Text] = hierarchy.offsetOf(t":").let: colon =>
      if colon.n0 > 0 && slash.lay(true)(colon.n0 < _.n0) then hierarchy.before(colon) else Unset

    val rest: Text = scheme.lay(hierarchy): name => hierarchy.skip(name.length + 1)

    if rest.starts(t"//") then
      val authority: Text = rest.skip(2)
      val pathStart = authority.offsetOf(t"/")
      val host: Text = pathStart.lay(authority)(authority.before(_))
      val path: Text = pathStart.lay(t""): start => authority.skip(start.n0)
      (scheme, host, path, query, fragment)
    else
      (scheme, Unset, rest, query, fragment)

  // The path of a relative-path reference, placed in the directory of the base path (RFC 3986
  // §5.2.3)
  private def merge(authority: Optional[Text], base: Text, path: Text): Text =
    if authority.present && base == t"" then t"/$path"
    else base.offsetOf(t"/", Rtl).lay(path): slash => t"${base.before(slash)}/$path"

  // A path without its `.` and `..` segments, each `..` taking the segment before it too, but
  // never the root of an absolute path (RFC 3986 §5.2.4). A final `.` or `..` leaves the path
  // ending in a slash.
  private def undot(path: Text): Text =
    val absolute = path.starts(t"/")

    def recur(todo: List[Text], done: List[Text]): List[Text] = todo match
      case Nil =>
        done.reverse

      case segment :: more =>
        val dot = segment == t"."
        val dots = segment == t".."

        val kept: List[Text] =
          if dot then done
          else if dots then done match
            case _ :: Nil if absolute => done
            case _ :: prior           => prior
            case Nil                  => done
          else segment :: done

        recur(more, if (dot || dots) && more.nil then t"" :: kept else kept)

    recur(path.cut(t"/"), Nil).join(t"/")

  // A URL's text, put together from its components (RFC 3986 §5.3)
  private def recompose
    ( scheme:    Optional[Text],
      authority: Optional[Text],
      path:      Text,
      query:     Optional[Text],
      fragment:  Optional[Text] )
  :   Text =

    val prefix = t"${scheme.lay(t"") { name => t"$name:" }}${authority.lay(t"")(t"//"+_)}"
    t"$prefix$path${query.lay(t"")(t"?"+_)}${fragment.lay(t"")(t"#"+_)}"

  // UrlError → Url.Error
  object Error:
    given communicable: Reason is Communicable =
      case Reason.Expected(expectation)         => m"$expectation was expected"
      case Reason.BadHostname(hostname, reason) => m"$hostname was not valid because $reason"
      case Reason.BadIpv6(reason)               => m"the IPv6 address is not valid because $reason"

    enum Reason(val number: Int) extends Clarification:
      case Expected(expectation: Expectation)                       extends Reason(1)
      case BadHostname(hostname: Text, reason: Hostname.Error.Reason) extends Reason(2)
      case BadIpv6(reason: IpAddress.Error.Reason)                    extends Reason(3)

    object Expectation:
      given communicable: Expectation is Communicable =
        case Colon           => m"a colon"
        case More            => m"more characters"
        case LowerCaseLetter => m"a lowercase letter"
        case PortRange       => m"a port range"
        case Number          => m"a number"

    enum Expectation:
      case Colon, More, LowerCaseLetter, PortRange, Number

  case class Error(text: Text, offset: Ordinal, reason: Url.Error.Reason)(using Diagnostics)
  extends fulminate.Error(100, 8, reason.number)
    ( m"the URL $text is not valid: $reason at ${offset.n0}" )

  // UrlFragment → Url.Fragment
  object Fragment:
    def apply(value: Text): Url.Fragment = Url.Fragment.Textual(value)
    def apply(value: Int): Url.Fragment = Url.Fragment.Integral(value)

    given text: Substitution[Url.Fragment, Text, "x"] = Url.Fragment.Textual(_)
    given int: Substitution[Url.Fragment, Int, "80"] = Url.Fragment.Integral(_)

    given encodable: [encodable: Encodable in Text] => Substitution[Url.Fragment, encodable, "x"] =
      value => Url.Fragment.Textual(encodable.encode(value))

  enum Fragment:
    case Integral(value: Int)
    case Textual(value: Text)
    case RawTextual(value: Text)

class Url[+protocol <: Label]
  ( val origin:   Origin[protocol],
    val location: Text,
    val query:    Optional[Text] = Unset,
    val fragment: Optional[Text] = Unset )
extends Root(t"${origin.scheme}:${origin.authority.lay(t"")(t"//"+_.show)}$location"):

  type Plane = Www
  type Topic = Zero

  def scheme: Scheme[protocol] = origin.scheme
  def authority: Optional[Authority] = origin.authority
  def requestTarget: Text = location+query.lay(t"")(t"?"+_)
  def host: Optional[Host] = authority.let(_.host)
  def path: Path on Www = location.as[Path on Www]

  // The URL which `reference` refers to when it is found at this URL, by the reference
  // resolution of RFC 3986 §5.2. A reference with a scheme stands for itself; any other takes
  // this URL's scheme, and its authority, path and query in turn, as far as the reference
  // lacks them: a relative path is merged with this URL's path (§5.2.3), and dot segments are
  // removed (§5.2.4). The fragment is always the reference's. Both are taken apart as text, so
  // a `location` which holds a `?query` of its own, as one made from a request target does, is
  // resolved as the URL it shows as.
  def resolve(reference: Text)(using Tactic[Url.Error]): Url[Label] =
    val (scheme0, authority0, path0, query0, _) = Url.components(Url.showable.text(this))
    val (scheme1, authority1, path1, query1, fragment1) = Url.components(reference)

    val target: Text =
      if scheme1.present
      then Url.recompose(scheme1, authority1, Url.undot(path1), query1, fragment1)
      else if authority1.present
      then Url.recompose(scheme0, authority1, Url.undot(path1), query1, fragment1)
      else if path1 == t"" then
        val query2: Optional[Text] = if query1.present then query1 else query0
        Url.recompose(scheme0, authority0, path0, query2, fragment1)
      else if path1.starts(t"/") then
        Url.recompose(scheme0, authority0, Url.undot(path1), query1, fragment1)
      else
        val merged = Url.undot(Url.merge(authority0, path0, path1))
        Url.recompose(scheme0, authority0, merged, query1, fragment1)

    target.as[Url[Label]]
