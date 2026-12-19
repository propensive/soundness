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

import java.io as ji

import scala.compiletime.asMatchable
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hieroglyph.*, textMetrics.uniformMetric
import hypotenuse.*
import prepositional.*
import rudiments.*
import spectacular.*
import vacuous.*

import IpAddress.Error.Reason, Reason.*
import denominative.*
import symbolism.*
import murmuration.to
import proscenium.dysasymptotics.linearSize

object internal:
  // Resolve `Ipv4` to the nested opaque type directly rather than via the
  // package-level re-export; exporting `Ipv4.Subnet` (whose field is typed `Ipv4`)
  // would otherwise create a cross-file cycle through that re-export.
  import Opaques.Ipv4

  private lazy val serviceNames: Map[(Boolean, Text), Int] =
    val stream =
      Optional(runtimeClass(this).getResourceAsStream("/urticose/service-names-port-numbers.csv"))
      . or:
        safely:
          val uri =
            new java.net.URI
              ( "https://www.iana.org/assignments/service-names-port-numbers/" +
                "service-names-port-numbers.csv" )

          uri.toURL().nn.openStream().nn: ji.InputStream

      . or:
          panic(m"could not read /urticose/service-names-port-numbers.csv from classpath")

    val lines: Iterator[List[Text]]^ =
      Iterator.from(scala.io.Source.fromInputStream(stream).getLines()).map(_.tt).map(_.cut(t","))

    // Each CSV row is `name,port,protocol,…`; rows which are too short, name a transport other
    // than TCP or UDP, or carry an unparseable port number, contribute nothing.
    def entries(row: List[Text]): List[((Boolean, Text), Int)] = row match
      case name :: port :: protocol :: _ =>
        safely:
          if protocol == t"tcp" then List((true, name) -> port.as[Int])
          else if protocol == t"udp" then List((false, name) -> port.as[Int])
          else Nil

        . or(Nil)

      case _ =>
        Nil

    lines.flatMap(entries(_)).to[List].to[Map]

  object Opaques:
    opaque type Ipv4 <: Matchable = Int
    opaque type MacAddress <: Matchable = Long
    opaque type DnsLabel = anticipation.Text
    opaque type Port <: Port.Type = Int & Port.Type

    object DnsLabel:
      given showable: DnsLabel is Showable = identity(_)
      given discernible: DnsLabel is Discernible = summon[Text is Discernible]

      def apply(text: Text): DnsLabel = text

    extension (label: DnsLabel)
      def text: Text = label

    object Ipv4:
      object Subnet:
        // The prefix is shown as a number by name: here, inside `Ipv4`'s companion, an `Int` is
        // an `Ipv4`, and `Ipv4.showable` would show it as an address.
        given showable: Ipv4.Subnet is Showable = subnet =>
          t"${subnet.ipv4}/${java.lang.Integer.toString(subnet.size).nn.tt}"

        given inspectable: [subnet <: Ipv4.Subnet] => subnet is Inspectable = showable.text(_)
        given encodable: Ipv4.Subnet is Encodable in Text = _.show
        given decodable: (tactic: Tactic[IpAddress.Error])
        =>  ( (Ipv4.Subnet is Decodable in Text)^{tactic} ) =
          parse(_)

        def parse(text: Text): Ipv4.Subnet raises IpAddress.Error =
          text.cut(t"/") match
            case List(address, prefixText) =>
              val size = subnetPrefix(prefixText, 32)(Ipv4SubnetPrefixOutOfRange(_))
              masked(Ipv4.parse(address), size)

            case other =>
              abort(IpAddress.Error(SubnetWrongFormat(other.size)))

        // The subnet of a prefix length which is known to be in range, with the host bits
        // cleared; it is what every way of making a subnet comes to, once the length has been
        // checked. A shift is taken modulo 32, so the mask of a `/0` subnet is written out.
        private[urticose] def masked(ipv4: Ipv4, size: Int): Subnet =
          new Subnet(if size <= 0 then 0 else ipv4 & (-1 << (32 - size)), size)

        // The subnet of a prefix length which is not known until the program runs.
        def checked(ipv4: Ipv4, size: Int): Subnet raises IpAddress.Error =
          if !(0 <= size <= 32) then abort(IpAddress.Error(Ipv4SubnetPrefixOutOfRange(size)))
          else masked(ipv4, size)

        // A prefix length which is written as a literal is checked as the code compiles, and
        // needs no `Tactic`; any other is checked as `checked` does, and needs one.
        inline def apply(ipv4: Ipv4, inline size: Int): Subnet =
          ${internal.ipv4Subnet('ipv4, 'size)}

      // The constructor is private, so that a subnet's prefix length is always in range, and
      // the bits below it are always clear.
      case class Subnet private (ipv4: Ipv4, size: Int) derives Discernible:
        def has(address: Ipv4): Boolean = Subnet.masked(address, size).ipv4 == ipv4

      inline given underlying: Underlying[Ipv4, Int] = !!

      // An address is its 32 bits, so it is compared as that `Int`.
      given discernible: Ipv4 is Discernible = summon[Int is Discernible]

      given showable: Ipv4 is Showable = ip => t"${ip.byte0}.${ip.byte1}.${ip.byte2}.${ip.byte3}"

      // Dotted-quad notation identifies an IPv4 address on sight, so inspection needs no
      // decoration to distinguish it; without an instance it would render as the `Int` it
      // erases to. Referenced by name rather than summoned, as in `Ipv6.Subnet` below.
      given inspectable: [ipv4 <: Ipv4] => ipv4 is Inspectable = showable.text(_)

      given encodable: Ipv4 is Encodable in Text = _.show
      given decodable: (tactic: Tactic[IpAddress.Error])
      =>  ( (Ipv4 is Decodable in Text)^{tactic} ) =
        parse(_)

      lazy val Localhost: Ipv4 = apply(127, 0, 0, 1)

      def apply(int: Int): Ipv4 = int

      def apply(byte0: Int, byte1: Int, byte2: Int, byte3: Int): Ipv4 =
        ((byte0 & 255) << 24) + ((byte1 & 255) << 16) + ((byte2 & 255) << 8) + (byte3 & 255)

      // The four octets in network order, as a resolver or a DNS `A` record carries them.
      given dataEncodable: Ipv4 is Encodable in Data = _.bytes

      given dataDecodable: (tactic: Tactic[IpAddress.Error])
      =>  ( (Ipv4 is Decodable in Data)^{tactic} ) = data =>
        if data.length != 4 then abort(IpAddress.Error(Ipv4WrongNumberOfBytes(data.length)))
        else Int(data)

      def parse(text: Text): Ipv4 raises IpAddress.Error =
        val bytes: List[Text] = text.cut(t".")

        if bytes.size == 4 then
          mitigate:
            case error@Number.Error(text, _, _) =>
              given diagnostics: Diagnostics = error.diagnostics
              IpAddress.Error(Ipv4ByteNotNumeric(text))

          . protect:
              bytes.map(Decodable.int.decoded(_)).pipe: bytes =>
                bytes.each: byte =>
                  if !(0 <= byte <= 255) then abort(IpAddress.Error(Ipv4ByteOutOfRange(byte)))

                // The length was checked above, so exactly four groups are present.
                bytes.absolve match
                  case byte0 :: byte1 :: byte2 :: byte3 :: _ =>
                    Ipv4(byte0.toByte, byte1.toByte, byte2.toByte, byte3.toByte)

        else
          abort(IpAddress.Error(Ipv4WrongNumberOfGroups(bytes.size)))

    object MacAddress:
      import MacAddress.Error.Reason.*

      inline given underlying: Underlying[MacAddress, Long] = !!
      given discernible: MacAddress is Discernible = summon[Long is Discernible]
      given showable: MacAddress is Showable = _.text
      // Unascribed, so the parameter infers as `Self` — see the note on `EmailAddress`'s
      // `inspectable`: an ascribed parameter fails the anon-class expansion under `-scalajs`.
      given inspectable: [mac <: MacAddress] => mac is Inspectable = mac => mac.text
      given encodable: MacAddress is Encodable in Text = _.text
      given decoder: (tactic: Tactic[MacAddress.Error])
      =>  ( (MacAddress is Decodable in Text)^{tactic} ) =
        parse(_)

      def apply(value: Long): MacAddress = value

      def parse(text: Text): MacAddress raises MacAddress.Error =
        val groups: List[Text] = text.cut(t"-")
        val count = groups.size

        if count != 6 then raise(MacAddress.Error(WrongGroupCount(count)))

        @tailrec
        def recur(todo: List[Text], index: Int = 0, acc: Long = 0L): Long = todo.absolve match
          case Nil => acc

          case head :: tail =>
            if head.length != 2 then raise(MacAddress.Error(WrongGroupLength(index, head.length)))

            val value = Numerals.int(head, 16)(abort(MacAddress.Error(NotHex(index, head))))

            recur(tail, index + 1, (acc << 8) + value)

        recur(groups)


      def apply(byte0: Byte, byte1: Byte, byte2: Byte, byte3: Byte, byte4: Byte, byte5: Byte)
      :   MacAddress =

        // Masked: a `Byte` of 0x80 or above would otherwise sign-extend into the accumulator.
        def recur(todo: List[Byte], done: Long): Long = todo.absolve match
          case head :: tail => recur(tail, (done << 8) + (head & 0xff))
          case Nil          => done

        recur(List(byte0, byte1, byte2, byte3, byte4, byte5), 0L)

      // MacAddressError → MacAddress.Error
      object Error:
        object Reason:
          given communicable: Reason is Communicable =
            case WrongGroupCount(count) =>
              m"there should be six colon-separated groups, but there were $count"

            case WrongGroupLength(group, length) =>
              m"group $group should be two hex digits, but its length is $length"

            case NotHex(group, content) =>
              m"group $group should be a two-digit hex number, but it is $content"

        enum Reason(val number: Int) extends Clarification derives Discernible:
          case WrongGroupCount(count: Int)               extends Reason(1)
          case WrongGroupLength(group: Int, length: Int) extends Reason(2)
          case NotHex(group: Int, content: Text)         extends Reason(3)

      case class Error(reason: MacAddress.Error.Reason)(using Diagnostics)
      extends fulminate.Error(100, 7, reason.number)
        ( m"the MAC address is not valid because $reason" ) derives Discernible

    object Port:
      inline given underlying: Underlying[Port, Int] = !!

      // For a port of any refinement, as `tcp"docker"` is.
      given discernible: [port <: Port] => (port is Discernible) =
        Universal.cast[port is Discernible](summon[Int is Discernible])
      // A port is routinely refined more than once — `tcp"docker"` is a
      // `Port over Tcp of 2375` — and `Self` is invariant, so this covers every subtype of
      // `Port`, as `inspectable` does.
      given showable: [port <: Port] => port is Showable = _.number.show
      given encodable: Port is Encodable in Text = _.number.show

      // A port shown as a bare number would be indistinguishable from the `Int` it erases to,
      // so inspection prefixes it. `Self` is invariant, and a port is routinely refined more
      // than once — `tcp"smtp"` is a `Port over Tcp of number` — so this is parameterised over
      // any subtype of `Port` rather than written once per refinement; an instance for
      // `Port over transport` alone would leave a named port rendering as its `toString`.
      given inspectable: [port <: Port] => port is Inspectable = port => t"⌗${port.number}"

      given decodable: (numberTactic: Tactic[Number.Error], portTactic: Tactic[Port.Error])
      =>  ( (Port is Decodable in Text)^{numberTactic, portTactic} ) =
        text => apply(text.as[Int])

      def unsafe[transport](value: Int): Port over transport =
        Universal.cast[Port over transport](value)

      // A numbered port. The transport is taken from an explicit type argument
      // (`Port[Udp](8237)`) or inferred from the expected type (`Port(8237)` where a
      // `Port over Udp` is wanted).
      def apply[transport](value: Int): (Port over transport) raises Port.Error =
        if 1 <= value <= 65535 then Universal.cast[Port over transport](value)
        else abort(Port.Error())

      // A port that was unused a moment ago: an ephemeral probe socket of the right kind for
      // the transport is bound and then released, so that the caller can bind the port itself.
      // Nothing reserves it in between, so another process may take it first, and the caller's
      // bind then fails. Where the caller binds the port itself, binding port 0 and asking the
      // bound socket which port it got is free of this race; scintillate's servers report it as
      // `Service#port`.
      def apply[transport]()(using allocatable: transport is Allocatable): Port over transport =
        Universal.cast[Port over transport](allocatable.unused())

      // PortError → Port.Error
      case class Error()(using Diagnostics)
      extends fulminate.Error(100, 3, 0)(m"the port is not in the valid range") derives Discernible

      // PortType → Port.Type
      // The structural bound of the `Port` opaque type. `Transport` distinguishes the
      // protocol (`Tcp`, `Udp`, `Quic`, …) and `Topic` carries the literal port number,
      // so a fully-refined port has the shape `Port over Tcp of 80`.
      sealed trait Type:
        type Transport
        type Topic <: Int

    extension (port: Port)
      def number: Int = port

      def privileged: Boolean = port < 1024

    extension (macAddress: MacAddress)
      def byte0: Int = (macAddress >>> 40).toInt

      def byte1: Int = (macAddress >>> 32).toInt & 255
      def byte2: Int = (macAddress >>> 24).toInt & 255
      def byte3: Int = (macAddress >>> 16).toInt & 255
      def byte4: Int = (macAddress >>> 8).toInt & 255
      def byte5: Int = macAddress.toInt & 255

      def text: Text =
        List(byte0, byte1, byte2, byte3, byte4, byte5).map(_.hex.pad(2, Rtl, '0')).join(t"-")

      def long: Long = macAddress

    extension (ip: Ipv4)
      def byte0: Int = ip >>> 24

      def byte1: Int = (ip >>> 16) & 255
      def byte2: Int = (ip >>> 8) & 255
      def byte3: Int = ip & 255

      def int: Int = ip

  def subnetPrefix(text: Text, max: Int)(outOfRange: Int => Reason)
  :   (Tactic[IpAddress.Error]^) ?->{outOfRange} Int =

    val prefix =
      mitigate:
        case error@Number.Error(_, _, _) =>
          given diagnostics: Diagnostics = error.diagnostics
          IpAddress.Error(SubnetPrefixNotNumeric(text))

      . protect:
          Decodable.int.decoded(text)

    if !(0 <= prefix <= max) then abort(IpAddress.Error(outOfRange(prefix)))
    prefix

  // A host is told by its kind, and then by the text which `hostShowable` gives, which is one
  // text for each address or name of that kind. The instance sits in a parent of `Ipv6`'s
  // companion, where a `Host` finds it, beneath the instance `Ipv6` derives, so that an `Ipv6`
  // is still compared by its own.
  // An IP address of either version, as the host it is; below `hostDiscernible`, which serves any
  // search for a supertype of the union.
  trait IpAddressDiscernible:
    given ipAddressDiscernible: ((Ipv4 | Ipv6) is Discernible) =
      scala.Universal.cast[(Ipv4 | Ipv6) is Discernible](Ipv6.hostDiscernible)

  trait HostDiscernible extends IpAddressDiscernible:
    given hostDiscernible: urticose.Host is Discernible =
      Discernible.by[urticose.Host]
        ( host => host match
            case _: Hostname => 0
            case _: Ipv6     => 1
            case _           => 2,
          host => host.show )

  object Ipv6 extends HostDiscernible:
    object Subnet:
      // Reference `Ipv6.showable` by name rather than summoning `Ipv6 is Showable`
      // implicitly: this given is completed eagerly when `Ipv6.Subnet` is re-exported,
      // and an implicit search would re-enter the (also-exported) `Ipv6` companion.
      given showable: Ipv6.Subnet is Showable = subnet =>
        t"${Ipv6.showable.text(subnet.ipv6)}/${subnet.size}"

      given inspectable: [subnet <: Ipv6.Subnet] => subnet is Inspectable = showable.text(_)
      given encodable: Ipv6.Subnet is Encodable in Text = _.show
      given decodable: (tactic: Tactic[IpAddress.Error])
      =>  ( (Ipv6.Subnet is Decodable in Text)^{tactic} ) =
        parse(_)

      def parse(text: Text): Ipv6.Subnet raises IpAddress.Error =
        text.cut(t"/") match
          case List(address, prefixText) =>
            val size = subnetPrefix(prefixText, 128)(Ipv6SubnetPrefixOutOfRange(_))
            masked(Ipv6.parse(address), size)

          case other =>
            abort(IpAddress.Error(SubnetWrongFormat(other.size)))

      // The subnet of a prefix length which is known to be in range, with the host bits
      // cleared, as `Ipv4.Subnet.masked` is.
      private[urticose] def masked(ipv6: Ipv6, size: Int): Subnet =
        val high =
          if size <= 0 then 0L
          else if size >= 64 then ipv6.highBits
          else ipv6.highBits & (-1L << (64 - size))

        val low =
          if size <= 64 then 0L
          else if size >= 128 then ipv6.lowBits
          else ipv6.lowBits & (-1L << (128 - size))

        new Subnet(Ipv6(high, low), size)

      // The subnet of a prefix length which is not known until the program runs.
      def checked(ipv6: Ipv6, size: Int): Subnet raises IpAddress.Error =
        if !(0 <= size <= 128) then abort(IpAddress.Error(Ipv6SubnetPrefixOutOfRange(size)))
        else masked(ipv6, size)

      // As `Ipv4.Subnet.apply`: a literal prefix length is checked as the code compiles.
      inline def apply(ipv6: Ipv6, inline size: Int): Subnet =
        ${internal.ipv6Subnet('ipv6, 'size)}

    case class Subnet private (ipv6: Ipv6, size: Int) derives Discernible:
      def has(address: Ipv6): Boolean = Subnet.masked(address, size).ipv6 == ipv6

    lazy val Localhost: Ipv6 = apply(0, 0, 0, 0, 0, 0, 0, 1)

    // The sixteen octets in network order, as a resolver or a DNS `AAAA` record carries them;
    // the high eight are `highBits`, as `Ipv6.apply`'s groups are packed.
    given dataEncodable: Ipv6 is Encodable in Data = _.bytes

    given dataDecodable: (tactic: Tactic[IpAddress.Error])
    =>  ( (Ipv6 is Decodable in Data)^{tactic} ) = data =>
      if data.length != 16 then abort(IpAddress.Error(Ipv6WrongNumberOfBytes(data.length)))
      else Ipv6(Long(B64(data, 0)), Long(B64(data, 8)))

    given hostShowable: urticose.Host is Showable =
      case host: Hostname          => host.show
      case ipv6: Ipv6              => t"[${ipv6.show}]"
      case ipv4: (Ipv4 @unchecked) => ipv4.show

    given hostDecodable: (tactic: Tactic[Hostname.Error])
    =>  ( (urticose.Host is Decodable in Text)^{tactic} ) = text =>
      safely(text.as[Ipv6]).or(safely(text.as[Ipv4])).or(text.as[Hostname])

    given decodable: (tactic: Tactic[IpAddress.Error])
    =>  ( (Ipv6 is Decodable in Text)^{tactic} ) =
      parse(_)

    given showable: Ipv6 is Showable = ip =>
      def unpack(long: Long, groups: List[Int] = Nil): List[Int] =
        if groups.size == 4 then groups else unpack(long >>> 16, (long & 65535).toInt :: groups)

      def hex(values: List[Int]): Text =
        values.map(_.hex).join(t":")

      val groups = unpack(ip.highBits) + unpack(ip.lowBits)
      // `longestTrain` is defined on `Iterable`, which the opaque `List` is not.
      val (middleIndex, middleLength) = groups.stdlib.longestTrain(_ == 0)

      if middleLength < 2 then hex(groups)
      else t"${hex(groups.keep(middleIndex))}::${hex(groups.skip(middleIndex + middleLength))}"

    // Colon-separated hexadecimal groups identify an IPv6 address on sight; the abbreviated
    // form the `Showable` produces is also the form a programmer recognises.
    given inspectable: [ipv6 <: Ipv6] => ipv6 is Inspectable = showable.text(_)

    def apply(g0: Int, g1: Int, g2: Int, g3: Int, g4: Int, g5: Int, g6: Int, g7: Int): Ipv6 =
      Ipv6(pack(List(g0, g1, g2, g3)), pack(List(g4, g5, g6, g7)))

    def parseGroup(text: Text): Int raises IpAddress.Error =
      if text.length > 4 then raise(IpAddress.Error(Ipv6GroupWrongLength(text)))

      text.lower.chars.each: char =>
        if !('0' <= char <= '9' || 'a' <= char <= 'f')
        then raise(IpAddress.Error(Ipv6GroupNotHex(text)))

      Integer.parseInt(text.s, 16)

    def pack(groups: List[Int], accumulator: Long = 0L): Long = groups.absolve match
      case Nil          => accumulator
      case head :: tail => pack(tail, (accumulator << 16) + (head & 65535))

    private val zeroes: List[Text] = List.fill(8)(t"0")

    def parse(text: Text): Ipv6 raises IpAddress.Error =
      val groups: List[Text] = text.cut(t"::") match
        case List(left, right) =>
          val leftGroups = left.cut(t":").filter(_ != t"")
          val rightGroups = right.cut(t":").filter(_ != t"")

          if leftGroups.size + rightGroups.size > 7
          then
            raise(IpAddress.Error(Ipv6TooManyNonzeroGroups(leftGroups.size + rightGroups.size)))

          leftGroups + List.fill(8 - leftGroups.size - rightGroups.size)(t"0") + rightGroups

        case List(whole) =>
          val groups = whole.cut(t":")

          if groups.size != 8
          then abort(IpAddress.Error(Ipv6WrongNumberOfGroups(groups.size)))
          else groups

        case _ =>
          abort(IpAddress.Error(Ipv6MultipleDoubleColons))

      Ipv6
        ( pack(groups.keep(4).map(parseGroup)),
          pack(groups.skip(4).map(parseGroup)) )

  case class Ipv6(highBits: Long, lowBits: Long) derives Quotable, Discernible

  // The octets in network order, four or sixteen: what each address's `Encodable in Data`
  // produces, as one extension over the union (a given cannot target a union), here in the
  // prefix of both types so it resolves for either address alone and for a `Host`-like union.
  extension (address: Ipv4 | Ipv6)
    def bytes: Data = address.absolve match
      case ipv4: (Ipv4 @unchecked) =>
        Array[Byte](ipv4.byte0.toByte, ipv4.byte1.toByte, ipv4.byte2.toByte, ipv4.byte3.toByte)

      case ipv6: Ipv6 =>
        Array.collect[Byte](16): scribe =>
          scribe.append(ipv6.highBits.bits.bytes)
          scribe.append(ipv6.lowBits.bits.bytes)

  // Outside `Opaques`, where an `Ipv4` is not seen to be an `Int`: were it inlined from within,
  // the subnet it makes would be typed as one whose addresses are `Int`s.
  extension (ip: Ipv4)
    inline def subnet(inline size: Int): Ipv4.Subnet = ${internal.ipv4Subnet('ip, 'size)}

  extension (ip: Ipv6)
    inline def subnet(inline size: Int): Ipv6.Subnet = ${internal.ipv6Subnet('ip, 'size)}

  // The text of a literal which has no substitutions.
  private def literal(context: Term of StringContext)(using Quotes): Text =
    context.value.or(halt(m"the interpolated string is not a literal")).parts.head.tt

  def emailAddress(context: Term of StringContext): Macro[EmailAddress] = abortive:
    val address = EmailAddress.parse(literal(context))

    val localPart: Term of LocalPart = address.localPart match
      case LocalPart.Quoted(text)   => '{LocalPart.Quoted(${Term(text)})}
      case LocalPart.Unquoted(text) => '{LocalPart.Unquoted(${Term(text)})}

    address.domain.asMatchable.absolve match
      case ipv6: Ipv6         => '{EmailAddress(Unset, $localPart, ${Term(ipv6)})}
      case hostname: Hostname => '{EmailAddress(Unset, $localPart, ${Term(hostname)})}
      case ipv4: Int          => '{EmailAddress(Unset, $localPart, Ipv4(${Term(ipv4)}))}

  def hostname(context: Term of StringContext): Macro[Hostname] = abortive:
    Term(Hostname.parse(literal(context)))

  def portService(context: Term of StringContext, tcp: Boolean): Macro[Port] =
    val id = literal(context)
    val portType = if tcp then t"TCP" else t"UDP"

    def port(number: Int): Term of (? <: Port) = Type.Constant(number).absolve match
      case '[type number <: Int; number] =>
        if tcp then '{Universal.cast[Port over Tcp of number](Port.unsafe(${Term(number)}))}
        else '{Universal.cast[Port over Udp of number](Port.unsafe(${Term(number)}))}

    def service: Int =
      serviceNames((tcp, id)).or(halt(100, 11, m"$id is not a valid $portType port"))

    safely(id.as[Int]).lay(port(service)): portNumber =>
      if 1 <= portNumber <= 65535 then port(portNumber)
      else halt(100, 5, m"the $portType port number ${portNumber} is not in the range 1-65535")

  def ip(context: Term of StringContext): Macro[Ipv4 | Ipv6] =
    val text = literal(context)

    abortive:
      if text.contains(t".") then
        val ipv4 = text.as[Ipv4]
        '{Ipv4(${Term(ipv4.byte0)}, ${Term(ipv4.byte1)}, ${Term(ipv4.byte2)}, ${Term(ipv4.byte3)})}

      else
        val ipv6 = text.as[Ipv6]
        '{Ipv6(${Term(ipv6.highBits)}, ${Term(ipv6.lowBits)})}

  def subnet(context: Term of StringContext): Macro[Ipv4.Subnet | Ipv6.Subnet] =
    val text = literal(context)

    abortive:
      val dotted = text.cut(t"/").absolve match
        case head :: _ => head.contains(t".")

      if dotted then
        val subnet = Ipv4.Subnet.parse(text)
        '{Ipv4.Subnet.masked(Ipv4(${Term(subnet.ipv4.int)}), ${Term(subnet.size)})}

      else
        val subnet = Ipv6.Subnet.parse(text)
        val ipv6 = '{Ipv6(${Term(subnet.ipv6.highBits)}, ${Term(subnet.ipv6.lowBits)})}
        '{Ipv6.Subnet.masked($ipv6, ${Term(subnet.size)})}

  // A prefix length which is a constant is checked here, as the code compiles: within its
  // range, the subnet is made with no check when the program runs, and outside it, the code
  // does not compile. A length which is not known is checked when the program runs, which
  // needs a `Tactic` where the subnet is made.
  private def unchecked(max: Int): Message =
    val fault = m"this prefix length is not known to be in the range 0-$max until the program runs"
    val remedy = m"write it as a literal, or make the subnet where an IpAddress.Error may be raised"
    m"$fault; $remedy"

  def ipv4Subnet(address: Term of Ipv4, size: Term of Int): Macro[Ipv4.Subnet] =
    def checked: Term of Ipv4.Subnet =
      val tactic = Term.summon[Tactic[IpAddress.Error]].or(halt(unchecked(32), size.position))
      '{Ipv4.Subnet.checked($address, $size)(using $tactic)}

    size.value.lay(checked): constant =>
      if 0 <= constant <= 32 then '{Ipv4.Subnet.masked($address, ${Term(constant)})}
      else abortive(abort(IpAddress.Error(Ipv4SubnetPrefixOutOfRange(constant))))

  def ipv6Subnet(address: Term of Ipv6, size: Term of Int): Macro[Ipv6.Subnet] =
    def checked: Term of Ipv6.Subnet =
      val tactic = Term.summon[Tactic[IpAddress.Error]].or(halt(unchecked(128), size.position))
      '{Ipv6.Subnet.checked($address, $size)(using $tactic)}

    size.value.lay(checked): constant =>
      if 0 <= constant <= 128 then '{Ipv6.Subnet.masked($address, ${Term(constant)})}
      else abortive(abort(IpAddress.Error(Ipv6SubnetPrefixOutOfRange(constant))))

  def mac(context: Term of StringContext): Macro[MacAddress] = abortive:
    val macAddress = literal(context).as[MacAddress]
    '{MacAddress(${Term(macAddress.long)})}
