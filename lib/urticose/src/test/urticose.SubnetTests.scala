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
package urticoseConsumer

import soundness.*

import errorDiagnostics.stackTracesDiagnostics

// How a subnet is made, from outside `urticose` and with no `Tactic` in scope but those each
// test gives, so that what is private is private here, and what needs a `Tactic` lacks one.
object SubnetTests extends Suite("internet-subnets", m"Urticose subnet construction tests"):
  def run(): Unit =
    test(m"A literal prefix length needs no tactic"):
      ip"10.0.16.77".subnet(20).show
    . assert(_ == t"10.0.16.0/20")

    test(m"A subnet is made from an address and a literal prefix length"):
      Ipv4.Subnet(ip"10.0.16.77", 20)
    . assert(_ == subnet"10.0.16.0/20")

    test(m"An IPv6 subnet is made from an address and a literal prefix length"):
      Ipv6.Subnet(ip"2001:db8::1", 32)
    . assert(_ == subnet"2001:db8::/32")

    test(m"A literal IPv4 prefix length out of range does not compile"):
      demilitarize(ip"10.0.16.0".subnet(33)).map(_.message)
    . assert:
        _ == List
              ( t"↯/s.100.2.9 the IP address is not valid because the prefix length 33 is not "
                + t"in the range 0-32" )

    test(m"A negative literal prefix length does not compile"):
      demilitarize(Ipv4.Subnet(ip"10.0.16.0", -1)).map(_.message)
    . assert:
        _ == List
              ( t"↯/s.100.2.9 the IP address is not valid because the prefix length -1 is not "
                + t"in the range 0-32" )

    test(m"A literal IPv6 prefix length out of range does not compile"):
      demilitarize(ip"2001:db8::".subnet(129)).map(_.message)
    . assert:
        _ == List
              ( t"↯/s.100.2.10 the IP address is not valid because the prefix length 129 is not "
                + t"in the range 0-128" )

    test(m"A prefix length which is not a literal needs a tactic"):
      demilitarize:
        def network(size: Int): Ipv4.Subnet = ip"10.0.16.0".subnet(size)
      . map(_.message)
    . assert:
        _ == List
              ( t"this prefix length is not known to be in the range 0-32 until the program "
                + t"runs; write it as a literal, or make the subnet where an IpAddress.Error "
                + t"may be raised" )

    test(m"A prefix length which is not a literal compiles where it may be raised"):
      demilitarize:
        def network(size: Int): Ipv4.Subnet raises IpAddress.Error = ip"10.0.16.0".subnet(size)
      . map(_.message)
    . assert(_ == Nil)

    test(m"A prefix length which is not a literal is checked at runtime"):
      val size: Int = 20
      safely(ip"10.0.16.77".subnet(size).show)
    . assert(_ == t"10.0.16.0/20")

    test(m"An IPv4 prefix length out of range is raised at runtime"):
      val size: Int = 33
      capture[IpAddress.Error](ip"10.0.16.0".subnet(size))
    . assert(_ == IpAddress.Error(IpAddress.Error.Reason.Ipv4SubnetPrefixOutOfRange(33)))

    test(m"An IPv6 prefix length out of range is raised at runtime"):
      val size: Int = -1
      capture[IpAddress.Error](Ipv6.Subnet(ip"2001:db8::", size))
    . assert(_ == IpAddress.Error(IpAddress.Error.Reason.Ipv6SubnetPrefixOutOfRange(-1)))

    test(m"A subnet's constructor is private"):
      demilitarize(new Ipv4.Subnet(ip"10.0.16.77", 40)).map(_.message)
    . assert(_.exists(_.contains("private constructor Subnet")))

    test(m"A subnet cannot be copied with another prefix length"):
      demilitarize(subnet"10.0.16.0/20".copy(size = 40)).map(_.message)
    . assert(_.exists(_.contains("private method copy")))

    test(m"An IPv6 subnet's constructor is private"):
      demilitarize(new Ipv6.Subnet(ip"2001:db8::1", 200)).map(_.message)
    . assert(_.exists(_.contains("private constructor Subnet")))
