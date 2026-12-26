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
package gastronomy

import soundness.*

import cryptoPermits.permitDisallowedCrypto   // the suite exercises MD5 and SHA-1

import alphabets.hexUpperCase

// The tests which need the JVM: those which check the pure-Scala hash implementations against
// `java.security.MessageDigest`, which only the JVM has.
object JvmTests extends Suite("hashing-jvm", m"Gastronomy tests against the JDK"):
  def run(): Unit =
    suite(m"Pure hash implementations against the JDK"):
      // Random inputs at and around the 55/56/63/64/111/112/127/128-byte padding boundaries.
      val sizes = List(0, 1, 55, 56, 57, 63, 64, 65, 111, 112, 113, 127, 128, 129, 1000)

      sizes.each: size =>
        val data: Data = Array.tabulate(size)(i => ((i*31 + 7) & 0xff).toByte)

        def jdk(name: Text): Text =
          val md = java.security.MessageDigest.getInstance(name.s).nn
          Array.unsafeFrozen(md.digest(Array.unsafeJvm(data)).nn).serialize[Hex]

        def pureHex(digestion: Digestion^): Text =
          digestion.append(data)
          digestion.digest().serialize[Hex]

        test(m"pure SHA-256 matches the JDK, size=$size"):
          pureHex(PureHashes.sha2(256))
        . assert(_ == jdk(t"SHA-256"))

        test(m"pure SHA-512 matches the JDK, size=$size"):
          pureHex(PureHashes.sha2(512))
        . assert(_ == jdk(t"SHA-512"))

        test(m"pure SHA-1 matches the JDK, size=$size"):
          pureHex(PureHashes.sha1)
        . assert(_ == jdk(t"SHA-1"))

        test(m"pure MD5 matches the JDK, size=$size"):
          pureHex(PureHashes.md5)
        . assert(_ == jdk(t"MD5"))
