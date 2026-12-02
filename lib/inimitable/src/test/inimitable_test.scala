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
package inimitable

import soundness.*

import errorDiagnostics.stackTracesDiagnostics

object Tests extends Suite("uuid", m"Inimitable Tests"):
  def run(): Unit =
    suite(m"UUID tests"):
      test(m"Construct a new UUID"):
        Uuid()(using capricious.Random.global)
      .matches:
        case Uuid(a, b) => (a, b)

      test(m"A UUID drawn from a seeded source is the same each time"):
        import randomization.seededRandomization
        given seed: Seed = Seed(42L)
        stochastic(Uuid()) == stochastic(Uuid())
      . assert(identity(_))

      test(m"Two UUIDs drawn from one source differ"):
        import randomization.seededRandomization
        given seed: Seed = Seed(42L)
        stochastic(Uuid() != Uuid())
      . assert(identity(_))

      test(m"A random UUID is of version 4, in the RFC 4122 variant"):
        val uuid = Uuid()(using capricious.Random.global)
        ((uuid.msb >>> 12) & 0xfL, uuid.lsb >>> 62)
      . assert(_ == (4L, 2L))

      test(m"A UUID is not made where there is no source of randomness"):
        demilitarize(Uuid())
      . assert(!_.nil)

      test(m"Get bytes from UUID"):
        Uuid()(using capricious.Random.global).in[Data]
      . assert(_.size == 16)

      test(m"Parse a UUID at compiletime"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c"
      . assert()

      test(m"Get the most significant bits from a UUID"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".msb
      . assert(_ == -6860364383762101208L)

      test(m"Get the least significant bits from a UUID"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".lsb
      . assert(_ == -8777588922722300788L)

      test(m"Get the Java UUID"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".java
      . assert(_ == java.util.UUID.fromString("a0cb16f0-d41e-4c28-862f-bd6164bbcc8c"))

      test(m"Get the bytes from a UUID"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".in[Data].to[List]
      . assert(_ == List[Byte](-96, -53, 22, -16, -44, 30, 76, 40, -122, 47, -67, 97, 100, -69, -52, -116))

      test(m"Convert a UUID to Text"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".text
      . assert(_ == t"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c")

      test(m"Parse a UUID at runtime"):
        unsafely(Uuid.parse(t"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c"))
      . assert(_ == Uuid(-6860364383762101208L, -8777588922722300788L))

      test(m"Parse a bad UUID at runtime"):
        unsafely(capture[Uuid.Error](Uuid.parse(t"not-a-uuid")))
      . assert(_ == Uuid.Error(t"not-a-uuid"))

      test(m"A UUID one hexadecimal digit short is not parsed"):
        Uuid.extract(t"a0cb16f0-d41e-4c28-862f-bd6164bbcc8")
      . assert(_ == Unset)

      val uuid1 = Uuid()(using capricious.Random.global)
      val uuid2 = Uuid()(using capricious.Random.global)

      test(m"XOR two UUIDs"):
        uuid1 ^ uuid2
      . assert { uuid => uuid != uuid1 && uuid != uuid2 }

      test(m"Invert a UUID"):
        ~uuid1
      . assert(_ != uuid1)

      test(m"Parse a bad UUID at compiletime"):
        demilitarize:
          uuid"not-a-uuid"
        .map(_.message)
      . assert(_ == List(t"↯/s.47.1 not-a-uuid is not a valid UUID: n is not a hexadecimal digit"))

      test(m"A bad digit in a UUID literal is marked where it is"):
        demilitarize:
          uuid"a0cb16f0-d41e-4c28-862f-bd6164bbccXY"
        .map(_.focus)
      . assert(_ == List("X"))

      test(m"A UUID literal which is too short says how long it is"):
        demilitarize:
          uuid"a0cb16f0-d41e-4c28-862f"
        .map(_.message)
      . assert(_ == List(t"↯/s.47.1 a0cb16f0-d41e-4c28-862f is not a valid UUID: it has 23 characters, and needs 36"))

      test(m"A missing hyphen in a UUID literal is marked where it should be"):
        demilitarize:
          uuid"a0cb16f0d41e-4c28-862f-bd6164bbcc8c"
        .map(_.focus)
      . assert(_ == List("d"))

    suite(m"Native-rendering coverage"):
      test(m"inimitable's types inspect natively"):
        Inspectable.fallbacks(uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".inspect)
      . assert(_ == Nil)

      test(m"A UUID shows its canonical hyphenated form"):
        uuid"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c".inspect
      . assert(_ == t"a0cb16f0-d41e-4c28-862f-bd6164bbcc8c")
