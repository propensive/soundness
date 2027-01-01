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
package anticipation

import java.nio.charset.StandardCharsets

// Strings from bytes, and bytes from strings, in the three encodings a format is written in. On
// the JVM they are the JDK's own, which are intrinsic; Scala.js and Scala Native have twins, in
// `src/text-js` and `src/text-native`, which use `Transcoding` (#2815).
@unexported
object Strings:
  // Whether the JDK's character sets are the way to transcode on this platform.
  inline val jdk = true

  inline def utf8(bytes: scala.Array[Byte], offset: Int, length: Int): String =
    new String(bytes, offset, length, StandardCharsets.UTF_8)

  inline def latin1(bytes: scala.Array[Byte], offset: Int, length: Int): String =
    new String(bytes, offset, length, StandardCharsets.ISO_8859_1)

  inline def ascii(bytes: scala.Array[Byte], offset: Int, length: Int): String =
    new String(bytes, offset, length, StandardCharsets.US_ASCII)

  inline def utf8Bytes(string: String): Array[Byte]^{} =
    Array.unsafeFrozen(Primitive.getBytes(string, StandardCharsets.UTF_8.nn))

  inline def latin1Bytes(string: String): Array[Byte]^{} =
    Array.unsafeFrozen(Primitive.getBytes(string, StandardCharsets.ISO_8859_1.nn))

  inline def asciiBytes(string: String): Array[Byte]^{} =
    Array.unsafeFrozen(Primitive.getBytes(string, StandardCharsets.US_ASCII.nn))

  inline def utf8(bytes: scala.Array[Byte]): String = utf8(bytes, 0, bytes.length)
  inline def latin1(bytes: scala.Array[Byte]): String = latin1(bytes, 0, bytes.length)
  inline def ascii(bytes: scala.Array[Byte]): String = ascii(bytes, 0, bytes.length)
