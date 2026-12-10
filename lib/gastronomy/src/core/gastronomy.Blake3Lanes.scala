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

import scala.caps

import denominative.*
import phalanx.*, simdBackends.adaptiveSimd
import rudiments.*
import vacuous.*

// Written by `etc/generate-blake3-lanes.py`: change that, and run it, rather than this.
//
// BLAKE3's compression of many chunks at once, as `Blake3.Tuning.Simd` asks: each lane of the
// loops is one chunk, and each array holds one word of every chunk's state, its chaining value
// or its block. A round is two loops, of the column mixes and of the diagonal ones, since a loop
// of a whole round is a method too large for the JIT to compile.
private[gastronomy] object Blake3Lanes:
  // The four column mixes of a round, in place in the words of every chunk's state.
  def columns
    ( x0: Array[Int]^, x1: Array[Int]^, x2: Array[Int]^, x3: Array[Int]^, x4: Array[Int]^,
      x5: Array[Int]^, x6: Array[Int]^, x7: Array[Int]^, x8: Array[Int]^, x9: Array[Int]^,
      x10: Array[Int]^, x11: Array[Int]^, x12: Array[Int]^, x13: Array[Int]^, x14: Array[Int]^,
      x15: Array[Int]^, m0: Array[Int]^, m1: Array[Int]^, m2: Array[Int]^, m3: Array[Int]^,
      m4: Array[Int]^, m5: Array[Int]^, m6: Array[Int]^, m7: Array[Int]^ )
  :   Unit =

    x0.simd: s0 =>
      x1.simd: s1 =>
        x2.simd: s2 =>
          x3.simd: s3 =>
            x4.simd: s4 =>
              x5.simd: s5 =>
                x6.simd: s6 =>
                  x7.simd: s7 =>
                    x8.simd: s8 =>
                      x9.simd: s9 =>
                        x10.simd: s10 =>
                          x11.simd: s11 =>
                            x12.simd: s12 =>
                              x13.simd: s13 =>
                                x14.simd: s14 =>
                                  x15.simd: s15 =>
                                    m0.simd: w0 =>
                                      m1.simd: w1 =>
                                        m2.simd: w2 =>
                                          m3.simd: w3 =>
                                            m4.simd: w4 =>
                                              m5.simd: w5 =>
                                                m6.simd: w6 =>
                                                  m7.simd: w7 =>
                                                    val v1 = s0 + s4 + w0
                                                    val v2 = (s12 ^ v1).rotateRight(16)
                                                    val v3 = s8 + v2
                                                    val v4 = (s4 ^ v3).rotateRight(12)
                                                    val v5 = v1 + v4 + w1
                                                    val v6 = (v2 ^ v5).rotateRight(8)
                                                    val v7 = v3 + v6
                                                    val v8 = (v4 ^ v7).rotateRight(7)
                                                    val v9 = s1 + s5 + w2
                                                    val v10 = (s13 ^ v9).rotateRight(16)
                                                    val v11 = s9 + v10
                                                    val v12 = (s5 ^ v11).rotateRight(12)
                                                    val v13 = v9 + v12 + w3
                                                    val v14 = (v10 ^ v13).rotateRight(8)
                                                    val v15 = v11 + v14
                                                    val v16 = (v12 ^ v15).rotateRight(7)
                                                    val v17 = s2 + s6 + w4
                                                    val v18 = (s14 ^ v17).rotateRight(16)
                                                    val v19 = s10 + v18
                                                    val v20 = (s6 ^ v19).rotateRight(12)
                                                    val v21 = v17 + v20 + w5
                                                    val v22 = (v18 ^ v21).rotateRight(8)
                                                    val v23 = v19 + v22
                                                    val v24 = (v20 ^ v23).rotateRight(7)
                                                    val v25 = s3 + s7 + w6
                                                    val v26 = (s15 ^ v25).rotateRight(16)
                                                    val v27 = s11 + v26
                                                    val v28 = (s7 ^ v27).rotateRight(12)
                                                    val v29 = v25 + v28 + w7
                                                    val v30 = (v26 ^ v29).rotateRight(8)
                                                    val v31 = v27 + v30
                                                    val v32 = (v28 ^ v31).rotateRight(7)
                                                    s0() = v5
                                                    s1() = v13
                                                    s2() = v21
                                                    s3() = v29
                                                    s4() = v8
                                                    s5() = v16
                                                    s6() = v24
                                                    s7() = v32
                                                    s8() = v7
                                                    s9() = v15
                                                    s10() = v23
                                                    s11() = v31
                                                    s12() = v6
                                                    s13() = v14
                                                    s14() = v22
                                                    s15() = v30

  // The four diagonal mixes of a round.
  def diagonals
    ( x0: Array[Int]^, x1: Array[Int]^, x2: Array[Int]^, x3: Array[Int]^, x4: Array[Int]^,
      x5: Array[Int]^, x6: Array[Int]^, x7: Array[Int]^, x8: Array[Int]^, x9: Array[Int]^,
      x10: Array[Int]^, x11: Array[Int]^, x12: Array[Int]^, x13: Array[Int]^, x14: Array[Int]^,
      x15: Array[Int]^, m0: Array[Int]^, m1: Array[Int]^, m2: Array[Int]^, m3: Array[Int]^,
      m4: Array[Int]^, m5: Array[Int]^, m6: Array[Int]^, m7: Array[Int]^ )
  :   Unit =

    x0.simd: s0 =>
      x1.simd: s1 =>
        x2.simd: s2 =>
          x3.simd: s3 =>
            x4.simd: s4 =>
              x5.simd: s5 =>
                x6.simd: s6 =>
                  x7.simd: s7 =>
                    x8.simd: s8 =>
                      x9.simd: s9 =>
                        x10.simd: s10 =>
                          x11.simd: s11 =>
                            x12.simd: s12 =>
                              x13.simd: s13 =>
                                x14.simd: s14 =>
                                  x15.simd: s15 =>
                                    m0.simd: w0 =>
                                      m1.simd: w1 =>
                                        m2.simd: w2 =>
                                          m3.simd: w3 =>
                                            m4.simd: w4 =>
                                              m5.simd: w5 =>
                                                m6.simd: w6 =>
                                                  m7.simd: w7 =>
                                                    val v1 = s0 + s5 + w0
                                                    val v2 = (s15 ^ v1).rotateRight(16)
                                                    val v3 = s10 + v2
                                                    val v4 = (s5 ^ v3).rotateRight(12)
                                                    val v5 = v1 + v4 + w1
                                                    val v6 = (v2 ^ v5).rotateRight(8)
                                                    val v7 = v3 + v6
                                                    val v8 = (v4 ^ v7).rotateRight(7)
                                                    val v9 = s1 + s6 + w2
                                                    val v10 = (s12 ^ v9).rotateRight(16)
                                                    val v11 = s11 + v10
                                                    val v12 = (s6 ^ v11).rotateRight(12)
                                                    val v13 = v9 + v12 + w3
                                                    val v14 = (v10 ^ v13).rotateRight(8)
                                                    val v15 = v11 + v14
                                                    val v16 = (v12 ^ v15).rotateRight(7)
                                                    val v17 = s2 + s7 + w4
                                                    val v18 = (s13 ^ v17).rotateRight(16)
                                                    val v19 = s8 + v18
                                                    val v20 = (s7 ^ v19).rotateRight(12)
                                                    val v21 = v17 + v20 + w5
                                                    val v22 = (v18 ^ v21).rotateRight(8)
                                                    val v23 = v19 + v22
                                                    val v24 = (v20 ^ v23).rotateRight(7)
                                                    val v25 = s3 + s4 + w6
                                                    val v26 = (s14 ^ v25).rotateRight(16)
                                                    val v27 = s9 + v26
                                                    val v28 = (s4 ^ v27).rotateRight(12)
                                                    val v29 = v25 + v28 + w7
                                                    val v30 = (v26 ^ v29).rotateRight(8)
                                                    val v31 = v27 + v30
                                                    val v32 = (v28 ^ v31).rotateRight(7)
                                                    s0() = v5
                                                    s1() = v13
                                                    s2() = v21
                                                    s3() = v29
                                                    s4() = v32
                                                    s5() = v8
                                                    s6() = v16
                                                    s7() = v24
                                                    s8() = v23
                                                    s9() = v31
                                                    s10() = v7
                                                    s11() = v15
                                                    s12() = v14
                                                    s13() = v22
                                                    s14() = v30
                                                    s15() = v6

  // The state of each chunk's compression of a block: its chaining value, the first four
  // words of the initialization vector, its counter, the length of a block, and the flags.
  def start
    ( x0: Array[Int]^, x1: Array[Int]^, x2: Array[Int]^, x3: Array[Int]^, x4: Array[Int]^,
      x5: Array[Int]^, x6: Array[Int]^, x7: Array[Int]^, x8: Array[Int]^, x9: Array[Int]^,
      x10: Array[Int]^, x11: Array[Int]^, x12: Array[Int]^, x13: Array[Int]^, x14: Array[Int]^,
      x15: Array[Int]^, cv0: Array[Int]^, cv1: Array[Int]^, cv2: Array[Int]^, cv3: Array[Int]^,
      cv4: Array[Int]^, cv5: Array[Int]^, cv6: Array[Int]^, cv7: Array[Int]^,
      low: Int, high: Int, flags: Int )
  :   Unit =

    x0.simd: s0 =>
      x1.simd: s1 =>
        x2.simd: s2 =>
          x3.simd: s3 =>
            x4.simd: s4 =>
              x5.simd: s5 =>
                x6.simd: s6 =>
                  x7.simd: s7 =>
                    x8.simd: s8 =>
                      x9.simd: s9 =>
                        x10.simd: s10 =>
                          x11.simd: s11 =>
                            x12.simd: s12 =>
                              x13.simd: s13 =>
                                x14.simd: s14 =>
                                  x15.simd: s15 =>
                                    cv0.simd: c0 =>
                                      cv1.simd: c1 =>
                                        cv2.simd: c2 =>
                                          cv3.simd: c3 =>
                                            cv4.simd: c4 =>
                                              cv5.simd: c5 =>
                                                cv6.simd: c6 =>
                                                  cv7.simd: c7 =>
                                                    s0() = c0
                                                    s1() = c1
                                                    s2() = c2
                                                    s3() = c3
                                                    s4() = c4
                                                    s5() = c5
                                                    s6() = c6
                                                    s7() = c7
                                                    s8() = 0x6a09e667
                                                    s9() = 0xbb67ae85
                                                    s10() = 0x3c6ef372
                                                    s11() = 0xa54ff53a
                                                    s12() = s12.index + low
                                                    s13() = high
                                                    s14() = 64
                                                    s15() = flags

  // The chaining value of each chunk after a block: the halves of its state combined.
  def finish
    ( cv0: Array[Int]^, cv1: Array[Int]^, cv2: Array[Int]^, cv3: Array[Int]^, cv4: Array[Int]^,
      cv5: Array[Int]^, cv6: Array[Int]^, cv7: Array[Int]^, x0: Array[Int]^, x1: Array[Int]^,
      x2: Array[Int]^, x3: Array[Int]^, x4: Array[Int]^, x5: Array[Int]^, x6: Array[Int]^,
      x7: Array[Int]^, x8: Array[Int]^, x9: Array[Int]^, x10: Array[Int]^, x11: Array[Int]^,
      x12: Array[Int]^, x13: Array[Int]^, x14: Array[Int]^, x15: Array[Int]^ )
  :   Unit =

    cv0.simd: c0 =>
      cv1.simd: c1 =>
        cv2.simd: c2 =>
          cv3.simd: c3 =>
            cv4.simd: c4 =>
              cv5.simd: c5 =>
                cv6.simd: c6 =>
                  cv7.simd: c7 =>
                    x0.simd: s0 =>
                      x1.simd: s1 =>
                        x2.simd: s2 =>
                          x3.simd: s3 =>
                            x4.simd: s4 =>
                              x5.simd: s5 =>
                                x6.simd: s6 =>
                                  x7.simd: s7 =>
                                    x8.simd: s8 =>
                                      x9.simd: s9 =>
                                        x10.simd: s10 =>
                                          x11.simd: s11 =>
                                            x12.simd: s12 =>
                                              x13.simd: s13 =>
                                                x14.simd: s14 =>
                                                  x15.simd: s15 =>
                                                    c0() = s0 ^ s8
                                                    c1() = s1 ^ s9
                                                    c2() = s2 ^ s10
                                                    c3() = s3 ^ s11
                                                    c4() = s4 ^ s12
                                                    c5() = s5 ^ s13
                                                    c6() = s6 ^ s14
                                                    c7() = s7 ^ s15

  // One block of every chunk compressed into its chaining value: the seven rounds, each with
  // the message words in the order of its row of the schedule.
  def compress
    ( cv0: Array[Int]^, cv1: Array[Int]^, cv2: Array[Int]^, cv3: Array[Int]^, cv4: Array[Int]^,
      cv5: Array[Int]^, cv6: Array[Int]^, cv7: Array[Int]^, m0: Array[Int]^, m1: Array[Int]^,
      m2: Array[Int]^, m3: Array[Int]^, m4: Array[Int]^, m5: Array[Int]^, m6: Array[Int]^,
      m7: Array[Int]^, m8: Array[Int]^, m9: Array[Int]^, m10: Array[Int]^, m11: Array[Int]^,
      m12: Array[Int]^, m13: Array[Int]^, m14: Array[Int]^, m15: Array[Int]^, x0: Array[Int]^,
      x1: Array[Int]^, x2: Array[Int]^, x3: Array[Int]^, x4: Array[Int]^, x5: Array[Int]^,
      x6: Array[Int]^, x7: Array[Int]^, x8: Array[Int]^, x9: Array[Int]^, x10: Array[Int]^,
      x11: Array[Int]^, x12: Array[Int]^, x13: Array[Int]^, x14: Array[Int]^, x15: Array[Int]^,
      low: Int, high: Int, flags: Int )
  :   Unit =

    start
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7, low, high, flags )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m0, m1, m2, m3, m4, m5, m6, m7 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m2, m6, m3, m10, m7, m0, m4, m13 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m1, m11, m12, m5, m9, m14, m15, m8 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m3, m4, m10, m12, m13, m2, m7, m14 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m6, m5, m9, m0, m11, m15, m8, m1 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m10, m7, m12, m9, m14, m3, m13, m15 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m4, m0, m11, m2, m5, m8, m1, m6 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m12, m13, m9, m11, m15, m10, m14, m8 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m7, m2, m5, m3, m0, m1, m6, m4 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m9, m14, m11, m5, m8, m12, m15, m1 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m13, m3, m0, m10, m2, m6, m4, m7 )

    columns
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m11, m15, m5, m0, m1, m9, m8, m6 )

    diagonals
      ( x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        m14, m10, m2, m12, m3, m4, m7, m13 )

    finish
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15 )

  // Every chunk's chaining value, before its first block: the key.
  def seed
    ( cv0: Array[Int]^, cv1: Array[Int]^, cv2: Array[Int]^, cv3: Array[Int]^, cv4: Array[Int]^,
      cv5: Array[Int]^, cv6: Array[Int]^, cv7: Array[Int]^,
      k0: Int, k1: Int, k2: Int, k3: Int, k4: Int, k5: Int, k6: Int, k7: Int )
  :   Unit =

    cv0.simd: c0 =>
      cv1.simd: c1 =>
        cv2.simd: c2 =>
          cv3.simd: c3 =>
            cv4.simd: c4 =>
              cv5.simd: c5 =>
                cv6.simd: c6 =>
                  cv7.simd: c7 =>
                    c0() = k0
                    c1() = k1
                    c2() = k2
                    c3() = k3
                    c4() = k4
                    c5() = k5
                    c6() = k6
                    c7() = k7

  // The words of block `block` of each of `count` chunks from `offset`, little-endian, as
  // BLAKE3 reads its blocks: word `j` of every chunk into `mj`, one chunk to each lane.
  def transpose
    ( input: Array[Byte]^{caps.any.rd}, offset: Int, count: Int, block: Int,
      m0: Array[Int]^, m1: Array[Int]^, m2: Array[Int]^, m3: Array[Int]^, m4: Array[Int]^,
      m5: Array[Int]^, m6: Array[Int]^, m7: Array[Int]^, m8: Array[Int]^, m9: Array[Int]^,
      m10: Array[Int]^, m11: Array[Int]^, m12: Array[Int]^, m13: Array[Int]^, m14: Array[Int]^,
      m15: Array[Int]^ )
  :   Unit =

    Interval.zerary(0, count).each: chunk =>
      val at = offset + 1024*chunk.n0 + 64*block

      // The caller has checked that `count` whole chunks from `offset` lie in the input, and
      // the furthest word read is the last of a block, so every one lies inside a chunk.
      val word0 = input.readWordUnchecked(at + 0)
      m0(chunk.n0) = word0.toInt
      m1(chunk.n0) = (word0 >>> 32).toInt
      val word1 = input.readWordUnchecked(at + 8)
      m2(chunk.n0) = word1.toInt
      m3(chunk.n0) = (word1 >>> 32).toInt
      val word2 = input.readWordUnchecked(at + 16)
      m4(chunk.n0) = word2.toInt
      m5(chunk.n0) = (word2 >>> 32).toInt
      val word3 = input.readWordUnchecked(at + 24)
      m6(chunk.n0) = word3.toInt
      m7(chunk.n0) = (word3 >>> 32).toInt
      val word4 = input.readWordUnchecked(at + 32)
      m8(chunk.n0) = word4.toInt
      m9(chunk.n0) = (word4 >>> 32).toInt
      val word5 = input.readWordUnchecked(at + 40)
      m10(chunk.n0) = word5.toInt
      m11(chunk.n0) = (word5 >>> 32).toInt
      val word6 = input.readWordUnchecked(at + 48)
      m12(chunk.n0) = word6.toInt
      m13(chunk.n0) = (word6 >>> 32).toInt
      val word7 = input.readWordUnchecked(at + 56)
      m14(chunk.n0) = word7.toInt
      m15(chunk.n0) = (word7 >>> 32).toInt

  // The chaining values of `count` whole chunks of `input` from `offset`, the first numbered
  // `counter`, as eight arrays: the first word of every chunk's value, then the second, and so
  // on. The counters of the chunks must not carry into the high word, which the caller ensures.
  def chunks
    ( input: Array[Byte]^{caps.any.rd}, offset: Int, count: Int, key: Array[Int]^{},
      counter: Long, flags: Int )
  :   ( Array[Int]^{}, Array[Int]^{}, Array[Int]^{}, Array[Int]^{}, Array[Int]^{},
        Array[Int]^{}, Array[Int]^{}, Array[Int]^{} ) =

    val cv0: Array[Int]^ = Array.allocate[Int](count)
    val cv1: Array[Int]^ = Array.allocate[Int](count)
    val cv2: Array[Int]^ = Array.allocate[Int](count)
    val cv3: Array[Int]^ = Array.allocate[Int](count)
    val cv4: Array[Int]^ = Array.allocate[Int](count)
    val cv5: Array[Int]^ = Array.allocate[Int](count)
    val cv6: Array[Int]^ = Array.allocate[Int](count)
    val cv7: Array[Int]^ = Array.allocate[Int](count)
    val m0: Array[Int]^ = Array.allocate[Int](count)
    val m1: Array[Int]^ = Array.allocate[Int](count)
    val m2: Array[Int]^ = Array.allocate[Int](count)
    val m3: Array[Int]^ = Array.allocate[Int](count)
    val m4: Array[Int]^ = Array.allocate[Int](count)
    val m5: Array[Int]^ = Array.allocate[Int](count)
    val m6: Array[Int]^ = Array.allocate[Int](count)
    val m7: Array[Int]^ = Array.allocate[Int](count)
    val m8: Array[Int]^ = Array.allocate[Int](count)
    val m9: Array[Int]^ = Array.allocate[Int](count)
    val m10: Array[Int]^ = Array.allocate[Int](count)
    val m11: Array[Int]^ = Array.allocate[Int](count)
    val m12: Array[Int]^ = Array.allocate[Int](count)
    val m13: Array[Int]^ = Array.allocate[Int](count)
    val m14: Array[Int]^ = Array.allocate[Int](count)
    val m15: Array[Int]^ = Array.allocate[Int](count)
    val x0: Array[Int]^ = Array.allocate[Int](count)
    val x1: Array[Int]^ = Array.allocate[Int](count)
    val x2: Array[Int]^ = Array.allocate[Int](count)
    val x3: Array[Int]^ = Array.allocate[Int](count)
    val x4: Array[Int]^ = Array.allocate[Int](count)
    val x5: Array[Int]^ = Array.allocate[Int](count)
    val x6: Array[Int]^ = Array.allocate[Int](count)
    val x7: Array[Int]^ = Array.allocate[Int](count)
    val x8: Array[Int]^ = Array.allocate[Int](count)
    val x9: Array[Int]^ = Array.allocate[Int](count)
    val x10: Array[Int]^ = Array.allocate[Int](count)
    val x11: Array[Int]^ = Array.allocate[Int](count)
    val x12: Array[Int]^ = Array.allocate[Int](count)
    val x13: Array[Int]^ = Array.allocate[Int](count)
    val x14: Array[Int]^ = Array.allocate[Int](count)
    val x15: Array[Int]^ = Array.allocate[Int](count)
    val low = counter.toInt
    val high = (counter >>> 32).toInt

    seed
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        key.at(Ordinal.zerary(0)).or(0), key.at(Ordinal.zerary(1)).or(0),
        key.at(Ordinal.zerary(2)).or(0), key.at(Ordinal.zerary(3)).or(0),
        key.at(Ordinal.zerary(4)).or(0), key.at(Ordinal.zerary(5)).or(0),
        key.at(Ordinal.zerary(6)).or(0), key.at(Ordinal.zerary(7)).or(0) )

    transpose
      ( input, offset, count, 0,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags | 1 )

    transpose
      ( input, offset, count, 1,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 2,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 3,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 4,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 5,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 6,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 8,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 9,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 10,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 11,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 12,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 13,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 14,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags )

    transpose
      ( input, offset, count, 15,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15 )

    compress
      ( cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7,
        m0, m1, m2, m3, m4, m5, m6, m7,
        m8, m9, m10, m11, m12, m13, m14, m15,
        x0, x1, x2, x3, x4, x5, x6, x7,
        x8, x9, x10, x11, x12, x13, x14, x15,
        low, high, flags | 2 )

    ( Array.freeze(cv0), Array.freeze(cv1), Array.freeze(cv2), Array.freeze(cv3),
      Array.freeze(cv4), Array.freeze(cv5), Array.freeze(cv6), Array.freeze(cv7) )
