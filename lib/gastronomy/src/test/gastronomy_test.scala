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

import providers.javaBaseProvider, providers.soundnessProvider
import cryptoPermits.permitDisallowedCrypto   // the suite exercises MD5 and SHA-1

import alphabets.hexUpperCase

object Tests extends Suite("hashing", m"Gastronomy tests"):

  val request: Text = t"""
    |-----BEGIN CERTIFICATE REQUEST-----
    |MIIB9TCCAWACAQAwgbgxGTAXBgNVBAoMEFF1b1ZhZGlzIExpbWl0ZWQxHDAaBgNV
    |BAsME0RvY3VtZW50IERlcGFydG1lbnQxOTA3BgNVBAMMMFdoeSBhcmUgeW91IGRl
    |Y29kaW5nIG1lPyAgVGhpcyBpcyBvbmx5IGEgdGVzdCEhITERMA8GA1UEBwwISGFt
    |aWx0b24xETAPBgNVBAgMCFBlbWJyb2tlMQswCQYDVQQGEwJCTTEPMA0GCSqGSIb3
    |DQEJARYAMIGfMA0GCSqGSIb3DQEBAQUAA4GNADCBiQKBgQCJ9WRanG/fUvcfKiGl
    |EL4aRLjGt537mZ28UU9/3eiJeJznNSOuNLnF+hmabAu7H0LT4K7EdqfF+XUZW/2j
    |RKRYcvOUDGF9A7OjW7UfKk1In3+6QDCi7X34RE161jqoaJjrm/T18TOKcgkkhRzE
    |apQnIDm0Ea/HVzX/PiSOGuertwIDAQABMAsGCSqGSIb3DQEBBQOBgQBzMJdAV4QP
    |Awel8LzGx5uMOshezF/KfP67wJ93UW+N7zXY6AwPgoLj4Kjw+WtU684JL8Dtr9FX
    |ozakE+8p06BpxegR4BR3FMHf6p+0jQxUEAkAyb/mVgm66TyghDGC6/YkiKoZptXQ
    |98TwDIK/39WEB/V607As+KoYazQG8drorw==
    |-----END CERTIFICATE REQUEST-----
    """.s.stripMargin.show

  val pangram: Text = t"The quick brown fox jumps over the lazy dog"

  def run(): Unit =
    test(m"Sha256, Hex"):
      t"Hello world".digest[Sha2[256]].serialize[Hex]
    . assert(_ == t"64EC88CA00B268E5BA1A35678A1B5316D212F4F366B2477232534A8AECA37F3C")

    test(m"A digest decodes from its hexadecimal text"):
      unsafely:
        t"64ec88ca00b268e5ba1a35678a1b5316d212f4f366b2477232534a8aeca37f3c".as[Digest in Sha2[256]]
    . assert(_ == t"Hello world".digest[Sha2[256]])

    // Monotonous's own suite also runs as a native binary, where `demilitarize` (a JVM compiler
    // plugin) is unavailable, so this is tested from here. The alphabet's size and character
    // checks are not: they are raised while inlining, which `demilitarize` does not capture in
    // a clean build.
    test(m"An alphabet cannot be constructed without the compile-time check"):
      demilitarize(new Alphabet[Hex](t"0123", false, Map(), 4)).nil
    . assert(!_)

    test(m"Md5, Base64"):
      import alphabets.base64Standard
      t"Hello world".digest[Md5].serialize[Base64]
    . assert(_ == t"PiWWCnnbxptnTNTsZ6csYg==")

    test(m"Sha1, Base64Url"):
      import alphabets.base64Url
      t"Hello world".digest[Sha1].data.serialize[Base64]
    . assert(_ == t"e1AsOh9IyGCa4hLN-2Od7jlnP14")

    test(m"Sha384, Base64"):
      import alphabets.base64Standard
      t"Hello world".digest[Sha2[384]].serialize[Base64]
    . assert(_ == t"kgOwxEOf0eauWHiGYze3xTKs1tkmAVDIAxjoq4wnzjMBifjflPuJDfHSmP82Bifh")

    test(m"Sha512, Base64"):
      import alphabets.base64Standard
      t"Hello world".digest[Sha2[512]].serialize[Base64]
    . assert(_ == t"t/eDuu2Cl/DbkXRiGE/08I5pwtXl95qUJgD5cl9Yzh8pwYE5v4CwbA//K900c4RS7PQMSIwip+PYDN9vnBwNRw==")

    test(m"Encode to Binary"):
      import alphabets.binaryStandard
      Array[Byte](1, 2, 3, 4).serialize[Binary]
    . assert(_ == t"00000001000000100000001100000100")

    test(m"Long digest covers the low nibble"):
      0L.digest[Sha2[256]].serialize[Hex] != 0xfL.digest[Sha2[256]].serialize[Hex]
    . assert(identity(_))

    test(m"Long digest covers the high nibble"):
      0L.digest[Sha2[256]].serialize[Hex]
      != 0xf000000000000000L.digest[Sha2[256]].serialize[Hex]
    . assert(identity(_))

    test(m"Blake3 via Hash typeclass, empty input"):
      Array[Byte]().digest[Blake3].serialize[Hex]
    . assert: digest =>
        digest == t"AF1349B9F5F9A1A6A0404DEA36DCC9499BCB25C9ADC112B7CC9A93CAE41F3262"

    val key: Array[Byte]^{} = Array.unsafeFrozen(Blake3TestVectors.Key.getBytes("UTF-8").nn)
    val context: Text = Blake3TestVectors.ContextString.tt

    suite(m"Blake3 official test vectors"):
      Blake3TestVectors.cases.each: vector =>
        val input = Array.tabulate(vector.inputLen)(i => (i % 251).toByte)
        val expectedHash      = vector.hash.toUpperCase.nn.tt
        val expectedKeyed     = vector.keyedHash.toUpperCase.nn.tt
        val expectedDerived   = vector.deriveKey.toUpperCase.nn.tt

        test(m"hash, inputLen=${vector.inputLen}"):
          Blake3.hashOf(input, 131).serialize[Hex]
        . assert(_ == expectedHash)

        test(m"keyedHash, inputLen=${vector.inputLen}"):
          Blake3.keyedHash(key, input, 131).serialize[Hex]
        . assert(_ == expectedKeyed)

        test(m"deriveKey, inputLen=${vector.inputLen}"):
          Blake3.deriveKey(context, input, 131).serialize[Hex]
        . assert(_ == expectedDerived)

    // The same vectors with the chunks compressed in vectors: from 8193 bytes, some chunks are
    // compressed together, and at 102400 in two batches, the second numbered from the 65th chunk.
    suite(m"Blake3 official test vectors, tuned for vectors"):
      import performanceTuning.simdBlake3Hashing

      Blake3TestVectors.cases.each: vector =>
        val input = Array.tabulate(vector.inputLen)(i => (i % 251).toByte)

        test(m"tuned hash, inputLen=${vector.inputLen}"):
          Blake3.hashOf(input, 131).serialize[Hex]
        . assert(_ == vector.hash.toUpperCase.nn.tt)

        test(m"tuned keyedHash, inputLen=${vector.inputLen}"):
          Blake3.keyedHash(key, input, 131).serialize[Hex]
        . assert(_ == vector.keyedHash.toUpperCase.nn.tt)

        test(m"tuned deriveKey, inputLen=${vector.inputLen}"):
          Blake3.deriveKey(context, input, 131).serialize[Hex]
        . assert(_ == vector.deriveKey.toUpperCase.nn.tt)

        test(m"tuned digest through Hash, inputLen=${vector.inputLen}"):
          input.digest[Blake3].serialize[Hex]
        . assert(_ == vector.hash.toUpperCase.nn.tt.keep(64))

    // The pure-Scala hash implementations (used off the JVM, where `MessageDigest` is absent) are
    // exercised directly here against the NIST/RFC "abc" vectors and cross-validated against the
    // JDK for random inputs across the block-boundary sizes.
    suite(m"Pure hash implementations"):
      def hex(digestion: Digestion^, message: Text): Text =
        digestion.append(Array.unsafeFrozen(message.s.getBytes("UTF-8").nn))
        digestion.digest().serialize[Hex]

      test(m"pure SHA-256 of \"abc\""):
        hex(PureHashes.sha2(256), t"abc")
      . assert(_ == t"BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD")

      test(m"pure SHA-224 of \"abc\""):
        hex(PureHashes.sha2(224), t"abc")
      . assert(_ == t"23097D223405D8228642A477BDA255B32AADBCE4BDA0B3F7E36C9DA7")

      test(m"pure SHA-384 of \"abc\""):
        hex(PureHashes.sha2(384), t"abc")
      . assert: digest =>
          digest == t"CB00753F45A35E8BB5A03D699AC65007272C32AB0EDED1631A8B605A43FF5BED"
              + t"8086072BA1E7CC2358BAECA134C825A7"

      test(m"pure SHA-512 of \"abc\""):
        hex(PureHashes.sha2(512), t"abc")
      . assert: digest =>
          digest == t"DDAF35A193617ABACC417349AE20413112E6FA4E89A97EA20A9EEEE64B55D39A"
              + t"2192992A274FC1A836BA3C23A3FEEBBD454D4423643CE80E2A9AC94FA54CA49F"

      test(m"pure SHA-1 of \"abc\""):
        hex(PureHashes.sha1, t"abc")
      . assert(_ == t"A9993E364706816ABA3E25717850C26C9CD0D89D")

      test(m"pure MD5 of \"abc\""):
        hex(PureHashes.md5, t"abc")
      . assert(_ == t"900150983CD24FB0D6963F7D28E17F72")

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

    suite(m"Windowed digestion"):
      val payload: Data = Array.tabulate(200001)(i => ((i*31 + 7) & 0xff).toByte)

      // Feed the windowed `append` deliberately misaligned slices of a buffer with a
      // nonzero base offset, so block-boundary carry and offset arithmetic are exercised.
      def windowed(digestion: Digestion^): Text =
        val buffer = Array.allocate[Byte](payload.length + 13)
        buffer.place(payload, 0, 13, payload.length)
        val array = Array.freeze(buffer)
        var offset = 13
        var step = 1

        while offset < array.length do
          val count = step.min(array.length - offset)
          digestion.append(array, offset, count)
          offset += count
          step = step*3 + 1

        digestion.digest().serialize[Hex]

      def whole(digestion: Digestion^): Text =
        digestion.append(payload)
        digestion.digest().serialize[Hex]

      test(m"windowed pure SHA-256 matches whole-value append"):
        windowed(PureHashes.sha2(256))
      . assert(_ == whole(PureHashes.sha2(256)))

      test(m"windowed pure SHA-512 matches whole-value append"):
        windowed(PureHashes.sha2(512))
      . assert(_ == whole(PureHashes.sha2(512)))

      test(m"windowed pure SHA-1 matches whole-value append"):
        windowed(PureHashes.sha1)
      . assert(_ == whole(PureHashes.sha1))

      test(m"windowed pure MD5 matches whole-value append"):
        windowed(PureHashes.md5)
      . assert(_ == whole(PureHashes.md5))

      // The pure CRC-32 is corpuscular's accumulator now, reached through the Soundness provider
      // rather than a second implementation here.
      test(m"windowed pure CRC-32 matches whole-value append"):
        windowed(SoundnessHashing.crc32.digestion())
      . assert(_ == whole(SoundnessHashing.crc32.digestion()))

      test(m"windowed pure CRC-64 matches whole-value append"):
        windowed(SoundnessHashing.crc64.digestion())
      . assert(_ == whole(SoundnessHashing.crc64.digestion()))

      test(m"windowed pure Adler-32 matches whole-value append"):
        windowed(SoundnessHashing.adler32.digestion())
      . assert(_ == whole(SoundnessHashing.adler32.digestion()))

      test(m"windowed JDK Adler-32 matches whole-value append"):
        windowed(JavaBaseHashing.adler32.digestion())
      . assert(_ == whole(JavaBaseHashing.adler32.digestion()))

      test(m"windowed BLAKE3 matches whole-value append"):
        windowed(Blake3.digestion())
      . assert(_ == whole(Blake3.digestion()))

      test(m"windowed BLAKE3 tuned for vectors matches the scalar hash"):
        windowed(Blake3.digestion()(using Blake3.Tuning.Simd))
      . assert(_ == whole(Blake3.digestion()))

      test(m"windowed JDK SHA-256 matches whole-value append"):
        windowed(JavaBaseHashing.sha2(256).digestion())
      . assert(_ == whole(JavaBaseHashing.sha2(256).digestion()))

      test(m"windowed JDK CRC-32 matches whole-value append"):
        windowed(JavaBaseHashing.crc32.digestion())
      . assert(_ == whole(JavaBaseHashing.crc32.digestion()))

      val chunked: Chain[Data] = Chain.from(payload.stdlib.grouped(7777).map(Array.from(_)))

      test(m"a chunked stream's checksum matches the whole-value digest"):
        chunked.checksum[Sha2[256]].serialize[Hex]
      . assert(_ == payload.digest[Sha2[256]].serialize[Hex])

      test(m"a whole value's checksum matches its digest"):
        payload.checksum[Sha2[256]].serialize[Hex]
      . assert(_ == payload.digest[Sha2[256]].serialize[Hex])

    // Vectors from Guava's `Hashing.murmur3_128()`, whose byte order (h₁ then h₂, each
    // little-endian) the implementation matches exactly; the lengths 16, 17 and 100 cover a whole
    // block, a block and a byte over, and a tail of four bytes after six blocks.
    suite(m"MurmurHash3, 128-bit"):
      import cryptoPermits.permitNonCryptographicHashes
      import providers.soundnessProvider

      val fox = t"The quick brown fox jumps over the lazy dog. "
      val hundred = fox+fox+t"0123456789"

      test(m"Empty input"):
        t"".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"00000000000000000000000000000000")

      test(m"One byte"):
        t"a".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"897859f6655555855a890e51483ab5e6")

      test(m"Five bytes"):
        t"hello".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"029bbd41b3a7d8cb191dae486a901e5b")

      test(m"Forty-three bytes"):
        t"The quick brown fox jumps over the lazy dog".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"6c1b07bc7bbc4be347939ac4a93c437a")

      test(m"Exactly one block"):
        t"0123456789abcdef".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"a7d14acf946de04bda08a7635c5bc387")

      test(m"One block and a byte"):
        t"0123456789abcdef0".digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"75c0a58587ae24ebca283131b368fb73")

      test(m"A hundred bytes"):
        hundred.digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"7cb21b1fb994474dd6bf036a4dd6ef8c")

      test(m"A thousand zero bytes"):
        Array.fill[Byte](1000)(0.toByte).digest[Murmur3].serialize[Hex].lower
      . assert(_ == t"567bc8933cbaf22f95fc9e8a894740a9")

      test(m"Digesting in pieces equals digesting whole"):
        Digester(_ => ()).digest(fox).digest(fox).digest(t"0123456789").apply[Murmur3]
        . serialize[Hex].lower
      . assert(_ == t"7cb21b1fb994474dd6bf036a4dd6ef8c")

      test(m"Pieces that straddle the block boundaries"):
        Digester(_ => ()).digest(t"The qui").digest(t"ck brown fox jumps o")
        . digest(t"ver the lazy dog. The quick brown fox jumps over the lazy dog. 0123456789")
        . apply[Murmur3].serialize[Hex].lower
      . assert(_ == t"7cb21b1fb994474dd6bf036a4dd6ef8c")

      test(m"A seeded digestion"):
        val digestion = Murmur3.digestion(42L)
        summon[Text is Digestible].digest(digestion, t"hello")
        digestion.digest().serialize[Hex].lower
      . assert(_ == t"086faf60c9b3b8c47abcefb075b83423")

    // The point of corpuscular hosting the checksum algorithms: a checksum is digested through
    // exactly the same `.digest[…]` surface as a cryptographic hash, and provider selection is
    // the same single import. `123456789` has the published CRC-32 check value 0xcbf43926.
    // Each digest additionally concedes that a checksum is not a hash.
    suite(m"Checksums through the digest API"):
      import cryptoPermits.permitNonCryptographicHashes

      test(m"CRC-32 of the standard check vector, via the JDK provider"):
        import providers.javaBaseProvider
        t"123456789".digest[Crc32].serialize[Hex].lower
      . assert(_ == t"cbf43926")

      test(m"CRC-32 agrees between the JDK and Soundness providers"):
        val jdk =
          locally:
            import providers.javaBaseProvider
            t"123456789".digest[Crc32].serialize[Hex]

        val pure =
          locally:
            import providers.soundnessProvider
            t"123456789".digest[Crc32].serialize[Hex]

        jdk == pure
      . assert(_ == true)

      test(m"Adler-32 agrees between the JDK and Soundness providers"):
        val jdk =
          locally:
            import providers.javaBaseProvider
            t"123456789".digest[Adler32].serialize[Hex]

        val pure =
          locally:
            import providers.soundnessProvider
            t"123456789".digest[Adler32].serialize[Hex]

        jdk == pure
      . assert(_ == true)

      // The JDK has no CRC-64, so only the Soundness provider offers it — the same disjoint-
      // provider arrangement BLAKE3 already relies on.
      test(m"CRC-64 digests under the Soundness provider"):
        import providers.soundnessProvider
        t"123456789".digest[Crc64].serialize[Hex].lower
      . assert(_ == t"995dc9bbdf1939fa")

    suite(m"Feistel networks"):
      // A mixing round whose output is negative for most inputs, which is what the high word
      // of the result depends on being masked rather than sign-extended.
      def mix(value: Int, key: Int): Int = value*key + 0x9E3779B9

      test(m"no subkeys leave the input alone"):
        Feistel(Nil, mix)(0x0123456789abcdefL)
      . assert(_ == 0x0123456789abcdefL)

      // One round moves the low word up and leaves `high ^ round(low)` below it; with a round
      // function of -1 the XOR is negative, so a sign-extending widening would fill the whole
      // high word with ones and lose the word just shifted in.
      test(m"a round with a negative result keeps the high word"):
        Feistel(List(1), (_, _) => -1)(0x0000000100000002L)
      . assert(_ == 0x00000002fffffffeL)

      test(m"a round with a positive result keeps the high word"):
        Feistel(List(1), (_, _) => 1)(0x0000000100000002L)
      . assert(_ == 0x0000000200000000L)

      test(m"four rounds mix the whole word"):
        Feistel(List(3, 5, 7, 11), mix)(0x0123456789abcdefL)
      . assert(_ == 0xa7e731b19c3aeda5L)

      test(m"distinct inputs give distinct outputs"):
        Set.from((0 until 3000).map(index => Feistel(List(3), mix)(index.toLong))).size
      . assert(_ == 3000)

      // Each round sets the high word to the low word it was given, so the two halves of a
      // round-tripped value can be recovered by running the rounds backwards.
      test(m"the rounds are reversible"):
        val keys = List(3, 5, 7, 11)

        def unround(value: Long, key: Int): Long =
          val low = (value >>> 32).toInt
          val high = value.toInt ^ mix(low, key)
          (high.toLong << 32) | (low.toLong & 0xffffffffL)

        var value = Feistel(keys, mix)(0x0123456789abcdefL)
        keys.reverse.each: key =>
          value = unround(value, key)

        value
      . assert(_ == 0x0123456789abcdefL)

    suite(m"The non-cryptographic concession"):
      test(m"digesting with a checksum needs the permit"):
        demilitarize:
          import providers.javaBaseProvider
          t"123456789".digest[Crc32]
        . map(_.message)
      . assert(!_.nil)

      test(m"digesting with SHA-2 needs no permit"):
        demilitarize:
          import providers.javaBaseProvider
          t"123456789".digest[Sha2[256]]
      . assert(_ == Nil)

    // The multihash envelope (#568), checked against the specification's own published test
    // vectors (multiformats/multihash `tests/values/test_cases.csv`): the input bytes are hashed,
    // enveloped, and the result compared to the multihash the vector gives.
    suite(m"Multihash"):
      import providers.javaBaseProvider
      import strategies.throwUnsafely
      import errorDiagnostics.stackTracesDiagnostics

      def hex(text: Text): Data =
        Array.unsafeFrozen:
          text.s.grouped(2).map(java.lang.Integer.parseInt(_, 16).toByte).toArray

      def rendered(multihash: Multihash): Text =
        multihash.serialize.to[List].map(byte => String.format("%02x", Int.box(byte & 255)).nn.tt).join

      // The vectors' `input` column is the ASCII *string* of those hex characters — the
      // generator pipes lines of text into the `multihash` tool — not bytes to be decoded.
      // Hashing the decoded bytes instead yields a digest that matches no vector.
      val input = t"431fb5d4c9b735ba1a34d0df045118806ae2336f2c"
      val input2 = t"2d6db2d7882fa8b7d56e74b8e24036deb475de8c94"

      test(m"SHA-1 envelope matches the published vector"):
        rendered(Multihash(input.digest[Sha1]))
      . assert(_ == t"1114e861e452cfd84dca9a176258c3d06e020a0c93d8")

      test(m"SHA-2-256 envelope matches the published vector"):
        rendered(Multihash(input.digest[Sha2[256]]))
      . assert(_ == t"1220ffb31f07aa15348368c90c73a834dbf9f8710365860fa0fd4ddce9ac2782cc17")

      val sha512Vector =
        t"1340abffa1926b038a2f1833092d93859ba2ee56e07a86b158200fc7d4d5d1eaf350b0f0e51"
        + t"1ea6f5043a9f4a7c7886f93355652114709d75b2db4c33741124fd4fe"

      test(m"SHA-2-512 envelope matches the published vector"):
        rendered(Multihash(input.digest[Sha2[512]]))
      . assert(_ == sha512Vector)

      test(m"a second SHA-2-256 vector"):
        rendered(Multihash(input2.digest[Sha2[256]]))
      . assert(_ == t"12203afa34fba2f3572ac56d80f52002e8727dd95f17a2e7c9376a3147a96d3e78ac")

      // Decoding recovers the code and the bytes, and round-trips.
      test(m"parsing a published vector recovers its code"):
        unsafely(Multihash.parse(hex(t"1114e861e452cfd84dca9a176258c3d06e020a0c93d8"))).code
      . assert(_ == 0x11)

      test(m"parsing recovers the registered algorithm name"):
        unsafely(Multihash.parse(hex(t"1220ffb31f07aa15348368c90c73a834dbf9f8710365860fa0fd4ddce9ac2782cc17")))
        . algorithm
      . assert(_ == t"sha2-256")

      test(m"an envelope round-trips through parse"):
        val original = Multihash(input.digest[Sha2[256]])
        unsafely(Multihash.parse(original.serialize)) == original
      . assert(_ == true)

      // A truncated digest is legal — the length is explicit — and the vectors include them.
      test(m"a truncated digest is parsed at its declared length"):
        unsafely(Multihash.parse(hex(t"110ae861e452cfd84dca9a17"))).digest.length
      . assert(_ == 10)

      // An algorithm this library cannot compute is representable, not an error: a consumer may
      // only need to compare or forward it.
      test(m"an unsupported algorithm decodes to its code and bytes"):
        val decoded = unsafely(Multihash.parse(hex(t"1604aabbccdd")))
        (decoded.code, decoded.digest.length, decoded.algorithm)
      . assert(_ == (0x16, 4, Unset))

      // Multi-byte varints: SHA-2-224 is 0x1013, which does not fit in one group.
      test(m"a two-group varint code round-trips"):
        val original = Multihash(0x1013, hex(t"aabbcc"))
        unsafely(Multihash.parse(original.serialize)).code
      . assert(_ == 0x1013)

      test(m"a length shorter than the remaining bytes is rejected"):
        capture[Multihash.Error](Multihash.parse(hex(t"1103aabbccdd"))).reason
      . assert(_ == Multihash.Reason.Trailing)

      test(m"a length longer than the remaining bytes is rejected"):
        capture[Multihash.Error](Multihash.parse(hex(t"1108aabbccdd"))).reason
      . assert(_ == Multihash.Reason.Truncated)

    suite(m"Native-rendering coverage"):
      test(m"gastronomy's types inspect natively"):
        Inspectable.fallbacks(t"Hello world".digest[Sha2[256]].inspect)
      . assert(_ == Nil)

      test(m"A digest shows every byte, in lowercase hexadecimal"):
        t"Hello world".digest[Sha2[256]].inspect
      . assert(_ == t"64ec88ca00b268e5ba1a35678a1b5316d212f4f366b2477232534a8aeca37f3cᴰ")
