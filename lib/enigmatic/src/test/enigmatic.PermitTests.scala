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
package enigmatic

import soundness.*


// A key for a weak cipher, or of a weak size, needs the permit that using it needs (#2683):
// otherwise a program could create, store and send a key which nothing may use. This file
// imports only the permit for unauthenticated modes, so each weak case here is refused until
// its block imports a stronger one.
object PermitTests extends Suite("crypto-permits", m"Weak-key permit tests"):
  def run(): Unit =
    // The message names the permit to import, as well as the cipher it is refused for.
    val permit = "permitDisallowedCrypto"

    test(m"an AES key needs no permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        SymmetricKey.generate[Aes[256] over Cbc against Pkcs7]()
    . assert(_ == Nil)

    test(m"an RSA-2048 key needs no permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak
        PrivateKey.generate[Rsa[2048]]()
    . assert(_ == Nil)

    test(m"a DES key is refused without the permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        SymmetricKey.generate[Des over Cbc against Pkcs7]()
      . map(_.message)
    . assert(_.exists { message => message.contains("Des") && message.contains(permit) })

    test(m"a DES key is accepted with the permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        import cryptoPermits.permitDisallowedCrypto
        SymmetricKey.generate[Des over Cbc against Pkcs7]()
    . assert(_ == Nil)

    test(m"a triple-DES key is refused without the permit"):
      demilitarize:
        import cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        SymmetricKey.generate[TripleDes[168] over Cbc against Pkcs7]()
      . map(_.message)
    . assert(_.exists(_.contains("TripleDes")))

    test(m"a triple-DES key is accepted with the deprecated-crypto permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        import cryptoPermits.permitDeprecatedCrypto
        SymmetricKey.generate[TripleDes[168] over Cbc against Pkcs7]()
    . assert(_ == Nil)

    test(m"a Blowfish key is refused without the permit"):
      demilitarize:
        import cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        SymmetricKey.generate[Blowfish[128] over Cbc against Pkcs7]()
      . map(_.message)
    . assert(_.exists(_.contains("Blowfish")))

    test(m"a Blowfish key is accepted with the permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak, enigmatic.BlockCipher.{Cbc, Pkcs7}
        import cryptoPermits.permitDisallowedCrypto
        SymmetricKey.generate[Blowfish[128] over Cbc against Pkcs7]()
    . assert(_ == Nil)

    test(m"an RSA-1024 key is refused without the permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak
        PrivateKey.generate[Rsa[1024]]()
      . map(_.message)
    . assert(_.exists { message => message.contains("Rsa[(1024") && message.contains(permit) })

    test(m"an RSA-1024 key is accepted with the permit"):
      demilitarize:
        import providers.javaBaseProvider, cloaks.heapCloak
        import cryptoPermits.permitDisallowedCrypto
        PrivateKey.generate[Rsa[1024]]()
    . assert(_ == Nil)
