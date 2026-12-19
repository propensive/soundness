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
package coaxial

import java.net as jn
import java.security as js
import java.security.cert as jsc
import javax.net.ssl as jns

import anticipation.*
import rudiments.*
import vacuous.*

// The choice of a certificate by the name a client asks for (SNI, RFC 6066 §3), as the JSSE
// key manager `Tls.keyed(identities)` builds its context over. The server presents its
// certificate during the handshake, before anything of the protocol above has been said, so
// the name in the `ClientHello` is all there is to choose by; and because the store is
// consulted afresh for each handshake, replacing an identity takes effect for the next one
// without the server stopping.
private[coaxial] object IdentityManager:
  // The `host_name` a handshake's `ClientHello` asked for, if it asked for one.
  private def requested(session: jns.SSLSession | Null): Optional[Text] = session match
    case session: jns.ExtendedSSLSession =>
      var found: Optional[Text] = Unset
      val names = session.getRequestedServerNames.nn.iterator.nn

      while found.absent && names.hasNext do
        names.next() match
          case name: jns.SNIHostName => found = name.getAsciiName.nn.tt
          case _                     => ()

      found

    case _ =>
      Unset

  // Rejects, with the `unrecognized_name` alert, a handshake for a name no identity serves.
  // JSSE consults a matcher only when the client sent a name, so a client which sent none
  // reaches the key manager, and is given the fallback or refused there.
  def matcher(identities: Tls.Identities): jns.SNIMatcher = new jns.SNIMatcher(0):
    def matches(name: jns.SNIServerName | Null): Boolean = name match
      case name: jns.SNIHostName => identities.serves(name.getAsciiName.nn.tt)
      case _                     => true

private[coaxial] class IdentityManager(identities: Tls.Identities)
extends jns.X509ExtendedKeyManager:
  import IdentityManager.requested

  private type Issuers = scala.Array[js.Principal | Null] | Null
  private type Aliases = scala.Array[String | Null] | Null

  private def choose(name: Optional[Text], keyType: String | Null): String | Null =
    if keyType == null then null
    else identities.select(name, keyType.tt).lay(null: String | Null)(_.alias.s)

  private def offer(keyTypes: scala.Array[String | Null] | Null): String | Null =
    var found: String | Null = null

    if keyTypes != null then
      var index = 0

      while found == null && index < keyTypes.length do
        found = choose(Unset, keyTypes(index))
        index += 1

    found

  def chooseServerAlias(keyType: String | Null, issuers: Issuers, socket: jn.Socket | Null)
  :   String | Null =

    socket match
      case socket: jns.SSLSocket => choose(requested(socket.getHandshakeSession), keyType)
      case _                     => choose(Unset, keyType)

  override def chooseEngineServerAlias
    ( keyType: String | Null, issuers: Issuers, engine: jns.SSLEngine | Null )
  :   String | Null =

    if engine == null then choose(Unset, keyType)
    else choose(requested(engine.getHandshakeSession), keyType)

  // A client which presents an identity has no name to choose it by: it presents its one.
  def chooseClientAlias
    ( keyTypes: scala.Array[String | Null] | Null, issuers: Issuers, socket: jn.Socket | Null )
  :   String | Null =

    offer(keyTypes)

  override def chooseEngineClientAlias
    ( keyTypes: scala.Array[String | Null] | Null, issuers: Issuers, engine: jns.SSLEngine | Null )
  :   String | Null =

    offer(keyTypes)

  def getServerAliases(keyType: String | Null, issuers: Issuers): Aliases = null
  def getClientAliases(keyType: String | Null, issuers: Issuers): Aliases = null

  def getPrivateKey(alias: String | Null): js.PrivateKey | Null =
    if alias == null then null
    else identities.known(alias.tt).lay(null: js.PrivateKey | Null)(_.key)

  def getCertificateChain(alias: String | Null): scala.Array[jsc.X509Certificate | Null] | Null =
    if alias == null then null
    else identities.known(alias.tt).absolve match
      case Unset => null

      // The array is new, so it is made in its own branch: a fresh array cannot be the one result
      // type of a `lay`.
      case identity: Tls.Identity =>
        // A chain is a few certificates, counted once to make the array the JDK asks for.
        import denominative.size, proscenium.dysasymptotics.linearSize
        val chain = new scala.Array[jsc.X509Certificate | Null](identity.chain.size)
        identity.chain.indexed.each: (certificate, index) => chain(index.n0) = certificate
        chain
