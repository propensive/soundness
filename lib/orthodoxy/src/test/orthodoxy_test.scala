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
package orthodoxy

import soundness.*

import charsets.utf8Charset
import codepages.utf8Codepage
import errorDiagnostics.stackTracesDiagnostics
import internetAccess.online
import logging.silentLogging
import strategies.throwUnsafely
import textSanitizers.skipSanitizer
import providers.javaBaseProvider
import cloaks.heapCloak
import formatting.compactJsonFormatting

// A backend which records the token request and answers with a canned response
class TokenServer(canned: () => Http.Response) extends Http.Backend:
  // [test-harness] mock backend recorder var
  @scala.caps.unsafe.untrackedCaptures
  var lastUrl: Optional[Text] = Unset
  // [test-harness]
  @scala.caps.unsafe.untrackedCaptures
  var lastBody: Optional[Text] = Unset

  def request
     ( url: Text, method: Http.Method, headers: List[Http.Header], body: Stream.Source[Data]^ )
     ( using Tactic[Connect.Error] )
  :   Http.Response =
    lastUrl = url
    lastBody = body().memoize.utf8
    canned()

object Tests extends Suite("oauth", m"Orthodoxy Tests"):
  def run(): Unit =
    suite(m"PKCE"):
      test(m"the S256 challenge of RFC 7636's example verifier"):
        Pkce(t"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk").challenge
      . assert(_ == t"E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM")

      test(m"a fresh verifier has 43 URL-safe characters"):
        Pkce().verifier.length
      . assert(_ == 43)

    suite(m"token responses"):
      val json = t"""{"access_token": "tok", "token_type": "Bearer", "expires_in": 3600,
                     "refresh_token": "ref", "scope": "read write"}""".as[Json]

      test(m"a token response is read"):
        val authorization = Authorization.parse(json)
        (authorization.key, authorization.scopes, authorization.refresh, authorization.expiry.present)
      . assert(_ == (t"tok", List(t"read", t"write"), t"ref", true))

      test(m"a response without scopes grants those requested"):
        Authorization.parse(t"""{"access_token": "tok", "token_type": "Bearer"}""".as[Json])
        . grants(List(t"anything"))
      . assert(_ == true)

      test(m"a response naming scopes grants only those"):
        Authorization.parse(json).grants(List(t"admin"))
      . assert(_ == false)

      test(m"a response without an access token is invalid"):
        capture[OAuth.Error](Authorization.parse(t"""{"token_type": "Bearer"}""".as[Json])).reason
      . assert(_ == OAuth.Error.Reason.InvalidJsonResponse)

    suite(m"grants"):
      val issuer = Issuer(url"https://issuer.example/token", t"client-1", t"s3cret")

      def ok(body: Text): Http.Response =
        Http.Response(Http.Ok, contentType = media"application/json")(body)

      test(m"the client-credentials grant posts the grant, the scopes and the client's identity"):
        val server = TokenServer(() => ok(t"""{"access_token": "tok", "token_type": "Bearer"}"""))
        given Http.Backend = server
        val authorization = issuer.clientCredentials(t"read", t"write")
        (authorization.key, server.lastUrl, server.lastBody)
      . assert: result =>
          result(0) == t"tok" && result(1) == t"https://issuer.example/token"
          && result(2) == t"grant_type=client_credentials&scope=read+write&client_id=client-1&client_secret=s3cret"

      test(m"a refresh posts the refresh token"):
        val server = TokenServer(() => ok(t"""{"access_token": "tok2", "token_type": "Bearer"}"""))
        given Http.Backend = server
        issuer.refresh(t"ref").key
      . assert(_ == t"tok2")

      test(m"a refused grant is Unauthorized"):
        given Http.Backend = TokenServer(() => Http.Response(Http.BadRequest)(t"""{"error": "invalid_grant"}"""))
        capture[OAuth.Error](issuer.refresh(t"ref")).reason
      . assert(_ == OAuth.Error.Reason.Unauthorized)

      test(m"an authorization URL carries the scopes, state and PKCE challenge"):
        val flow =
          Issuer
            ( url"https://issuer.example/token", t"client-1", Unset,
              url"https://issuer.example/authorize", url"https://app.example/callback" )

        val pkce = Pkce(t"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
        flow.authorizationUrl(List(t"read"), t"xyz", pkce).show
      . assert(_ == t"https://issuer.example/authorize?client_id=client-1&redirect_uri=https%3A%2F%2Fapp.example%2Fcallback&response_type=code&state=xyz&scope=read&code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM&code_challenge_method=S256")

      test(m"the authorization-code flow needs an authorization endpoint"):
        capture[OAuth.Error](issuer.authorizationUrl(Nil, t"xyz")).reason match
          case OAuth.Error.Reason.Misconfigured(_) => true
          case _                                   => false
      . assert(_ == true)

    suite(m"OpenID Connect"):
      case class Session(nonce: Optional[Text] = Unset, azp: Optional[Text] = Unset)

      val key = PrivateKey.generate[Ecdsa[256]]()
      val keys = Jwks(List(Jwk(key.public).copy(keyId = t"globe-1599")))
      val header = Jose.Header(keyId = t"globe-1599")
      val soon: Instant over Unix = Instant.of[Unix](java.lang.System.currentTimeMillis + 60000L)

      val claims =
        Jwt.Claims
          ( issuer   = t"https://globe.example",
            subject  = t"burbage",
            audience = List(t"client-1"),
            expiry   = soon )

      def response(claims: Jwt.Claims, session: Session = Session()): Authorization =
        val token = Jwt(claims, session).sign(key, header).in[Text]
        Authorization.parse(t"""{"access_token": "tok", "id_token": "$token"}""".as[Json])

      // Whether the ID token is refused.
      def refusal(authorization: Authorization, nonce: Optional[Text] = Unset): Boolean =
        val issuer = t"https://globe.example"
        safely(Oidc.identify[Ecdsa[256]](authorization, keys, issuer, t"client-1", nonce)).absent

      test(m"a token response keeps its ID token"):
        response(claims).identityToken.present
      . assert(_ == true)

      test(m"an ID token from the provider, for this client, identifies the user"):
        Oidc.identify[Ecdsa[256]](response(claims), keys, t"https://globe.example", t"client-1")
        . claims.subject
      . assert(_ == t"burbage")

      test(m"a response with no ID token identifies nobody"):
        refusal(Authorization.parse(t"""{"access_token": "tok"}""".as[Json]))
      . assert(_ == true)

      test(m"an ID token from another issuer is refused"):
        refusal(response(claims.copy(issuer = t"https://rose.example")))
      . assert(_ == true)

      test(m"an ID token for another client is refused"):
        refusal(response(claims.copy(audience = List(t"client-2"))))
      . assert(_ == true)

      test(m"an ID token that has expired is refused"):
        refusal(response(claims.copy(expiry = Instant.of[Unix](1300819380000L))))
      . assert(_ == true)

      test(m"an ID token with no expiry is refused"):
        refusal(response(claims.copy(expiry = Unset)))
      . assert(_ == true)

      test(m"an ID token signed by another key is refused"):
        val other = PrivateKey.generate[Ecdsa[256]]()
        val token = Jwt(claims).sign(other, header).in[Text]
        refusal(Authorization.parse(t"""{"access_token": "tok", "id_token": "$token"}""".as[Json]))
      . assert(_ == true)

      test(m"an ID token must carry the nonce the request sent"):
        ( refusal(response(claims, Session(nonce = t"1599")), t"1599"),
          refusal(response(claims, Session(nonce = t"1601")), t"1599"),
          refusal(response(claims), t"1599") )
      . assert(_ == (false, true, true))

      test(m"an ID token for several audiences must name this client as its party"):
        val shared = claims.copy(audience = List(t"client-1", t"client-2"))

        ( refusal(response(shared)),
          refusal(response(shared, Session(azp = t"client-2"))),
          refusal(response(shared, Session(azp = t"client-1"))) )
      . assert(_ == (true, true, false))

      val metadata =
        t"""{"issuer": "https://globe.example",
             "authorization_endpoint": "https://globe.example/authorize",
             "token_endpoint": "https://globe.example/token",
             "jwks_uri": "https://globe.example/keys"}"""

      def ok(body: Text): Http.Response =
        Http.Response(Http.Ok, contentType = media"application/json")(body)

      test(m"discovery reads the provider's metadata from its well-known URL"):
        val server = TokenServer(() => ok(metadata))
        given Http.Backend = server
        val provider = Oidc.discover(t"https://globe.example")
        (server.lastUrl, provider.keys.show, provider.client(t"client-1").exchange.show)
      . assert(_ == (
          t"https://globe.example/.well-known/openid-configuration",
          t"https://globe.example/keys",
          t"https://globe.example/token" ))

      test(m"metadata for another issuer is refused"):
        given Http.Backend = TokenServer(() => ok(metadata))

        capture[OAuth.Error](Oidc.discover(t"https://rose.example")).reason match
          case OAuth.Error.Reason.Identity(_) => true
          case _                              => false
      . assert(_ == true)

    suite(m"credentials"):
      test(m"a credential is found by the scheme's name"):
        given ("api_key" is Credential to Text) = Credential(t"k-1")
        summon[("api_key" is Credential to Text)].value
      . assert(_ == t"k-1")
