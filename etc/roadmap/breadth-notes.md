> These are the engineering notes for the roadmap's `breadth` theme as they stood at the review of
> 2026-10-21: the reasoning, measurements and recipes behind each item. The published page is
> `doc/roadmap/breadth.md`, and the status of each item is in `doc/roadmap/status.tel`. Figures here
> are a snapshot and are measured again before they are relied on.

# Standards Breadth

Soundness implements standards rather than inventing alternatives to them, and the shelf is
already long: HTTP/2, WebSocket, TLS, CBOR, Protocol Buffers, tar, zip, xz, PDF, TrueType,
X.509, COSE, iCalendar, OAuth 2, OpenAPI, LSP, MCP and dozens more, with RFC citations in the
code. But batteries-included is judged by what a production team reaches for and fails to
find. This track is a fixed target list, drained in order of how often that reach happens.

The list is deliberately closed: five standards, chosen because each completes a story the
platform already tells. JOSE/JWT is the largest hole — token-based authentication is ubiquitous,
and the neighboring pieces (COSE, OAuth 2, X.509) already exist. TOML is table stakes for
interoperating with the wider tooling world. WebAuthn completes web authentication.
QUIC/HTTP-3 and IMAP round out transport and mail. Only the first three sit inside the
production-readiness gate; the rest lie beyond it. A row is complete
when its module ships with tests, error pages and a topic guide — the same bar as every other
module, because a battery that is undocumented or partial is not included, merely present.

```tabular
column  Item
column  Standard
column  Horizon
column  In the gate
row  brd-1  JOSE: JWS, JWE, JWK, JWT (RFC 7515–7519)  near  yes
row  brd-2  TOML  near  yes
row  brd-3  WebAuthn  mid  yes
row  brd-4  QUIC and HTTP/3 (RFC 9000, RFC 9114)  long  no
row  brd-5  IMAP (RFC 9051)  long  no
```

## brd-1: JOSE

Horizon: near

Signed and encrypted tokens: JWS, JWE, JWK and JWT, building on the primitives enigmatic
already provides, alongside its COSE support.

Done when: the module ships with tests, error pages and a `doc/soundness/modules/` topic, and
round-trips the RFC 7515/7516 example vectors.

Done: #2530 (2026-11-20). sigillate: `Jws`, `Jwe`, `Jwk` and `Jwt`, with every algorithm of RFC 7518
but `zip` compression, and EdDSA and X25519 from RFC 8037; a bearer-token handler for
scintillate, and key sets fetched over HTTP. The examples of RFC 7515 appendix A and RFC 7516
appendix A are its tests, read from the RFCs' text. enigmatic gained the primitives it lacked:
key derivation, AES key wrap, AES-CBC with HMAC, RSA-OAEP and RSA-PSS.

## brd-2: TOML

Horizon: near

The configuration format the wider tooling world speaks. Soundness configures itself with TEL;
it still reads what others write.

Done when: the module ships with tests, error pages and a `doc/soundness/modules/` topic, and
passes the standard TOML compliance suite.

## brd-3: WebAuthn

Horizon: mid
Needs: brd-1

Passwordless authentication for the web stack, completing the story OAuth 2 and JOSE begin.
The COSE support it depends on — COSE keys and the asymmetric signature algorithms — arrived
with `brd-1`, as did the reading and chain validation of the X.509 certificates an attestation
carries.

Done when: the module ships with tests, error pages and a `doc/soundness/modules/` topic, and a
scripted registration-and-assertion ceremony passes against a reference authenticator.

Done: #2530 (2026-11-20). chatelaine: The relying party's two ceremonies, with every check of
WebAuthn Level 2 §7.1 and §7.2, and the `none` and `packed` attestation formats. The
reference authenticator is the specification's own: the registration and authentication
outputs of its test vectors, for ES256, ES384, ES512, RS256 and Ed25519 credentials, are
accepted, with packed attestations validated to the vectors' trust root. A software
authenticator in the test sources scripts whole ceremonies, and the ways they are refused.
A browser's virtual authenticator has not been driven.

## brd-4: QUIC and HTTP/3

Horizon: long

The transport successor. HTTP/2 and HPACK are already native; QUIC extends the same treatment
below them.

Done when: the module ships with tests, error pages and a `doc/soundness/modules/` topic, and
interoperates with a reference HTTP/3 server and client.

## brd-5: IMAP

Horizon: long

Mail retrieval, completing what caduceus's SMTP support begins.

Done when: the module ships with tests, error pages and a `doc/soundness/modules/` topic, and a
scripted session passes against a reference IMAP server.
