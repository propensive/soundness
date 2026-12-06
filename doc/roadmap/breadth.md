# Standards Breadth

Soundness implements standards and does not invent alternatives to them. The shelf is long:
HTTP/2, WebSocket, TLS, CBOR, Protocol Buffers, tar, zip, xz, PDF, TrueType, X.509, COSE,
iCalendar, OAuth 2, OpenAPI, the Language Server Protocol, the Model Context Protocol and dozens
more, each written against its specification.

A platform that includes the batteries is judged by what a team reaches for and does not find.
This theme is a short list of standards that complete a story the platform already tells. A
standard counts as present when its library has tests, error pages and a tutorial, which is the
bar for every library. One that is partial or undocumented is not included.

## Where it stands

Token-based authentication is complete. Signed and encrypted tokens (JOSE and JWT) are tested
against the examples in their RFCs. OpenID Connect builds on them, and WebAuthn adds
passwordless sign-in, tested against the vectors in its specification. A server can obtain and
renew its own HTTPS certificates through ACME.

## What comes next

TOML is the nearest gap (`brd-2`). The platform configures itself with TEL, but it has to read
what the rest of the world writes, and TOML is what many tools write. It is the last standard
the gate requires.

Two larger ones lie beyond the gate. QUIC and HTTP/3 extend the treatment already given to
HTTP/2 down into the transport (`brd-4`). IMAP completes mail, alongside the existing support
for sending it (`brd-5`).

The list is short on purpose, and it is not closed. A standard joins it when a real application
built with Soundness needs it and has had to go elsewhere.
