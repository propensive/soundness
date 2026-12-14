## Automatic HTTPS

### About

[ACME](https://www.rfc-editor.org/rfc/rfc8555) is the protocol by which a certificate
authority issues a certificate for a name to whoever shows that they control it, with nobody
in between. It is what [Let's Encrypt](https://letsencrypt.org/) speaks, and so do several
other authorities, public and private.

A server here obtains its own certificates, presents them, and renews them, without a
separate client beside it, a keystore file, or a restart. The pieces are an account with an
authority, an order for some names, a challenge answered for each name, and the certificate
which results. They are all values, and one call keeps a site's certificates current with
them.

### On which authority

No authority is special. An authority is known by the URL of its directory, and everything
else is read from there:

```tabular
column  Authority
column  Directory
row  Let's Encrypt  `https://acme-v02.api.letsencrypt.org/directory`
row  Let's Encrypt, staging  `https://acme-staging-v02.api.letsencrypt.org/directory`
```

Begin with the staging service. Its certificates are not trusted by any browser, so a mistake
costs nothing, and its limits are far higher. The production service limits how many
certificates a domain may have each week, and how many validations may fail each hour, and a
loop which restarts meets those [limits](https://letsencrypt.org/docs/rate-limits/) quickly.

Everything comes from the `soundness` package. A provider of algorithms, a place to keep
keys, an [HTTP client](http-client.md) and the [concurrency](concurrency.md) context which a
server runs under are in scope:

```scala fuel
typecheck
##
import soundness.*

import charsets.utf8Charset
import codepages.utf8Codepage
import cloaks.heapCloak
import errorDiagnostics.stackTracesDiagnostics
import formatting.compactJsonFormatting
import httpBackends.javaNetHttp
import internetAccess.online
import logging.silentLogging
import probates.awaitProbate
import providers.javaBaseProvider
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap
import strategies.throwUnsafely
import textSanitizers.skipSanitizer
import threads.virtualThreads
import webserverErrorPages.minimalErrorPage
```

### Keeping certificates current

`Acme.maintain` is given an authority, somewhere to keep what it obtains, and the names to
certify. It returns at once. What the store already holds is served from the first
handshake; what is missing is obtained; and each certificate is renewed before it expires,
for as long as the enclosing `supervise` lasts.

The authority checks each name by asking for a file over plain HTTP, on port 80.
`acmeChallenge` answers those requests, and gives every other request its own response,
which is usually a redirection to HTTPS:

```scala fuel
typecheck
##
given (Text is Abstractable across Paths to Text) = identity(_)

def site(): Unit = supervise:
  val authority = Acme(url"https://acme-staging-v02.api.letsencrypt.org/directory")
  val store = Acme.Store.directory(t"/var/lib/globe/certificates")
  val hosts = List(host"elsinore.example", host"www.elsinore.example")
  val certified = Acme.maintain(authority, store, hosts, Acme.Consent, Divulgence)
  val secure: HttpUrl = url"https://elsinore.example/"

  SocketServer(80, local = false).handle:
    acmeChallenge(certified)(Redirect(secure))

  SocketServer(443, local = false, tls = certified.tls).handle:
    Http.Response(Http.Ok)(t"Good night, sweet prince.")
```

Two tokens are passed, so that what they agree to is visible where it happens. `Acme.Consent`
agrees to the authority's terms of service, whose URL is `authority.terms`. `Divulgence`
allows the keys to be given to the store.

One certificate covers all the names given to one call. A server over `certified.tls`
chooses its certificate by the name each client asks for, and presents a renewed one from
its next handshake, as [the HTTP server](http-server.md#certificates-by-name) describes.

### What is kept

An account with the authority, and each certificate with its key, must survive a restart.
Without them every start makes a new account and a new order, and the authority's limits
are soon met.

`Acme.Store.directory` keeps them as files in a directory, which it makes if it is not
there. Each file is PEM or plain text, and can be read by its owner alone.
`Acme.Store.memory()` keeps them for the life of the process, which suits a test. Anything
else is an implementation of `Acme.Store`, which has four methods.

### Renewal and failure

A certificate is renewed by the `Clock` in scope. An authority which publishes
[renewal information](https://www.rfc-editor.org/rfc/rfc9773) suggests a window, and the
renewal happens within it. Otherwise it happens two-thirds of the way through the
certificate's life, whatever that life is: sixty days into ninety, or four days into six.

A failure changes nothing. The certificate which was being served stays, the failure is
logged, and the attempt is made again later. The wait is as long as the authority asks, and
otherwise doubles with each failure in a row. What happened is an `Acme.Event`, which is
[logged](logging.md) like any other event:

```tabular
column  Event
column  Meaning
row  `Registered`  an account was made, or an existing one was found
row  `Ordered`  a certificate was asked for
row  `Validated`  control of a name was shown
row  `Issued`  a certificate was issued
row  `Renewed`  the certificate just issued replaced an earlier one
row  `Failed`  an attempt failed, with its error, and will be made again
```

### The protocol, step by step

`maintain` is built from steps which can each be taken by hand. An account is a key which
the authority knows by a URL. The key signs every request, so it is the thing to keep:

```scala fuel
typecheck
##
def account(): Unit =
  val authority = Acme(url"https://acme-staging-v02.api.letsencrypt.org/directory")
  val accountKey = PrivateKey.generate[Ecdsa[256]]()
  val account = authority.register(accountKey, Acme.Consent, List(t"mailto:burbage@globe.example"))
  val order = account.order(List(host"elsinore.example"))

  account.authorizations(order).each: authorization =>
    val challenge = authorization.challenge[Acme.Http01]
    Out.println(t"Serve ${challenge.response} at ${challenge.path}")
    account.accept(challenge)
    account.await(authorization)

  val key = PrivateKey.generate[Ecdsa[256]]()
  val chain: List[Certificate] = account.conclude(order, key)
  val identity = Tls.Identity.certified(key, chain)
```

An order has one authorization for each name, and an authorization offers several challenges,
any one of which is enough. The response must be in place before `accept` tells the
authority to look, and `await` waits for what it finds. An authorization which the authority
remembers from an earlier order is already `Valid`, and needs nothing done.

`conclude` sends a [signing request](cryptography.md#certificate-signing-requests) for the
key, waits for the authority to issue, and downloads the chain. The certificate's key must
not be the account's key, which an authority refuses.

Orders, authorizations and challenges are plain values, read from the authority at a
moment. `account.refresh` reads one again. An account is used again later from its key and
its URL, with `authority.account(key, url)`.

### Other challenges

A challenge is a value, so a name can be shown in a way the library does not automate. The
DNS challenge asks for a `TXT` record, and is the only challenge which an authority offers
for a wildcard:

```scala fuel
typecheck
feature experimental.captureChecking
substitute Acme.Account  Acme.Account^
##
def wildcard(account: Acme.Account): Unit =
  val order = account.order(Nil, wildcards = List(host"verona.example"))

  account.authorizations(order).each: authorization =>
    val challenge = authorization.challenge[Acme.Dns01]
    Out.println(t"Publish ${challenge.record} as a TXT record at ${challenge.domain}")
```

The record is published however the zone's provider allows. Once it is visible,
`account.accept(challenge)` and `account.await(authorization)` follow as they do for HTTP.

### Other authorities

Some authorities require a new account to be bound to one which its holder already has with
them, and issue a key identifier and a secret for that purpose. `authority.bind` makes the
binding from them, and `register` sends it:

```scala fuel
typecheck
##
def bound(authority: Acme, identifier: Text, secret: SymmetricKey[HmacCipher[Sha2[256]]]): Unit =
  val accountKey = PrivateKey.generate[Ecdsa[256]]()
  val binding = authority.bind(accountKey, identifier, secret)
  authority.register(accountKey, Acme.Consent, binding = binding)
```

An authority which offers certificates of several kinds calls them profiles, and an order
names one with `account.order(names, profile = t"shortlived")`.

### Errors

Everything which stops a certificate being obtained is an `Acme.Error`, whose reason says
what the authority reported:

```tabular
column  Reason
column  Meaning
row  `RateLimited`  a limit was met; the reason carries how many seconds to wait, if the authority said
row  `Unauthorized`  the authority refused the request
row  `RejectedIdentifier`  the authority will not issue for a name
row  `BadCsr`  the signing request was not accepted
row  `OrderNotReady`  the order was concluded before every name was shown
row  `UserActionRequired`  the account's holder must act, usually to agree to new terms
row  `ExternalAccountRequired`  the authority requires a bound account
row  `Invalid`  control of a name was not shown, with what the authority found
row  `Timeout`  the authority did not finish in time
row  `Connection`, `Malformed`  the authority could not be reached, or understood
```

A nonce which the authority does not recognize is not an error. The request is signed again
with a fresh one.
