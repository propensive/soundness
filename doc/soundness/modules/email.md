## Email

### About

An email is composed from typed parts: a body in text, or HTML, or both, with inline content
and attachments. It is sent through a pluggable *courier*.

The recipients' addresses are the validated
[email addresses](network-addresses.md#email-addresses) used everywhere else, so a malformed
address cannot reach the step of sending. The MIME structure follows from what the message
contains. The transport is a [contextual value], so the same code composes a message
whichever delivery service is in scope.

### On email

Assembling an email correctly means assembling MIME. Alternative bodies, inline images and
attachments each call for a different multipart type, and these nest. An API which exposes
this structure directly makes the common case, of sending some text, perhaps with an
attachment, bear all of that weight. An API which hides it entirely makes the structured
cases impossible.

Here the structure is derived from the content. A message states what it *is*: text, HTML or
both, with attachments or without. Its content type follows. Sending it is a single method,
whose arguments name the recipients and the subject. A message which is assembled from typed
parts, with its addresses validated as the code compiles, is
[safety by construction](../../philosophy/safety-by-construction.md) for mail.

Everything comes from the `soundness` package. A courier and a sender are in scope. No courier
is provided, so the samples on this page use one which delivers nothing, and reports what it
was given:

```scala
import soundness.*

import codepages.utf8Codepage
import strategies.throwUnsafely

class Herald() extends Email.Courier:
  type Result = Text

  def send(message: Document[Email]): Text =
    t"delivered: ${message.metadata.subject}"

given courier: () => Herald = Herald()
given sender: Email.Sender = Email.Sender(email"noreply@example.com")
```

A courier is a [capability], so the given makes one each time it is asked for, with `() =>`,
rather than holding one in a field.

### Sending

Anything *sendable* is sent with `send`: text, an [HTML](html.md) document, or a fully
composed `Email`. `send` takes the fields of the envelope as parameters:

```tabular
column  Parameter
column  Takes
column  If omitted
row  `subject`  `Text`  required
row  `to`  one `EmailAddress` or a list  required
row  `cc`  one `EmailAddress` or a list  none
row  `bcc`  one `EmailAddress` or a list  none
row  `replyTo`  one `EmailAddress` or a list  none
```

A message to one recipient:

```scala
def confirm(): Text =
  t"Your order has shipped.".send
    ( subject = t"Shipping confirmation",
      to      = email"customer@example.com" )
```

The result of `send` is whatever the courier returns, which here is `Text`. An HTML document is
sent as an HTML message in the same way. A courier which fails to deliver may raise a
`Email.Courier.Error`, which names the sender, the recipient and the subject at fault.

An address which is not valid never gets that far, since it does not compile:

```scala fuel
compile
errors show
##
email"customer.example.com"
```

### Composing

A richer message is built as an `Email`. Its body is text, HTML, or both. The form with both
is delivered as `multipart/alternative`, so that capable clients show the HTML, and others
show the text. Attachments are added with `attach`. An `Asset` is a named, typed source of
bytes, which carries its filename and its [media type](media-types.md):

```scala
val textVersion = t"Sales rose 4% in August."
val htmlVersion = t"<p>Sales rose <b>4%</b> in August.</p>"
val report = Asset(t"report.csv", media"text/csv", Chain(t"month,sales\nAugust,104".in[Data]))

val message = Email(Map(), Email.Message(Email.Content(Email.Body(textVersion, htmlVersion))))
  . attach(report)

def distribute(recipients: List[EmailAddress]): Text =
  message.send(subject = t"Monthly report", to = recipients)
```

The message's content type follows from what it holds, with each layer wrapping the one
inside it:

```tabular
column  The message has
column  Content type
row  a text body only  `text/plain`
row  an HTML body only  `text/html`
row  both a text and an HTML body  `multipart/alternative`
row  inline content  `multipart/related`, around the body
row  attachments  `multipart/mixed`, around the rest
```

Plain text is itself sendable, so `Email(t"hello")` is the form in one line. An email reports
its `text`, `html`, `attachments` and `inlines` back, so a composed message can be inspected
before it goes.

### Couriers

The courier is the mechanism of delivery, and is supplied as a [given]. None is provided: a
delivery service is plugged in by implementing the `Email.Courier` trait, as `Herald` does above,
without touching any code which composes messages. The trait has one method, `send`, which
receives the email as a document whose metadata is its `Email.Envelope`, and one type member,
`Result`, which is what `send` returns: a receipt with the service's identifier for the
message, perhaps, or `Unit`.

### Related

- [Network addresses](network-addresses.md#email-addresses) validates the addresses.
- [HTML](html.md) writes the body of an HTML message.
- [HTTP client](http-client.md) carries the request to the delivery service.
