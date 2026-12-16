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
package caduceus

import soundness.*

import errorDiagnostics.stackTracesDiagnostics

class TestCourier() extends Email.Courier:
  type Result = Unit

  // Test-mock capture: `Email.Courier.send` is read-only, so this recorder cannot be `Mutable`.
  // [test-harness] mock courier recorder var; send is read-only
  @scala.caps.unsafe.untrackedCaptures
  var emails: List[Email] = Nil
  // [test-harness]
  @scala.caps.unsafe.untrackedCaptures
  var envelopes: List[Email.Envelope] = Nil

  def send(message: Document[Email]): Unit =
    emails = message.root :: emails
    envelopes = message.metadata :: envelopes

case class Report(title: Text, body: Text)

object Tests extends Suite("email", m"Caduceus tests"):
  def run(): Unit =
    val romeo = unsafely(EmailAddress.parse(t"romeo@example.com"))
    val juliet = unsafely(EmailAddress.parse(t"juliet@example.com"))
    val tybalt = unsafely(EmailAddress.parse(t"tybalt@example.com"))

    suite(m"Email body tests"):
      test(m"A text-only body has text but no HTML"):
        val body = Email.Body(t"hello")
        (body.text, body.html)
      . assert(_ == (t"hello", Unset))

      test(m"An HTML-only body has HTML but no text"):
        val body = Email.Body.HtmlOnly(t"<p>hello</p>")
        (body.text, body.html)
      . assert(_ == (Unset, t"<p>hello</p>"))

      test(m"An alternatives body has both text and HTML"):
        val body = Email.Body(t"hello", t"<p>hello</p>")
        (body.text, body.html)
      . assert(_ == (t"hello", t"<p>hello</p>"))

      test(m"A text-only body is plain text"):
        Email.Body(t"hello").contentType
      . assert(_ == media"text/plain")

      test(m"An HTML-only body is HTML"):
        Email.Body.HtmlOnly(t"<p>hello</p>").contentType
      . assert(_ == media"text/html")

      test(m"An alternatives body is multipart"):
        Email.Body(t"hello", t"<p>hello</p>").contentType
      . assert(_ == media"multipart/alternative")

    suite(m"Email content tests"):
      test(m"Content without inlines has the body's content type"):
        Email.Content(Email.Body(t"hello")).contentType
      . assert(_ == media"text/plain")

      test(m"Content with an inline is related multipart"):
        val inline = Email.Inline(t"cid1", media"image/png", Chain())
        Email.Content(Email.Body(t"hello"), inline).contentType
      . assert(_ == media"multipart/related")

      test(m"A message without attachments has the content's type"):
        Email.Message(Email.Content(Email.Body(t"hello"))).contentType
      . assert(_ == media"text/plain")

      test(m"A message with an attachment is mixed multipart"):
        val asset = Asset(t"report.txt", media"text/plain", Chain())
        Email.Message(Email.Content(Email.Body(t"hello")), List(asset)).contentType
      . assert(_ == media"multipart/mixed")

    suite(m"Sendable tests"):
      test(m"Text becomes a plain-text email"):
        Email(t"hello").text
      . assert(_ == t"hello")

      test(m"Text becomes an email with no HTML"):
        Email(t"hello").html
      . assert(_ == Unset)

      test(m"An email is sendable as itself"):
        val email = Email(t"hello")
        Email(email).text
      . assert(_ == Email(t"hello").text)

      test(m"An email starts with no headers"):
        Email(t"hello").headers
      . assert(_.nil)

      test(m"An email starts with no attachments"):
        Email(t"hello").attachments
      . assert(_.nil)

      test(m"An email starts with no inlines"):
        Email(t"hello").inlines
      . assert(_.nil)

      test(m"Contramap a Sendable onto another type"):
        val sendable = Sendable.text.contramap[Report](_.body)
        sendable.email(Report(t"Q3", t"all good")).text
      . assert(_ == t"all good")

    suite(m"Attachment tests"):
      val asset = Asset(t"report.txt", media"text/plain", Chain())

      test(m"An Asset attaches as itself"):
        Attachable.asset.attachment(asset).name
      . assert(_ == asset.name)

      test(m"Attaching adds the asset to the email"):
        Email(t"hello").attach(asset).attachments.map(_.name)
      . assert(_ == List(asset.name))

      test(m"Attaching twice keeps both assets in order"):
        val other = Asset(t"data.csv", media"text/csv", Chain())
        Email(t"hello").attach(asset).attach(other).attachments.map(_.name)
      . assert(_ == List(t"report.txt", t"data.csv"))

      test(m"Attaching does not change the body"):
        Email(t"hello").attach(asset).text
      . assert(_ == t"hello")

      test(m"Contramap an Attachable onto another type"):
        val attachable = Attachable.asset.contramap[Report]: report =>
          Asset(report.title, media"text/plain", Chain())

        attachable.attachment(Report(t"Q3", t"all good")).name
      . assert(_ == t"Q3")

    suite(m"Email.Envelope tests"):
      test(m"A single recipient becomes a one-element list"):
        Email.Envelope.many[EmailAddress](romeo)
      . assert(_ == List(romeo))

      test(m"A list of recipients is kept as it is"):
        Email.Envelope.many[EmailAddress](Universal.cast[soundness.List[soundness.EmailAddress]](soundness.List(romeo, juliet)))
      . assert(_ == List(romeo, juliet))

      test(m"An empty list of recipients stays empty"):
        Email.Envelope.many[EmailAddress](Nil)
      . assert(_ == Nil)

    suite(m"Sending tests"):
      test(m"Sending records the subject"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet)
        courier.envelopes.head.let(_.subject)
      . assert(_ == t"Greetings")

      test(m"Sending records the sender"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet)
        courier.envelopes.head.let(_.from)
      . assert(_ == romeo)

      test(m"Sending records a single recipient"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet)
        courier.envelopes.head.let(_.to)
      . assert(_ == List(juliet))

      test(m"Sending records several recipients"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = Universal.cast[soundness.List[soundness.EmailAddress]](soundness.List(juliet, tybalt)))
        courier.envelopes.head.let(_.to)
      . assert(_ == List(juliet, tybalt))

      test(m"Copied and blind-copied recipients are recorded"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet, cc = tybalt, bcc = romeo)
        courier.envelopes.head.lay((List[EmailAddress](), List[EmailAddress]())) { envelope => (envelope.cc, envelope.bcc) }
      . assert(_ == (List(tybalt), List(romeo)))

      test(m"Recipients default to empty lists"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet)
        courier.envelopes.head.lay((List[EmailAddress](), List[EmailAddress](), List[EmailAddress]())) { envelope => (envelope.cc, envelope.bcc, envelope.replyTo) }
      . assert(_ == (List(), List(), List()))

      test(m"The sent email carries the body"):
        given courier: TestCourier = TestCourier()
        given sender: Email.Sender = Email.Sender(romeo)
        t"hello".send(subject = t"Greetings", to = juliet)
        courier.emails.head.let(_.text)
      . assert(_ == t"hello")

    suite(m"Error message tests"):
      test(m"A courier error names both parties and the subject"):
        val error = Email.Courier.Error(romeo, juliet, t"Greetings")
        error.message.text
      . assert(_ == t"unable to send email from romeo@example.com to juliet@example.com with "+
          t"subject Greetings")
