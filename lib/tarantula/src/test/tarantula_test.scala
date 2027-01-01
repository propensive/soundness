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
package tarantula

import scala.language.experimental.pureFunctions

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import charsets.utf8Charset
import codepages.utf8Codepage
import dynamicAccess.dynamicJson
import errorDiagnostics.stackTracesDiagnostics
import formatting.compactJsonFormatting
import internetAccess.online
import logging.silentLogging
import environments.javaBaseEnvironment
import probates.awaitProbate
import stdios.javaLangSystemStdio
import systems.javaBaseSystem
import termcaps.environmentTermcap
import strategies.throwUnsafely
import textSanitizers.skipSanitizer
import threads.virtualThreads
import webserverErrorPages.minimalErrorPage
import workingDirectories.javaBaseWorkingDirectory

object FakeDriver:
  // One request as the driver saw it. The body is `Unset` for a request that had none, so that a
  // `GET` and a `POST` of `{}` are not confused.
  case class Exchange(method: Http.Method, path: Text, body: Optional[Text])

  val ok: Http.Status = Http.Ok

  def reply(json: Text): Http.Response = Http.Response(Http.Ok)(json)
  def value(json: Text): Http.Response = reply(t"""{"value":$json}""")
  def none: Http.Response = value("null")
  def string(text: Text): Http.Response = value(t"\"$text\"")

  // The W3C error object: a 4xx or 5xx whose body says which error, in words the specification
  // fixes. This is the shape `WebDriver.Session#outcome` exists to read.
  def failure(status: Http.Status, code: Text, message: Text, trace: Text = ""): Http.Response =
    Http.Response(status):
      t"""{"value":{"error":"$code","message":"$message","stacktrace":"$trace"}}"""

// A fake WebDriver: routes on method and path, records the conversation, and replies with canned
// W3C envelopes, so the whole protocol layer is exercised with no browser and no socket. The
// route is a function rather than a map because a response body may only be read once.
// A *pure* function, so that `FakeDriver` is itself pure: `Http.Backend` is required unadorned
// by everything that summons one, and a route capturing a capability would make the fake a
// capability too.
class FakeDriver(route: (Http.Method, Text, Int) -> Http.Response) extends Http.Backend:
  // [test-harness] fake driver records exchanges in test
  @scala.caps.unsafe.untrackedCaptures
  var exchanges: List[FakeDriver.Exchange] = Nil

  // The route sees how many requests have already been made, so a pure function can still model a
  // driver whose answer changes over time — which is what testing a retry needs.
  def request
     ( url: Text, method: Http.Method, headers: List[Http.Header], body: Stream.Source[Data]^ )
     ( using Tactic[Connect.Error] )
  :   Http.Response =

    val data = body().memoize
    val sent = if data.nil then Unset else data.read[Text]
    val path = url.skip("http://localhost:4444".length)
    val attempt = exchanges.size
    exchanges ::= FakeDriver.Exchange(method, path, sent)

    route(method, path, attempt)

object Tests extends Suite("webdriver", m"Tarantula tests") uses soundness.threads:
  import FakeDriver.*

  val sessionId: Text = "CE6B6B4A"

  // Every conversation starts by creating a session and ends by deleting it; a test's own route
  // is consulted first, so it may override either.
  def driver(route: (Http.Method, Text) -> Http.Response): FakeDriver =
    counting((method, path, _) => route(method, path))

  def counting(route: (Http.Method, Text, Int) -> Http.Response): FakeDriver =
    FakeDriver: (method, path, attempt) =>
      if method == Http.Post && path == "/session"
      then value(t"""{"sessionId":"$sessionId"}""")
      else if method == Http.Delete && path == t"/session/$sessionId" then none
      else route(method, path, attempt)

  // A free port for a WebDriver process to bind. The driver chooses no port of its own, so this
  // one is released before the driver takes it, and another process could take it in between.
  def freePort(): Int =
    val socket = java.net.ServerSocket(0)
    val port = socket.getLocalPort
    socket.close()
    port

  def run(): Unit =
    // The tag vocabulary the `Focusable` instance for `Tag` locates by. Scoped to `run`, since
    // `whatwg.*` also defines an `WebDriver.Element`, which the package's own would otherwise have to
    // out-rank at every use.
    import htmlDoms.whatwg
    import whatwg.*

    suite(m"Session lifecycle"):
      test(m"the session id is read from the W3C envelope"):
        val fake = driver((_, _) => none)
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          val id: Text = session.sessionId
          id

      . assert(_ == sessionId)

      test(m"capabilities are posted as an alwaysMatch object"):
        val fake = driver((_, _) => none)
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", WebDriver.Chrome.headless.capabilities).session:
          session ?=> ()

        fake.exchanges.reverse.head.let(_.body.or("").read[Json])
        . let(_.capabilities.alwaysMatch.browserName.as[Text])

      . assert(_ == "chrome")

      test(m"a headless Chrome session asks for the new headless mode"):
        WebDriver.Chrome.headless.capabilities.show
      . assert(_.contains("--headless=new"))

      test(m"a headless Firefox session asks for the single-dashed flag"):
        WebDriver.Firefox.headless.capabilities.show
      . assert(_.contains("-headless"))

      test(m"the session is deleted when the block ends"):
        val fake = driver((_, _) => string("Example"))
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          session.title()

        fake.exchanges.head.let { exchange => (exchange.method, exchange.path) }

      . assert(_ == (Http.Delete, t"/session/$sessionId"))

      test(m"the session is deleted even when the block throws"):
        val fake = driver((_, _) => none)
        given Http.Backend = fake

        safely:
          WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
            abort(WebDriver.Error(WebDriver.Error.Reason.UnknownError, "deliberate", Nil))

        fake.exchanges.head.let(_.method)

      . assert(_ == Http.Delete)

    suite(m"Locator strategies"):
      def located(lambda: (session: WebDriver.Session^) ?=> Unit): Json =
        val fake = driver((_, _) => value("""{"element-6066-11e4-a52e-4f735466cecf":"E1"}"""))
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session(lambda)

        fake.exchanges.reverse.filter(_.path.ends("/element")).head.let(_.body).or("")
        . read[Json]

      test(m"a tag is located by tag name"):
        val json = located(browser.element(H1))
        (json.selectDynamic("using").as[Text], json.value.as[Text])
      . assert(_ == ("tag name", "h1"))

      test(m"link text is located as link text"):
        val json = located(browser.element("Read more"))
        (json.selectDynamic("using").as[Text], json.value.as[Text])
      . assert(_ == ("link text", "Read more"))

      test(m"a class list is located by CSS selector, dot-prefixed"):
        val json = located(browser.element(ClassList["checkbox"]()))
        (json.selectDynamic("using").as[Text], json.value.as[Text])
      . assert(_ == ("css selector", ".checkbox"))

      test(m"a DOM id is located by CSS selector, hash-prefixed"):
        val json = located(browser.element(Name[DomId]("menu")))
        (json.selectDynamic("using").as[Text], json.value.as[Text])
      . assert(_ == ("css selector", "#menu"))

      test(m"an XPath is located by the xpath strategy"):
        val json = located(browser.element(xp"/html[1]/body[1]"))
        (json.selectDynamic("using").as[Text], json.value.as[Text])
      . assert(_ == ("xpath", "/html[1]/body[1]"))

      test(m"a CSS selector is located as a CSS selector"):
        val json = located(browser.element(unsafely(SelectorList.parse(".menu li"))))
        json.selectDynamic("using").as[Text]
      . assert(_ == "css selector")

    suite(m"WebDriver.Element handles"):
      test(m"an element handle is unwrapped from the W3C key"):
        val fake = driver: (_, _) =>
          value("""{"element-6066-11e4-a52e-4f735466cecf":"E17"}""")

        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.element(H1).elementId

      . assert(_ == "E17")

      test(m"a legacy ELEMENT key is rejected rather than silently ignored"):
        val fake = driver((_, _) => value("""{"ELEMENT":"E17"}"""))
        given Http.Backend = fake

        capture[WebDriver.Error]:
          WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
            browser.element(H1)

        . reason

      . assert(_ == WebDriver.Error.Reason.UnknownError)

      test(m"an element command addresses the element by its handle"):
        val fake = driver: (method, path) =>
          if path.ends("/element") then value("""{"element-6066-11e4-a52e-4f735466cecf":"E9"}""")
          else none

        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.element(H1).click()

        fake.exchanges.filter(_.path.ends("/click")).head.let(_.path)

      . assert(_ == t"/session/$sessionId/element/E9/click")

    suite(m"Error decoding"):
      def raised(status: Http.Status, code: Text, message: Text, trace: Text = "")
      :   WebDriver.Error =

        val fake = driver((_, _) => failure(status, code, message, trace))
        given Http.Backend = fake

        capture[WebDriver.Error]:
          WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
            browser.title()

      test(m"a no-such-element reply decodes to NoSuchElement"):
        raised(Http.NotFound, "no such element", "nothing matched").reason
      . assert(_ == WebDriver.Error.Reason.NoSuchElement)

      test(m"the driver's message becomes the error's detail"):
        raised(Http.NotFound, "no such element", "nothing matched").detail
      . assert(_ == "nothing matched")

      test(m"the browser stacktrace is split on newlines"):
        raised(Http.NotFound, "no such element", "gone", "one\\ntwo").browserStacktrace
      . assert(_ == List("one", "two"))

      test(m"a click intercepted reply decodes to a code added since"):
        raised(Http.BadRequest, "element click intercepted", "covered").reason
      . assert(_ == WebDriver.Error.Reason.ElementClickIntercepted)

      test(m"an unrecognized code is kept verbatim rather than lost"):
        raised(Http.BadRequest, "future error", "unknown").reason
      . assert(_ == WebDriver.Error.Reason.Other("future error"))

      test(m"a non-JSON body still raises WebDriver.Error, carrying the body"):
        val fake = driver((_, _) => Http.Response(Http.InternalServerError)("<html>crash</html>"))
        given Http.Backend = fake

        capture[WebDriver.Error]:
          WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
            browser.title()

        . detail

      . assert(_ == "<html>crash</html>")

    suite(m"Protocol shapes"):
      val target: HttpUrl = url"http://example.com/"

      def sent(lambda: (session: WebDriver.Session^) ?=> Unit): List[Exchange] =
        val fake = driver((_, _) => string("Example"))
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session(lambda)
        fake.exchanges.reverse.filter(_.path != "/session").to[List]

      test(m"navigation posts the target URL"):
        sent(browser.navigateTo(target)).head.let(_.body.or(""))
      . assert(_ == """{"url":"http://example.com/"}""")

      test(m"script execution uses the W3C execute/sync path"):
        sent(browser.execute("return 1")).head.let(_.path)
      . assert(_ == t"/session/$sessionId/execute/sync")

      test(m"script execution sends a script and an argument list"):
        sent(browser.execute("return 1")).head.let(_.body.or(""))
      . assert(_ == """{"script":"return 1","args":[]}""")

      test(m"the page source is read, not posted"):
        sent(browser.source().pipe(_ => ())).head.let { e => (e.method, e.path) }
      . assert(_ == (Http.Get, t"/session/$sessionId/source"))

      test(m"timeouts are sent in the W3C shape, not the JSON Wire pair"):
        sent(browser.timeouts(WebDriver.Session.Timeouts(`implicit` = 5000L)))
        . head.let(_.body.or(""))
      . assert(_ == """{"implicit":5000}""")

      test(m"accepting an alert uses the W3C path"):
        sent(browser.acceptAlert()).head.let(_.path)
      . assert(_ == t"/session/$sessionId/alert/accept")

      test(m"switching to the top frame sends a null id"):
        sent(browser.topFrame()).head.let(_.body.or(""))
      . assert(_ == """{"id":null}""")

      test(m"deleting all cookies is a DELETE, not a POST"):
        sent(browser.deleteCookies()).head.let { e => (e.method, e.path) }
      . assert(_ == (Http.Delete, t"/session/$sessionId/cookie"))

    suite(m"Capabilities, errors and printing"):
      test(m"the negotiated capabilities are kept, not discarded"):
        val fake = FakeDriver: (method, path, _) =>
          if method == Http.Post && path == "/session"
          then
            value:
              t"""{"sessionId":"$sessionId","capabilities":""" +
                  """{"browserName":"firefox","browserVersion":"153.0"}}"""
          else none

        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          (session.browserName, session.browserVersion)

      . assert(_ == ("firefox", "153.0"))

      test(m"the error object's data member is kept"):
        val fake = driver: (_, _) =>
          Http.Response(Http.BadRequest):
            """{"value":{"error":"unexpected alert open","message":"open","stacktrace":"",""" +
                """"data":{"text":"Are you sure?"}}}"""

        given Http.Backend = fake

        capture[WebDriver.Error]:
          WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
            browser.title()

        . data.let(_.text.as[Text])

      . assert(_ == "Are you sure?")

      test(m"print options are sent in centimetres, not metres"):
        val fake = driver((_, _) => string("JVBERi0="))
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.printPage(WebDriver.Session.Print(scale = 0.5))

        fake.exchanges.filter(_.path.ends("/print")).head.let(_.body).or("").read[Json]
        . pipe { json => (json.page.width.as[Double], json.margin.top.as[Double]) }

      . assert(_ == (21.59, 1.0))

    suite(m"Waiting"):
      // No delay, five attempts: the schedule is the caller's, and a test wants it instant.
      import retryTenacities.fixedNoDelayFiveTimesTenacity

      supervise:

        test(m"a wait returns as soon as the element appears"):
          supervise:
            // Absent for the first two polls, then present: the retry must survive the empty answers
            // and hand back the element, without the caller seeing a failure.
            val fake = counting: (_, path, attempt) =>
              if !path.ends("/elements") then none
              else if attempt < 3 then value("[]")
              else value("""[{"element-6066-11e4-a52e-4f735466cecf":"E4"}]""")

            given Http.Backend = fake
            WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
              browser.awaitElement(H1).elementId

        . check(_ == "E4")

        test(m"a wait gives up according to the retry policy"):
          supervise:
            val fake = driver((_, path) => if path.ends("/elements") then value("[]") else none)
            given Http.Backend = fake

            capture[Tenacity.Error]:
              WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
                browser.awaitElement(H1)

            . pipe(_ => fake.exchanges.count(_.path.ends("/elements")))

        . check(_ == 5)

    suite(m"Selection beside arithmetic"):
      test(m"`\\` selects while `/` still divides quantities"):
        demilitarize:
          def find(element: WebDriver.Element, root: WebDriver.ShadowRoot)
            ( using WebDriver.Session^ )
          :   Unit =

            val found: List[WebDriver.Element] = element \ "a" \ "b"
            val inRoot: List[WebDriver.Element] = root \ "c"
            val onPage: List[WebDriver.Element] = browser \ "d"
            val speed = 1.0*Metre/Second
        . map(_.message)
      . assert(_.nil)

    suite(m"Input actions"):
      def performed(steps: List[WebDriver.Session.Action]): Text =
        val fake = driver((_, _) => none)
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.perform(WebDriver.Session.Action.Source.Key, steps)

        fake.exchanges.filter(_.path.ends("/actions")).head.let(_.body).or("")

      def performed2(keypresses: Keypress*): Text =
        val fake = driver((_, _) => none)
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.press(keypresses*)

        fake.exchanges.filter(_.path.ends("/actions")).head.let(_.body).or("")

      test(m"a keypress is one keyboard source with two steps"):
        performed(List(WebDriver.Session.Action.KeyDown("a"), WebDriver.Session.Action.KeyUp("a")))
      . assert:
          _ == """{"actions":[{"id":"keyboard","type":"key","actions":""" +
              """[{"type":"keyDown","value":"a"},{"type":"keyUp","value":"a"}]}]}"""

      test(m"a pause carries its duration"):
        performed(List(WebDriver.Session.Action.Pause(250)))
      . assert(_.contains("""{"type":"pause","duration":250}"""))

      test(m"a named key is sent as its private-use codepoint"):
        performed2(Keypress.Enter)
      . assert(_.contains(t"""{"type":"keyDown","value":"\uE007"}"""))

      test(m"a function key counts up from F1 at U+E031"):
        performed2(Keypress.FunctionKey(3))
      . assert(_.contains(t"""{"type":"keyDown","value":"\uE033"}"""))

      test(m"a chord holds the modifier around the key it modifies"):
        performed2(Keypress.Ctrl('A'))
      . assert:
          _.contains
           ( t"""[{"type":"keyDown","value":"\uE009"},{"type":"keyDown","value":"A"},""" +
             t"""{"type":"keyUp","value":"A"},{"type":"keyUp","value":"\uE009"}]""" )

      test(m"nested modifiers nest their held keys"):
        performed2(Keypress.Ctrl(Keypress.Shift(Keypress.Enter)))
      . assert(_.contains(t"""{"type":"keyDown","value":"\uE008"}"""))

      test(m"releasing actions is a DELETE"):
        val fake = driver((_, _) => none)
        given Http.Backend = fake
        WebDriver(url"http://localhost:4444", "{}".read[Json]).session: session ?=>
          browser.releaseActions()

        fake.exchanges.filter(_.path.ends("/actions")).head.let(_.method)

      . assert(_ == Http.Delete)

    // Everything above proves the protocol layer against a fake. This proves the module actually
    // drives a browser: a real driver, a real headless browser, and a real page served locally.
    // It is skipped when no driver is installed — browsers are not among the tooling `make
    // attest` requires, and a suite that fails on a machine without one would be no use to
    // anybody. `--version` is enough of a probe: a driver that cannot find its browser fails at
    // `POST /session`, and that failure is worth seeing rather than skipping.
    val chromedriver: Boolean = safely(sh"chromedriver --version".exec[Exit]()) == Exit.Ok
    val geckodriver: Boolean = safely(sh"geckodriver --version".exec[Exit]()) == Exit.Ok

    if !chromedriver && !geckodriver
    then Out.println("No WebDriver installed; skipping the live browser tests.")
    else
      val local = if chromedriver then WebDriver.Chrome else WebDriver.Firefox

      val page: Text =
        """<!DOCTYPE html><html><head><title>Tarantula</title></head><body>"""
        + """<h1 id="greeting">Hello</h1><p class="note">A paragraph.</p>"""
        + """<input id="field" value=""></body></html>"""

      // The real transport, only for this block: everything above deliberately runs against a
      // fake backend, and summoning both at once would be ambiguous.
      import httpBackends.javaNetHttp

      supervise:
        val server =
          SocketServer(0).handle(Http.Response(Http.Ok, contentType = media"text/html")(page))

        val port = server.port

        try
          val address: HttpUrl = url"http://localhost:$port/"

          suite(m"Live browser"):
            test(m"the served document's title is read back"):
              local.headless.on(freePort()).session: session ?=>
                browser.navigateTo(address)
                browser.title()

            . check(_ == "Tarantula")

            test(m"an element's rendered text is read from the live page"):
              local.headless.on(freePort()).session: session ?=>
                browser.navigateTo(address)
                browser.element(Name[DomId]("greeting")).innerText()

            . check(_ == "Hello")

            test(m"a locator matching nothing raises NoSuchElement"):
              local.headless.on(freePort()).session: session ?=>
                browser.navigateTo(address)
                capture[WebDriver.Error](browser.element(Name[DomId]("absent"))).reason

            . check(_ == WebDriver.Error.Reason.NoSuchElement)

            test(m"typing into a field is read back as a property"):
              local.headless.on(freePort()).session: session ?=>
                browser.navigateTo(address)
                val field = browser.element(Name[DomId]("field"))
                field.value("typed")
                field.property("value")

            . check(_ == "typed")

            test(m"a script's result crosses back as JSON"):
              local.headless.on(freePort()).session: session ?=>
                browser.navigateTo(address)
                WebDriver.Session.text(browser.execute("return document.title"))

            . check(_ == "Tarantula")

        finally server.cancel()
