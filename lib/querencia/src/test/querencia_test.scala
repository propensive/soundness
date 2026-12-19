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
package querencia

import soundness.*

import environments.javaBaseEnvironment
import htmlDoms.html4Transitional
import logging.silentLogging
import stdios.javaLangSystemStdio
import strategies.throwUnsafely
import systems.javaBaseSystem
import termcaps.environmentTermcap
import workingDirectories.javaBaseWorkingDirectory
import html4Transitional.*

// Querencia navigates the DOM (described by WebIDL) at compile time, builds a `Foreign.Expression`,
// renders it to JavaScript, and lets such a value be used as a Honeycomb event handler. These tests
// assert the rendered JavaScript and the expression AST, and that a foreign DOM value is accepted
// as an `onclick` attribute (where plain text now is not).
// A cue is given to the browser as an event of its name.
object Cue:
  given event: (Cue is Constructible in Browser of "Event" by Text) = Constructible(_.name)

case class Cue(name: Text)

object Tests extends Suite("dom", m"Querencia tests"):
  type Element = Foreign of "HTMLElement" from Browser

  def run(): Unit =
    suite(m"DOM navigation and JavaScript rendering"):
      test(m"a navigated DOM call renders to JavaScript"):
        Javascript.serialize(document.createElement(t"p").setAttribute(t"lang", t"da").expr)
      . assert(_ == t"document.createElement('p').setAttribute('lang', 'da')")

      test(m"what is done with a value which may be absent renders as a test for it"):
        Javascript.serialize:
          document.getElementById(t"lear").narrow["HTMLElement"].let((lear: Element) => lear.focus())
          . expr
      . assert:
          _ == t"(function (it) { return it == null ? null : it.focus(); })(document.getElementById('lear'))"

      test(m"a value in place of one which is absent renders as a choice"):
        Javascript.serialize(document.getElementById(t"lear").or(document.createElement(t"p")).expr)
      . assert(_ == t"(document.getElementById('lear') ?? document.createElement('p'))")

      test(m"whether a value is present renders as a comparison"):
        Javascript.serialize(document.getElementById(t"lear").present.expr)
      . assert(_ == t"(document.getElementById('lear') != null)")

      test(m"array indexing renders to a bracket access"):
        Javascript.serialize(document.querySelectorAll(t".btn")(0).absent.expr)
      . assert(_ == t"(document.querySelectorAll('.btn')[0] == null)")

      test(m"the `window` global renders a method call"):
        Javascript.serialize(window.alert(t"hi").expr)
      . assert(_ == t"window.alert('hi')")

      test(m"navigating through `window.document` chains"):
        Javascript.serialize(window.document.createElement(t"x").remove().expr)
      . assert(_ == t"window.document.createElement('x').remove()")

      test(m"the named getter, setter and deleter of `Storage` are called by name"):
        List
          ( Javascript.serialize(window.localStorage.getItem(t"crown").expr),
            Javascript.serialize(window.localStorage.setItem(t"crown", t"gold").expr),
            Javascript.serialize(window.sessionStorage.removeItem(t"crown").expr) )
      . assert:
          _ == List
            ( t"window.localStorage.getItem('crown')",
              t"window.localStorage.setItem('crown', 'gold')",
              t"window.sessionStorage.removeItem('crown')" )

      test(m"a string argument is escaped for the JavaScript string literal"):
        Javascript.serialize(document.getElementById(t"it's a \\ backslash").expr)
      . assert(_ == t"document.getElementById('it\\'s a \\\\ backslash')")

      test(m"a member access has the precise refined foreign type"):
        val element: Foreign of Optional["HTMLElement"] from Browser =
          document.getElementById(t"lear").narrow["HTMLElement"]

        element.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(root, member, owner), arguments) =>
            Javascript.serialize(root) == t"document" && member == t"getElementById"
            && owner == t"Document" && arguments.map(Javascript.serialize(_)) == scala.List(t"'lear'")

          case _ =>
            false

      test(m"indexing yields the element's foreign type"):
        val element: Foreign of Optional["Node"] from Browser = document.querySelectorAll(t".x")(0)

        element.expr
      . assert:
          case Foreign.Expression.Index(_, Foreign.Expression.Literal(index: Int)) => index == 0
          case _                                                                    => false

    suite(m"Honeycomb integration"):
      test(m"a foreign DOM expression is accepted as an `onclick` handler"):
        Button(onclick = document.createElement(t"p").remove()).show
      . assert(_.contains(t"onclick=\"document.createElement('p').remove()\""))

      test(m"a chained handler renders inside the rendered HTML"):
        val found = document.querySelector(t".x").narrow["HTMLElement"]
        Button(onclick = found.let((found: Element) => found.click())).show
      . assert(_.contains(t"it.click(); })(document.querySelector('.x'))"))

    // Each quote is compiled with Scala.js and linked as this suite is compiled, so what is
    // tested here is a constant of this class. The scripts are run when Node.js is installed,
    // which `make attest` does not require.
    suite(m"Compiling quotes to JavaScript"):
      val challenge: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println("Who's there?")}

      val census: Javascript = Javascript.script:
        '{
          val name: Text = t"Horatio"
          java.lang.System.out.nn.println(t"$name has ${name.length} letters".s)
        }

      val answer: Javascript = Javascript.module:
        '{java.lang.System.out.nn.println("Nay, answer me")}

      val ghost: Text = t"the \"King\" </script> walks \\ again"
      val hour: Int = 12

      def hail(name: Text): Javascript = Javascript.script:
        '{java.lang.System.out.nn.println("Hail, "+${Javascript.embed(name)}.s)}

      val sighting: Javascript = Javascript.script:
        ' {
            val seen: Text = ${Javascript.embed(ghost)}
            val time: Int = ${Javascript.embed(hour)}
            java.lang.System.out.nn.println(t"$seen at ${time + 1}".s)
          }

      val vigil: Javascript =
        import embeddings.scriptEmbedding
        Javascript.module('{java.lang.System.out.nn.println($ghost.s)})

      test(m"a quote compiles to a classic script"):
        challenge.kind
      . assert(_ == Javascript.Kind.Script)

      test(m"a quote compiles to a module"):
        answer.kind
      . assert(_ == Javascript.Kind.Module)

      test(m"a compiled script includes its string literals"):
        challenge.source.contains(t"Who's there?")
      . assert(_ == true)

      test(m"a script has the JavaScript media type"):
        challenge.mediaType.show
      . assert(_ == t"text/javascript; charset=UTF-8")

      if safely(sh"node --version".exec[Exit]()) != Exit.Ok
      then Out.println(t"Node.js is not installed; skipping the tests which run a script.")
      else
        test(m"a compiled script runs"):
          sh"node -e ${challenge.source}".exec[Text]().trim
        . assert(_ == t"Who's there?")

        test(m"a script which uses a Soundness library runs"):
          sh"node -e ${census.source}".exec[Text]().trim
        . assert(_ == t"Horatio has 7 letters")

        test(m"a compiled module runs"):
          sh"node --input-type=module -e ${answer.source}".exec[Text]().trim
        . assert(_ == t"Nay, answer me")

        test(m"a script reads the values spliced into it"):
          sh"node -e ${sighting.source}".exec[Text]().trim
        . assert(_ == t"the \"King\" </script> walks \\ again at 13")

        test(m"one compiled script takes different values"):
          List(t"Marcellus", t"Bernardo").map: name =>
            sh"node -e ${hail(name).source}".exec[Text]().trim
        . assert(_ == List(t"Hail, Marcellus", t"Hail, Bernardo"))

        test(m"a module reads a value spliced by conversion"):
          sh"node --input-type=module -e ${vigil.source}".exec[Text]().trim
        . assert(_ == t"the \"King\" </script> walks \\ again")

      // A stage for the scripts which call the browser: Node.js has no DOM, so this stands in
      // for one, with the members of `dom.idl` which the scripts use.
      val stage: Text =
        t"""
          const element = (id) => ({
            id, tagName: "P", nodeName: id.toUpperCase(), textContent: "words of " + id,
            dispatchEvent(event) { console.log(event.type + " to " + id); return true; },
            set title(value) { console.log(id + ".title:=" + value); },
            set hidden(value) { console.log(id + ".hidden:=" + value); },
            set onclick(handler) { handler({ type: "click", target: element(id + "!") }); },
            attachShadow(init) { console.log(init.mode + " shadow of " + id); return element("shade"); },
            addEventListener(type, listener) {
              console.log("listening for " + type);
              listener({ type, target: element(id + "!"), clientX: 12, clientY: 7,
                preventDefault() { console.log("prevented " + type); } });
            },
            getAttribute(name) { return name + "@" + id; },
            hasAttribute(name) { return name === "lang"; },
            setAttribute(name, value) { console.log(id + "." + name + "=" + value); },
            click() { console.log("click " + id); },
            contains(other) { return other.id === id; },
            appendChild(node) { console.log("append " + node.id); return node; }
          });

          globalThis.document = {
            title: "Elsinore", nodeName: "#document",
            getElementById: (id) => id === "nobody" ? null : element(id), querySelector: element,
            createElement(name) { console.log("create " + name); return element(name); },
            createNodeIterator(root, show, filter) {
              const nodes = ["rose", "thorn", "lily"].map(element).filter((n) => filter(n) === 1);
              return { nextNode() { return nodes.shift(); } };
            },
            querySelectorAll(selectors) { return [element(selectors + "0"), element(selectors + "1")]; }
          };

          globalThis.self = {
            caches: {
              open(name) {
                const addAll = (all) => Promise.resolve(console.log("stock " + name + ": " + all.join(" ")));
                return Promise.resolve({ addAll });
              },
              match(request) { return Promise.resolve(undefined); }
            },
            clients: { claim() { console.log("claim"); return Promise.resolve(); } },
            skipWaiting() { console.log("skip waiting"); return Promise.resolve(); },
            fetch(request) { return Promise.resolve(new Response("fetched " + request.url)); },
            addEventListener(type, listener) {
              listener({
                request: new Request("https://globe.example/lear"),
                respondWith(response) { response.then((made) => made.text()).then(console.log); },
                waitUntil(work) { work.then(() => console.log(type + " done")); }
              });
            }
          };

          globalThis.window = {
            document: globalThis.document,
            navigator: {
              serviceWorker: {
                register(script) {
                  console.log("register " + script);
                  return Promise.resolve({ scope: "https://globe.example/" });
                }
              }
            },
            alert(message) { console.log("alert: " + message); },
            scrollTo(x, y) { console.log("scroll " + x + "," + y); },
            setTimeout(handler, timeout) { console.log("in " + timeout); handler(); return 4; },
            fetch(input, init) {
              if (init) console.log(init.method + " " + init.keepalive);
              if (input.endsWith("lost")) return Promise.reject(new Error("no such play"));
              const text = () => Promise.resolve("words of " + input);
              return Promise.resolve({ status: 200, ok: true, text });
            }
          };
        """

      def staged(script: Javascript): Text = sh"node -e ${stage+script.source}".exec[Text]().trim

      val title: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println(document.title.call[Text]().s)}

      val words: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println(document.getElementById(t"ghost").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.textContent).call[Text]().s)}

      val nested: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println(window.document.nodeName.call[Text]().s)}

      val attribute: Javascript = Javascript.script:
        ' {
            val value: Text = document.querySelector(t"p").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.getAttribute(t"lang")).call[Text]()
            java.lang.System.out.nn.println(value.s)
          }

      val flags: Javascript = Javascript.script:
        ' {
            val lang: Boolean = document.querySelector(t"p").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.hasAttribute(t"lang")).call[Boolean]()
            val dir: Boolean = document.querySelector(t"p").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.hasAttribute(t"dir")).call[Boolean]()
            java.lang.System.out.nn.println(java.lang.String.valueOf(lang).nn+" "+java.lang.String.valueOf(dir).nn)
          }

      val alert: Javascript = Javascript.script:
        '{window.alert(t"Who's there?").call[Unit]()}

      val nullary: Javascript = Javascript.script:
        '{document.getElementById(t"lear").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.click()).call[Unit]()}

      val bare: Javascript = Javascript.script:
        '{document.getElementById(t"fool").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.click).call[Unit]()}

      val scroll: Javascript = Javascript.script:
        ' {
            val left: S32 = 3
            val top: S32 = 480
            window.scrollTo(left, top).call[Unit]()
          }

      val indexed: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println(document.querySelectorAll(t"p")(1).narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.id).call[Text]().s)}

      val held: Javascript = Javascript.script:
        ' {
            val ghost: Foreign of "Element" from Browser =
              document.getElementById(t"ghost").or(document.createElement(t"p"))
              . call[Foreign of "Element" from Browser]()

            java.lang.System.out.nn.println(ghost.textContent.call[Text]().s)
            ghost.setAttribute(t"lang", t"da").call[Unit]()
          }

      val passed: Javascript = Javascript.script:
        ' {
            val ghost: Foreign of "Element" from Browser =
              document.getElementById(t"ghost").or(document.createElement(t"p"))
              . call[Foreign of "Element" from Browser]()

            val same: Boolean = document.getElementById(t"ghost").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.contains(ghost)).call[Boolean]()
            val other: Boolean = document.getElementById(t"lear").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.contains(ghost)).call[Boolean]()
            java.lang.System.out.nn.println(java.lang.String.valueOf(same).nn+" "+java.lang.String.valueOf(other).nn)
          }

      val composed: Javascript = Javascript.script:
        ' {
            val added: Text =
              document.querySelector(t"p").let: (stage: Foreign of "Element" from Browser) =>
                stage.appendChild(document.createElement(t"em")).nodeName

              . call[Text]()

            java.lang.System.out.nn.println(added.s)
          }

      val greeting: Text = t"Stand, and unfold yourself"

      val spoken: Javascript = Javascript.script:
        '{window.alert(${Javascript.embed(greeting)}).call[Unit]()}

      val renamed: Javascript = Javascript.script:
        ' {
            val ghost: Foreign of "HTMLElement" from Browser =
              document.getElementById(t"ghost").or(document.createElement(t"p")).narrow["HTMLElement"]
              . call[Foreign of "HTMLElement" from Browser]()

            ghost.title = t"Hamlet's father"
            document.getElementById(t"lear").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.hidden = true)
          }

      val listened: Javascript = Javascript.script:
        ' {
            document.getElementById(t"bell").or(document.createElement(t"p")).addEventListener
              ( t"toll",
                (event: Foreign of "Event" from Browser) =>
                  java.lang.System.out.nn.println(event.`type`.call[Text]().s)
                  event.preventDefault().call[Unit]() )
            . call[Unit]()
          }

      val narrowed: Javascript = Javascript.script:
        ' {
            document.getElementById(t"door").or(document.createElement(t"p")).addEventListener
              ( t"click",
                (event: Foreign of "MouseEvent" from Browser) =>
                  val x: S32 = event.clientX.call[S32]()
                  val y: S32 = event.clientY.call[S32]()
                  java.lang.System.out.nn.println(java.lang.String.valueOf(x.int + y.int)) )
            . call[Unit]()
          }

      val targeted: Javascript = Javascript.script:
        ' {
            val door = document.getElementById(t"door").or(document.createElement(t"p"))

            door.narrow["HTMLElement"].onclick =
              (event: Foreign of "Event" from Browser) =>
                val target: Foreign of "EventTarget" from Browser =
                  event.target.or(window).call[Foreign of "EventTarget" from Browser]()

                val sent: Boolean = target.dispatchEvent(event).call[Boolean]()
                java.lang.System.out.nn.println(java.lang.String.valueOf(sent))
          }

      val delayed: Javascript = Javascript.script:
        ' {
            val delay: S32 = 250

            val timer: S32 =
              window.setTimeout(() => java.lang.System.out.nn.println("the hour is come"), delay)
              . call[S32]()

            java.lang.System.out.nn.println(java.lang.String.valueOf(timer.int))
          }

      val filtered: Javascript = Javascript.script:
        ' {
            val all: U32 = 1
            val accept: U16 = 1
            val reject: U16 = 2

            val flowers: Foreign of "NodeIterator" from Browser =
              document.createNodeIterator
                ( document,
                  all,
                  (node: Foreign of "Node" from Browser) =>
                    if node.nodeName.call[Text]() == t"THORN" then reject else accept )
              . call[Foreign of "NodeIterator" from Browser]()

            def name(node: Foreign of "Node" from Browser): Text = node.nodeName.call[Text]()
            val first: Optional[Foreign of "Node" from Browser] = flowers.nextNode().call()
            val second: Optional[Foreign of "Node" from Browser] = flowers.nextNode().call()
            java.lang.System.out.nn.println(first.lay(t"none")(name(_)).s)
            java.lang.System.out.nn.println(second.lay(t"none")(name(_)).s)
          }

      val mapped: Javascript = Javascript.script:
        ' {
            window.fetch(t"/hamlet")
            . map((response: Foreign of "Response" from Browser) => response.text())
            . map((body: Text) => java.lang.System.out.nn.println(body.s))
            . call[Unit]()

            java.lang.System.out.nn.println("first")
          }

      val recovered: Javascript = Javascript.script:
        ' {
            window.fetch(t"/lost")
            . map((response: Foreign of "Response" from Browser) => response.text())
            . recover((error: Foreign of "any" from Browser) => t"the rest is silence")
            . map((body: Text) => java.lang.System.out.nn.println(body.s))
            . call[Unit]()
          }

      val awaited: Javascript = Javascript.script:
        ' {
            promise:
              val response = window.fetch(t"/macbeth").await()
              val ok: Boolean = response.ok.call()
              val body: Text = response.text().await().call()
              java.lang.System.out.nn.println(body.s+" "+java.lang.String.valueOf(ok))

            java.lang.System.out.nn.println("first")
          }

      val promised: Javascript = Javascript.script:
        ' {
            promise(window.fetch(t"/othello").await().text().await())
            . map((body: Text) => java.lang.System.out.nn.println(body.s))
          }

      // The scripts which follow are written without `call`: a navigation is made where it is
      // written.
      val stated: Javascript = Javascript.script:
        ' {
            window.alert(t"Who's there?")
            document.getElementById(t"lear").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.click())
            document.getElementById(t"fool").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.click()).call()
          }

      val bound: Javascript = Javascript.script:
        ' {
            document.getElementById(t"ghost").narrow["HTMLElement"].let:
              (ghost: Foreign of "HTMLElement" from Browser) =>
                val words: Text = ghost.textContent.call()
                java.lang.System.out.nn.println(words.s)
                ghost.setAttribute(t"lang", t"da")
                ghost.title = words
          }

      val once: Javascript = Javascript.script:
        ' {
            val made = document.createElement(t"em")
            val stage = document.querySelector(t"p").or(document.createElement(t"div"))
            stage.appendChild(made)
            stage.appendChild(made)
          }

      val derived: Javascript = Javascript.script:
        ' {
            val paragraphs = document.querySelectorAll(t"p")
            val second = paragraphs(1).narrow["Element"]
            val there: Boolean = second.present.call()
            val name: Text = second.lay(t"nobody")((found: Foreign of "Element" from Browser) => found.id).call()

            val known: Boolean =
              second.lay(false): (found: Foreign of "Element" from Browser) =>
                found.hasAttribute(t"lang")

              . call()

            java.lang.System.out.nn.println(name.s+" "+java.lang.String.valueOf(known).nn+" "+there)
          }

      val chosen: Javascript = Javascript.script:
        ' {
            val door = document.getElementById(t"door").or(document.createElement(t"p"))
            val open: Boolean = door.hasAttribute(t"lang").call()
            if open then window.alert(t"Enter") else window.alert(t"Knock")
            if !open then window.alert(t"Enter") else window.alert(t"Knock")
          }

      val heard: Javascript = Javascript.script:
        ' {
            document.getElementById(t"bell").or(document.createElement(t"p")).addEventListener
              ( t"toll",
                (event: Foreign of "Event" from Browser) =>
                  val kind: Text = event.`type`.call()
                  java.lang.System.out.nn.println(kind.s)
                  event.preventDefault() )
          }

      val built: Javascript = Javascript.script:
        ' {
            val play = Browser.URL(t"https://globe.example/hamlet?act=3")
            val host: Text = play.hostname.call()
            val path: Text = play.pathname.call()
            java.lang.System.out.nn.println(host.s+" "+path.s)
          }

      val based: Javascript = Javascript.script:
        ' {
            val address: Text = Browser.URL(t"/lear", t"https://globe.example").href.call()
            java.lang.System.out.nn.println(address.s)
          }

      val announced: Javascript = Javascript.script:
        '{document.getElementById(t"ghost").narrow["HTMLElement"].let((it: Foreign of "HTMLElement" from Browser) => it.dispatchEvent(Browser.Event(t"enter")))}

      val recorded: Javascript = Javascript.script:
        ' {
            val exit = Browser.Event(t"exit", (bubbles = true, cancelable = false))
            val rises: Boolean = exit.bubbles.call()
            val entrance: Boolean = Browser.Event(t"enter").bubbles.call()
            java.lang.System.out.nn.println(java.lang.String.valueOf(rises).nn+" "+entrance)
          }

      val posted: Javascript = Javascript.script:
        ' {
            promise:
              val response = window.fetch(t"/macbeth", (method = t"POST", keepalive = true)).await()
              val body: Text = response.text().await().call()
              java.lang.System.out.nn.println(body.s)
          }

      val kept: Javascript = Javascript.script:
        ' {
            val manner = (method = t"PUT")
            val method: Text = Browser.Request(t"https://globe.example/lear", manner).method.call()
            java.lang.System.out.nn.println(method.s)
          }

      val shaded: Javascript = Javascript.script:
        ' {
            val ghost = document.getElementById(t"ghost").or(document.createElement(t"p"))
            val shade = ghost.attachShadow((mode = t"open"))
            val name: Text = shade.nodeName.call()
            java.lang.System.out.nn.println(name.s)
          }

      val serving: Javascript = Javascript.worker:
        ' {
            worker.addEventListener
              ( t"fetch",
                (event: Foreign of "FetchEvent" from Browser) =>
                  val address: Text = event.request.url.call()
                  java.lang.System.out.nn.println(address.s)
                  event.respondWith(promise(Browser.Response(t"words of Lear"))) )
          }

      val missed: Javascript = Javascript.script:
        ' {
            val nobody = document.getElementById(t"nobody")
            val missing: Boolean = nobody.absent.call()
            nobody.let((found: Foreign of "Element" from Browser) => found.remove())

            val name: Text =
              nobody.lay(t"no one")((found: Foreign of "Element" from Browser) => found.id).call()

            val stand: Text = nobody.or(document.createElement(t"em")).tagName.call()

            java.lang.System.out.nn.println:
              java.lang.String.valueOf(missing).nn+" "+name.s+" "+stand.s
          }

      val parsed: Javascript = Javascript.script:
        ' {
            val sound: Boolean = Browser.URL.canParse(t"https://globe.example/lear").call()
            val unsound: Boolean = Browser.URL.canParse(t"the globe").call()
            java.lang.System.out.nn.println(java.lang.String.valueOf(sound).nn+" "+unsound)
          }

      val sought: Javascript = Javascript.script:
        ' {
            val nobody: Optional[Foreign of "Element" from Browser] =
              document.getElementById(t"nobody").call()

            val ghost: Optional[Foreign of "Element" from Browser] =
              document.getElementById(t"ghost").call()

            val name: Text = ghost.lay(t"nobody"): ghost => ghost.id.call[Text]()
            java.lang.System.out.nn.println(java.lang.String.valueOf(nobody.absent).nn+" "+name.s)
          }

      val address: HttpUrl = url"https://globe.example/macbeth"

      // Java's addresses stand in for Soundness's own in the scripts which follow: a `Url`
      // cannot yet be linked as JavaScript, because the code which shows an IPv6 address
      // makes a pair of integers, of a class the Scala.js standard library does not have.
      val fetched: Javascript = Javascript.script:
        ' {
            given abstractable: (java.net.URI is Abstractable across Urls to Text) =
              _.toASCIIString.nn.tt

            promise:
              val play: java.net.URI = java.net.URI("https://globe.example/macbeth")
              val body: Text = window.fetch(play).await().text().await().call()
              java.lang.System.out.nn.println(body.s)
          }

      val returned: Javascript = Javascript.script:
        ' {
            given instantiable: (java.net.URI is Instantiable across Urls from Text) =
              text => java.net.URI(text.s)

            val play: java.net.URI = Browser.URL(t"/lear", t"https://globe.example").call()
            java.lang.System.out.nn.println(play.getPath)
          }

      val enrolled: Javascript = Javascript.script:
        ' {
            promise:
              val enrolment = window.navigator.serviceWorker.register(t"/worker.js").await()
              val reach: Text = enrolment.scope.call()
              java.lang.System.out.nn.println(reach.s)
          }

      val stocked: Javascript = Javascript.worker:
        ' {
            worker.addEventListener
              ( t"install",
                (event: Foreign of "ExtendableEvent" from Browser) =>
                  event.waitUntil:
                    promise:
                      val store = worker.caches.open(t"globe").await()
                      store.addAll(List(t"/", t"/hamlet")).await()
                      worker.skipWaiting().await() )
          }

      val answered: Javascript = Javascript.worker:
        ' {
            worker.addEventListener
              ( t"fetch",
                (event: Foreign of "FetchEvent" from Browser) =>
                  event.respondWith:
                    promise:
                      val kept = worker.caches.`match`(event.request).await()
                      kept.or(worker.fetch(event.request)) )
          }

      // A stage whose cache has an answer for everything, and whose network is down.
      val severed: Text = t"""
        globalThis.self.caches.match = (request) => Promise.resolve(new Response("kept " + request.url));
        globalThis.self.fetch = (request) => {
          console.log("asked the network");
          return Promise.reject(new Error("the network is down"));
        };
        globalThis.self.addEventListener = (type, listener) => {
          listener({
            request: new Request("https://globe.example/lear"),
            respondWith(response) {
              response.then((made) => made.text()).then(console.log, (error) => console.log("failed: " + error.message));
            },
            waitUntil(work) { work.then(() => console.log(type + " done")); }
          });
        };
      """

      def cut(script: Javascript): Text = sh"node -e ${stage+severed+script.source}".exec[Text]().trim

      val twice: Javascript = Javascript.script:
        ' {
            window.setTimeout
              ( () =>
                  promise:
                    window.fetch(t"/lear", (method = t"PUT", keepalive = true)).await()
                    window.fetch(t"/fool", (method = t"GET", keepalive = false)).await(),
                1 )
          }

      def icon(size: Int): Raster in Png = Raster(size, size)((x, y) => Chroma(0x8b0000)).to[Png]

      val globe: Pwa =
        Pwa
          ( name    = t"Globe",
            short   = t"Globe",
            theme   = Chroma(0x8b0000),
            icons   = List(icon(192), icon(512)),
            offline = List(%.on[Www], (% / "hamlet").on[Www]),
            version = v"3.1.0" )

      def asked(target: Text): Http.Request =
        Http.Request(Http.Get, 1.1, t"localhost".as[Host], target, Nil,
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): Stream[Data] over Credit =
                Http.emptyBody())

      def replied(target: Text): Http.Response =
        given Http.Request = asked(target)
        globe.serve(Http.Response(Http.NotFound)())

      def kind(response: Http.Response): Optional[Text] =
        response.textHeaders.filter(_.key.lower == t"content-type") match
          case header :: _ => header.value
          case _           => Unset

      val entered: Javascript = Javascript.script:
        ' {
            given entrance: (Message is Constructible in Browser of "Event" by Text) =
              Constructible(_.text)

            document.createElement(t"p").dispatchEvent(m"enter")
          }

      if safely(sh"node --version".exec[Exit]()) == Exit.Ok then
        suite(m"Values of Scala types given to the browser"):
          test(m"an address is passed as its text"):
            staged(fetched)
          . assert(_ == t"words of https://globe.example/macbeth")

          test(m"an address is read from a foreign value"):
            staged(returned)
          . assert(_ == t"/lear")

          test(m"a foreign value is made of a value given where one is wanted"):
            staged(entered)
          . assert(_ == t"create p\nenter to p")

        suite(m"The scripts of an application which works offline"):
          test(m"a page registers its service worker"):
            staged(enrolled)
          . assert(_ == t"register /worker.js\nhttps://globe.example/")

          test(m"a service worker stocks its cache with a list of addresses"):
            staged(stocked)
          . assert(_ == t"stock globe: / /hamlet\nskip waiting\ninstall done")

          test(m"a promise waited for in a function is made once"):
            staged(twice)
          . assert(_ == t"in 1\nPUT true\nGET false")

          test(m"a service worker fetches what its cache does not have"):
            staged(answered)
          . assert(_ == t"fetched https://globe.example/lear")

          // #2844: the network is asked only when the cache has no answer, so a page which
          // was kept is served with the network down.
          test(m"a service worker answers from its cache without the network"):
            cut(answered)
          . assert(_ == t"kept https://globe.example/lear")

        suite(m"Calling the browser from a compiled script"):
          test(m"a property of a global is read"):
            staged(title)
          . assert(_ == t"Elsinore")

          test(m"a property is read from the result of a method"):
            staged(words)
          . assert(_ == t"words of ghost")

          test(m"a property is read through another global"):
            staged(nested)
          . assert(_ == t"#document")

          test(m"a method's result is read as text"):
            staged(attribute)
          . assert(_ == t"lang@p")

          test(m"a method's result is read as a boolean"):
            staged(flags)
          . assert(_ == t"true false")

          test(m"a method is called for its effect"):
            staged(alert)
          . assert(_ == t"alert: Who's there?")

          test(m"a method with no parameters is called"):
            staged(nullary)
          . assert(_ == t"click lear")

          test(m"a method with no parameters is called without parentheses"):
            staged(bare)
          . assert(_ == t"click fool")

          test(m"numbers are passed as arguments"):
            staged(scroll)
          . assert(_ == t"scroll 3,480")

          test(m"an element of a sequence is read"):
            staged(indexed)
          . assert(_ == t"p1")

          test(m"a foreign value which a call yielded is navigated later"):
            staged(held)
          . assert(_ == t"words of ghost\nghost.lang=da")

          test(m"a foreign value which a call yielded is passed as an argument"):
            staged(passed)
          . assert(_ == t"true false")

          test(m"a navigation is passed as an argument"):
            staged(composed)
          . assert(_ == t"create em\nappend em\nEM")

          test(m"a spliced value is passed to the browser"):
            staged(spoken)
          . assert(_ == t"alert: Stand, and unfold yourself")

          test(m"attributes are assigned to"):
            staged(renamed)
          . assert(_ == t"ghost.title:=Hamlet's father\nlear.hidden:=true")

          test(m"a function is passed as an event listener"):
            staged(listened)
          . assert(_ == t"listening for toll\ntoll\nprevented toll")

          test(m"a listener declares the kind of event it is given"):
            staged(narrowed)
          . assert(_ == t"listening for click\n19")

          test(m"a function is assigned to an event handler attribute"):
            staged(targeted)
          . assert(_ == t"click to door!\ntrue")

          test(m"a function of no parameters is passed"):
            staged(delayed)
          . assert(_ == t"in 250\nthe hour is come\n4")

          test(m"what a function yields is given to the browser"):
            staged(filtered)
          . assert(_ == t"ROSE\nLILY")
          test(m"functions are chained to a promise"):
            staged(mapped)
          . assert(_ == t"first\nwords of /hamlet")

          test(m"a failed promise is recovered"):
            staged(recovered)
          . assert(_ == t"the rest is silence")

          test(m"promises are waited for in a promise block"):
            staged(awaited)
          . assert(_ == t"first\nwords of /macbeth true")

          test(m"a promise block is a promise of its value"):
            staged(promised)
          . assert(_ == t"words of /othello")

        suite(m"Navigations made where they are written"):
          test(m"a navigation which is a statement is made"):
            staged(stated)
          . assert(_ == t"alert: Who's there?\nclick lear\nclick fool")

          test(m"a bound navigation is read as the type wanted of it"):
            staged(bound)
          . assert(_ == t"words of ghost\nghost.lang=da\nghost.title:=words of ghost")

          test(m"a bound navigation is made once"):
            staged(once)
          . assert(_ == t"create em\nappend em\nappend em")

          test(m"a value is bound to a navigation from another"):
            staged(derived)
          . assert(_ == t"p1 true true")

          test(m"each branch of a conditional statement is made"):
            staged(chosen)
          . assert(_ == t"alert: Enter\nalert: Knock")

          test(m"the statements of a function are made"):
            staged(heard)
          . assert(_ == t"listening for toll\ntoll\nprevented toll")

        suite(m"New values and records made in a compiled script"):
          test(m"a new value is made by its type's constructor"):
            staged(built)
          . assert(_ == t"globe.example /hamlet")

          test(m"a constructor is given an argument it need not have"):
            staged(based)
          . assert(_ == t"https://globe.example/lear")

          test(m"a new value is passed to a method"):
            staged(announced)
          . assert(_ == t"enter to ghost")

          test(m"a named tuple is passed to a constructor as a record"):
            staged(recorded)
          . assert(_ == t"true false")

          test(m"a named tuple is passed to a method as a record"):
            staged(posted)
          . assert(_ == t"POST true\nwords of /macbeth")

          test(m"a record is passed by the name it is bound to"):
            staged(kept)
          . assert(_ == t"PUT")

          test(m"a record has the member its type requires"):
            staged(shaded)
          . assert(_ == t"open shadow of ghost\nSHADE")

        suite(m"The platform as its specifications define it"):
          test(m"a service worker answers a request with a new response"):
            staged(serving)
          . assert(_ == t"https://globe.example/lear\nwords of Lear")

          test(m"a member of a type itself is called"):
            staged(parsed)
          . assert(_ == t"true false")

          test(m"what is done with an absent value is what is said for one"):
            staged(missed)
          . assert(_ == t"create em\ntrue no one P")

          test(m"a value which may be null is read as one which may be absent"):
            staged(sought)
          . assert(_ == t"true ghost")

      suite(m"Calls to the browser which the definitions reject"):
        test(m"an attribute which can only be read is not assigned to"):
          BrowserErrors.unreadable.map(_.message)
        . assert(_ == List("nodeName is a member of Document which can only be read"))

        test(m"a method is not assigned to"):
          BrowserErrors.uncallable.map(_.message)
        . assert(_ == List("click is a method of HTMLElement, and cannot be assigned to"))

        test(m"an attribute which is not defined is not assigned to"):
          BrowserErrors.missing.map(_.message)
        . assert(_ == List("the foreign type HTMLElement has no member crown"))

        test(m"an attribute is not assigned a value of the wrong type"):
          BrowserErrors.mistyped.map(_.message)
        . assert(_ == List("draggable expects an argument of foreign type boolean"))

        test(m"a function is not passed where a value is wanted"):
          BrowserErrors.unwanted.map(_.message)
        . assert(_ == List("alert expects a value of foreign type string, and not a function"))

        test(m"a function may not take more than it is given"):
          BrowserErrors.crowded.map(_.message)
        . assert(_ == List("a function passed to addEventListener takes 2 values, more than EventListener gives it"))

        test(m"a function must be able to take what it is given"):
          BrowserErrors.unrelated.map(_.message)
        . assert(_ == List("a function passed to addEventListener cannot take the Event which EventListener gives it"))

        test(m"a function must say which foreign type it takes"):
          BrowserErrors.untyped.map(_.message)
        . assert(_ == List("the foreign type of a value passed to or from addEventListener is not known"))

        test(m"a function must yield what is wanted of it"):
          BrowserErrors.fruitless.map(_.message)
        . assert(_ == List("a function passed to createNodeIterator must yield a u16, as NodeFilter does"))

        test(m"a value is not passed as a type it does not inherit from"):
          BrowserErrors.inherited.map(_.message)
        . assert(_ == List("dispatchEvent expects an argument of foreign type Event"))

        test(m"only a promise is waited for"):
          BrowserErrors.unawaited.map(_.message)
        . assert(_ == List("only a promise can be waited for, and this is a string"))

        test(m"only a promise is chained to a function"):
          BrowserErrors.unchained.map(_.message)
        . assert(_ == List("only a promise can be chained to a function, and this is a string"))

        test(m"a chained function must take what the promise settles as"):
          BrowserErrors.mismatched.map(_.message)
        . assert(_ == List("the function cannot take the Response which the promise settles as"))

        test(m"a recovery must yield what the promise settles as"):
          BrowserErrors.irrecoverable.map(_.message)
        . assert(_ == List("the function must yield the Response which the promise settles as"))

        test(m"a type which is not defined is not made"):
          BrowserErrors.undefined.map(_.message)
        . assert(_ == List("the foreign type Macbeth is not defined"))

        test(m"a type with no constructor is not made"):
          BrowserErrors.unmakeable.map(_.message)
        . assert(_ == List("the foreign type Window has no constructor"))

        test(m"a constructor is not given more than it takes"):
          BrowserErrors.overfull.map(_.message)
        . assert(_ == List("URL expects from 1 to 2 arguments, not 3"))

        test(m"a record has no value its type has no member for"):
          BrowserErrors.stray.map(_.message)
        . assert(_ == List("the foreign type RequestInit has no member crown"))

        test(m"a value of a record is of its member's type"):
          BrowserErrors.misfiled.map(_.message)
        . assert(_ == List("method expects an argument of foreign type string"))

        test(m"a record must have each member its type requires"):
          BrowserErrors.lacking.map(_.message)
        . assert(_ == List("a ShadowRootInit passed to attachShadow must have a value for mode"))

        test(m"a record is not passed where a value is wanted"):
          BrowserErrors.unrecorded.map(_.message)
        . assert(_ == List("alert expects a value of foreign type string, and not a record"))

        test(m"a value which may be absent has no members"):
          BrowserErrors.nullable.map(_.message)
        . assert(_ == List("this Element may be absent: use let, lay or or to reach its members"))

        test(m"a value which is never absent has nothing in its place"):
          BrowserErrors.certain.map(_.message)
        . assert(_ == List("this is a Element, which is never absent"))

        test(m"a function must be able to take the value which is present"):
          BrowserErrors.unfit.map(_.message)
        . assert(_ == List("the function cannot take the Element which this is"))

        test(m"a value is not narrowed to a type it cannot be"):
          BrowserErrors.unlike.map(_.message)
        . assert(_ == List("a string cannot be a Element"))

        test(m"a type with no members of its own has no object"):
          BrowserErrors.unshared.map(_.message)
        . assert(_ == List("the foreign type Window has no members of its own"))

        test(m"a type which is not defined has no object"):
          BrowserErrors.unknown.map(_.message)
        . assert(_ == List("the foreign type Macbeth is not defined"))

        test(m"an overloaded method is given as many arguments as one takes"):
          BrowserErrors.overloaded.map(_.message)
        . assert(_ == List("scrollTo is not given 3 arguments by any of its definitions"))

      test(m"a new value and a record are rendered as JavaScript writes them"):
        Javascript.serialize(window.dispatchEvent(Browser.Event(t"toll", (bubbles = true))).expr)
      . assert(_ == t"window.dispatchEvent(new Event('toll', {'bubbles': true}))")

      suite(m"An application which is installed and works offline"):
        test(m"the manifest names the application and its icons"):
          import formatting.compactJsonFormatting
          globe.manifest.show

        . assert: manifest =>
            manifest.contains(t""" "name":"Globe" """.trim)
            && manifest.contains(t""" "short_name":"Globe" """.trim)
            && manifest.contains(t""" "start_url":"/" """.trim)
            && manifest.contains(t""" "display":"standalone" """.trim)
            && manifest.contains(t""" "theme_color":"#8b0000" """.trim)
            && manifest.contains(t""" "src":"/icon-512.png" """.trim)
            && manifest.contains(t""" "sizes":"192x192" """.trim)
            && !manifest.contains(t"description")

        test(m"a page's head links the manifest and the registration script"):
          import htmlDoms.whatwg
          globe.head.map(_.show).join

        . assert: head =>
            head.contains(t"/manifest.webmanifest") && head.contains(t"/register.js")

        test(m"the manifest is served as one"):
          kind(replied(t"/manifest.webmanifest"))
        . assert(_ == t"application/manifest+json")

        test(m"the service worker is served as JavaScript from the root"):
          kind(replied(t"/worker.js")).let(_.starts(t"text/javascript"))
        . assert(_ == true)

        test(m"an icon is served as an image"):
          kind(replied(t"/icon-192.png"))
        . assert(_ == t"image/png")

        test(m"a request for anything else is left to the application"):
          replied(t"/hamlet").status
        . assert(_ == Http.NotFound)

        if safely(sh"node --version".exec[Exit]()) == Exit.Ok then
          test(m"the registration script registers the worker"):
            staged(globe.registration)
          . assert(_ == t"register /worker.js")

          // A stand-in for what a service worker is given: the stores it keeps, a network
          // which is up or down, and the events of its life, each of which is run to its
          // end before the next. `config` says what the stores hold, which paths cannot be
          // fetched to be kept, and which events happen; every call to the platform is a line
          // of what is printed.
          val theatre: Text = t"""
            const origin = "https://globe.example";
            const log = (line) => console.log(line);
            const stores = new Map();
            for (const name of Object.keys(config.stores || {}))
              stores.set(name, new Map(Object.entries(config.stores[name])));

            function cacheOf(name) {
              if (!stores.has(name)) stores.set(name, new Map());
              const entries = stores.get(name);
              return {
                add(path) {
                  if ((config.missing || []).includes(path)) return Promise.reject(new TypeError("no " + path));
                  entries.set(origin + path, "stock of " + path);
                  log("add " + name + " " + path);
                  return Promise.resolve();
                },
                put(request, response) {
                  return response.text().then((text) => {
                    entries.set(request.url, text);
                    log("put " + request.url + " = " + text);
                  });
                },
                match(request) {
                  const kept = entries.get(request.url);
                  return Promise.resolve(kept === undefined ? undefined : new Response("kept " + kept));
                }
              };
            }

            const listeners = {};
            globalThis.self = {
              location: { origin },
              caches: {
                open(name) { return Promise.resolve(cacheOf(name)); },
                keys() { return Promise.resolve([...stores.keys()]); },
                delete(name) { log("delete " + name); return Promise.resolve(stores.delete(name)); }
              },
              clients: { claim() { log("claim"); return Promise.resolve(); } },
              skipWaiting() { log("skip waiting"); return Promise.resolve(); },
              fetch(request) {
                if (config.down) { log("network down"); return Promise.reject(new TypeError("the network is down")); }
                log("fetch " + request.url);
                return Promise.resolve(new Response("fresh " + request.url, { status: config.status || 200 }));
              },
              addEventListener(type, listener) { listeners[type] = listener; }
            };

            async function perform() {
              for (const happening of config.events) {
                const waits = [];
                const settle = async () => {
                  while (waits.length > 0) await Promise.all(waits.splice(0));
                  await new Promise((done) => setTimeout(done, 0));
                  if (waits.length > 0) await settle();
                };

                if (typeof happening === "string") {
                  listeners[happening]({
                    waitUntil(work) {
                      waits.push(work.then(() => log(happening + " done"), (error) => log(happening + " failed: " + error.message)));
                    }
                  });
                  await settle();
                } else {
                  let answered = false;
                  const request = { url: origin + happening.path, method: happening.method || "GET", mode: happening.mode || "no-cors" };
                  if (happening.url) request.url = happening.url;
                  listeners.fetch({
                    request,
                    respondWith(response) {
                      answered = true;
                      waits.push(response.then((made) => made.text()).then((text) => log("answer " + text), (error) => log("failed: " + error.message)));
                    },
                    waitUntil(work) { waits.push(work.then(() => log("refreshed"), () => log("not refreshed"))); }
                  });
                  await settle();
                  if (!answered) log("left to the browser");
                }
              }
            }
          """

          def performed(config: Text, pwa: Pwa): List[Text] =
            val script: Text = t"const config = $config;\n$theatre\n${pwa.worker.source}\nperform();"
            sh"node -e $script".exec[Text]().trim.cut(t"\n")

          // An application which says how some of its paths are served.
          val playhouse: Pwa =
            globe.copy
              ( strategies =
                  List
                    ( (% / "live").on[Www]            -> Pwa.Strategy.NetworkOnly,
                      (% / "sonnets").on[Www]         -> Pwa.Strategy.Refreshing,
                      (% / "sonnets" / "new").on[Www] -> Pwa.Strategy.NetworkFirst ) )

          test(m"the worker keeps each address on its own, and one failure stops nothing"):
            performed(t"""{ missing: ["/hamlet"], events: ["install"] }""", globe)
          . assert:
              _ == List
                    ( t"add Globe-3.1.0 /icon-512.png",
                      t"add Globe-3.1.0 /icon-192.png",
                      t"add Globe-3.1.0 /manifest.webmanifest",
                      t"add Globe-3.1.0 /",
                      t"skip waiting",
                      t"install done" )

          test(m"the worker deletes the stores of its own earlier versions, and no others"):
            performed
              ( t"""{ stores: { "Globe-3.0.0": {}, "Globe-3.1.0": {}, "Globe-Theatre-1.0.0": {},
                               "Globe-": {}, "sonnets": {} },
                      events: ["activate"] }""",
                globe )
          . assert(_ == List(t"delete Globe-3.0.0", t"claim", t"activate done"))

          test(m"a page is fetched from the network, and what is fetched is kept"):
            performed(t"""{ events: [{ path: "/hamlet", mode: "navigate" }] }""", globe)
          . assert:
              _ == List
                    ( t"fetch https://globe.example/hamlet",
                      t"put https://globe.example/hamlet = fresh https://globe.example/hamlet",
                      t"answer fresh https://globe.example/hamlet" )

          test(m"a page which was kept is served when the network is down"):
            performed
              ( t"""{ stores: { "Globe-3.1.0": { "https://globe.example/hamlet": "Hamlet" } },
                      down: true,
                      events: [{ path: "/hamlet", mode: "navigate" }] }""",
                globe )
          . assert(_ == List(t"network down", t"answer kept Hamlet"))

          test(m"a page which was not kept fails when the network is down"):
            performed(t"""{ down: true, events: [{ path: "/lear", mode: "navigate" }] }""", globe)
          . assert(_ == List(t"network down", t"failed: the network is down"))

          test(m"what is kept and is not a page is served without the network"):
            performed
              ( t"""{ stores: { "Globe-3.1.0": { "https://globe.example/icon-192.png": "icon" } },
                      events: [{ path: "/icon-192.png" }] }""",
                globe )
          . assert(_ == List(t"answer kept icon"))

          test(m"what is not kept is fetched, and kept for the next time"):
            performed(t"""{ events: [{ path: "/style.css" }, { path: "/style.css" }] }""", globe)
          . assert:
              _ == List
                    ( t"fetch https://globe.example/style.css",
                      t"put https://globe.example/style.css = fresh https://globe.example/style.css",
                      t"answer fresh https://globe.example/style.css",
                      t"answer kept fresh https://globe.example/style.css" )

          test(m"an answer which is not a success is not kept"):
            performed(t"""{ status: 404, events: [{ path: "/style.css" }] }""", globe)
          . assert:
              _ == List
                    ( t"fetch https://globe.example/style.css",
                      t"answer fresh https://globe.example/style.css" )

          test(m"a request which is not a GET is left to the browser"):
            performed(t"""{ events: [{ path: "/hamlet", method: "POST" }] }""", globe)
          . assert(_ == List(t"left to the browser"))

          test(m"a request for another origin is left to the browser"):
            performed(t"""{ events: [{ url: "https://rose.example/hamlet" }] }""", globe)
          . assert(_ == List(t"left to the browser"))

          test(m"a path whose strategy is the network alone is left to the browser"):
            performed(t"""{ events: [{ path: "/live/now" }, { path: "/live" }] }""", playhouse)
          . assert(_ == List(t"left to the browser", t"left to the browser"))

          test(m"a path beneath one which is refreshed is served at once, and fetched again"):
            performed
              ( t"""{ stores: { "Globe-3.1.0": { "https://globe.example/sonnets/18": "summer" } },
                      events: [{ path: "/sonnets/18" }] }""",
                playhouse )
          . assert: lines =>
              lines.has(t"answer kept summer") && lines.has(t"fetch https://globe.example/sonnets/18")
              && lines.has(t"put https://globe.example/sonnets/18 = fresh https://globe.example/sonnets/18")
              && lines.has(t"refreshed") && !lines.has(t"left to the browser")

          test(m"the strategy of the longest path a request is beneath is the one it has"):
            performed
              ( t"""{ stores: { "Globe-3.1.0": { "https://globe.example/sonnets/new/1": "old" } },
                      events: [{ path: "/sonnets/new/1" }] }""",
                playhouse )
          . assert:
              _ == List
                    ( t"fetch https://globe.example/sonnets/new/1",
                      t"put https://globe.example/sonnets/new/1 = fresh https://globe.example/sonnets/new/1",
                      t"answer fresh https://globe.example/sonnets/new/1" )

          test(m"a path which only begins as one with a strategy does is not beneath it"):
            performed(t"""{ events: [{ path: "/livery" }] }""", playhouse)
          . assert:
              _ == List
                    ( t"fetch https://globe.example/livery",
                      t"put https://globe.example/livery = fresh https://globe.example/livery",
                      t"answer fresh https://globe.example/livery" )

      test(m"an address is rendered as its text"):
        Javascript.serialize(window.fetch(address).expr)
      . assert(_ == t"window.fetch('https://globe.example/macbeth')")

      test(m"an address crosses into JavaScript as its text"):
        Universal.cast[String](summon[HttpUrl is Encodable in Js].encoded(address).value).tt
      . assert(_ == t"https://globe.example/macbeth")

      test(m"an address is read from the text of a JavaScript value"):
        summon[HttpUrl is Decodable in Js].decoded(Js("https://globe.example/lear")).show
      . assert(_ == t"https://globe.example/lear")

      test(m"a value a foreign value is made of is rendered as a new one"):
        Javascript.serialize(window.dispatchEvent(Cue(t"exit")).expr)
      . assert(_ == t"window.dispatchEvent(new Event('exit'))")

      test(m"a value is made only into what a parameter wants"):
        BrowserErrors.unmade.map(_.message)
      . assert(_ == List("appendChild expects an argument of foreign type Node"))

      test(m"a value is passed as what makes a foreign value where that is wanted"):
        Javascript.serialize(window.alert(Cue(t"exit")).expr)
      . assert(_ == t"window.alert('exit')")

      test(m"what a foreign value is made of is checked against its constructor"):
        BrowserErrors.misbuilt.map(_.message)
      . assert(_ == List("Event expects an argument of foreign type string"))

      test(m"a spliced string cannot close a script element"):
        sighting.source.contains(t"</script>")
      . assert(_ == false)

      test(m"a splice of anything but a value is rejected"):
        JavascriptErrors.spliced.map(_.message.contains("only a value may be spliced"))
      . assert(_ == List(true))

      test(m"a value from outside the quote is rejected"):
        JavascriptErrors.outside.map(_.message)
      . assert(_ == List("the quote refers to count, which is outside the quote"))

      test(m"a call which no type is wanted of must say its type"):
        JavascriptErrors.untyped.map(_.message.contains("the type this is read as is not known"))
      . assert(_ == List(true))

      test(m"a quote is rejected when the build passes no JavaScript classpath"):
        JavascriptErrors.unconfigured.map(_.message.contains("-Xmacro-settings:querencia.manifest"))
      . assert(_ == List(true))
