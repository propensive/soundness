## The Browser DOM

### About

A web page is a tree of live objects: the document, its elements, and the window around
them. The browser publishes their interface in
[WebIDL](https://en.wikipedia.org/wiki/Web_IDL), which says which members `Document` has,
what `getElementById` takes, and what it returns.

Those definitions are read at [compiletime]. An expression over the page, which finds an
element, gives it focus, or scrolls the window, is written in Scala. It is checked, member
by member, against the browser's own declarations, and is written out as JavaScript for the
page to run.

The page's globals, `document` and `window`, are foreign values of the `Browser`
*ecosystem*. They are navigated as though the DOM's interfaces were Scala types, and every
step gives another foreign value, of the declared type. The resulting expression can be
serialized to JavaScript text, or placed directly in an event-handler attribute of an
[HTML](html.md) element, such as `onclick`.

### On scripting the browser from Scala

A Scala program which generates a page runs on the JVM, but the behavior which it attaches
to the page runs in a browser. The usual way to bridge the gap is a string: `onclick="…"`,
holding JavaScript which the compiler never sees. A misspelled method, an argument of the
wrong type, or a call on something which is not an element, each survives compilation, and
fails, silently or loudly, in someone else's browser.

Nothing here runs the DOM on the JVM. A navigation over `document` builds an *expression*: a
typed tree of references, selections and applications. It performs nothing itself. The
expression is serialized to JavaScript, and handed to the page.

What the compiler checks is the construction. A member must exist on the foreign type, and
an argument must be a Scala value with a known foreign counterpart. The mechanism is the
general one for [foreign interfaces](foreign-interop.md), with the browser as its ecosystem,
and the DOM's WebIDL as its definition file.

Everything comes from the `soundness` package. The second import lets the samples print
their results:

```scala
import soundness.*
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap
```

### The page's globals

`document` and `window` are values of the types `Foreign of "Document" from Browser` and
`Foreign of "Window" from Browser`. Each is a foreign value, whose *topic* is the name of a
WebIDL interface, and whose *origin* is the `Browser` ecosystem. Each stands for the
JavaScript global of the same name, and nothing more: a reference, to be resolved when the
page runs.

```scala
val page: Foreign of "Document" from Browser = document
val frame: Foreign of "Window" from Browser = window
```

The `Browser` ecosystem has its own interface definitions, so no further import is needed
to navigate from either value.

### Navigating the DOM

The members of a foreign value are the members which its WebIDL interface declares, and
selecting one gives a foreign value of the declared result type. `Document` declares
`createElement`, which returns an `Element`. The result is therefore navigated onward, to
the members of `Element`, such as `setAttribute` and `remove`. Inheritance is flattened, so
an `Element` also offers everything which `Node` and `EventTarget` declare:

```scala fuel
typecheck
##
val paragraph: Foreign of "Element" from Browser = document.createElement(t"p")
val marked = paragraph.setAttribute(t"lang", t"da")
val removed = window.document.createElement(t"p").remove()
```

`Window` declares a `document` attribute, so the same page can be reached by either route.

A member which the interface does not declare is a compile error. It is the mistake which a
browser would otherwise report as `undefined is not a function`, caught where the expression
is written:

```scala fuel
compile
errors show
##
document.getElementByld(t"heading")
```

So is an argument of the wrong type:

```scala fuel
compile
errors show
##
document.getElementById(42)
```

The definitions are the browser's own. They are the WebIDL of the W3C and WHATWG
specifications for the DOM, HTML, Fetch, URLs and service workers, and are bundled with the
library.

### Values which may be absent

`getElementById` does not always find an element, and its declaration says so: it returns
`Element?`, which is an `Element` or `null`. The foreign type of such a result is
`Optional["Element"]`, and it has no members of `Element` at all. A call on it is the
mistake which a browser reports as `Cannot read properties of null`, and it does not
compile:

```scala fuel
compile
errors show
##
document.getElementById(t"heading").remove()
```

A value which may be absent has instead the vocabulary of an
[`Optional`](optional-values.md), and each operation says what is done when nothing is
there:

```tabular
column  Operation
column  Gives
column  Renders as
row  `present`, `absent`  a foreign boolean  `value != null`, `value == null`
row  `or(other)`  the value, or another in its place  `value ?? other`
row  `let(function)`  what the function makes of the value, if it is there  a test for `null` around the call
row  `lay(other)(function)`  what the function makes of the value, or another value  the same, with the other value for `null`
```

```scala fuel
typecheck
##
val heading: Foreign of Optional["Element"] from Browser = document.getElementById(t"heading")
val title: Foreign of "Element" from Browser = heading.or(document.createElement(t"h1"))
val cleared = heading.let((found: Foreign of "Element" from Browser) => found.remove())
```

The parameter of the function is written with its type, which is the type of the value when
it is present.

`getElementById` promises an `Element`, though the element which is found is usually
something more particular, such as an `HTMLElement`, which can take the focus. `narrow`
says which. It accepts only a type which inherits from the declared one, and nothing
checks, when the page runs, that the element is of that type, any more than JavaScript
would. A value which may be absent may be absent still:

```scala fuel
typecheck
##
type Element = Foreign of "HTMLElement" from Browser

val focused = heading.narrow["HTMLElement"].let((found: Element) => found.focus())
```

A sequence is indexed with an integer, to give an element of its declared type. An index
may be beyond the end, so the element may be absent too:

```scala fuel
typecheck
##
val first: Foreign of Optional["Node"] from Browser = document.querySelectorAll(t".btn")(0)
```

An array, which WebIDL calls a `sequence` or a `FrozenArray`, has a `length`, and is indexed
by an `Int` or by an [ordinal](numbers.md#ordinals):

```scala fuel
typecheck
##
val tongues = window.navigator.languages
val count = tongues.length
val mother = tongues(Prim)
```

An array has no other members, and selecting one is a compile error. In a program which is
compiled to JavaScript, a whole array is read as a `List`, or as a `Sequence`, of whatever
its elements are read as: `tongues.call[List[Text]]()`.

An operation which WebIDL declares as a getter, a setter or a deleter, and gives a name, is
called by that name. `Storage` declares `getItem`, `setItem` and `removeItem` so:

```scala fuel
typecheck
##
val prompted = window.localStorage.getItem(t"cue")
```

### Values that cross the boundary

A Scala value is passed as an argument only where an `Interoperable` instance says which
foreign type it corresponds to:

```tabular
column  Scala type
column  WebIDL type
row  `Text`  `DOMString`, `USVString`, `ByteString`, `CSSOMString`
row  `Boolean`  `boolean`
row  `S8`  `byte`
row  `U8`  `octet`
row  `S16`  `short`
row  `U16`  `unsigned short`
row  `S32`, `Int`  `long`
row  `U32`  `unsigned long`
row  `S64`  `long long`
row  `U64`  `unsigned long long`
row  `F32`  `float`, `unrestricted float`
row  `F64`, `Double`  `double`, `unrestricted double`
row  `List[T]`  `sequence<T>`, `FrozenArray<T>`
row  `Optional[T]`  `T?`, with `Unset` as `null`
```

The numbers are [sized](numbers.md#numeric-types), so a parameter which is declared
`unsigned short` takes a `U16`. An `Int` is a `long`, and a `Double` is a `double`, so the
commonest numbers need no ceremony:

```scala fuel
typecheck
##
val scrolled = window.scrollTo(0, 480)
```

Each argument is checked against the declared type of its parameter, in the foreign type
system's own terms. A method which is overloaded, or which has optional parameters, takes as
many arguments as one of its declarations allows.

A value of another type is passed where it is known how the browser makes one from it. A
`Constructible` instance says that a foreign value of some type is constructed from a value
which already crosses the boundary, as a `Cue` here is given to the browser as an `Event`
of its name:

```scala fuel
typecheck
##
case class Cue(name: Text)

given cue: (Cue is Constructible in Browser of "Event" by Text) = Constructible(_.name)

val exit = window.dispatchEvent(Cue(t"exit"))
```

`dispatchEvent` wants an `Event`, so the cue is passed as `new Event('exit')`. The
construction is checked against the constructor which `Event` declares, like any other
call. Where a parameter wants the text itself, the cue is passed as that.

An [address](network-addresses.md) is `Constructible` already, as the browser's `URL`. The
browser's own methods take an address as a string, so a `Url` is passed as its text:

```scala fuel
typecheck
##
val macbeth: HttpUrl = url"https://globe.example/macbeth"
val play = window.fetch(macbeth)
```

### Serializing to JavaScript

A foreign value's `expr` is its expression, a `Foreign.Expression`, which is a small tree of
these nodes:

```tabular
column  Node
column  Stands for
column  Renders as
row  `Reference(name)`  a global  `document`
row  `Select(target, member, owner)`  a member of a value  `target.member`
row  `Apply(target, arguments)`  a call  `target(arguments)`
row  `Index(target, index)`  an index access  `target[index]`
row  `Literal(value)`  a constant  `'text'`, `42`
row  `Construct(name, arguments)`  a new value  `new Event('exit')`
row  `Record(names, values)`  a dictionary  `{'bubbles': true}`
```

`Javascript.serialize` writes the tree as JavaScript source text:

```scala fuel
run
##
Out.println(Javascript.serialize(marked.expr))
Out.println(Javascript.serialize(title.expr))
Out.println(Javascript.serialize(focused.expr))
Out.println(Javascript.serialize(scrolled.expr))
Out.println(Javascript.serialize(exit.expr))
```

String literals are written with single quotes, so the output nests cleanly inside the
double quotes of an HTML attribute. A backslash, a quote or a line break in the text is
escaped:

```scala fuel
run
##
Out.println(Javascript.serialize(window.alert(t"it's done").expr))
```

The expression itself is plain data, and can be inspected, or matched on. The first sample
above is an `Apply` of a `Select`, on another `Apply`, with two `Literal` arguments, and
[tests](testing.md) of generated scripts can assert on exactly that structure.

### Scripts in HTML attributes

An event-handler attribute of an HTML element, such as `onclick` or `onchange`, expects a
*script*. That is a distinct type of attribute, which ordinary text does not satisfy. A
foreign DOM expression does satisfy it, and is serialized to JavaScript when the page is
shown:

```scala
import htmlDoms.html4Transitional
import html4Transitional.*
```

```scala fuel
run
##
Out.println(Button(onclick = focused).show)
```

A string in the same position is rejected, which is the point of the distinction. The
JavaScript which reaches the page was constructed by navigating the DOM's own definitions,
and no unchecked text can take its place:

```scala fuel
compile
errors show
##
Button(onclick = t"document.getElementById('heading').focus()")
```

Only a foreign value from the `Browser` ecosystem is accepted. A foreign expression from
another ecosystem, such as a TypeScript declaration or a WebAssembly interface, has the same
shape, but no way to run in a page. It cannot be an event handler, however well typed it is.

### Whole scripts

An expression over the page is enough for an event handler. A page's own program, or the
service worker which keeps it running without a network, is more than an expression, and is
written as a quoted block of Scala. `Javascript.script` compiles the block to JavaScript
with [Scala.js](https://www.scala-js.org/), and links it with everything it uses, while the
code around it is compiled:

```scala fuel
parse
##
val census: Javascript = Javascript.script:
  '{
    val name: Text = t"Horatio"
    window.alert(t"$name has ${name.length} letters")
  }
```

The result is a `Javascript` value, whose `source` is the whole script as a constant of the
compiled program. Nothing is compiled or linked when the program runs, and a quote which
cannot be compiled or linked for the browser is a compile error where it is written.
`Javascript.module` is the same, for an ECMAScript module instead of a classic script.

A `Javascript` value has the media type `text/javascript`, so an
[HTTP server](http-server.md) can respond with one directly:

```scala fuel
parse
##
request.target match
  case t"/census.js" => Http.Response(Http.Ok)(census)
  case _             => Http.Response(Http.NotFound)(t"No such page")
```

The quote is compiled a second time, for another platform, and that limits what it may
mention:

- its own definitions;
- the definitions of a library which is itself compiled for Scala.js, as most of Soundness
  is;
- but not a value of the code around it, unless it is spliced, nor any definition of the
  module it is written in, which is not compiled for Scala.js before it.

Code which the page and the server share therefore belongs in a module of its own, which
both depend on.

The compiler must also be told where the Scala.js forms of the module's dependencies are.
The build passes them in a manifest file, named by a compiler option:

```
-Xmacro-settings:querencia.manifest=/path/to/manifest
```

Each line of the manifest is a key and a value, separated by a tab: a `classpath` line for
each entry of the Scala.js classpath, an `option` line for each compiler option which the
quote's inline expansions depend upon, and one `cache` line, a directory where linked
scripts are kept between compilations. The Scala.js linker must be on the compiler's
classpath too. Soundness's own build does all of this for a module which mixes in its
`Scripted` trait. Without the option, `Javascript.script` is a compile error which says so.

A value of the code around the quote is spliced into it with `Javascript.embed`. It is written
into the script when the script is made, not when it is compiled, so one compiled script serves
any number of values:

```scala fuel
parse
##
def hail(name: Text): Javascript = Javascript.script:
  '{window.alert(${Javascript.embed(name)})}
```

With `import embeddings.scriptEmbedding`, the splice may be written `$name`. The values are put
before the script as JSON, which the browser parses itself, so the script carries no JSON
parser. A value can be spliced if it has both an `Encodable in Js` and a `Decodable in Js`
instance: `Text`, `Boolean`, `Int`, `Double` and the sized integers up to 32 bits. Anything
else in a splice is a compile error. An import which a quote's code needs, such as
`strategies.throwUnsafely`, must be written inside the quote: the quote is compiled again
without the imports around it. A case class cannot be defined in a quote.

### Calling the browser from a script

In an event handler, a navigation is an expression which the page evaluates later. In a
script it is code, and it runs where it is written. A navigation which is a statement is
made for its effect. One which is bound to a name is made once, and the name stands for
what it yielded, to be navigated further or passed as an argument:

```scala fuel
parse
##
val entrance: Javascript = Javascript.script:
  '{
    val stage = document.getElementById(t"stage").or(document.createElement(t"div"))
    val line = document.createElement(t"p")
    line.setAttribute(t"lang", t"da")
    stage.appendChild(line)
    stage.narrow["HTMLElement"].title = t"Elsinore"
  }
```

The last line is an assignment to an attribute. It is checked as an argument is: `title`
must be an attribute of `HTMLElement`, it must not be `readonly`, and it must take a string.

`call` reads a navigation as a Scala value. The type is the one which is expected of it, or
is given to `call` itself, and it must be a type which can be read from what the navigation
yields:

```scala fuel
parse
##
val survey: Javascript = Javascript.script:
  '{
    val stage = document.getElementById(t"stage").or(document.createElement(t"div"))
    val name: Text = stage.tagName.call()
    val lit: Boolean = stage.hasAttribute(t"lang").call()
    if lit then window.alert(t"The stage is a $name")
  }
```

A value which may be absent is read as an `Optional`, of a foreign value or of a Scala one,
and from there it is an ordinary `Optional`:

```scala fuel
parse
##
val haunting: Javascript = Javascript.script:
  '{
    val ghost: Optional[Foreign of "Element" from Browser] =
      document.getElementById(t"ghost").call()

    if ghost.absent then window.alert(t"It is not here")
  }
```

### Functions and events

Where the browser expects a callback, such as an event listener, a Scala function is
passed. Its parameters are written with their foreign types, which are checked against what
the browser will call it with. A listener may declare a more particular kind of event than
`Event`, as a JavaScript listener may assume one:

```scala fuel
parse
##
val knocking: Javascript = Javascript.script:
  '{
    val door = document.getElementById(t"door").or(document.createElement(t"p"))

    door.addEventListener
      ( t"click",
        (event: Foreign of "MouseEvent" from Browser) =>
          val across: Int = event.clientX.call()
          if across > 100 then window.alert(t"Knock, knock")
          event.preventDefault() )
  }
```

The body of the function is part of the script, and navigations in it are made when the
browser calls it. A function may be assigned to an event-handler attribute, such as
`onclick`, in the same way. What a function yields is checked too: a function which the
browser expects a number from must yield one.

### Promises

Much of the browser answers later, with a `Promise`. A promise is a foreign value like any
other, of the type `Promise<Response>`, say, and it has three operations of its own:

```tabular
column  Operation
column  Gives
row  `map(function)`  a promise of what the function makes of the value, when it arrives
row  `recover(function)`  the same promise, or what the function makes of its failure
row  `await()`  the value itself, in a `promise` block
```

`map` is JavaScript's `then`. A function which yields a promise itself gives a promise of
that one's value, not a promise of a promise, and the same is so of `recover`, and of a
`promise` block whose last value is a promise:

```scala fuel
parse
##
val reading: Javascript = Javascript.script:
  '{
    window.fetch(t"/hamlet")
    . map((response: Foreign of "Response" from Browser) => response.text())
    . recover((error: Foreign of "any" from Browser) => t"The rest is silence")
    . map((words: Text) => window.alert(words))
  }
```

A `promise` block is JavaScript's `async` function, called at once. Inside it, `await()`
waits for a promise, and gives the value it settles as. The block is itself a promise of
its last value:

```scala fuel
parse
##
val waiting: Javascript = Javascript.script:
  '{
    promise:
      val response = window.fetch(t"/hamlet").await()
      val words: Text = response.text().await().call()
      window.alert(words)
  }
```

`await()` may be written only in a `promise` block, and not in a function inside one, which
runs at another time. A function which must wait has a `promise` block of its own.

Every `await()` in a block is waited for, in the order they are written, whatever is done
with its value. A promise which should be waited for only if a value is absent cannot
therefore be awaited in the argument of that value's `or`, or in the first argument of its
`lay`, and to do so is a compile error:

```scala fuel
parse
##
val hasty: Javascript = Javascript.worker:
  '{
    worker.addEventListener
      ( t"fetch",
        (event: Foreign of "FetchEvent" from Browser) =>
          event.respondWith:
            promise:
              val kept = worker.caches.`match`(event.request).await()
              kept.or(worker.fetch(event.request).await()) )
  }
```

The compiler says that such a promise *is waited for whether or not the value is absent*.
The promise itself is given instead. The block then settles as what that promise settles as,
and the promise is made only if it is needed.

### New values and dictionaries

A new foreign value is made by applying `Browser` to the name of its type, as JavaScript
applies `new`. The arguments are checked against the constructor which the type declares:

```scala fuel
parse
##
val address: Javascript = Javascript.script:
  '{
    val play = Browser.URL(t"/hamlet?act=3", t"https://globe.example")
    val host: Text = play.hostname.call()
    window.alert(host)
  }
```

A type with no constructor, such as `Document`, cannot be made. The members which belong to
a type itself, and not to its values, are members of the same name. `Browser.URL.canParse`
is JavaScript's `URL.canParse`.

Many methods take a *dictionary* of options, which JavaScript writes as an object literal.
It is written as a named tuple. Each name must be a member of the dictionary, each value
must be of the member's type, and a member which the dictionary requires must be there:

```scala fuel
parse
##
val exeunt: Javascript = Javascript.script:
  '{
    val exit = Browser.Event(t"exit", (bubbles = true, cancelable = false))
    document.dispatchEvent(exit)
    window.fetch(t"/hamlet", (method = t"POST", keepalive = true))
  }
```

### Service workers

A [service worker](https://en.wikipedia.org/wiki/Progressive_web_app#Service_workers) is a
script which the browser runs apart from any page, to answer the page's requests, with or
without a network. It has no `document` and no `window`. Its global is `worker`, which
JavaScript calls `self`, and its script is compiled with `Javascript.worker`:

```scala fuel
parse
##
val prompter: Javascript = Javascript.worker:
  '{
    worker.addEventListener
      ( t"fetch",
        (event: Foreign of "FetchEvent" from Browser) =>
          event.respondWith:
            promise:
              val kept = worker.caches.`match`(event.request).await()
              kept.or(worker.fetch(event.request)) )
  }
```

The worker answers each request from its cache, and asks the network only for what the
cache does not have. `match` gives a `Response` which may be absent, so the choice between
the two is an `or`. What it gives in place of an absent response is the promise which
`fetch` makes, and not that promise awaited, so the network is not asked when the cache has
an answer.

WebIDL says where each interface is exposed, and a script is checked against the place it
is compiled for. A mention of `document` in a `Javascript.worker` quote, or of `worker` in a
`Javascript.script` quote, is a compile error. A page registers its worker with
`window.navigator.serviceWorker.register`, giving the address which the worker's script is
served from.

### Progressive web applications

A [progressive web application](https://en.wikipedia.org/wiki/Progressive_web_app) is a
site which the browser can install, and which runs offline. The browser wants several
things of it beside its pages: a manifest which names it, icons, a service worker, and a
script which registers the worker. A `Pwa` value defines them all in one place:

```scala fuel
typecheck
##
def icon(size: Int): Raster in Png = Raster(size, size)((x, y) => Chroma(0x8b0000)).to[Png]

val globe: Pwa =
  Pwa
    ( name    = t"The Globe",
      short   = t"Globe",
      theme   = Chroma(0x8b0000),
      icons   = List(icon(192), icon(512)),
      offline = List(%.on[Www], (% / "hamlet").on[Www]),
      version = v"3.1.0" )
```

Each part has a type of its own. An icon is a [PNG image](images.md), a color is a
[color](colors.md), the version is a [semantic version](versioning.md), and each page to
keep for offline use is a [path](paths.md). Only the name is required. A browser offers to
install an application which has a square icon of 192 pixels and another of 512.

`serve` answers a request for any part of the application, and leaves every other request
to the handler it is given:

```scala fuel
parse
##
globe.serve:
  request.target match
    case t"/" => Http.Response(Http.Ok)(page)
    case _    => Http.Response(Http.NotFound)(t"No such page")
```

```tabular
column  Path
column  Serves
row  `/manifest.webmanifest`  the manifest, as `application/manifest+json`
row  `/worker.js`  the service worker
row  `/register.js`  the script which registers the worker
row  `/icon-192.png`  each icon, by its width
```

The worker is served from the root, because a worker controls only the pages beneath the
path it is loaded from. When it is installed, it stores the manifest, the icons and the
`offline` pages in a cache named for the application and its version. Each is stored on its
own, so one which cannot be fetched is reported on the worker's console, and the rest are
kept. A new version starts with a new cache, and deletes the caches of the versions before
it when its worker takes over.

Afterwards, the worker answers each `GET` request for the application's own origin by a
*strategy*, and leaves every other request to the browser:

```tabular
column  Strategy
column  Answers
column  Suits
row  `Pwa.Strategy.CacheFirst`  from the cache, or from the network if the cache has no answer  what does not change while its address does not
row  `Pwa.Strategy.NetworkFirst`  from the network, or from the cache if the network cannot be reached  a page, which is as new as it can be, and still there offline
row  `Pwa.Strategy.Refreshing`  from the cache at once, while the network's answer is fetched for the next time  what may be a little out of date
row  `Pwa.Strategy.NetworkOnly`  nothing: the request is left to the browser  what must never be kept
```

A successful answer from the network is kept in the cache, by every strategy but the last.
A page which is navigated to is answered by `pages`, which is `NetworkFirst` unless it is
given, and anything else by `assets`, which is `CacheFirst`. `strategies` names the paths
which differ: a strategy applies to its path and to everything beneath it, and the longest
path which matches is the one which decides:

```scala fuel
typecheck
##
val stage: Pwa =
  Pwa
    ( name       = t"The Globe",
      offline    = List(%.on[Www]),
      version    = v"3.2.0",
      assets     = Pwa.Strategy.Refreshing,
      strategies = List((% / "prompts").on[Www] -> Pwa.Strategy.NetworkOnly) )
```

A page joins the application by including `globe.head` in its own head: a link to the
manifest, and the registration script. The browser installs an application only from a
secure origin, which is HTTPS or `localhost`.

### Related

- [HTML](html.md#attributes) builds the elements which scripts are attached to.
- [Foreign interfaces](foreign-interop.md) describes the general mechanism, for other
  ecosystems.
- [Web automation](web-automation.md) drives a real browser from outside the page.
