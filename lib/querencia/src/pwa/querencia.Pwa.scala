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

import adversaria.*
import anticipation.*
import denominative.*
import gesticulate.*
import gossamer.*
import hallucination.*
import honeycomb.*
import jacinta.*
import prepositional.*
import revolution.*
import rudiments.*
import serpentine.*
import spectacular.*
import telekinesis.*
import urticose.*
import vacuous.*
import xenophile.*

import Browser.{promise, window}

// A progressive web application: everything the browser needs beside the application's own
// pages to install it and to run it offline, defined in one place and served from one method.
//
// - The manifest, which names the application and its icons, at `/manifest.webmanifest`.
// - Each icon, a PNG image, at `/icon-<width>.png`: a browser offers to install an
//   application which has a square one of 192 pixels and one of 512.
// - The service worker, at `/worker.js`: it is served from the root because a worker
//   controls only the pages beneath the path it is loaded from. When it is installed it
//   stores the addresses in `offline`, each on its own, so that one which cannot be fetched
//   is reported and the rest are kept; when it takes over, it deletes the stores of the
//   application's earlier versions. Afterwards it answers each `GET` request for the
//   application's own origin by the `Pwa.Strategy` of its path: `pages` for a page which is
//   navigated to, `assets` for anything else, unless `strategies` names the path, or one it
//   is beneath. Any other request is left to the browser.
// - The script which registers the worker, at `/register.js`.
//
// A page joins the application by including `head` in its own head. The browser installs an
// application only from a secure origin: HTTPS, or `localhost`.
object Pwa:
  object Display:
    given showable: Display is Showable =
      case Fullscreen => t"fullscreen"
      case Standalone => t"standalone"
      case MinimalUi  => t"minimal-ui"
      case Browser    => t"browser"

  // How much of the browser's own interface is shown around the application.
  enum Display:
    case Fullscreen, Standalone, MinimalUi, Browser

  object Strategy:
    given showable: Strategy is Showable =
      case CacheFirst   => t"cache-first"
      case NetworkFirst => t"network-first"
      case Refreshing   => t"refreshing"
      case NetworkOnly  => t"network-only"

  // How the worker answers a request.
  //
  // - `CacheFirst`: from the store, if it is there; otherwise from the network, and what the
  //   network answers is kept. It suits what does not change while its address does not.
  // - `NetworkFirst`: from the network, and the answer is kept; from the store if the network
  //   cannot be reached. It suits a page, which is then as new as it can be, and still there
  //   offline.
  // - `Refreshing`: from the store at once, if it is there, while the network's answer is
  //   fetched and kept for the next time; from the network if the store has nothing.
  // - `NetworkOnly`: the worker leaves the request to the browser, and keeps nothing.
  //
  // Only an answer which is a success is kept.
  enum Strategy:
    case CacheFirst, NetworkFirst, Refreshing, NetworkOnly

  val manifestPath: Path on Www = (% / "manifest.webmanifest").on[Www]
  val workerPath: Path on Www = (% / "worker.js").on[Www]
  val registrationPath: Path on Www = (% / "register.js").on[Www]

  // Where an icon is served from: icons are told apart by their width.
  def iconPath(icon: Raster in Png): Path on Www = (% / t"icon-${icon.width}.png").on[Www]

  // A color as the manifest writes it: `#8b0000`.
  private def hex(color: Chroma): Text =
    val chromatic: Chroma is Chromatic = summon[Chroma is Chromatic]
    val red: Int = chromatic.red(color) << 16
    val packed: Int = red | chromatic.green(color) << 8 | chromatic.blue(color)
    t"#${Integer.toHexString(0x1000000 | packed).nn.substring(1).nn}"

  private case class Image(src: Text, sizes: Text, @name[Json](t"type") kind: Text)

  private case class Manifest
    ( name:        Text,
      @name[Json](t"short_name") short: Optional[Text],
      description: Optional[Text],
      @name[Json](t"start_url") start: Text,
      display:     Text,
      @name[Json](t"theme_color") theme: Optional[Text],
      @name[Json](t"background_color") background: Optional[Text],
      icons:       List[Image] )

case class Pwa
  ( name:        Text,
    short:       Optional[Text]         = Unset,
    description: Optional[Text]         = Unset,
    start:       Path on Www            = %.on[Www],
    display:     Pwa.Display            = Pwa.Display.Standalone,
    theme:       Optional[Chroma]       = Unset,
    background:  Optional[Chroma]       = Unset,
    icons:       List[Raster in Png]    = Nil,
    offline:     List[Path on Www]      = List(%.on[Www]),
    version:     Semver                 = v"1.0.0",
    pages:       Pwa.Strategy           = Pwa.Strategy.NetworkFirst,
    assets:      Pwa.Strategy           = Pwa.Strategy.CacheFirst,
    strategies:  List[(Path on Www, Pwa.Strategy)] = Nil ):

  // The manifest, as the JSON the browser reads.
  def manifest: Json =
    def image(icon: Raster in Png): Pwa.Image =
      Pwa.Image(Pwa.iconPath(icon).show, t"${icon.width}x${icon.height}", t"image/png")

    Pwa.Manifest
      ( name,
        short,
        description,
        start.show,
        display.show,
        theme.let(Pwa.hex(_)),
        background.let(Pwa.hex(_)),
        icons.map(image(_)) )

    . in[Json]

  // The store the worker keeps: a new version of the application has a new one.
  private def store: Text = t"$name-${version.show}"

  // The script a page runs to register the worker.
  def registration: Javascript =
    val path: Text = Pwa.workerPath.show

    Javascript.script:
      '{window.navigator.serviceWorker.register(${Javascript.embed(path)})}

  // The service worker.
  def worker: Javascript =
    val name: Text = store
    val prefix: Text = t"${this.name}-"
    val parts: List[Path on Www] = Pwa.manifestPath :: icons.map(Pwa.iconPath(_))
    val all: List[Path on Www] = parts.fold(offline): (stock, path) => path :: stock
    val paths: Text = all.map(_.show).join(t"\n")
    val page: Text = pages.show
    val asset: Text = assets.show

    // Each path which has a strategy of its own, as `<strategy> <path>`.
    val rules: Text =
      strategies.map { (path, strategy) => t"${strategy.show} ${path.show}" }.join(t"\n")

    Javascript.worker:
      ' {
          val store: Text = ${Javascript.embed(name)}
          val family: Text = ${Javascript.embed(prefix)}
          val stock: Text = ${Javascript.embed(paths)}
          val pages: Text = ${Javascript.embed(page)}
          val assets: Text = ${Javascript.embed(asset)}
          val chosen: Text = ${Javascript.embed(rules)}

          // The strategy of a path: that of the rule whose path it is, or is beneath, and of
          // the longest such path if there are several; or else the one for a page which is
          // navigated to, or for anything else.
          def strategy(path: Text, navigation: Boolean): Text =
            def recur(rules: List[Text], best: Text, reach: Int): Text = rules match
              case rule :: rest => rule.cut(t" ") match
                case kind :: under :: _ =>
                  val applies: Boolean =
                    path == under || under == t"/" || path.starts(t"$under/")

                  if applies && under.length > reach then recur(rest, kind, under.length)
                  else recur(rest, best, reach)

                case _ =>
                  recur(rest, best, reach)

              case _ =>
                best

            recur(chosen.cut(t"\n"), if navigation then pages else assets, 0)

          // A store of an earlier version of this application: its name is the application's,
          // and then a version, which begins with a figure. A store whose name only begins as
          // the application's does, as that of an application called `Globe-Theatre` does for
          // one called `Globe`, is another's, and is left alone.
          def stale(name: Text): Boolean =
            name != store && name.starts(family) && name.length > family.length && {
              val first: Int = name.s.codePointAt(family.length)
              first >= '0' && first <= '9'
            }

          Browser.worker.addEventListener
            ( t"install",
              (event: Foreign of "ExtendableEvent" from Browser) =>
                event.waitUntil:
                  promise:
                    val cache = Browser.worker.caches.open(store).await()
                    var pending: List[Text] = stock.cut(t"\n")

                    // Each address is kept on its own, and waited for, so that one which cannot
                    // be fetched is reported, and does not stop the rest, as it would if they
                    // were added together. A promise can be waited for only in this block, and
                    // not in a function within it, so the list is gone through with a loop,
                    // which ends when none is left.
                    while !pending.nil do
                      pending match
                        case path :: rest =>
                          pending = rest

                          try cache.add(path).await()
                          catch case error: Throwable =>
                            java.lang.System.err.nn.println:
                              t"$store: $path could not be kept for use offline".s

                        case _ =>
                          ()

                    Browser.worker.skipWaiting().await() )

          Browser.worker.addEventListener
            ( t"activate",
              (event: Foreign of "ExtendableEvent" from Browser) =>
                event.waitUntil:
                  promise:
                    val names: List[Text] = Browser.worker.caches.keys().await().call()
                    var pending: List[Text] = names.filter(stale(_))

                    // As above: each deletion is waited for, and the loop ends when none is
                    // left.
                    while !pending.nil do
                      pending match
                        case name :: rest =>
                          pending = rest
                          Browser.worker.caches.delete(name).await()

                        case _ =>
                          ()

                    Browser.worker.clients.claim().await() )

          Browser.worker.addEventListener
            ( t"fetch",
              (event: Foreign of "FetchEvent" from Browser) =>
                val method: Text = event.request.method.call()
                val address = Browser.URL(event.request.url.call[Text]())
                val origin: Text = address.origin.call()
                val home: Text = Browser.worker.location.origin.call()
                val navigation: Boolean = event.request.mode.call[Text]() == t"navigate"

                val kind: Text =
                  if method != t"GET" || origin != home then t"network-only"
                  else strategy(address.pathname.call[Text](), navigation)

                // A request which is not answered here is answered by the browser, from the
                // network, as though there were no worker.
                if kind != t"network-only" then event.respondWith:
                  promise:
                    val cache = Browser.worker.caches.open(store).await()

                    val kept: Optional[Foreign of "Response" from Browser] =
                      if kind == t"network-first" then Unset
                      else cache.`match`(event.request).await().call()

                    // What is kept is given at once, and what the network has now is fetched
                    // and kept for the next time; the worker is kept alive until it is.
                    if kind == t"refreshing" && kept.present then event.waitUntil:
                      promise:
                        try
                          val fresh: Foreign of "Response" from Browser =
                            Browser.worker.fetch(event.request).await().call()

                          if fresh.ok.call[Boolean]()
                          then cache.put(event.request, fresh.clone()).await()
                        catch case error: Throwable => ()

                    // The network is asked only where the store has no answer, or was not
                    // asked for one. A success is kept; where the network cannot be reached,
                    // the store is what is left, and if it has nothing, the request fails as
                    // it would have.
                    kept.or:
                      try
                        val fresh: Foreign of "Response" from Browser =
                          Browser.worker.fetch(event.request).await().call()

                        if fresh.ok.call[Boolean]()
                        then cache.put(event.request, fresh.clone()).await()

                        fresh
                      catch case error: Throwable =>
                        val last: Optional[Foreign of "Response" from Browser] =
                          cache.`match`(event.request).await().call()

                        last.or(throw error) )
        }

  // What a page includes in its head to be part of the application.
  def head(using dom: Whatwg): List[Html of "link" | "script"] =
    import dom.*
    import honeycomb.attributives.textAttributive

    List
      ( Link(rel = t"manifest", href = Pwa.manifestPath.show),
        Script(src = Pwa.registrationPath.show) )

  // Answers a request for a part of the application, and leaves any other to `otherwise`.
  def serve(otherwise: => Http.Response)(using request: Http.Request): Http.Response =
    import hieroglyph.codepages.utf8Codepage
    import jacinta.formatting.compactJsonFormatting

    val target: Path on Www = request.path

    if target == Pwa.manifestPath then
      Http.Response(Http.Ok, contentType = media"application/manifest+json")(manifest.show)
    else if target == Pwa.workerPath then
      Http.Response(Http.Ok)(worker)
    else if target == Pwa.registrationPath then
      Http.Response(Http.Ok)(registration)
    else
      icons.filter(Pwa.iconPath(_) == target) match
        case icon :: _ => Http.Response(Http.Ok)(icon)
        case _         => otherwise
