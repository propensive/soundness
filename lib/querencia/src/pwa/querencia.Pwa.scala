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
//   stores the addresses in `offline`, and afterwards answers a request from that store,
//   or from the network if the store has no answer.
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
    version:     Semver                 = v"1.0.0" ):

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
    val parts: List[Path on Www] = Pwa.manifestPath :: icons.map(Pwa.iconPath(_))
    val all: List[Path on Www] = parts.fold(offline): (stock, path) => path :: stock
    val paths: Text = all.map(_.show).join(t"\n")

    Javascript.worker:
      ' {
          val store: Text = ${Javascript.embed(name)}
          val stock: Text = ${Javascript.embed(paths)}

          Browser.worker.addEventListener
            ( t"install",
              (event: Foreign of "ExtendableEvent" from Browser) =>
                event.waitUntil:
                  promise:
                    Browser.worker.caches.open(store).await().addAll(stock.cut(t"\n")).await()
                    Browser.worker.skipWaiting().await() )

          Browser.worker.addEventListener
            ( t"activate",
              (event: Foreign of "ExtendableEvent" from Browser) =>
                event.waitUntil(Browser.worker.clients.claim()) )

          Browser.worker.addEventListener
            ( t"fetch",
              (event: Foreign of "FetchEvent" from Browser) =>
                event.respondWith:
                  promise:
                    // The network is asked only where the store has no answer: what is given
                    // in its place is the promise, which this block's own promise settles as,
                    // and not what it settles as, which would be waited for either way.
                    val kept = Browser.worker.caches.`match`(event.request).await()
                    kept.or(Browser.worker.fetch(event.request)) )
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
