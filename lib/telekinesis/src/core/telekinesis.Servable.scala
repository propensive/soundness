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
package telekinesis

import scala.compiletime

import anticipation.*
import contingency.*
import fulminate.*
import gesticulate.*
import gossamer.*
import prepositional.*
import spectacular.*
import turbulence.*
import vacuous.*
import zephyrine.*

object Servable:
  def apply[response](mediaType: response => MediaType)(lambda: response => Http.Body)
  :   ((response is Servable)^{mediaType, lambda}) =

    response =>

      val headers = List(Http.Header(t"content-type", mediaType(response).show))
      Http.Ok(headers, lambda(response))

  // For a media type that does not depend on the value: the `content-type` header is
  // rendered once here, not per response.
  def apply[response](mediaType: MediaType)(lambda: response => Http.Body)
  :   ((response is Servable)^{lambda}) =

    val headers = List(Http.Header(t"content-type", mediaType.show))
    response => Http.Ok(headers, lambda(response))


  given content: Content is Servable:
    def serve(content: Content): Http.Response =
      val headers = List(Http.Header(t"content-type", content.media.show))

      val spring: Stream.Source[Data] = new Stream.Source[Data]:
        def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
          Stream(content.stream)

      Http.Ok(headers, Http.Body.Flowing(spring))

  given bytes: [response: Abstractable across HttpStreams to HttpStreams.Content]
  =>  response is Servable =

    // The content's media type is the `Abstractable` instance's to state; one that is not a
    // media type is that instance's defect.
    def mediaType(value: response): MediaType =
      safely(Media.parse(response.generic(value)(0)))
      . or(panic(m"the content's media type ${response.generic(value)(0)} is malformed"))

    Servable[response](mediaType): value =>
      Http.Body.Flowing:
        new Stream.Source[Data]:
          def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
            response.generic(value)(1).stream

  given data: Data is Servable =
    Servable[Data](media"application/octet-stream")(Http.Body.Fixed(_))

  // A `Sized` block is served as the plain one (see `Postable.sizedData`).
  given sizedData: [length <: Int] => (Data & Sized[length]) is Servable =
    Servable[Data & Sized[length]](media"application/octet-stream")(Http.Body.Fixed(_))

  // `Text` is served as the generic `media` instance below would serve it, but with its
  // constant `content-type` header rendered once, here — outside the given, whose body is
  // evaluated at every summons because of its context parameter. More specific than
  // `media`, so it is the instance chosen for `Text`.
  private val textHeaders: List[Http.Header] =
    List(Http.Header(t"content-type", media"text/plain".show))

  given text: (encoder: hieroglyph.Codepage) => Text is Servable =
    text => Http.Ok(textHeaders, Http.Body.Fixed(text.in[Data]))

  inline given media: [media: Media] => media is Servable = compiletime.summonFrom:
    case encodable: (`media` is Encodable in Data) =>
      value =>
        val headers = List(Http.Header(t"content-type", media.mediaType(value).show))
        Http.Ok(headers, Http.Body.Fixed(encodable.encode(value)))

    case streamable: (`media` is Streamable by Data over Credit) =>
      value =>
        val headers = List(Http.Header(t"content-type", media.mediaType(value).show))

        val spring: Stream.Source[Data]^ = new Stream.Source[Data]:
          def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
            streamable.stream(value)

        Http.Ok(headers, Http.Body.Flowing(spring))

    case streamable: (`media` is Streamable by Text over Credit) =>
      val encoder0: hieroglyph.Codepage = compiletime.summonInline[hieroglyph.Codepage]
      val buffering0: zephyrine.Buffering = compiletime.summonInline[zephyrine.Buffering]

      value =>
        val headers = List(Http.Header(t"content-type", media.mediaType(value).show))
        given buffering: zephyrine.Buffering = buffering0

        val spring: Stream.Source[Data]^ = new Stream.Source[Data]:
          def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
            Universal.cast[(Stream[Data] over Credit)^](streamable.stream(value).via(encoder0))

        Http.Ok(headers, Http.Body.Flowing(spring))

trait Servable extends Typeclass:
  def serve(content: Self): Http.Response

  def contramap[self2](lambda: self2 => Self): (self2 is Servable)^{this, lambda} =
    content => serve(lambda(content))
