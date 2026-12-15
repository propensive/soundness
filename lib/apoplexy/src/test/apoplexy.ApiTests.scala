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
package apoplexy

import soundness.*

import strategies.throwUnsafely
import logging.silentLogging
import construables.{jsonConstruable, xmlConstruable, plainTextConstruable, pngConstruable, formConstruable}
import postables.{jsonPostable, xmlPostable}
import classloaders.threadContextClassloader
import internetAccess.online
import codepages.utf8Codepage
import charsets.utf8Charset
import textSanitizers.skipSanitizer
import formatting.compactJsonFormatting
import errorDiagnostics.stackTracesDiagnostics

case class Credentials(username: Text, password: Text)
case class NewPet(name: Text, tag: Optional[Text] = Unset)
case class Photo(url: Text, width: Optional[Int] = Unset, height: Optional[Int] = Unset)
case class Pet(id: Int, name: Text, tag: Optional[Text] = Unset) derives Discernible
case class Note(id: Int, text: Text) derives Discernible
case class NewNote(text: Text)
case class Item(id: Long, name: Text) derives Discernible
case class NewItem(name: Text)

// A test `Http.Backend` that captures the request it is given and replies with a
// canned response, so `.call` can be exercised without any network access.
class Recorder(canned: () => Http.Response) extends Http.Backend:
  // [test-harness] fake HTTP backend records requests in test
  @scala.caps.unsafe.untrackedCaptures
  var lastUrl:     Optional[Text]        = Unset
  // [test-harness]
  @scala.caps.unsafe.untrackedCaptures
  var lastMethod:  Optional[Http.Method] = Unset
  // [test-harness]
  @scala.caps.unsafe.untrackedCaptures
  var lastBody:    Optional[Array[Byte]^{}] = Unset
  // [test-harness]
  @scala.caps.unsafe.untrackedCaptures
  var lastHeaders: List[Http.Header]     = Nil

  def request
     ( url: Text, method: Http.Method, headers: List[Http.Header],
        body: Stream.Source[Data]^ )
     ( using Tactic[Connect.Error] )
  :   Http.Response =
    lastUrl = url
    lastMethod = method
    lastHeaders = headers
    val data = body().memoize
    lastBody = if data.nil then Unset else data
    canned()

object ApiTests extends Suite("openapi-client", m"Api client tests"):
  def run(): Unit =
    given XmlSchema = XmlSchema.Freeform

    val api = Api(cp"/openapi/local/petstore.json")

    val petJson  = t"""{"id": 42, "name": "Graymalkin", "tag": "cat"}"""
    val petsJson = t"""[{"id": 1, "name": "Tray"}, {"id": 2, "name": "Blanch"}]"""

    def ok(body: Text): Http.Response =
      Http.Response(Http.Ok, contentType = media"application/json")(body)

    suite(m"navigation refines the path type"):
      test(m"a literal segment refines Locus"):
        val pets: Api at "/pets" = api.pets
        pets.request.path
      . assert(_ == t"/pets")

      test(m"a positional arg fills the following path template"):
        val one: Api at "/pets/{petId}" = api.pets(42)
        one.request.substitutions
      . assert(_ == Map(t"petId" -> t"42"))

      test(m"nested templated navigation"):
        val photos: Api at "/pets/{petId}/photos" = api.pets(42).photos
        photos.request.path
      . assert(_ == t"/pets/{petId}/photos")

    suite(m"the apply shortcut invokes the sole non-DELETE method"):
      test(m"GET sole method with query params (the user's example shape)"):
        api.pets(42).photos(width = 10, height = 20).request
      . assert: request =>
          request.method == Http.Get && request.path == t"/pets/{petId}/photos"
          && request.substitutions == Map(t"petId" -> t"42")
          && request.query.values == List(t"width" -> t"10", t"height" -> t"20")

      test(m"POST sole method with a positional body"):
        api.login(Credentials(t"hamlet", t"pw")).request

      . assert: request =>
          request.method == Http.Post && request.path == t"/login"
          && request.body.ordinal != Api.Body.Empty.ordinal

      test(m"PUT sole method with a positional body (verb omitted)"):
        api.profile(NewPet(t"Crab")).request

      . assert: request =>
          request.method == Http.Put && request.path == t"/profile" &&
            request.body.ordinal != Api.Body.Empty.ordinal

      test(m"the verb is still explicitly usable on a sole-method endpoint"):
        api.profile.put(NewPet(t"Crab")).request.method
      . assert(_ == Http.Put)

      test(m"an optional query parameter may be omitted"):
        api.pets(42).photos(width = 10).request.query.values
      . assert(_ == List(t"width" -> t"10"))

    suite(m"explicit terminals for multi-method endpoints"):
      test(m"GET /pets via explicit .get with a query parameter"):
        api.pets.get(limit = 10).request
      . assert: request =>
          request.method == Http.Get && request.query.values == List(t"limit" -> t"10")

      test(m"POST /pets via explicit .post with a body"):
        api.pets.post(NewPet(t"Graymalkin", tag = t"cat")).request
      . assert: request =>
          request.method == Http.Post && request.body.ordinal != Api.Body.Empty.ordinal

      test(m"GET /pets/{petId} via explicit .get with no arguments"):
        api.pets(42).get.request
      . assert(request => request.method == Http.Get && request.path == t"/pets/{petId}")

      test(m"PUT /pets/{petId} via explicit .put with a body"):
        api.pets(42).put(NewPet(t"Crab")).request.method
      . assert(_ == Http.Put)

    suite(m"delete is always explicit"):
      test(m"DELETE /pets/{petId}"):
        api.pets(42).delete.request.method
      . assert(_ == Http.Delete)

      test(m"a DELETE-only endpoint with a path parameter"):
        api.sessions(t"abc").delete.request

      . assert: request =>
          request.method == Http.Delete && request.substitutions == Map(t"token" -> t"abc")

      test(m"a DELETE-only endpoint reached by a bare segment"):
        api.logout.delete.request.method
      . assert(_ == Http.Delete)

    suite(m"compile-time safety"):
      test(m"a nonexistent first segment is rejected"):
        demilitarize(api.unicorns).nil
      . assert(_ == false)

      test(m"an undeclared path is rejected"):
        demilitarize(api.pets(42).toys).nil
      . assert(_ == false)

      test(m"a path parameter of the wrong type is rejected"):
        demilitarize(api.pets(t"notAnInt")).nil
      . assert(_ == false)

      test(m"the apply shortcut is rejected on a multi-method endpoint"):
        demilitarize(api.pets(limit = 10)).nil
      . assert(_ == false)

      test(m"the apply shortcut cannot invoke a DELETE-only endpoint"):
        demilitarize(api.logout()).nil
      . assert(_ == false)

      test(m"a query parameter of the wrong type is rejected"):
        demilitarize(api.pets(42).photos(width = t"big")).nil
      . assert(_ == false)

      test(m"omitting a required query parameter is rejected"):
        demilitarize(api.pets(42).photos(height = 20)).nil
      . assert(_ == false)

    suite(m"sending and decoding responses"):
      test(m".call[Pet]() decodes a single pet"):
        given Http.Backend = Recorder(() => ok(petJson))
        api.pets(42).get.call[Pet]()
      . assert(_ == Pet(42, t"Graymalkin", t"cat"))

      test(m".call[List[Pet]]() decodes a list of pets"):
        given Http.Backend = Recorder(() => ok(petsJson))
        api.pets.get(limit = 10).call[List[Pet]]()
      . assert(_ == List(Pet(1, t"Tray"), Pet(2, t"Blanch")))

      test(m".call[Json]() returns the raw body"):
        given Http.Backend = Recorder(() => ok(petJson))
        api.pets(42).get.call[Json]()
      . assert(_.as[Pet] == Pet(42, t"Graymalkin", t"cat"))

      test(m".call[Http.Response]() returns the raw response"):
        given Http.Backend = Recorder(() => ok(petJson))
        api.pets(42).get.call[Http.Response]().status
      . assert(_ == Http.Ok)

      test(m".call[Unit]() on a DELETE checks success and discards the body"):
        given Http.Backend = Recorder(() => Http.Response(Http.NoContent)())
        api.sessions(t"abc").delete.call[Unit]()
      . assert(_ == ())

      test(m"a bare .call() defaults to Unit"):
        val recorder = Recorder(() => Http.Response(Http.NoContent)())
        given Http.Backend = recorder
        api.logout.delete.call()
        recorder.lastMethod
      . assert(_ == Http.Delete)

      test(m"the request URL and method are sent as navigated"):
        val recorder = Recorder(() => ok(petJson))
        given Http.Backend = recorder
        api.pets(42).get.call[Pet]()
        (recorder.lastUrl, recorder.lastMethod)
      . assert(_ == (t"https://api.example.com/v1/pets/42", Http.Get))

      test(m"a POST sends its body"):
        val recorder = Recorder(() => ok(petJson))
        given Http.Backend = recorder
        api.pets.post(NewPet(t"Graymalkin", tag = t"cat")).call[Pet]()
        (recorder.lastMethod, recorder.lastBody.present)
      . assert(_ == (Http.Post, true))

      test(m"a status the spec does not declare raises Api.Violation"):
        given Http.Backend = Recorder(() => Http.Response(Http.NotFound)(t"gone"))
        capture[Api.Violation](api.pets(42).get.call[Pet]()).status
      . assert(_ == Http.NotFound)

      test(m"a type that does not conform to the schema is rejected"):
        demilitarize:
          given Http.Backend = Recorder(() => ok(petJson))
          api.pets(42).get.call[Photo]()
        . nil
      . assert(_ == false)

    // The refstore spec requires `queryKey` (an API key in the query) for every operation but
    // `GET /items`, and `cookieKey` for `/items/{itemId}/notes`
    given queryKey: ("queryKey" is Credential to Text) = Credential(t"q-1")
    given cookieKey: ("cookieKey" is Credential to Text) = Credential(t"s-1")

    suite(m"references, path-level parameters, headers and servers"):
      val refs = Api(cp"/openapi/local/refstore.json", base = url"https://ref.example.com")
      val itemJson = t"""{"id": 7, "name": "spoon"}"""

      test(m"a relative server URL, with its variable at its default, extends the base"):
        refs.request.base.show
      . assert(_ == t"https://ref.example.com/v2")

      test(m"a path-level int64 parameter accepts a Long"):
        refs.items(7L).request.substitutions
      . assert(_ == Map(t"itemId" -> t"7"))

      test(m"a path-level int64 parameter accepts an Int"):
        refs.items(7).request.substitutions
      . assert(_ == Map(t"itemId" -> t"7"))

      test(m"a referenced query parameter is recognised"):
        refs.items.get(limit = 5, `X-Request-Id` = t"r1").request.query.values
      . assert(_ == List(t"limit" -> t"5"))

      test(m"a path-level header parameter is sent as a header"):
        refs.items.get(`X-Request-Id` = t"r1").request.headers
      . assert(_ == List(Http.Header(t"X-Request-Id", t"r1")))

      test(m"omitting a required header parameter is rejected"):
        demilitarize(refs.items.get(limit = 5)).nil
      . assert(_ == false)

      test(m"HEAD is a verb"):
        refs.items.head(`X-Request-Id` = t"r1").request.method
      . assert(_ == Http.Head)

      test(m"a referenced response schema types the call"):
        given Http.Backend = Recorder(() => ok(itemJson))
        refs.items(7).get.call[Item]()
      . assert(_ == Item(7L, t"spoon"))

      test(m"a referenced request body is accepted, and 201 is preferred to 202"):
        val recorder = Recorder(() => Http.Response(Http.Created, contentType = media"application/json")(itemJson))
        given Http.Backend = recorder
        refs.items.post(NewItem(t"spoon"), `X-Request-Id` = t"r1").call[Item]()
        recorder.lastHeaders.filter(_.key.lower == t"x-request-id").map(_.value)
      . assert(_ == List(t"r1"))

      test(m"a type that does not conform to a referenced schema is rejected"):
        demilitarize:
          given Http.Backend = Recorder(() => ok(itemJson))
          refs.items(7).get.call[Note]()
        . nil
      . assert(_ == false)

    suite(m"media types construe their carriers"):
      val refs = Api(cp"/openapi/local/refstore.json", base = url"https://ref.example.com")
      val itemJson = t"""{"id": 7, "name": "spoon"}"""

      val problemJson = t"""{"message": "no spoon"}"""

      def problem(status: Http.Status): Http.Response =
        Http.Response(status, contentType = media"application/json")(problemJson)

      test(m"a declared 404 raises Api.NotFound, its payload a record of the error schema"):
        given Http.Backend = Recorder(() => problem(Http.NotFound))

        refs.items(7).get.attempt[Item]() match
          case Attempt.Failure(Api.NotFound(problem)) => problem.message
          case _                                      => t"?"
      . assert(_ == t"no spoon")

      test(m"a status the default response covers raises Api.OtherError with the status"):
        given Http.Backend = Recorder(() => problem(Http.InternalServerError))

        refs.items(7).get.attempt[Item]() match
          case Attempt.Failure(Api.OtherError(status, problem)) => (status, problem.message)
          case _                                                => (Http.Ok, t"?")
      . assert(_ == (Http.InternalServerError, t"no spoon"))

      test(m"the declared errors are matched exhaustively as a union"):
        given Http.Backend = Recorder(() => problem(Http.NotFound))
        val outcome = refs.items(7).get.attempt[Item]()

        outcome.recover:
          case Api.NotFound(problem)      => Item(0L, problem.message)
          case Api.OtherError(_, problem) => Item(1L, problem.message)
      . assert(_ == Item(0L, t"no spoon"))

      test(m"an operation declaring no errors raises only Api.Violation"):
        given Http.Backend = Recorder(() => Http.Response(Http.Conflict)(t"busy"))
        capture[Api.Violation](refs.items(7).label.get.call()).status
      . assert(_ == Http.Conflict)

      test(m"a case for an undeclared error does not compile"):
        demilitarize:
          given Http.Backend = Recorder(() => problem(Http.NotFound))

          refs.items(7).get.attempt[Item]() match
            case Attempt.Failure(Api.Conflict(problem)) => t"?"
            case _                                      => t"?"
        . nil
      . assert(_ == false)

      test(m"a path substitution is percent-encoded"):
        val recorder = Recorder(() => Http.Response(Http.Ok, contentType = media"text/plain")(t"x"))
        given Http.Backend = recorder
        refs.items(7).label.get.call()
        recorder.lastUrl
      . assert(_ == t"https://ref.example.com/v2/items/7/label?token=q-1")

      test(m"a bare call() on a JSON endpoint yields the Json"):
        given Http.Backend = Recorder(() => ok(itemJson))
        refs.items(7).get.call().as[Item]
      . assert(_ == Item(7L, t"spoon"))

      test(m"a text/plain response is construed as Text"):
        val recorder = Recorder(() => Http.Response(Http.Ok, contentType = media"text/plain")(t"Spoon"))
        given Http.Backend = recorder
        val label: Text = refs.items(7).label.get.call()
        (label, recorder.lastHeaders.filter(_.key == t"accept").map(_.value))
      . assert(_ == (t"Spoon", List(t"text/plain")))

      test(m"an image/png response is construed as a Raster in Png"):
        val png = cp"/openapi/local/pixel.png".read[Data]
        given Http.Backend = Recorder(() => Http.Response(Http.Ok, contentType = media"image/png")(png))
        val icon: Raster in Png = refs.items(7).icon.get.call()
        icon.width
      . assert(_ == 1)

      test(m"a response nothing construes is the raw Http.Response"):
        given Http.Backend = Recorder(() => Http.Response(Http.Ok)(t"a: 1"))
        val raw: Http.Response = refs.items(7).notes.get.call()
        raw.status
      . assert(_ == Http.Ok)

      test(m"a form-encoded request body takes a Query"):
        val recorder = Recorder(() => ok(t"[]"))
        given Http.Backend = recorder
        refs.lookup(Query(List(t"q" -> t"spoon"))).call[List[Item]]()
        (recorder.lastHeaders.filter(_.key == t"content-type").map(_.value), recorder.lastBody.present)
      . assert(_ == (List(t"application/x-www-form-urlencoded"), true))

      test(m"record() reads a JSON object response as a schema-typed record"):
        given Http.Backend = Recorder(() => ok(petJson))
        val pet = api.pets(42).get.record()
        (pet.id, pet.name, pet.tag)
      . assert(_ == (42, t"Graymalkin", t"cat"))

      test(m"record() reads an array response as a list of records"):
        given Http.Backend = Recorder(() => ok(petsJson))
        api.pets.get(limit = 10).record().map(_.name)
      . assert(_ == List(t"Tray", t"Blanch"))

      test(m"record() reads an int64 property as a Long"):
        given Http.Backend = Recorder(() => ok(itemJson))
        val id: Long = refs.items(7).get.record().id
        id
      . assert(_ == 7L)

      test(m"tuple() reads the response as a named tuple"):
        given Http.Backend = Recorder(() => ok(petJson))
        api.pets(42).get.tuple().name
      . assert(_ == t"Graymalkin")

      test(m"record() is refused for a response that is not JSON"):
        demilitarize:
          given Http.Backend = Recorder(() => Http.Response(Http.Ok)(t"Spoon"))
          refs.items(7).label.get.record()
        . nil
      . assert(_ == false)

    suite(m"security schemes"):
      val refs = Api(cp"/openapi/local/refstore.json", base = url"https://ref.example.com")

      test(m"an API key in the query is sent as a query parameter"):
        refs.items(7).get.request.query.values
      . assert(_ == List(t"token" -> t"q-1"))

      test(m"an operation whose security is empty needs no credential"):
        refs.items.get(`X-Request-Id` = t"r1").request.query.values
      . assert(_ == List())

      test(m"an API key in a cookie is sent in the cookie header"):
        val recorder = Recorder(() => Http.Response(Http.Ok)(t"a: 1"))
        given Http.Backend = recorder
        refs.items(7).notes.get.call()
        recorder.lastHeaders.filter(_.key == t"cookie").map(_.value)
      . assert(_ == List(t"session=s-1"))

    suite(m"construables"):
      test(m"a JSON endpoint cannot be read as a Raster"):
        demilitarize:
          given Http.Backend = Recorder(() => ok(itemJson))
          val icon: Raster in Png = refs.items(7).get.call()
        . nil
      . assert(_ == false)

    suite(m"the spec decides the wire format (Api over Json / over Xml)"):
      val xmlApi = Api(cp"/openapi/local/xmlstore.json")
      val noteXml = t"<Note><id>1</id><text>hello</text></Note>"

      def okXml(body: Text): Http.Response =
        Http.Response(Http.Ok, contentType = media"application/xml")(body)

      test(m"a uniform JSON spec is tracked as `Api over Json`"):
        val typed: Api over Json = api
        typed.request.path
      . assert(_ == t"/")

      test(m"a uniform XML spec is tracked as `Api over Xml`"):
        val typed: Api over Xml = xmlApi
        typed.request.path
      . assert(_ == t"/")

      test(m"an XML endpoint's response is `Api.Response over Xml`"):
        given Http.Backend = Recorder(() => okXml(noteXml))
        val typed: Api.Response over Xml = xmlApi.notes(1).get
        typed.request.method
      . assert(_ == Http.Get)

      test(m".call[Note]() decodes an XML response body"):
        given Http.Backend = Recorder(() => okXml(noteXml))
        xmlApi.notes(1).get.call[Note]()
      . assert(_ == Note(1, t"hello"))

      test(m"an XML GET sends `Accept: application/xml`"):
        val recorder = Recorder(() => okXml(noteXml))
        given Http.Backend = recorder
        xmlApi.notes(1).get.call[Note]()
        recorder.lastHeaders.filter(_.key == t"accept").map(_.value)
      . assert(_ == List(t"application/xml"))

      test(m"the request body is encoded as XML"):
        xmlApi.notes.post(NewNote(t"hi")).request.body match
          case Api.Body.Content(media, _) => media == media"application/xml"
          case _                          => false
      . assert(_ == true)

      test(m"an XML POST sends an XML body and content-type"):
        val recorder = Recorder(() => Http.Response(Http.Created, contentType = media"application/xml")(noteXml))
        given Http.Backend = recorder
        xmlApi.notes.post(NewNote(t"hi")).call[Note]()
        (recorder.lastHeaders.filter(_.key == t"content-type").map(_.value), recorder.lastBody.present)
      . assert(_ == (List(t"application/xml"), true))
