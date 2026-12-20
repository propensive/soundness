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

import scala.collection.immutable.Seq
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gesticulate.*
import gigantism.*
import gossamer.*
import hellenism.*
import jacinta.*
import legerdemain.*
import orthodoxy.*
import polyvinyl.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import telekinesis.*
import turbulence.*
import urticose.*
import vacuous.*

import murmuration.to
import polyvinyl.Specification.{Member, Multiplicity}
import rudiments.sortingAlgorithms.timsort
import zephyrine.Parse

object Apoplexy:
  // --- compile-time spec access -------------------------------------------

  // A spec is read outside the cache's block, so two threads may both read one which is new.
  private val specs: Registry.Shared[Text, OpenApi] = Registry.Shared()

  private def resource(using Quotes)(source: Text): Text =
    val stream = Optional(runtimeClass(this).getResourceAsStream(source.s)).or:
      halt(m"could not read the OpenAPI spec at $source on the classpath")

    scala.io.Source.fromInputStream(stream).mkString.tt

  // The caches are keyed by the resource's content as well as its name, so that a spec edited
  // between two compilations in the same compiler process is read afresh.
  private def key(source: Text, content: Text): Text = t"$source#${Universal.hash(content)}"

  private def spec(using Quotes)(source: Text): OpenApi =
    val content = resource(source)

    val name = key(source, content)

    specs(_.at(name)).or:
      val doc =
        safely(content.read[OpenApi]).or:
          halt(m"the OpenAPI spec at $source is not valid")

      specs(_(name) = doc)
      doc

  // --- refinement-type helpers (mirroring xenophile) ----------------------

  private def refinements(using Quotes)(tpe: Type)
  :   scala.collection.immutable.Map[Text, Type] =

    tpe.dealias match
      case Type.Refinement(parent, name, member) => refinements(parent).updated(name, member)
      case Type.Intersection(left, right)        => refinements(left) ++ refinements(right)
      case _                                     => scala.collection.immutable.Map()

  private def stringOf(using Quotes)(tpe: Type): Text = tpe match
    case Type.Constant(value: String) => value.tt
    case _                            => halt(m"expected a string literal type")

  private def literalType(using Quotes)(value: Text): Type = Type.Constant(value.s)

  private def apiType(using Quotes)(locus: Text, source: Text, transport: Type): Type =
    val withLocus = Type.Refinement(Type[Api], t"Locus", literalType(locus))
    val withSource = Type.Refinement(withLocus, t"Source", literalType(source))
    Type.Refinement(withSource, t"Transport", transport)

  private def receiver(using Quotes)(self: Term of Api): (Text, Text, Type) =
    val members = refinements(self.tpe.widen).to(Map)
    val locus = members(t"Locus").lay(t"/")(stringOf(_))
    val source = members(t"Source").or(halt(m"the receiver has no spec `Source`"))
    val transport = members(t"Transport").or(Type[Json])

    (locus, stringOf(source), transport)

  // --- path utilities ------------------------------------------------------

  private def segments(path: Text): List[Text] = path.cut(t"/").filter(_ != t"")
  private def isTemplate(segment: Text): Boolean = segment.starts(t"{") && segment.ends(t"}")
  private def templateName(segment: Text): Text = segment.skip(1).keep(segment.length - 2)

  private def isPrefix(short: List[Text], long: List[Text]): Boolean =
    short.size <= long.size && short.zip(long).all(_ == _)

  private def join(locus: Text, segment: Text): Text =
    if locus == t"/" then t"/$segment" else t"$locus/$segment"

  private def escape(text: Text): Text = text.sub(t"~", t"~0").sub(t"/", t"~1")

  // The specification's own key for a path, which may carry a trailing slash the navigation
  // does not (`/apis/rbac.authorization.k8s.io/v1/`), and its item
  private def pathItem(doc: OpenApi, locus: Text): Optional[(Text, OpenApi.PathItem)] =
    doc.paths(locus).let((locus, _)).or:
      val target = segments(locus)

      doc.paths.keys.to[List].seek { key => segments(key) == target }.let: key =>
        doc.paths(key).let((key, _))

  // --- HTTP method helpers -------------------------------------------------

  private val verbs: Map[Text, Http.Method] =
    Map(t"get" -> Http.Get, t"post" -> Http.Post, t"put" -> Http.Put, t"patch" -> Http.Patch,
        t"delete" -> Http.Delete, t"head" -> Http.Head, t"options" -> Http.Options,
        t"trace" -> Http.Trace)

  private def methodName(method: Http.Method): Text = method match
    case Http.Post    => t"post"
    case Http.Put     => t"put"
    case Http.Patch   => t"patch"
    case Http.Delete  => t"delete"
    case Http.Head    => t"head"
    case Http.Options => t"options"
    case Http.Trace   => t"trace"
    case _            => t"get"

  private def methodExpr(method: Http.Method): Macro[Http.Method] =
    method match
    case Http.Post    => '{Http.Post}
    case Http.Put     => '{Http.Put}
    case Http.Patch   => '{Http.Patch}
    case Http.Delete  => '{Http.Delete}
    case Http.Head    => '{Http.Head}
    case Http.Options => '{Http.Options}
    case Http.Trace   => '{Http.Trace}
    case _            => '{Http.Get}

  // --- the specification's components --------------------------------------

  // A component written in place or by reference, resolved; a reference the document cannot
  // satisfy is a compile error naming it.
  private def resolve[value <: OpenApi.Parameter | OpenApi.Response | OpenApi.RequestBody]
    ( using Quotes, value is OpenApi.Componental )
    ( doc: OpenApi, referable: OpenApi.Referable[value] )
  :   value =

    given OpenApi = doc

    given Tactic.Halt[OpenApi.Error, Any] = new Tactic.Halt[OpenApi.Error, Any]:
      override def abort(error: Diagnostics ?=> OpenApi.Error): Nothing =
        val error0: OpenApi.Error = error
        halt(error0)

    referable()

  // The parameters of an operation: those its path item declares for every operation, overridden
  // by its own on the same name and location, each resolved through the components.
  private def parameters(using Quotes)(doc: OpenApi, locus: Text, method: Http.Method)
  :   List[OpenApi.Parameter] =

    val item = pathItem(doc, locus).let(_(1))
    def resolved(referables: List[OpenApi.Referable[OpenApi.Parameter]])
    :   List[OpenApi.Parameter] =

      referables.map(resolve[OpenApi.Parameter](doc, _))

    val operation = item.let(_.operations(method))
    val own = operation.lay(List[OpenApi.Parameter]())(_.parameters.pipe(resolved))
    val shared = item.lay(List[OpenApi.Parameter]())(_.parameters.pipe(resolved))

    def overridden(parameter: OpenApi.Parameter): Boolean =
      own.exists: param => param.name == parameter.name && param.`in` == parameter.`in`

    own + shared.filter(!overridden(_))

  // --- security ----------------------------------------------------------------

  // The credential in scope for a security scheme, by the scheme's name, and the type of its
  // value
  private def credentialFor(using Quotes)(scheme: Text): Optional[(Term, Type)] =
    val target = Type.Refinement(Type[Credential], t"Self", literalType(scheme))

    Term.summon(target).let: credential =>
      refinements(credential.tpe.widen).get(t"Result").map((credential, _)).optional

  // The header, or query parameter, presenting one credential, for one scheme of a requirement;
  // `Unset` when no credential of a fitting type is in scope
  private def presentation(using Quotes)
    ( doc: OpenApi, verb: Text, key: Text, scheme: Text, scopes: List[Text] )
  :   Optional[Presentation] =

    val definition = doc.components.let(_.securitySchemes(scheme)).or:
      halt:
        m"""
          $verb $key requires the security scheme $scheme, which the spec does not
          define
        """

    credentialFor(scheme).absolve match
      case Unset => Unset

      case (credential: Term @unchecked, result: Type @unchecked) =>
        def text: Boolean = result <:< Type[Text]
        def auth: Boolean = result <:< Type[Auth]
        def token: Boolean = result <:< Type[Authorization]

        definition.kind match
          case OpenApi.SecurityScheme.Kind.ApiKey if text =>
            val name: Term of String = Term(definition.name.or(scheme).s)
            val typed = '{Universal.cast[Credential { type Result = Text }]($credential)}

            definition.`in`.or(t"header") match
              case t"query"  => Presentation.Parameter('{($name.tt, $typed.value)})
              case t"cookie" => Presentation.Header('{Api.cookieKey($typed, $name.tt)})
              case _         => Presentation.Header('{Api.apiKey($typed, $name.tt)})

          case OpenApi.SecurityScheme.Kind.Http | OpenApi.SecurityScheme.Kind.OAuth2
            | OpenApi.SecurityScheme.Kind.OpenIdConnect if auth =>
            Presentation.Header:
              '{Api.httpAuth(Universal.cast[Credential { type Result <: Auth }]($credential))}

          case OpenApi.SecurityScheme.Kind.Http | OpenApi.SecurityScheme.Kind.OAuth2
            | OpenApi.SecurityScheme.Kind.OpenIdConnect if token =>
            val typed = '{Universal.cast[Credential { type Result = Authorization }]($credential)}
            val strings = Term.list[String](scopes.map[Term of String] { scope => Term(scope.s) })
            val scopesExpr: Term of List[Text] = '{$strings.map(_.tt)}

            val tactic = Term.summon[Tactic[OAuth.Error]].or:
              val advice = t"a `Tactic[OAuth.Error]` is needed, for a token lacking a scope"

              halt:
                m"""
                  $verb $key requires the scopes ${scopes.join(t", ")} of $scheme;
                  $advice
                """

            val diagnostics = Term.summon[Diagnostics].or:
              halt(m"a `Diagnostics` is needed where an API is called")

            Presentation.Header('{Api.tokenAuth($typed, $scopesExpr)(using $tactic, $diagnostics)})

          case OpenApi.SecurityScheme.Kind.MutualTls =>
            halt:
              m"""
                $verb $key requires $scheme, a mutual-TLS scheme, which is not supported
              """

          case kind =>
            val shown = result.show
            val kindName: Text = kind.show

            halt:
              m"""
                the credential for $scheme (a $kindName scheme) has the type $shown; an
                API key is a `Credential to Text`, HTTP authentication a `Credential to Auth`, a
                token a `Credential to Authorization`
              """

  // How one credential is presented: as a header of the request, or as a parameter of its query
  private enum Presentation:
    case Header(term: Term of Http.Header)
    case Parameter(term: Term of (Text, Text))

  private type Presentations = scala.collection.immutable.List[Presentation]

  // The presentations of every scheme of one requirement, when each has a credential in scope;
  // `Unset` otherwise. Explicit recursion over the standard library's list, typed at each step:
  // lambdas over `Optional` results here trip the compiler's `wildApprox` assertion.
  private def satisfy(using Quotes)
    ( doc:         OpenApi,
      verb:        Text,
      key:         Text,
      requirement: OpenApi.Requirement,
      schemes:     scala.collection.immutable.List[Text] )
  :   Optional[Presentations] =

    schemes match
      case scala.collection.immutable.Nil => scala.collection.immutable.Nil

      case scala.collection.immutable.::(scheme, rest) =>
        val scopes: List[Text] = requirement(scheme).or(Nil)
        val found: Optional[Presentation] = presentation(doc, verb, key, scheme, scopes)

        found.absolve match
          case Unset => Unset

          case found: Presentation @unchecked =>
            val more: Optional[Presentations] = satisfy(doc, verb, key, requirement, rest)

            more.absolve match
              case Unset                          => Unset
              case more: Presentations @unchecked => scala.collection.immutable.::(found, more)

  // The first alternative every scheme of which is satisfied
  private def firstSatisfied(using Quotes)
    ( doc:          OpenApi,
      verb:         Text,
      key:          Text,
      alternatives: scala.collection.immutable.List[OpenApi.Requirement] )
  :   Optional[Presentations] =

    alternatives match
      case scala.collection.immutable.Nil => Unset

      case scala.collection.immutable.::(requirement, rest) =>
        val schemes: scala.collection.immutable.List[Text] =
          requirement.keys.to[List].order(_.s).stdlib

        val found: Optional[Presentations] = satisfy(doc, verb, key, requirement, schemes)

        found.absolve match
          case Unset                           => firstSatisfied(doc, verb, key, rest)
          case found: Presentations @unchecked => found

  private def empty(requirement: OpenApi.Requirement): Boolean =
    requirement.keys.to[List].nil

  // The presentations of the first requirement alternative every scheme of which has a
  // credential in scope; none when the operation requires no credentials (or offers an empty
  // alternative); a compile error, naming each alternative and the givens which would satisfy
  // it, when no alternative is met
  private def credentials(using Quotes)
    ( doc: OpenApi, verb: Text, key: Text, operation: OpenApi.Operation )
  :   Presentations =

    val alternatives: scala.collection.immutable.List[OpenApi.Requirement] =
      operation.security.or(doc.security).stdlib

    if alternatives.isEmpty || alternatives.exists(empty) then scala.collection.immutable.Nil
    else
      val found: Optional[Presentations] = firstSatisfied(doc, verb, key, alternatives)

      found.absolve match
        case Unset                           => unsatisfied(doc, verb, key, List.from(alternatives))
        case found: Presentations @unchecked => found

  private def describe(doc: OpenApi, scheme: Text): Text =
    val kind = doc.components.let(_.securitySchemes(scheme)).let(_.kind)

    val result = kind.or(OpenApi.SecurityScheme.Kind.Unknown) match
      case OpenApi.SecurityScheme.Kind.ApiKey => t"Text"
      case OpenApi.SecurityScheme.Kind.Http   => t"Auth"
      case _                                  => t"Authorization"

    t"""("$scheme" is Credential to $result)"""

  private def describeAll(doc: OpenApi, schemes: scala.collection.immutable.List[Text])
  :   scala.collection.immutable.List[Text] =

    schemes match
      case scala.collection.immutable.Nil               => scala.collection.immutable.Nil

      case scala.collection.immutable.::(scheme, rest) =>
        scala.collection.immutable.::(describe(doc, scheme), describeAll(doc, rest))

  private def unsatisfied(using Quotes)
    ( doc: OpenApi, verb: Text, key: Text, alternatives: List[OpenApi.Requirement] )
  :   Nothing =

    val described: List[Text] = alternatives.map: requirement =>
      val schemes = requirement.keys.to[List].order(_.s).stdlib
      List.from(describeAll(doc, schemes)).join(t" and ")

    val listed = described.join(t"; or ")
    halt(m"$verb $key requires credentials; provide a given for $listed")

  // --- schema → Scala type -------------------------------------------------

  private def schemaType(using Quotes)(doc: OpenApi, schema: JsonSchema): Type =
    schema match
      // A reference to a component schema is followed, so a `$ref` to a string type reads as
      // `Text`; a chain deeper than a few hops (or a cycle) reads as `Json`
      case ref: JsonSchema.Ref =>
        def follow(schema: JsonSchema, depth: Int): JsonSchema = schema match
          case ref: JsonSchema.Ref if depth < 8 =>
            given OpenApi = doc

            // A reference that does not resolve reads as itself, and so as `Json`.
            safely(OpenApi.apply(ref: JsonSchema)()).lay(ref)(follow(_, depth + 1))

          case other =>
            other

        follow(ref, 0) match
          case _: JsonSchema.Ref => Type[Json]
          case other             => schemaType(doc, other)

      case integer: JsonSchema.Integer =>
        if integer.format == JsonSchema.Format.Int64 then Type[Long] else Type[Int]

      case _: JsonSchema.Number  => Type[Double]
      case _: JsonSchema.String  => Type[Text]
      case _: JsonSchema.Boolean => Type[Boolean]

      case array: JsonSchema.Array =>
        Type.Applied(Type[List], array.items.lay[Type](Type[Json])(schemaType(doc, _)))

      case _ =>
        Type[Json]

  // Whether an argument's type may fill a parameter of the schema's type: exactly, or by the
  // widenings a caller would expect, an `Int` where the schema says int64, or an integer where
  // it says number.
  private def conforms(using Quotes)(actual: Type, expected: Type): Boolean =
    val integral = actual <:< Type[Int] || actual <:< Type[Long]
    val widensToLong = expected =:= Type[Long] && actual <:< Type[Int]
    val fractional = integral || actual <:< Type[Float]
    val widensToDouble = expected =:= Type[Double] && fractional

    // A parameter whose schema names no one type (`oneOf`, an object) takes any argument
    val untyped = expected =:= Type[Json]

    actual <:< expected || widensToLong || widensToDouble || untyped

  private def pathParamType(using Quotes)(doc: OpenApi, path: Text, parameter: Text): Type =
    val params =
      pathItem(doc, path).lay(List[OpenApi.Parameter]()): (_, item) =>
        item.operations.keys.to[List].bind(parameters(doc, path, _))

    def matches(param: OpenApi.Parameter): Boolean =
      param.name == parameter && param.`in` == OpenApi.Parameter.In.Path

    params.seek(matches).lay[Type](Type[Text]): param =>
      param.schema.lay[Type](Type[Text])(schemaType(doc, _))

  // --- media types and their carriers ---------------------------------------

  // A media type as a specification writes it (`application/json; charset=utf-8`), reduced to
  // the name a `Construable` is keyed by
  private def normalise(media: Text): Text = media.cut(t";").head.trim.lower

  // The type which carries a media type, if a `Construable` for it is in scope at the expansion.
  // A structured-syntax suffix (`application/problem+json`) falls back to the type it names
  // (`application/json`).
  private def construable(using Quotes)(media: Text): Optional[Type] =
    def search(name: Text): Optional[Type] =
      val target = Type.Refinement(Type[Construable], t"Self", literalType(name))

      Term.summon(target).let: construable =>
        refinements(construable.tpe.widen).get(t"Result").optional

    search(media).or:
      val group = media.cut(t"/").head
      media.offsetOf(t"+", Rtl).let: plus => search(t"$group/${media.after(plus)}")

  // The names of the `construables` which the other libraries give, by the media type each
  // construes. They are written here as text, since the libraries which define them are not
  // dependencies of this one: the table serves only to say which import is missing.
  private val construableNames: Map[Text, Text] =
    Map
      ( t"application/json"                  -> t"jsonConstruable",
        t"application/xml"                   -> t"xmlConstruable",
        t"text/xml"                          -> t"textXmlConstruable",
        t"application/yaml"                  -> t"yamlConstruable",
        t"application/cbor"                  -> t"cborConstruable",
        t"application/protobuf"              -> t"protobufConstruable",
        t"application/vnd.tel"               -> t"telConstruable",
        t"application/x-www-form-urlencoded" -> t"formConstruable",
        t"application/octet-stream"          -> t"octetStreamConstruable",
        t"text/plain"                        -> t"plainTextConstruable",
        t"text/html"                         -> t"htmlConstruable",
        t"text/css"                          -> t"cssConstruable",
        t"text/csv"                          -> t"csvConstruable",
        t"text/tab-separated-values"         -> t"tsvConstruable",
        t"text/markdown"                     -> t"markdownConstruable",
        t"image/png"                         -> t"pngConstruable",
        t"image/jpeg"                        -> t"jpegConstruable",
        t"image/gif"                         -> t"gifConstruable",
        t"image/webp"                        -> t"webpConstruable",
        t"image/bmp"                         -> t"bmpConstruable",
        t"image/svg+xml"                     -> t"svgConstruable" )

  // What to import so that a media type is construed: its own entry, or that of the type its
  // structured-syntax suffix names, where there is one; else how one is given.
  private def construableAdvice(media: Text): Message =
    val group = media.cut(t"/").head

    val name: Optional[Text] = construableNames.at(media).or:
      media.offsetOf(t"+", Rtl).let: plus => construableNames.at(t"$group/${media.after(plus)}")

    name.lay(m"give a `Construable` for $media, as the entries of `construables` are given"):
      name => m"import `construables.$name`"

  // The media types a body may take, in order of preference: `application/json` first, then by
  // name
  private def medias(content: Map[Text, OpenApi.MediaTypeObject]): List[Text] =
    val names = content.keys.to[List].map(normalise).order(_.s)

    if names.has(t"application/json")
    then List(t"application/json") + names.filter(_ != t"application/json")
    else names

  // The media type of a body among those the specification offers: the first for which a
  // `Construable` is in scope, else the first offered, which nothing in scope construes
  private def chosenMedia(using Quotes)(content: Map[Text, OpenApi.MediaTypeObject])
  :   Optional[Text] =

    val names = medias(content)
    names.seek(construable(_).present).or(names.head)

  // A media type the spec names, as a `MediaType` value in the generated code, if it parses
  private def mediaTypeExpr(using Quotes)(media: Text): Optional[Term of MediaType] =
    val name: Term of String = Term(media.s)

    // Parsed here first, so the generated parse cannot fail; a gated helper rather than a
    // spliced `unsafely`, whose context function a quote cannot match under capture checking.
    safely(Media.parse(media)).let[Term of MediaType]: _ =>
      '{Media.unsafeParse($name.tt)(using Unsafe)}

  // How a declared error response is raised: by the class of its status, a range class for
  // `4XX`-style keys (and for a numbered status telekinesis does not name), or `OtherError` for
  // `default`; and what its payload is
  private enum Payload:
    case Empty
    case Carrier(name: Text)
    case Record(fields: List[(Text, Member)], many: Boolean)

  private case class Failure(key: Text, status: Optional[Http.Status], payload: Payload):
    def range: Boolean = status.absent && key != t"default"

  private def statusOf(key: Text): Optional[Http.Status] =
    scala.collection.immutable.ArraySeq.unsafeWrapArray(Http.Status.values)
    . find(_.code.tt.s == key.s)
    . optional

  // The declared error responses of an operation, each with the payload its body construes: a
  // record for a JSON object schema, the carrier of its media type otherwise, `Text` where
  // nothing construes the media type, nothing where the response has no body
  private def failures(using Quotes)
    ( doc: OpenApi, source: Text, key: Text, verb: Text, operation: OpenApi.Operation )
  :   List[Failure] =

    val keys = operation.responses.keys.filter(!_.starts(t"2")).to[List].order(_.s)

    // Hoisted, explicitly typed: `t""` inside nested `lay` lambdas with an inferred enum result
    // trips the compiler's `wildApprox` assertion
    def schemaPointer(status: Text, referable: OpenApi.Referable[OpenApi.Response], media: Text)
    :   Text =

      referable match
        case OpenApi.Ref(reference) =>
          t"${reference.encode}/content/${escape(media)}/schema"

        case _ =>
          t"#/paths/${escape(key)}/$verb/responses/$status/content/${escape(media)}/schema"

    def recordPayload(status: Text, referable: OpenApi.Referable[OpenApi.Response], media: Text)
    :   Payload =

      val pointer: Text = schemaPointer(status, referable, media)

      // An error payload's record follows references two levels deep; beyond, raw `Json`
      val member: Member =
        safely(Json.Provider.memberOf(specJson(source), schemaNode(source, pointer), 2)).or:
          halt(m"the schema at $pointer could not be read")

      member match
        case Member.Record(fields, Multiplicity.One)  => Payload.Record(relaxed(fields), false)
        case Member.Record(fields, Multiplicity.Many) => Payload.Record(relaxed(fields), true)
        case _                                        => Payload.Carrier(media)

    def payloadOf(status: Text, referable: OpenApi.Referable[OpenApi.Response]): Payload =
      val response: OpenApi.Response = resolve[OpenApi.Response](doc, referable)
      val content: Map[Text, OpenApi.MediaTypeObject] = response.content
      val media: Optional[Text] = chosenMedia(content)

      media.absolve match
        case Unset       => Payload.Empty

        case media: Text => construable(media).absolve match
          case Unset => Payload.Carrier(t"text/plain")

          case carrier: Type @unchecked =>
            if carrier =:= Type[Json]
            then recordPayload(status, referable, media)
            else Payload.Carrier(media)

    keys.map: status =>
      val referable: Optional[OpenApi.Referable[OpenApi.Response]] = operation.responses(status)

      val payload: Payload = referable match
        case Unset => Payload.Empty

        case referable: OpenApi.Referable[OpenApi.Response] @unchecked =>
          payloadOf(status, referable)

      Failure(status, statusOf(status), payload)

  // An error payload is read for diagnosis, not validated: its constrained members (an `enum`, a
  // `pattern`, a bounded number) read as their plain types, so that no member of the record is
  // fallible — a fallible member would make the error type a capability, which it cannot be
  private def relax(member: Member): Member = member match
    case Member.Value(label, _, multiplicity) =>
      val plain = label.s match
        case "string!" | "enum" | "pattern" => t"string"
        case "integer!"                     => t"integer"
        case "number!"                      => t"number"
        case other                          => other.tt

      Member.Value(plain, Nil, multiplicity)

    case Member.Record(fields, multiplicity) => Member.Record(relaxed(fields), multiplicity)

    case Member.Union(alternatives, multiplicity) =>
      Member.Union(alternatives.map { (kind, member) => (kind, relax(member)) }, multiplicity)

  private def relaxed(fields: List[(Text, Member)]): List[(Text, Member)] =
    fields.map: (name, member) => (name, relax(member))

  // The error class a declared response raises, applied to its payload type
  private def failureType(using Quotes)(failure: Failure): Type =
    val payload: Type = failure.payload match
      case Payload.Empty          => Type[Unit]
      case Payload.Carrier(media) => construable(media).or(Type[Text])

      case Payload.Record(fields, many) =>
        val (refined, _) =
          Specification.recordExpansion[Json, Json.Provider, Json.Provider.Error]
            ( '{Api.Records}, fields )

        if many then Type.Applied(Type[List], refined) else refined

    val name: Text = failure.status match
      case status: Http.Status => status.identifier

      case _ =>
        if failure.key == t"default" then t"OtherError"
        else if failure.key.starts(t"1") then t"Informational"
        else if failure.key.starts(t"3") then t"Redirection"
        else if failure.key.starts(t"4") then t"ClientError"
        else t"ServerError"

    val errorClass: Symbol.Class =
      Symbol.Class.named(t"apoplexy.Api.$name").or(halt(m"there is no error class Api.$name"))

    Type.Applied(errorClass.tpe, payload)

  // The union of an operation's declared error types, `Nothing` where it declares none
  private def failureTransport(using Quotes)(failures: List[Failure]): Type =
    val types: List[Type] = failures.map(failureType(_))
    types.fold[Type](Type[Nothing]): (left, right) => Type.Union(left, right)

  // The status of the response an operation's success returns: `200` or `201` where the
  // operation declares one, else its lowest-numbered 2xx.
  private def successStatus(operation: OpenApi.Operation): Optional[Text] =
    val statuses = operation.responses.keys.filter(_.starts(t"2")).to[List]

    if statuses.has(t"200") then t"200"
    else if statuses.has(t"201") then t"201"
    else statuses.order(_.s).head

  // The content an operation's success response declares, if any
  private def responseContent(using Quotes)(doc: OpenApi, operation: OpenApi.Operation)
  :   Optional[Map[Text, OpenApi.MediaTypeObject]] =

    successStatus(operation).let(operation.responses(_)).let(resolve[OpenApi.Response](doc, _))
    . let(_.content)

  // The type an `Api.Response` construes its body as: the carrier of the response's media type;
  // the raw `Http.Response`, with a warning, when nothing in scope construes it; `Unit` when the
  // response has no body.
  private def responseTransport(using Quotes)
    ( doc: OpenApi, locus: Text, verb: Text, operation: OpenApi.Operation )
  :   Type =

    responseContent(doc, operation).let(chosenMedia(_)).lay[Type](Type[Unit]): media =>
      construable(media).or:
        val advice = construableAdvice(media)

        warn:
          m"""
            nothing in scope construes the $media response of $verb $locus, so `call()` yields
            the raw `Http.Response`; $advice to read it as a value
          """

        Type[Http.Response]

  // The transport of the navigation types: the carrier every operation's success response has,
  // else `Json` as a neutral placeholder. The authoritative type is recomputed per operation by
  // `invoke`.
  private def uniformTransport(using Quotes)(doc: OpenApi): Type =
    val names =
      doc.paths.values.flatMap(_.operations.values).to[List].bind: operation =>
        responseContent(doc, operation).let(medias(_).head).lay(List[Text]())(List(_))

    names.to[Set].to[List] match
      case List(name) => construable(name).or(Type[Json])
      case _          => Type[Json]

  // --- invocation ----------------------------------------------------------

  // Builds the `Api.Response` for invoking `method` on the complete endpoint
  // `locus`: typechecks named args against the query and header parameters, the
  // single optional positional against the request body, and records the success
  // response schema's pointer in the result type.
  private def invoke(using Quotes)
    ( self:       Term of Api,
      doc:        OpenApi,
      source:     Text,
      locus:      Text,
      method:     Http.Method,
      named:      List[(Text, Term)],
      positional: List[Term] )
  :   Term =

    val verb = methodName(method)

    val found = pathItem(doc, locus).let: (key, item) => item.operations(method).let((key, _))

    val (key, operation) = found.or:
      halt(m"$locus defines no $verb operation")

    val params = parameters(doc, locus, method)
    val queryParams = params.filter(_.`in` == OpenApi.Parameter.In.Query)
    val headerParams = params.filter(_.`in` == OpenApi.Parameter.In.Header)

    // A named argument fills the query parameter of that name, else the header parameter
    def entry(name: Text, argument: Term, param: OpenApi.Parameter): Term of (Text, Text) =
      val expected = param.schema.lay[Type](Type[Text])(schemaType(doc, _))
      val actual = argument.tpe.widen
      val where = if param.`in` == OpenApi.Parameter.In.Query then t"query" else t"header"

      if !conforms(actual, expected)
      then halt(m"the $where parameter $name expects ${expected.show}")

      actual.absolve match
        case '[argType] =>
          val value = argument.narrow[argType]
          val label: Term of String = Term(name.s)

          val showable = Term.summon[argType is Showable].or:
            halt(m"the $where parameter $name cannot be rendered as text")

          '{($label.tt, $showable.text($value))}

    val queryEntries: List[Term of (Text, Text)] = named.bind: (name, argument) =>
      queryParams.seek(_.name == name).lay(List[Term of (Text, Text)]()): param =>
        List(entry(name, argument, param))

    val headerEntries: List[Term of (Text, Text)] = named.bind: (name, argument) =>
      headerParams.seek(_.name == name).lay(List[Term of (Text, Text)]()): param =>
        List(entry(name, argument, param))

    named.each: (name, _) =>
      if !queryParams.exists(_.name == name) && !headerParams.exists(_.name == name)
      then halt(m"$verb $locus has no query or header parameter $name")

    (queryParams + headerParams).filter(_.required.or(false)).each: param =>
      if !named.exists(_(0) == param.name) then halt(m"required parameter ${param.name} is missing")

    val presented: Presentations = credentials(doc, verb, key, operation)

    val credentialHeaders: List[Term of Http.Header] =
      List.from(presented.collect { case Presentation.Header(header) => header })

    val credentialQueries: List[Term of (Text, Text)] =
      List.from(presented.collect { case Presentation.Parameter(entry) => entry })

    val queryExpr: Term of Query =
      '{Query(${Term.list[(Text, Text)](queryEntries + credentialQueries)})}

    val paramHeaders: List[Term of Http.Header] =
      headerEntries.map[Term of Http.Header]: entry => '{Http.Header($entry(0), $entry(1))}

    val headersExpr: Term of List[Http.Header] =
      Term.list[Http.Header](paramHeaders + credentialHeaders)

    val status = successStatus(operation).or(t"200")

    val response: Optional[OpenApi.Referable[OpenApi.Response]] = operation.responses(status)
    val transport = responseTransport(doc, locus, verb, operation)
    val requestBody = operation.requestBody.let(resolve[OpenApi.RequestBody](doc, _))

    // The `accept` header names the response media type the client construes
    val accept: Optional[Text] = responseContent(doc, operation).let(chosenMedia(_))

    val acceptExpr: Term of Optional[MediaType] = accept.let(mediaTypeExpr(_)).absolve match
      case Unset                                 => '{Unset: Optional[MediaType]}
      case media: (Term of MediaType) @unchecked => '{Optional($media)}

    val bodyExpr: Term of Api.Body = positional match
      case Nil =>
        if requestBody.let(_.required.or(false)).or(false)
        then halt(m"$verb $locus requires a request body")

        '{Api.Body.Empty}

      case List(argument) =>
        val media = requestBody.let { body => chosenMedia(body.content) }.or:
          halt(m"$verb $locus takes no request body")

        val carrierType = construable(media).or:
          val advice = t"import its entry from `construables`"
          val body = t"the $media request body of $verb $locus"
          halt(m"nothing in scope construes $body; $advice")

        val mediaExpr: Term of MediaType = mediaTypeExpr(media).or:
          halt(m"the request media type $media of $verb $locus is not a media type")

        val actual = argument.tpe.widen

        carrierType.absolve match
          case '[carrier] =>
            // [quote-wall] a frozen `Data` carrier is re-minted as `Array[Byte]^{any.rd}` wherever
            // it crosses a quote, so the body is built by `Api.Body.data`, whose signature names
            // the frozen type in ordinary code.
            def bare(tpe: Type): Type = tpe match
              case Type.Annotated(parent) => bare(parent)
              case other                  => other.dealias

            val bytes: Boolean = bare(carrierType).arguments match
              case element :: _ => element =:= Type[Byte]
              case _            => false

            val frozenData =
              bytes && bare(carrierType).symbol.lay(false): symbol =>
                bare(Type.untyped[Data]).symbol.lay(false)(_ == symbol)

            val postable: Term of (? <: (carrier is Postable)) =
              if frozenData then Universal.cast[Expr[carrier is Postable]]('{Postable.data})
              else Term.summon[carrier is Postable].or:
                val advice = t"import its entry from `postables`"
                val body = t"the ${carrierType.show} request body of $verb $locus"
                halt(m"no `Postable` for $body is in scope; $advice")

            if frozenData && actual <:< carrierType then
              // A frozen array's type has a capture set, so the argument is an `Expr`.
              val value: Expr[Data] = argument.narrow[Data].expr
              '{Api.Body.data($mediaExpr, $value)}
            else if actual <:< carrierType then
              val value = argument.narrow[carrier]
              '{Api.Body.content[carrier]($mediaExpr, $value)(using $postable)}
            else
              actual.absolve match
                case '[bodyType] =>
                  val value = argument.narrow[bodyType]

                  val encodable = Term.summon[bodyType is Encodable in carrier].or:
                    halt(m"the request body cannot be encoded as ${carrierType.show}")

                  val encoded = '{$encodable.encoded($value)}
                  '{Api.Body.content[carrier]($mediaExpr, $encoded)(using $postable)}

      case _ =>
        halt(m"$verb $locus takes a single request body")

    val mediaContent = escape(accept.or(t"application/json"))

    // The schema's pointer: into the components when the response is a reference, else into
    // the operation
    val pointer = response match
      case OpenApi.Ref(reference) =>
        t"${reference.encode}/content/$mediaContent/schema"

      case _ =>
        t"#/paths/${escape(key)}/$verb/responses/$status/content/$mediaContent/schema"

    val mExpr = methodExpr(method)
    val locusExpr: Term of String = Term(key.s)

    val failure = failureTransport(failures(doc, source, key, verb, operation))

    val responseType =
      List[(Text, Type)]
        ( (t"Result", literalType(pointer)),
          (t"Form", literalType(source)),
          (t"Locus", literalType(key)),
          (t"Verb", literalType(verb)),
          (t"Transport", transport),
          (t"Failure", failure) )

      . fold[Type](Type[Api.Response]): (parent, member) =>
          Type.Refinement(parent, member(0), member(1))

    responseType.absolve match
      case '[type result <: Api.Response; result] =>
        ' {
            val request =
              $self.request.copy
                ( method  = $mExpr,
                  path    = $locusExpr.tt,
                  query   = $queryExpr,
                  body    = $bodyExpr,
                  headers = $headersExpr,
                  accept  = $acceptExpr )

            Universal.cast[result](Api.Response.make(request))
          }

  // Invokes the sole non-DELETE method of a complete endpoint (the `apply`
  // shortcut). DELETE never participates: a sole-DELETE endpoint still requires
  // an explicit `.delete()`.
  private def shortcut(using Quotes)
    ( self: Term of Api, doc: OpenApi, source: Text, locus: Text,
      named: List[(Text, Term)], positional: List[Term] )
  :   Term =

    val methods =
      pathItem(doc, locus).lay(List[Http.Method]()): (_, item) =>
        item.operations.keys.filter(_ != Http.Delete).to[List]

    methods match
      case List(method) =>
        invoke(self, doc, source, locus, method, named, positional)

      case Nil =>
        halt(m"$locus has no invokable operation (use `.delete()` for a DELETE endpoint)")

      case _ =>
        halt(m"$locus has several operations; use `.get`, `.post`, `.put` or `.patch`")

  // Extracts the (name, value) pairs from `applyDynamicNamed` arguments; a
  // positional argument arrives with an empty name.
  private def pairs(using Quotes)(args: Term of Variadic[(String, Any)]): List[(Text, Term)] =
    // Hoisted from the `map` below: quote patterns inside a combinator lambda in a macro risk
    // the `wildApprox` crash.
    def pair(term: Term of (String, Any)): (Text, Term) = term match
      case '{($key: String, $value)} =>
        (key.term.value.or(halt(m"the name of an argument must be a literal")).tt, value.term)

      case _ =>
        halt(m"arguments must be passed directly")

    args match
      case Term.Variadic(terms) => terms.map(pair)

      case _ =>
        halt(m"arguments must be passed directly")

  private def defines(using Quotes)(doc: OpenApi, locus: Text, method: Http.Method): Boolean =
    pathItem(doc, locus).let(_(1).operations.defines(method)).or(false)

  // --- macros --------------------------------------------------------------

  def root(resource: Term of Resource): Macro[Api] =
    rootWith(resource, Unset)

  def rootAt(resource: Term of Resource, base: Term of HttpUrl): Macro[Api] =
    rootWith(resource, base)

  // The base URL comes from the spec's first server, with its variables at their defaults,
  // checked as a URL when the code compiles. A server URL which is relative (`/api/v3`), or
  // absent, needs a base from the caller, which it then extends; a caller's base replaces an
  // absolute server URL outright.
  private def rootWith(resource: Term of Resource, base: Optional[Term of HttpUrl]): Macro[Api] =
    val members = (refinements(resource.tpe) ++ refinements(resource.tpe.widen)).to(Map)

    val source =
      members(t"Locus").lay(halt(m"the resource has no `Locus` path"))(stringOf(_))

    val doc = spec(source)
    val server = doc.servers.head.lay(t"")(_.resolved)
    val serverExpr: Term of String = Term(server.s)

    // A plain match: a quote inside an inline argument (`lay`'s lambda) crashes the pickler
    val baseExpr: Term of HttpUrl = base.absolve match
      case Unset =>
        if server == t"" then halt(m"the spec declares no server; pass a `base` URL")

        if server.starts(t"/")
        then halt(m"the spec's server URL $server is relative; pass a `base` URL")

        safely(server.as[HttpUrl]).or:
          halt(m"the spec's server URL $server is not valid")

        // Validated above, so the generated decoding cannot fail (see `mediaTypeExpr`).
        '{unsafeHttpUrl($serverExpr.tt)(using Unsafe)}

      case supplied: (Term of HttpUrl) @unchecked =>
        if server.starts(t"/") then '{Api.extend($supplied, $serverExpr.tt)} else supplied

    val transport = uniformTransport(doc)

    apiType(t"/", source, transport).absolve match
      case '[type result <: Api; result] =>
        '{Universal.cast[result](Api.make(Api.Request(Http.Get, $baseExpr, t"/")))}

  // The name of the member a dynamic selection or application names
  private def member(using Quotes)(field: Term of String): Text =
    field.value.or(halt(m"the name of a member must be a literal")).tt

  def select(self: Term of Api, field: Term of String)(using Quotes): Term =
    val name = member(field)
    val (locus, source, wire) = receiver(self)
    val doc = spec(source)

    verbs(name) match
      case method: Http.Method if defines(doc, locus, method) =>
        invoke(self, doc, source, locus, method, Nil, Nil)

      case _ =>
        navigate(self, source, doc, locus, name, wire)

  private def navigate(using Quotes)
    ( self: Term of Api, source: Text, doc: OpenApi, locus: Text, name: Text, wire: Type )
  :   Term =

    val newLocus = join(locus, name)
    val newSegs = segments(newLocus)
    val keys = doc.paths.keys.map(segments).to[List]

    if !keys.exists(isPrefix(newSegs, _)) then halt(m"no path begins with $newLocus")

    val locusExpr: Term of String = Term(newLocus.s)

    apiType(newLocus, source, wire).absolve match
      case '[type result <: Api; result] =>
        '{Universal.cast[result](Api.make($self.request.copy(path = $locusExpr.tt)))}

  def applied(self: Term of Api, field: Term of String, args: Term of Variadic[Any])(using Quotes)
  :   Term =

    val name = member(field)
    val (locus, source, wire) = receiver(self)
    val doc = spec(source)

    val positional: List[Term] = args match
      case Term.Variadic(terms) => terms
      case _                    => halt(m"arguments must be passed directly")

    verbs(name) match
      case method: Http.Method if defines(doc, locus, method) =>
        invoke(self, doc, source, locus, method, Nil, positional)

      case _ =>
        val newLocus = join(locus, name)
        val newSegs = segments(newLocus)
        val keys = doc.paths.keys.map(segments).to[List]

        if !keys.exists(isPrefix(newSegs, _)) then halt(m"no path begins with $newLocus")

        def deeper(key: List[Text]): Boolean =
          isPrefix(newSegs, key) && key.size > newSegs.size

        keys.filter(deeper).map(_.stdlib(newSegs.size)).seek(isTemplate).lay:
          shortcut(self, doc, source, newLocus, Nil, positional)

        . apply: template => fillTemplate(self, source, doc, newLocus, template, positional, wire)

  private def fillTemplate(using Quotes)
    ( self:       Term of Api,
      source:     Text,
      doc:        OpenApi,
      newLocus:   Text,
      template:   Text,
      positional: List[Term],
      wire:       Type )
  :   Term =

    val parameter = templateName(template)
    val templatedLocus = join(newLocus, template)

    val arg = positional match
      case List(only) => only
      case _          => halt(m"path parameter $parameter needs one argument")

    val expected = pathParamType(doc, templatedLocus, parameter)
    val actual = arg.tpe.widen

    if !conforms(actual, expected) then halt(m"path parameter $parameter expects ${expected.show}")

    val locusExpr: Term of String = Term(templatedLocus.s)
    val paramExpr: Term of String = Term(parameter.s)

    apiType(templatedLocus, source, wire).absolve match
      case '[type result <: Api; result] => actual.absolve match
        case '[argType] =>
          val value = arg.narrow[argType]

          val showable = Term.summon[argType is Showable].or:
            halt(m"the path parameter $parameter cannot be rendered as text")

          ' {
              // one path parameter joins the few a request has
              import proscenium.dysasymptotics.linearEdit

              val rendered = $showable.text($value)
              val updated = $self.request.substitutions.define($paramExpr.tt, rendered)

              Universal.cast[result]:
                Api.make($self.request.copy(path = $locusExpr.tt, substitutions = updated))
            }

  def appliedNamed
    ( self: Term of Api, field: Term of String, args: Term of Variadic[(String, Any)] )
    ( using Quotes )
  :   Term =

    val name = member(field)
    val (locus, source, wire) = receiver(self)
    val doc = spec(source)
    val entries = pairs(args)
    val named = entries.filter(_(0) != t"")
    val positional = entries.filter(_(0) == t"").map(_(1))

    verbs(name) match
      case method: Http.Method if defines(doc, locus, method) =>
        invoke(self, doc, source, locus, method, named, positional)

      case _ =>
        val newLocus = join(locus, name)
        val newSegs = segments(newLocus)
        val keys = doc.paths.keys.map(segments).to[List]

        if !keys.exists(isPrefix(newSegs, _)) then halt(m"no path begins with $newLocus")

        if pathItem(doc, newLocus).absent then halt(m"$newLocus is not a complete endpoint")

        shortcut(self, doc, source, newLocus, named, positional)

  // --- response decoding ---------------------------------------------------

  private val specJsons: Registry.Shared[Text, Json] = Registry.Shared()

  private def specJson(using Quotes)(source: Text): Json =
    val content = resource(source)

    val name = key(source, content)

    specJsons(_.at(name)).or:
      val json =
        safely(OpenApi.sourceJson(content)).or:
          halt(m"the OpenAPI spec at $source is not valid")

      specJsons(_(name) = json)
      json

  // The raw JSON of the response schema at a JSON pointer into the spec
  private def schemaNode(using Quotes)(source: Text, pointer: Text): Json =
    val segments = pointer.cut(t"/").skip(1)

    segments.fold(specJson(source)): (node, segment) =>
      safely(node(segment.sub(t"~1", t"/").sub(t"~0", t"~"))).or:
        halt(m"could not resolve the schema at $pointer")

  // Resolve the response-schema `JsonSchema` at a JSON-pointer into the spec.
  private def resolveSchema(using Quotes)(source: Text, pointer: Text): JsonSchema =
    safely(schemaNode(source, pointer).as[JsonSchema]).or:
      halt(m"the response schema at $pointer is not valid")

  // The response's schema pointer and spec source, from its refinements, once the response is
  // known to be JSON
  private def jsonResponse(using Quotes)(self: Term of Api.Response, what: Text): (Text, Text) =
    val members = (refinements(self.tpe) ++ refinements(self.tpe.widen)).to(Map)

    val transport = members(t"Transport").or:
      halt(m"$what needs a response whose transport is known")

    if !(transport =:= Type[Json]) then
      val shown = transport.show
      halt(m"$what reads a JSON response, but this response is construed as $shown")

    val pointer =
      members(t"Result").lay(halt(m"missing response schema pointer"))(stringOf(_))

    val source = members(t"Form").lay(halt(m"missing spec source"))(stringOf(_))

    (pointer, source)

  // The polyvinyl member the response schema describes, which must be an object or an array
  // of objects; its `$ref`s resolve against the whole spec
  private def responseMember(using Quotes)(source: Text, pointer: Text, what: Text)
  :   (List[(Text, Member)], Boolean) =

    val member: Member =
      safely(Json.Provider.memberOf(specJson(source), schemaNode(source, pointer))).or:
        halt(m"the schema at $pointer could not be read")

    member match
      case Member.Record(fields, Multiplicity.One)  => (fields, false)
      case Member.Record(fields, Multiplicity.Many) => (fields, true)

      case _ =>
        val advice = t"use `call[T]()` for this response"
        halt(m"$what needs a schema describing an object or an array of objects; $advice")

  // The cases of the dispatch, for the exactly-declared statuses and for the declared ranges.
  // Object-level recursion over the standard library's list: a lambda building a quote under a
  // `map`'s live type variables trips the compiler's `wildApprox` assertion.
  private def statusCases(using Quotes)
    ( failures: scala.collection.immutable.List[Failure],
      code0:    Term of Int,
      raise:    Failure => Term of Nothing )
  :   scala.collection.immutable.List[(Term of Boolean, Term of Nothing)] =

    failures match
      case scala.collection.immutable.Nil => scala.collection.immutable.Nil

      case scala.collection.immutable.::(failure, rest) =>
        val code: Int = failure.status match
          case status: Http.Status => status.code
          case _                   => 0

        val expected: Term of Int = Term(code)
        val test: Term of Boolean = '{$code0 == $expected}
        val body: Term of Nothing = raise(failure)
        scala.collection.immutable.::((test, body), statusCases(rest, code0, raise))

  private def rangeCasesOf(using Quotes)
    ( failures: scala.collection.immutable.List[Failure],
      code0:    Term of Int,
      raise:    Failure => Term of Nothing )
  :   scala.collection.immutable.List[(Term of Boolean, Term of Nothing)] =

    failures match
      case scala.collection.immutable.Nil => scala.collection.immutable.Nil

      case scala.collection.immutable.::(failure, rest) =>
        val digit: Int = failure.key.s.charAt(0).toInt - '0'.toInt
        val range: Term of Int = Term(digit)
        val test: Term of Boolean = '{$code0 / 100 == $range}
        val body: Term of Nothing = raise(failure)
        scala.collection.immutable.::((test, body), rangeCasesOf(rest, code0, raise))

  // A chain of `if`s over the cases, ending in `otherwise`
  private def cascade
    ( cases:     scala.collection.immutable.List[(Term of Boolean, Term of Nothing)],
      otherwise: Term of Nothing )
  :   Macro[Nothing] =

    cases match
      case scala.collection.immutable.Nil => otherwise

      case scala.collection.immutable.::((test, body), rest) =>
        val tail: Term of Nothing = cascade(rest, otherwise)
        '{if $test then $body else $tail}

  // The inline entry point called from `Api.Response.ensure`
  inline def ensure(inline self: Api.Response, response: Http.Response): Unit =
    ${ensureMacro('self, 'response)}

  // Raises the declared error for a response outside the success range. Each declared error
  // type needs a `Tactic` where the call is written — as does `Api.Violation`, for a status the
  // specification does not declare — which is what makes handling exhaustive: a handler missing
  // one is a compile error naming it.
  def ensureMacro(self: Term of Api.Response, response: Term of Http.Response): Macro[Unit] =
    val members = (refinements(self.tpe) ++ refinements(self.tpe.widen)).to(Map)

    def member(name: Text): Text =
      members(name).lay(halt(m"the response has no `$name` member"))(stringOf(_))

    val source = member(t"Form")
    val key = member(t"Locus")
    val verb = member(t"Verb")
    val doc = spec(source)

    val operation =
      pathItem(doc, key).let(_(1)).let(_.operations(verbs(verb).or(Http.Get))).or:
        halt(m"$key defines no $verb operation")

    val declared = failures(doc, source, key, verb, operation)

    // A `Tactic` for an error type, summoned where the call is written. `Tactic` is
    // contravariant, so one for the whole `Failure` union (an `attempt`'s) serves each member.
    // A tactic is a capability, which is no `Term`'s topic: it is a term of no stated type.
    def tacticFor(error: Type): Term =
      Term.summon(Type.Applied(Type.untyped[Tactic], error)).or:
        val shown = error.show
        val advice = t"a `Tactic[$shown]` is needed"
        halt(m"$verb $key may respond with $shown, which nothing handles here; $advice")

    val diagnostics = Term.summon[Diagnostics].or:
      halt(m"a `Diagnostics` is needed where an API is called")

    // The payload of a failure, read from the response
    def payloadExpr(failure: Failure): Term = failure.payload match
      case Payload.Empty => '{()}

      case Payload.Carrier(media) =>
        construable(media).or(Type[Text]).absolve match
          case '[carrier] =>
            val conformant = Term.summon[(carrier is Conformant) over carrier].or:
              val shown = Type[carrier].show
              halt(m"the ${failure.key} response of $verb $key cannot be read as $shown")

            '{$conformant.read($response)}

      case Payload.Record(fields, many) =>
        val (refined, transform) =
          Specification.recordExpansion[Json, Json.Provider, Json.Provider.Error]
            ( '{Api.Records}, fields )

        val parse = Term.summon[Tactic[Parse.Error]].or:
          val advice = t"a `Tactic[Parse.Error]` is needed"
          halt(m"reading the ${failure.key} response of $verb $key; $advice")

        val truncation = Term.summon[Tactic[Truncation.Error]].or:
          val advice = t"a `Tactic[Truncation.Error]` is needed"
          halt(m"reading the ${failure.key} response of $verb $key; $advice")

        refined.absolve match
          case '[type refined <: Record; refined] =>
            val json = '{Api.jsonOf($response)(using $parse, $truncation)}

            if many then
              val tactic = providerTactic(m"reading the ${failure.key} response of $verb $key")
              '{Universal.cast[List[refined]](Api.Records.list($json, $transform)(using $tactic))}
            else
              '{Universal.cast[refined](Api.Records.build($json, $transform))}

    // The raise of one declared failure: the error constructed by class, with its payload and
    // (for a range or `default` class) the status, through its own tactic
    def raise(failure: Failure): Term of Nothing =
      val errorType = failureType(failure)
      val tactic = tacticFor(errorType)

      val arguments: List[Term] = failure.status match
        case status: Http.Status => List(payloadExpr(failure))
        case _                   => List[Term]('{$response.status}, payloadExpr(failure))

      val construction =
        Term.Apply(Term.construct(errorType, arguments*), diagnostics.untyped)

      errorType.absolve match
        case '[error] =>
          val errorExpr = '{Universal.cast[error & Hazard]($construction)}
          '{Universal.cast[Tactic[error & Hazard]]($tactic).abort($errorExpr)}

    val status0: Term of Http.Status = '{$response.status}
    val code0: Term of Int = '{$response.status.code}

    val violationTactic = Term.summon[Tactic[Api.Violation]].or:
      halt:
        m"""
          a `Tactic[Api.Violation]` is needed, for a status $verb $key does not declare
        """

    val truncation = Term.summon[Tactic[Truncation.Error]].or:
      halt(m"a `Tactic[Truncation.Error]` is needed, for a response body cut short")

    val violation: Term of Nothing =
      ' {
          $violationTactic.abort
            ( Api.Violation($status0, Api.dataOf($response)(using $truncation))
                ( using $diagnostics ) )
        }

    val undeclared: Term of Nothing = declared.seek(_.key == t"default").absolve match
      case Unset            => violation
      case failure: Failure => raise(failure)

    // The dispatch on the status: each exactly-declared status, then each declared range, then
    // `default`, else a violation. The cases are built on the standard library's list and
    // cascaded by an object-level method: a nested recursive method over the opaque `List`, or
    // a quote inside a fold's lambda, trips the compiler's `wildApprox` assertion.
    val exactCases = statusCases(declared.filter(_.status.present).stdlib, code0, raise)
    val rangeCases = rangeCasesOf(declared.filter(_.range).stdlib, code0, raise)
    val dispatch: Term of Nothing = cascade(exactCases ++ rangeCases, undeclared)

    ' {
        if $status0.category != Http.Status.Category.Successful then $dispatch
      }

  // The inline entry points called from `Api.Response.record()`/`tuple()`, which supply the
  // response body already read as JSON, with the givens the send needs bound at the call site
  transparent inline def record(inline self: Api.Response, json: Json): Any =
    ${recordMacro('self, 'json)}

  transparent inline def tuple(inline self: Api.Response, json: Json): Any =
    ${tupleMacro('self, 'json)}

  // `Api.Response.record()`: the response, read as JSON by `call`, becomes a `Record` refined
  // with the schema's properties, built over `Api.Records` with the expansion polyvinyl makes
  // of the schema's fields
  def recordMacro(self: Term of Api.Response, json: Term of Json)(using Quotes): Term =

    val (pointer, source) = jsonResponse(self, t"record()")
    val (fields, many) = responseMember(source, pointer, t"record()")
    val target = '{Api.Records}

    val (refined, transform) =
      Specification.recordExpansion[Json, Json.Provider, Json.Provider.Error](target, fields)

    refined.absolve match
      case '[type refined <: Record; refined] =>
        if many then
          val tactic = providerTactic(m"reading a response with record()")
          '{Universal.cast[List[refined]](Api.Records.list($json, $transform)(using $tactic))}
        else
          '{Universal.cast[refined](Api.Records.build($json, $transform))}

  // `Api.Response.tuple()`: as `record()`, as a named tuple read eagerly
  def tupleMacro(self: Term of Api.Response, json: Term of Json)(using Quotes): Term =

    val (pointer, source) = jsonResponse(self, t"tuple()")
    val (fields, many) = responseMember(source, pointer, t"tuple()")
    val target = '{Api.Records}

    val (tuple, make) =
      Specification.tupleExpansion[Json, Json.Provider, Json.Provider.Error](target, fields)

    tuple.absolve match
      case '[type tuple <: NamedTuple.AnyNamedTuple; tuple] =>
        if many then
          val tactic = providerTactic(m"reading a response with tuple()")

          ' {
              Universal.cast[List[tuple]]
                ( Api.Records.repeated(t"", $json)(using $tactic).map($make(_)) )
            }
        else
          '{Universal.cast[tuple]($make($json))}

  // The `Tactic` through which an array response's elements are read, found where the macro is
  // expanded: an array response which is not an array fails through it
  private def providerTactic(reading: Message): Macro[Tactic[Json.Provider.Error]] =
    Term.summon[Tactic[Json.Provider.Error]].or:
      halt(m"$reading; a `Tactic[Json.Provider.Error]` is needed")

  // Compile-time check that `value` structurally matches the response schema.
  private def conformsTo(using Quotes)(value: Type, schema: JsonSchema): Unit =
    def simpleName(tpe: Type): Text = tpe.dealias.symbol.lay(t"")(_.name)

    def listElement(tpe: Type): Optional[Type] = tpe match
      case Type.Applied(_, element) if tpe <:< Type[List[Any]] => element
      case _                                                   => Unset

    def componentName(pointer: JsonPointer): Text = pointer.encode.cut(t"/").last

    def caseClass(tpe: Type): Boolean = tpe.symbol match
      case Symbol.Class(symbol) => symbol.caseClass
      case _                    => false

    def ok(value: Type, schema: JsonSchema): Boolean = schema match
      case ref: JsonSchema.Ref   => simpleName(value) == componentName(ref.pointer)
      case _: JsonSchema.String  => value =:= Type[Text]
      case _: JsonSchema.Integer => value =:= Type[Int] || value =:= Type[Long]
      case _: JsonSchema.Number  => value =:= Type[Double] || value =:= Type[Float]
      case _: JsonSchema.Boolean => value =:= Type[Boolean]
      case _: JsonSchema.Object  => caseClass(value)

      case array: JsonSchema.Array =>
        listElement(value).lay(false): element => array.items.lay(true)(ok(element, _))

      case _ => true

    if !ok(value, schema) then halt(m"${value.show} does not conform to the response schema")

  // The inline entry point called from `Api.Response.call`: a splice cannot appear
  // as a mid-body statement in an inline method, so the macro is wrapped here.
  transparent inline def check[value](inline self: Api.Response): Unit =
    ${conform[value]('self)}

  // Compile-time only: verify `value` conforms to the endpoint's response
  // schema. The actual send and decode happen in inline code in `Api.Response.call`
  // (where `value` is concrete), so this returns `Unit`. The raw `Http.Response`
  // and `Json` targets bypass the schema check.
  def conform[value: Lucid](self: Term of Api.Response): Macro[Unit] =
    val valueType = Type[value]

    val members = (refinements(self.tpe) ++ refinements(self.tpe.widen)).to(Map)
    val transport = members(t"Transport")

    // The raw response, the carrier itself and `Unit` bypass the schema check
    val raw =
      valueType =:= Type[Http.Response] ||
        valueType =:= Type[Unit] ||
        transport.let(valueType =:= _).or(false)

    if !raw then

      val pointer =
        members(t"Result").lay(halt(m"missing response schema pointer"))(stringOf(_))

      // `Nothing` is what is inferred when the type wanted where the call is written is not
      // the type the response is construed as. That is most often because nothing in scope
      // construes the response at all, so that it is the raw `Http.Response`: the fault is then
      // the missing `Construable`, and not a schema which `Nothing` does not conform to.
      if valueType =:= Type[Nothing] then
        val verb = members(t"Verb").lay(t"")(stringOf(_))
        val locus = members(t"Locus").lay(t"")(stringOf(_))

        val media =
          pointer.cut(t"/content/").last.cut(t"/schema").head.sub(t"~1", t"/").sub(t"~0", t"~")

        if transport.let(_ =:= Type[Http.Response]).or(false) then
          val advice = construableAdvice(media)

          halt:
            m"""
              the $media response of $verb $locus cannot be read as the type which is wanted
              here, because nothing in scope construes it; $advice
            """
        else
          val carrier = transport.lay(t"its carrier")(_.short)

          halt:
            m"""
              the $media response of $verb $locus is construed as $carrier, which is not the
              type which is wanted here; give the type which the response is to be read as, as
              `call[Type]()`
            """

      val source =
        members(t"Form").lay(halt(m"missing spec source"))(stringOf(_))

      conformsTo(valueType, resolveSchema(source, pointer))

    '{()}

// The URL decoding the generated code performs on a value the macro has already validated at
// expansion: gated by `Unsafe` (which the macro supplies) rather than discharged by a spliced
// `unsafely`, whose context function a quote cannot match under capture checking.
def unsafeHttpUrl(text: Text)(using erased unsafe: Unsafe): HttpUrl = unsafely(text.as[HttpUrl])
