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
package embarcadero


import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gesticulate.*
import gossamer.*
import prepositional.*
import rudiments.at
import spectacular.*
import vacuous.*

// A namespace for OCI document types whose natural names are too generic to live at the
// top level of the `soundness` package: `Oci.Manifest` would otherwise clash with
// revolution's JAR `Manifest`.
object Oci:
  // The two forms an image's config blob can take, distinguished on the wire by the
  // config descriptor's media type: the classic runtime image config, and the Wasm
  // artifact config. Everything above the config blob — the manifest, the index, the
  // image layout — is shared between them.
  type Config = Image.Config | WasmConfig

  // An OCI image manifest: a descriptor for the config blob plus the ordered list of
  // layer descriptors. `schemaVersion` is always `2`.
  case class Manifest
    ( schemaVersion: Int,
      mediaType:     MediaType,
      config:        Descriptor,
      layers:        List[Descriptor],
      annotations:   Optional[Map[Text, Text]] = Unset )
  derives Discernible

  // OciError → Oci.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case MissingLayout extends Reason(1)
      case UnsupportedLayout(version: Text) extends Reason(2)
      case MissingIndex extends Reason(3)
      case MissingBlob(digest: Digest) extends Reason(4)
      case DigestMismatch(expected: Digest, actual: Digest) extends Reason(5)

      // `blob` is the digest of a blob, or the name of one of the layout's two documents
      // (`oci-layout`, `index.json`), which have no digest: so it is text.
      case InvalidBlob(blob: Text, detail: Text) extends Reason(6)

      case UnsupportedDigest(algorithm: Text) extends Reason(7)
      case NoManifest extends Reason(8)
      case WriteUnsupported extends Reason(9)
      case MalformedDigest(text: Text) extends Reason(10)

    given communicable: Reason is Communicable =
      case Reason.MissingLayout =>
        m"the archive does not contain an oci-layout marker"

      case Reason.UnsupportedLayout(version) =>
        m"the image layout version $version is not supported"

      case Reason.MissingIndex =>
        m"the archive does not contain an index.json document"

      case Reason.MissingBlob(digest) =>
        m"the blob $digest is not present in the archive"

      case Reason.DigestMismatch(expected, actual) =>
        m"the blob addressed as $expected has the digest $actual"

      case Reason.InvalidBlob(blob, detail) =>
        m"the blob $blob could not be interpreted: $detail"

      case Reason.UnsupportedDigest(algorithm) =>
        m"the digest algorithm $algorithm is not supported"

      case Reason.NoManifest =>
        m"the image index lists no manifests"

      case Reason.WriteUnsupported =>
        m"OCI image archives cannot be opened for writing"

      case Reason.MalformedDigest(text) =>
        m"$text is not a digest, which is an algorithm and an encoded value, as sha256:<hex>"

  case class Error(reason: Oci.Error.Reason)(using Diagnostics)
  extends fulminate.Error(113, 1, reason.number)
    ( m"the OCI image archive could not be read because $reason" )

  object Digest:
    // The grammar of the image specification: an algorithm of lower-case components, a colon,
    // and the encoded value.
    private val grammar: String = "[a-z0-9]+(?:[+._-][a-z0-9]+)*:[a-zA-Z0-9=_-]+"

    // The digest a text states, where it states one. The two registered algorithms have an
    // encoding of their own, lower-case hexadecimal of a fixed length, which is checked too;
    // any other algorithm is held to the grammar alone.
    def parse(text: Text): Optional[Digest] =
      if !text.s.matches(grammar) then Unset else
        val colon = text.s.indexOf(':')
        val algorithm = text.s.substring(0, colon).nn.tt
        val encoded = text.s.substring(colon + 1).nn

        val valid = algorithm match
          case t"sha256" => encoded.matches("[a-f0-9]{64}")
          case t"sha512" => encoded.matches("[a-f0-9]{128}")
          case _         => true

        if valid then Digest(algorithm, encoded.tt) else Unset

    def apply(text: Text): Digest raises Oci.Error =
      parse(text).or(abort(Oci.Error(Error.Reason.MalformedDigest(text))))

    given showable: Digest is Showable = _.text

    // The literal which would make it, so that it is not mistaken for text.
    given inspectable: Digest is Inspectable = digest => t"""oci"${digest.text}""""
    given encodable: Digest is Encodable in Text = _.text

    given decodable: (tactic: Tactic[Oci.Error])
    =>  ( (Digest is Decodable in Text)^{tactic} ) =

      Digest(_)

  // The digest which addresses a blob: the algorithm which made it and its encoded value,
  // written `sha256:<hex>`. One is made by hashing a blob, by decoding text which is checked
  // against the grammar, or as a literal, `oci"sha256:…"`, which is checked when it is compiled;
  // so any `Digest` is well-formed, and text which is not a digest cannot stand for one.
  case class Digest private[embarcadero] (algorithm: Text, encoded: Text) derives Discernible:
    def text: Text = t"$algorithm:$encoded"

  object Image:
    import scala.caps
    import anticipation.*
    import aperture.*
    import bitumen.*
    import contingency.*
    import distillate.*
    import fulminate.*
    import gesticulate.*
    import gossamer.*
    import hieroglyph.*, codepages.utf8Codepage
    import jacinta.*
    import murmuration.has
    import pneumatic.*
    import prepositional.*
    import rudiments.map
    import rudiments.{each, head}
    import spectacular.*
    import turbulence.*
    import vacuous.*
    import wisteria.*
    import zephyrine.*

    // Anchored here so `data.open[Image]()` resolves with no import. Opening a filesystem
    // *path* as an image (`path.open[Image]`) lives in the JVM-only source set.
    given dataOpenable
    :   ( ociTactic: Tactic[Oci.Error], tarTactic: Tactic[Tar.Error],
          streamTactic: Tactic[Truncation.Error] )
    =>  ( Image.DataOpenable^{ociTactic, tarTactic, streamTactic} ) =
      Image.DataOpenable()

    // Assembles an image from its layers and optional runtime configuration,
    // computing the config blob, manifest and index (with all digests/sizes).
    def apply
      ( layers:       List[Layer],
        config:       Optional[ContainerConfig] = Unset,
        architecture: Text                      = t"amd64",
        os:           Text                      = t"linux",
        annotations:  Optional[Map[Text, Text]] = Unset )
    :   Image =

      val imageConfig =
        Image.Config
          ( architecture = architecture,
            os           = os,
            rootfs       = RootFs(t"layers", layers.map(_.diffId)),
            config       = config )

      assemble
        ( layers,
          imageConfig,
          render(imageConfig),
          media"application/vnd.oci.image.config.v1+json",
          annotations )

    // Assembles a Wasm OCI Artifact: a single, uncompressed `application/wasm` layer
    // carrying `component`, under a config blob that names the WASI generation and the
    // Component Model interfaces the component exports and imports. The manifest, index
    // and archive are the ordinary OCI ones — only the two media types and the shape of
    // the config document distinguish this from an image with a filesystem.
    def wasm
      ( component:    Data,
        exports:      List[Text]                = Nil,
        imports:      List[Text]                = Nil,
        target:       Optional[Text]            = Unset,
        architecture: Text                      = t"wasm",
        os:           Text                      = t"wasip2",
        annotations:  Optional[Map[Text, Text]] = Unset )
    :   Image =

      val layer = Layer.blob(component, media"application/wasm")

      val wasmConfig =
        WasmConfig
          ( architecture = architecture,
            os           = os,
            layerDigests = List(layer.digest),
            component    = WasmComponent(exports, imports, target) )

      assemble
        ( List(layer),
          wasmConfig,
          render(wasmConfig),
          media"application/vnd.wasm.config.v0+json",
          annotations )

    // The assembly shared by every artifact form: descriptor the config blob, wrap it and
    // the layers in a manifest, and name that manifest from a single-entry index.
    private def assemble
      ( layers:      List[Layer],
        config:      Oci.Config,
        configBytes: Data,
        configType:  MediaType,
        annotations: Optional[Map[Text, Text]] )
    :   Image =

      val configDescriptor = descriptorOf(configType, configBytes)

      val manifestType = media"application/vnd.oci.image.manifest.v1+json"

      val manifest =
        Oci.Manifest(2, manifestType, configDescriptor, layers.map(_.descriptor), annotations)

      val manifestBytes      = render(manifest)
      val manifestDescriptor = descriptorOf(manifestType, manifestBytes)

      val indexType  = media"application/vnd.oci.image.index.v1+json"
      val index      = Index(2, indexType, List(manifestDescriptor))
      val indexBytes = render(index)

      Image(layers, config, configBytes, configDescriptor, manifest, manifestBytes,
          manifestDescriptor, index, indexBytes)

    // ImageConfig → Image.Config
    // An OCI image config document (media type `MediaType.config`). It records the
    // target platform, the rootfs `diff_id` chain, and the optional runtime
    // configuration and build history.
    case class Config
      ( architecture: Text,
        os:           Text,
        rootfs:       RootFs,
        config:       Optional[ContainerConfig] = Unset,
        history:      Optional[List[History]]   = Unset,
        created:      Optional[Text]            = Unset,
        author:       Optional[Text]            = Unset )
    derives Discernible

    // ImageHandle → Image.Handle
    // The scoped capability provided by opening an oci-archive as `Image`:
    // `path.open[Image]()`. The entries are materialized from bitumen's sequential reader,
    // and blobs are found by name through an index of them; their memoized bodies are
    // retained for the scope's duration, the flat cost of TAR's sequentiality. Archives written
    // by `Image.archive` place `index.json` before the blobs, so the metadata path is cheap.
    class Handle private[embarcadero] (entries: List[Tar.Entry])
    extends caps.ExclusiveCapability:

      // Each file entry's body by name, indexed once: the entries are held for the handle's
      // lifetime anyway, so a lookup need not walk them. Where a name recurs, the first entry wins,
      // as a search of the list would find it.
      private val bodies: Registry.Shared[Text, Archive.Body] = Registry.Shared()

      entries.each:
        case file: Tar.Entry.File =>
          bodies(_.establish(file.entryName)(file.data))

        case _ =>
          ()

      // The body of the blob addressed by a canonical `sha256:<hex>` digest: its stored
      // (for layers: compressed) chunks — undecoded and unverified.
      private def body(digest: Digest)(using Tactic[Oci.Error]): Archive.Body =
        if digest.algorithm != t"sha256"
        then abort(Oci.Error(Oci.Error.Reason.UnsupportedDigest(digest.algorithm)))

        val name = t"blobs/sha256/${digest.encoded}"

        bodies(_.at(name)).or(abort(Oci.Error(Oci.Error.Reason.MissingBlob(digest))))

      // The blob addressed by a canonical `sha256:<hex>` digest, as a stream of its stored
      // (for layers: compressed) chunks — undecoded and unverified. (An explicit `Tactic`
      // rather than `raises` sugar: a fresh capability in a context-function result cannot
      // flow to a forwarding caller.)
      def blob(digest: Digest)(using Tactic[Oci.Error]): (Stream[Data] over Credit)^ =
        body(digest).stream

      // The decoded top-level index, after validating the `oci-layout` marker.
      def index(using Tactic[Oci.Error]): Index =
        val layoutBytes = document(t"oci-layout", Oci.Error.Reason.MissingLayout)

        val layout = decode(t"oci-layout"):
          given tactic: Tactic[Hazard] = Tactic.Throw()
          layoutBytes.read[Json].as[OciLayout]

        if !layout.imageLayoutVersion.s.startsWith("1.")
        then abort(Oci.Error(Oci.Error.Reason.UnsupportedLayout(layout.imageLayoutVersion)))

        val indexBytes = document(t"index.json", Oci.Error.Reason.MissingIndex)

        decode(t"index.json"):
          given tactic: Tactic[Hazard] = Tactic.Throw()
          indexBytes.read[Json].as[Index]

      // The index's first manifest, or the one a descriptor selects; the manifest blob is
      // digest-verified against its descriptor before decoding.
      def manifest(using Tactic[Oci.Error]): Oci.Manifest =
        val descriptor =
          index.manifests.head.or(abort(Oci.Error(Oci.Error.Reason.NoManifest)))

        manifest(descriptor)

      def manifest(descriptor: Descriptor)(using Tactic[Oci.Error]): Oci.Manifest =
        val bytes = verified(descriptor)

        decode(descriptor.digest.text):
          given tactic: Tactic[Hazard] = Tactic.Throw()
          bytes.read[Json].as[Oci.Manifest]

      // The decoded image config for a manifest (by default, the first).
      def imageConfig(using Tactic[Oci.Error]): Image.Config = imageConfig(manifest)

      def imageConfig(manifest: Oci.Manifest)(using Tactic[Oci.Error]): Image.Config =
        val bytes = verified(manifest.config)

        decode(manifest.config.digest.text):
          given tactic: Tactic[Hazard] = Tactic.Throw()
          bytes.read[Json].as[Image.Config]

      // The decoded Wasm artifact config for a manifest (by default, the first).
      def wasmConfig(using Tactic[Oci.Error]): WasmConfig = wasmConfig(manifest)

      def wasmConfig(manifest: Oci.Manifest)(using Tactic[Oci.Error]): WasmConfig =
        val bytes = verified(manifest.config)

        decode(manifest.config.digest.text):
          given tactic: Tactic[Hazard] = Tactic.Throw()
          bytes.read[Json].as[WasmConfig]

      // The decoded config blob for a manifest (by default, the first), in whichever form the
      // config descriptor's media type says it takes. This is the entry point for a reader
      // that does not already know which kind of artifact it has opened — a runtime deciding
      // whether to unpack a rootfs or instantiate a component.
      def config(using Tactic[Oci.Error]): Oci.Config = config(manifest)

      def config(manifest: Oci.Manifest)(using Tactic[Oci.Error]): Oci.Config =
        if manifest.config.mediaType == media"application/vnd.wasm.config.v0+json"
        then wasmConfig(manifest)
        else imageConfig(manifest)

      // A layer's stored blob, verbatim: for OCI layers, the gzip-compressed tar.
      def compressed(descriptor: Descriptor)(using Tactic[Oci.Error])
      :   (Stream[Data] over Credit)^ =

        blob(descriptor.digest)

      // A layer's content as the uncompressed tar byte stream, decompressing according to
      // the descriptor's media type; unrecognised types stream verbatim.
      def layer(descriptor: Descriptor)(using tactic: Tactic[Oci.Error])
      :   (Stream[Data] over Credit)^ =

        if !descriptor.mediaType.suffixes.has(Media.Suffix.Gzip) then compressed(descriptor) else
          // A layer which does not decompress is reported, as it is read, as an invalid blob.
          // The stream retains the tactic it reports through, so that tactic is made here,
          // from this method's: a `mitigate` block has a result of the one type, which a new
          // stream cannot be.
          given Tactic[pneumatic.Compression.Error] = tactic.contramap: error =>
            val reason = Oci.Error.Reason.InvalidBlob(descriptor.digest.text, error.message.text)
            Oci.Error(reason)(using error.diagnostics)

          compressed(descriptor).decompress[Gzip]

      // A blob gathered eagerly and checked against its descriptor's digest and size — the
      // opt-in verified path, since checking a stream would force draining it.
      def verified(descriptor: Descriptor)(using Tactic[Oci.Error]): Data =
        val bytes = body(descriptor.digest).memoize
        val digest = sha256(bytes)

        if digest != descriptor.digest
        then abort(Oci.Error(Oci.Error.Reason.DigestMismatch(descriptor.digest, digest)))

        if bytes.length.toLong != descriptor.size
        then abort:
          Oci.Error:
            Oci.Error.Reason.InvalidBlob
              ( descriptor.digest.text,
                t"its size is ${bytes.length}, not ${descriptor.size}" )

        bytes

      // The gathered bytes of a named top-level document (`oci-layout` or `index.json`).
      private def document(name: Text, reason: Oci.Error.Reason)(using Tactic[Oci.Error]): Data =
        val body = bodies(_.at(name)).or(abort(Oci.Error(reason)))
        body.memoize

      // Runs a JSON decode, translating any failure — parse, JSON or media-type errors,
      // thrown under the call site's `throwUnsafely` — to an `InvalidBlob` on the given
      // label. The decoder is derived under a throwing strategy because the derivation's
      // codec thunks cannot capture a scoped tactic capability.
      private def decode[doc](label: Text)(body: => doc)(using Tactic[Oci.Error]): doc =
        try body catch case error: fulminate.Error =>
          abort(Oci.Error(Oci.Error.Reason.InvalidBlob(label, error.message.text)))

    // ImageDataOpenable → Image.DataOpenable
    // A named class rather than an anonymous given instance, for the reasons documented on
    // galilei's `FileOpenable`. Opening in-memory `Data` as an OCI image; opening a filesystem
    // *path* (`ImageOpenable`) lives in the JVM-only source set. Read-only for now.
    class DataOpenable(using Tactic[Oci.Error], Tactic[Tar.Error], Tactic[Truncation.Error])
    extends Openable:

      type Self = Data
      type Form = Image
      type Operand = Nothing
      type Result = Image.Handle

      def open[grants <: Grant, result]
        ( value: Data, mode: Mode granting grants, flags: List[Nothing] )
        ( block: ((Image.Handle & Granting[grants])^) ?=> result )
      :   result =

        if mode.atoms.has(Write) then abort(Oci.Error(Oci.Error.Reason.WriteUnsupported))

        block
          ( using new Image.Handle
              ( Tarfile.read(value.stream).to[List] )
            with Granting[grants] {} )

  case class Image
    ( layers:             List[Layer],
      config:             Oci.Config,
      configBytes:        Data,
      configDescriptor:   Descriptor,
      manifest:           Oci.Manifest,
      manifestBytes:      Data,
      manifestDescriptor: Descriptor,
      index:              Index,
      indexBytes:         Data ):
    import anticipation.*
    import bitumen.*
    import distillate.*
    import gossamer.*
    import hieroglyph.*, codepages.utf8Codepage
    import hypotenuse.*
    import prepositional.*
    import rudiments.map
    import serpentine.*
    import spectacular.*
    import symbolism.*
    import vacuous.*

    // The config blob narrowed to whichever form it takes; each is `Unset` for an image of
    // the other kind, so a caller that knows which it built can read the typed document
    // without a match.
    def imageConfig: Optional[Image.Config] = config.only { case config: Image.Config => config }
    def wasmConfig: Optional[WasmConfig] = config.only { case config: WasmConfig => config }

    // Every blob in the image, as `(digest, bytes)` pairs: the config, each layer,
    // and the manifest.
    def blobs: List[(Digest, Data)] =
      val layerBlobs = layers.map: layer => (layer.digest, layer.blob)

      List((configDescriptor.digest, configBytes)) +
        layerBlobs +
        List((manifestDescriptor.digest, manifestBytes))

    // The complete image serialised as an OCI image-layout tar (an "oci-archive"):
    // an `oci-layout` marker, the `index.json`, and every blob under
    // `blobs/sha256/`. Suitable for `ctr images import`, `podman load`, or
    // `skopeo copy oci-archive:…`.
    def archive: Tarfile =
      def entry(path: Relative on Tar, content: Data): Tar.Entry =
        Tar.Entry.File
          ( path  = path,
            mode  = UnixMode(),
            user  = UnixUser(0),
            group = UnixGroup(0),
            mtime = 0.bits.u32,
            data  = Archive.Body(content) )

      val layoutEntry = entry(? / "oci-layout", t"""{"imageLayoutVersion":"1.0.0"}""".in[Data])
      val indexEntry  = entry(? / "index.json", indexBytes)

      val blobEntries: List[bitumen.Tar.Entry] = blobs.map: (digest, content) =>
        // The digest is one this image computed, in hexadecimal, so it is a valid name.
        entry(contingency.unsafely(? / "blobs" / "sha256" / digest.encoded), content)

      Tarfile(List(layoutEntry, indexEntry) + blobEntries)

  // An OCI image index: the top-level `index.json` of an image layout, listing one or
  // more manifest descriptors.
  case class Index
    ( schemaVersion: Int,
      mediaType:     MediaType,
      manifests:     List[Descriptor],
      annotations:   Optional[Map[Text, Text]] = Unset )
  derives Discernible

  // A single image layer. A layer carries two distinct digests: the `diff_id` is the
  // SHA-256 of the *unstored* content (recorded in the image config's `rootfs.diff_ids`),
  // while the descriptor's `digest` is the SHA-256 of the blob as actually stored
  // (recorded in the manifest), alongside its `size`. For a filesystem layer those differ,
  // because storage compresses; for an uncompressed blob layer they coincide.
  object Layer:
    import anticipation.*
    import bitumen.*
    import gesticulate.*
    import pneumatic.*
    import turbulence.*
    import zephyrine.*

    // A filesystem layer built from a `bitumen.Tarfile`, stored gzip-compressed.
    def apply(tar: Tarfile): Layer =
      lazy val raw = tar.source[Data].memoize
      new Layer(raw, raw.compress[Gzip], media"application/vnd.oci.image.layer.v1.tar+gzip")

    // A layer whose content is a single opaque blob, stored verbatim and typed by its own
    // media type — the form a Wasm OCI artifact uses for its `application/wasm` component.
    // With no compression step, `diffId` and `digest` are the same value.
    def blob(data: Data, mediaType: MediaType): Layer = new Layer(data, data, mediaType)

  class Layer private (raw0: => Data, blob0: => Data, mediaType: MediaType):
    import anticipation.*

    lazy val raw:        Data       = raw0
    lazy val blob:       Data       = blob0
    lazy val diffId:     Digest     = sha256(raw)
    lazy val digest:     Digest     = sha256(blob)
    lazy val descriptor: Descriptor = Descriptor(mediaType, digest, blob.length.toLong)

  // An OCI content descriptor: a typed, digest-addressed pointer to a blob. `digest`
  // is the `sha256:<hex>` of the (possibly compressed) blob and `size` its byte
  // length.
  //
  // Note: the spec also permits a `platform` member on index entries (for
  // multi-architecture images). It is omitted here pending multi-arch index
  // support, which will need an explicitly-derived `Encodable`/`Decodable` given to
  // stay within the inline-derivation depth limit.
  case class Descriptor
    ( mediaType:   MediaType,
      digest:      Digest,
      size:        Long,
      annotations: Optional[Map[Text, Text]] = Unset,
      urls:        Optional[List[Text]]      = Unset )
  derives Discernible

  // One entry in an image config's `history` array, describing how a layer (or an
  // empty change) was produced.
  case class History
    ( created:     Optional[Text]    = Unset,
      created_by:  Optional[Text]    = Unset,
      author:      Optional[Text]    = Unset,
      comment:     Optional[Text]    = Unset,
      empty_layer: Optional[Boolean] = Unset )
  derives Discernible

  // The `rootfs` member of an image config: the ordered list of layer `diff_id`s
  // (digests of the *uncompressed* layer tarballs). `type` is always `"layers"`.
  case class RootFs(`type`: Text, diff_ids: List[Digest]) derives Discernible

  // The execution parameters embedded in an image config (its `config` member).
  // The field names are capitalised to match the wire format inherited from the
  // Docker image spec. All fields are optional and omitted when unset.
  case class ContainerConfig
    ( User:       Optional[Text]            = Unset,
      Env:        Optional[List[Text]]      = Unset,
      Entrypoint: Optional[List[Text]]      = Unset,
      Cmd:        Optional[List[Text]]      = Unset,
      WorkingDir: Optional[Text]            = Unset,
      Labels:     Optional[Map[Text, Text]] = Unset,
      StopSignal: Optional[Text]            = Unset )
  derives Discernible

  // A Wasm artifact config document (media type `application/vnd.wasm.config.v0+json`): the
  // config blob of a Wasm OCI Artifact. It stands where an `Image.Config` would, but describes
  // a component rather than a filesystem — there is no `rootfs`, because there are no layers
  // to stack. `layerDigests` names the single `application/wasm` blob directly, and
  // `component` states the interfaces it needs.
  //
  // `architecture` is `"wasm"` and `os` names the WASI generation (`"wasip1"`, `"wasip2"`,
  // `"wasip3"`). A container runtime dispatches on those two fields to recognise that an
  // artifact is a Wasm workload at all, rather than a rootfs to hand to `runc`.
  case class WasmConfig
    ( created:      Optional[Text]          = Unset,
      author:       Optional[Text]          = Unset,
      architecture: Text                    = t"wasm",
      os:           Text                    = t"wasip2",
      layerDigests: List[Digest],
      component:    Optional[WasmComponent] = Unset )
  derives Discernible

  // The `component` member of a Wasm artifact config: the Component Model interfaces the
  // component exports and imports, and — where it targets a standard world, such as
  // `wasi:http/proxy@0.2.0` — the name of that world. The Wasm OCI Artifact layout requires
  // this member for `wasip2` artifacts, and it is what lets a host decide, before fetching
  // the component itself, whether it can satisfy the capabilities the workload asks for.
  case class WasmComponent
    ( exports: List[Text],
      imports: List[Text],
      target:  Optional[Text] = Unset )
  derives Discernible
