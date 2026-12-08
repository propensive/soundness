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
package stratiform

import java.util as ju

import anticipation.*
import rudiments.{Mutex, each, exists, map, head}
import contingency.*
import distillate.*
import gossamer.*
import turbulence.*
import vacuous.*

// The schema-resolution engine of TEL §8.2, turning a pragma's schema
// identification into a composed schema through the resolution steps:
//
//   0. embedded-schema lookup (an inline schema beneath the pragma, or
//      a self-contained BinTEL container)
//   1. built-in lookup — the `tels` meta-schema, matched by its pinned
//      coordinate `specification.tel/tels:2.1.0` or its signature (or
//      by those of the earlier `tels:2.0.0`, which it extends),
//      without network access
//   2. content-addressed store lookup (tel schema cache, LIRA store, …)
//   3. library lookup (schema documents already in hand)
//   4. LIRA resolution, through the `Tels.Resolution.Delegate` SPI
//   5. failure, naming the deepest step attempted
//
// Every retrieved schema body is signature-verified: the schema's
// recomputed signature (base plus the pragma's selected layers, in
// order) must match the pragma's claimed signature byte-for-byte.
// Bare references (no selector, no signature) resolve only against a
// store's local reference entries, by design.
object SchemaResolver:
  import Tels.Resolution.{Error as ResolutionError, Step, Delegate}
  import ResolutionError.Reason

  // The built-in `tels` meta-schema's composed signature: the BASE-256
  // palimpsest of `SchemaSignature.fromDocument` over the canonical
  // tels.tel source. Pinned as a golden value, and recomputed from the
  // corpus by the test suite.
  val telsSignature: Text = t"şῩưȉιȈrίvỳқȧ7sƨşįḡẙƝVΩЗẅĥṽӫΊſlҚæơ"

  // The signature of the earlier revision, `tels:2.0.0` (§8.2): a document which pins it, by
  // coordinate or by signature, is still answered by the built-in, which extends that
  // revision only by appended optional members.
  val telsEarlierSignature: Text = t"ÔŀưḞ2żbτȚÆAĄſЬMẍỳϋῩJλḤӛ3ñẉḢkŻẋzǓĥ"

  // The built-in `acceptance` schema's signature (BinTEL §8.4), pinned
  // the same way over the canonical acceptance.tel; recognised at step 1
  // alongside `tels`, so that a peer can parse an acceptance before any
  // schema has been exchanged.
  val acceptanceSignature: Text = Tel.Acceptance.signature

  // The step-1 table: each built-in schema's pinned coordinate, its
  // signature, and the `Tels` value that answers for it.
  val builtins: List[(Tel.Pragma.Reference, Text, Tels)] =
    List
      ( (Tel.Pragma.Reference.tels, telsSignature, Tels.Axiom.tels),
        (Tel.Pragma.Reference.telsEarlier, telsEarlierSignature, Tels.Axiom.tels),
        (Tel.Pragma.Reference.acceptance, acceptanceSignature, Tels.Axiom.acceptance) )

  // A resolution outcome: the schema composed with the pragma's layer
  // selection; its source document (`Unset` for the built-in axiom);
  // the signature identity under which it was matched and is cached;
  // and the step that answered.
  case class Resolved(schema: Tels, document: Optional[Tel], signature: Data, step: Step)

  // What resolution needs of a library document: its base hash, and each layer's name and hash,
  // under the axiom they were computed with. They are pure functions of the document, which is
  // immutable, so they are computed once per document rather than on every resolution. Only
  // names and hashes are kept, nothing referring back to the document, so the document remains
  // collectable as the weak key it is memoised under.
  private case class Fingerprint(axiom: Tels, base: Data, layers: List[(Text, Data)]):
    // Hash 0 alone occupies the first `cadence.initial` bytes of a palimpsest body, so a document
    // none of whose hashes begins with those bytes of `signature` cannot decode it.
    def admits(signature: Data): Boolean =
      val initial = SchemaSignature.cadence.initial

      signature.length < initial || (base :: layers.map(_(1))).exists: (hash: Data) =>
        hash.length >= initial && (0 until initial).forall: index =>
          hash.readUnchecked(index) == signature.readUnchecked(index)

  // Keyed by identity, since `Tel` does not override `equals`.
  private val fingerprints: ju.WeakHashMap[Tel, Fingerprint] = ju.WeakHashMap()
  private val mutex: Mutex = Mutex()

  private def fingerprint(document: Tel, axiom: Tels)
    ( using Tactic[Bintel.Error], Tactic[Tel.Error] )
  :   Fingerprint =

    val cached = mutex(fingerprints.get(document))

    if cached != null && Universal.eq(cached.nn.axiom, axiom) then cached.nn else
      val schema = document.as[Tels]
      val components = SchemaSignature.componentHashes(document, axiom)

      // The frozen hashes are paired on the stdlib view, as in `accept` below.
      val layers =
        schema.layers.stdlib.map(_.name).zip(components(1).stdlib).to(List)

      val result = Fingerprint(axiom, components(0), layers)
      mutex(fingerprints.put(document, result))
      result

  // Step 0 for a TEL document (§8.4): the schema an inline schema's `body`
  // defines, composed with every layer it declares, in declaration order.
  // The body is interpreted exactly as a schema document under the built-in
  // `tels`, so the signature is that of the same schema written in a file of
  // its own. A body which is not a valid schema raises the ↯/t.3 or ↯/t.2
  // error it triggers, and the document then has no document schema.
  def inlineSchema(body: Tel): Resolved raises Tel.Error raises Bintel.Error =
    val axiom = Tels.Axiom.tels
    val root = Universal.cast[Tel.Element.Node](Tel.Type.assign(body, axiom))
    val composed = Tels.Validation.validate(body.as[Tels])

    Resolved(composed, body, SchemaSignature.fromElement(root, axiom), Step.Embedded)

  def resolve
    ( pragma:   Tel.Pragma,
      stores:   List[Tels.Resolution.Store]      = List(),
      library:  List[Tel]                        = List(),
      delegate: Optional[Tels.Resolution.Delegate] = Unset,
      embedded: Optional[(Data, Data)]           = Unset,
      axiom:    Tels                             = Tels.Axiom.tels )
  :   Resolved raises Tel.Error raises Bintel.Error raises ResolutionError =

    val selection = pragma.layers
    val claimed: Optional[Data] = pragma.signature.let(Base256.decode(_))
    val identifier = pragma.reference.let(_.text).or(pragma.signature).or(t"<unidentified>")

    // Compose, verify and identify a candidate schema document. The
    // recomputed signature over the base plus the selected layers is
    // the candidate's identity; a claimed pragma signature must agree.
    def accept(tel: Tel, step: Step): Resolved =
      val schema = tel.as[Tels]
      val composed = Tels.Validation.validate(schema, selection)

      claimed.let: signature =>
        SchemaSignature.verifySelection(tel, schema, axiom, selection, signature)

      val components = SchemaSignature.componentHashes(tel, axiom)
      val chosen = Tels.Layers.select(schema, selection)
      val names = schema.layers.stdlib.map(_.name)

      // Frozen `Data` elements do not survive the generic `zip`/`to[Map]` pair (the
      // rebuilt element type loses its `^{}`), so the name-to-hash index is built on
      // the stdlib view.
      val byName = names.zip(components(1).stdlib).toMap

      // `Tels.Layers.select` above has already aborted on any name the schema does
      // not declare, so the lookup cannot miss; the `abort` restates that reason.
      val chosenHashes: List[Data] = selection.map: name =>
        byName.getOrElse(name, abort(ResolutionError(Reason.UnknownLayer(name))))

      val identity = SchemaSignature.encode(components(0) :: chosenHashes)

      Resolved(composed, tel, identity, step)

    var result: Optional[Resolved] = Unset

    // Step 0: an inline schema (§8.4). The document carries its schema, so
    // nothing is looked up, and any reference or layer selection beside it is
    // ignored (↯/t.1.27). A claimed pragma signature must be the composed
    // signature of the schema body, which the parser reports as ↯/t.1.28.
    pragma.body.let: body =>
      val resolved = inlineSchema(body)

      claimed.let: signature =>
        if !bytesEqual(signature, resolved.signature) then
          val detail = t"the pragma's signature is not that of the inline schema beneath it"
          abort(ResolutionError(Reason.Unverified(detail)))

      result = resolved

    // Step 0: an embedded schema, carried with its signature by a
    // self-contained BinTEL container. A claimed pragma signature must
    // match the embedded one.
    if result.absent then embedded.let: pair =>
      val matches = claimed.let(bytesEqual(_, pair(0))).or(true)
      if matches then result = accept(pair(1).read[Tel], Step.Embedded)

    // Step 1: the built-in schemas — `tels` and `acceptance` — each
    // answering to its pinned coordinate (with or without the version
    // pin) and to its signature, in both cases without network access.
    if result.absent then builtins.each: (reference, signature, schema) =>
      if result.absent then
        val builtinSignature = Base256.decode(signature)

        val byCoordinate = pragma.reference.let: candidate =>
          candidate.is(reference) &&
            (candidate.selector.absent || candidate.selector == reference.selector)

        . or(false)

        val bySignature = claimed.let(bytesEqual(_, builtinSignature)).or(false)

        if byCoordinate || bySignature then
          val composed = Tels.Layers.compose(schema, selection)
          result = Resolved(composed, Unset, builtinSignature, Step.Builtin)

    // Steps 2–3, signature form: any content-addressed store, then the
    // library of schema documents in hand, with the layer selections as
    // decomposition hints. Every hit is re-verified through `accept`.
    if result.absent then claimed.let: signature =>
      // Every store and library candidate is consulted only while nothing has
      // resolved, so the traversal has exactly the effects the short-circuiting
      // iterator had — later elements are visited, but never touched.
      stores.each: store =>
        if result.absent
        then store(signature).let: body => result = accept(body.read[Tel], Step.Cache)

      // Library documents are schema documents the caller already has
      // in hand, and must be valid schemas; a malformed one aborts
      // resolution rather than being skipped silently.
      library.each: candidate =>
        if result.absent then
          val known = fingerprint(candidate, axiom)

          if known.admits(signature) then
            val decomposed =
              SchemaSignature.decodeHinted(signature, known.base, known.layers, selection)

            if decomposed.present then result = accept(candidate, Step.Library)

    // Steps 2–3, bare reference (no selector, no signature): the local
    // schema cache only — the developer's working copy. Never the
    // library, never the delegate, never the network.
    val bare = pragma.reference.let(_.selector.absent).or(false) && claimed.absent

    if result.absent && bare then pragma.reference.let: reference =>
      stores.each: store =>
        if result.absent then store.reference(reference.domain, reference.name).let: body =>
          result = accept(body.read[Tel], Step.Cache)

    // Step 4: LIRA resolution by identifier form, through the delegate.
    // A resolved body passes through the same verification as any other
    // candidate, and is cached under its signature identity.
    if result.absent && !bare then delegate match
      case delegate: Tels.Resolution.Delegate =>
        claimed match
          case signature: Data @unchecked =>
            delegate.bySignature(signature, pragma.reference).let: body =>
              val resolved = accept(body.data.read[Tel], Step.Lira)
              stores.head.let(_.cache(resolved.signature, body.data))
              result = resolved

          case _ => pragma.reference match
            case reference: Tel.Pragma.Reference =>
              delegate.bySelector(reference).let: body =>
                val resolved = accept(body.data.read[Tel], Step.Lira)
                stores.head.let(_.cache(resolved.signature, body.data))
                result = resolved

            case _ => ()

      case _ => ()

    // Step 5: failure, naming the deepest step attempted.
    result.or:
      val step =
        if bare then Step.Cache else if delegate.present then Step.Lira else Step.Library

      abort(ResolutionError(Reason.Unresolved(step, identifier)))

  private[stratiform] def bytesEqual(a: Data, b: Data): Boolean =
    a.length == b.length && {
      var i     = 0
      var equal = true

      while equal && i < a.length do
        if a.readUnchecked(i) != b.readUnchecked(i) then equal = false
        i += 1

      equal
    }
