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

import java.nio.charset.StandardCharsets

import scala.caps
import scala.collection.Factory
import scala.collection.immutable.Vector
import scala.compiletime.{erasedValue, summonInline}
import scala.language.dynamics

import anticipation.*
import aperture.*
import contingency.*
import denominative.*
import denominative.{Span, z}
import distillate.*
import fulminate.*
import gossamer.*
import murmuration.to
import parasite.*
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import wisteria.*
import zephyrine.*

// Presentation model from §17 of the TEL specification. The Scala AST is
// structurally identical to the reference implementation's AST so that
// upstream `.check` fixtures round-trip through a cross-language CheckTree
// (see stratiform.CheckFormat).
//
// `Tel` itself is a thin wrapper around a `Subtree` (either the document
// root or a single compound). Both Subtree variants share a `children:
// Array[Block]^{}` field, so flat traversal logic can address either form
// without case analysis.

object Tel extends Tel2, TelMutation, TelRevision:
  // A TEL document which is a resource on the classpath of the compilation is embedded as
  // the code which constructs the value it describes (see `embedding`).
  given embeddable: Tel is hellenism.Embeddable = stratiform.embedding.embeddable

  object Reader:
    // Sentinels of `keywordWord()`; impossible as packed keywords, whose bytes
    // are all printable ASCII.
    inline final val KeywordEnd = -1L
    inline final val KeywordOpaque = -2L

    // Only stratiform's read path (`Tel.parseDirect`) constructs readers, so
    // the parser-pool invariants (one exclusive `Parser` per thread) and the
    // resolution scope of the carried tactic are preserved by construction.
    // The wrapped capabilities travel as neutral carriers (jacinta's
    // `Json.Reader` pattern): the fields stay pure, and each accessor reasserts
    // the type at the rim — the audited point.
    private[stratiform] def apply(parser: Tel.Parser^, tactic: Tactic[Tel.Error]): Tel.Reader^ =
      new Tel.Reader(Universal.cast[AnyRef](parser), Universal.cast[AnyRef](tactic))

    // The rim cast as a static helper: inlined forwarders on a capture-erased
    // reader (macro splices) would otherwise bind the accessor's fresh `^` to
    // the erased receiver, whose capture set is read-only. Public because the
    // forwarders inline into staged parsers generated in user modules.
    def reveal(parser0: AnyRef): Tel.Parser^ = Universal.cast[Tel.Parser^](parser0)

  // The public, restricted rim of the TEL parser, handed to `Tel.Parsable`
  // instances so they can consume compound entries straight off the input
  // without an intermediate document AST. An entry is a keyword line plus its
  // subtree; `keyword(indent)` steps to the next entry at the given indent
  // level (transparently consuming blanks, comments and tabulation headers),
  // and exactly one of the other methods must then consume that entry in
  // full. The reader carries its own `Tactic[Tel.Error]`, so instance `parse`
  // bodies need no error vocabulary: malformed input aborts through the read
  // call's ambient tactic.
  //
  // An exclusive, stateful capability, like the parser it wraps: it is owned
  // by one `Tel.Parsable.parse` call at a time, for the duration of that
  // call, and nothing of it may be retained afterwards.
  final class Reader private (parser0: AnyRef, tactic0: AnyRef)
  extends caps.ExclusiveCapability, caps.Stateful:
    private inline def parser: Tel.Parser^ = Tel.Reader.reveal(parser0)

    private[stratiform] inline def errorTactic: Tactic[Tel.Error] =
      Universal.cast[Tactic[Tel.Error]](tactic0)

    // The next entry's keyword at exactly `indent`, with the reader left
    // positioned right after it, or `Unset` once the entry region ends (a
    // shallower line, a document separator, or the end of the input).
    // The quote-free forwarders are `inline` (enabled by the parser rim's
    // `(using Tactic)` conventions and the toolchain's inline-update receiver
    // fix); methods that appear inside stratiform's macro quotes stay
    // non-inline — the spliced reader there is capture-erased, and an inline
    // update method requires an exclusive receiver.
    inline update def keyword(indent: Int): Optional[Text] =
      Tel.Parser.erasedDirectKeyword(parser0, indent)(using errorTactic) match
        case null                  => Unset
        case next: Text @unchecked => next

    // The next keyword step in packed form, for parsers that compare keywords
    // against literal constants (staged parsers compile wire keywords to
    // immediates): the keyword's bytes packed LSB-first (at most eight
    // printable-ASCII bytes), `KeywordEnd` once the entry region ends, or
    // `KeywordOpaque` for a keyword that cannot pack — the keyword is still
    // consumed, and `keywordText` identifies it for a general dispatch. Public
    // because staged parsers are generated into user modules.
    update def keywordWord(indent: Int): Long =
      parser.directKeywordWord(indent)(using errorTactic)

    // The keyword most recently stepped to — the `KeywordOpaque` complement of
    // `keywordWord`.
    update def keywordText: Text = parser.directKeywordText

    // Peeks (without consuming) whether the entry has substance — an inline
    // atom or a child compound — the AST `optionalDecodable`'s emptiness test,
    // for optional wrappers that map a bare keyword to an absent value.
    inline update def hasSubstance: Boolean =
      Tel.Parser.erasedDirectEntrySubstance(parser0)(using errorTactic)

    // ── Entry consumers: each takes the whole entry (line remainder,
    // source/literal continuation and child subtree), so the reader is left
    // at the next sibling entry. ──

    // The entry's primary atom — the first inline atom's text, `Unset` when
    // the line carries none — mirroring `Tel#primaryAtom`. Backs the
    // primitive parsers.
    update def atom(): Optional[Text] = parser.directAtomText()(using errorTactic)

    // The entry's primary atom parsed straight from its arena bytes as an
    // integer / boolean, or `Unset` for a missing or wrong-shaped atom — the
    // number/boolean readers, saving the value `String` the `atom()` path would
    // materialize only for the primitive to re-scan. After an `Unset`,
    // `primaryPresent` says whether an atom was there (missing → `Absent`,
    // present-but-unparseable → `NotScalar`) and `primaryText` gives that atom's
    // text for the error, matching the AST path byte-for-byte.
    update def int(): Optional[Int] = parser.directAtomInt()(using errorTactic)
    update def long(): Optional[Long] = parser.directAtomLong()(using errorTactic)
    update def boolean(): Optional[Boolean] = parser.directAtomBoolean()(using errorTactic)

    update def primaryPresent: Boolean = parser.directPrimaryPresent

    update def primaryText: Optional[Text] =
      val text = parser.directPrimaryText
      if text == null then Unset else Optional(text.tt)

    // Consumes only the entry's own line (and any source/literal
    // continuation), leaving its children for the caller to parse one level
    // deeper — the step before a nested record's field loop.
    update def finishLine(): Unit = parser.directFinishLine()(using errorTactic)

    // As `finishLine`, but returning the entry line's atoms (all presentation
    // forms) for the derived record parser's §19.2 positional pre-pass.
    update def lineAtoms(): Array[Tel.Atom]^{} = parser.directFinishLineAtoms()(using errorTactic)

    // Skips the entry entirely: unknown keywords, and duplicate occurrences
    // of a non-repeatable field (the AST's first-match-wins semantics).
    update def skipEntry(indent: Int): Unit = parser.directSkipEntry(indent)(using errorTactic)

    // ── The fallback seam: materialize one entry (or the whole remaining
    // document) as a `Tel`, for field types that only have a
    // `Tel.Decodable`. ──
    inline update def value(indent: Int): Tel =
      Tel.Parser.erasedDirectValue(parser0, indent)(using errorTactic)

    private[stratiform] inline update def document(): Tel =
      Tel.Parser.erasedDirectDocument(parser0)(using errorTactic)

    // ── Spans ──
    //
    // A direct parse builds no AST, so a focus cannot be located after the fact
    // the way `Tel#as` locates its own; it takes its span from here, while the
    // parser is still on the entry. `entryOrdinal` numbers the entries, so a
    // caller can tell whether the value extent currently on record still belongs
    // to the entry it is interested in, or to something read since. All three are
    // pure values — no capability leaves through the rim.

    update def entryOrdinal: Int = parser.directEntrySeq

    // The current entry's keyword.
    update def keywordSpan: Span = parser.directKeywordSpan

    // The inline-atom run of entry `ordinal`, or empty if what is on record
    // describes a different entry, or that entry had no inline atoms.
    update def valueSpan(ordinal: Int): Span = parser.directValueSpan(ordinal)

    // Raise through the reader's tactic — for leaf instances that reject a
    // well-formed entry's content, continuing with a sentinel under an
    // accruing boundary exactly like the AST primitives. The error is located at
    // the entry's value, or at its keyword when it has none, so a direct-path
    // decode error carries a span just as a parse error does.
    update def fault(reason: Tel.Error.Reason): Unit =
      raise(Tel.Error(reason, parser.directEntrySpan))(using errorTactic)

    // As `fault`, but for a field whose keyword never arrived: there is no entry
    // of its own to point at, so it carries no span, exactly as an unresolvable
    // pointer does on the AST path.
    update def absentFault(reason: Tel.Error.Reason): Unit =
      raise(Tel.Error(reason))(using errorTactic)

  // A schema layer (§20.3 of the TEL specification), declared once as a singleton object whose
  // name is part of its type, `object song extends Tel.Layer("song")`, so that the name can be
  // read from the type alone: `Tel.Name[song.type]` is `"song"`. `@assign` and `@retract` refer to
  // a layer by its object, so a misspelt layer is a compile error rather than a second layer.
  open class Layer[name <: String & Singleton](val name: name)

  // The name of a layer, from its type.
  type Name[layer <: Layer[?]] <: String = layer match
    case Layer[name] => name

  // Consolidated names for the schema-related types. `Tel.Error` lives
  // at the top level by design (the other types are defined inline in
  // `object Tel` below as their canonical location).

  // The `Openable` instance for a writable TEL source:
  // `source.open[Tel](Read & Write)` parses on entry, offers the §22.2
  // machine operations on the handle, and writes the document back on
  // normal scope close when it was mutated (or unconditionally with
  // `Tel.Flag.Force`). Takes priority over `Tel2.telViewOpenable`
  // whenever the source is also writable.
  given telOpenable: [source]
  =>  ( readable: (source is Readable to Tel)^,
        writable: (source is Writable by Data)^ )
  =>  ( Tel.Openable[source]^{readable, writable} ) =
    Tel.Openable[source]()

  // The source `Position` type located by `tel.locate(pointer)` and carried on a
  // `Tel.Focus`. Defined canonically on `Tel.Error` (where it also locates parse
  // errors); aliased here for symmetry with `Json.Ast.Position` / `Yaml.Ast.Position`.
  type Position = Tel.Error.Position
  val Position: Tel.Error.Position.type = Tel.Error.Position

  // The focus carried by `Tel#as[T]` for multi-error accrual: a keyword path
  // identifying the field being decoded, and the source `Span` of the text the
  // error is about. Mirrors `Json.Focus` / `Yaml.Focus`. The `span` is populated
  // lazily by `withSpan(tel)` / `withKeySpan(tel)`, which delegate to
  // `tel.locate(pointer)` / `tel.locateKey(pointer)`, so a root parsed without
  // position tracking (hence no `positionIndex`) leaves `span` empty and the
  // success path pays nothing.
  case class Focus(pointer: Telp = Telp.Root, span: Span = Span.empty)
  derives Discernible:
    def withSpan(tel: Tel): Focus = copy(span = tel.locate(pointer).lay(Span.empty)(_.span))

    def withKeySpan(tel: Tel): Focus =
      copy(span = tel.locateKey(pointer).lay(Span.empty)(_.span))

  // Fill in a source `Span` for every focus accrued so far by locating its
  // keyword path in `tel` — the counterpart of `Json#as`'s enrichment. A no-op
  // unless the ambient `Foci` is a tracking one and `tel` was parsed under
  // `parsing.trackPositions` (so carries a `positionIndex`); an unresolvable
  // path — a member absent from the source — keeps its pointer and leaves the
  // span empty. An error registered outside every `focus` block has no
  // focus at all and takes the root one, which renders as `#`, exactly as an
  // absent focus did. Public because `Tel#as` is `inline` and expands into
  // user modules, which may only reference public members.
  //
  // The two forms differ in which region of the compound they point at, and the
  // caller picks by phase: decoding says "this value is wrong", so `Tel#as` uses
  // the value; schema validation says "this member is wrong", so `Type.assign`
  // uses the keyword — an unknown-keyword diagnostic must underline the keyword,
  // which may be all the compound has.
  def supplementPositions(tel: Tel)(using foci: Foci[Tel.Focus]): Unit =
    foci.supplement(foci.length, _.let(_.withSpan(tel)).or(Tel.Focus()))

  def supplementKeyPositions(tel: Tel)(using foci: Foci[Tel.Focus]): Unit =
    foci.supplement(foci.length, _.let(_.withKeySpan(tel)).or(Tel.Focus()))

  extension (tel: Tel)
    def edited(revision: Revision): Tel raises Mutation.Error = revision(tel)

    // Runtime-checks `tel` against `topic`, then re-types it as a schema-typed
    // `Tel of topic from topic`. The phantom `Topic` records the current position
    // within the schema (initially the root, `topic`) and `Origin` records the
    // root schema, so the `Dynamic` navigation macros can resolve fields and
    // child indices against `topic` at compile time — with no `dynamicTelAccess`
    // import required.
    //
    // The runtime conformance check is a decode-and-discard against `topic`'s
    // `Tel.Decodable` (a nonconformant value raises `Tel.Error`): TEL scalars are
    // untyped text, so a structural walk over the schema cannot catch type mismatches
    // (e.g. a non-numeric `Int` field) that decoding does — hence decoding remains the
    // strict check. The carrying `Tel.Decodable` also supplies the schema for the
    // phantom anchor, so the schema is guaranteed coherent with the decoder used.
    def verify[topic](using topic is Tel.Decodable)
    :   (Tel of topic from topic) raises Tel.Error =

      tel.as[topic]
      Universal.cast[Tel of topic from topic](tel)

  // How a value of a codec's type occupies a compound line's atom positions,
  // approximating §20.2's member classification from Scala types alone
  // (issue #1694): `Scalar` is atom-assignable and never skipped, `Flag` is
  // atom-assignable when the atom text equals the keyword, and `Struct` (a
  // nested record, sum, or map) can only be filled by a keyword child.
  //
  // The schema-less approximation diverges from §20.2 in documented ways.
  // No derived codec is `Flag`-natured: a §20 flag is keyword presence
  // alone, whereas a Scala `Boolean` is a value, so it maps to `Scalar` and
  // reads and writes an explicit `true`/`false` atom — the mapping the
  // derived schema and BinTEL also use. A custom codec for a genuinely
  // flag-shaped type may opt into `Flag`. Likewise an all-singleton enum
  // decodes through its text codec and so is `Scalar`, and non-singleton
  // sums are `Struct` even where a schema's all-Flag select would be
  // atom-assignable.
  enum Nature derives Discernible:
    case Scalar, Flag, Struct

  object Encodable:
    // The shape is an explicit, nameable thunk (not by-name) so the instance's
    // capture set can name it: an honest result rather than a laundered-pure one.
    // Mirrors jacinta's `Json.Encodable.apply` (see rep/DECISIONS.md).
    def apply[value]
      ( shape0:    () => Morphology,
        nature0:   Tel.Nature = Tel.Nature.Struct,
        optional0: Boolean = false )
      ( lambda: (value -> Tel)^ )
    :   ((value is Tel.Encodable)^{shape0, lambda}) =

      new Tel.Encodable:
        type Self = value
        def encoded(value: value): Tel = lambda(value)
        def shape(): Morphology = shape0()
        override def nature: Tel.Nature = nature0
        override def optional: Boolean = optional0

  // A TEL encoder/decoder that also carries the format-neutral `Morphology` of exactly
  // what it reads/writes, so a fused `Encodable & Schematic` / `Decodable &
  // Schematic` (built by `telSchematics`) is coherent by construction — the shape
  // travels with the codec rather than being resolved independently. The `Morphology` is
  // reified into a concrete `Tels.Type` downstream. Mirrors jacinta's
  // `Json.Encodable`/`Json.Decodable`. Not itself `Schematic`.
  trait Encodable extends anticipation.Encodable:
    type Form = Tel
    def shape(): Morphology

    // The §20.2 member classification of this encoder's type — see
    // `Tel.Nature`. Conservatively `Struct` unless overridden.
    def nature: Tel.Nature = Tel.Nature.Struct

    // True when a field of this type may be legitimately absent (an
    // `Optional` wrapper), mirroring `Decodable.optional`.
    def optional: Boolean = false

    // The §22.2 canonical child form of a value — for derived products, the
    // compound carrying its leading inline atom run (`Mutation.construct`);
    // identical to `encoded` unless overridden. This is the embedding form
    // a canonicalizing parent uses for its nested values.
    def constructed(value: Self): Tel = encoded(value)

    // The §22.2 canonical presentation rooted as a document (the root
    // carries no atoms, §20.2): for derived products, the member fields as
    // top-level children whose own nested records carry inline runs.
    // Identical to `constructed` unless overridden.
    def canonicalized(value: Self): Tel = constructed(value)

  // The §22.2 canonical presentation of a value: `.encode` keeps the fully
  // keyword-child wire form (which typed navigation and the optics rely on);
  // this opt-in rendering puts leading scalar and flag fields of each nested
  // record in atom position per §22.2 `construct`. Both forms decode to the
  // same value (§19.1).
  def canonical[value](value: value)(using encodable: value is Tel.Encodable): Tel =
    encodable.canonicalized(value)

  object Decodable:
    // Explicit shape thunk, as in `Tel.Encodable.apply`.
    def apply[value]
      ( shape0:    () => Morphology,
        nature0:   Tel.Nature = Tel.Nature.Struct,
        optional0: Boolean = false )
      ( decoder: (value is distillate.Decodable in Tel)^ )
    :   ((value is Tel.Decodable)^{shape0, decoder}) =

      new Tel.Decodable:
        type Self = value
        def decoded(tel: Tel): value = decoder.decoded(tel)
        def shape(): Morphology = shape0()
        override def nature: Tel.Nature = nature0
        override def optional: Boolean = optional0

  trait Decodable extends distillate.Decodable:
    type Form = Tel
    def shape(): Morphology

    // True for collection decoders (`List`/`Set`): a repeated field. The product
    // decoder gathers all same-keyword sibling compounds for such a field and hands
    // them here as a Document; other fields read a single matching compound.
    def repeatable: Boolean = false

    // The §20.2 member classification of this decoder's type — see
    // `Tel.Nature`. Drives the derived product decoder's positional atom
    // pre-pass. Conservatively `Struct` (never atom-assignable) unless
    // overridden.
    def nature: Tel.Nature = Tel.Nature.Struct

    // True when a field of this type may be legitimately absent (an
    // `Optional` wrapper): with a declared default, this makes the field
    // non-required for the §20.2 step 3a skip rule.
    def optional: Boolean = false

    // What a field of this type yields when no child compound carries its
    // keyword — the AST counterpart of `Parsing.absent`. The default
    // replicates the derivation's historical fallback: decode an empty node
    // (primitives raise `Absent` from it).
    def absent()(using Tactic[Tel.Error]): Self = decoded(Tel.empty)

  // The shared substance of `Tel.Parsable` and `Tel.Field`, mirroring
  // jacinta's `Json.Parsing`. The two subtraits add nothing: they exist so
  // that neither is a subtype of the other — a subtype relation in either
  // direction would make one family's givens candidates for the other's
  // queries (nominal instances clashing ambiguously with the field fallback,
  // and Wisteria's codec probe finding a generic type's own `Parsable` given
  // while deriving it).
  //
  // Unlike JSON — whose reader is at a self-describing token whenever a value
  // begins — a TEL value is an *entry*: a keyword line plus its subtree, whose
  // extent depends on the entry's indent. The operative method is therefore
  // `parse(reader, indent)`, invoked with the reader positioned right after
  // the entry's keyword; the instance consumes the entire entry (line
  // remainder plus subtree). The inherited no-indent `parse(reader)` is the
  // whole-document form used at the top level, where there is no entry line:
  // its default mirrors the AST's decode-of-a-document for a scalar (no
  // atoms, hence absent).
  trait Parsing extends distillate.Parsable:
    type Transport = Tel
    type Reader = Tel.Reader
    def shape(): Morphology

    // True for collection parsers: a repeated field, gathered occurrence by
    // occurrence by the derived product parser — the direct counterpart of
    // `Tel.Decodable.repeatable`.
    def repeatable: Boolean = false

    // The §20.2 member classification of this parser's type — see
    // `Tel.Nature`. Drives the derived product parser's positional atom
    // pre-pass. Conservatively `Struct` unless overridden.
    def nature: Tel.Nature = Tel.Nature.Struct

    // True when a field of this type may be legitimately absent (an
    // `Optional` wrapper), mirroring `Tel.Decodable.optional`.
    def optional: Boolean = false

    // Parse one positionally-assigned atom as this field's value. Only
    // meaningful for `Scalar`-natured instances; the default reports the
    // §20.2 step 3c mismatch.
    def parseAtom(text: Text)(using Tactic[Tel.Error]): Self =
      abort(Tel.Error(Tel.Error.Reason.AtomAtNonAssignablePos))

    // The value of a `Flag`-natured field made present by a bare atom
    // matching its keyword.
    def parseFlag()(using Tactic[Tel.Error]): Self =
      abort(Tel.Error(Tel.Error.Reason.AtomAtNonAssignablePos))

    def parse(reader: Tel.Reader^, indent: Int): Self

    def parse(reader: Tel.Reader^): Self = absent()(using reader.errorTactic)

    // What a field of this type yields when no child compound carries its
    // keyword: an error unless overridden (the bridge delegates to its
    // decoder over an empty `Tel`, exactly like the AST derivation's
    // missing-field fallback).
    def absent()(using Tactic[Tel.Error]): Self = abort(Tel.Error(Tel.Error.Reason.Absent))

  object Parsable:
    // The base of generated parsers: generated code is capture-erased, so
    // the bodies receive the reader as a neutral carrier, and the
    // capability is asserted here at the rim — the audited point — like the
    // reader's own accessors. (A generated override of `parse` itself would
    // narrow the trait's `Tel.Reader^` parameter to a pure type, which
    // capture checking rejects at the instantiation site.)
    abstract class Direct[value] extends Tel.Parsable:
      type Self = value

      def shape(): Morphology = Morphology.Any

      protected def parseEntry(reader: AnyRef, indent: Int): value
      protected def parseWhole(reader: AnyRef): value

      def parse(reader: Tel.Reader^, indent: Int): value =
        parseEntry(Universal.cast[AnyRef](reader), indent)

      override def parse(reader: Tel.Reader^): value = parseWhole(Universal.cast[AnyRef](reader))

    // The call points for a nominal `Parsing` instance in an entry position
    // of a *generated* parser (a recursive record's own `Parsable`, a
    // hand-written one, or the `Tel.Field` fallback chain). Both travel as
    // neutral carriers — generated code is capture-erased — and the
    // capability is reasserted here, at the audited point.
    def parseField[value](parsing: AnyRef, reader: AnyRef, indent: Int): value =
      Universal.cast[value is Tel.Parsing](parsing)
      . parse(Universal.cast[Tel.Reader^](reader), indent)

    def absentField[value](parsing: AnyRef)(using Tactic[Tel.Error]): value =
      Universal.cast[value is Tel.Parsing](parsing).absent()

    def apply[value](shape0: => Morphology)(parser: (reader: Tel.Reader^) => value)
    :   ((value is Tel.Parsable)^{parser}) =

      // Shape-thunk laundering as in `Tel.Encodable.apply`.
      // [by-name-capture] by-name shape parameter laundered to pure thunk
      val shape1: () -> Morphology = caps.unsafe.unsafeAssumePure:
        () => shape0

      new Tel.Parsable:
        type Self = value
        def parse(reader: Tel.Reader^, indent: Int): value = parser(reader)
        def shape(): Morphology = shape1()

    // The universal bridge from the AST world: materialize one entry (or, at
    // the top level, the whole document) as a `Tel` and decode it. Field
    // types with only a `Tel.Decodable` keep working through this, and it is
    // the user's one-line escape hatch when a custom decoder must beat a
    // derived direct parser. A repeatable decoder (a custom collection)
    // keeps its gathering semantics: each occurrence is materialized
    // separately and the occurrences are decoded together as a synthetic
    // document, exactly as the AST derivation hands them over.
    def fromDecodable[value](decodable: (value is Tel.Decodable)^)
    :   ((value is Tel.Parsable)^{decodable}) =

      if decodable.repeatable then
        new Tel.Parsable with Gathering:
          type Self = value
          def shape(): Morphology = decodable.shape()
          override def repeatable: Boolean = true
          override def nature: Tel.Nature = decodable.nature
          override def optional: Boolean = decodable.optional

          def parse(reader: Tel.Reader^, indent: Int): value =
            decodable.decoded(reader.value(indent))

          override def parse(reader: Tel.Reader^): value = decodable.decoded(reader.document())
          override def absent()(using Tactic[Tel.Error]): value = decodable.absent()
          def parseElement(reader: Tel.Reader^, indent: Int): Any = reader.value(indent)

          // A positional atom becomes a synthetic one-atom compound, exactly
          // the element form `gathered` re-assembles into its document.
          def parseAtomElement(text: Text)(using Tactic[Tel.Error]): Any =
            Tel.make(Tel.Compound(t"", Array(Tel.Atom.Inline(text, 1)), Unset, Array.empty))

          def gathered(elements: List[Any]): value =
            val gathering: List[Tel.Compound] =
              elements.map: element =>
                Universal.cast[Tel](element).subtree.absolve match
                  case compound: Tel.Compound => compound

            decodable.decoded(Tel.make(gatheredDocument(gathering.to[Array])))
      else
        new Tel.Parsable:
          type Self = value
          def shape(): Morphology = decodable.shape()
          override def nature: Tel.Nature = decodable.nature
          override def optional: Boolean = decodable.optional

          def parse(reader: Tel.Reader^, indent: Int): value =
            decodable.decoded(reader.value(indent))

          override def parse(reader: Tel.Reader^): value = decodable.decoded(reader.document())
          override def absent()(using Tactic[Tel.Error]): value = decodable.absent()

          // The AST bridge for a positional atom: decode a synthetic
          // one-atom compound, as the derived decoder hands one over.
          override def parseAtom(text: Text)(using Tactic[Tel.Error]): value =
            decodable.decoded:
              Tel.make(Tel.Compound(t"", Array(Tel.Atom.Inline(text, 1)), Unset, Array.empty))

    // The one-line opt-in to direct parsing for a structural type:
    // `given MyType is Tel.Parsable = Tel.Parsable.derived` — a
    // Wisteria-derived direct parser, wrapped as a *nominal* `Parsable` so
    // it participates in the read trigger. Deliberately a method, not a
    // blanket given: a type parses directly only once it has opted in.
    inline def derived[value](using Reflection[value]): value is Tel.Parsable =
      fromField(ParsableDerivation.derivedOne[value])

    // The staged counterpart of `derived`: a macro-generated monomorphic
    // parser whose field values live in typed locals, whose keywords dispatch
    // through packed-`Long` literal comparisons, and whose record is built by
    // a direct constructor call — no `Array[Any]` buffer, no `Mirror`, no
    // per-field boxing. Semantics (wire keywords, §19.2 positional atom
    // assignment, gathering, first-match-wins duplicates, defaults, absents,
    // error foci) mirror `derived` exactly; the generated instance's
    // `shape()` is `Morphology.Any`. Requires a top-level or object-nested
    // case class with a single parameter list — sums, method-local classes
    // and other shapes use `derived`.
    inline def staged[value]: value is Tel.Parsable =
      ${stratiform.internal.stagedParsable[value]('{adversaria.relabelling[value, Tel]})}

    def fromField[value](field0: (value is Tel.Parsing)^)
    :   ((value is Tel.Parsable)^{field0}) =

      new Tel.Parsable:
        type Self = value
        def parse(reader: Tel.Reader^, indent: Int): value = field0.parse(reader, indent)
        override def parse(reader: Tel.Reader^): value = field0.parse(reader)
        def shape(): Morphology = field0.shape()
        override def repeatable: Boolean = field0.repeatable
        override def nature: Tel.Nature = field0.nature
        override def optional: Boolean = field0.optional
        override def absent()(using Tactic[Tel.Error]): value = field0.absent()
        override def parseAtom(text: Text)(using Tactic[Tel.Error]): value = field0.parseAtom(text)
        override def parseFlag()(using Tactic[Tel.Error]): value = field0.parseFlag()

    // The element-wise hooks of a repeatable (collection) parser. The
    // derived product parser gathers each same-keyword occurrence through
    // `parseElement` and builds the collection once the entry region ends —
    // the direct counterpart of the AST derivation collecting all matching
    // compounds into a synthetic document for the collection decoder.
    // The self type is capturing so implementing instances may capture their
    // element parser or decoder, like any other `Parsing` instance.
    private[stratiform] trait Gathering:
      self: Tel.Parsing^ =>
      def parseElement(reader: Tel.Reader^, indent: Int): Any

      // One element built from a positionally-assigned atom: §19.2 lets a
      // repeatable member's occurrences split between inline atoms on the
      // parent line and later same-keyword children.
      def parseAtomElement(text: Text)(using Tactic[Tel.Error]): Any

      def gathered(elements: List[Any]): Self

    // The synthetic document the AST derivation hands to a repeatable
    // decoder: one block containing the gathered compounds.
    private[stratiform] def gatheredDocument(compounds: Array[Tel.Compound]^{}): Tel.Document =
      Tel.Document
        ( Unset, Unset, Tel.LineEndings.Lf, 0,
          Array(Tel.Block(Array.empty[Tel.Comment], Unset, compounds, 0)) )

    // Shared collection implementation, used by the nominal `Tel.Parsable`
    // given (elements must themselves be nominally `Parsable`, so the read
    // trigger stays opt-in) and by the `Tel.Field` given in `Tel2` (elements
    // resolve through the fallback chain). Sealed per the codec-thunk
    // pattern: a by-name parameter cannot be named in a capture set.
    def iterable[collection[_], element]
      ( field: => (element is Tel.Parsing)^ )
      ( using factory: Factory[element, collection[element]], tactic: Tactic[Tel.Error] )
    :   collection[element] is Tel.Parsable =

      // [by-name-capture] by-name field parser cannot be named in capture set
      caps.unsafe.unsafeAssumePure:
        new Tel.Parsable with Gathering:
          type Self = collection[element]
          def shape(): Morphology = Morphology.Arr(field.shape())
          override def repeatable: Boolean = true
          override def nature: Tel.Nature = field.nature
          override def optional: Boolean = true

          def parseElement(reader: Tel.Reader^, indent: Int): Any = field.parse(reader, indent)

          def parseAtomElement(text: Text)(using Tactic[Tel.Error]): Any = field.parseAtom(text)

          def gathered(elements: List[Any]): collection[element] =
            val builder = factory.newBuilder
            elements.each: item => builder += Universal.cast[element](item)
            builder.result()

          // A single entry decoded as a collection: one element — the AST
          // collection decoder's behavior when handed a lone compound.
          def parse(reader: Tel.Reader^, indent: Int): collection[element] =
            val builder = factory.newBuilder
            builder += field.parse(reader, indent)
            builder.result()

          // A whole document decoded as a collection: every top-level entry
          // is an element, whatever its keyword — as on the AST path.
          override def parse(reader: Tel.Reader^): collection[element] =
            val builder = factory.newBuilder
            var keyword = reader.keyword(0)

            while keyword.present do
              builder += field.parse(reader, 0)
              keyword = reader.keyword(0)

            builder.result()

    // Shared `Optional` implementation, mirroring the AST `optionalDecodable`
    // exactly: an entry with neither an inline atom nor a child compound
    // reads as `Unset` (and so does a missing keyword); anything else flows
    // to the inner parser. Stays in the `Field` world (the inner instance is
    // by-name, so recursive types tie their knot here, like collections) and
    // decides via a non-consuming reader probe. Sealed per the codec-thunk
    // pattern: a by-name parameter cannot be named in a capture set.
    def optionality[inner <: value, value >: Unset.type]
      ( field: => (inner is Tel.Parsing)^ )
      ( using absence: distillate.Decodable.Absence in Tel,
              fault:   distillate.Decodable.Fault in Tel,
              tactic:  Tactic[Tel.Error] )
    :   value is Tel.Parsable =

      // [by-name-capture] by-name field parser cannot be named in capture set
      caps.unsafe.unsafeAssumePure:
        new Tel.Parsable:
          type Self = value
          def shape(): Morphology = Morphology.Opt(field.shape())
          override def nature: Tel.Nature = field.nature
          override def optional: Boolean = !absence.strict

          // Only absence is policed here: a fault surfaces mid-stream, where the entry has
          // been partly consumed and cannot be skipped whole, so it raises as it always has.
          def parse(reader: Tel.Reader^, indent: Int): value =
            if reader.hasSubstance then field.parse(reader, indent)
            else
              reader.skipEntry(indent)
              if absence.strict then tactic.abort(Tel.Error(Tel.Error.Reason.Absent)) else Unset

          override def absent()(using Tactic[Tel.Error]): value =
            if absence.strict then abort(Tel.Error(Tel.Error.Reason.Absent)) else Unset

          override def parseAtom(text: Text)(using Tactic[Tel.Error]): value =
            field.parseAtom(text)

          override def parseFlag()(using Tactic[Tel.Error]): value = field.parseFlag()

    // Sentinel for the derived product parser's value buffer: a slot still
    // `AbsentSlot` after the entry loop had no matching keyword
    // (`null`-checking would be unsound — `Optional` fields legitimately
    // store a null-backed `Unset`).
    private[stratiform] val AbsentSlot: AnyRef = new Object

    // Positional construction through the threaded `Mirror`, from the value
    // buffer the parse loop filled. `fromProduct` is the only construction
    // form that works for method-local and object-nested case classes.
    def assemble[derivation <: Product]
      ( reflection: ProductReflection[derivation], values: Array[Any]^{} )
    :   derivation =

      reflection.fromProduct(ArrayProduct(values))

    private final class ArrayProduct(values: Array[Any]^{}) extends Product:
      def canEqual(that: Any): Boolean = true
      def productArity: Int = values.length
      def productElement(index: Int): Any = values.readUnchecked(index)

    // The prior focus's pointer, extended by one step — evaluated only at
    // error-registration time, exactly as the AST derivation builds its
    // per-field focus.
    //
    // The span works inwards-out: `focus` blocks complete innermost-first, so a
    // span already on `base0` was stamped by a nearer, more specific frame and
    // is kept. Only a level that has none takes `span`, and a level with nothing
    // to point at (a field whose keyword never arrived) passes none.
    private def descend(base0: Optional[Tel.Focus], keyword: Text, span: Span = Span.empty)
    :   Tel.Focus =

      val pointer = base0.let(_.pointer).or(Telp.Root).prepend(keyword)
      val inherited = base0.let(_.span).or(Span.empty)

      Tel.Focus(pointer, if inherited.exists then inherited else span)

    // Support points for staged parsers, which are generated into user
    // modules and so may only reference public members.

    // The wire keywords of a product's fields: `@name` renames applied
    // verbatim, camel→kebab otherwise — the same mapping as the derivations.
    def wireKeywords(names: Array[String]^{}, renames: Map[Text, Text]): Array[String]^{} =
      names.remap: name => renames(name.tt).or(camelToKebab(name)).s

    // A required primitive field whose keyword never arrived: the primitives'
    // `absent()` semantics — raise and continue with the sentinel. It carries no
    // span: the field is not in the source, so there is no text to point at,
    // exactly as an unresolvable pointer yields no span on the AST path.
    def missing[value](sentinel: value)(using Tactic[Tel.Error]): value =
      raise(Tel.Error(Tel.Error.Reason.Absent)) yet sentinel

    // A present entry whose atom was missing or unparseable: the byte-parsed
    // primitives' fault split — a missing atom is `Absent`, a
    // present-but-unparseable one `NotScalar` with the offending atom's text.
    def scalarFault[value](reader: Tel.Reader^, expected: Text, sentinel: value): value =
      if reader.primaryPresent
      then
        reader.fault(Tel.Error.Reason.NotScalar(reader.primaryText.or(t""), expected))
        sentinel
      else
        reader.fault(Tel.Error.Reason.Absent) yet sentinel

    // Focus bookkeeping for one field read, compiled away when the ambient
    // `Foci` is the inert default — the same short-circuit as the derived
    // parser's loop.
    //
    // `contingency.focus` runs its transform in a `finally`, after the block, so
    // by then the parser has read this field's entry — and, if the field is a
    // record, entries deeper than it. The keyword span is therefore captured
    // *before* the block, when the parser is still parked on this entry, and the
    // value span is asked for afterwards against the ordinal captured with it:
    // it answers only if the entry read was this one. A leaf field gets its
    // value; a record field, whose block descended, gets its keyword.
    // The block reads on with the reader it is given the position of.
    inline def focusing[result](foci: Foci[Tel.Focus], reader: Tel.Reader^, keyword: Text)
      ( inline block: ->{caps.any, reader} result )
    :   result =

      if !foci.active then block else
        val ordinal = reader.entryOrdinal
        val keywordSpan = reader.keywordSpan

        focus(using foci):
          val value = reader.valueSpan(ordinal)
          descend(prior, keyword, if value.exists then value else keywordSpan)

        . apply(block)

    // As `focusing`, but for a field with no entry of its own in the source — a
    // keyword that never arrived, or the tail of a repeatable field gathered
    // once the entry loop has finished. The parser is parked on whatever it read
    // last, which is not this field, so the focus takes its pointer and no span
    // rather than one pointing at unrelated text.
    inline def focusingUnlocated[result](foci: Foci[Tel.Focus], keyword: Text)
      ( inline block: => result )
    :   result =

      if foci.active then focus(using foci)(descend(prior, keyword))(block) else block

    // Linear keyword dispatch for the general step — an unpackable wire
    // keyword, or any keyword of a `@name`-annotated record.
    def keywordIndex(keys: Array[String]^{}, keyword: Text): Int =
      val name: String = keyword.s

      keys.spot{ index => keys(index) == name }.lay(-1): ordinal => ordinal.n0

    // The repeatable-field hooks, looking through the `Field.Adapter` — for
    // staged parsers, which cannot name the private `Gathering` trait. A
    // field gathers only when its (unwrapped) instance is a repeatable
    // `Gathering`, exactly the derived engine's test.
    def repeats(parsing: Tel.Parsing): Boolean =
      val actual = unwrap(parsing)
      actual.repeatable && actual.isInstanceOf[Gathering]

    def parseElement(parsing: Tel.Parsing, reader: Tel.Reader^, indent: Int): Any =
      (unwrap(parsing): @unchecked) match
        case gathering: Gathering => gathering.parseElement(reader, indent)

    // One element of a repeatable field built from a positionally-assigned
    // atom (§19.2): occurrences may split between inline atoms and later
    // same-keyword children.
    def parseAtomElement(parsing: Tel.Parsing, text: Text)(using Tactic[Tel.Error]): Any =
      (unwrap(parsing): @unchecked) match
        case gathering: Gathering => gathering.parseAtomElement(text)

    def gathered[value](parsing: Tel.Parsing, elements: List[Any]): value =
      (unwrap(parsing): @unchecked) match
        case gathering: Gathering => Universal.cast[value](gathering.gathered(elements))

    // ── §19.2 positional assignment support for staged parsers ──
    //
    // Staged parsers are generated into user modules, so the atom phase is
    // reached through public support points carrying neutral references, as
    // the reader and field instances are. `positionalTable` is built once
    // per generated instance (a lazy val); `positionalAssign` runs the atom
    // phase for one entry line, and the two accessors read its per-field
    // result by index — so generated code needs no collection API.

    def positionalTable
      ( keys:      Array[String]^{},
        natures:   Array[Tel.Nature]^{},
        instances: Array[Tel.Field | Null]^{},
        fallbacks: Array[Any]^{} )
    :   AnyRef =

      val count = keys.length
      val profiles = new scala.Array[Positional.Profile](count)
      var index = 0

      while index < count do
        val instance = instances.readUnchecked(index)

        // A primitive field's nature is fixed by its type at expansion; an
        // instance-backed field's comes from the instance itself.
        val nature = if instance == null then natures.readUnchecked(index) else instance.nature
        val repeatable = instance != null && instance.repeatable
        val optional = instance != null && instance.optional

        // As in the derived engines: a Flag field is never required (its
        // absence reads `false`), so the skip rule may pass over it.
        profiles(index) =
          Positional.Profile
            ( keys.readUnchecked(index).tt,
              nature,
              repeatable,
              required =
                nature != Tel.Nature.Flag &&
                  !(optional ||
                    Universal.cast[Optional[Any]](fallbacks.readUnchecked(index)).present) )

        index += 1

      // The table and assignment travel as neutral carriers: both are fresh,
      // self-contained arrays of pure data, so the rim cast is honest — the
      // same discipline as `takeAtoms` and `Field.Adapter`.
      Universal.cast[AnyRef](profiles)

    def positionalAssign(table: AnyRef, atoms: Array[Tel.Atom]^{})(using Tactic[Tel.Error])
    :   AnyRef =

      val profiles = Universal.cast[scala.Array[Positional.Profile]](table)

      val assigned =
        Positional.assign(atoms, Universal.cast[Array[Positional.Profile]^{}](profiles))

      val result = new scala.Array[scala.Array[Text]](profiles.length)
      var index = 0

      while index < profiles.length do
        // The slot's atoms are a linked list, so `size` is a walk; `linearSize`
        // acknowledges it (the array has to be sized before it can be filled).
        val atomList = assigned.readUnchecked(index)
        val slot = new scala.Array[Text](atomList.size)

        atomList.each: atom => slot(ordinal.n0) = Positional.text(atom)

        result(index) = slot
        index += 1

      Universal.cast[AnyRef](result)

    def positionalCount(assignment: AnyRef, index: Int): Int =
      Universal.cast[scala.Array[scala.Array[Text]]](assignment)(index).length

    def positionalText(assignment: AnyRef, index: Int, occurrence: Int): Text =
      Universal.cast[scala.Array[scala.Array[Text]]](assignment)(index)(occurrence)

    // §20.2 step 5c from a staged parser: a non-repeatable field filled by a
    // positional atom, then again by a same-keyword child.
    def duplicateFill()(using Tactic[Tel.Error]): Unit =
      raise(Tel.Error(Tel.Error.Reason.NonRepeatableTooMany))

    // The byte-parsed primitives' `parseAtom` semantics, for a staged
    // parser's positionally-assigned atom: an unparseable value is
    // `NotScalar` with the offending text, as on both other paths.
    def atomInt(text: Text)(using Tactic[Tel.Error]): Int =
      val parsed = safely(text.as[Int])
      parsed.or(raise(Tel.Error(Tel.Error.Reason.NotScalar(text, t"Int"))) yet 0)

    def atomLong(text: Text)(using Tactic[Tel.Error]): Long =
      val parsed = safely(text.as[Long])
      parsed.or(raise(Tel.Error(Tel.Error.Reason.NotScalar(text, t"Long"))) yet 0L)

    def atomBoolean(text: Text)(using Tactic[Tel.Error]): Boolean =
      if text == t"true" then true else if text == t"false" then false
      else raise(Tel.Error(Tel.Error.Reason.NotScalar(text, t"Boolean"))) yet false

    // Field instances travel wrapped in the `Field.Adapter`; the engine
    // looks through it for repeatability and element hooks.
    private def unwrap(parsing: Tel.Parsing): Tel.Parsing = parsing match
      case adapter: Tel.Field.Adapter[?] => adapter.source
      case other                         => other

    // The derived product parser's engine. `fields0` is an explicit thunk
    // (nameable in the capture set, unlike a by-name) evaluated lazily, so
    // recursive derivation can defer sibling resolution; it yields, per
    // field, the wire keyword, the field's parser and its declared default
    // (or `Unset`). The entry loop lives here, in an ordinary method body —
    // no Wisteria per-field lambda ever closes over the reader.
    def product[derivation]
      ( fields0: () => Array[(String, Tel.Parsing, Any)]^{},
        make:    Array[Any]^{} -> derivation )
      ( using foci: Foci[Tel.Focus], tactic: Tactic[Tel.Error] )
    :   ((derivation is Tel.Field)^{fields0, tactic}) =

      new Tel.Field:
        type Self = derivation

        private lazy val fields: Array[(String, Tel.Parsing, Any)]^{} = fields0()
        private lazy val keys: Array[String]^{} = fields.remap(_(0))

        // Per-field positional profiles for the §19.2 atom pre-pass,
        // computed from the same table as the keyword dispatch. A Flag
        // field is never required: its absence parses `false`, so the skip
        // rule may pass over it — which the canonical encoder relies on
        // when it elides a false flag from a run.
        private lazy val profiles: Array[Positional.Profile]^{} =
          fields.remap: (key, parsing, fallback) =>
            val actual = unwrap(parsing)

            Positional.Profile
              ( key.tt,
                actual.nature,
                actual.repeatable,
                required = actual.nature != Tel.Nature.Flag &&
                  !(actual.optional || Universal.cast[Optional[Any]](fallback).present) )

        def shape(): Morphology =
          val entries: List[(Text, Morphology)] =
            fields.remap { (key, parser, _) => (key.tt, parser.shape()) }.to[List]

          Morphology.Obj
            ( entries, entries.sweep { case (key, shape) if !shape.optional => key } )

        private def indexOf(keyword: Text): Int =
          val named = keys
          val name: String = keyword.s

          named.spot{ index => named(index) == name }.lay(-1):
            ordinal => ordinal.n0

        // The value of a record field is its children, one level deeper than
        // its own entry line — after the entry line's own atoms fill fields
        // positionally (§19.2).
        def parse(reader: Tel.Reader^, indent: Int): derivation =
          parseFields(reader, indent + 1, reader.lineAtoms())

        // A whole document's fields sit at indent zero; the root carries no
        // atoms (§20.2).
        override def parse(reader: Tel.Reader^): derivation =
          parseFields(reader, 0, Array.empty)

        private def parseFields(reader: Tel.Reader^, indent: Int, atoms: Array[Tel.Atom]^{})
        :   derivation =

          val entries = fields
          val count = entries.length
          val values = new scala.Array[Any](count)
          val atomFilled = new scala.Array[Boolean](count)
          var index = 0

          while index < count do
            values(index) = AbsentSlot
            index += 1

          // With the inert default `Foci`, per-field `focus` wrapping would
          // observably do nothing, so the hot loop skips it.
          val focused = foci.active

          // §19.2 positional pre-pass (issue #1694): the entry line's atoms
          // fill fields in declaration order before the keyword loop, so a
          // repeatable field's later same-keyword children append after them
          // (§18.3 step 4 — atoms precede children).
          if atoms.length > 0 then
            val assigned = Positional.assign(atoms, profiles)(using tactic)
            var slot = 0

            while slot < assigned.length do
              // The head pattern both guards the block and names the atom the
              // non-repeatable branch parses.
              assigned.readUnchecked(slot) match
                case slotAtoms @ (firstAtom :: _) =>
                  val parsing = unwrap(entries.readUnchecked(slot)(1))

                  inline def positioned[result](inline block: => result): result =
                    focusing(foci, reader, keys.readUnchecked(slot).tt)(block)

                  parsing match
                    case gathering: Gathering if parsing.repeatable =>
                      val buffer = scala.collection.mutable.ListBuffer.empty[Any]

                      slotAtoms.each: atom =>
                        buffer += positioned(gathering.parseAtomElement(Positional.text(atom)))

                      values(slot) = buffer

                    case _ =>
                      atomFilled(slot) = true

                      values(slot) =
                        if parsing.nature == Tel.Nature.Flag
                        then positioned(parsing.parseFlag())
                        else positioned(parsing.parseAtom(Positional.text(firstAtom)))

                // An empty slot took no atoms.
                case _ => ()

              slot += 1

          // The keyword loop is match-driven: the concrete-scrutinee match on the
          // freshly-read keyword both ends the loop (on `Unset`) and names the
          // `Text` once per iteration — no re-read of the slot, and no closure
          // allocated per iteration.
          var scanning = true

          while scanning do reader.keyword(indent).absolve match
            case Unset => scanning = false

            case keyword: Text =>
              val found = indexOf(keyword)

              if found < 0 then reader.skipEntry(indent)
              else
                val parsing = unwrap(entries.readUnchecked(found)(1))

                parsing match
                  case gathering: Gathering if parsing.repeatable =>
                    // Every occurrence of a repeatable field accumulates, in
                    // document order — the AST's gather-all semantics.
                    val buffer = values(found) match
                      case buffer: scala.collection.mutable.ListBuffer[?] =>
                        Universal.cast[scala.collection.mutable.ListBuffer[Any]](buffer)

                      case _ =>
                        val buffer = scala.collection.mutable.ListBuffer.empty[Any]
                        values(found) = buffer
                        buffer

                    buffer +=
                      ( if focused
                        then focusing(foci, reader, keys.readUnchecked(found).tt):
                          gathering.parseElement(reader, indent)
                        else gathering.parseElement(reader, indent) )

                  case _ =>
                    // A non-repeatable field keeps its first occurrence — the
                    // AST's `field()` semantics — and skips the rest. When the
                    // first fill came from a positional atom, the duplicate is
                    // §20.2 step 5c's E308 (the atom wins).
                    if !Universal.eq(Universal.cast[AnyRef](values(found)), AbsentSlot) then
                      if atomFilled(found)
                      then raise(Tel.Error(Tel.Error.Reason.NonRepeatableTooMany))(using tactic)

                      reader.skipEntry(indent)
                    else
                      values(found) =
                        if focused
                        then focusing(foci, reader, keys.readUnchecked(found).tt):
                          entries.readUnchecked(found)(1).parse(reader, indent)
                        else entries.readUnchecked(found)(1).parse(reader, indent)

          index = 0
          var failedSlots = false

          while index < count do
            val parsing = unwrap(entries.readUnchecked(index)(1))

            if parsing.repeatable then
              val elements: List[Any] = values(index) match
                case buffer: scala.collection.mutable.ListBuffer[?] => buffer.to(List)
                case _                                              => Nil

              parsing match
                case gathering: Gathering =>
                  // A repeatable field never consults the declared default:
                  // zero occurrences build the empty collection, as the AST
                  // derivation decodes an empty synthetic document.
                  values(index) =
                    if focused then
                      focus(descend(prior, keys.readUnchecked(index).tt))
                        ( gathering.gathered(elements) )
                    else
                      gathering.gathered(elements)

                case _ => ()
            else if Universal.eq(Universal.cast[AnyRef](values(index)), AbsentSlot) then
              val fallback = Universal.cast[Optional[Any]](entries.readUnchecked(index)(2))

              if fallback.present then values(index) = fallback
              else if focused then
                // Absent keys are only discovered here, after the entry region is fully
                // consumed, so EVERY missing field can accrue: the venture delimits
                // `absent()`'s abort (the `Tactic` is a call-time parameter, not
                // resolution-captured), records it at this field's focus, and continues.
                focus(descend(prior, keys.readUnchecked(index).tt)):
                  val ventured = venture(entries.readUnchecked(index)(1).absent())
                  if ventured.ready then values(index) = ventured.vouch else failedSlots = true
              else
                values(index) = entries.readUnchecked(index)(1).absent()

            index += 1

          // Construction is gated on a full set of clean slots, so user constructor code never
          // sees a garbage value; on failure the returned value is never used (the caller's
          // tracking scope is tainted by the errors recorded above).
          if failedSlots then Universal.cast[derivation](null)
          else make(Universal.cast[Array[Any]^{}](values))

  // The direct-parsing counterpart of `Tel.Decodable`: consumes compound
  // entries from a `Tel.Reader` instead of walking a materialized `Tel`, so
  // `read[value in Tel]` can instantiate values without building the
  // document's AST. `Parsable` is the opt-in surface: explicit instances,
  // `Tel.Parsable.derived`, and the read trigger. It has no blanket fallback
  // given, so no read changes behavior until a type opts in; the fallback
  // belongs to its operational sibling, `Tel.Field`.
  trait Parsable extends Parsing

  object Field:
    // Adapts an opted-in nominal instance (or any other `Parsing`) for use
    // as a field parser. A named class (with the wrapped instance held as a
    // neutral carrier and reasserted at the rim, preserving the declared
    // capture) so the derived product parser can look through it when it
    // needs the underlying instance's repeatability and element hooks.
    private[stratiform] final class Adapter[value](source0: AnyRef) extends Tel.Field:
      type Self = value

      private[stratiform] def source: value is Tel.Parsing =
        Universal.cast[value is Tel.Parsing](source0)

      def parse(reader: Tel.Reader^, indent: Int): value = source.parse(reader, indent)
      override def parse(reader: Tel.Reader^): value = source.parse(reader)
      def shape(): Morphology = source.shape()
      override def repeatable: Boolean = source.repeatable
      override def nature: Tel.Nature = source.nature
      override def optional: Boolean = source.optional
      override def absent()(using Tactic[Tel.Error]): value = source.absent()
      override def parseAtom(text: Text)(using Tactic[Tel.Error]): value = source.parseAtom(text)
      override def parseFlag()(using Tactic[Tel.Error]): value = source.parseFlag()

    def apply[value](parsing: (value is Tel.Parsing)^)
    :   ((value is Tel.Field)^{parsing}) =

      Universal.cast[(value is Tel.Field)^{parsing}]:
        Adapter[value](Universal.cast[AnyRef](parsing))

  // The operational face of direct parsing: how a field's value is read from
  // a `Tel.Reader`, whether directly or through the AST bridge. This is the
  // typeclass the product derivation resolves per field: `Tel2` carries its
  // element-wise instances and `Tel3` the universal fallback — declared as
  // members of this companion (like `Tel2.decodable`) so Wisteria's wrapper
  // detection excludes the fallback during codec probing.
  trait Field extends Parsing

  // Type assignment algorithm per §20.2 of the TEL specification.
  //
  // Document-conformance violations (E301-E311) go through `recoverNode` and
  // so record-and-continue under an accrual boundary, per §19.5; schema
  // errors (E210/E218) abort, because a malformed schema offers no document-
  // level recovery. Out of scope here: §20.1 schema-validity checking (E2xx
  // beyond reference resolution) and tabulation-aware column assignment.
  //
  // A `Tel.Error` raised during assignment carries no span of its own: its
  // location rides on the accrued `Tel.Focus`, whose pointer names the
  // compound being assigned (with an occurrence index after a repeatable
  // member's keyword, so that siblings sharing a keyword are told apart) and
  // whose span `supplementKeyPositions` fills in at the end of the walk.
  object Type:
    import Tel.Error.Reason

    // Record an E2xx/E3xx validation error and continue with `continuation` —
    // the §19.5 `IgnoreErroneousNode` recovery: discard the offending node and
    // keep validating siblings. Under the default `Tactic.Throw` `raise` throws,
    // preserving fail-fast validation; under a `validate[Tel.Focus]` boundary's
    // `Tactic.Track` it accrues and the continuation supplies the skipped value.
    private inline def recoverNode[value](reason: Reason)(continuation: => value)
      ( using Tactic[Tel.Error], Foci[Tel.Focus] )
    :   value =

      raise(Tel.Error(reason)) yet continuation

    // §20.2 RECOMMENDED defence against pathologically deep documents: type
    // assignment fail-stops beyond this many levels of compound nesting. It
    // carries no E-code because it is a property of the implementation, not
    // of the document.
    private val nestingLimit = 256

    // The §21 checks that accompany one assignment walk. The codec-free
    // overloads run none (mirroring §21.4's no-callback rule, and so that a
    // schema's own `tels` bootstrap never needs a registry); a registry brings
    // the named validators and the declared patterns (§21.8); a resolver adds
    // the encoding checks (§21.7).
    private case class Checks
      ( validators: Optional[Tel.Validator.Registry] = Unset,
        codecs:     Optional[Tel.Codec.Resolver]     = Unset )

    def assign(tel: Tel, schema: Tels): Tel.Element raises Tel.Error tracks Tel.Focus =
      assign(tel, schema, Checks())

    def assign(tel: Tel, schema: Tels, validators: Tel.Validator.Registry)
    :   Tel.Element raises Tel.Error tracks Tel.Focus =

      assign(tel, schema, Checks(validators))

    // As above, additionally checking each scalar's declared encoding
    // (§21.7) against `codecs`: the encoder must accept the value (E312)
    // and the name must resolve (E313). Callers of the codec-free
    // overloads skip encoding checks entirely, mirroring §21.4's
    // no-callback rule.
    def assign
      ( tel:        Tel,
        schema:     Tels,
        validators: Tel.Validator.Registry,
        codecs:     Tel.Codec.Bindings )
    :   Tel.Element raises Tel.Error tracks Tel.Focus =

      assign(tel, schema, Checks(validators, Tel.Codec.Resolver(codecs)))

    private def assign(tel: Tel, schema: Tels, checks: Checks)
    :   Tel.Element raises Tel.Error tracks Tel.Focus =

      val compounds: Array[Tel.Compound]^{} = tel.subtree.children.bind(_.compounds)
      val rootChildren = assignChildren(compounds, schema.document, schema, 1, checks)

      val rootElements =
        applyConstraints(schema.document, Array.empty[Tel.Element], rootChildren, schema, checks)

      val root =
        Tel.Element.Node
          ( keywordIndex = Unset, elementType = schema.document, children = rootElements )

      checkStruct(root, schema.document, checks)

      // Locate every focus accrued by the walk against the root, at the
      // *keyword*: schema violations are about a member, not about the text of
      // its value, and an unknown keyword may have no value at all. The §21
      // checks run inside the walk, under the same per-compound foci, so a
      // rejected value or struct is located like any other violation.
      Tel.supplementKeyPositions(tel)

      root

    // The message a validator's diagnostic carries, which E310 repeats: the
    // field-wise detail of a `Diagnostic.Struct` and the intra-value span of a
    // `Diagnostic.Scalar` have no place on a `Tel.Error` yet, and are dropped.
    private def messageOf(diagnostic: Tel.Validator.Diagnostic): Text = diagnostic match
      case Tel.Validator.Diagnostic.Scalar(message, _) => message
      case Tel.Validator.Diagnostic.Struct(message, _) => message

    // §21's checks on one scalar value, run where its `Value` element is built
    // — under the focus of the compound supplying it, so that under a
    // `validate[Tel.Focus]` boundary a rejection names that compound. Nothing
    // runs without a registry.
    private def checkScalar(scalarType: Tels.Scalar, text: Text, checks: Checks)
    :   Unit raises Tel.Error tracks Tel.Focus =

      checks.validators.let: registry =>
        scalarType.validators.each: name =>
          registry(Tel.Validator.Request.Scalar(name, text)) match
            case Tel.Validator.Response.Valid => ()

            case Tel.Validator.Response.Invalid(diagnostic) =>
              recoverNode(Reason.ValidatorRejected(messageOf(diagnostic)))(())

        // §21.8: each declared pattern must match the *entire* value text,
        // AND-conjoined, in declaration order. `Motif.matches` is already
        // whole-input anchored, which is exactly the spec's `\A(?:p)\z`.
        //
        // A pattern that does not compile means assignment was asked of a
        // schema that never passed `Tels.Validation` (which raises E222 for
        // exactly this); report it as the schema fault it is rather than as
        // a value mismatch, and never as satisfied.
        scalarType.patterns.each: pattern =>
          stratiform.Patterns.compile(pattern) match
            case motif: praxinoscope.Motif =>
              if !motif.matches(text) then recoverNode(Reason.PatternRejected)(())

            case _ =>
              recoverNode(Reason.InvalidPattern)(())

        // §21.7: the encoding check runs after the declared validators and
        // the declared patterns, in the same AND-conjunction.
        scalarType.encoding.let: name =>
          checks.codecs.let: resolver =>
            resolver(name) match
              case codec: Tel.Codec => codec.encode(text) match
                case Tel.Codec.Encoded.Bytes(_)   => ()
                case Tel.Codec.Encoded.Invalid(_) => recoverNode(Reason.EncodingRejected)(())

              case _ => recoverNode(Reason.EncodingUnresolved)(())

    // The struct's named validators (§21), run once its `Node` is complete —
    // children assigned and constraints applied — under the focus of the
    // compound it was built from.
    private def checkStruct(node: Tel.Element.Node, struct: Tels.Struct, checks: Checks)
    :   Unit raises Tel.Error tracks Tel.Focus =

      checks.validators.let: registry =>
        struct.validators.each: name =>
          registry(Tel.Validator.Request.Struct(name, node)) match
            case Tel.Validator.Response.Valid => ()

            case Tel.Validator.Response.Invalid(diagnostic) =>
              recoverNode(Reason.ValidatorRejected(messageOf(diagnostic)))(())

    private def resolveType(t: Tels.Type, schema: Tels): Tels.Type raises Tel.Error =
      t match
        case Tels.Reference(name) =>
          schema.records.seek(_.name == name).lay:
            schema.scalars.seek(_.name == name).lay:
              if schema.selects.seek(_.name == name).present
              then abort(Tel.Error(Reason.ReferenceKindMismatch))
              else abort(Tel.Error(Reason.UnresolvedReference))

            . apply: scalarDef => scalarDef.scalar

          . apply: record => Tels.Struct(record.members, record.validators)

        case other => other

    private case class KeywordEntry
      ( flatIndex: Int,
        ordinal:   Int,
        entryType: Tels.Type,
        member:    Tels.Member,
        variant:   Optional[Tels.Variant] = Unset )

    // Builds a map from keyword Text → KeywordEntry where `flatIndex`
    // is the **flat keyword index** per BinTEL §5: each Field
    // contributes 1 entry, each SelectRef contributes 1 entry per
    // variant in the referenced SelectDefinition. The flat index
    // identifies the unique keyword position in the parent's flat-
    // keyword sequence — used as the `keywordIndex` of every
    // Tel.Element produced from this parent. `ordinal` is the member
    // index in `parent.members`: all variants of one SelectRef share
    // it, which is what lets them interleave under the §20.2 step 4c
    // contiguity rule.
    private def keywordMap(parent: Tels.Struct, schema: Tels)
    :   Map[Text, KeywordEntry] raises Tel.Error =

      val builder = Registry[Text, KeywordEntry]()
      var idx = 0
      var flatIdx = 0

      while idx < parent.members.length do
        parent.members.readUnchecked(idx) match
          case f: Tels.Field =>
            builder(f.keyword) = KeywordEntry(flatIdx, idx, f.fieldType, f)
            flatIdx += 1

          case s: Tels.SelectRef =>
            val selectDef = schema.selects.seek(_.name == s.reference).or:
              abort(Tel.Error(Reason.UnresolvedReference))

            var v = 0

            while v < selectDef.variants.length do
              val variant = selectDef.variants.readUnchecked(v)

              builder(variant.keyword) =
                KeywordEntry(flatIdx + v, idx, variant.variantType, s, Optional(variant))

              v += 1

            flatIdx += selectDef.variants.length

          case _: Tels.Exclude => ()

        idx += 1

      Map.freeze(builder)

    private def atomAssignable(member: Tels.Member, schema: Tels): Boolean raises Tel.Error =
      member match
        case f: Tels.Field =>
          resolveType(f.fieldType, schema) match
            case _: Tels.Scalar => true
            case Tels.Flag      => true
            case _              => false

        case s: Tels.SelectRef =>
          val selectDef = schema.selects.seek(_.name == s.reference).or:
            abort(Tel.Error(Reason.UnresolvedReference))

          selectDef.variants.all: v =>
            resolveType(v.variantType, schema) match
              case Tels.Flag => true
              case _         => false

        case _: Tels.Exclude => false

    private def selectDefinitionOf(select: Tels.SelectRef, schema: Tels)
    :   Tels.SelectDefinition raises Tel.Error =

      schema.selects.seek(_.name == select.reference).or:
        abort(Tel.Error(Reason.UnresolvedReference))

    // Effective polarity per §20: `required` unless declared `Loose`.
    private def requiredOf(member: Tels.Member): Boolean = member match
      case f: Tels.Field      => f.required != Tels.Polarity.Loose
      case s: Tels.SelectRef  => s.required != Tels.Polarity.Loose
      case _: Tels.Exclude    => false

    private def repeatableOf(member: Tels.Member): Boolean = member match
      case f: Tels.Field      => f.repeatable == Tels.Polarity.Loose
      case s: Tels.SelectRef  => s.repeatable == Tels.Polarity.Loose
      case _: Tels.Exclude    => false

    // Flag-shaped per §20.2 step 3a: a Field resolving to Flag, or a
    // SelectRef all of whose variants resolve to Flag.
    private def flagShaped(member: Tels.Member, schema: Tels): Boolean raises Tel.Error =
      member match
        case f: Tels.Field =>
          resolveType(f.fieldType, schema) match
            case Tels.Flag => true
            case _         => false

        case s: Tels.SelectRef => atomAssignable(s, schema)
        case _: Tels.Exclude   => false

    private def keywordMatches(member: Tels.Member, text: Text, schema: Tels)
    :   Boolean raises Tel.Error =

      member match
        case f: Tels.Field      => f.keyword == text
        case s: Tels.SelectRef  => selectDefinitionOf(s, schema).variants.exists(_.keyword == text)
        case _: Tels.Exclude    => false

    // Track both the member position (`pos` in parent.members) and the
    // running flat keyword index (`flatPos`) — Tel.Element.keywordIndex
    // uses flat positions per BinTEL §5.
    private def assignAtoms
      ( atoms:  Array[Tel.Atom]^{},
       parent: Tels.Struct,
       schema: Tels,
       checks: Checks )
    :   Array[Tel.Element]^{} raises Tel.Error tracks Tel.Focus =

      val results = scala.collection.mutable.ArrayBuffer.empty[Tel.Element]
      var pos = 0
      var flatPos = 0
      var i = 0

      def flatWidthOf(member: Tels.Member): Int = member match
        case _: Tels.Field      => 1
        case _: Tels.Exclude    => 0

        case s: Tels.SelectRef =>
          schema.selects.seek(_.name == s.reference).lay(0)(_.variants.length)

      while i < atoms.length do
        val atomText = atoms.readUnchecked(i) match
          case Tel.Atom.Inline(t, _)  => t
          case Tel.Atom.Source(t)     => t
          case Tel.Atom.Literal(_, t) => t

        // §20.2 step 3a: advance past non-required members that cannot take
        // this atom — those that are not atom-assignable, or are Flag-shaped
        // with a keyword the atom's text does not match. A Scalar member is
        // never skipped; a required member is never skipped.
        var scanning = true

        while scanning && pos < parent.members.length do
          val member = parent.members.readUnchecked(pos)

          val skippable = member match
            case _: Tels.Exclude => true

            case _ =>
              !requiredOf(member) &&
                (!atomAssignable(member, schema) ||
                  (flagShaped(member, schema) && !keywordMatches(member, atomText, schema)))

          if skippable then
            flatPos += flatWidthOf(member)
            pos += 1
          else
            scanning = false

        if pos >= parent.members.length then
          // §20.2 step 3b: more atoms than assignable member positions.
          // Recovery drops the whole excess run, reported once.
          recoverNode(Reason.TooManyAtoms)(())
          i = atoms.length
        else
          if !atomAssignable(parent.members.readUnchecked(pos), schema) then
            // §20.2 step 3c: an atom arrived at a required member that can
            // only be filled by compound children. Recovery drops the atom;
            // the member may still be filled by a child.
            recoverNode(Reason.AtomAtNonAssignablePos)(())
          else
            parent.members.readUnchecked(pos) match
              case f: Tels.Field =>
                resolveType(f.fieldType, schema) match
                  case s: Tels.Scalar =>
                    checkScalar(s, atomText, checks)
                    results += Tel.Element.Value(flatPos, s, atomText)

                    if f.repeatable != Tels.Polarity.Loose then
                      flatPos += 1
                      pos += 1

                  case Tels.Flag =>
                    if atomText == f.keyword then
                      results += Tel.Element.Node(flatPos, Tels.Flag, Array.empty)

                      if f.repeatable != Tels.Polarity.Loose then
                        flatPos += 1
                        pos += 1
                    else
                      // §20.2 step 3d: a required Flag member's atom must
                      // match its keyword. Recovery drops the atom.
                      recoverNode(Reason.AtomFlagKeywordMismatch)(())

                  case _ => () // unreachable behind `atomAssignable`

              case s: Tels.SelectRef =>
                val selectDef = selectDefinitionOf(s, schema)

                selectDef.variants.indexed.seek(_(0).keyword == atomText).absolve match
                  case (_, variantOffset: Ordinal @unchecked) =>
                    results += Tel.Element.Node(flatPos + variantOffset.n0, Tels.Flag, Array.empty)

                    if s.repeatable != Tels.Polarity.Loose then
                      flatPos += selectDef.variants.length
                      pos += 1

                  case Unset =>
                    // §20.2 step 3d: no variant keyword matches the atom at a
                    // required all-Flag SelectRef. Recovery drops the atom.
                    recoverNode(Reason.AtomVariantUnmatched)(())

              case _: Tels.Exclude => () // consumed by the skip scan

          i += 1

      Array.from(results)

    private def assignChildren
      ( compounds: Array[Tel.Compound]^{},
       parent:    Tels.Struct,
       schema:    Tels,
       depth:     Int,
       checks:    Checks )
    :   Array[Tel.Element]^{} raises Tel.Error tracks Tel.Focus =

      val km = keywordMap(parent, schema)
      val results = scala.collection.mutable.ArrayBuffer.empty[Tel.Element]
      var currentMember = -1
      val seenMembers = Pool[Int]()

      // How many compounds of each keyword have been seen so far among these
      // siblings, keyed by the keyword's flat index: the next one's occurrence
      // index, when its member is repeatable.
      val occurrences = Registry[Int, Int]()

      compounds.extent.each: i =>
        val compound = compounds(i)
        val entry = km.at(compound.keyword)

        // A repeatable member's occurrences are told apart by a zero-based index
        // component after the keyword, as TELP's shadowing rule reads one (§5):
        // `/module/2/source`. It counts the compounds among these siblings with
        // this keyword, which is what `locate` counts too; the semantic model's
        // occurrence sequence additionally counts any atoms the parent line
        // assigned to the member, so the two agree unless a repeatable member
        // is filled both positionally and by children. A non-repeatable member's
        // single occurrence, and an unknown keyword, take no index.
        val occurrence: Optional[Int] = entry match
          case entry: KeywordEntry if repeatableOf(entry.member) =>
            val index = occurrences.fetch(entry.flatIndex, 0)
            occurrences(entry.flatIndex) = index + 1
            index

          case _ => Unset

        // Tag every error accrued for this compound (and its descendants) with
        // its keyword path — mirroring the decode derivation's per-field `focus`
        // — so that under a `validate[Tel.Focus]` boundary schema-validation
        // errors carry a pointer (and, for a tracked root, a source position via
        // `supplementKeyPositions`) instead of the bare document root.
        focus({
          val base = prior.let(_.pointer).or(Telp.Root)
          val indexed = occurrence.lay(base): index => base.prepend(index.show)
          Tel.Focus(indexed.prepend(compound.keyword))
        }):
          // An unrecognised keyword is skipped (`IgnoreErroneousNode`): record it and
          // emit no element, so remaining siblings are still validated.
          entry match
            case entry: KeywordEntry =>
              // §20.2 step 4c: all children of one member must form a single
              // contiguous run; variants of one SelectRef share an ordinal and
              // so interleave freely. Returning to an earlier member's run is
              // E309, reported once per returned-to run; the child is still
              // assigned.
              if entry.ordinal != currentMember then
                if currentMember >= 0 then seenMembers.add(currentMember)

                if seenMembers.has(entry.ordinal) then recoverNode(Reason.MembersNonContiguous)(())

                currentMember = entry.ordinal

              results += assignCompound(compound, entry, schema, depth, checks)

            case _ => recoverNode(Reason.UnknownKeyword)(())

      Array.from(results)

    private def applyConstraints
      ( parent:        Tels.Struct,
        atomElements:  Array[Tel.Element]^{},
        childElements: Array[Tel.Element]^{},
        schema:        Tels,
        checks:        Checks )
    :   Array[Tel.Element]^{} raises Tel.Error tracks Tel.Focus =

      val results = scala.collection.mutable.ArrayBuffer.empty[Tel.Element]
      atomElements.each(results += _)
      childElements.each(results += _)

      def flatWidth(member: Tels.Member): Int = member match
        case _: Tels.Field      => 1
        case _: Tels.Exclude    => 0

        case s: Tels.SelectRef =>
          schema.selects.seek(_.name == s.reference).lay(0)(_.variants.length)

      def indexOf(element: Tel.Element): Int = element match
        case Tel.Element.Node(idx, _, _)  => idx.or(-1)
        case Tel.Element.Value(idx, _, _) => idx

      var memberIdx = 0
      var flatStart = 0

      while memberIdx < parent.members.length do
        val member = parent.members.readUnchecked(memberIdx)
        val width = flatWidth(member)

        // §20.2 step 5a: atoms and compound children assigned to the member
        // count against the same budget. A member's elements all carry flat
        // keyword indexes within its flat range.
        val fillCount = results.count: element =>
          val idx = indexOf(element)
          idx >= flatStart && idx < flatStart + width

        member match
          case f: Tels.Field =>
            // A missing required member is reported under its own keyword path.
            // It has no compound in the source, so `withPosition` leaves the
            // position Unset (locate finds no node) — but the pointer still names
            // the absent field.
            if requiredOf(f) && fillCount == 0 then focus({
              val base = prior.let(_.pointer).or(Telp.Root)
              Tel.Focus(base.prepend(f.keyword))
            }):
              resolveType(f.fieldType, schema) match
                case s: Tels.Scalar => f.default match
                  case t: Text =>
                    checkScalar(s, t, checks)
                    results += Tel.Element.Value(flatStart, s, t)

                  case _ => recoverNode(Reason.RequiredMemberAbsent)(())

                case _ => recoverNode(Reason.RequiredMemberAbsent)(())

            // §20.2 step 5c; recovery reports the document invalid but
            // retains every occurrence.
            if !repeatableOf(f) && fillCount > 1 then recoverNode(Reason.NonRepeatableTooMany)(())

          case s: Tels.SelectRef =>
            // §20.2 step 5b: defaults exist only on Scalar Fields, so an
            // absent required SelectRef is always E307.
            if requiredOf(s) && fillCount == 0 then recoverNode(Reason.RequiredMemberAbsent)(())

            if !repeatableOf(s) && fillCount > 1 then recoverNode(Reason.NonRepeatableTooMany)(())

          case _: Tels.Exclude => ()

        flatStart += width
        memberIdx += 1

      // §21.6 Key Uniqueness (E314): among the keyed children filling this
      // parent's effectively repeatable members — across all such members
      // and keywords — key values must be pairwise distinct. Children are
      // complete by now (assignment is bottom-up), so positionally-assigned
      // key atoms and default-supplied key values are already materialized;
      // a keyed child whose key field is absent with no default simply has
      // no key Value and is excluded. Self-contained per §19.5: record and
      // continue, treating the duplicate as present.
      val seenKeys = Pool[Text]()

      def keyValueOf(element: Tel.Element): Optional[Text] = element match
        case node: Tel.Element.Node => resolveType(node.elementType, schema) match
          case struct: Tels.Struct =>
            var keyFlat: Optional[Int] = Unset
            var acc = 0
            var i = 0

            while i < struct.members.length do
              struct.members.readUnchecked(i) match
                case f: Tels.Field => if f.key && keyFlat.absent then keyFlat = acc
                case _             => ()

              acc += flatWidth(struct.members.readUnchecked(i))
              i += 1

            keyFlat.let: keyIdx =>
              var value: Optional[Text] = Unset

              node.children.each:
                case Tel.Element.Value(idx, _, text) =>
                  if idx == keyIdx && value.absent then value = text

                case _ =>
                  ()

              value

          case _ => Unset

        case _ => Unset

      memberIdx = 0
      flatStart = 0

      while memberIdx < parent.members.length do
        val member = parent.members.readUnchecked(memberIdx)
        val width = flatWidth(member)

        val repeatable = member match
          case f: Tels.Field     => repeatableOf(f)
          case s: Tels.SelectRef => repeatableOf(s)
          case _: Tels.Exclude   => false

        def keywordAt(idx: Int): Text = member match
          case f: Tels.Field => f.keyword

          case s: Tels.SelectRef =>
            val definition = selectDefinitionOf(s, schema)

            if idx - flatStart < definition.variants.length
            then definition.variants.readUnchecked(idx - flatStart).keyword
            else t""

          case _: Tels.Exclude => t""

        if repeatable then results.foreach: element =>
          val idx = indexOf(element)

          if idx >= flatStart && idx < flatStart + width then
            keyValueOf(element).let: keyValue =>
              if !seenKeys.admit(keyValue) then
                focus({
                  val base = prior.let(_.pointer).or(Telp.Root)
                  Tel.Focus(base.prepend(keywordAt(idx)))
                }):
                  recoverNode(Reason.DuplicateKeyValue)(())

        flatStart += width
        memberIdx += 1

      // §18.3: `Node.children` is in member order — every element filling
      // members[0], then every element filling members[1], and so on —
      // with atom-derived elements first (the atom pass inserted them
      // first) and compound-derived elements in source order within a
      // member. A stable sort by the flat index at which each element's
      // member begins does exactly that: the variant-fills of one
      // SelectRef share a base, so they keep their source order relative
      // to each other, and default-supplied values fall into place beside
      // their member. This is also BinTEL's canonical order (bintel.md
      // §7.2), which is what makes decoding an encoding return an
      // identical tree (P2, §22.4).
      val memberBases =
        val bases = scala.collection.mutable.ArrayBuffer.empty[Int]
        var flat = 0
        var m = 0

        while m < parent.members.length do
          val width = flatWidth(parent.members.readUnchecked(m))
          var j = 0
          while j < width do { bases += flat; j += 1 }
          flat += width
          m += 1

        bases

      def memberBase(element: Tel.Element): Int =
        val idx = indexOf(element)
        if idx >= 0 && idx < memberBases.length then memberBases(idx) else idx

      // `sortInPlaceBy` is stable, so equal keys keep their insertion order.
      results.sortInPlaceBy(memberBase)
      Array.from(results)

    private def assignCompound
      ( compound: Tel.Compound,
       entry:    KeywordEntry,
       schema:   Tels,
       depth:    Int,
       checks:   Checks )
    :   Tel.Element raises Tel.Error tracks Tel.Focus =

      if depth > nestingLimit then abort(Tel.Error(Reason.NestingLimitExceeded))

      val resolved = resolveType(entry.entryType, schema)

      resolved match
        case s: Tels.Struct =>
          val atomElements = assignAtoms(compound.atoms, s, schema, checks)
          val childCompounds: Array[Tel.Compound]^{} = compound.children.bind(_.compounds)
          val childElements = assignChildren(childCompounds, s, schema, depth + 1, checks)
          val allElements = applyConstraints(s, atomElements, childElements, schema, checks)
          val node = Tel.Element.Node(entry.flatIndex, s, allElements)
          checkStruct(node, s, checks)
          node

        case s: Tels.Scalar =>
          // §20.2 step 1: a Scalar-typed compound is a leaf with at most one
          // atom (of any presentation form) and no compound children. Extra
          // atoms are E302 and children are E301; recovery keeps the first
          // atom and ignores the children.
          if compound.atoms.length > 1 then recoverNode(Reason.TooManyAtoms)(())

          if compound.children.exists(!_.compounds.nil)
          then recoverNode(Reason.NonStructCompound)(())

          val text = compound.atoms.head.lay(t""):
            case Tel.Atom.Inline(t, _)  => t
            case Tel.Atom.Source(t)     => t
            case Tel.Atom.Literal(_, t) => t

          checkScalar(s, text, checks)
          Tel.Element.Value(entry.flatIndex, s, text)

        case Tels.Flag =>
          if !compound.atoms.nil || !compound.children.nil then
            recoverNode(Reason.FlagWithContent)(())

          Tel.Element.Node(entry.flatIndex, Tels.Flag, Array.empty)

        case _: Tels.Reference =>
          recoverNode(Reason.UnresolvedReference):
            Tel.Element.Node(entry.flatIndex, Tels.Flag, Array.empty)

  // Validator infrastructure per §21 of the TEL specification.
  object Validator:

    enum Request:
      case Scalar(method: Text, value: Text)
      case Struct(method: Text, element: Tel.Element.Node)

    enum Diagnostic derives Discernible:
      case Scalar
        ( message: Text,
          span:    Optional[(Int, Int)] = Unset )

      case Struct
        ( message: Text,
          fields:  Map[Text, Diagnostic] = Map.empty )

    enum Response derives Discernible:
      case Valid
      case Invalid(diagnostic: Diagnostic)

    object Registry:
      val builtins: Registry = new Registry:
        override def apply(request: Request): Response = request match
          case Request.Scalar(method, value) => method.s match
            case "string"     => Response.Valid
            case "identifier" => identifier(value)
            case "type-name"  => typeName(value)
            case "sigil"      => sigilCheck(value)
            case _            => unknown(method)

          case Request.Struct(method, _) =>
            Response.Invalid(Diagnostic.Struct(
              t"validator '${method}' not applicable to struct values"))

      def withFallback(custom: Registry): Registry = new Registry:
        override def apply(request: Request): Response =
          custom(request) match
            case Response.Valid                                       => Response.Valid
            case Response.Invalid(d) if isUnknown(d)                  => builtins(request)
            case other                                                => other

      private def isUnknown(d: Diagnostic): Boolean = d match
        case Diagnostic.Scalar(m, _) => m.starts(t"unknown validator")
        case _                       => false

      private def identifier(value: Text): Response =
        val s = value.s

        if s.isEmpty then fail(t"the identifier must not be empty", (0, 0))
        else if s.startsWith("-") then fail(t"the identifier must not begin with a hyphen", (0, 1))
        else if s.endsWith("-") then fail(t"the identifier must not end with a hyphen",
          (s.length - 1, s.length))
        else if s.contains("--") then fail(t"the identifier must not contain consecutive hyphens",
          (s.indexOf("--"), s.indexOf("--") + 2))
        else
          var i = 0

          while i < s.length do
            val c = s.charAt(i)

            if !(c == '-' || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')) then
              return fail
                ( t"identifier character '$c' must be lowercase ASCII letter, digit, or hyphen",
                  (i, i + 1) )

            i += 1

          Response.Valid

      private def typeName(value: Text): Response =
        val s = value.s

        if s.isEmpty then fail(t"the type name must not be empty", (0, 0))
        else
          val first = s.charAt(0)

          if !(first >= 'A' && first <= 'Z') then
            fail(t"the type name must start with an uppercase ASCII letter", (0, 1))
          else
            var i = 1

            while i < s.length do
              val c = s.charAt(i)

              if !((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) then
                return fail(t"type-name character '$c' must be ASCII alphanumeric", (i, i + 1))

              i += 1

            Response.Valid

      private def sigilCheck(value: Text): Response =
        val s = value.s

        if s.length != 1 then fail(t"the sigil must be a single character", (0, s.length))
        else
          val c = s.charAt(0)

          if c == ' ' || c == '\n' || c == '\r' || c == '\t' then
            fail(t"the sigil must not be whitespace", (0, 1))
          else if (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then
            fail(t"the sigil must not be a letter or digit", (0, 1))
          else if "()[]{}<>".indexOf(c.toInt) >= 0 then
            fail(t"the sigil must not be a parenthetical symbol", (0, 1))
          else if c == '+' then
            fail(t"the sigil must not be the layer-selection marker '+'", (0, 1))
          else
            Response.Valid

      private def unknown(method: Text): Response =
        Response.Invalid(Diagnostic.Scalar(t"unknown validator '${method}'"))

      private def fail(message: Text, span: (Int, Int)): Response =
        Response.Invalid(Diagnostic.Scalar(message, span))

    trait Registry:
      def apply(request: Request): Response

  // Scalar encodings per §21.7: a codec pairs an encoder from accepted
  // scalar texts to byte sequences with a decoder succeeding on exactly
  // the encoder's image (laws C1–C3). Codecs are application-defined;
  // this module defines only the interface and the binding mechanism.
  // The `tels` schema declares no encodings, so schema parsing and the
  // BinTEL self-contained bootstrap never require a codec.
  object Codec:
    enum Encoded:
      case Bytes(data: Data)
      case Invalid(message: Text)

    enum Decoded derives Discernible:
      case Value(text: Text)
      case Failure(message: Text)

    object Bindings:
      // No encoding name resolves: the configured-but-empty binding, under
      // which every declared encoding is E313/B13.
      val none: Bindings = _ => Unset

      // The two codecs BinTEL §8.4 defines, which an implementation that
      // supports acceptances binds by these names. Other schemas MAY use
      // them too; compose with application codecs through `orElse`.
      val builtins: Bindings = name => name.s match
        case "base-256"         => base256
        case "schema-signature" => schemaSignature
        case _                  => Unset

      // The fixed-width, order-preserving codecs of the Standard Codecs Specification:
      // `u8`–`u64`, `i8`–`i64`, `f64`, `uuid` and `blake3-256`. RaTEL binds all of them.
      val standard: Bindings = StandardCodecs(_)

      // Every codec this module defines: the standard codecs, and the two of BinTEL.
      val all: Bindings = name => builtins(name).or(standard(name))

      extension (bindings: Bindings)
        // The bindings resolving through `bindings` first, then `other`.
        def orElse(other: Bindings): Bindings = name => bindings(name).or(other(name))

    // The resolution point for encoding names (§21.4-style callback):
    // `Unset` means the name is not recognised (E313 at validation, B13
    // at BinTEL decode). Distinct from having *no* binding configured —
    // an absent binding skips encoding checks entirely, whereas a
    // configured binding that resolves nothing must report the error.
    trait Bindings:
      def apply(name: Text): Optional[Tel.Codec]

    // Resolve-once cache (§21.7): each distinct encoding name is
    // resolved at most once per run, a cached `Unset` recording a
    // definitive "unknown name" answer.
    final class Resolver(bindings: Bindings):
      private val cache: Registry.Shared[Text, Optional[Tel.Codec]] = Registry.Shared()

      // The binding is looked up outside the cache's block, which it might otherwise enter.
      def apply(name: Text): Optional[Tel.Codec] =
        if cache(_.defines(name)) then cache(_.fetch(name, Unset)) else
          val resolved = bindings(name)
          cache(_(name) = resolved)
          resolved

    // BinTEL §8.4 `base-256`: the accepted texts are the BASE-256 strings
    // (including the empty string); `encode` is the BASE-256 decoder and
    // `decode` the BASE-256 encoder, so every byte sequence is the
    // encoding of exactly one accepted text and laws C1–C4 hold by
    // construction. A rejection names every offending character, as
    // `Base256.decodeStrict` reports them.
    val base256: Codec = new Codec:
      def encode(text: Text): Encoded =
        import errorDiagnostics.emptyDiagnostics

        attempt[Base256.Error](Encoded.Bytes(Base256.decodeStrict(text)): Encoded).recover:
          case error: Base256.Error => Encoded.Invalid(error.message.text)

      def decode(bytes: Data): Decoded = Decoded.Value(Base256.encode(bytes))

    // BinTEL §8.4 `schema-signature`: as `base-256`, except that `encode`
    // additionally rejects any text whose bytes are not structurally a
    // schema signature (§8.2 decoding steps 1 and 2), so a malformed
    // signature is E312 at validation and a writer never runs the
    // palimpsest search on bytes that fail the structural checks.
    val schemaSignature: Codec = new Codec:
      def encode(text: Text): Encoded = base256.encode(text) match
        case Encoded.Bytes(data) =>
          if signatureComponents(data).present then Encoded.Bytes(data)
          else Encoded.Invalid(t"the bytes are not structurally a schema signature")

        case invalid => invalid

      def decode(bytes: Data): Decoded = base256.decode(bytes)

    // The number of components a schema signature encodes, when `data` is
    // structurally one at the BinTEL-pinned parameters (§8.2): the length
    // is 33 or `37 + 2·(n − 2)` for some `n ≥ 2`, and the XOR of every
    // byte is the pinned cadence byte `0x79`. `Unset` otherwise.
    def signatureComponents(data: Data): Optional[Int] =
      val length = data.length

      val count: Optional[Int] =
        if length == 33 then 1
        else if length >= 37 && (length - 37) % 2 == 0 then 2 + (length - 37)/2
        else Unset

      count.let: n =>
        val xor = data.fuse(0)(state ^ (next & 0xff))
        if xor == 0x79 then n else Unset

  trait Codec:
    def encode(text: Text): Tel.Codec.Encoded
    def decode(bytes: Data): Tel.Codec.Decoded

  // Declares that a Scala type's TEL scalar form carries the named §21.7
  // encoding. The name is a *literal type*, so the staged BinTEL parser
  // reads it at macro-expansion time, and the schema derivation reifies
  // the same declaration into the derived `Tels.Scalar`'s `encoding` —
  // one declaration, coherent across both layers:
  //
  //     given Money is Tel.Encoded["decimal-varint"] = Tel.Encoded()
  //
  // The declaring type also needs a `Decodable in Text` (and, to encode,
  // an `Encodable in Text`): the codec maps the scalar's semantic *text*
  // to bytes, exactly as at validation time.
  object Encoded:
    def apply[self, name <: Label](): self is Encoded[name] =
      new Encoded[name] { type Self = self }

  open class Encoded[name <: Label] extends prepositional.Typeclass

  object Acceptance:
    def apply(first: Alternative, rest: Alternative*): Acceptance =
      Acceptance(first :: rest)

    // The pinned coordinate of the built-in schema, and its 33-byte
    // signature: the BASE-256 palimpsest of the value hash of the canonical
    // `acceptance.tel`, which `SchemaResolver` recognises at step 1.
    val reference: Tel.Pragma.Reference = Tel.Pragma.Reference.acceptance
    val signature: Text = t"íΎẘĜϗpҷϗPgàѝǽẇῘεÃžẗv8rþοQļĒZᾱƨβEX"
    val signatureData: Data = Base256.decode(signature)

    // Reads a binary form: a framed §6.1 document, recognised by its magic
    // number and required to carry the built-in schema's signature, or
    // otherwise the bare document root. Either is decoded with the two
    // codecs bound, so an encoded signature or component arrives as its
    // BASE-256 text.
    def apply(data: Data)(using Tactic[Bintel.Error], Tactic[Error]): Acceptance =
      val body: Data =
        if data.starts(Bintel.magic) then
          val framed = Bintel.unframe(data)

          if !sameBytes(framed.signature, signatureData)
          then abort(Error(Error.Reason.WrongSchema(Base256.encode(framed.signature))))

          framed.body
        else
          data

      val root: Tel.Element =
        Bintel.decode(body, Tels.Axiom.acceptance, Tel.Codec.Bindings.builtins)

      Acceptance(root)

    // Reads the BASE-256 text of a binary form, strictly: a character outside
    // the alphabet is a `Base256.Error` rather than a silently corrupted byte.
    def apply(text: Text)(using Tactic[Base256.Error], Tactic[Bintel.Error], Tactic[Error])
    :   Acceptance =

      val data: Data = Base256.decodeStrict(text)
      Acceptance(data)

    // Reads a parsed TEL document. A pragma that identifies a schema must
    // identify this one, by its coordinate (with or without the version pin)
    // or by its signature; a document with no schema identification is taken
    // to be an acceptance because the embedding says so.
    def apply(tel: Tel)(using Tactic[Tel.Error], Tactic[Error]): Acceptance =
      tel.document.let(_.pragma).let: pragma =>
        pragma.reference.let: candidate =>
          val pinned =
            candidate.is(reference) &&
              (candidate.selector.absent || candidate.selector == reference.selector)

          if !pinned then abort(Error(Error.Reason.WrongSchema(candidate.text)))

        pragma.signature.let: claimed =>
          if claimed != signature then abort(Error(Error.Reason.WrongSchema(claimed)))

      val root: Tel.Element =
        Tel.Type.assign
          ( tel,
            Tels.Axiom.acceptance,
            Tel.Validator.Registry.builtins,
            Tel.Codec.Bindings.builtins )

      Acceptance(root)

    // Reads the semantic model of an acceptance, as `Tel.Type.assign` or
    // `Bintel.decode` produce it under `Tels.Axiom.acceptance` with the
    // codecs bound: each `accept` node's children are its `schema` value
    // (keyword index 0), its two flags (1 and 2) and its `component` values
    // (3), every scalar carrying BASE-256 text.
    def apply(element: Tel.Element)(using Tactic[Error]): Acceptance = element match
      case Tel.Element.Node(_, _, children) =>
        Acceptance(children.to[List].map(alternative))

      case _ =>
        abort(Error(Error.Reason.Malformed))

    private def alternative(element: Tel.Element)(using Tactic[Error]): Alternative = element match
      case Tel.Element.Node(_, _, children) =>
        var schema: Optional[Signature] = Unset
        var selfContained = false
        var anyPublished  = false
        var components: List[Component] = Nil

        children.each:
          case Tel.Element.Value(0, _, text) =>
            schema = Signature(Base256.decode(text))

          case Tel.Element.Value(3, _, text) =>
            components = Component(Base256.decode(text)) :: components

          case Tel.Element.Node(index, Tels.Flag, _) if index.let(_ == 1).or(false) =>
            selfContained = true

          case Tel.Element.Node(index, Tels.Flag, _) if index.let(_ == 2).or(false) =>
            anyPublished = true

          case _ =>
            abort(Error(Error.Reason.Malformed))

        Alternative
          ( schema.or(abort(Error(Error.Reason.Malformed))),
            selfContained,
            anyPublished,
            components.reverse )

      case _ =>
        abort(Error(Error.Reason.Malformed))

    // The text form is TEL: `text.decode[Acceptance]` parses a document and
    // reads it as `Acceptance(tel)` does, and `acceptance.encode[Text]`
    // renders `tel`.
    given decodable: (tel: Tactic[Tel.Error], acceptance: Tactic[Error])
    =>  ( (Acceptance is distillate.Decodable in Text)^{tel, acceptance} ) =
      text =>
        val parsed: Tel = Tel.parse(Tel.utf8(text))
        Acceptance(parsed)

    given encodable: Acceptance is anticipation.Encodable in Text = _.encode

    private def sameBytes(left: Array[Byte]^{caps.any.rd}, right: Array[Byte]^{caps.any.rd})
    :   Boolean =

      java.util.Arrays.equals(Array.unsafeJvm(left), Array.unsafeJvm(right))

    private def includes(hashes: List[Data], hash: Array[Byte]^{caps.any.rd}): Boolean =
      hashes.exists(sameBytes(_, hash))

    // What a writer produced for an alternative (§8.4, writer obligations): the alternative
    // served, the composition it chose — its component hashes, the base first, and their
    // signature — the composed schema the document is encoded under, and the document itself,
    // framed in external-schema mode, or self-contained when the alternative permits it and the
    // composition includes a layer the reader did not name.
    case class Served
      ( alternative: Alternative,
        hashes:      List[Data],
        signature:   Data,
        schema:      Tels,
        document:    Data )

    // The writer's side: the first alternative that can be served from a value held under the
    // composition `composition` names in the lineage `held` (its base first), and its document.
    //
    // An alternative is served when its requirement decodes against the lineage and is a
    // composition of it, and the value projects to some composition `S_doc` — the requirement,
    // then each further component of the writer's own composition, in its order, that the
    // alternative permits and that keeps the composition valid and a subtype of the requirement.
    // A component is permitted when the requirement or a `component` prefix names it (a prefix
    // matching several components names none), or, for a layer, when the alternative carries
    // `any-published` (a layer being a published component) or `self-contained`; a writer's own
    // atoms are never included unnamed. A composition permitted only by `self-contained` is
    // sent self-contained, its schema embedded.
    def serve
      ( acceptance:  Acceptance,
        held:        SchemaSignature.Lineage,
        composition: List[Data],
        element:     Tel.Element,
        codecs:      Codec.Bindings = Codec.Bindings.builtins )
      ( using Tactic[Tel.Error], Tactic[Bintel.Error], Tactic[Tels.Resolution.Error] )
    :   Optional[Served] =

      val source: Tels = held.compose(composition)

      def isLayer(hash: Array[Byte]^{caps.any.rd}): Boolean =
        held.layers.exists: layer => sameBytes(layer.hash, hash)

      def serveOne(alternative: Alternative): Optional[Served] =
        safely(SchemaSignature.decode(alternative.schema.data, held.candidates)).let: required =>
          required match
            case first :: _ if sameBytes(first, held.base) =>
              safely(held.compose(required)).let: requirement =>
                val named: List[Data] = alternative.components.bind: component =>
                  held.matching(component.prefix) match
                    case single :: Nil => List(single.hash)
                    case _             => Nil

                def external(hash: Array[Byte]^{caps.any.rd}): Boolean =
                  includes(required, hash) || includes(named, hash) ||
                    (alternative.anyPublished && isLayer(hash))

                def permitted(hash: Array[Byte]^{caps.any.rd}): Boolean =
                  external(hash) || (alternative.selfContained && isLayer(hash))

                var chosen: List[Data] = required
                var chosenSchema: Tels = requirement

                composition match
                  case _ :: further => further.each: hash =>
                    if !includes(chosen, hash) && permitted(hash) then
                      // each candidate is a composition of its own, tried and kept or dropped,
                      // and a composition has few layers
                      import proscenium.dysasymptotics.linearEdit
                      val candidate = chosen :+ hash

                      safely(held.compose(candidate)).let: schema =>
                        if Tels.Subtyping.subtype(schema, requirement) then
                          chosen = candidate
                          chosenSchema = schema

                  case _ => ()

                if !Tels.Subtyping.subtype(source, chosenSchema) then Unset else
                  val projected = Tels.Projection.project(element, source, chosenSchema)
                  val body = Bintel.encode(projected, chosenSchema, codecs)
                  val signature = SchemaSignature.encode(chosen)

                  if chosen.all(external(_)) then
                    val framed = Bintel.frame(body, signature)
                    Served(alternative, chosen, signature, chosenSchema, framed)
                  else
                    // Every component beyond the requirement is a layer here, so the composition
                    // has a schema document to embed: the base with exactly those layers.
                    val layers = chosen.bind: hash =>
                      held.layers.filter { layer => sameBytes(layer.hash, hash) }.map(_.layer)

                    val embedded = held.schema.copy(layers = layers.to[Array])

                    safely(Tels.Renderer.element(embedded)).let: rendered =>
                      val schemaBody = rendered.bintel(Tels.Axiom.tels)
                      val document = Bintel.frameSelfContained(signature, schemaBody, body)
                      Served(alternative, chosen, signature, chosenSchema, document)

            case _ => Unset

      def attempt(alternatives: List[Alternative]): Optional[Served] = alternatives match
        case alternative :: rest => serveOne(alternative).or(attempt(rest))
        case _                   => Unset

      attempt(acceptance.alternatives)

    // A reader's reading of a document (§8.4, reader obligations): the first alternative whose
    // schema is a supertype of the document's composed schema, with that composed schema (to
    // decode under) and the alternative's (the invocation schema, to project to).
    case class Reading(alternative: Alternative, document: Tels, invocation: Tels)

    def served(acceptance: Acceptance, library: SchemaSignature.Library, documentSignature: Data)
    :   Optional[Reading] raises Tels.Resolution.Error =

      library.resolve(documentSignature).let: composed =>
        def attempt(alternatives: List[Alternative]): Optional[Reading] = alternatives match
          case alternative :: rest =>
            val reading = safely(library.resolve(alternative.schema.data)).let: invocation =>
              if Tels.Subtyping.subtype(composed, invocation)
              then Reading(alternative, composed, invocation)
              else Unset

            reading.or(attempt(rest))

          case _ => Unset

        attempt(acceptance.alternatives)

    // ── Typed acceptances ───────────────────────────────────────────────────────

    // An acceptance built from Scala types: one alternative per member of the tuple `formats`,
    // in its order of preference, each requiring the member's derived base — its required
    // members with the definitions they reach — and accepting its optional members, and the
    // members of its `@layer` groups, as further components. A document read through it
    // decodes to the union of the members: `Tel.Acceptance[(A, B)]().read(data)` is `A | B`,
    // for the caller to match on. The tuple carries the order a union type cannot.
    final class Typed[formats <: Tuple]
      ( val acceptance:    Acceptance,
        val lineages:      List[SchemaSignature.Lineage],
        val selfContained: Boolean,
        val anyPublished:  Boolean ):

      // A further, less preferred format.
      inline def otherwise[format]
        ( using Tactic[Bintel.Error], Tactic[Tels.Renderer.Error], Tactic[Tels.Resolution.Error],
                Tactic[Error], Tactic[Tel.Error] )
      :   Typed[Tuple.Append[formats, format]] =

        val schematic = summonInline[format is Tels.Schematic over Tels.Type]
        val extra = lineage[format](nameOf[format])(using schematic)
        val added = alternative(extra, selfContained, anyPublished)

        // one format joins the few already accepted
        import proscenium.dysasymptotics.linearEdit

        new Typed[Tuple.Append[formats, format]]
          ( Acceptance(acceptance.alternatives :+ added),
            lineages :+ extra,
            selfContained,
            anyPublished )

      // Reads a framed document sent in reply to the acceptance, as the member whose
      // alternative was served: the first alternative whose schema the document's composed
      // schema is a subtype of, with every optional member and layer the writer included
      // available to the decoder.
      inline def read(data: Data)
        ( using library: SchemaSignature.Library = SchemaSignature.Library.empty )
        ( using Tactic[Tel.Error], Tactic[Bintel.Error], Tactic[Tels.Resolution.Error],
                Tactic[Error] )
      :   Tuple.Union[formats] =

        val decoders = Acceptance.decoders[formats]
        val (position, tel) = reading(data, library)
        val decoder = nth(decoders, position).or(abort(Error(Error.Reason.Unread)))
        Universal.cast[Tuple.Union[formats]](decoder(tel))

      // The position of the alternative served and the document presented under its composed
      // schema — every optional member and layer the writer included still present — for the
      // decoders `read` summons.
      def reading(data: Data, library: SchemaSignature.Library)
        ( using Tactic[Bintel.Error], Tactic[Tels.Resolution.Error], Tactic[Error] )
      :   (Int, Tel) =

        val framed = Bintel.unframe(data)
        val all = SchemaSignature.Library(lineages.reverse.unwind(library.lineages))

        val reading = served(acceptance, all, framed.signature).or:
          abort(Error(Error.Reason.Unread))

        val position = positionOf(acceptance.alternatives, reading.alternative, 0)
        val element = Bintel.decode(framed.body, reading.document, Codec.Bindings.builtins)
        (position, Bintel.present(element, reading.document))

    private def positionOf(alternatives: List[Alternative], alternative: Alternative, index: Int)
    :   Int =

      alternatives match
        case head :: tail =>
          if head == alternative then index else positionOf(tail, alternative, index + 1)

        case _            => 0

    private def nth[element](list: List[element], index: Int): Optional[element] = list match
      case head :: tail => if index == 0 then head else nth(tail, index - 1)
      case _            => Unset

    // The name a type's derived schema carries: the type's name in kebab case.
    inline def nameOf[value]: Text = Tel.camelToKebab(wisteria.internal.sumName[value].s)

    // The lineage a type's derived schema forms for acceptances (`Tels.Atoms.split`): the
    // base is its required members, and its optional members are atoms of the lineage.
    def lineage[value](name: Text)(using schematic: value is Tels.Schematic over Tels.Type)
      ( using Tactic[Bintel.Error], Tactic[Tels.Renderer.Error], Tactic[Tel.Error] )
    :   SchemaSignature.Lineage =

      val (base, atoms) = Tels.Atoms.split(Tels.tels[value](name))
      SchemaSignature.Lineage(base).including(atoms)

    // Every compound keyword of a document, at any depth.
    private[stratiform] def keywords(document: Tel): scala.collection.immutable.Set[Text] =
      val found = scala.collection.immutable.Set.newBuilder[Text]

      document.childCompounds.each: compound =>
        val child = Tel.make(compound)
        found ++= keywords(child)
        found += child.keyword

      found.result()

    // Whether serving a document under `component` would break it: a layer which excludes a
    // variant whose keyword the document uses (a case its type retracts from the layer). The
    // check is by keyword alone, so it may leave out a layer the document would in fact satisfy,
    // but never includes one it breaks.
    private[stratiform] def breaks
      ( component: SchemaSignature.Lineage.Component, used: scala.collection.immutable.Set[Text] )
    :   Boolean =

      component.layer.selects.exists(_.excludes.exists(used.contains))

    // One alternative for a lineage: its base alone as the requirement, and every layer and
    // atom it holds offered by the shortest prefix that denotes it.
    def alternative
      ( lineage: SchemaSignature.Lineage, selfContained: Boolean, anyPublished: Boolean )
      ( using Tactic[Bintel.Error], Tactic[Tels.Resolution.Error], Tactic[Error] )
    :   Alternative =

      val components = lineage.offered.map: component => Component(lineage.prefixOf(component.hash))

      Alternative(Signature(lineage.signature(List())), selfContained, anyPublished, components)

    inline def apply[formats <: Tuple]
      ( selfContained: Boolean = false, anyPublished: Boolean = false )
      ( using Tactic[Bintel.Error], Tactic[Tels.Renderer.Error], Tactic[Tels.Resolution.Error],
              Tactic[Error], Tactic[Tel.Error] )
    :   Typed[formats] =

      val lineages = Acceptance.lineages[formats]
      val alternatives = lineages.map(alternative(_, selfContained, anyPublished))
      new Typed[formats](Acceptance(alternatives), lineages, selfContained, anyPublished)

    // The lineages of a tuple of types, in order.
    inline def lineages[formats <: Tuple]
      ( using Tactic[Bintel.Error], Tactic[Tels.Renderer.Error], Tactic[Tel.Error] )
    :   List[SchemaSignature.Lineage] =

      inline erasedValue[formats] match
        case _: EmptyTuple => Nil

        case _: (head *: tail) =>
          val schematic = summonInline[head is Tels.Schematic over Tels.Type]
          lineage[head](nameOf[head])(using schematic) :: lineages[tail]

    // The decoders of a tuple of types, in order, each from the presented document.
    inline def decoders[formats <: Tuple](using Tactic[Tel.Error]): List[Tel => Any] =
      inline erasedValue[formats] match
        case _: EmptyTuple => Nil

        case _: (head *: tail) =>
          val decodable = summonInline[head is Tel.Decodable]
          val decoder: Tel => Any = tel => decodable.decoded(tel)
          decoder :: decoders[tail]

    // Reads a framed, external-mode document sent in reply to an acceptance: resolved against
    // the library, read under the alternative served, and projected to its invocation schema.
    def receive
      ( acceptance: Acceptance, library: SchemaSignature.Library, data: Data,
        codecs: Codec.Bindings = Codec.Bindings.builtins )
      ( using Tactic[Tel.Error], Tactic[Bintel.Error], Tactic[Tels.Resolution.Error] )
    :   Optional[(Reading, Tel.Element)] =

      val framed = Bintel.unframe(data)

      served(acceptance, library, framed.signature).let: reading =>
        val element = Bintel.decode(framed.body, reading.document, codecs)
        (reading, Tels.Projection.project(element, reading.document, reading.invocation))

    // One composition the reader accepts: its invocation schema for this
    // alternative, whether it accepts self-contained mode, whether it can
    // resolve any published component of the base's lineage, and the further
    // components it can resolve and would like included.
    case class Alternative
      ( schema:        Signature,
        selfContained: Boolean         = false,
        anyPublished:  Boolean         = false,
        components:    List[Component] = Nil )
    derives Discernible:

      // The `accept` line. Member order is load-bearing (§8.4): the schema
      // is the first atom, the flags follow, and every remaining atom is a
      // component — a flag written after a component would be consumed as a
      // component and rejected by its codec.
      def compound: Tel.Compound =
        val named: List[Text] = components.map(_.text)
        val withAny: List[Text] = if anyPublished then t"any-published" :: named else named
        val withSelf: List[Text] = if selfContained then t"self-contained" :: withAny else withAny
        val texts: List[Text] = schema.text :: withSelf

        val atoms: Array[Tel.Atom]^{} =
          texts.map { text => (Tel.Atom.Inline(text, 1): Tel.Atom) }.to[Array]

        Tel.Compound(t"accept", atoms, Unset, Array.empty)

    // A schema signature (§8.2): a palimpsest of component hashes at the
    // BinTEL-pinned parameters, held as bytes that are structurally a
    // signature — 33 or `37 + 2·(n − 2)` long, XORing to the cadence byte
    // `0x79`. Which hashes it names is a question for a library holding
    // them (`SchemaSignature.decode`), not for the value.
    object Signature:
      // The count is read from the bytes, which are therefore the whole of a signature.
      given discernible: Signature is Discernible = Discernible.by[Signature](_.data)

      given showable: Signature is Showable = signature => t"Signature(${signature.text})"

      def parse(data: Data): Optional[Signature] =
        Tel.Codec.signatureComponents(data).let: count => new Signature(data, count)

      def apply(data: Data): Signature raises Error =
        parse(data).or(abort(Error(Error.Reason.MalformedSignature(data.length))))

    final class Signature private (val data: Data, val count: Int):
      // The first four bytes of the body, which are the base component's hash
      // prefix uncontested (§8.2, "Correctness property").
      def basePrefix: Data = data.segment(0.z till 4.z)

      def text: Text = Base256.encode(data)

    // A further component of the base's lineage — a layer or an atom — named
    // by its 32-byte hash or by a prefix of it at least four bytes long. A
    // prefix denotes the one component of the writer's lineage whose hash
    // begins with it; one matching none or several denotes nothing (§8.4).
    object Component:
      given discernible: Component is Discernible = Discernible.by[Component](_.prefix)

      given showable: Component is Showable = component => t"Component(${component.text})"

      def parse(data: Data): Optional[Component] =
        if data.length >= 4 && data.length <= 32 then new Component(data) else Unset

      def apply(data: Data): Component raises Error =
        parse(data).or(abort(Error(Error.Reason.ComponentLength(data.length))))

    final class Component private (val prefix: Data):
      // Whether this names a component by its full hash rather than a prefix.
      def full: Boolean = prefix.length == 32

      def text: Text = Base256.encode(prefix)

    object Error:
      object Reason:
        given communicable: Reason is Communicable =
          case MalformedSignature(length) =>
            m"a $length-byte value is not structurally a schema signature"

          case ComponentLength(length) =>
            m"a component must be four to thirty-two bytes long, not $length"

          case WrongSchema(identifier) =>
            m"the document identifies its schema as $identifier, not the acceptance schema"

          case Malformed =>
            m"the semantic model does not have the shape of an acceptance"

          case Unread =>
            m"no alternative's schema is a supertype of the document's composed schema"

      enum Reason(val number: Int) extends Clarification derives Discernible:
        // Not 33 or `37 + 2·(n − 2)` bytes, or not XORing to `0x79`.
        case MalformedSignature(length: Int) extends Reason(1)
        case ComponentLength(length: Int)    extends Reason(2)
        case WrongSchema(identifier: Text)   extends Reason(3)
        case Malformed                       extends Reason(4)
        case Unread                          extends Reason(5)

    case class Error(reason: Acceptance.Error.Reason)(using Diagnostics)
    extends fulminate.Error(118, 8, reason.number)(m"the acceptance is invalid because $reason")

  // An acceptance (BinTEL §8.4): a reader tells a writer which composed
  // schemas it can consume, in decreasing order of preference, and which
  // further components of each base's lineage it can resolve and would like
  // included if the writer holds them. Each alternative carries the schema
  // signature the reader will read under (its invocation schema), the two
  // optional flags, and the further components as hash prefixes.
  //
  // The message is a TEL document under the built-in `acceptance` schema
  // (`Tels.Axiom.acceptance`, pinned as `specification.tel/acceptance:1.0.0`)
  // and has three interchangeable forms: TEL text, read through `Decodable
  // in Text` and written through `Encodable in Text`; binary, either framed
  // (§6.1, carrying the schema's 33-byte signature) or bare (the document
  // root alone, for embeddings that already know the payload is an
  // acceptance), read by `Acceptance(data)` and written by `framed`/`bintel`;
  // and BASE-256 of the bare form, read by `Acceptance(text)` and written by
  // `text`. Whichever form travels, `valueHash` is that of the bare form.
  case class Acceptance(alternatives: List[Acceptance.Alternative]) derives Discernible:

    // The text form, rendered. A member rather than only the `Encodable`'s extension: nested in
    // `Tel`, the type's implicit scope also holds `Tel`'s derived `Tel.Encodable` givens, whose
    // own `encode` extension shadows the companion's for extension lookup.
    def encode: Text = tel.show

    // The text form: a document whose pragma names the pinned coordinate,
    // with one `accept` line per alternative.
    def tel: Tel =
      val pragma = Tel.Pragma((1, 0), Acceptance.reference, List(), Unset, Unset)
      val compounds: Array[Tel.Compound]^{} = alternatives.map(_.compound).to[Array]
      val block = Tel.Block(Array.empty, Unset, compounds, 0)

      Tel.make(Tel.Document(Unset, pragma, Tel.LineEndings.Lf, 0, Array(block)))

    // The semantic model under the built-in schema, validated with its two
    // codecs bound, so a signature that is not structurally one (E312) or a
    // component outside four to thirty-two bytes (E315) is reported here.
    def element(using Tactic[Tel.Error]): Tel.Element =
      Tel.Type.assign
        ( tel,
          Tels.Axiom.acceptance,
          Tel.Validator.Registry.builtins,
          Tel.Codec.Bindings.builtins )

    // The bare binary form: the document-root encoding alone (§7.1), which
    // is not self-framing.
    def bintel(using Tactic[Tel.Error], Tactic[Bintel.Error]): Data =
      Bintel.encode(element, Tels.Axiom.acceptance, Tel.Codec.Bindings.builtins)

    // The framed binary form (§6.1, external-schema mode), 39 bytes longer
    // than the bare form and self-framing.
    def framed(using Tactic[Tel.Error], Tactic[Bintel.Error]): Data =
      Bintel.frame(bintel, Acceptance.signatureData)

    // The bare form as BASE-256 text: a single word under Unicode word
    // segmentation.
    def text(using Tactic[Tel.Error], Tactic[Bintel.Error]): Text = Base256.encode(bintel)

  object Element:
    case class Node
      ( keywordIndex: Optional[Int],
        elementType:  Tels.Type,
        children:     Array[Element]^{} )
    extends Element

    case class Value
      ( keywordIndex: Int,
        scalarType:   Tels.Scalar,
        text:         Text )
    extends Element

  // Semantic model from §18.2 of the TEL specification — the result
  // of applying type assignment (§20.2) to the presentation model.
  sealed trait Element derives Discernible

  object Pointer:
    case class Step(keyword: Text, index: Optional[Int])

    val Empty: Pointer = Pointer(Array.empty)

    def of(keywords: Text*): Pointer =
      Pointer(keywords.map(Step(_, Unset)).to[Array])

  // Logical address into a Tel document. A pointer is an ordered
  // sequence of `Step`s; each step selects a child compound from the
  // current node by keyword. When several siblings share a keyword
  // the optional `index` disambiguates them — `Unset` means "the
  // first" (index 0).
  case class Pointer(steps: Array[Pointer.Step]^{}):
    def / (keyword: Text): Pointer =
      // a pointer is as short as the document is deep
      import proscenium.dysasymptotics.linearEdit
      Pointer(steps :+ Pointer.Step(keyword, Unset))

    def / (keyword: Text, index: Int): Pointer =
      // a pointer is as short as the document is deep
      import proscenium.dysasymptotics.linearEdit
      Pointer(steps :+ Pointer.Step(keyword, index))

    def isEmpty: Boolean = steps.length == 0

  enum LineEndings derives Discernible:
    case Lf, Crlf

  object Pragma:
    object Reference:
      enum Selector derives Discernible:
        case Version(major: Int, minor: Int, patch: Int)
        case Tag(name: Text)

        def text: Text = this match
          case Version(major, minor, patch) => t"$major.$minor.$patch"
          case Tag(name)                    => name

      // The canonical, version-pinned coordinate of the built-in `tels`
      // meta-schema, recognised at resolution step 1 without network
      // access.
      val tels: Reference =
        Reference(t"specification.tel", t"tels", Selector.Version(2, 1, 0))

      // The earlier pin of `tels` (§8.1), which still names the built-in: 2.1.0 extends 2.0.0
      // only by appended optional members, so every 2.0.0 schema is a 2.1.0 schema, and
      // encodes identically.
      val telsEarlier: Reference =
        Reference(t"specification.tel", t"tels", Selector.Version(2, 0, 0))

      // The canonical, version-pinned coordinate of the built-in `acceptance`
      // schema (BinTEL §8.4), recognised at resolution step 1 exactly as
      // `tels` is (§8.2 of the TEL specification).
      val acceptance: Reference =
        Reference(t"specification.tel", t"acceptance", Selector.Version(1, 0, 0))

      // Total form check: `Unset` for any grammar violation, so the
      // pragma parser (and later re-classification) chooses the error
      // code and recovery. Grammar per §8.1: `domain "/" module-name
      // [":" selector]`; the domain is a DNS name; the module name is
      // kebab-case segments joined by `/` or `.`; a selector beginning
      // with a digit is exactly `x.y.z` with no superfluous leading
      // zeros, and one beginning with a letter is a tag name.
      def parse(text: Text): Optional[Reference] =
        val s = text.s

        def domainValid(domain: String): Boolean =
          def label(l: String): Boolean =
            l.nonEmpty &&
              l.forall { ch => ch.isLetterOrDigit && ch <= 'z' || ch == '-' } &&
              !l.startsWith("-") && !l.endsWith("-")

          domain.nonEmpty && domain.split("\\.", -1).nn.forall: l => label(l.nn)

        def nameValid(name: String): Boolean =
          def kebab(segment: String): Boolean =
            segment.nonEmpty && segment.charAt(0).isLower &&
              segment.forall { ch => ch.isLower || ch.isDigit || ch == '-' } &&
              !segment.endsWith("-") && !segment.contains("--")

          name.nonEmpty && name.split("[/.]", -1).nn.forall: segment => kebab(segment.nn)

        def natural(part: String): Boolean =
          part.nonEmpty && part.forall(_.isDigit) && (part == "0" || !part.startsWith("0"))

        def tagged(part: String): Boolean =
          part.forall: char => char.isLetterOrDigit || char == '-' || char == '.'

        def selectorOf(selector: String): Optional[Selector] =
          if selector.isEmpty then Unset
          else if selector.charAt(0).isDigit then
            selector.split("\\.", -1).nn.map(_.nn) match
              case scala.Array(major, minor, patch)
                if natural(major) && natural(minor) && natural(patch) =>
                Selector.Version(major.toInt, minor.toInt, patch.toInt)

              case _ =>
                Unset
          else if selector.charAt(0).isLetter && tagged(selector) then
            Selector.Tag(selector.tt)
          else
            Unset

        val colon = s.indexOf(':')

        if colon >= 0 && s.indexOf(':', colon + 1) >= 0 then Unset else
          val base = if colon >= 0 then s.substring(0, colon).nn else s
          val slash = base.indexOf('/')

          if slash <= 0 then Unset else
            val domain = base.substring(0, slash).nn
            val name = base.substring(slash + 1).nn

            if !domainValid(domain) || !nameValid(name) then Unset
            else if colon < 0 then Reference(domain.tt, name.tt, Unset)
            else selectorOf(s.substring(colon + 1).nn).let: selector =>
              Reference(domain.tt, name.tt, selector)

    // A LIRA schema reference (§8.1): `domain/name[:selector]`, where a
    // selector names a published release by version or tag and a bare
    // reference is a local-only development handle.
    case class Reference(domain: Text, name: Text, selector: Optional[Reference.Selector])
    derives Discernible:
      def text: Text = t"$domain/$name${selector.lay(t"") { s => t":${s.text}" }}"

      // Whether this is the built-in `tels` meta-schema's coordinate,
      // with or without its version pin.
      def isTels: Boolean = is(Reference.tels)

      // Whether this names the same module as `other` — the same domain and
      // module name — with or without a selector. A built-in schema is
      // recognised by module, and its pin is checked separately.
      def is(other: Reference): Boolean = domain == other.domain && name == other.name

  // The pragma's positional parameters (§8): a schema reference, layer
  // selections in the schema's declaration order, a BASE-256 schema
  // signature, and a sigil — each optional, classified by form. `children`
  // are the pragma's child blocks, which are never among the document's: when
  // one of them has a compound, they are the schema body of an inline schema
  // (§8.4).
  case class Pragma
    ( version:   (Int, Int),
      reference: Optional[Pragma.Reference],
      layers:    List[Text],
      signature: Optional[Text],
      sigil:     Optional[Char],
      children:  Array[Block]^{} = Array.empty[Block] ):

    // The schema body of an inline schema (§8.4), as the schema document it
    // would be were it written alone, which is what gives an inline schema the
    // identity of that document. `Unset` for a pragma with no child compound:
    // one whose only children are comments carries no inline schema.
    def body: Optional[Tel] =
      if children.exists(!_.compounds.nil)
      then Tel.make(Document(Unset, Unset, LineEndings.Lf, 0, children))
      else Unset

  // Document-level prologue carried alongside a `Tel` value when it is
  // loaded via `text.load[Tel]`. The `Document[Tel]` pair lets callers
  // read the schema identifier, interpreter directive, and chosen line
  // endings without inspecting the presentation AST directly.
  // `continuation` is the §6.1 continuation: the 1-indexed source line on
  // which the content after the document separator begins, when a `##`
  // line ended the document, or `Unset` when it ended at end of input. It
  // is how a caller reaches content a TEL header prefixes — the separator
  // is the only framing, and the parser does not read past it.
  case class Metadata
    ( interpreterDirective: Optional[Text],
      pragma:               Optional[Pragma],
      lineEndings:          LineEndings,
      continuation:         Optional[Int] = Unset )

  sealed trait Subtree:
    def children: Array[Block]^{}

  // §17 `Document`. `margin` is the document margin (§7), which
  // reserialization re-emits on every line and which §15 needs to
  // reconstruct a literal atom's delimiter lines. `continuation` is the
  // §6.1 continuation: the 1-indexed source line on which the content
  // after this document's separator begins, when a separator ended it, or
  // Unset when the document ended at end of input (or was not parsed).
  // Both parsing modes expose it, as §6.1 requires: single-document
  // parsing reports where the unparsed remainder starts, and streaming
  // parsing reports where each next document was taken from.
  case class Document
    ( interpreterDirective: Optional[Text],
      pragma:               Optional[Pragma],
      lineEndings:          LineEndings,
      margin:               Int,
      children:             Array[Block]^{},
      continuation:         Optional[Int] = Unset,
      terminated:           Boolean       = false )
  extends Subtree:

    // The sigil under which the pragma's children are written (§8.3): the
    // pragma's, or the default. They are what an inline schema is built from,
    // so the sigil it may declare never governs them.
    def bodySigil: Char = pragma.let(_.sigil).or('#')

    // The resolved sigil of the document's content (§8.3), so far as the
    // document itself decides it: the pragma's, or the one a valid inline
    // schema (§8.4) declares, or the default. It is derived rather than
    // recorded, and reserialization needs it for comments, remarks and
    // tabulations.
    lazy val sigil: Char =
      def declared(body: Tel): Optional[Char] =
        safely(SchemaResolver.inlineSchema(body).schema.sigil)

      pragma.let(_.sigil).or(pragma.let(_.body).let(declared(_))).or('#')

  case class Block
    ( comments:           Array[Comment]^{},
      tabulation:         Optional[Tabulation],
      compounds:          Array[Compound]^{},
      trailingBlankLines: Int )

  case class Comment(text: Text)

  case class Tabulation(markerOffsets: Array[Int]^{}, headings: Array[Text]^{})

  case class Compound
    ( keyword:  Text,
      atoms:    Array[Atom]^{},
      remark:   Optional[Text],
      children: Array[Block]^{} )
  extends Subtree

  object Atom:
    object Inline:
      // The text an atom decodes to, wherever its bytes are kept, and the spaces before it.
      given discernible: Inline is Discernible =
        Discernible.by[Inline](_.text, _.precedingSpaces)

      given showable: Inline is Showable = atom => t"Inline(${atom.text},${atom.precedingSpaces})"

      def apply(text: Text, precedingSpaces: Int): Inline =
        new Inline(null, 0, 0, text.s, precedingSpaces)

      // Parser entry: references a slice of the per-parse atom arena. The
      // arena array is shared with sibling atoms committed before the
      // arena's next growth event. UTF-8 decode is deferred until
      // `.text` is first accessed.
      private[stratiform] def fromArena
        ( arena: scala.Array[Byte], off: Int, len: Int, precedingSpaces: Int )
      :   Inline =

        // The arena slice is committed before any subsequent arena mutation, so the
        // atom never observes writes through the shared array.
        // [construction-fresh] new Inline over arena slice laundered at factory
        scala.caps.unsafe.unsafeAssumePure(new Inline(arena, off, len, null, precedingSpaces))

      def unapply(i: Inline): (Text, Int) = (i.text, i.precedingSpaces)

    // Inline is a regular class (not a case class) so its `text` can be
    // materialised lazily. The parser writes each atom's UTF-8 bytes into
    // a shared per-parse "arena" (a growing byte buffer); each Inline
    // remembers the slice as `(arenaBytes, byteOff, byteLen)`. The
    // String allocation and UTF-8 decode only happen on first `.text`
    // access — consumers that never inspect an atom (parser-throughput
    // benchmarks, partial decoders) skip the per-atom String allocation
    // entirely. The arena array is not aliased with the parser's
    // streaming buffer, so the atom's lifetime is independent of the
    // Cursor it was parsed from. When the arena needs to grow the parser
    // allocates a fresh array and leaves the old one alive via the
    // Inlines that point at it; multiple arena arrays may therefore be
    // kept alive across a parse, but no per-atom byte[] is allocated.
    // Apply / unapply preserve the previous case-class construction and
    // pattern-match syntax; equality and hashCode are derived manually
    // to match the prior structural behaviour.
    final class Inline private[stratiform]
      ( private val bytes:           scala.Array[Byte] | Null,
        private val byteOff:         Int,
        private val byteLen:         Int,
        // [field-purity] lazy text cache var in Inline
        @scala.caps.unsafe.untrackedCaptures
        private var _text:           String | Null,
        val precedingSpaces:         Int )
    extends Atom:

      def text: Text =
        val t = _text

        if t == null then
          val b = bytes.nn
          val s = new String(b, byteOff, byteLen, java.nio.charset.StandardCharsets.UTF_8)
          _text = s
          s.tt
        else
          t.tt

      // The parser's UTF-8 slice, so a byte-level serializer can copy it without decoding it:
      // the arena (null for an atom built from text), and the slice's offset and length in it.
      // Immutable for the reason `fromArena` gives: the slice is committed before the arena
      // changes.
      private[stratiform] def arena: Array[Byte]^{} | Null =
        Universal.cast[Array[Byte]^{} | Null](bytes)

      private[stratiform] def arenaOffset: Int = byteOff
      private[stratiform] def arenaLength: Int = byteLen

      // Whether the atom is empty, without decoding it.
      private[stratiform] def vacant: Boolean =
        val t = _text
        if t == null then byteLen == 0 else t.isEmpty

    case class Source(text: Text)                       extends Atom
    case class Literal(delimiter: Text, text: Text)     extends Atom

  sealed trait Atom

  // Parse a byte stream into a Tel value wrapping the document. Used
  // internally by the Aggregable and Loadable typeclasses; user code
  // should prefer `bytes.read[Tel]` or `text.load[Tel]`.
  private[stratiform] def parse(bytes: Data): Tel raises Tel.Error =
    Tel(Tel.Parser.parse(bytes))

  // Schema-aware parse: the parser uses the §19.5 schema-aware E107
  // recovery rule when it encounters an odd-indented line. Useful
  // when the consumer wants tolerant parsing of indentation typos
  // against a known schema.
  private[stratiform] def parse(bytes: Data, schema: Tels): Tel raises Tel.Error =
    Tel(Tel.Parser.parse(bytes, schema))

  // Parse a multi-document source (§6.1) into its sequence of documents.
  // `parseAll` is eager; `parseStream` parses lazily on demand. Used internally
  // by the collection Aggregable typeclasses; user code should prefer
  // `bytes.read[List[Tel]]` or `bytes.read[Chain[Tel]]`.
  private[stratiform] def parseAll(bytes: Data): List[Tel] raises Tel.Error =
    Tel.Parser.parseDocuments(bytes).map(Tel(_))

  private[stratiform] def parseStream(bytes: Data)(using tactic: Tactic[Tel.Error])
  :   Chain[Tel]^{tactic} =

    Tel.Parser.parseStream(bytes).map(Tel(_))

  // ── Position tracking (editor / tooling support) ──────────────────────────
  //
  // A flat `Array[Int]^{}` of position descriptors produced alongside the
  // presentation tree by `Tel.parseTracked`. All internal references are stored
  // as offsets relative to the start of the containing node descriptor, so any
  // slice taken at a descriptor boundary is itself a valid `PositionIndex` —
  // mirrors `jacinta.Json.PositionIndex` and `ypsiloid.Yaml.PositionIndex`.
  //
  // Layout per node descriptor at `offset`:
  //   data(offset)              size of this descriptor (including children)
  //   data(offset + 1)          1-indexed source line of the node's keyword
  //   data(offset + 2)          1-indexed source column of the node's keyword
  //   data(offset + 3)          length in characters of the keyword
  //   data(offset + 4)          1-indexed column of the first inline atom, or 0 for none
  //   data(offset + 5)          length in characters of the inline-atom run, or 0
  //   data(offset + 6)          child count
  //   data(offset + 7 + k)      relative offset (from `offset`) of the k-th child
  //   … child descriptors laid out contiguously …
  // The document root occupies the outermost descriptor with a synthetic
  // (line 1, column 1, length 0) header; its children are the top-level compounds.
  //
  // The value fields locate the compound's inline atoms — the text a decode error
  // is about — so `locate` can point at the value while `locateKey` points at the
  // keyword. No value *line* is stored: inline atoms are by construction on the
  // compound's own line, so it is always `data(offset + 1)`. A column of 0 means
  // the compound has no inline atoms at all (a parent, a flag, a remark-only line,
  // or a source/literal payload, whose lines are not spannable by a `Line`-mode
  // `Span`); those fall back to the keyword. Columns being 1-indexed makes 0
  // unambiguous.
  //
  // The frozen `Array[Int]^{}` itself: pure under `-Zfrozen-pure`, which classifies an opaque
  // alias over a frozen array as deriving from no capability class.
  opaque type PositionIndex = Array[Int]^{}

  // Ints per compound in the parser's flat pre-order record stream, and the fixed
  // part of a descriptor's header. Named once so the parser's append site and
  // `buildIndex`'s fold cannot drift apart.
  private[stratiform] inline val positionStride = 5
  private[stratiform] inline val descriptorHeader = 7

  object PositionIndex:
    private[stratiform] def apply(data: Array[Int]^{}): PositionIndex = data

  extension (positionIndex: PositionIndex)
    private[stratiform] def ints: Array[Int]^{} = positionIndex

  // Parse `bytes` into a `Tel` carrying a `PositionIndex`, so that
  // `tel.locate(pointer)` / `tel.locateKey(pointer)` resolve a node's keyword
  // path to its source `Position`, and accrued `Tel.Focus`es can be located via
  // `withPosition`. Reached from the `aggregable`, `aggregableIn` and `loadable`
  // givens only when `parsing.trackPositions` is in scope; otherwise the
  // untracked `parse` runs and `positionIndex` is left Unset, so the throughput
  // path is unaffected.
  private def parseTracked(bytes: Data): Tel raises Tel.Error =
    val (document, triples) = Tel.Parser.parseTracked(bytes)
    tracked(document, triples)

  // A parsed document with the positions of its compounds, and of those of the
  // schema body beneath its pragma (§8.4), if it has one.
  private def tracked(document: Tel.Document, records: Array[Int]^{}): Tel =
    def index(body: Tel): PositionIndex = PositionIndex(buildIndex(body.subtree, records, 0))
    val body: Optional[PositionIndex] = document.pragma.let(_.body).let(index(_))

    Tel(document, Optional(PositionIndex(buildIndex(document, records))), body)

  // Parse `bytes` honouring the in-scope `Tracking` toggle (`parsing.trackPositions`).
  private[stratiform] def parseTracking(bytes: Data)(using PositionTracking): Tel raises Tel.Error =
    summon[PositionTracking] match
      case PositionTracking.On  => parseTracked(bytes)
      case PositionTracking.Off => parse(bytes)

  // The same, for a document read from a cursor as it arrives.
  private[stratiform] def parseTracking(cursor: Cursor[Data, {}]^)(using PositionTracking)
  :   (Tactic[Tel.Error]^) ?->{cursor} Tel =

    summon[PositionTracking] match
      case PositionTracking.On =>
        val (document, triples) = Tel.Parser.parseTracked(cursor)
        tracked(document, triples)

      case PositionTracking.Off =>
        Tel(Tel.Parser.parse(cursor))

  // A byte stream as the parser's cursor, filled as the parser reaches the end of what it has:
  // the input is read as it arrives rather than gathered first. The parser counts lines itself,
  // so the cursor's lineation is untracked, as for a whole `Data`. The non-consume `accept` and
  // `load` that call this cross the stream to the consuming cursor as a neutral reference.
  private[stratiform] def streamed(stream: (Stream[Data] over Credit)^)(using Buffering)
  :   Cursor[Data, {}]^ =

    import zephyrine.Lineation.untrackedData
    Cursor[Data](Universal.cast[(Stream[Data] over Credit)^](Universal.cast[AnyRef](stream)))

  // Fold the parser's flat pre-order stream of `positionStride`-int records — one
  // per compound, in recursive-descent order — into the navigable packed
  // descriptor layout documented on `PositionIndex`. The AST supplies the tree
  // shape; the records supply the coordinates. Runs only under `parseTracked`,
  // never on the hot path.
  //
  // The compounds beneath the pragma (§8.4) are read before the document's
  // own, so their records come first, and a document's index begins past them.
  private[stratiform] def buildIndex(document: Tel.Document, records: Array[Int]^{})
  :   Array[Int]^{} =

    def count(blocks: Array[Tel.Block]^{}): Int =
      var total = 0
      blocks.bind(_.compounds).each: compound => total += 1 + count(compound.children)
      total

    val start = document.pragma.let(_.children).lay(0)(count(_))
    buildIndex(document, records, start*positionStride)

  // As above, for the subtree whose records begin at `start`.
  private[stratiform] def buildIndex(root: Tel.Subtree, records: Array[Int]^{}, start: Int)
  :   Array[Int]^{} =

    var cursor = start

    def build
      ( node:        Tel.Subtree,
        line:        Int,
        column:      Int,
        length:      Int,
        valueColumn: Int,
        valueLength: Int )
    :   scala.Array[Int] =

      val children = node.children.bind(_.compounds)
      val childDescriptors = new scala.Array[scala.Array[Int]](children.length)
      var k = 0

      while k < children.length do
        val childLine        = records.readUnchecked(cursor)
        val childColumn      = records.readUnchecked(cursor + 1)
        val childLength      = records.readUnchecked(cursor + 2)
        val childValueColumn = records.readUnchecked(cursor + 3)
        val childValueLength = records.readUnchecked(cursor + 4)
        cursor += positionStride

        childDescriptors(k) =
          build
            ( children.readUnchecked(k),
              childLine,
              childColumn,
              childLength,
              childValueColumn,
              childValueLength )

        k += 1

      val header = descriptorHeader + children.length
      var total = header
      k = 0

      while k < children.length do
        total += childDescriptors(k).length
        k += 1

      val buffer = new scala.Array[Int](total)
      buffer(0) = total
      buffer(1) = line
      buffer(2) = column
      buffer(3) = length
      buffer(4) = valueColumn
      buffer(5) = valueLength
      buffer(6) = children.length
      var offset = header
      k = 0

      while k < children.length do
        buffer(descriptorHeader + k) = offset
        System.arraycopy(childDescriptors(k), 0, buffer, offset, childDescriptors(k).length)
        offset += childDescriptors(k).length
        k += 1

      buffer

    Array.unsafeFrozen(build(root, 1, 1, 0, 0, 0))

  // Resolves a `Telp` to the source `Position` recorded in a tracked `Tel`'s
  // `PositionIndex`. Exposed uniformly as `tel.locate(path)` / `tel.locateKey(path)`
  // through zephyrine's `Positionable`, matching `jacinta.Json` and `ypsiloid.Yaml`:
  // `locate` gives the value — the compound's inline atoms, falling back to the
  // keyword when it has none — and `locateKey` gives the keyword.
  given positionable: Tel is Positionable by Telp to Tel.Error.Position =
    new Positionable:
      type Self    = Tel
      type Operand = Telp
      type Result  = Tel.Error.Position

      def locate(value: Tel, path: Telp): Optional[Tel.Error.Position] =
        value.positionIndex.let: index =>
          walkIndex(value.subtree, index.ints, 0, path.components.to[Sequence], 0, false)

      def locateKey(value: Tel, path: Telp): Optional[Tel.Error.Position] =
        value.positionIndex.let: index =>
          walkIndex(value.subtree, index.ints, 0, path.components.to[Sequence], 0, true)

  // Walk the packed `PositionIndex` alongside the AST, following `segments`
  // (a root-first keyword path) from the descriptor at `offset`.
  //
  // TEL has no separate key and value *nodes* — a compound is one node — but it
  // does have two distinct regions of source text, and a diagnostic wants
  // whichever the message is about. `keyMode` picks: the keyword for
  // `locateKey`, the inline-atom run for `locate`, matching what those two mean
  // in `jacinta.Json` and `ypsiloid.Yaml`. A compound with no inline atoms — a
  // parent, a flag, a remark-only line, or one whose value is a source or
  // literal payload on later lines, which a `Line`-mode `Span` cannot express —
  // has no value region, and falls back to its keyword. The root has no keyword,
  // so `locateKey` yields `Unset` there.
  //
  // An all-digit segment after a keyword is a zero-based occurrence index among
  // the siblings sharing that keyword — TELP's shadowing rule (§5), which is
  // unambiguous because a keyword is kebab-case and so never all digits — and
  // is how the focus pointers `Tel.Type.assign` accrues for a repeatable
  // member's children name one of them. A keyword with no index takes the first.
  private def walkIndex
    ( node:     Tel.Subtree,
      data:     Array[Int]^{},
      offset:   Int,
      segments: Sequence[Text],
      i:        Int,
      keyMode:  Boolean )
  :   Optional[Tel.Error.Position] =

    if i >= segments.size then
      if keyMode && i == 0 then Unset
      else
        val valueColumn = data.readUnchecked(offset + 4)

        if keyMode || valueColumn == 0
        then Tel.Error.Position
          ( line   = data.readUnchecked(offset + 1),
            column = data.readUnchecked(offset + 2),
            length = Optional(data.readUnchecked(offset + 3)) )
        else Tel.Error.Position
          ( line   = data.readUnchecked(offset + 1),
            column = valueColumn,
            length = Optional(data.readUnchecked(offset + 5)) )
    else
      val children = node.children.bind(_.compounds)
      val keyword = segments(denominative.Ordinal.zerary(i))

      val selector: Optional[Int] =
        segments(denominative.Ordinal.zerary(i + 1)).let: segment =>
          if Telp.allDigits(segment) then Telp.indexOf(segment) else Unset

      val wanted = selector.or(0)
      var seen = 0

      val k =
        children.where: child =>
          keyword.lay(false)(_ == child.keyword) && { seen += 1; seen - 1 == wanted }

      val next = if selector.present then i + 2 else i + 1

      k.lay(Unset): ordinal =>
        val child = offset + data.readUnchecked(offset + descriptorHeader + ordinal.n0)
        walkIndex(children.readUnchecked(ordinal.n0), data, child, segments, next, keyMode)

  // The result of `tel.enclosing(line, column)` (#1463): the innermost compound
  // whose extent contains the coordinate, as the keyword path that reaches it
  // and the source region to highlight — the inline-atom run when the
  // coordinate falls within it, the keyword otherwise (the same two regions
  // `locate` and `locateKey` name).
  case class Enclosure(path: Telp, position: Tel.Error.Position) derives Discernible

  // The reverse of `walkIndex` (#1463): resolve a 1-indexed source coordinate
  // to the innermost compound enclosing it. Descriptors are laid out in
  // pre-order and TEL is line-ordered, so extents need not be stored and no
  // inverted index is built: a compound's extent runs from its own line to the
  // line before the next pre-order descriptor, the children's extents tile the
  // parent's body, and the descent binary-searches the children at each level.
  //
  // Two attributions follow deliberately from that tiling. Blank, remark-only
  // and payload lines carry no descriptors, so they belong to the nearest
  // *preceding* compound's subtree — which places a source or literal payload
  // under its owning compound, and the gap between two siblings under the
  // earlier sibling. And a coordinate before the first top-level compound (or
  // in an empty document) encloses only the document root, which is not a
  // compound, so the result is `Unset` — as for `locateKey` at the root.
  private def enclosingIn
    ( node:   Tel.Subtree,
      data:   Array[Int]^{},
      offset: Int,
      line:   Int,
      column: Int,
      path:   scala.List[Text] )
  :   Optional[Tel.Enclosure] =

    val children = node.children.bind(_.compounds)

    def childOffset(k: Int): Int = offset + data.readUnchecked(offset + descriptorHeader + k)
    def lineOf(k: Int): Int = data.readUnchecked(childOffset(k) + 1)
    def columnOf(k: Int): Int = data.readUnchecked(childOffset(k) + 2)

    // The last child starting on or before the coordinate's line; child lines
    // ascend in document order, so a binary search finds it.
    var low = 0
    var high = children.length - 1
    var found = -1

    while low <= high do
      val mid = (low + high) >>> 1
      if lineOf(mid) <= line then { found = mid; low = mid + 1 } else high = mid - 1

    // Children sharing the coordinate's own line (possible only where the
    // grammar admits same-line siblings): prefer the last whose keyword starts
    // at or before the column, and give the line's leading indentation to the
    // first of them rather than to the preceding subtree.
    while found > 0 && lineOf(found) == line && lineOf(found - 1) == line &&
      columnOf(found) > column
    do found -= 1

    if found < 0 then
      if path.isEmpty then Unset else
        val keyLine     = data.readUnchecked(offset + 1)
        val valueColumn = data.readUnchecked(offset + 4)
        val valueLength = data.readUnchecked(offset + 5)

        val position =
          if valueColumn != 0 && line == keyLine &&
            column >= valueColumn && column < valueColumn + valueLength
          then Tel.Error.Position(keyLine, valueColumn, length = Optional(valueLength))
          else Tel.Error.Position
            ( keyLine,
              data.readUnchecked(offset + 2),
              length = Optional(data.readUnchecked(offset + 3)) )

        Tel.Enclosure(Telp(List.from(path.reverse)), position)
    else
      val child = children.readUnchecked(found)
      enclosingIn(child, data, childOffset(found), line, column, child.keyword :: path)

  private[stratiform] def enclosingAt(tel: Tel, line: Int, column: Int): Optional[Tel.Enclosure] =
    tel.positionIndex.let: index => enclosingIn(tel.subtree, index.ints, 0, line, column, scala.Nil)

  // Concatenate the chunks of a `Chain[Data]` source into a single byte array.
  private[stratiform] def concatenate(source: Chain[Data]): Data =

    // A single in-memory block — the common case — is returned as-is
    // rather than copied into a fresh array (jacinta's single-chunk fast
    // path; the copy dominated the entry cost of fast direct reads). The
    // match forces at most two cells: `#::` is the non-forcing extractor,
    // and `rest.nil` forces only the second node.
    source match
      case data #:: rest if rest.nil => data

      case _ =>
        var acc    = scala.collection.immutable.ArraySeq.empty[Byte]
        // The stdlib view walks the chain cell-by-cell; its `head`/`tail`
        // force exactly one cell at a time, which the native surface
        // deliberately withholds on the lazy shape.
        var stream = source.stdlib

        while !stream.isEmpty do
          acc = acc ++ stream.head.stdlib
          stream = stream.tail

        Array.from(acc)

  // `bytes.read[Tel]` for any Chain[Data] source: concatenates the
  // chunks and parses the result. The metadata (interpreter directive,
  // pragma, line-endings) is *not* surfaced — use `.load[Tel]` to
  // recover those alongside the value. Per §6.1, single-document parsing
  // stops at the first document separator; content after it is ignored.
  given aggregable: (tactic: Tactic[Tel.Error], tracking: PositionTracking, buffering: Buffering)
  =>  ( (Tel is Aggregable by Data)^{tactic} ) =

    new Aggregable:
      type Self = Tel
      type Operand = Data

      def aggregate(source: Chain[Data]): Tel = parseTracking(concatenate(source))

      override def accept(stream: (Stream[Data] over Credit)^): Tel =
        parseTracking(streamed(stream))

  // TEL is UTF-8 by definition (§2), and its parser reads bytes: a source of text is encoded as
  // the parser needs it, so reading TEL from text asks for no codepage. The text form of each
  // instance which reads bytes is made here.
  private[stratiform] def textual[result](aggregable: (result is Aggregable by Data)^)
    ( using buffering: Buffering )
  :   (result is Aggregable by Text)^{aggregable} =

    new Aggregable:
      type Self = result
      type Operand = Text

      def aggregate(source: Chain[Text]): result =
        aggregable.aggregate(Chain(utf8(Aggregable.textText.aggregate(source))))

      override def accept(stream: (Stream[Text] over Credit)^): result =
        aggregable.accept(utf8(stream))

  private[stratiform] def utf8(text: Text): Data =
    Array.unsafeFrozen(text.s.getBytes(StandardCharsets.UTF_8).nn)

  // A stream of text as the UTF-8 which the parser reads, transcoded through the encoder duct
  // as it arrives. A non-consuming `accept` or `load` crosses to the duct as a neutral
  // reference.
  private def utf8(stream: (Stream[Text] over Credit)^)(using buffering: Buffering)
  :   (Stream[Data] over Credit)^ =

    Universal.cast[(Stream[Data] over Credit)^]:
      Universal.cast[(Stream[Text] over Credit)^](Universal.cast[AnyRef](stream))
      . via(hieroglyph.codepages.utf8Codepage)

  given aggregableText
  :   ( tactic: Tactic[Tel.Error], tracking: PositionTracking, buffering: Buffering )
  =>  ( (Tel is Aggregable by Text)^{tactic} ) =
    textual(aggregable)

  given aggregableParsedText: [value]
  =>  ( parsable: (value is Tel.Parsable)^ )
  =>  ( tactic: Tactic[Tel.Error], tracking: PositionTracking, buffering: Buffering )
  =>  ( ((value in Tel) is Aggregable by Text)^{parsable, tactic} ) =
    textual(aggregableParsed[value])

  // Whole-`Text` direct read, as `readableParsed` is for `Data`.
  given readableParsedText: [value]
  =>  ( parsable: (value is Tel.Parsable)^ )
  =>  ( tactic: Tactic[Tel.Error], tracking: PositionTracking )
  =>  ( (Text is Readable to (value in Tel))^{parsable, tactic} ) =
    text => Universal.cast[value in Tel](parseDirect(utf8(text), parsable))

  given listAggregableText: (tactic: Tactic[Tel.Error], buffering: Buffering)
  =>  ( (List[Tel] is Aggregable by Text)^{tactic} ) =
    textual(listAggregable)

  // Written out, since a result which captures does not pass through `textual`'s type parameter.
  given streamAggregableText: (tactic: Tactic[Tel.Error])
  =>  ( ((Chain[Tel]^{tactic}) is Aggregable by Text)^{tactic} ) =
    source => parseStream(utf8(Aggregable.textText.aggregate(source)))

  // Direct parsing: when the value knows how to consume compound entries
  // itself, the document's AST is never materialized. Declared here (not in
  // `Tel2`, where the `Decodable`-based `aggregableIn` lives) so it wins
  // whenever a `Tel.Parsable` exists, and is otherwise inapplicable —
  // existing code resolves exactly as before.
  given aggregableParsed: [value]
  =>  ( parsable: (value is Tel.Parsable)^ )
  =>  ( tactic: Tactic[Tel.Error], tracking: PositionTracking, buffering: Buffering )
  =>  ( ((value in Tel) is Aggregable by Data)^{parsable, tactic} ) =

    new Aggregable:
      type Self = value in Tel
      type Operand = Data

      def aggregate(source: Chain[Data]): value in Tel =
        Universal.cast[value in Tel](parseDirect(concatenate(source), parsable))

      override def accept(stream: (Stream[Data] over Credit)^): value in Tel =
        Universal.cast[value in Tel](parseDirect(streamed(stream), parsable))

  // Whole-`Data` direct read: when the entire content is already in hand,
  // parse it in place rather than wrapping it in a one-element stream —
  // jacinta's `readableParsed` precedent. Concrete in `Data`, so it beats
  // the composed pipeline by specificity.
  given readableParsed: [value]
  =>  ( parsable: (value is Tel.Parsable)^ )
  =>  ( tactic: Tactic[Tel.Error], tracking: PositionTracking )
  =>  ( (Data is Readable to (value in Tel))^{parsable, tactic} ) =
    data => Universal.cast[value in Tel](parseDirect(data, parsable))

  // Direct-parsing counterpart of `parse`: drives a `Tel.Parsable` instance
  // over the input through a `Tel.Reader`, so no document AST is built for the
  // values the instance reads directly.
  //
  // There is no `PositionIndex` here — the result is the caller's value, not a
  // `Tel`, so there is nothing to resolve a pointer against once the parse is
  // over. `parsing.trackPositions` instead turns on the line scan's extent
  // measurement, and each focus and error takes its span from the parser as it
  // goes. Without it the parse is exactly what it always was.
  private def parseDirect[value](input: Data, parsable: (value is Tel.Parsable)^)
    ( using tactic: Tactic[Tel.Error], tracking: PositionTracking )
  :   value =

    import zephyrine.Lineation.untrackedData
    parseDirect(Cursor[Data](input), parsable)

  private def parseDirect[value](cursor: Cursor[Data, {}]^, parsable: (value is Tel.Parsable)^)
    ( using tactic: Tactic[Tel.Error], tracking: PositionTracking )
  :   value =

    val parser = Tel.Parser.borrow()
    parser.reset(cursor, Unset)

    parser.spanTracking = tracking match
      case PositionTracking.On  => true
      case PositionTracking.Off => false

    parser.directProlog()
    parsable.parse(Tel.Reader(parser, tactic))

  // Direct-parsing primitives, mirroring the `Tel2` primitive decodables
  // exactly: a missing atom is `Absent` and an unparseable one is
  // `NotScalar`, each raised (not aborted) with the same sentinel
  // continuation as `primitiveFault`, so per-field accrual under a
  // `validate[Tel.Focus]` boundary behaves identically on both paths.
  // Genuinely pure — parse-time raising happens through the tactic the
  // `Tel.Reader` carries.
  private def primitiveParsable[value](shape0: Morphology, expected: Text, sentinel: value)
    ( convert: Text -> Optional[value] )
  :   value is Tel.Parsable =

    new Tel.Parsable:
      type Self = value
      def shape(): Morphology = shape0
      override def nature: Tel.Nature = Tel.Nature.Scalar

      def parse(reader: Tel.Reader^, indent: Int): value =
        reader.atom().lay(reader.fault(Tel.Error.Reason.Absent) yet sentinel): atom =>
          convert(atom).or:
            reader.fault(Tel.Error.Reason.NotScalar(atom, expected)) yet sentinel

      override def absent()(using Tactic[Tel.Error]): value =
        raise(Tel.Error(Tel.Error.Reason.Absent)) yet sentinel

      override def parseAtom(text: Text)(using Tactic[Tel.Error]): value =
        convert(text).or:
          raise(Tel.Error(Tel.Error.Reason.NotScalar(text, expected))) yet sentinel

  given textParsable: Text is Tel.Parsable =
    primitiveParsable(Morphology.Str, t"Text", t""): atom => atom

  given stringParsable: String is Tel.Parsable =
    primitiveParsable(Morphology.Str, t"String", ""): atom => atom.s

  // `Int`/`Long`/`Boolean` distinguish the two ways a byte-parsed primitive
  // can be `Unset` through `Parsable.scalarFault`: a missing atom raises
  // `Absent`, a present-but-unparseable one raises `NotScalar(text, expected)`
  // with the offending atom's text — exactly the `primitiveFault` split the
  // AST path performs, so the two paths' errors agree.
  //
  // They read their value straight from the atom's arena
  // bytes (`reader.int()`/`long()`/`boolean()`), so a valid scalar never
  // materializes the value `String` that `atom()` would — only a rejected one
  // does, for its error. `Double` keeps the text path: replicating
  // `Double.parseDouble`'s grammar in bytes buys little (doubles are the
  // rarest leaf and the format is broad).
  given intParsable: Int is Tel.Parsable =
    new Tel.Parsable:
      type Self = Int
      def shape(): Morphology = Morphology.Whole
      override def nature: Tel.Nature = Tel.Nature.Scalar

      def parse(reader: Tel.Reader^, indent: Int): Int =
        reader.int().lay(Parsable.scalarFault(reader, t"Int", 0))(identity)

      override def absent()(using Tactic[Tel.Error]): Int =
        raise(Tel.Error(Tel.Error.Reason.Absent)) yet 0

      override def parseAtom(text: Text)(using Tactic[Tel.Error]): Int =
        val parsed = safely(text.as[Int])
        parsed.or(raise(Tel.Error(Tel.Error.Reason.NotScalar(text, t"Int"))) yet 0)

  given longParsable: Long is Tel.Parsable =
    new Tel.Parsable:
      type Self = Long
      def shape(): Morphology = Morphology.Whole
      override def nature: Tel.Nature = Tel.Nature.Scalar

      def parse(reader: Tel.Reader^, indent: Int): Long =
        reader.long().lay(Parsable.scalarFault(reader, t"Long", 0L))(identity)

      override def absent()(using Tactic[Tel.Error]): Long =
        raise(Tel.Error(Tel.Error.Reason.Absent)) yet 0L

      override def parseAtom(text: Text)(using Tactic[Tel.Error]): Long =
        val parsed = safely(text.as[Long])
        parsed.or(raise(Tel.Error(Tel.Error.Reason.NotScalar(text, t"Long"))) yet 0L)

  given doubleParsable: Double is Tel.Parsable =
    primitiveParsable(Morphology.Real, t"Double", 0.0): atom => safely(atom.as[Double])

  given booleanParsable: Boolean is Tel.Parsable =
    new Tel.Parsable:
      type Self = Boolean
      def shape(): Morphology = Morphology.Bool
      override def nature: Tel.Nature = Tel.Nature.Scalar

      def parse(reader: Tel.Reader^, indent: Int): Boolean =
        reader.boolean().lay(Parsable.scalarFault(reader, t"Boolean", false))(identity)

      override def absent()(using Tactic[Tel.Error]): Boolean =
        raise(Tel.Error(Tel.Error.Reason.Absent)) yet false

      override def parseAtom(text: Text)(using Tactic[Tel.Error]): Boolean =
        Parsable.atomBoolean(text)

  // `Tel` reads itself directly through the AST bridge — the direct
  // counterpart of `telDecodable`.
  given telParsable: Tel is Tel.Parsable =
    Tel.Parsable.fromDecodable(Tel.telDecodable)

  // Nominal counterpart of `Tel2.fieldCollection`: a collection reads
  // directly only when its element type has opted in.
  given iterableParsable: [collection <: Iterable, element]
  =>  ( factory: Factory[element, collection[element]], tactic: Tactic[Tel.Error] )
  =>  ( parsable: => (element is Tel.Parsable)^ )
  =>  collection[element] is Tel.Parsable =
    Tel.Parsable.iterable[collection, element](parsable)

  // Alias counterparts: the opaque prelude collections do not conform to
  // `Iterable`, so each parses at the underlying stdlib type and casts.
  given listParsable: [list <: List, element]
  =>  ( tactic: Tactic[Tel.Error] )
  =>  ( parsable: => (element is Tel.Parsable)^ )
  =>  list[element] is Tel.Parsable =
    Universal.cast[list[element] is Tel.Parsable]:
      Tel.Parsable.iterable[List, element](parsable)

  given setParsable: [set <: Set, element: Discernible]
  =>  ( tactic: Tactic[Tel.Error] )
  =>  ( parsable: => (element is Tel.Parsable)^ )
  =>  set[element] is Tel.Parsable =
    Universal.cast[set[element] is Tel.Parsable]:
      Tel.Parsable.iterable[Set, element](parsable)

  given seriesParsable: [sequence <: Sequence, element]
  =>  ( tactic: Tactic[Tel.Error] )
  =>  ( parsable: => (element is Tel.Parsable)^ )
  =>  sequence[element] is Tel.Parsable =
    Universal.cast[sequence[element] is Tel.Parsable]:
      Tel.Parsable.iterable[Sequence, element](parsable)

  // The direct read of a field type carried by a plain text codec — the
  // direct counterpart of `Tel2.decodable`'s `Decodable in Text` branch,
  // including its absence behavior (an empty `Tel`'s primary atom is the
  // empty text, which the codec receives verbatim).
  private[stratiform] def textCodecParsable[value]
    ( using codec: value is distillate.Decodable in Text )
  :   (value is Tel.Parsable) =

    new Tel.Parsable:
      type Self = value
      def shape(): Morphology = Morphology.Str
      override def nature: Tel.Nature = Tel.Nature.Scalar
      def parse(reader: Tel.Reader^, indent: Int): value = codec.decoded(reader.atom().or(t""))
      override def parse(reader: Tel.Reader^): value = codec.decoded(t"")
      override def absent()(using Tactic[Tel.Error]): value = codec.decoded(t"")
      override def parseAtom(text: Text)(using Tactic[Tel.Error]): value = codec.decoded(text)

  // `source.read[List[Tel]]` / `read[Chain[Tel]]` for a multi-document source
  // (§6.1). `List[Tel]` parses every document eagerly; `Chain[Tel]` parses
  // them lazily on demand (the more specific instance wins over turbulence's
  // generic `Chain` Aggregable, which would otherwise wrap the whole source as
  // a single element).
  given listAggregable: (tactic: Tactic[Tel.Error], buffering: Buffering)
  =>  ( (List[Tel] is Aggregable by Data)^{tactic} ) =

    new Aggregable:
      type Self = List[Tel]
      type Operand = Data

      def aggregate(source: Chain[Data]): List[Tel] = parseAll(concatenate(source))

      override def accept(stream: (Stream[Data] over Credit)^): List[Tel] =
        Tel.Parser.parseDocuments(streamed(stream)).map(Tel(_))

  given streamAggregable: (tactic: Tactic[Tel.Error])
  =>  ( ((Chain[Tel]^{tactic}) is Aggregable by Data)^{tactic} ) =
    source => parseStream(concatenate(source))

  // `text.load[Tel]`: the text stream is transcoded to UTF-8 through the encoder duct — the
  // parser's own input type — and parsed as it arrives, and the resulting Tel is paired with a
  // `Tel.Metadata` carrying the document's prologue.
  given loadable: (tactic: Tactic[Tel.Error], buffering: Buffering, tracking: PositionTracking)
  =>  ( (Tel is Loadable by Text)^{tactic} ) = stream =>
    loaded(parseTracking(streamed(utf8(stream))))

  // The byte form, the parser's own input: parsed as it arrives, with no transcoding.
  given loadableData: (tactic: Tactic[Tel.Error], buffering: Buffering, tracking: PositionTracking)
  =>  ( (Tel is Loadable by Data)^{tactic} ) = stream => loaded(parseTracking(streamed(stream)))

  // The metadata comes off the parsed `Tel`'s own subtree rather than from a second, untracked
  // `Tel.Parser.parse`, so that under `parsing.trackPositions` the loaded document keeps its
  // `positionIndex`.
  private def loaded(tel: Tel): turbulence.Document[Tel] =
    tel.subtree match
      case doc: Tel.Document =>
        turbulence.Document
          ( tel,
            Tel.Metadata
             ( doc.interpreterDirective, doc.pragma, doc.lineEndings, doc.continuation ) )

      case _ =>
        turbulence.Document(tel, Tel.Metadata(Unset, Unset, Tel.LineEndings.Lf))

  // Renders a document's presentation back to text, reversing the presentation parser. The whole
  // line-based serialization lives in this instance so that `.show` is the single route to TEL
  // text: each emission appends one or more lines to the producer, with the document's line ending
  // inserted between lines but never after the last (total newlines = lines - 1; trailing
  // blank-line counts realised by appending that many empty lines).
  given documentShowable: Tel.Document is Showable = document =>
    Producer.collect[Text](): producer => Serializer(new Textual(producer), document).write()

  // The leaf operations of the serializer, per output medium; the traversal in `Serializer` is
  // shared. `Textual` puts text into a `Producer[Text]`, so `show` and the pull form of `emit`
  // render through the same code; `Bytes` writes UTF-8 straight into a byte block through
  // zephyrine's `Utf8Writer`, copying a parsed atom's bytes from the parser's arena without
  // decoding them, and lends each block as it fills. TEL escapes nothing: an atom's form was
  // chosen, when it was built, so that it reads back as written.
  private[stratiform] trait Out extends caps.ExclusiveCapability, caps.Stateful:
    // Text known to be ASCII: line endings, indentation and spacing.
    update def ascii(text: String): Unit

    // A compound's keyword; a document repeats its keywords, so a byte-level output may cache
    // their encodings.
    update def keyword(text: String): Unit

    // Text written verbatim.
    update def text(text: String): Unit

    // An inline atom's text, written verbatim.
    update def atom(atom: Tel.Atom.Inline): Unit

  private[stratiform] final class Textual(producer: (Producer[Text])^) extends Out:
    update def ascii(text: String): Unit = producer.put(text.tt)
    update def keyword(text: String): Unit = producer.put(text.tt)
    update def text(text: String): Unit = producer.put(text.tt)
    update def atom(atom: Tel.Atom.Inline): Unit = producer.put(atom.text)

  private[stratiform] final class Bytes(writer: Producer.Utf8Writer^) extends Out:
    update def ascii(text: String): Unit = writer.ascii(text)
    update def keyword(text: String): Unit = writer.name(text)
    update def text(text: String): Unit = writer.text(text)

    update def atom(atom: Tel.Atom.Inline): Unit =
      val arena = atom.arena

      if arena == null then writer.text(atom.text.s)
      else
        val offset = atom.arenaOffset
        writer.bytes(Universal.cast[scala.Array[Byte]](arena), offset, offset + atom.arenaLength)

  private object Serializer:
    // Runs of spaces for indentation and atom spacing, so that none is built per line.
    // The array is frozen: one which could be written to would make this object a capability.
    private val runs: Array[String]^{} = Array.tabulate[String](65)(" "*_)

    // `count` is at most 64, the array's last index.
    def spaces(count: Int): String =
      if count <= 64 then runs.readUnchecked(count) else " "*count

  // The single TEL serializer: `documentShowable` collects it into one `Text`, `Tel.emit`
  // streams it from a fiber or pushes it as it fills, and `Tel.lend` writes it as UTF-8. Each
  // line is written piece by piece, with the document's line ending between lines but never
  // after the last. Every loop walks a frozen array with `iterate`, whose index is a plain
  // `Int`, and inline atoms, by far the most common, are tested first.
  private final class Serializer(out: Out^, document: Tel.Document):
    private val newline: String = document.lineEndings match
      case Tel.LineEndings.Lf   => "\n"
      case Tel.LineEndings.Crlf => "\r\n"

    // The margin (§9), which every non-blank line begins with.
    private val margin: String = Serializer.spaces(document.margin)
    // Reached only through this serializer, which is confined to one `write`.
    // [field-purity] first flag var in Serializer
    @caps.unsafe.untrackedCaptures
    private var first: Boolean = true

    // Starts a line: the line ending, unless it is the document's first line.
    private def line(): Unit = if first then first = false else out.ascii(newline)

    // `text(start until end)` as one line, after `pad` unless it is empty.
    private def segment(text: String, start: Int, end: Int, pad: String): Unit =
      line()

      if end > start then
        out.ascii(pad)
        out.text(text.substring(start, end).nn)

    // The LF-separated lines of `text`, each after `pad` (§14 "Convention A": no trailing LF,
    // and an empty segment is a blank line with no indentation).
    private def segments(text: String, pad: String): Unit =
      var start = 0

      // Shape 1: `start` moves past each LF found, and beyond the end after the last segment.
      while start <= text.length do
        val newline = text.indexOf('\n', start)
        val end = if newline < 0 then text.length else newline
        segment(text, start, end, pad)
        start = if newline < 0 then text.length + 1 else newline + 1

    def write(): Unit =
      document.interpreterDirective.let: payload =>
        line()
        out.ascii("#!")
        out.text(payload.s)

      document.pragma.let: pragma =>
        val parts: List[Text] = List.build[Text]: parts =>
          parts.add(t"tel")
          parts.add(s"${pragma.version._1}.${pragma.version._2}".tt)
          pragma.reference.let: reference => parts.add(reference.text)
          pragma.layers.each: layer => parts.add(s"+$layer".tt)
          pragma.signature.let: signature => parts.add(signature)
          pragma.sigil.let: sigil => parts.add(sigil.tt)

        line()
        out.ascii(margin)
        out.text(parts.join(t" ").s)

        // The pragma's children (§8.4), under the sigil they were read with (§8.3).
        val body = pragma.children
        val bodySigil = document.bodySigil.tt.s
        body.iterate: index => block(body(index), 1, bodySigil)

        // A line apart from what follows, unless the pragma's children end in one.
        if !spaced(body) then line()

      val children = document.children
      val sigil = document.sigil.tt.s
      children.iterate: index => block(children(index), 0, sigil)

      // The final line ending which a source atom took as its own separator (§14).
      if document.terminated then line()

    // Whether what is written for `blocks` ends in a blank line: one of the last block's own
    // or, as that block's last compound may have children, of the innermost last child block.
    private def spaced(blocks: Array[Tel.Block]^{}): Boolean =
      blocks((blocks.length - 1).z).lay(false): block =>
        val compounds = block.compounds

        def closing(compound: Tel.Compound): Boolean = spaced(compound.children)
        block.trailingBlankLines > 0 || compounds((compounds.length - 1).z).lay(false)(closing(_))

    // `sigil` is the one in effect for the block: the resolved sigil, or, beneath the pragma,
    // that of the schema body (§8.3).
    private def block(block: Tel.Block, indent: Int, sigil: String): Unit =
      val pad = Serializer.spaces(indent*2)
      val comments = block.comments

      comments.iterate: index =>
        val text = comments(index).text.s
        line()
        out.ascii(margin)
        out.ascii(pad)
        out.text(sigil)

        if !text.isEmpty then
          out.ascii(" ")
          out.text(text)

      block.tabulation.let: tabulation =>
        val builder = TextBuilder()
        val offsets = tabulation.markerOffsets
        val headings = tabulation.headings

        // The line's length so far in code points, which is what a marker's offset counts: a
        // heading outside the basic plane is two chars of the builder, and one position.
        var width = 0

        offsets.iterate: index =>
          val column = offsets(index)

          while width < column do
            builder.append(' ')
            width += 1

          builder.append(sigil.tt)
          width += sigil.codePointCount(0, sigil.length)
          // The parser records a heading for every marker, so the two arrays have one length.
          val heading = headings(index).or(t"").s

          if heading.nonEmpty then
            builder.append(' ')
            builder.append(heading.tt)
            width += 1 + heading.codePointCount(0, heading.length)

        line()
        out.text(builder().s)

      val compounds = block.compounds
      compounds.iterate: index => compound(compounds(index), indent, sigil)

      repeat(block.trailingBlankLines):
        line()

    private def compound(compound: Tel.Compound, indent: Int, sigil: String): Unit =
      line()
      out.ascii(margin)
      out.ascii(Serializer.spaces(indent*2))
      out.keyword(compound.keyword.s)

      // A source or literal atom is written after the line, on its own lines; only the last
      // counts.
      var trailing: Tel.Atom | Null = null
      val atoms = compound.atoms

      atoms.iterate: index =>
        atoms(index) match
          // An empty inline atom serializes as no atom at all (a keyword-bearing compound with
          // no atom reads back as the empty string), so its spacing is not written either: a
          // trailing space would make the line unparseable.
          case atom: Tel.Atom.Inline =>
            if !atom.vacant then
              out.ascii(Serializer.spaces(atom.precedingSpaces))
              out.atom(atom)

          case atom =>
            trailing = atom

      compound.remark.let: remark =>
        // Two spaces before the sigil ensure correct re-parsing regardless of whether the
        // preceding atoms put the line into hard-space mode: in hard mode only hard spaces
        // terminate phrases, so a single space before `#` would be absorbed as atom content.
        // §18.1 permits a minimum hard space before remark introducers.
        out.ascii("  ")
        out.text(sigil)
        out.ascii(" ")
        out.text(remark.s)

      trailing match
        case Tel.Atom.Source(text) =>
          segments(text.s, margin + Serializer.spaces((indent + 2)*2))

        case Tel.Atom.Literal(delimiter, text) =>
          val delimiterLine = margin + Serializer.spaces((indent + 3)*2) + delimiter.s
          line()
          out.text(delimiterLine)
          // The payload is verbatim (§15): its lines are exempt from the margin.
          segments(text.s, "")
          line()
          out.text(delimiterLine)

        case _ =>
          ()

      val children = compound.children
      children.iterate: index => block(children(index), indent + 1, sigil)

  // Render a `Tel` value. A `Tel` produced by `parse` is rooted at a Document and renders
  // presentation-preservingly; one produced by `encode` is rooted at a Compound, so its children
  // are wrapped in a Document first (otherwise encoded values would render as empty text). Composes
  // with `documentShowable`.
  given showable: Tel is Showable = tel =>
    val document = tel.subtree match
      case document: Document => document
      case other              => Document(Unset, Unset, LineEndings.Lf, 0, other.children)

    document.show

  // `^{monitor}` only: `Probate` is not capture-tracked, as in xylophone's `streamable`.
  given streamable: (monitor: Monitor, probate: Probate)
  =>  ( (Tel is Streamable by Text over Credit)^{monitor} ) =
    tel => zephyrine.Stream(emit(tel))

  // The document a `Tel` renders as: its own, or, for one rooted at a Compound, its children
  // wrapped in one, exactly as `showable` wraps them.
  private def document(tel: Tel): Document = tel.subtree match
    case document: Document => document
    case other              => Document(Unset, Unset, LineEndings.Lf, 0, other.children)

  // Serializes on a fiber, handing out text as it is produced, so a large document can be
  // written to a socket or file before it is fully rendered — the model of `Xml.emit`.
  def emit(tel: Tel)(using monitor: Monitor, probate: Probate): Iterator[Text]^ =
    val producer = Producer[Text]()
    val output: Iterator[Text]^ = producer.iterator

    producer.transfer: (producer, _, _) ?=>
      Serializer(new Textual(producer()), document(tel)).write()
      producer().finish()

    output

  // The push form: serializes on the caller's thread, handing each block to `deliver` as it
  // fills, so no fiber is involved — the right shape for writing to a file, a socket or an
  // `OutputStream`, where the pull form above pays a thread handoff per block. The medium is
  // chosen by the type argument: `emit[Text]` delivers text, and `emit[Data]` delivers UTF-8
  // bytes written straight from the serializer, with no intermediate `Text`.
  def emit[medium: Emitter](tel: Tel, deliver: medium => Unit)(using Buffering): Unit =
    summon[Emitter[medium]].emit(tel, deliver)

  // How the push form of `emit` reaches its consumer: as text blocks through a `Producer[Text]`,
  // or as UTF-8 blocks written directly by the byte-level writer.
  object Emitter:
    given text: Emitter[Text]:
      def emit(tel: Tel, deliver: Text => Unit)(using Buffering): Unit =
        Producer.sink[Text](deliver): producer =>
          Serializer(new Textual(producer), document(tel)).write()

    given data: Emitter[Data]:
      def emit(tel: Tel, deliver: Data => Unit)(using Buffering): Unit =
        lend(tel): region => interval => deliver(region.materialize(interval))

  trait Emitter[medium]:
    def emit(tel: Tel, deliver: medium => Unit)(using Buffering): Unit

  // The borrowing form of the push `emit`: serializes to UTF-8 on the caller's thread, lending
  // each filled block to `lending` as a `Region[Data]` with its branded extent, valid only for
  // the duration of the call — the discipline of `Stream.lend` — so nothing is copied.
  def lend(tel: Tel)(lending: Producer.Lending[Data])(using Buffering): Unit =
    Producer.Utf8Writer.lend(lending): writer =>
      Serializer(new Bytes(writer), document(tel)).write()

  // `Tel` is a plain class, so there is no reflection to derive from, and TEL's block syntax is
  // multi-line, which an inspection is not. The document is rendered with its line breaks
  // escaped, so all of it is visible on one line and is distinguishable from the `Text` holding
  // the same document; this follows the `yaml"…"` precedent in ypsiloid. Delegation is to
  // `showable` by name, since it needs no context of its own.
  given inspectable: [tel <: Tel] => tel is Inspectable = tel =>
    val builder: TextBuilder = TextBuilder()
    showable.text(tel: Tel).each: char => builder.append(Inspectable.escape(char))

    ("tel\""+builder().s+"\"").tt

  // Macro-friendly factory: bypasses the private constructor so generated
  // code from the `tel"…"` interpolator can produce Tel values without
  // tripping the inline-private-constructor restriction.
  def make(subtree: Subtree): Tel = new Tel(subtree)

  // camelCase → kebab-case: insert `-` before each interior uppercase
  // letter and lowercase it. `firstName` → `first-name`. Used by the
  // dynamic accessor to map Scala identifier names to TEL keywords.
  private[stratiform] def camelToKebab(s: String): Text =
    val sb = TextBuilder()
    var i = 0

    while i < s.length do
      val c = s.charAt(i)

      if c >= 'A' && c <= 'Z' then
        if i > 0 then sb.append('-')
        sb.append((c - 'A' + 'a').toChar)
      else
        sb.append(c)

      i += 1

    sb()

  // Replace the first compound with the given keyword across all
  // blocks; if no compound matches, append the new compound to the
  // last block (creating a fresh block if there are none).
  private[stratiform] def replaceOrAppendCompound
    ( blocks: Array[Block]^{}, keyword: Text, compound: Compound )
  :   Array[Block]^{} =

    // One compound is replaced or added in a document that is otherwise kept: the blocks and one
    // block's compounds are copied once each.
    import proscenium.dysasymptotics.linearEdit

    var replaced: Optional[Array[Block]^{}] = Unset

    blocks.extent.each: index =>
      if replaced.absent then
        val block = blocks(index)

        block.compounds.where(_.keyword == keyword).let: ordinal =>
          val compounds = block.compounds.define(ordinal, compound)
          replaced = blocks.define(index, block.copy(compounds = compounds))

    replaced.or:
      blocks.ult.lay(Array(Block(Array.empty, Unset, Array(compound), 0))): last =>
        blocks.define(last, blocks(last).copy(compounds = blocks(last).compounds :+ compound))

  // Replace the `index`-th child compound (flattened across blocks) by applying
  // `transform`, preserving block structure and surrounding formatting. An
  // out-of-range index leaves the children unchanged. Used by the panopticon
  // `Ordinal` optic.
  private[stratiform] def withChildCompound
    ( blocks: Array[Block]^{}, index: Int, transform: Compound => Compound )
  :   Array[Block]^{} =

    var offset = 0

    blocks.map: block =>
      val compounds = block.compounds
      val base = offset
      offset += compounds.length

      if index >= base && index < base + compounds.length
      then
        // one compound is replaced in the one block which holds it
        import proscenium.dysasymptotics.linearEdit

        block.copy
          ( compounds =
              compounds.define
                ( (index - base).z, transform(compounds.readUnchecked(index - base)) ) )
      else
        block

  // Apply `transform` to every child compound (flattened across blocks),
  // preserving block structure. Used by the panopticon `Each` optic.
  private[stratiform] def mapChildCompounds
    ( blocks: Array[Block]^{}, transform: Compound => Compound )
  :   Array[Block]^{} =

    blocks.remap: block => block.copy(compounds = block.compounds.remap(transform))

  private[stratiform] object Parser:
    import scala.language.unsafeNulls

    // The rim cast as a static helper (`Tel.Reader.reveal`'s counterpart): a
    // fresh exclusive view of a parser reached through an erased reference,
    // sound by the pool's one-parser-per-thread construction guarantee.
    def reveal(parser: AnyRef): Parser^ = Universal.cast[Parser^](parser)

    // Checker-opaque rim variants of the four entry points that macro-staged
    // parsers reach through a capture-erased `Tel.Reader`: hosted on the
    // companion (not the parser) so no exclusive `Parser.this` is in scope,
    // each re-asserts the pool's per-thread exclusivity via `reveal`. Public
    // because staged parsers are generated into user modules.
    def erasedDirectKeyword(parser: AnyRef, indent: Int)(using Tactic[Tel.Error]): Text | Null =
      reveal(parser).directKeyword(indent)

    def erasedDirectValue(parser: AnyRef, indent: Int)(using Tactic[Tel.Error]): Tel =
      reveal(parser).directValue(indent)

    def erasedDirectDocument(parser: AnyRef)(using Tactic[Tel.Error]): Tel =
      reveal(parser).directDocument()

    def erasedDirectEntrySubstance(parser: AnyRef)(using Tactic[Tel.Error]): Boolean =
      reveal(parser).directEntrySubstance()

    // Per-thread cached parser. The parser's mutable state (scratch buffers,
    // keyword cache, TextBuilder, ArrayBuffer of ancestors, etc.) is
    // expensive to allocate fresh on every call; reusing the same parser
    // across calls on a thread amortises those allocations to ~one per
    // thread-lifetime. `reset()` re-initialises all per-parse state at the
    // start of each call. The atom arena is REPLACED (not reused) so any
    // `Tel.Atom.Inline` instances returned from prior parses keep their
    // backing bytes valid; the previous arena array stays alive via those
    // Inlines and gets GC'd once all references to the prior Document are
    // released.
    // The pool is a checker-opaque boundary (jacinta's Parser pool precedent):
    // ThreadLocal cannot carry capture-typed arguments; per-thread single ownership is
    // the pool's construction guarantee, reasserted at the rim by `borrow()`.
    private val cached: ThreadLocal[AnyRef] =
      new ThreadLocal[AnyRef]:
        override def initialValue(): AnyRef = Universal.cast[AnyRef](new Parser())

    private[stratiform] def borrow(): Parser^ = Universal.cast[Parser^](cached.get.nn)

    def parse(cursor: Cursor[Data, {}]^): (Tactic[Tel.Error]^) ?->{cursor} Tel.Document =
      val p = borrow()
      p.reset(cursor, Unset)
      p.parse()

    def parse(cursor: Cursor[Data, {}]^, schema: Tels)
    :   (Tactic[Tel.Error]^) ?->{cursor} Tel.Document =

      val p = borrow()
      p.reset(cursor, schema: Optional[Tels])
      p.parse()

    // Convenience overloads for callers that already have the whole input as
    // a single byte chunk. The cursor is constructed with `untrackedData`
    // lineation: Parser tracks the 1-indexed source line via its own
    // `lineNo` field (bumped at every LF-consumption point) and never reads
    // `cursor.line` / `cursor.column`. Driving cursor's lineation would
    // record (line, column) on every `cursor.mark` call — for a parser that
    // marks O(atoms + keywords + remarks + payloads) times per parse this is
    // significant wasted work, since the recorded offsets are never consulted.
    def parse(input: Data): Tel.Document raises Tel.Error =
      import zephyrine.Lineation.untrackedData
      val p = borrow()
      p.reset(Cursor[Data](input), Unset)
      p.parse()

    def parse(input: Data, schema: Tels): Tel.Document raises Tel.Error =
      import zephyrine.Lineation.untrackedData
      val p = borrow()
      p.reset(Cursor[Data](input), schema: Optional[Tels])
      p.parse()

    // Tracked parse: one document plus the flat pre-order (line, column, length)
    // triples backing `Tel.PositionIndex`. Uses `untrackedData` like the plain
    // path — coordinates come from the parser's own `lineNo` / `leadingSpaces`
    // bookkeeping, not the cursor's lineation.
    def parseTracked(input: Data): (Tel.Document, Array[Int]^{}) raises Tel.Error =
      import zephyrine.Lineation.untrackedData
      parseTracked(Cursor[Data](input))

    def parseTracked(cursor: Cursor[Data, {}]^)
    :   (Tactic[Tel.Error]^) ?->{cursor} (Tel.Document, Array[Int]^{}) =

      val p = borrow()
      p.reset(cursor, Unset)
      p.tracking = true
      p.spanTracking = true

      try (p.parse(), p.positionRecords.freeze)
      finally
        p.tracking = false
        p.spanTracking = false

    // Streaming parse (§6.1) of a multi-document source into the documents it
    // contains. `parseDocuments` is eager; `parseStream` parses lazily on demand.
    def parseDocuments(input: Data): List[Tel.Document] raises Tel.Error =
      import zephyrine.Lineation.untrackedData
      parseDocuments(Cursor[Data](input))

    def parseDocuments(cursor: Cursor[Data, {}]^)
    :   (Tactic[Tel.Error]^) ?->{cursor} List[Tel.Document] =

      val p = borrow()
      p.reset(cursor, Unset)
      p.parseAllDocuments()

    // A parser of its own over `cursor`, not the shared per-thread one, for a caller that steps
    // through the documents of a source across calls and must own the parser's state.
    def owned(cursor: Cursor[Data, {}]^): Parser^ =
      val parser = new Parser()
      parser.reset(cursor, Unset)
      parser

    // The result retains the tactic a later document may raise through.
    def parseStream(input: Data)(using tactic: Tactic[Tel.Error]): Chain[Tel.Document]^{tactic} =
      import zephyrine.Lineation.untrackedData
      // A dedicated parser instance, not the shared per-thread cache: the lazy
      // tail parses later document(s) on demand and must own its parser state.
      val p = new Parser()
      p.reset(Cursor[Data](input), Unset)

      // [construction-fresh] the parser is made here and nothing else holds it: what the chain
      // retains of it is its own, and the tactic is what the result's type keeps
      scala.caps.unsafe.unsafeAssumePure(p.documentStream(first = true))

    // The shared empty-children array: `Array.empty[Tel.Block]` builds a
    // fresh zero-length array through a reflective `ClassTag` on every call,
    // and `parseChildren` returns it once per leaf entry.
    private val EmptyBlocks: Array[Tel.Block]^{} = Array.empty[Tel.Block]

    private final val SP: Byte = 0x20
    private final val LF: Byte = 0x0A
    private final val CR: Byte = 0x0D
    private final val BOM0: Byte = 0xEF.toByte
    private final val BOM1: Byte = 0xBB.toByte
    private final val BOM2: Byte = 0xBF.toByte

    // ── SWAR (SIMD-within-a-register) byte scan helpers ──────────────────────
    // The inner byte-scan loops in the parser read a `Long` of 8 bytes at a
    // time from the buffer (`zephyrine.Words.load`: a byte-array view
    // `VarHandle` on the JVM, shift-and-or on the crosses) and use the classic
    // "haszero" trick (`Words.matches`) to detect a target byte across all 8
    // lanes in two arithmetic ops. On long content runs (literal payloads,
    // source-atom lines, inline atoms) this replaces an 8-iteration byte loop
    // with one Long load plus a couple of bitwise operations.

    // Pre-computed replications for the constant scan targets.
    private final val SpRepl: Long = Words.replicate(SP)
    private final val LfRepl: Long = Words.replicate(LF)
    private final val CrRepl: Long = Words.replicate(CR)

    // A compound-line scan's stop bytes — space, LF, CR — in one mask; zero
    // means all eight bytes are keyword or atom content. Little-endian, so
    // `Words.first(mask)` is the offset of the first stop byte.
    private inline def contentStops(word: Long): Long =
      Words.matches(word, SpRepl) | Words.matches(word, LfRepl) | Words.matches(word, CrRepl)

    // The packed-keyword printability test: true when the first `len` bytes
    // of `packed` are all printable ASCII (0x21–0x7E), so the packed form
    // cannot alias a shorter keyword's or a sentinel. The tail is filled
    // with a printable byte so only real content can trip the below-0x21,
    // DEL or high-bit conditions.
    private inline def printableWord(packed: Long, len: Int): Boolean =
      val tail = if len == 8 then 0L else -1L << (len*8)
      val filled = packed | (tail & 0x2121212121212121L)
      val below = Words.below(filled, 0x2121212121212121L)
      val del = Words.matches(filled, 0x7F7F7F7F7F7F7F7FL)

      (below | del | Words.nonAscii(packed)) == 0L

    // Carries the look-ahead state for the next unconsumed line. Parsed once
    // by `fillHead`, then consulted by recursive-descent functions to decide
    // whether to continue at the current indent, descend, ascend, or stop.
    // Reused (mutated in place) across every line — single allocation per
    // parser instance.
    //
    // `startLine` is the 1-indexed source line number of this line. We store
    // the line number directly (not a byte position) because the streaming
    // parser uses narrow per-leaf holds: once a hold closes the cursor may
    // compact the buffer, so a byte offset recorded earlier can no longer
    // be used to compute a line number later. Line numbers are bumped
    // incrementally at every LF-consumption point (consumeLineEnding plus
    // the two raw LF advances in parseLiteralAtom).
    private[stratiform] final class LineHead extends caps.Mutable:
      var leadingSpaces: Int = 0
      var indentLevels:  Int = 0      // (leadingSpaces - margin) / 2 or -1
      var blank:         Boolean = false
      var eof:           Boolean = false
      var startLine:     Int = 1      // 1-indexed source line of this line
      // §5/§6.1: this line is a document separator — exactly two resolved-sigil
      // characters at column zero and nothing else. It ends the current document
      // (like EOF) and the next document begins on the following line. Recognised
      // only at the structural level, so it is computed only for non-blank,
      // non-EOF, zero-indent lines.
      var separator:     Boolean = false

  // Holds an exclusive cursor in a field, so the parser is itself a capability
  // (fresh per instance; one per thread via the pool).
  private[stratiform] final class Parser()
  extends caps.ExclusiveCapability, caps.Mutable, Cursor.Snapshot[Data, Byte]:
    import java.nio.charset.StandardCharsets
    import scala.language.unsafeNulls
    import denominative.*
    import Tel.Error.Reason

    import Parser.*

    // ── Local snapshot ────────────────────────────────────────────────────────
    // Mirrors YamlParser's pattern: a parser-local snapshot of the cursor's
    // buffer keeps `bytes`/`pos`/`bufEnd` as plain fields so the JIT can hold
    // them in registers across hot byte loops. Sync to the cursor before any
    // mark/slice/refill operation; resync after.
    //
    // `cursor` and `schema` are `var`s rather than constructor args because
    // the parser is cached per-thread and reset across calls. `reset()`
    // re-binds both before each `parse()` invocation.

    var schema: Optional[Tels] = Unset

    // Incrementally tracked 1-indexed source line number of the current
    // cursor position. Bumped at every LF-consumption point — `consumeLineEnding`
    // and the two raw `advance()` calls over LF in `parseLiteralAtom`. Stays
    // valid across hold boundaries (and therefore across buffer compaction)
    // because it doesn't depend on resident buffer cells. The cursor's own
    // `lineation` is left disabled on the hot path; we don't drive
    // `cursor.unsafeBumpLine` because column reconstruction is done from the
    // current buffer (always inside a hold containing the line's cells) by
    // `columnForCurrentBytePos`, which doesn't depend on the cursor's
    // `columnNo`.
    var lineNo: Int = 1

    // ── Parser state ──────────────────────────────────────────────────────────

    var margin: Int = 0
    var sigil:  Byte = '#'.toByte
    var crlfMode: Boolean = false
    var lineEndingsDetected: Boolean = false
    var lineEndings: Tel.LineEndings = Tel.LineEndings.Lf

    // Look-ahead record describing the next unconsumed line.
    var head: LineHead^ = new LineHead

    // Tracks state for the §9 CommentNotPreceded check.
    // `prevLineWasBoundary` is true iff the immediately-previous consumed line
    // was a blank, a comment, the prologue (directive / pragma), or we are
    // still at start-of-file — i.e. any line that may legitimately precede a
    // comment. `prevContentLeadingSpaces` records the leadingSpaces of the
    // most-recent content line (compound or tabulation), used to compare
    // against the indent at which a new comment appears.
    var prevLineWasBoundary: Boolean = true
    var prevContentLeadingSpaces: Int = -1

    // E102 detection: a "tel" / "tel …" line at indent 0 that isn't the first
    // non-blank line is a misplaced pragma. We set this flag whenever a
    // non-blank line (directive, pragma, comment, compound, tabulation) has
    // been consumed.
    var hasConsumedNonBlankLine: Boolean = false

    // Where the pragma's schema identification was written: the line, and the
    // 1-indexed column and length of the reference, of each layer selection
    // (the column above the low sixteen bits, which are the length) and of the
    // signature, a length of zero standing for none. Recorded by
    // `parsePragmaContent` for the checks that can only be made once the
    // pragma's children have been read (E127, E128).
    var pragmaStartLine:       Int = 0
    var pragmaReferenceColumn: Int = 0
    var pragmaReferenceLength: Int = 0
    var pragmaSignatureColumn: Int = 0
    var pragmaSignatureLength: Int = 0
    private val pragmaLayerSpans: Scroll[Int] = Scroll[Int]()

    // Parser surfaces an empty sentinel line when the input ends with LF
    // (so a file "code\n" parses as two lines: "code" and ""). The streaming
    // parser hits EOF after the LF, so the next consumeTrailingBlanksFor at
    // the innermost block needs to claim one extra blank. Set when the LF we
    // just consumed is the final byte of the document; consumed exactly once
    // by the first consumeTrailingBlanksFor that reaches EOF.
    var documentEndsWithLf: Boolean = false

    // Set when a source atom's last line was ended by the document's final line ending. That
    // line ending is the atom's own separator (§14), so no block claims it as a trailing blank
    // line; it is recorded on the `Document` so that writing the document reproduces it.
    var sourceTerminated: Boolean = false

    // ── Position tracking (set by `Parser.parseTracked`) ──────────────────────
    // When `tracking` is on, the parser appends one `Tel.positionStride`-int
    // record per compound — (line, column, keyword length, value column, value
    // length), in recursive-descent (pre-order) sequence — to `positionRecords`,
    // from which `Tel.buildIndex` folds the navigable `PositionIndex`. Off by
    // default, so the throughput-optimised parse path is untouched (no record is
    // written and no per-compound work is added).
    private[stratiform] var tracking: Boolean = false
    private[stratiform] val positionRecords: Scroll[Int] = Scroll[Int]()

    // Measuring a compound line's inline-atom run. Both parse paths want the
    // same answer — the AST path folds it into the `PositionIndex`, the direct
    // path stamps it straight onto a `Tel.Focus` — so it is computed once, in
    // the line scan they share (`parseCompoundLineRest`), rather than twice.
    //
    // `spanTracking` gates it: on under `parseTracked`, and on the direct path
    // under `parsing.trackPositions`. Off, the scan pays one never-taken branch
    // per atom and nothing else.
    //
    // `lineValueOrigin` is the 1-indexed column just past the keyword, set by
    // whichever side read the keyword; `lineValueColumn` is the first atom's
    // column (0 for a line with no inline atoms) and `lineValueLength` the run's
    // extent, both in characters.
    private[stratiform] var spanTracking:    Boolean = false
    private[stratiform] var lineValueOrigin: Int = 1
    private[stratiform] var lineValueColumn: Int = 0
    private[stratiform] var lineValueLength: Int = 0

    // The direct path reads entries in a stream, so `directEntry*` describe
    // whichever entry was stepped to most recently — a nested one clobbers its
    // parent's. Stamping a focus therefore needs to know *which* entry the
    // recorded value extent belongs to: `directEntrySeq` numbers the entries and
    // `directValueSeq` records the number current when the extent was measured.
    // When they differ, the block being focused read something deeper, and the
    // focus falls back to the keyword span captured before it ran.
    private[stratiform] var directEntrySeq: Int = 0
    private[stratiform] var directValueSeq: Int = -1

    // Ancestor stack of Struct types known for each open compound, used by
    // §19.5's schema-aware E107 recovery. The element at index `i` is the
    // schema struct corresponding to the compound at depth `i+1` (so the
    // document root at depth 0 is implicit and refers to `schema.document`).
    // `Unset` entries mark compounds whose schema position couldn't be
    // resolved (e.g. an unknown keyword) — both shallower and deeper
    // recovery treat that ancestor as schema-blind.
    val ancestors: Scroll[Optional[Tels.Struct]] = Scroll[Optional[Tels.Struct]]()

    // Reusable string builder for source-atom / literal-atom payloads.
    val sb: TextBuilder = TextBuilder(256)

    // Atom-bytes arena: one growing byte buffer per parser instance into which
    // every inline atom's UTF-8 bytes are written. Each `Tel.Atom.Inline`
    // stores `(arenaArray, offset, length)` referring to a slice of the
    // arena. When the arena's capacity is exhausted, the parser allocates a
    // fresh, larger backing array; previously committed atoms keep the old
    // arena array alive via their slice references. This replaces the prior
    // "one freshly-allocated exact-size byte[] per atom" scheme: a workload
    // with N atoms now performs O(log capacity) arena allocations instead of
    // N per-atom allocations.
    //
    // `inFlightStart` is the arena offset where the currently-open atom
    // started; -1 when no atom is open. On a mid-atom arena growth we carry
    // the in-flight cells (`atomArena(inFlightStart..arenaPos)`) into the
    // new array at offset 0 so the atom remains contiguous; the old array
    // (which still holds completed atoms) stays alive via their Inline
    // references.
    var atomArena0:    AnyRef = Universal.cast[AnyRef](new scala.Array[Byte](256))

    // An exclusive view of the arena: the untracked `AnyRef` field keeps the
    // mutable array's capture out of the parser's fields.
    private inline def atomArena: scala.Array[Byte]^ =
      Universal.cast[scala.Array[Byte]^](atomArena0)

    var arenaPos:      Int = 0
    var inFlightStart: Int = -1

    // The bytes of the source atom which is being read: its lines are copied here as they
    // are, and decoded together once the atom ends, where each used to be decoded by itself
    // and appended to a builder of text.
    private var sourceBytes: scala.Array[Byte]^ = new scala.Array[Byte](256)
    private var sourceLength: Int = 0

    // Room for `count` more bytes of the source atom.
    private update def reserveSource(count: Int): Unit =
      if sourceLength + count > sourceBytes.length then
        val grown = new scala.Array[Byte]((sourceBytes.length*2).max(sourceLength + count))
        System.arraycopy(sourceBytes, 0, grown, 0, sourceLength)
        sourceBytes = grown

    // `count` copies of `byte`, appended to the source atom.
    private update def padSource(byte: Byte, count: Int): Unit =
      if count > 0 then
        reserveSource(count)
        java.util.Arrays.fill(sourceBytes, sourceLength, sourceLength + count, byte)
        sourceLength += count

    // The bytes from `start` to the cursor, without the spaces they end with, appended to
    // the source atom.
    private update def appendSourceLine(using held: Cursor.Held)
      ( start: Cursor.Mark in held.type )
    :   Unit =

      syncTo()
      val end = cursor.mark

      cursor.slice(start, end): (storage, offset, length) =>
        val bytes = Universal.cast[scala.Array[Byte]](storage)
        var kept = length
        while kept > 0 && bytes(offset + kept - 1) == SP do kept -= 1

        if kept > 0 then
          reserveSource(kept)
          System.arraycopy(bytes, offset, sourceBytes, sourceLength, kept)
          sourceLength += kept

    // Direct-primary-atom capture: when `directPrimaryOnly` is set (by the
    // primitive readers), `commit()` consumes the first inline atom's bytes
    // straight into the mode-appropriate slot and allocates no `Tel.Atom.Inline`
    // at all. Numeric modes parse the value out of the arena bytes with no
    // `String` at all; only the `Text` mode materializes one. The value is
    // captured on commit (not deferred) because a later atom on the same line
    // may grow the arena and move the cells.
    private inline val PrimaryText = 0
    private inline val PrimaryLong = 1
    private inline val PrimaryBoolean = 2
    private inline val PrimaryInt = 3

    var directPrimaryOnly:    Boolean       = false
    var directPrimaryMode:    Int           = PrimaryText
    private[stratiform] var directPrimaryPresent: Boolean       = false
    var directPrimaryOk:      Boolean       = false
    private[stratiform] var directPrimaryText:    String | Null = null
    var directPrimaryLongVal: Long          = 0L
    var directPrimaryBoolVal: Boolean       = false

    // Parse `atomArena[off until off+len]` as a base-10 integer with exactly
    // `java.lang.Long.parseLong`'s acceptance (optional single leading `+`/`-`,
    // then ASCII digits, in `Long` range) — accumulating as a negative so
    // `Long.MinValue` is representable. Sets `directPrimaryLongVal` and returns
    // whether the slice parsed; on `false` the caller reproduces the AST path's
    // `Unset` for an unparseable number, so semantics match byte-for-byte.
    private update def parseArenaLong(off: Int, len: Int): Boolean =
      if len == 0 then false else
        var i = 0
        var negative = false
        val first = atomArena(off)

        if first == '-'.toByte then { negative = true; i = 1 }
        else if first == '+'.toByte then i = 1

        if i == len then false else
          var result = 0L
          val limit = if negative then Long.MinValue else -Long.MaxValue
          val multMin = limit / 10L
          var ok = true

          while ok && i < len do
            val digit = atomArena(off + i) - '0'.toByte

            if digit < 0 || digit > 9 || result < multMin then ok = false
            else
              result *= 10L
              if result < limit + digit then ok = false else { result -= digit; i += 1 }

          if ok then directPrimaryLongVal = if negative then result else -result
          ok

    private update def beginInFlightAtom(): Unit = inFlightStart = arenaPos

    private update def endInFlightAtom(): Int =
      val len = arenaPos - inFlightStart
      inFlightStart = -1
      len

    private inline def arenaInFlightOffset: Int = inFlightStart

    private update def ensureArenaSpace(n: Int): Unit =
      if arenaPos + n > atomArena.length then growArena(n)

    // Non-inline: keep the slow path out of the inline budget. Allocates a
    // fresh arena array sized to at least `arenaPos + n`, copies the
    // in-flight atom's cells (if any) into it starting at offset 0, and
    // resets `arenaPos` accordingly. Already-committed atoms continue to
    // reference the previous array.
    update def growArena(n: Int): Unit =
      val inFlightLen = if inFlightStart >= 0 then arenaPos - inFlightStart else 0
      val needed = inFlightLen + n
      var newCap = (atomArena.length * 2).max(256)
      while newCap < needed do newCap *= 2
      val newArena = new scala.Array[Byte](newCap)

      if inFlightLen > 0 then System.arraycopy(atomArena, inFlightStart, newArena, 0, inFlightLen)

      // The cast erases the fresh array's capture: it is confined to this parser.
      atomArena0 = Universal.cast[AnyRef](newArena)
      if inFlightStart >= 0 then inFlightStart = 0
      arenaPos = inFlightLen

    // An exclusive view for writes: the untracked field reads as read-only.
    private inline def arenaTarget: scala.Array[Byte]^ =
      Universal.cast[scala.Array[Byte]^](atomArena)

    private update def appendToArena(b: Byte): Unit =
      ensureArenaSpace(1)
      arenaTarget(arenaPos) = b
      arenaPos += 1

    private update def appendToArenaRange(src: scala.Array[Byte], off: Int, len: Int): Unit =
      ensureArenaSpace(len)
      System.arraycopy(src, off, atomArena, arenaPos, len)
      arenaPos += len

    // ── Honeycomb-style scratch buffers ───────────────────────────────────────
    // A single parser-lifetime array per child-collection type holds every
    // pending child across the whole recursive descent. Each
    // `parseBlock` / `parseCompoundLine` invocation snapshots the current
    // index at scope-entry; on scope-exit it computes `count = current - start`,
    // snapshots that range into a freshly allocated exact-size, frozen `Array`
    // (see `takeAtoms` and its siblings), and rewinds the index.
    // Empty scopes return `Array.empty` without any allocation.
    //
    // This replaces one `mutable.ArrayBuffer` (which itself allocates a backing
    // array, grows geometrically, and copies on growth) + one `Array.from`
    // call per scope with a single exact-size `Array.copyOfRange` allocation
    // per non-empty scope. For typical workloads (deep nesting, many siblings)
    // it eliminates several thousand allocations per parse.

    var scratchAtoms: scala.Array[Tel.Atom]^ = new scala.Array[Tel.Atom](16)
    var atomScratchIx:    Int = 0

    var scratchComments: scala.Array[Tel.Comment]^ = new scala.Array[Tel.Comment](8)
    var commentScratchIx: Int = 0

    var scratchCompounds: scala.Array[Tel.Compound]^ = new scala.Array[Tel.Compound](8)
    var compoundScratchIx: Int = 0

    var scratchBlocks: scala.Array[Tel.Block]^ = new scala.Array[Tel.Block](16)
    var blockScratchIx:   Int = 0

    private update def reserveAtom(): Unit =
      if atomScratchIx >= scratchAtoms.length then
        val grown = new scala.Array[Tel.Atom](scratchAtoms.length*2)
        System.arraycopy(scratchAtoms, 0, grown, 0, atomScratchIx)
        scratchAtoms = grown

    private update def reserveComment(): Unit =
      if commentScratchIx >= scratchComments.length then
        val grown = new scala.Array[Tel.Comment](scratchComments.length*2)
        System.arraycopy(scratchComments, 0, grown, 0, commentScratchIx)
        scratchComments = grown

    private update def reserveCompound(): Unit =
      if compoundScratchIx >= scratchCompounds.length then
        val grown = new scala.Array[Tel.Compound](scratchCompounds.length*2)
        System.arraycopy(scratchCompounds, 0, grown, 0, compoundScratchIx)
        scratchCompounds = grown

    private update def reserveBlock(): Unit =
      if blockScratchIx >= scratchBlocks.length then
        val grown = new scala.Array[Tel.Block](scratchBlocks.length*2)
        System.arraycopy(scratchBlocks, 0, grown, 0, blockScratchIx)
        scratchBlocks = grown

    // Exclusive views for writes: the untracked fields read as read-only.
    private inline def atomsTarget: scala.Array[Tel.Atom]^ =
      Universal.cast[scala.Array[Tel.Atom]^](scratchAtoms)

    private inline def commentsTarget: scala.Array[Tel.Comment]^ =
      Universal.cast[scala.Array[Tel.Comment]^](scratchComments)

    private inline def compoundsTarget: scala.Array[Tel.Compound]^ =
      Universal.cast[scala.Array[Tel.Compound]^](scratchCompounds)

    private inline def blocksTarget: scala.Array[Tel.Block]^ =
      Universal.cast[scala.Array[Tel.Block]^](scratchBlocks)

    private update def pushAtom(atom: Tel.Atom): Unit =
      reserveAtom()
      atomsTarget(atomScratchIx) = atom
      atomScratchIx += 1

    private update def pushComment(c: Tel.Comment): Unit =
      reserveComment()
      commentsTarget(commentScratchIx) = c
      commentScratchIx += 1

    private update def pushCompound(c: Tel.Compound): Unit =
      reserveCompound()
      compoundsTarget(compoundScratchIx) = c
      compoundScratchIx += 1

    private update def pushBlock(b: Tel.Block): Unit =
      reserveBlock()
      blocksTarget(blockScratchIx) = b
      blockScratchIx += 1

    // Extract `count` items ending at the current index, rewind, and return
    // them as a frozen array. Empty scopes return the shared empty array with
    // zero allocation.
    private update def takeAtoms(count: Int): Array[Tel.Atom]^{} =
      if count == 0 then Array.empty[Tel.Atom]
      else
        val result = new scala.Array[Tel.Atom](count)
        System.arraycopy(scratchAtoms, atomScratchIx - count, result, 0, count)
        atomScratchIx -= count
        Universal.cast[Array[Tel.Atom]^{}](result)

    private update def takeComments(count: Int): Array[Tel.Comment]^{} =
      if count == 0 then Array.empty[Tel.Comment]
      else
        val result = new scala.Array[Tel.Comment](count)
        System.arraycopy(scratchComments, commentScratchIx - count, result, 0, count)
        commentScratchIx -= count
        Universal.cast[Array[Tel.Comment]^{}](result)

    private update def takeCompounds(count: Int): Array[Tel.Compound]^{} =
      if count == 0 then Array.empty[Tel.Compound]
      else
        val result = new scala.Array[Tel.Compound](count)
        System.arraycopy(scratchCompounds, compoundScratchIx - count, result, 0, count)
        compoundScratchIx -= count
        Universal.cast[Array[Tel.Compound]^{}](result)

    private update def takeBlocks(count: Int): Array[Tel.Block]^{} =
      if count == 0 then EmptyBlocks
      else
        val result = new scala.Array[Tel.Block](count)
        System.arraycopy(scratchBlocks, blockScratchIx - count, result, 0, count)
        blockScratchIx -= count
        Universal.cast[Array[Tel.Block]^{}](result)

    // ── parseCompoundLine result channels ──────────────────────────────────────
    // parseCompoundLine deposits its keyword + remark into these single-slot
    // fields rather than returning a Tel.Compound. The atoms it reads remain
    // on the scratchAtoms stack; the caller (parseBlock) optionally pushes
    // an extra Source/Literal atom, then takes the entire atom run at once.
    // This eliminates the prior `parsed.copy(atoms = finalAtoms, children = ...)`
    // double-allocation: Tel.Compound is built exactly once with its final
    // atoms and children set.
    var compoundLineKeyword: Text = t""
    var compoundLineRemark:  Optional[Text] = Unset

    // ── Keyword interning cache ───────────────────────────────────────────────
    // 64-slot two-Long fingerprint cache. The byte-level variant: the first
    // four bytes pack into `low` and the next four into `high`. ASCII keywords
    // fingerprint injectively; multibyte UTF-8 keywords fingerprint by raw
    // cells (still injective for ≤8 cells).
    val keyCache:     scala.Array[String]^ = new scala.Array[String](64)
    val keyCacheLow:  scala.Array[Long]^   = new scala.Array[Long](64)
    val keyCacheHigh: scala.Array[Long]^   = new scala.Array[Long](64)

    // Lines are counted as line endings are consumed (`lineNo`), and columns reconstructed
    // from the line's bytes, so there is no lineation to reconcile before a refill.
    protected update def reconcile(): Unit = ()
    protected update def resynced(): Unit = ()

    // Ensure that at least `n` bytes are available from the current position
    // (or that we are at EOF). Pulls chunks from the cursor as needed. After
    // this returns, either `pos + n <= bufEnd` or we have hit EOF and no more
    // bytes will arrive. Used by the multi-byte look-ahead points (CR/LF
    // pairs, sigil + soft-space + content checks, pragma detection).
    //
    // The trick: mark, advance up to `n` steps to force successive refills,
    // then cue back. Inside the outer `hold` block, the mark prevents the
    // buffer from compacting past our current position, so the bytes we
    // need stay resident.
    update def ensureLookahead(n: Int): Unit =
      if pos + n <= bufEnd then ()
      else
        syncTo()

        // In a hold of its own: with none, a refill keeps nothing behind the position, and the
        // bytes the mark is at would be gone when the cursor is returned to it.
        cursor.hold:
          val mk = cursor.mark
          var steps = 0

          while steps < n && cursor.more do
            cursor.advance()
            steps += 1

          cursor.cue(mk)

        syncFrom()

    // Peek the byte one past the current position, refilling if necessary.
    // Returns -1 if there is no byte one past the current position.
    private update def peekNext(): Int =
      ensureLookahead(2)
      if pos + 1 < bufEnd then cells(pos + 1) & 0xff else -1

    // ── SWAR in-buffer scans ─────────────────────────────────────────────────
    // Each `scanUntilN` method advances the parser-local `pos` until either a
    // byte matching one of the targets is found, or `pos == bufEnd`. It does
    // NOT refill the cursor — callers wrap the call in a refill loop when
    // they need to scan across chunk boundaries.

    // Advance pos until cells(pos) == target1, or pos == bufEnd.
    private update def scanUntil1(target1: Byte, repl1: Long): Unit =
      while pos + 8 <= bufEnd do
        val v = Words.load(cells, pos)
        val mask = Words.matches(v, repl1)

        if mask != 0L then
          pos += (java.lang.Long.numberOfTrailingZeros(mask) >>> 3)
          return

        pos += 8

      while pos < bufEnd && cells(pos) != target1 do pos += 1

    // Advance pos until cells(pos) ∈ {target1, target2}, or pos == bufEnd.
    private update def scanUntil2(target1: Byte, target2: Byte, repl1: Long, repl2: Long): Unit =
      while pos + 8 <= bufEnd do
        val v = Words.load(cells, pos)
        val combined = Words.matches(v, repl1) | Words.matches(v, repl2)

        if combined != 0L then
          pos += (java.lang.Long.numberOfTrailingZeros(combined) >>> 3)
          return

        pos += 8

      while pos < bufEnd && cells(pos) != target1 && cells(pos) != target2 do pos += 1

    // Advance pos over the content of an atom in which a single space is content: until a
    // line ending, a space which another space follows, or a space which is the last byte of
    // the buffer, where what follows it is not yet known; or to bufEnd. Seven bytes per
    // step, of the eight which are loaded: the spaces of a word are found exactly
    // (`Words.matches` is exact only in its first lane), so that two which are adjacent can be
    // told from two which are not, and a word's last lane is the next word's first, so that a
    // space there is seen beside its neighbour.
    private update def scanSpacedRun(): Unit =
      var stops = 0L

      while pos + 8 <= bufEnd && {
        val word = Words.load(cells, pos)
        val other = word ^ Parser.SpRepl

        val spaces =
          ~((((other & 0x7F7F7F7F7F7F7F7FL) + 0x7F7F7F7F7F7F7F7FL) | other)) & Words.HighBits

        stops =
          (spaces & (spaces >>> 8)) | Words.matches(word, Parser.LfRepl) |
            Words.matches(word, Parser.CrRepl)

        stops == 0L
      }
      do pos += 7

      if stops != 0L then pos += Words.first(stops)
      else
        // Within eight bytes of the end of the buffer, a byte at a time.
        var scanning = true

        while scanning && pos < bufEnd do
          val byte = cells(pos)

          if byte == LF || byte == CR then scanning = false
          else if byte == SP && (pos + 1 == bufEnd || cells(pos + 1) == SP) then scanning = false
          else pos += 1

    // Advance pos until cells(pos) ∈ {a, b, c}, or pos == bufEnd.
    private update def scanUntil3
      ( a: Byte, b: Byte, c: Byte,
        rA: Long, rB: Long, rC: Long )
    :   Unit =

      while pos + 8 <= bufEnd do
        val v = Words.load(cells, pos)

        val combined =
          Words.matches(v, rA) | Words.matches(v, rB) | Words.matches(v, rC)

        if combined != 0L then
          pos += (java.lang.Long.numberOfTrailingZeros(combined) >>> 3)
          return

        pos += 8

      while pos < bufEnd && cells(pos) != a && cells(pos) != b && cells(pos) != c do pos += 1

    // Advance pos until cells(pos) ∈ {a, b, c, d}, or pos == bufEnd.
    private update def scanUntil4
      ( a: Byte, b: Byte, c: Byte, d: Byte,
        rA: Long, rB: Long, rC: Long, rD: Long )
    :   Unit =

      while pos + 8 <= bufEnd do
        val v = Words.load(cells, pos)

        val combined =
          Words.matches(v, rA) | Words.matches(v, rB) | Words.matches(v, rC) | Words.matches(v, rD)

        if combined != 0L then
          pos += (java.lang.Long.numberOfTrailingZeros(combined) >>> 3)
          return

        pos += 8

      while pos < bufEnd && cells(pos) != a && cells(pos) != b && cells(pos) != c && cells(pos) != d
      do pos += 1

    // ── Errors ────────────────────────────────────────────────────────────────

    // Whether a byte continues a UTF-8 sequence rather than starting a character. Positions on a
    // line are code-point offsets (§16.1), so a count of them skips these bytes.
    private inline def continues(byte: Byte): Boolean = (byte & 0xC0) == 0x80

    // Compute the column corresponding to the current cursor position
    // (1-indexed; 1 = first character of line, in code points). Walks the
    // *current* buffer backwards looking for the most-recent LF. Because errors
    // are always raised while a hold is active around the line being parsed, the
    // line's starting LF (or start-of-stream) is always inside the resident
    // region of the buffer.
    private update def columnForCurrentBytePos(): Int =
      var i = pos - 1
      var col = 1

      while i >= 0 && cells(i) != LF do
        if !continues(cells(i)) then col += 1
        i -= 1

      col

    // Every error carries a `Span` covering the offending text: `length` is the
    // extent, in characters, of the token being read. Sites that know the token
    // they rejected (a keyword, a pragma phrase, a hard-space run, a literal's
    // delimiter, an indent) pass it; the rest fall back to the single character
    // at the reported column.
    private update def errorHere(reason: Reason, length: Int = 1)
    :   (Tactic[Tel.Error]^) ?->{this} Nothing =

      val column = columnForCurrentBytePos()
      abort(Tel.Error(reason, Tel.Error.spanAt(lineNo, column, length)))

    // Direct line-number variant: callers pass the 1-indexed source line of
    // the offending location and its column.
    private update def errorAt(reason: Reason, line: Int, column: Int, length: Int = 1)
    :   (Tactic[Tel.Error]^) ?->{this} Nothing =

      abort(Tel.Error(reason, Tel.Error.spanAt(line, column, length)))

    // Recoverable-error variants of `errorHere`/`errorAt`. They `raise` the error
    // (rather than `abort`) and continue with `continuation`, which realises the
    // §19.5 `recoveryOf(reason)` strategy. Under the default `Tactic.Throw` `raise`
    // throws, so parsing stays fail-fast and identical to `errorHere`/`errorAt`;
    // under a `validate`-installed `Tactic.Track` the error accrues and parsing
    // continues, so a document with several recoverable defects reports them all.
    // The continuation MUST advance the cursor past the offending input (or the
    // surrounding flow must), otherwise an enclosing scan loop would not progress.
    private update inline def recoverHere[T](reason: Reason, length: Int = 1)
      ( continuation: ->{caps.any, this} T )
      ( using Tactic[Tel.Error]^ )
    :   T =

      raise(Tel.Error(reason, Tel.Error.spanAt(lineNo, columnForCurrentBytePos(), length)))
      continuation

    private update inline def recoverAt[T](reason: Reason, line: Int, column: Int, length: Int = 1)
      ( continuation: ->{caps.any, this} T )
      ( using Tactic[Tel.Error]^ )
    :   T =

      raise(Tel.Error(reason, Tel.Error.spanAt(line, column, length)))
      continuation

    // ── Mark / hold plumbing ──────────────────────────────────────────────────
    //
    // The streaming parser uses narrow per-leaf holds: every method that takes
    // a `cursor.mark` (or that calls down to one — `peekNext`, `ensureLookahead`,
    // `consumeLineEnding`, `sliceText`, etc.) wraps its mark-using scope in
    // `inHold`. Outside any hold, the cursor is free to compact away consumed
    // bytes when a refill needs space; that's exactly the streaming property
    // we want. State carried between holds is restricted to plain primitives
    // — `head.*`, `lineNo`, `prevLineWasBoundary`, accumulated `sb` content —
    // never byte offsets into a particular buffer.
    //
    // `inHold` nests safely: an inner `inHold` does not change `holdStart`,
    // it just executes inside the outer hold's protection. `inHold` gives its
    // body the hold's token, which the mark helpers below take: a mark is
    // branded with the token it was made under (`Cursor.Mark in held.type`),
    // so it can be read only where that same hold is in scope (#2679).
    private update inline def inHold[T](inline body: Cursor.Held ?->{caps.any, this} T): T =
      syncTo()

      cursor.hold:
        try
          syncFrom()
          body
        finally syncTo()

    private update def beginMark()(using held: Cursor.Held): Cursor.Mark in held.type =
      syncTo()
      cursor.mark

    // Materialise the byte range between `start` and the current position as
    // a UTF-8 `String`. The only allocation point in the keyword / atom path.
    // Non-inline: the cursor.slice lambda's path-dependent `addressable.Storage`
    // resolves once here against `this.cursor`.
    private update def sliceText(using held: Cursor.Held)(start: Cursor.Mark in held.type)
    :   String =

      syncTo()
      val endMk = cursor.mark

      cursor.slice(start, endMk): (storage, off, len) =>
        val arr = Universal.cast[scala.Array[Byte]](storage)
        if len <= 0 then "" else new String(arr, off, len, StandardCharsets.UTF_8)

    // Rewind to a held mark — the bail of a speculative fast scan (the
    // `directEntrySubstance` idiom).
    private update def rewindTo(using held: Cursor.Held)(mark: Cursor.Mark in held.type): Unit =
      syncTo()
      cursor.cue(mark)
      syncFrom()

    // ── Reset (per-thread reuse) ──────────────────────────────────────────────
    //
    // Re-initialise the parser for a new parse. Called by the cached factory
    // in `object Parser` before each `parse()` invocation. Every mutable
    // field that survives across parses is reset here; reusable arrays
    // (scratch buffers, ancestors, sb) are cleared in place so we don't pay
    // their allocation again. The atom arena is REPLACED with a fresh array
    // because previously-parsed Inlines reference the old one — we cannot
    // overwrite their cells. The keyword-fingerprint cache is preserved
    // across resets so frequent keywords stay interned.
    private[stratiform] update def reset(c: Cursor[Data, {}]^, s: Optional[Tels]): Unit =
      cursor0 = Universal.cast[AnyRef](c)
      schema = s
      cells  = Universal.cast[scala.Array[Byte]](null)
      pos    = 0
      bufEnd = 0
      lineNo = 1
      tracking = false
      spanTracking = false
      positionRecords.clear()
      lineValueOrigin = 1
      lineValueColumn = 0
      lineValueLength = 0
      directEntrySeq = 0
      directValueSeq = -1
      directEntryKeywordLen = 0
      margin = 0
      sigil  = '#'.toByte
      crlfMode = false
      lineEndingsDetected = false
      lineEndings = Tel.LineEndings.Lf
      head.leadingSpaces = 0
      head.indentLevels  = 0
      head.blank = false
      head.eof   = false
      head.startLine = 1
      head.separator = false
      prevLineWasBoundary = true
      prevContentLeadingSpaces = -1
      hasConsumedNonBlankLine = false
      documentEndsWithLf = false
      sourceTerminated = false
      ancestors.clear()
      sb.clear()
      // Fresh arena: previous parse's Inlines hold the old array via their
      // (arena, off, len) backing reference, so it stays alive as long as
      // those Inlines are referenced.
      atomArena0    = Universal.cast[AnyRef](new scala.Array[Byte](256))
      arenaPos      = 0
      inFlightStart = -1
      // Null out the scratch arrays so they don't pin references from the
      // previous parse. Cheap (one pass over what are typically small arrays);
      // worth it to let GC collect the previous Document's transient nodes
      // promptly while the parser sits in the ThreadLocal between calls.
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchAtoms), null)
      atomScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchComments), null)
      commentScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchCompounds), null)
      compoundScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchBlocks), null)
      blockScratchIx = 0
      compoundLineKeyword = t""
      compoundLineRemark  = Unset

    // Soft reset between documents in a stream (§6.1). Re-initialises only
    // per-document state; preserves the live cursor position, the continuous
    // `lineNo` counter, and the whole-source line-ending mode (§4). The BOM is
    // significant only at the true start of the source, so it is not re-checked.
    // A fresh `atomArena` is allocated per document because each parsed
    // document's `Inline` atoms keep their own arena alive.
    private[stratiform] update def resetForNextDocument(): Unit =
      margin = 0
      sigil  = '#'.toByte
      head.leadingSpaces = 0
      head.indentLevels  = 0
      head.blank = false
      head.eof   = false
      head.startLine = lineNo
      head.separator = false
      prevLineWasBoundary = true
      prevContentLeadingSpaces = -1
      hasConsumedNonBlankLine = false
      documentEndsWithLf = false
      sourceTerminated = false
      ancestors.clear()
      sb.clear()
      atomArena0    = Universal.cast[AnyRef](new scala.Array[Byte](256))
      arenaPos      = 0
      inFlightStart = -1
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchAtoms), null)
      atomScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchComments), null)
      commentScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchCompounds), null)
      compoundScratchIx = 0
      java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef]](scratchBlocks), null)
      blockScratchIx = 0
      compoundLineKeyword = t""
      compoundLineRemark  = Unset

    // ── Top-level parse ───────────────────────────────────────────────────────

    // Single-document parse (§6.1): reads exactly one document and stops at the
    // first document separator. Any content after the separator is left
    // unconsumed and need not be valid TEL.
    update def parse(): (Tactic[Tel.Error]^) ?->{this} Tel.Document =
      syncFrom()
      checkBom()
      parseOneDocument()

    // Parse one document from the current cursor position, stopping at the first
    // document separator or at end of input. The caller has already synced from
    // the cursor and (for the first document only) checked the BOM. On return,
    // `head` is parked either on a separator (`head.separator`) or at EOF.
    private update def parseOneDocument(): (Tactic[Tel.Error]^) ?->{this} Tel.Document =
      // An inline schema (§8.4) stands in for an absent invocation schema, for
      // this document alone.
      val invocation = schema
      val directive = parseInterpreterDirective()
      val pragma = parsePrologue(directive.present)
      val children = parseChildren(parentIndent = -1)
      schema = invocation

      // Defence in depth: parseChildren(-1) must consume everything up to EOF
      // or a document separator. If a future change lets every level decline
      // the current line (as blank-then-deeper once did — issue #1834), report
      // the unclaimed line rather than silently truncating the document: one
      // raise, then skip to the end so accrual mode still terminates.
      if !head.eof && !head.separator then
        recoverAt(Reason.OverIndentation, head.startLine, 1, head.leadingSpaces.max(1)):
          while !head.eof && !head.separator do skipRestOfLine()

      // §6.1: the continuation begins on the line after the separator the
      // head is parked on; at EOF there is none.
      val continuation: Optional[Int] = if head.separator then head.startLine + 1 else Unset

      Tel.Document(directive, pragma, lineEndings, margin, children, continuation, sourceTerminated)

    // Skip the remainder of the head's line (scanning past any refills) and
    // park the head on the next line. Only used to recover from a line which
    // is omitted (an over-indented line, or one that no level claimed), so it
    // stays off every hot path.
    private update def skipRestOfLine(): (Tactic[Tel.Error]^) ?->{this} Unit =
      while
        scanUntil2(LF, CR, Parser.LfRepl, Parser.CrRepl)
        pos == bufEnd && more
      do ()

      inHold(consumeLineEnding())
      fillHead()

    // ── Document streams (§6.1) ────────────────────────────────────────────────

    // Streaming parse: yield each document of the source in order, parsed
    // independently. Eager — all documents are parsed (and any Tel.Error raised)
    // before returning. A separator followed only by blank lines or nothing
    // yields no trailing empty document; two consecutive separators yield one
    // empty document between them.
    update def parseAllDocuments(): (Tactic[Tel.Error]^) ?->{this} List[Tel.Document] =
      syncFrom()
      checkBom()
      val buffer: Buffer[Tel.Document]^ = Buffer()
      var first = true
      var continue = true

      while continue do
        if !first then resetForNextDocument()
        first = false
        val doc = parseOneDocument()
        val terminatedBySeparator = head.separator
        if terminatedBySeparator then consumeSeparatorLine()
        // A document terminated by a separator is always emitted (even when
        // empty — the empty document between two separators). A document
        // terminated by EOF is dropped if empty: this is the trailing
        // separator-then-blanks case, and the entirely-blank source.
        if terminatedBySeparator || !documentIsEmpty(doc) then buffer.add(doc)
        if !terminatedBySeparator then continue = false

      Sequence.freeze(buffer).to[List]

    // Lazy streaming parse: documents are parsed on demand as the returned
    // `Chain` is forced. Mirrors turbulence's deferred `Streamable` readers,
    // which likewise capture the error capability in the lazy tail; the consumer
    // must drive the stream within the `raises Tel.Error` handler's scope. Uses a
    // dedicated parser instance (never the shared per-thread cache) so the
    // parser state survives across element demands.
    private update def documentStream(first: Boolean)
    :   (tactic: Tactic[Tel.Error]^) ?->{this} Chain[Tel.Document]^{this, tactic} =

      if first then
        syncFrom()
        checkBom()
      else
        resetForNextDocument()

      val doc = parseOneDocument()

      if head.separator then
        consumeSeparatorLine()
        doc #:: documentStream(first = false)
      else if documentIsEmpty(doc) then
        Chain.empty
      else
        Chain(doc)

    // One step of a multi-document parse, as `documentStream` takes them: the next document,
    // if there is one, and whether another may follow it.
    private[stratiform] update def stepDocument(first: Boolean)
    :   (Tactic[Tel.Error]^) ?->{this} (Optional[Tel.Document], Boolean) =

      if first then
        syncFrom()
        checkBom()
      else
        resetForNextDocument()

      val doc = parseOneDocument()

      if head.separator then
        consumeSeparatorLine()
        (doc, true)
      else if documentIsEmpty(doc) then
        (Unset, false)
      else
        (doc, false)

    // A document with no prologue and no children: the empty document yielded
    // between two separators, or the absence of any document at the end of a
    // stream.
    private update def documentIsEmpty(doc: Tel.Document): Boolean =
      doc.children.nil && doc.interpreterDirective.absent && doc.pragma.absent

    // `head` is parked on a separator (the cursor sits on its first sigil).
    // Consume both sigil bytes and the terminating line-ending so the next
    // document begins on the following line. At true EOF the separator has no
    // line-ending and `consumeLineEnding` is a no-op.
    private update def consumeSeparatorLine(): (Tactic[Tel.Error]^) ?->{this} Unit = inHold:
      ensureLookahead(2)
      advance()  // first sigil
      advance()  // second sigil
      consumeLineEnding()
      prevLineWasBoundary = true

    // ── BOM ──────────────────────────────────────────────────────────────────

    private update def checkBom(): (Tactic[Tel.Error]^) ?->{this} Unit =
      if more && peek == BOM0 then
        // §19.5 SkipBom: drop the byte-order mark and parse from the next byte.
        recoverHere(Reason.BomPresent):
          advance()
          if more && peek == BOM1 then advance()
          if more && peek == BOM2 then advance()

    // ── Line endings ─────────────────────────────────────────────────────────

    // Detect line-endings mode from the first LF seen. CR before LF → CRLF
    // mode. After detection, every subsequent byte is checked against the
    // mode: in LF mode a CR is E121; in CRLF mode a lone LF (not preceded by
    // CR) is E121. The detection is `lazy` — driven by `consumeLfFromHere`,
    // which is the only place we consume an LF.
    private update def detectLineEndingMode(crBefore: Boolean): Unit =
      if !lineEndingsDetected then
        lineEndingsDetected = true
        crlfMode = crBefore
        lineEndings = if crBefore then Tel.LineEndings.Crlf else Tel.LineEndings.Lf

    // ── Prologue ─────────────────────────────────────────────────────────────

    // Reads "#!..." line if present. The directive payload excludes the
    // "#!" prefix and the terminating LF.
    private update def parseInterpreterDirective()
    :   (Tactic[Tel.Error]^) ?->{this} Optional[Text] =

      inHold:
        // We can peek the first two bytes without consuming.
        if !more then Unset
        else if peek != '#'.toByte then Unset
        else
          val second = peekNext()

          if second != '!'.toInt then Unset
          else
            // Consume "#!"
            advance()
            advance()
            val mk = beginMark()
            // Read until LF or CR
            while more && peek != LF && peek != CR do advance()
            val payload = sliceText(mk)
            consumeLineEnding()
            prevLineWasBoundary = true
            hasConsumedNonBlankLine = true
            payload.tt

    // What follows the interpreter directive in a document's prologue: the
    // pragma with its children, and the determination of the margin (§9).
    // `directive` is whether the document began with an interpreter directive,
    // after which the margin is zero. Leaves `head` parked on the first line of
    // the document's content (or at EOF).
    private update def parsePrologue(directive: Boolean)
    :   (Tactic[Tel.Error]^) ?->{this} Optional[Tel.Pragma] =

      val line = parsePragma(directive)
      fillHead()  // park head at the next line
      val pragma = line.let(parsePragmaBody(_))

      // The first non-blank line of a document with neither a directive nor a
      // pragma sets the margin. Otherwise the margin is already decided, and the
      // blank lines before the first content line are consumed so that
      // parseChildren can dispatch on a real content line.
      if !directive && pragma.absent then determineMargin()
      else while head.blank && !head.eof do fillHead()

      pragma

    // Reads the lines beneath the pragma line as the body of the compound it
    // defines (§8): its children, which are the schema body of an inline schema
    // (§8.4) when a compound is among them, and no part of the document's
    // content. `head` is parked on the line after the pragma line, and is left
    // on the first line that is not the pragma's.
    //
    // The children cannot wait for the schema they define, so they are read
    // under the pragma's sigil, or the default, and without a schema: an odd
    // indent among them takes the schema-independent E107 recovery.
    private update def parsePragmaBody(pragma: Tel.Pragma)
    :   (Tactic[Tel.Error]^) ?->{this} Tel.Pragma =

      val invocation = schema
      schema = Unset

      // E126: every parameter of the pragma is an inline atom. §19.5 DiscardAtom:
      // the source or literal atom is consumed as §14 or §15 would consume it, and
      // contributes nothing. The offending text is the atom's whole first line.
      if !head.eof && !head.blank &&
        (head.leadingSpaces == margin + 4 || head.leadingSpaces == margin + 6)
      then
        recoverAt(Reason.PragmaAtom, head.startLine, 1, head.leadingSpaces + headLineLength()):
          parseSourceOrLiteralAtomIfPresent(margin)
          sourceTerminated = false

      // Blank lines may come between the pragma line and its children (§9). They
      // are counted here rather than probed for, so that the line which ends
      // them is examined, and any defect of its indentation reported, once. Those
      // before a child are kept as a leading blank-only block, as `parseChildren`
      // keeps the blank lines which open any child block.
      var blanks = 0

      while head.blank && !head.eof do
        blanks += 1
        fillHead()

      val children =
        if head.eof || head.separator || head.indentLevels < 1 then EmptyBlocks
        else if blanks == 0 then parseChildren(0)
        else
          val rest = parseChildren(0)

          // Blank lines after a line omitted from the head of the children open
          // them too (§17): the two runs are the one leading block.
          val more = rest(0.z).lay(0): block =>
            if block.comments.nil && block.tabulation.absent && block.compounds.nil
            then block.trailingBlankLines
            else 0

          val opening = Tel.Block(takeComments(0), Unset, takeCompounds(0), blanks + more)
          Array.concat(Array(opening), if more == 0 then rest else rest.after(0.z))

      schema = invocation

      if children.nil then pragma else
        val parent = pragma.copy(children = children)
        parent.body.let(adoptInlineSchema(parent, _))
        parent

    // The pragma has an inline schema (§8.4), whose schema document is `body`.
    // Makes the checks which need it, and puts it to use for the content that
    // follows: its sigil, unless the pragma gives one (§8.3), and the schema
    // itself for schema-aware recovery, unless an invocation schema was given.
    // A body which is not a valid schema leaves the document with no document
    // schema; its own E2xx and E3xx errors are not parsing errors, and are for
    // whoever interprets the body (`SchemaResolver.inlineSchema`) to report.
    private update def adoptInlineSchema(pragma: Tel.Pragma, body: Tel)
    :   (Tactic[Tel.Error]^) ?->{this} Unit =

      // E127: the schema is present, so the pragma may neither refer to one nor
      // select layers. §19.5 UseInlineSchema: they are recorded, and ignored.
      if pragmaReferenceLength > 0 then
        recoverAt
          ( Reason.IdentifiedInlineSchema,
            pragmaStartLine,
            pragmaReferenceColumn,
            pragmaReferenceLength )
          ( () )

      val spans: Array[Int]^{} = pragmaLayerSpans.freeze

      spans.extent.each: index =>
        val span = spans(index)
        recoverAt(Reason.IdentifiedInlineSchema, pragmaStartLine, span >>> 16, span & 0xFFFF)(())

      safely(SchemaResolver.inlineSchema(body)).let: resolved =>
        // E128: a carried signature must be the composed signature of the schema
        // body, byte for byte. §19.5 UseInlineSchema: the schema which is present
        // is the document schema, whatever the signature says.
        pragma.signature.let: carried =>
          val agrees =
            safely(Base256.decodeStrict(carried)).lay(false): claimed =>
              SchemaResolver.bytesEqual(claimed, resolved.signature)

          if !agrees then
            recoverAt
              ( Reason.InlineSignatureMismatch,
                pragmaStartLine,
                pragmaSignatureColumn,
                pragmaSignatureLength )
              ( () )

        if pragma.sigil.absent then resolved.schema.sigil.let: declared =>
          sigil = declared.toByte

          // The parked line was classified under the sigil of the schema body.
          if !head.eof && !head.blank
          then head.separator = head.leadingSpaces == 0 && headLineIsSeparator()

        if schema.absent then schema = resolved.schema

    // The length in characters of the rest of the line `head` is parked on,
    // from its first content byte. Does not consume.
    private update def headLineLength(): (Tactic[Tel.Error]^) ?->{this} Int = inHold:
      val mark = beginMark()
      while more && peek != LF && peek != CR do advance()
      val length = sliceText(mark).length
      rewindTo(mark)
      length

    // Reads a pragma line ("tel ..." or "tel") if present as the first
    // non-blank line. Marks before consuming any blanks; if the first
    // non-blank line is NOT a pragma, cues back so the cursor remains at
    // the original position and the caller can run determineMargin from
    // scratch. The mark must survive the blank-line scan, so the entire
    // body runs inside one hold.
    //
    // The pragma line is an ordinary line at indent 0 (§8). Being the first
    // non-blank line it sets the margin (§9), unless the document began with an
    // interpreter directive (`directive`): the margin is then zero, and leading
    // spaces on the pragma line are an indentation defect of the usual kind.
    private update def parsePragma(directive: Boolean)
    :   (Tactic[Tel.Error]^) ?->{this} Optional[Tel.Pragma] =

      inHold:
        // `pragmaStartAbs` is the absolute byte position of the start of the
        // first non-blank line, used to check the 4096-byte pragma cap (§3.5)
        // against absolute stream position rather than the (possibly compacted)
        // buffer-relative `pos`. Computed via cursor.position after syncTo so it
        // remains correct once we narrow holds elsewhere in the parser.
        val mk = beginMark()
        val savedBoundary = prevLineWasBoundary
        val savedLineNo = lineNo

        // Skip blank lines (consuming them; we may cue back).
        var foundPragma: Optional[Tel.Pragma] = Unset
        var done = false

        while !done do
          val spaceCount = countLeadingSpaces()

          if !more then done = true
          else if peek == LF || peek == CR then
            consumeLineEnding()
          else
            // First non-blank line. Is it a pragma?
            if startsWithPragma() then
              val pragmaLine = lineNo

              if !directive then margin = spaceCount
              else if spaceCount > 0 then
                // §19.5 ShallowerIndent / SkipOverIndented: the pragma is read at
                // indent 0 all the same. The offending text is its indent run.
                val reason =
                  if spaceCount%2 == 1 then Reason.OddIndentation else Reason.OverIndentation

                recoverAt(reason, pragmaLine, 1, spaceCount)(())

              syncTo()
              val pragmaStartAbs = cursor.position.n0 - spaceCount

              // §19.5 AllowOversize: record the cap breach but keep parsing the pragma.
              if pragmaStartAbs >= 4096 then recoverAt(Reason.PragmaTooLong, pragmaLine, 1)(())

              val pragmaMk = beginMark()
              while more && peek != LF && peek != CR do advance()
              val payload = sliceText(pragmaMk)
              syncTo()
              val pragmaEndAbs = cursor.position.n0

              // The whole pragma line is the offending text, and it has now been read.
              if pragmaEndAbs > 4096
              then recoverAt(Reason.PragmaTooLong, pragmaLine, spaceCount + 1, payload.length)(())

              consumeLineEnding()
              prevLineWasBoundary = true
              hasConsumedNonBlankLine = true
              foundPragma = Optional(parsePragmaContent(payload, pragmaLine, spaceCount))

            done = true

        if foundPragma.present then foundPragma
        else
          // Not a pragma — cue back to before any blanks were consumed.
          syncTo()
          cursor.cue(mk)
          syncFrom()
          prevLineWasBoundary = savedBoundary
          lineNo = savedLineNo
          Unset

    // Count leading spaces at the current position (does not consume the LF /
    // content byte). Stops at LF, CR, EOF, or any non-space byte. Does NOT
    // advance lineation across LF — caller must handle that.
    private update def countLeadingSpaces(): Int =
      var count = 0

      // A word at a time while the window allows: indent runs are short, so
      // one load usually decides.
      while pos + 8 <= bufEnd && {
        // The lanes which are not a space, exactly. `Words.matches` is exact only in its
        // lowest flagged lane, so inverting it would let a lane just above a run of spaces
        // pass for one when its byte is a space plus one — `!` — and `    ! a` would be
        // indented by six. Here no borrow crosses a lane: each lane's low seven bits are
        // added to 0x7F, which carries into its own high bit if any of them is set.
        val other = Words.load(cells, pos) ^ Parser.SpRepl

        val nonSpace =
          (((other & 0x7F7F7F7F7F7F7F7FL) + 0x7F7F7F7F7F7F7F7FL) | other) & Words.HighBits

        if nonSpace == 0L then
          pos += 8
          count += 8
          true
        else
          val run = java.lang.Long.numberOfTrailingZeros(nonSpace) >> 3
          pos += run
          count += run
          false
      }
      do ()

      while more && peek == SP do
        advance()
        count += 1

      count

    // Consume one line-ending sequence (LF or CR LF). Validates that bare CR
    // (in LF mode) and bare LF (in CRLF mode) raise E121. Sets
    // `documentEndsWithLf` when the LF we just consumed is the final byte of
    // the document — used by consumeTrailingBlanksFor to count the virtual
    // empty trailing line that Parser surfaces when its lines array ends
    // with a sentinel empty entry.
    private update def consumeLineEnding()(using Tactic[Tel.Error]): Unit =
      if !more then ()
      else if peek == LF then
        // §19.5 CollapseLineEndings: accept the inconsistent ending and carry on.
        if !lineEndingsDetected then detectLineEndingMode(crBefore = false)
        else if crlfMode then recoverHere(Reason.BadLineEnding)(())

        advance()
        lineNo += 1
        if !more then documentEndsWithLf = true
      else if peek == CR then
        val next = peekNext()

        // A bare CR (not followed by LF) cannot be consumed coherently, so it stays
        // fatal; an LF-mode CR LF is recoverable (CollapseLineEndings).
        if next != LF.toInt then errorHere(Reason.BadLineEnding)
        else
          if !lineEndingsDetected then detectLineEndingMode(crBefore = true)
          else if !crlfMode then recoverHere(Reason.BadLineEnding)(())

          advance()  // CR
          advance()  // LF
          lineNo += 1
          if !more then documentEndsWithLf = true
      else
        // not at a line ending — caller error
        ()

    // True iff the cursor is at the start of a pragma line (already past any
    // leading spaces, on the first content byte). A pragma is "tel" followed
    // by EOL or " ". Requires four bytes of look-ahead, or three bytes at EOF.
    private update def startsWithPragma(): Boolean =
      ensureLookahead(4)
      if pos + 2 < bufEnd &&
        cells(pos) == 't'.toByte && cells(pos + 1) == 'e'.toByte &&
        cells(pos + 2) == 'l'.toByte
      then
        if pos + 3 < bufEnd
        then cells(pos + 3) == SP || cells(pos + 3) == LF || cells(pos + 3) == CR
        else true  // exactly "tel" at EOF
      else
        false

    // `content` is the pragma line without its `indent` leading spaces, which
    // the columns of everything reported against it are measured past.
    private update def parsePragmaContent(content: String, line: Int, indent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Tel.Pragma =

      pragmaStartLine = line
      pragmaReferenceLength = 0
      pragmaSignatureLength = 0
      pragmaLayerSpans.clear()

      val (phraseList, offsetList) = splitPragmaPhrases(content, line, indent)

      // The classification scan below walks the phrases and their offsets together, by
      // position, inside the loop that also drives the stage machine, and re-reads the
      // head phrase for the §19.5 check. A single stdlib view of each list keeps those
      // reads O(1) — indexing the linked form at every step would be quadratic — and
      // keeps the head read's out-of-range behaviour exactly as the spec text assumes.
      val parts = phraseList.stdlib
      val offsets = offsetList.stdlib

      // §19.5 RestartFromPragma: a non-`tel` head is recorded but parsing continues.
      if parts.head != "tel"
      then recoverAt(Reason.PragmaNotFirst, line, indent + offsets.head + 1, parts.head.length)(())

      val version =
        if parts.size >= 2 then parseVersion(parts(1), line, indent + offsets(1) + 1) else (1, 0)

      // §8: phrases after the version are classified by form — layer
      // selection, schema reference, schema signature, sigil — then
      // checked against the positional order (reference, layers,
      // signature, sigil). The BASE-256 alphabet contains no `+`, `/`,
      // `:` or `.`, so classification is unambiguous. A phrase matching
      // no form is E121; an order or multiplicity violation is E122;
      // either drops only the offending phrase and parsing continues.
      var reference: Optional[Tel.Pragma.Reference] = Unset
      val layerBuffer: Buffer[Text]^ = Buffer()
      var signatureText: Optional[Text] = Unset
      var pragmaSigil: Optional[Char] = Unset
      var firstLayerColumn = 0
      var firstLayerLength = 0

      // 0 start · 1 reference seen · 2 in layer selections · 3 signature
      // seen · 4 sigil seen.
      var stage = 0

      def kebab(t: String): Boolean =
        t.nonEmpty && t.charAt(0).isLower &&
          t.forall { ch => ch.isLower || ch.isDigit || ch == '-' } &&
          !t.endsWith("-") && !t.contains("--")

      var index = 2

      // §19.3: a formless phrase (E121) and an order or multiplicity
      // violation (E122) are each reported once per pragma, however many
      // phrases offend — as the reference does — though at the first
      // offending phrase rather than over the whole line.
      var badReported       = false
      var misplacedReported = false

      def bad(column: Int, length: Int): Unit =
        if !badReported then
          badReported = true
          recoverAt(Reason.BadPragmaPhrase, line, column, length)(())

      def misplaced(column: Int, length: Int): Unit =
        if !misplacedReported then
          misplacedReported = true
          recoverAt(Reason.MisplacedPragmaPhrase, line, column, length)(())

      while index < parts.size do
        val s = parts(index)
        val column = indent + offsets(index) + 1
        val isFinal = index == parts.size - 1

        if s.startsWith("+") then
          // Layer selection: `+` followed by a declared layer's
          // kebab-case name. A bare `+` matches no form (E121).
          if !kebab(s.substring(1).nn)
          then bad(column, s.length)
          else if stage > 2
          then misplaced(column, s.length)
          else
            if layerBuffer.size == 0 then
              firstLayerColumn = column
              firstLayerLength = s.length

            layerBuffer.add(s.substring(1).nn.tt)
            pragmaLayerSpans.append((column << 16 | s.length.min(0xFFFF)))
            stage = 2

        else if s.indexOf('/') >= 0 then
          // Schema reference: any `/`-carrying phrase is of the
          // reference family; one that fails the reference grammar —
          // including the deleted URL form — matches no form (E121).
          Tel.Pragma.Reference.parse(s.tt) match
            case parsed: Tel.Pragma.Reference =>
              if stage >= 1
              then misplaced(column, s.length)
              else
                reference = parsed
                pragmaReferenceColumn = column
                pragmaReferenceLength = s.length
                stage = 1

            case _ =>
              bad(column, s.length)

        else if (s.length == 33 || s.length >= 37 && (s.length - 37) % 2 == 0) &&
          s.forall(Base256.valid(_)) then
          // Schema signature: a valid BASE-256 palimpsest of one
          // component (33 characters) or `37 + 2·(n − 2)` for n ≥ 2.
          // Decodability is checked at resolution, not at parse time.
          if stage >= 3
          then misplaced(column, s.length)
          else
            signatureText = s.tt
            pragmaSignatureColumn = column
            pragmaSignatureLength = s.length
            stage = 3

        else if s.length == 1 then
          val c = s.charAt(0)
          // §6 sigil validity: not a letter or digit, and not one of the
          // eight parenthetical symbols. (`+` never reaches here: it is
          // classified as a layer selection above.)
          // §19.5 UseDefaultSigil: an invalid sigil is dropped, keeping the default.
          // The sigil form is a *final* single character; a non-final one
          // matches no form (E121), whatever the character.
          if !isFinal then bad(column, 1)
          else if c.isLetterOrDigit || "()[]{}<>".indexOf(c.toInt) >= 0
          then recoverAt(Reason.BadSigil, line, column, 1)(())
          else
            sigil = c.toByte
            pragmaSigil = c
            stage = 4

        else
          bad(column, s.length)

        index += 1

      // §8.1: layer selections without a reference are permitted only
      // alongside a signature, as decomposition hints for library lookup.
      if layerBuffer.size > 0 && reference.absent && signatureText.absent then
        recoverAt(Reason.MisplacedPragmaPhrase, line, firstLayerColumn, firstLayerLength):
          layerBuffer.clear()
          pragmaLayerSpans.clear()

      Tel.Pragma
        ( version, reference, Sequence.freeze(layerBuffer).to[List], signatureText, pragmaSigil )

    // `column` is the 1-indexed column of the version phrase within the pragma
    // line, so a malformed version is spanned at the phrase itself.
    private update def parseVersion(s: String, line: Int, column: Int)
    :   (Tactic[Tel.Error]^) ?->{this} (Int, Int) =

      // §19.5 IgnoreVersion: a malformed version falls back to the latest version
      // known here, 1.0, so the rest of the document is still parsed (and its
      // defects accrued).
      val dot = s.indexOf('.')

      if dot <= 0 || dot == s.length - 1
      then recoverAt(Reason.BadVersion, line, column, s.length)((1, 0))
      else
        // An unparseable part reads as -1, which the range check below rejects.
        val major = Numerals.int(s.substring(0, dot).nn.tt)(-1)
        val minor = Numerals.int(s.substring(dot + 1).nn.tt)(-1)

        if major < 0 || minor < 0
        then recoverAt(Reason.BadVersion, line, column, s.length)((1, 0))
        else (major, minor)

    // Splits a pragma line into its phrases, pairing each with its 0-based
    // character offset within the line so that an error in one phrase — a bad
    // version, sigil or schema identifier — is spanned at that phrase rather
    // than at the start of the line.
    //
    // Every phrase boundary on the pragma line is one soft space (§8), so the
    // phrases are what splitting the line at each space gives. A longer run of
    // spaces is E125, and §19.5 CollapseHardSpace reads it as one separator;
    // like every ordinary line, the pragma line has no trailing spaces (E108,
    // StripTrailing). `line` and `indent` locate `content` in the source.
    private update def splitPragmaPhrases(content: String, line: Int, indent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} (List[String], List[Int]) =

      val parts: Buffer[String]^ = Buffer()
      val offsets: Buffer[Int]^ = Buffer()
      val text = content.replaceAll(" +$", "")
      val trailing = content.length - text.length

      if trailing > 0
      then recoverAt(Reason.TrailingSpaces, line, indent + text.length + 1, trailing)(())

      // A run of `n` spaces splits into `n - 1` empty pieces, which `run` counts
      // until the phrase that ends the run.
      var offset = 0
      var run = 0

      text.split(" ", -1).foreach: piece =>
        if piece.isEmpty then run += 1 else
          if run > 0
          then recoverAt(Reason.PragmaHardSpace, line, indent + offset - run, run + 1)(())

          run = 0
          parts.add(piece)
          offsets.add(offset)

        offset += piece.length + 1

      (Sequence.freeze(parts).to[List], Sequence.freeze(offsets).to[List])

    // ── Margin determination ─────────────────────────────────────────────────

    // Sets `margin` to the leadingSpaces of the first non-blank content line.
    // The caller's outer fillHead has already parked head at the first line;
    // we walk through blanks if needed.
    private update def determineMargin(): (Tactic[Tel.Error]^) ?->{this} Unit =
      while head.blank && !head.eof do fillHead()

      if !head.eof then
        margin = head.leadingSpaces
        head.indentLevels = 0  // by definition of margin

    // ── §19.5 schema-aware E107 recovery ─────────────────────────────────────

    // Peek the keyword of the line that head is currently parked at (i.e. read
    // it without advancing past the line). Uses mark + cue to restore the
    // cursor's byte position, lineation, and the parser's local snapshot.
    private update def peekKeyword(): (Tactic[Tel.Error]^) ?->{this} Text =
      cursor.hold:
        val outerMark = beginMark()
        val kw = readKeyword()
        syncTo()
        cursor.cue(outerMark)
        syncFrom()
        kw

    // Resolve `t` to a Struct, optionally following one Reference indirection.
    // Returns Unset for Scalars, Flag, Select etc.
    private update def resolveTypeToStruct(t: Tels.Type, s: Tels): Optional[Tels.Struct] =
      t match
        case struct: Tels.Struct => struct

        case Tels.Reference(name) =>
          s.records.seek(_.name == name).let: rec => Tels.Struct(rec.members, rec.validators)

        case _ => Unset

    // Resolve `keyword` against `parent`'s direct Field / SelectRef members.
    // Returns the Struct type if the keyword names a child whose resolved
    // type is a Struct, or Unset otherwise.
    private update def resolveKeywordStruct(parent: Tels.Struct, keyword: Text, s: Tels)
    :   (Tactic[Tel.Error]^) ?->{this} Optional[Tels.Struct] =

      var found: Optional[Tels.Type] = Unset
      var i = 0

      while i < parent.members.length && found.absent do
        parent.members.readUnchecked(i) match
          case f: Tels.Field =>
            if f.keyword == keyword then found = f.fieldType

          case sr: Tels.SelectRef =>
            s.selects.seek(_.name == sr.reference).let: selectDef =>
              selectDef.variants.seek(_.keyword == keyword).let: variant =>
                found = variant.variantType

          case _: Tels.Exclude => ()

        i += 1

      found.let(resolveTypeToStruct(_, s))

    // Does `parent` admit `keyword` in its direct Field / SelectRef set?
    private update def keywordAdmissible(parent: Tels.Struct, keyword: Text, s: Tels): Boolean =
      var i = 0
      var hit = false

      while !hit && i < parent.members.length do
        parent.members.readUnchecked(i) match
          case f: Tels.Field =>
            if f.keyword == keyword then hit = true

          case sr: Tels.SelectRef =>
            s.selects.seek(_.name == sr.reference).let: selectDef =>
              if selectDef.variants.exists(_.keyword == keyword) then hit = true

          case _: Tels.Exclude => ()

        i += 1

      hit

    // Push a child compound's resolved struct onto the ancestor stack. No-op
    // (records Unset for depth bookkeeping) without a schema.
    private update def pushAncestor(keyword: Text): (Tactic[Tel.Error]^) ?->{this} Unit =
      schema.let: s =>
        val parent: Optional[Tels.Struct] =
          if ancestors.isEmpty then s.document else ancestors(ancestors.length - 1)

        val resolved: Optional[Tels.Struct] =
          parent.let(resolveKeywordStruct(_, keyword, s))

        ancestors.append(resolved)

      .or:
        ancestors.append(Unset)

    private update def popAncestor(): Unit =
      if !ancestors.isEmpty then ancestors.retract(1)

    // §19.5 odd-indent recovery. Without a schema, raise E107. With a schema,
    // compute admissibility at both candidate depths via the current ancestor
    // stack and pick deeper if and only if shallower is invalid AND deeper is
    // valid; tie-break favours shallower.
    private update def recoverOddIndent(spaces: Int, line: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Int =

      val rel = spaces - margin

      schema.let: s =>
        val shallower = rel / 2
        val deeper    = shallower + 1
        val keyword   = peekKeyword()

        val shallowerParent: Optional[Tels.Struct] =
          if shallower == 0 then s.document
          else if shallower - 1 < ancestors.length then ancestors(shallower - 1)
          else Unset

        val deeperParent: Optional[Tels.Struct] =
          if shallower < ancestors.length then ancestors(shallower) else Unset

        val shallowerValid = shallowerParent.let(keywordAdmissible(_, keyword, s)).or(false)
        val deeperValid = deeperParent.let(keywordAdmissible(_, keyword, s)).or(false)

        if !shallowerValid && deeperValid then deeper else shallower

      . or:
        // §19.5 ShallowerIndent: round an odd indent down to the nearer level. The
        // leading spaces are already consumed, so returning a level cannot stall.
        // The offending text is the line's indent run.
        recoverAt(Reason.OddIndentation, line, 1, spaces)(rel / 2)

    // ── Line-head fill ───────────────────────────────────────────────────────

    // Consume the next line's leading spaces and parks at the first content
    // byte (or LF/EOF for a blank line). Updates `head` in place. Always
    // advances past EOF cleanly: head.eof = true, head.blank = true.
    //
    // The 1-indexed line number is read from the incrementally-maintained
    // `lineNo` counter (bumped at every LF-consumption point), so the success
    // path pays no per-line lineation cost. Runs inside its own hold so the
    // intermediate `consumeLineEnding` (which calls `peekNext` → `ensureLookahead`,
    // a mark-using lookahead) and `recoverOddIndent` (which calls `peekKeyword`,
    // also mark-using) execute inside an active `cursor.hold` scope.
    private update def fillHead()(using Tactic[Tel.Error]): Unit = inHold:
      head.startLine = lineNo
      head.separator = false

      val spaces = countLeadingSpaces()
      head.leadingSpaces = spaces

      if !more then
        head.eof = true
        head.blank = true
        head.indentLevels = -1
      else if peek == LF || peek == CR then
        head.blank = true
        head.eof = false
        head.indentLevels = -1
        consumeLineEnding()
        // The line we just consumed was blank — it acts as a boundary for
        // E109.
        prevLineWasBoundary = true
      else
        head.blank = false
        head.eof = false
        // A document separator is recognised only at column zero (§5). The
        // resolved sigil is already in `sigil` (the pragma, if any, was parsed
        // before any body fillHead). When the line is a separator we leave the
        // cursor parked on its first sigil; the multi-document driver consumes
        // the separator line, and the body-parsing loops treat it like EOF.
        head.separator = spaces == 0 && headLineIsSeparator()
        val rel = spaces - margin

        head.indentLevels =
          // §19.5 AdjustMargin: a line indented less than the margin sits at level 0.
          // The indent run itself is the offending text (at least one character, so
          // an unindented line under a positive margin still has a visible span).
          if rel < 0 then recoverAt(Reason.LessThanMargin, head.startLine, 1, spaces.max(1))(0)
          else if rel % 2 == 0 then rel / 2
          else recoverOddIndent(spaces, head.startLine)

    // True iff the cursor is parked on the first byte of a document separator:
    // exactly two `sigil` bytes followed immediately by a line-ending or EOF —
    // no third character and (given the zero-indent precondition) no leading or
    // trailing spaces. Does not consume.
    private update def headLineIsSeparator(): Boolean =
      ensureLookahead(3)
      pos + 1 < bufEnd &&
        cells(pos) == sigil && cells(pos + 1) == sigil &&
        (pos + 2 >= bufEnd || cells(pos + 2) == LF || cells(pos + 2) == CR)

    // ── parseChildren ────────────────────────────────────────────────────────

    private update def parseChildren(parentIndent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Array[Tel.Block]^{} =

      val expected = parentIndent + 1

      val start = blockScratchIx

      // A line more indented than `expected` is misplaced. Under fail-fast the
      // first such line raises (unchanged); under a `validate` boundary we record
      // it and recover by omitting it (§19.5 SkipOverIndented): the line is no
      // part of the presentation model, and each line after it is placed against
      // the most recent compound line that was not omitted, which is the one
      // this loop is the children of. The cursor advances every iteration, so
      // the parser keeps going to EOF and accrues every defect (e.g. for LSP
      // diagnostics) without ever stalling.
      var continue = true

      while continue do
        // §9: blank lines have no structural effect, so a blank run whose next
        // content line still sits at this level or deeper belongs here. (A
        // deeper line is over-indentation, recovered below at this level — the
        // level that owns it.) Without the claim, the blank head's sentinel
        // indent would decline every loop and silently end the document with
        // the remainder unparsed and unvalidated (issue #1834).
        //
        // §17: before the first block of a compound's children the run is a
        // block of its own, with nothing but its count, which is what lets a
        // blank line that *opens* a child block (§9, §13) round-trip
        // byte-for-byte. A blank-only block arises nowhere else: a later run,
        // which only the omission of a line can leave here, is counted by the
        // block before it, and the document's children never begin with one.
        if head.blank && !head.eof then
          val blanks = claimLeadingBlanksFor(expected)

          if blanks > 0 then
            if blockScratchIx > start then
              val last = scratchBlocks(blockScratchIx - 1)
              val count = last.trailingBlankLines + blanks

              blocksTarget(blockScratchIx - 1) =
                Tel.Block(last.comments, last.tabulation, last.compounds, count)
            else if expected > 0 then
              pushBlock(Tel.Block(takeComments(0), Unset, takeCompounds(0), blanks))

        if head.eof || head.separator || head.indentLevels < expected then continue = false
        else if head.indentLevels > expected then
          val indent = head.leadingSpaces

          // §13: relations are computed against the previous *compound* line,
          // which comments are not, so a line under a comments-only block, or
          // under the blank lines which open the children, is plain
          // over-indentation (E111); E112 is reserved for a line indented below
          // a tabulated row.
          val reason =
            if blockScratchIx == start then Reason.OverIndentation else
              val last = scratchBlocks(blockScratchIx - 1)

              if last.tabulation.absent then Reason.OverIndentation
              else if last.compounds.nil then Reason.RowWrongIndent
              else Reason.ChildOfNonCompound

          recoverAt(reason, head.startLine, 1, indent.max(1)):
            // The omitted line is still a non-blank line of the source, which a
            // comment may not directly follow at the same or a lesser indent.
            prevContentLeadingSpaces = indent
            prevLineWasBoundary = false
            hasConsumedNonBlankLine = true
            skipRestOfLine()

            // §17: the blank lines after it, and the end of the source, end the
            // block before it as they would have had the line not been there.
            // With no such block of this level they are left to the enclosing one.
            if blockScratchIx > start then
              val last = scratchBlocks(blockScratchIx - 1)

              if !(last.comments.nil && last.tabulation.absent && last.compounds.nil) then
                val count = last.trailingBlankLines + consumeTrailingBlanksFor(expected)

                blocksTarget(blockScratchIx - 1) =
                  Tel.Block(last.comments, last.tabulation, last.compounds, count)
        else
          parseBlock(expected)  // pushes one block onto scratchBlocks; consumes ≥1 line

      takeBlocks(blockScratchIx - start)

    // ── parseBlock ───────────────────────────────────────────────────────────

    // Parses one block at the given indent: leading comments, optional
    // tabulation header, a run of compounds (each possibly with source /
    // literal / children attached), then trailing blank lines (those that
    // semantically belong to this block). Pushes the resulting Tel.Block
    // onto the parser's `scratchBlocks` stack; the caller (parseChildren)
    // takes a contiguous range when its loop completes.
    private update def parseBlock(indent: Int): (Tactic[Tel.Error]^) ?->{this} Unit =
      val commentStart  = commentScratchIx
      val compoundStart = compoundScratchIx

      // Leading comments at this indent.
      while !head.eof && !head.separator && !head.blank && head.indentLevels == indent &&
        isCommentBody()
      do
        // §9 E109 check — fires only if the immediately preceding line was a
        // content line (compound / tabulation) at indent ≥ this comment's.
        // §19.5 AttachComment: record the misplacement but attach the comment.
        if !prevLineWasBoundary && prevContentLeadingSpaces >= 0 &&
          prevContentLeadingSpaces >= margin + indent * 2
        then recoverAt(Reason.CommentNotPreceded, head.startLine, head.leadingSpaces + 1, 1)(())

        val text = parseCommentLine()
        pushComment(Tel.Comment(text))
        prevLineWasBoundary = true
        hasConsumedNonBlankLine = true
        fillHead()

      val hasComments = commentScratchIx > commentStart

      // Interior blanks: if we have comments and the next line is blank, look
      // ahead to see whether the blanks separate the comments from a compound
      // group at the same indent. If so, consume them as interior whitespace.
      if hasComments && !head.eof && head.blank then
        skipInteriorBlanksIfFollowedByContentAtIndent(indent)

      // Optional tabulation header.
      val tabulation: Optional[Tel.Tabulation] =
        if !head.eof && !head.separator && !head.blank && head.indentLevels == indent &&
          isTabulationBody()
        then
          val ls = head.leadingSpaces
          val tab = parseTabulationLine()
          prevContentLeadingSpaces = ls
          prevLineWasBoundary = false
          hasConsumedNonBlankLine = true
          fillHead()
          Optional(tab)
        else
          Unset

      // Hoisted from the row loop below: the header is fixed for the whole
      // compound run, so the Optional is resolved once here and each row tests
      // a bare reference (flow typing narrows it past the null check).
      val tabulationHeader: Tel.Tabulation | Null = tabulation match
        case tabulation: Tel.Tabulation => tabulation
        case _                          => null

      // Compound loop.
      var keepLoop = true

      while keepLoop && !head.eof && !head.separator && !head.blank && head.indentLevels == indent
      do
        if tabulationHeader != null && isCommentBody() then
          // §16.2: a comment cannot appear inside a tabulated block (E109),
          // since the blank line it would need would end the block. §19.5
          // AttachComment: it joins this block's comments and the rows go on.
          recoverAt(Reason.CommentNotPreceded, head.startLine, head.leadingSpaces + 1, 1)(())
          pushComment(Tel.Comment(parseCommentLine()))
          prevLineWasBoundary = true
          hasConsumedNonBlankLine = true
          fillHead()
        else if isCommentBody() || isTabulationBody() then
          keepLoop = false
        else
          val compoundLeadingSpaces = head.leadingSpaces
          val compoundLine = head.startLine
          // §16.2: validate tabulated rows BEFORE parseCompoundLine consumes
          // the row's cells. validateTabulatedRowInline uses mark + cue so the
          // cursor remains parked at the row start for parseCompoundLine.
          if tabulationHeader != null then
            validateTabulatedRowInline(compoundLeadingSpaces, tabulationHeader, compoundLine)

          // parseCompoundLine pushes the compound's inline atoms onto
          // scratchAtoms and deposits keyword + remark into the parser's
          // compoundLine* fields. The atoms stay on the stack so we can
          // append an optional source/literal extra atom alongside them
          // and take the entire run at once into the final Tel.Compound,
          // skipping the previous `parsed.copy(...)` double-allocation.
          val atomsStart = atomScratchIx
          parseCompoundLine(compoundLine)
          val compoundKeyword = compoundLineKeyword
          val compoundRemark  = compoundLineRemark

          // Record this compound's position *before* descending, so the record
          // stream is pre-order (parent before children) — the order
          // `Tel.buildIndex` folds against the AST. Columns are 1-indexed at the
          // keyword's first character (just past the leading spaces).
          //
          // The value extent covers the compound's inline atoms — the text a
          // decode error is about — and was measured by the line scan just now,
          // in `parseCompoundLineRest`, which the direct path shares. Reading it
          // here rather than recomputing it is what keeps the two paths from
          // drifting apart about where a value is.
          if tracking then
            positionRecords.append(compoundLine)
            positionRecords.append(compoundLeadingSpaces + 1)
            positionRecords.append(compoundKeyword.length)
            positionRecords.append(lineValueColumn)
            positionRecords.append(lineValueLength)

          prevContentLeadingSpaces = compoundLeadingSpaces
          prevLineWasBoundary = false
          // §19.5 recovery needs this compound's keyword on the ancestor
          // stack BEFORE fillHead reads the next line — odd-indent recovery
          // there consults the ancestors. No-schema mode skips push/pop
          // entirely so the hot path is unaffected.
          val pushed = schema.present
          if pushed then pushAncestor(compoundKeyword)

          try
            fillHead()

            val extraAtom: Optional[Tel.Atom] =
              if tabulation.absent then parseSourceOrLiteralAtomIfPresent(compoundLeadingSpaces)
              else Unset

            extraAtom.let(pushAtom(_))

            val children =
              if extraAtom.absent && tabulation.absent then parseChildren(indent) else EmptyBlocks

            val atoms = takeAtoms(atomScratchIx - atomsStart)
            pushCompound(Tel.Compound(compoundKeyword, atoms, compoundRemark, children))
          finally if pushed then popAncestor()

      val trailingBlankLines = consumeTrailingBlanksFor(indent)

      val comments  = takeComments(commentScratchIx - commentStart)
      val compounds = takeCompounds(compoundScratchIx - compoundStart)
      pushBlock(Tel.Block(comments, tabulation, compounds, trailingBlankLines))

    // After the comment-group, consume blank lines if the next non-blank line
    // is a content (not comment) line at the same `indent`. Otherwise leave
    // the blanks for the enclosing block. Uses mark+cue. The hold spans the
    // entire probe so the mark survives every nested fillHead.
    private update def skipInteriorBlanksIfFollowedByContentAtIndent(indent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Unit =

      inHold:
        val mk = beginMark()

        val savedHeadSnapshot = (head.leadingSpaces, head.indentLevels, head.blank,
                                 head.eof, head.startLine)

        val savedBoundary = prevLineWasBoundary
        val savedLineNo = lineNo
        while !head.eof && head.blank do fillHead()
        val keep =
          !head.eof && !head.separator && head.indentLevels == indent && !isCommentBody()
        if !keep then
          // Rewind.
          syncTo()
          cursor.cue(mk)
          syncFrom()
          head.leadingSpaces = savedHeadSnapshot._1
          head.indentLevels  = savedHeadSnapshot._2
          head.blank         = savedHeadSnapshot._3
          head.eof           = savedHeadSnapshot._4
          head.startLine     = savedHeadSnapshot._5
          prevLineWasBoundary = savedBoundary
          lineNo = savedLineNo
          // Re-park: skip leading spaces of the line we just rewound to.
          var i = 0

          while i < savedHeadSnapshot._1 && more && peek == SP do
            advance()
            i += 1

    // ── Trailing blanks ──────────────────────────────────────────────────────

    // Rewind to the first of a run of blank lines which has been scanned past: the cursor to
    // `mark`, and the head to the `snapshot` of that first blank line (its leading spaces,
    // indent levels, blankness, end-of-input and start line).
    private update def rewindToBlank(using held: Cursor.Held)
      ( mark:     Cursor.Mark in held.type,
        snapshot: (Int, Int, Boolean, Boolean, Int),
        boundary: Boolean,
        line:     Int )
    :   Unit =

      syncTo()
      cursor.cue(mark)
      syncFrom()
      head.leadingSpaces = snapshot._1
      head.indentLevels  = snapshot._2
      head.blank         = snapshot._3
      head.eof           = snapshot._4
      head.startLine     = snapshot._5
      prevLineWasBoundary = boundary
      lineNo = line
      var i = 0

      while i < snapshot._1 && more && peek == SP do
        advance()
        i += 1

    // Consume blank lines that "belong" to the current block at `indent`. A
    // blank line belongs if the next non-blank line (if any) matches `indent`
    // or EOF.
    private update def consumeTrailingBlanksFor(indent: Int): (Tactic[Tel.Error]^) ?->{this} Int =
      if head.eof then
        // The first parseBlock to reach EOF after a document that ended with
        // LF claims the virtual sentinel trailing line that Parser emits.
        // Cleared so outer parseBlock invocations don't double-count.
        if documentEndsWithLf then
          documentEndsWithLf = false
          1
        else
          0
      else if !head.blank then
        0
      else
        inHold:
          val mk = beginMark()

          val firstBlankSnapshot = (head.leadingSpaces, head.indentLevels, head.blank,
                                    head.eof, head.startLine)

          val savedBoundary = prevLineWasBoundary
          val savedLineNo = lineNo
          var count = 0

          while !head.eof && head.blank do
            count += 1
            fillHead()

          val keep =
            head.eof || head.indentLevels == indent

          if keep then
            // A run of blank lines which reaches the end of a document that ended with a line
            // ending also claims the final, virtual line, as the EOF case above does.
            if head.eof && documentEndsWithLf then
              documentEndsWithLf = false
              count + 1
            else
              count
          else
            rewindToBlank(mk, firstBlankSnapshot, savedBoundary, savedLineNo)
            0

    // Claim a run of blank lines that precedes further content belonging to the
    // child level `expected` (§9: blank lines have no structural effect). The
    // caller guarantees the head is parked on a blank, non-EOF line. Unlike
    // consumeTrailingBlanksFor, a *deeper* following line also commits the
    // claim: parseChildren then recovers the over-indentation at this level,
    // which is the level that owns it. EOF and separators decline, leaving the
    // run to consumeTrailingBlanksFor's EOF/documentEndsWithLf accounting.
    private update def claimLeadingBlanksFor(expected: Int): (Tactic[Tel.Error]^) ?->{this} Int =
      inHold:
        val mk = beginMark()

        val firstBlankSnapshot = (head.leadingSpaces, head.indentLevels, head.blank,
                                  head.eof, head.startLine)

        val savedBoundary = prevLineWasBoundary
        val savedLineNo = lineNo
        var count = 0

        while !head.eof && head.blank do
          count += 1
          fillHead()

        val keep = !head.eof && !head.separator && head.indentLevels >= expected

        if keep then count
        else
          // Rewind to the first blank.
          syncTo()
          cursor.cue(mk)
          syncFrom()
          head.leadingSpaces = firstBlankSnapshot._1
          head.indentLevels  = firstBlankSnapshot._2
          head.blank         = firstBlankSnapshot._3
          head.eof           = firstBlankSnapshot._4
          head.startLine     = firstBlankSnapshot._5
          prevLineWasBoundary = savedBoundary
          lineNo = savedLineNo
          var i = 0

          while i < firstBlankSnapshot._1 && more && peek == SP do
            advance()
            i += 1

          0

    // ── Predicates over the parked head ──────────────────────────────────────

    // True iff the parked head's first content byte is the sigil and the
    // line is a comment (sigil-only or sigil + soft space + text), as opposed
    // to a tabulation line or `#song`-style keyword.
    private update def isCommentBody(): (Tactic[Tel.Error]^) ?->{this} Boolean = inHold:
      if !more || peek != sigil then false
      else
        // Peek the rest of the line to decide between comment and tabulation.
        // A comment line has at most one space after the sigil; tabulation
        // lines have a hard space (2+) somewhere with another sigil.
        // Strategy: look one byte after the sigil.
        val nextByte = peekNext()

        if nextByte < 0 then true  // sigil at EOF — bare comment
        else if nextByte == LF.toInt || nextByte == CR.toInt then true
        else if nextByte != SP.toInt then false  // `#song` — not a comment
        else
          // sigil + space + ... — could be comment or tabulation. Look ahead
          // to detect tabulation marker pattern. For now use mark+cue.
          !lineHasTabulationMarker()

    // Returns true iff the parked head's line, when read forward from current
    // position, contains a 2-space-or-more run followed by sigil somewhere
    // before the next LF. Uses mark+cue.
    private update def lineHasTabulationMarker(): (Tactic[Tel.Error]^) ?->{this} Boolean = inHold:
      val mk = beginMark()
      var found = false
      var done = false

      while !done do
        if !more then done = true
        else
          val b = peek

          if b == LF || b == CR then done = true
          else if b == SP then
            // Count run.
            var run = 0
            while more && peek == SP do { advance(); run += 1 }

            if run >= 2 && more && peek == sigil then
              found = true
              done = true
          else
            advance()

      // Rewind.
      syncTo()
      cursor.cue(mk)
      syncFrom()
      found

    private update def isTabulationBody(): (Tactic[Tel.Error]^) ?->{this} Boolean = inHold:
      if !more || peek != sigil then false else lineHasTabulationMarker()

    // ── Comment parsing ──────────────────────────────────────────────────────

    // Cursor is at the sigil. Returns the comment text, advancing past LF.
    private update def parseCommentLine(): (Tactic[Tel.Error]^) ?->{this} Text = inHold:
      // Consume the sigil.
      advance()

      if !more || peek == LF || peek == CR then
        consumeLineEnding()
        t""
      else if peek == SP then
        // Skip the introducer space.
        advance()
        val mk = beginMark()
        while more && peek != LF && peek != CR do advance()
        val payload = sliceText(mk)
        consumeLineEnding()
        payload.tt
      else
        // `#song` — but we already classified this as a comment, so this
        // shouldn't happen. Treat as bare-content.
        val mk = beginMark()
        while more && peek != LF && peek != CR do advance()
        val payload = sliceText(mk)
        consumeLineEnding()
        payload.tt

    // ── Tabulation line parsing ──────────────────────────────────────────────

    // Cursor is at the sigil. Reads marker offsets + headings, advances past
    // LF.
    private update def parseTabulationLine()
    :   (Tactic[Tel.Error]^) ?->{this} Tel.Tabulation =

      inHold:
        val lineStartCol = head.leadingSpaces  // first marker offset (column 0 = sigil)
        val markers = scala.collection.mutable.ArrayBuffer.empty[Int]
        val headings = scala.collection.mutable.ArrayBuffer.empty[Text]

        markers += lineStartCol  // first marker at first non-space position

        // Consume the first sigil.
        advance()

        // Repeating: heading text until next marker (hard-space + sigil) or
        // end of line.
        var lineCol = lineStartCol + 1  // column index just past the sigil
        var done = false
        while !done do
          // After a marker, an optional soft space introduces the heading.
          // §16 / E120: non-space immediately after marker is malformed; >1
          // leading space is malformed (unless empty heading).
          if !more || peek == LF || peek == CR then
            headings += t""
            done = true
          else if peek != SP then
            errorAt(Reason.BadTabulationHeading, head.startLine, lineCol + 1)
          else
            // peek == SP
            // Check if the next byte is also a space — if so, heading is empty
            // or malformed.
            val nextB = peekNext()
            if nextB == SP.toInt then
              // Two spaces after marker: empty heading? Look further.
              // Consume the two spaces; check if next is a sigil (start of next
              // column) or content (malformed).
              advance(); lineCol += 1  // first space
              advance(); lineCol += 1  // second space
              // §16.1: the hard-space run before the next marker may be any
              // length, so an empty heading may be followed by many spaces.
              while more && peek == SP do { advance(); lineCol += 1 }
              if more && peek == sigil then
                // Empty heading; new marker.
                markers += lineCol
                advance(); lineCol += 1
                headings += t""
                // continue outer loop for next column
              else if !more || peek == LF || peek == CR then
                // Empty heading at line end.
                headings += t""
                done = true
              else
                // E120: more spaces or non-sigil content after empty.
                errorAt(Reason.BadTabulationHeading, head.startLine, lineCol + 1)
            else
              // One soft space — heading text follows.
              advance(); lineCol += 1
              val mk = beginMark()
              var headingEnd = -1
              var stop = false

              while !stop do
                if !more || peek == LF || peek == CR then
                  headingEnd = lineCol
                  stop = true
                else if peek == sigil then
                  errorAt(Reason.BadTabulationHeading, head.startLine, lineCol + 1)
                else if peek == SP then
                  // Hard space check: two spaces in a row?
                  val nb = peekNext()

                  if nb == SP.toInt then
                    headingEnd = lineCol
                    stop = true
                  else
                    advance(); lineCol += 1
                else
                  // A heading's character is one position, however many bytes encode it.
                  if !continues(peek) then lineCol += 1
                  advance()

              headings += sliceText(mk).tt
              // Now we're either at LF/CR/EOF or at a hard-space run before a
              // marker.
              if !more || peek == LF || peek == CR then done = true
              else
                // Consume hard spaces.
                while more && peek == SP do { advance(); lineCol += 1 }

                if more && peek == sigil then
                  markers += lineCol
                  advance(); lineCol += 1
                  // Loop continues.
                else if !more || peek == LF || peek == CR then
                  done = true
                else
                  errorAt(Reason.BadTabulationHeading, head.startLine, lineCol + 1)

        consumeLineEnding()
        Tel.Tabulation(Array.from(markers), Array.from(headings))

    // §16.2 column-rule validation. The cursor must be parked at the row's
    // first content byte (past leading spaces). Walks the bytes up to LF/CR,
    // counting positions in code points as §16.1 measures them, and
    // checking that every hard-space (2+) run ends exactly at one of the
    // tabulation header's marker positions (E117) and that no non-final
    // column value exceeds its declared width (E119). Uses mark + cue so the
    // cursor is restored to the same position for the subsequent
    // parseCompoundLine call.
    private update def validateTabulatedRowInline
      ( rowLeadingSpaces: Int, tabulation: Tel.Tabulation, lineNumber: Int )
    :   (Tactic[Tel.Error]^) ?->{this} Unit =

      inHold:
        val markers = tabulation.markerOffsets
        val mk = beginMark()
        var col = rowLeadingSpaces
        var columnIdx = 0
        var phraseStart = rowLeadingSpaces
        var stopped = false
        var flaggedBoundary = 0

        while !stopped && more && peek != LF && peek != CR do
          val b = peek

          if b == SP then
            val runStart = col
            while more && peek == SP do { advance(); col += 1 }
            val runLen = col - runStart

            if runLen >= 2 then
              val sigilNext = more && peek == sigil

              val isRemark =
                if !sigilNext then false
                else
                  ensureLookahead(3)
                  val afterSigil = if pos + 1 < bufEnd then cells(pos + 1) & 0xff else -1
                  afterSigil == SP.toInt && (pos + 2 >= bufEnd || cells(pos + 2) != SP)
              if isRemark then
                // Remark terminates column validation.
                while more && peek != LF && peek != CR do { advance(); col += 1 }
                stopped = true
              else
                if columnIdx >= 1 && columnIdx < markers.length - 1 then
                  val phraseWidth = runStart - phraseStart

                  val colMax =
                    markers.readUnchecked(columnIdx + 1) - markers.readUnchecked(columnIdx) - 2

                  // §19.5 SuppressColumnAlignment: record but keep scanning (the
                  // loop self-advances and the row is re-read by parseCompoundLine).
                  // The over-wide column value is the offending text.
                  if phraseWidth > colMax then
                    recoverAt(Reason.ColumnValueTooWide, lineNumber, phraseStart + 1, phraseWidth)
                      ( () )

                var foundIdx = -1
                var k = 1

                while k < markers.length && foundIdx < 0 do
                  if markers.readUnchecked(k) == col then foundIdx = k
                  k += 1

                // §19.5 SuppressColumnAlignment: record but keep scanning. The
                // misaligned hard-space run — from where it began to where it ended,
                // which is not a marker offset — is the offending text.
                if foundIdx < 0 then
                  recoverAt(Reason.HardSpaceWrongPosition, lineNumber, runStart + 1, runLen)(())

                columnIdx = foundIdx
                phraseStart = col
          else if continues(b) then
            // The rest of a character whose first byte was counted, and checked, already.
            advance()
          else
            // §16.2 column presence: a non-space at M_k − 2 or M_k − 1 means
            // the preceding value — or, for k = 1, the keyword-and-pre-column-
            // atom portion — has overflowed into column k's separator (E118).
            // Reported once per boundary, as the two separator positions. A
            // remark never reaches here: its introducing hard space consumed
            // the rest of the row above.
            var k = flaggedBoundary + 1

            while k < markers.length do
              val marker = markers.readUnchecked(k)

              if col == marker - 2 || col == marker - 1 then
                recoverAt(Reason.ColumnValueTooWide, lineNumber, marker - 2 + 1, 2)(())
                flaggedBoundary = k

              k += 1

            advance()
            col += 1

        // Cue back so parseCompoundLine reads the row from the start.
        syncTo()
        cursor.cue(mk)
        syncFrom()

    // ── Source / literal atom dispatch ───────────────────────────────────────

    private update def parseSourceOrLiteralAtomIfPresent(compoundLeadingSpaces: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Optional[Tel.Atom] =

      if head.eof || head.blank then Unset
      else
        val sourceIndent = compoundLeadingSpaces + 4
        val literalIndent = compoundLeadingSpaces + 6

        val first =
          if head.leadingSpaces == literalIndent then Optional(parseLiteralAtom(literalIndent))
          else if head.leadingSpaces == sourceIndent then Optional(parseSourceAtom(sourceIndent))
          else Unset

        // §10.4 / §11.1: at most one source / literal atom per compound. §19.5
        // IgnoreDuplicateAtom: record the duplicate but consume (and discard) it so
        // the cursor advances past it and parsing continues.
        // The duplicate's own indent is all that has been read of it when the error
        // is raised, so the span covers the line up to its first content byte.
        if first.present && !head.eof && !head.blank then
          if head.leadingSpaces == literalIndent then
            recoverAt(Reason.DuplicateLiteral, head.startLine, 1, literalIndent):
              parseLiteralAtom(literalIndent)
              ()
          else if head.leadingSpaces == sourceIndent then
            recoverAt(Reason.DuplicateSource, head.startLine, 1, sourceIndent):
              parseSourceAtom(sourceIndent)
              ()

        first

    // ── Source atom ──────────────────────────────────────────────────────────

    // Cursor is at the first content byte of a source line (past the
    // sourceIndent leading spaces). head reflects that. Reads lines while
    // they have leadingSpaces >= sourceIndent (or are interior blanks
    // followed by more source). Captured lines (first sourceIndent spaces
    // stripped, trailing spaces removed) are joined with LF as a separator
    // with no trailing LF; trailing blank lines are discarded (§14).
    private update def parseSourceAtom(sourceIndent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Tel.Atom.Source =

      sourceLength = 0

      // §14 "Convention A": the captured lines are joined with LF as a
      // separator with NO trailing LF, and trailing blank lines (those
      // between the last non-blank line and the dedent/EOF that ends the
      // atom) are discarded. `emitted` tracks whether a segment is already in
      // `sb` (so the separator is prepended, not appended); `pendingBlanks`
      // holds interior blank lines that only become LF separators once a
      // following non-blank line confirms they are not trailing.
      var done = false
      var emitted = false
      var pendingBlanks = 0

      while !done do
        if head.eof then
          // The final LF (if any) terminated this atom's last content line; it
          // is the line separator, not a trailing blank, so it is neither
          // captured here nor left for the enclosing block to claim (§14). The document
          // records that it was there.
          if documentEndsWithLf then sourceTerminated = true
          documentEndsWithLf = false
          done = true
        else if head.blank then
          // Scan across blanks to see if more source follows; the blanks'
          // fate depends on what ends the run (§14).
          done = inHold:
            val mk = beginMark()

            val firstBlankSnapshot = (head.leadingSpaces, head.indentLevels, head.blank,
                                      head.eof, head.startLine)

            val savedBoundary = prevLineWasBoundary
            val savedLineNo = lineNo
            var blanks = 0

            while !head.eof && head.blank do
              blanks += 1
              fillHead()

            val keep = !head.eof && head.leadingSpaces >= sourceIndent
            if keep then
              // Interior blanks: defer them until the following non-blank line
              // confirms they are not trailing (§14). Each yields one LF.
              pendingBlanks += blanks
              false
            else
              // Trailing blanks are not part of the atom (§14). They are left for the
              // enclosing block machinery, which records them as the end of a block, as it
              // does the blank lines after any other line: rewind to the first of them.
              rewindToBlank(mk, firstBlankSnapshot, savedBoundary, savedLineNo)
              true
        else if head.leadingSpaces >= sourceIndent then
          // Read content: skip the first sourceIndent spaces — but wait, the
          // fillHead already consumed all leading spaces. We need to back up
          // and consume only sourceIndent of them, leaving (leadingSpaces -
          // sourceIndent) for the content. Alternative: pad the appended
          // string with the extra leading spaces, since they ARE part of the
          // content (per §14).
          //
          // §14: source-atom payload is each line's content with the first
          // `sourceIndent` characters stripped. So if leadingSpaces > sourceIndent,
          // the excess is part of the content as leading spaces.
          // Since fillHead consumed ALL the leadingSpaces, we lost the
          // (leadingSpaces - sourceIndent) excess. Recompose it.
          // Emit the LF separator before this segment: one LF per deferred
          // interior blank, plus one to separate from the previous segment.
          // The first segment is emitted bare (§14 join semantics, no leading
          // or trailing LF).
          if emitted then
            padSource(LF, pendingBlanks + 1)
            pendingBlanks = 0
          else
            emitted = true

          padSource(SP, head.leadingSpaces - sourceIndent)

          // Now read the line content (until LF/CR), tracking trailing spaces
          // so we can strip them. One hold per payload line so the cursor can
          // compact between lines.
          inHold:
            val mk = beginMark()

            while
              scanUntil2(LF, CR, Parser.LfRepl, Parser.CrRepl)
              pos == bufEnd && more
            do ()
            // Without its trailing spaces.
            appendSourceLine(mk)

            consumeLineEnding()

          fillHead()
        else
          done = true

      Tel.Atom.Source(new String(sourceBytes, 0, sourceLength, StandardCharsets.UTF_8).tt)

    // ── Literal atom ─────────────────────────────────────────────────────────

    // Cursor is at the first content byte of the opening line (the delimiter
    // text). The delimiter is the rest of the opening line. The payload is
    // everything between the next LF and the first line whose content is
    // byte-identical to the opening delimiter line (indentation included).
    private update def parseLiteralAtom(literalIndent: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Tel.Atom.Literal =

      val openingLine = head.startLine
      // Read the delimiter — opening line, terminated by LF or CR per the
      // document's line-ending mode. One hold for the opening line.
      val delimiter: String = inHold:
        val delimMk = beginMark()

        while
          scanUntil2(LF, CR, Parser.LfRepl, Parser.CrRepl)
          pos == bufEnd && more
        do ()
        val raw = sliceText(delimMk)
        // §15: the closing line is the *normalised* opening line — trailing
        // spaces have already been removed from the delimiter — so a
        // closing line MUST NOT reproduce them.
        var end = raw.length
        while end > 0 && raw.charAt(end - 1) == ' ' do end -= 1
        // The opening line is now consumed up to but not including the LF.
        consumeLineEnding()
        raw.substring(0, end)

      val closingLine = (" "*literalIndent)+delimiter
      sb.clear()
      var done = false

      while !done do
        // §19.5 PayloadToEof: an unterminated literal ends at EOF rather than
        // aborting, so the rest of the document can still be parsed and accrued.
        // The unclosed literal is reported at its opening delimiter, which is the
        // text a caller must fix (by matching it on a closing line).
        if !more
        then done =
          recoverAt
            ( Reason.UnclosedLiteral,
              openingLine,
              literalIndent + 1,
              delimiter.length )
            ( true )
        // Read a line. Inside the literal payload, line endings are not
        // subject to the document's LF/CRLF mode (per §15 the payload is
        // verbatim, with CRLF normalised to LF). One hold per payload line so
        // the cursor can compact between lines.
        else done = inHold:
          val lineMk = beginMark()

          while
            scanUntil1(LF, Parser.LfRepl)
            pos == bufEnd && more
          do ()
          val raw = sliceText(lineMk)
          // The CR-stripped form is used only to recognise the closing
          // delimiter line; the payload itself preserves every byte between
          // structural LFs, including CR (§15).
          val line =
            if raw.length > 0 && raw.charAt(raw.length - 1) == '\r'
            then raw.substring(0, raw.length - 1)
            else raw
          if line == closingLine then
            // Closing delimiter — the LF *before* the closing delimiter is the
            // delimiter's leading separator, not part of the payload. Strip the
            // trailing '\n' we appended for the previous payload line (if any),
            // then consume the optional EOL after the delimiter.
            if sb.length > 0 && sb.last == '\n' then sb.truncate(sb.length - 1)

            if more then
              advance()  // consume LF (may be absent at EOF)
              lineNo += 1
              if !more then documentEndsWithLf = true

            true
          else
            // Payload line — must have an LF terminator; EOF here is E115. §19.5
            // PayloadToEof: an unterminated final line ends the payload at EOF.
            if !more then
              sb.append(raw.tt)

              recoverAt(Reason.UnclosedLiteral, openingLine, literalIndent + 1, delimiter.length)
                ( true )
            else
              advance()  // consume LF
              lineNo += 1
              if !more then documentEndsWithLf = true
              sb.append(raw.tt)
              sb.append('\n')
              false

      fillHead()
      // §15: the payload is the verbatim bytes between structural LFs — CR is
      // preserved (only the LF before the closing delimiter is dropped, above).
      Tel.Atom.Literal(delimiter.tt, sb())

    // The length, in the UTF-16 units a `Text` counts, of an arena byte range.
    // Every lead byte contributes one unit, except a four-byte sequence, which
    // is a surrogate pair and contributes two; continuation bytes contribute
    // none. Measuring the arena directly avoids decoding an atom that the parse
    // would not otherwise have decoded. Runs only under `spanTracking`.
    private def arenaCharLength(offset: Int, length: Int): Int =
      var index = 0
      var count = 0

      while index < length do
        val byte = atomArena(offset + index)

        if (byte & 0xC0) != 0x80 then count += (if (byte & 0xF8) == 0xF0 then 2 else 1)
        index += 1

      count

    // ── Compound line parsing ────────────────────────────────────────────────

    // Cursor is at the first content byte (past leading spaces). Reads the
    // compound line's keyword, atoms, and remark, depositing the keyword and
    // remark into `compoundLineKeyword` / `compoundLineRemark`. Atoms are
    // pushed onto the `scratchAtoms` stack; the caller (parseBlock) is
    // responsible for taking them — typically together with an optional
    // source/literal extra atom — and constructing the final Tel.Compound.
    private update def parseCompoundLine(lineNumber: Int)
    :   (Tactic[Tel.Error]^) ?->{this} Unit =

      inHold:
        val mayBeMisplacedPragma = head.indentLevels == 0 && hasConsumedNonBlankLine

        // First phrase = keyword. Read until space or LF/CR.
        val keyword = readKeyword()

        // E102: a compound line at indent 0 whose keyword is `tel`, other than
        // the pragma line, is a misplaced pragma, wherever it comes and whether or
        // not the document has a pragma. (The pragma itself was consumed by
        // parsePragma; a `tel` keyword at a deeper indent is governed by its
        // context alone.) §19.5: there is no restart, whatever the name of
        // `Recovery.RestartFromPragma` says. The line is recorded as misplaced
        // and stays an ordinary compound, with its children (the keyword is
        // already read; the rest follows). The offending text is the keyword.
        if mayBeMisplacedPragma && keyword == t"tel" then
          recoverAt(Reason.PragmaNotFirst, lineNumber, head.leadingSpaces + 1, keyword.length)(())

        hasConsumedNonBlankLine = true
        // The value run starts just past the keyword; the scan advances from here.
        if spanTracking then lineValueOrigin = head.leadingSpaces + 1 + keyword.length
        parseCompoundLineRest(lineNumber)
        compoundLineKeyword = keyword

    // The remainder of a compound line once the keyword has been consumed:
    // inline atoms (pushed onto `scratchAtoms`), the optional remark
    // (deposited in `compoundLineRemark`), the E108 trailing-space check and
    // the line ending. Factored out of `parseCompoundLine` so the direct
    // parsing rim, which reads the keyword itself (`directKeyword`), can
    // consume the rest of the line through the same scan.
    private update def parseCompoundLineRest(lineNumber: Int)(using Tactic[Tel.Error]): Unit =
      inHold:
        var remark: Optional[Text] = Unset
        // The running column of the inline-atom run, advanced at each commit by
        // the space run that preceded the atom and then by the atom's own width.
        // Inline atoms are copied from the source verbatim, so this replays the
        // line's layout exactly.
        var valueCursor = lineValueOrigin
        lineValueColumn = 0
        lineValueLength = 0
        // Read atom bytes directly into the parser's atom-bytes arena. With
        // narrow holds, parseCompoundLine's hold has holdStart > 0, so refills
        // inside the line can compact and shift the cursor's `bytes` —
        // we therefore copy bytes out into our own buffer (the arena) as we
        // read them. Each Tel.Atom.Inline references its slice of the arena
        // (arenaArray, offset, length); no per-atom byte[] is allocated.
        var precedingSpaces = 0
        var hardSpaceMode = false
        var atomOpen = false

        inline def commit(): Unit =
          if atomOpen then
            val off = arenaInFlightOffset
            val len = endInFlightAtom()

            if spanTracking then
              valueCursor += precedingSpaces
              if lineValueColumn == 0 then lineValueColumn = valueCursor
              valueCursor += arenaCharLength(off, len)

            if directPrimaryOnly then
              // Consume only the first inline atom, in the reader's requested mode;
              // later atoms on the line are consumed but neither parsed nor allocated.
              if !directPrimaryPresent then
                directPrimaryPresent = true

                directPrimaryMode match
                  case PrimaryLong =>
                    directPrimaryOk = parseArenaLong(off, len)
                    // Only a rejected value needs its text — for the `NotScalar`
                    // error, byte-for-byte with the AST path. The happy path
                    // allocates no `String`.
                    if !directPrimaryOk then
                      directPrimaryText = new String(atomArena, off, len, StandardCharsets.UTF_8)

                  case PrimaryInt =>
                    // As `PrimaryLong`, but an out-of-`Int`-range (yet valid Long)
                    // value is also a `NotScalar`, exactly as `_.toInt` throws —
                    // so it too captures its text.
                    directPrimaryOk =
                      parseArenaLong(off, len) &&
                        directPrimaryLongVal >= Int.MinValue && directPrimaryLongVal <= Int.MaxValue

                    if !directPrimaryOk then
                      directPrimaryText = new String(atomArena, off, len, StandardCharsets.UTF_8)

                  case PrimaryBoolean =>
                    if len == 4 && atomArena(off) == 't'.toByte &&
                      atomArena(off + 1) == 'r'.toByte &&
                      atomArena(off + 2) == 'u'.toByte && atomArena(off + 3) == 'e'.toByte
                    then { directPrimaryBoolVal = true; directPrimaryOk = true }
                    else if len == 5 && atomArena(off) == 'f'.toByte &&
                      atomArena(off + 1) == 'a'.toByte && atomArena(off + 2) == 'l'.toByte &&
                      atomArena(off + 3) == 's'.toByte && atomArena(off + 4) == 'e'.toByte
                    then { directPrimaryBoolVal = false; directPrimaryOk = true }
                    else
                      directPrimaryOk = false
                      directPrimaryText = new String(atomArena, off, len, StandardCharsets.UTF_8)

                  case _ =>
                    directPrimaryText = new String(atomArena, off, len, StandardCharsets.UTF_8)
            else
              pushAtom(Tel.Atom.Inline.fromArena(atomArena, off, len, precedingSpaces))

            atomOpen = false

        var stopped = false

        while !stopped && remark.absent do
          if !more || peek == LF || peek == CR then stopped = true
          else
            val ch = peek

            if ch == SP then
              var run = 0
              while more && peek == SP do { advance(); run += 1 }

              if hardSpaceMode then
                if run >= 2 then
                  commit()
                  precedingSpaces = run
                else
                  // Single space inside a hard-space-mode atom: the SP byte is
                  // part of the atom's content. atomOpen is necessarily already
                  // true here (hard-space-mode is only entered after a content
                  // commit, and hard-space-mode + run==1 only fires while
                  // reading content).
                  appendToArena(SP)
                  atomOpen = true
              else
                if run == 1 then
                  commit()
                  precedingSpaces = 1
                else
                  commit()
                  precedingSpaces = run
                  hardSpaceMode = true
            else if ch == sigil && !atomOpen then
              // Could be remark introducer: sigil + soft space + non-space.
              ensureLookahead(3)
              val afterSigil = if pos + 1 < bufEnd then cells(pos + 1) & 0xff else -1

              val softSpaceAfter =
                afterSigil == SP.toInt && (pos + 2 >= bufEnd || cells(pos + 2) != SP)
              if softSpaceAfter then
                // Consume sigil + space, then read remark text until LF/CR.
                advance()  // sigil
                advance()  // space
                val mk = beginMark()
                while more && peek != LF && peek != CR do advance()
                remark = sliceText(mk).tt
              else
                beginInFlightAtom()
                appendToArena(ch)
                advance()
                atomOpen = true
            else
              // Read a run of non-space, non-sigil, non-LF, non-CR cells,
              // copying them into the parser's atom arena. After a refill
              // compacts the cursor buffer, the source content stays valid
              // because we read it out into our own arena before the next
              // refill can fire.
              val runStart = pos

              // Where a single space is content, so are the words on either side of it, and
              // the whole of it is one run. A sigil within it is content too: only the first
              // byte of an atom can begin a remark.
              if hardSpaceMode then scanSpacedRun()
              else
                while pos < bufEnd &&
                  cells(pos) != SP &&
                  cells(pos) != LF &&
                  cells(pos) != CR &&
                  (atomOpen || cells(pos) != sigil)
                do pos += 1

              val runLen = pos - runStart

              if runLen > 0 then
                if !atomOpen then beginInFlightAtom()
                appendToArenaRange(cells, runStart, runLen)
                atomOpen = true
              else
                // Defensive: only reachable if the outer guards were ever
                // relaxed. Treat the byte at `pos` as one atom byte.
                if !atomOpen then beginInFlightAtom()
                appendToArena(ch)
                advance()
                atomOpen = true

        commit()

        if spanTracking then
          if lineValueColumn != 0 then lineValueLength = valueCursor - lineValueColumn
          // Tag the measurement with the entry it belongs to, so the direct path
          // can tell whether a focused block read this entry or something deeper.
          directValueSeq = directEntrySeq

        // E108: a non-blank compound line must not end with a space character.
        // Inside the outer `hold`, the buffer byte just before the current pos
        // is still resident — peek it directly. (`pos > 0` because we have
        // consumed at least the keyword.)
        // §19.5 StripTrailing: the keyword/atoms already exclude the trailing space,
        // so recording the error and continuing yields the stripped line.
        // The trailing run itself is the offending text: walk back over it (still
        // inside the hold, so those bytes are resident) to span exactly the spaces.
        if remark.absent && more && (peek == LF || peek == CR) && pos > 0 && cells(pos - 1) == SP
        then
          var back = pos
          while back > 0 && cells(back - 1) == SP do back -= 1
          val trailing = pos - back

          recoverAt
            ( Reason.TrailingSpaces, lineNumber, columnForCurrentBytePos() - trailing, trailing )
            ( () )

        consumeLineEnding()
        compoundLineRemark  = remark

    // Read a keyword from the current position. The keyword runs until SP, LF,
    // CR, or EOF. Returns the interned `Text`. Uses the 64-slot fingerprint
    // cache for ≤8-byte keywords (allocation-free on hit). The keyword's
    // start position is remembered via a `cursor.mark` (rather than a raw
    // buffer offset) because the per-leaf hold under which `readKeyword`
    // runs has `holdStart > 0`, so a refill inside the loop can compact the
    // buffer and shift live content toward index 0 — the absolute-position
    // mark survives that, a buffer-offset would not.
    private update def readKeyword()(using Tactic[Tel.Error], Cursor.Held): Text =
      val startMark = beginMark()
      var low:  Long = 0L
      var high: Long = 0L
      var len = 0

      while
        while pos < bufEnd && cells(pos) != SP && cells(pos) != LF && cells(pos) != CR do
          val b = cells(pos)

          if len < 4 then
            low |= (b & 0xff).toLong << (len * 8)
          else if len < 8 then
            high |= (b & 0xff).toLong << ((len - 4) * 8)

          len += 1
          pos += 1

        pos == bufEnd && more
      do ()

      directKeywordLow = low
      directKeywordHigh = high
      directKeywordLen = len

      if len == 0 then t""
      else if len > 8 then
        sliceText(startMark).tt
      else
        val hash = ((low ^ (low >>> 32)) ^ (high ^ (high >>> 17))).toInt
        var slot = hash & 0x3F
        var probes = 0
        var result: String = null

        while result == null && probes < 4 do
          val existing = keyCache(slot)

          if existing == null then
            val s = sliceText(startMark)
            keyCache(slot) = s
            keyCacheLow(slot) = low
            keyCacheHigh(slot) = high
            result = s
          else if keyCacheLow(slot) == low && keyCacheHigh(slot) == high then
            result = existing
          else
            slot = (slot + 1) & 0x3F
            probes += 1

        if result != null then result.tt else sliceText(startMark).tt

    // As `readKeyword`, but for the packed-dispatch step: the keyword is
    // *not* interned or sliced when it packs — the fingerprint the scan
    // computes anyway is the whole result (`directKeywordPacked`), and its
    // text materializes only if `directKeywordText` is later consulted (an
    // opaque general dispatch, an unknown sum variant, an error). A keyword
    // that cannot pack — empty, longer than eight cells, or carrying bytes
    // outside printable ASCII, whose packed form could alias a shorter
    // keyword's or a sentinel — is sliced eagerly, exactly as `readKeyword`
    // would, and reported `KeywordOpaque`.
    private update def readKeywordFast()(using Tactic[Tel.Error]): Unit =
      // Fused scan-and-pack: the word loaded to find the keyword's end *is*
      // its packed form, so a packable keyword costs one load. A keyword at
      // the window's edge, longer than eight bytes or carrying unpackable
      // bytes takes the per-byte slow path.
      var slow = true

      if pos + 8 <= bufEnd then
        val word: Long = Words.load(cells, pos)
        val stops = Parser.contentStops(word)

        if stops != 0L then
          val len = java.lang.Long.numberOfTrailingZeros(stops) >> 3

          if len >= 1 then
            val packed = word & ((1L << (len*8)) - 1L)

            if Parser.printableWord(packed, len) then
              directKeywordLow = packed & 0xFFFFFFFFL
              directKeywordHigh = packed >>> 32
              directKeywordLen = len
              directKeywordPacked = packed
              directEntryKeywordLazy = true
              pos += len
              slow = false
        else if pos + 8 < bufEnd then
          // No stop in the first eight bytes: exactly eight, or oversized.
          val b8 = cells(pos + 8)

          if (b8 == SP || b8 == LF || b8 == CR) && Parser.printableWord(word, 8) then
            directKeywordLow = word & 0xFFFFFFFFL
            directKeywordHigh = word >>> 32
            directKeywordLen = 8
            directKeywordPacked = word
            directEntryKeywordLazy = true
            pos += 8
            slow = false

      if slow then readKeywordSlow()

    private update def readKeywordSlow()(using Tactic[Tel.Error]): Unit =
      cursor.hold:
        val startMark = beginMark()
        var low:  Long = 0L
        var high: Long = 0L
        var len = 0

        while
          while pos < bufEnd && cells(pos) != SP && cells(pos) != LF && cells(pos) != CR do
            val b = cells(pos)

            if len < 4 then
              low |= (b & 0xff).toLong << (len * 8)
            else if len < 8 then
              high |= (b & 0xff).toLong << ((len - 4) * 8)

            len += 1
            pos += 1

          pos == bufEnd && more
        do ()

        directKeywordLow = low
        directKeywordHigh = high
        directKeywordLen = len

        val packed = (low & 0xFFFFFFFFL) | (high << 32)

        if len >= 1 && len <= 8 && Parser.printableWord(packed, len) then
          directKeywordPacked = packed
          directEntryKeywordLazy = true
        else
          directKeywordPacked = Tel.Reader.KeywordOpaque
          directEntryKeywordLazy = false
          directEntryKeyword = if len == 0 then t"" else sliceText(startMark).tt

    // The lazily-materialized text of a fast-stepped keyword: rebuilt from
    // the fingerprint (byte-exact — the packed bytes are printable ASCII)
    // through the intern cache, so repeated requests share one `String`.
    private update def internFingerprint(): Text =
      val low = directKeywordLow
      val high = directKeywordHigh
      val hash = ((low ^ (low >>> 32)) ^ (high ^ (high >>> 17))).toInt
      var slot = hash & 0x3F
      var probes = 0
      var result: String = null

      while result == null && probes < 4 do
        val existing = keyCache(slot)

        if existing == null then
          val s = fingerprintString()
          keyCache(slot) = s
          keyCacheLow(slot) = low
          keyCacheHigh(slot) = high
          result = s
        else if keyCacheLow(slot) == low && keyCacheHigh(slot) == high then
          result = existing
        else
          slot = (slot + 1) & 0x3F
          probes += 1

      if result == null then result = fingerprintString()
      result.tt

    private update def fingerprintString(): String =
      val len = directKeywordLen
      val chars = new scala.Array[Char](len)
      var index = 0

      while index < len do
        val byte =
          if index < 4 then (directKeywordLow >>> (index*8)) & 0xFF
          else (directKeywordHigh >>> ((index - 4)*8)) & 0xFF

        chars(index) = byte.toChar
        index += 1

      new String(chars)

    // ── Direct parsing rim ───────────────────────────────────────────────────
    //
    // The token-level surface behind `Tel.Reader`, letting a `Tel.Parsable`
    // instance consume one compound entry at a time without materializing the
    // whole document's AST. The rim follows the AST parser's own recursive
    // structure: `directKeyword` plays the role of `parseChildren`'s dispatch
    // (blanks, comments, tabulation headers and separators are handled exactly
    // as `parseBlock` would), and the per-entry consumers (`directAtomText`,
    // `directValue`, `directSkipEntry`, `directFinishLine`) mirror the single-
    // compound path of `parseBlock`. No §19.5 recovery happens here beyond what
    // the reused helpers already do: an over-indented line fails fast with the
    // same `Reason` the AST path would record.

    // The entry most recently stepped to by `directKeyword`: its leading
    // spaces, indent level, source line and keyword. Consulted by the
    // per-entry consumers, which always run immediately after the
    // `directKeyword` that parked on the entry.
    var directEntrySpaces:  Int = 0
    var directEntryIndent:  Int = 0
    var directEntryLine:    Int = 1
    var directEntryKeyword: Text = t""

    // The stepped-to keyword's length in characters, recorded when it is read
    // (`directKeywordLen` is a byte length, and is only meaningful for the
    // packable keywords the fast step handles).
    var directEntryKeywordLen: Int = 0

    // Fingerprint of the keyword most recently read by `readKeyword` — the
    // packed words it computes anyway for the intern cache (low = bytes 0–3,
    // high = bytes 4–7, LSB-first), and the keyword's byte length.
    var directKeywordLow:  Long = 0L
    var directKeywordHigh: Long = 0L
    var directKeywordLen:  Int = 0

    // The fast step's result — the keyword's packed cells, or
    // `Tel.Reader.KeywordOpaque` — and whether `directEntryKeyword` is stale,
    // its text pending lazy materialization from the fingerprint.
    var directKeywordPacked:    Long = 0L
    var directEntryKeywordLazy: Boolean = false

    // The tabulation header governing subsequent rows at the same indent, and
    // the classification of the most recent group of consumed lines — the
    // direct-path stand-in for `parseChildren`'s "last block", from which the
    // over-indentation `Reason` is chosen exactly as the AST path chooses it.
    var directTabulation: Optional[Tel.Tabulation] = Unset
    private final val DirectFresh = 0
    private final val DirectComments = 1
    private final val DirectTabulationHeader = 2
    private final val DirectTabulationRows = 3
    private final val DirectCompound = 4
    var directGroup: Int = 0

    // Mirrors `parseChildren`'s reason selection for an over-indented line:
    // the shape of the preceding block determines whether the line is a
    // misplaced row, a child of a non-compound, or plain over-indentation.
    private update def directOverIndentReason: Reason = directGroup match
      case DirectComments         => Reason.OverIndentation
      case DirectTabulationHeader => Reason.RowWrongIndent
      case DirectTabulationRows   => Reason.ChildOfNonCompound
      case _                      => Reason.OverIndentation

    // The prologue of `parseOneDocument` without its body: BOM, interpreter
    // directive, pragma with its children, and margin determination, leaving
    // `head` parked on the first content line (or EOF). The direct driver runs this before
    // handing the reader to a `Tel.Parsable`.
    private[stratiform] update def directProlog()(using Tactic[Tel.Error]): Unit =
      syncFrom()
      checkBom()
      // The pragma's children (§8.4) are no part of the document's content, so
      // they are read here, as the AST path reads them, and left behind.
      parsePrologue(parseInterpreterDirective().present)
      directTabulation = Unset
      directGroup = DirectFresh

    // Step to the next compound entry at exactly `indent`, transparently
    // consuming blank lines, comment lines and tabulation headers on the way
    // (with the same side effects and checks as `parseBlock`). Returns null
    // when the entry region ends: EOF, a document separator, or a shallower
    // line. A deeper line — with or without intervening blank lines, which
    // are structurally transparent (§9) — fails fast with the `Reason` the
    // AST path would record. On a compound line, consumes the keyword
    // (leaving the parser mid-line, right after it) and records the entry
    // state for the per-entry consumers.
    private[stratiform] update def directKeyword(indent: Int)(using Tactic[Tel.Error])
    :   Text | Null =

      if directKeywordAdvance(indent, textual = true) then directEntryKeyword else null

    // The step's shared line-classification loop. With `textual = true` the
    // keyword is read interned (`readKeyword`); otherwise through the
    // pack-only fast scan (`readKeywordFast`), whose text materializes only
    // on demand. Returns whether an entry was found (false once the entry
    // region ends).
    private update def directKeywordAdvance(indent: Int, textual: Boolean)(using Tactic[Tel.Error])
    :   Boolean =

      var result = false
      var done = false

      while !done do
        if head.eof || head.separator then done = true
        else if head.blank then
          // A blank line ends the current block: any active tabulation stops
          // applying to what follows. Structurally the blanks are transparent
          // (§9): the next iteration classifies whatever follows them exactly
          // as if they weren't there — matching the AST path's parseChildren,
          // which claims such a run as a blank-only block.
          directTabulation = Unset
          while !head.eof && head.blank do fillHead()
        else if head.indentLevels < indent then
          done = true
        else if head.indentLevels > indent then
          errorAt(directOverIndentReason, head.startLine, 1, head.leadingSpaces.max(1))
        // Both comment and tabulation lines open with the sigil, so a
        // compound line — the overwhelmingly common step — skips both
        // classifiers (and their hold ceremony) on one byte test.
        else if more && peek == sigil && isCommentBody() then
          // §9 E109 check, exactly as `parseBlock` performs it before
          // consuming a comment line.
          if !prevLineWasBoundary && prevContentLeadingSpaces >= 0 &&
            prevContentLeadingSpaces >= margin + indent*2
          then recoverAt(Reason.CommentNotPreceded, head.startLine, head.leadingSpaces + 1, 1)(())

          directTabulation = Unset
          directGroup = DirectComments
          parseCommentLine()
          prevLineWasBoundary = true
          hasConsumedNonBlankLine = true
          fillHead()
        else if more && peek == sigil && isTabulationBody() then
          val leadingSpaces = head.leadingSpaces
          directTabulation = Optional(parseTabulationLine())
          directGroup = DirectTabulationHeader
          prevContentLeadingSpaces = leadingSpaces
          prevLineWasBoundary = false
          hasConsumedNonBlankLine = true
          fillHead()
        else
          // A compound line. §16.2 row validation runs before any of the
          // row's bytes are consumed, exactly as in `parseBlock`.
          directTabulation.let: tabulation =>
            validateTabulatedRowInline(head.leadingSpaces, tabulation, head.startLine)

          directEntrySpaces = head.leadingSpaces
          directEntryIndent = head.indentLevels
          directEntryLine = head.startLine
          // A new entry: anything the previous one measured no longer describes
          // where we are.
          directEntrySeq += 1

          inHold:
            val mayBeMisplacedPragma = directEntryIndent == 0 && hasConsumedNonBlankLine

            if textual then
              val keyword = readKeyword()

              // E102, as in `parseCompoundLine`.
              if mayBeMisplacedPragma && keyword == t"tel" then
                recoverAt
                  ( Reason.PragmaNotFirst, directEntryLine, directEntrySpaces + 1, keyword.length )
                  ( () )

              directEntryKeyword = keyword
              directEntryKeywordLazy = false
              directEntryKeywordLen = keyword.length
            else
              readKeywordFast()

              // The same E102 check against the packed form of `tel`.
              if mayBeMisplacedPragma && directKeywordLen == 3 && directKeywordLow == 0x6C6574L
              then
                recoverAt
                  ( Reason.PragmaNotFirst,
                    directEntryLine,
                    directEntrySpaces + 1,
                    directKeywordLen )
                  ( () )

              // A packable keyword is at most eight printable-ASCII cells, so
              // its byte length is also its character length.
              directEntryKeywordLen = directKeywordLen

            // The rest of this entry's line, whenever it is consumed, measures
            // its value run from just past the keyword.
            if spanTracking then lineValueOrigin = directEntrySpaces + 1 + directEntryKeywordLen

            hasConsumedNonBlankLine = true

          directGroup =
            if directGroup == DirectTabulationHeader || directGroup == DirectTabulationRows
            then DirectTabulationRows
            else DirectCompound

          result = true
          done = true

      result

    // ── Direct-path spans ────────────────────────────────────────────────────
    //
    // No AST survives a direct parse, so there is nothing to resolve a pointer
    // against afterwards: a focus must take its span while the parser is still
    // on the entry. These are the two regions `locate` / `locateKey` name on the
    // AST path, computed the same way from the same measurements.

    // The current entry's keyword.
    private[stratiform] def directKeywordSpan: Span =
      Tel.Error.spanAt(directEntryLine, directEntrySpaces + 1, directEntryKeywordLen)

    // The current entry's inline-atom run — but only if the extent on record was
    // measured for entry `ordinal`, and not for something read since. Empty
    // otherwise, and empty for an entry with no inline atoms, so the caller
    // falls back to the keyword exactly as `walkIndex` does.
    private[stratiform] def directValueSpan(ordinal: Int): Span =
      if directValueSeq != ordinal || lineValueColumn == 0 then Span.empty
      else Tel.Error.spanAt(directEntryLine, lineValueColumn, lineValueLength)

    // The value span of the entry being read, falling back to its keyword — the
    // span a decode error raised from a leaf instance should carry.
    private[stratiform] def directEntrySpan: Span =
      val value = directValueSpan(directEntrySeq)
      if value.exists then value else directKeywordSpan

    // The keyword most recently stepped to, as interned text — behind
    // `Tel.Reader.keywordText`, for staged parsers whose packed step reported
    // the keyword opaque (and for errors and the AST bridge). A fast-stepped
    // keyword materializes here, lazily, from its fingerprint.
    private[stratiform] update def directKeywordText: Text =
      if directEntryKeywordLazy then
        directEntryKeyword = internFingerprint()
        directEntryKeywordLazy = false

      directEntryKeyword

    // As `directKeyword`, but returning the keyword in packed form for staged
    // parsers that compare keywords against literal constants: the keyword's
    // bytes 0–7, LSB-first (`Tel.Reader.KeywordEnd` once the entry region
    // ends, or `Tel.Reader.KeywordOpaque` for a keyword that cannot pack —
    // empty, longer than eight cells, or carrying bytes outside printable
    // ASCII, whose packed form could alias a shorter keyword's or a
    // sentinel). An opaque keyword is still consumed: `directKeywordText`
    // identifies it for the caller's general dispatch.
    private[stratiform] update def directKeywordWord(indent: Int)(using Tactic[Tel.Error]): Long =
      if !directKeywordAdvance(indent, textual = false) then Tel.Reader.KeywordEnd
      else directKeywordPacked

    // Consume the current entry in full — line remainder, source/literal
    // continuation, and children — materializing it as the single compound
    // the AST path would have built. The direct seam for every consumer that
    // needs AST-identical semantics.
    private update def directCompound(indent: Int)(using Tactic[Tel.Error]): Tel.Compound =
      val spaces = directEntrySpaces
      val keyword = directKeywordText
      val tabulated = directTabulation.present
      val atomsStart = atomScratchIx
      parseCompoundLineRest(directEntryLine)
      val remark = compoundLineRemark
      prevContentLeadingSpaces = spaces
      prevLineWasBoundary = false
      fillHead()

      // Tabulated rows never carry a source/literal atom or children,
      // exactly as in `parseBlock` (both are gated on `tabulation.absent`).
      val extraAtom: Optional[Tel.Atom] =
        if tabulated then Unset else parseSourceOrLiteralAtomIfPresent(spaces)

      extraAtom.let(pushAtom(_))

      val children: Array[Tel.Block]^{} =
        if !tabulated && extraAtom.absent then parseChildren(indent) else EmptyBlocks

      // When children were not parsed (extra atom or tabulated row), a
      // following deeper line is over-indented — the enclosing AST loop
      // would fail on it, so fail here with the same classification.
      if (tabulated || extraAtom.present) && !head.eof && !head.separator && !head.blank &&
        head.indentLevels > indent
      then errorAt(directOverIndentReason, head.startLine, 1, head.leadingSpaces.max(1))

      val atoms = takeAtoms(atomScratchIx - atomsStart)
      Tel.Compound(keyword, atoms, remark, children)

    // Consume the whole entry in the given primary-capture `mode`, leaving the
    // captured value in the mode's slot (`directPrimaryText` /
    // `directPrimaryLongVal` / `directPrimaryBoolVal`, with `directPrimaryPresent`
    // and `directPrimaryOk`). Materializes no `Tel.Compound`, no `Array[Atom]^{}`
    // (`takeAtoms`) and no `Tel.Atom.Inline`: the first inline atom is consumed
    // straight into the slot, and the source/literal continuation and child
    // subtree are consumed (discarded) so the reader lands on the next sibling.
    private update def consumeDirectEntry(mode: Int)(using Tactic[Tel.Error]): Unit =
      val spaces = directEntrySpaces
      val indent = directEntryIndent
      val tabulated = directTabulation.present

      directPrimaryMode = mode
      directPrimaryPresent = false
      directPrimaryOk = false
      directPrimaryText = null

      if !directLeafLine(mode) then
        directPrimaryOnly = true
        try parseCompoundLineRest(directEntryLine) finally directPrimaryOnly = false

      prevContentLeadingSpaces = spaces
      prevLineWasBoundary = false
      fillHead()

      val extraAtom: Optional[Tel.Atom] =
        if tabulated then Unset else parseSourceOrLiteralAtomIfPresent(spaces)

      // §14/§15 append the source/literal atom to the atom sequence: when the
      // line itself carried no inline atom, it is the entry's first atom and
      // supplies the primary.
      if !directPrimaryPresent then extraAtom match
        case Tel.Atom.Source(text)     => capturePrimaryFromText(text.s)
        case Tel.Atom.Literal(_, text) => capturePrimaryFromText(text.s)
        case _                         => ()

      // Mirror `directCompound`: children are parsed (and here discarded) only
      // when no source/literal atom and no tabulation intervened; otherwise a
      // following deeper line is over-indented and fails with the same reason.
      if !tabulated && extraAtom.absent then parseChildren(indent)
      else if !head.eof && !head.separator && !head.blank && head.indentLevels > indent
      then errorAt(directOverIndentReason, head.startLine, 1, head.leadingSpaces.max(1))

    // Parses an optional `-` and one to eighteen digits — exactly the
    // spellings `parseArenaLong` accepts — or Unset.
    private def parsedTextLong(text: String): Optional[Long] =
      val negative = text.startsWith("-")
      val start = if negative then 1 else 0
      val digits = text.length - start

      if digits < 1 || digits > 18 then Unset else
        var index = start
        var accumulator = 0L
        var ok = true

        while ok && index < text.length do
          val ch = text.charAt(index)

          if ch < '0' || ch > '9' then ok = false else
            accumulator = accumulator*10 + (ch - '0')
            index += 1

        if ok then Optional(if negative then -accumulator else accumulator) else Unset

    // Capture the primary slot from a source/literal atom's text, mirroring
    // `parseCompoundLineRest`'s per-mode capture of the first inline atom.
    private update def capturePrimaryFromText(value: String): Unit =
      directPrimaryPresent = true
      directPrimaryOk = false
      directPrimaryText = null

      directPrimaryMode match
        case PrimaryLong =>
          parsedTextLong(value) match
            case parsed: Long =>
              directPrimaryLongVal = parsed
              directPrimaryOk = true

            case _ => directPrimaryText = value

        case PrimaryInt =>
          parsedTextLong(value) match
            case parsed: Long
              if parsed >= Int.MinValue && parsed <= Int.MaxValue =>
              directPrimaryLongVal = parsed
              directPrimaryOk = true

            case _ => directPrimaryText = value

        case PrimaryBoolean =>
          if value == "true" then
            directPrimaryBoolVal = true
            directPrimaryOk = true
          else if value == "false" then
            directPrimaryBoolVal = false
            directPrimaryOk = true
          else
            directPrimaryText = value

        case _ =>
          directPrimaryText = value

    // The leaf fast path, entered with the cursor right after the keyword:
    // handles the dominant data shapes — a bare `keyword` line, and
    // `keyword value` with a single inline atom, no remark, no hard spaces
    // and no trailing space — parsing (or slicing) the value straight from
    // the cursor buffer, with no arena copy and no `parseCompoundLineRest`
    // scan. The numeric capture accepts only spellings whose parse is
    // provably identical to `parseArenaLong`'s (an optional `-` and one to
    // eighteen digits); any other line shape rewinds to the line's remainder
    // and takes the general path, so the two routes agree by construction.
    // Returns whether the line was consumed.
    // Inline with an inline `mode`, so each primitive reader expands its own
    // mode-specialized copy — the dead mode arms fold away and the hot
    // methods stay small enough to inline predictably.
    private update def directLeafLine(mode: Int)(using Tactic[Tel.Error]): Boolean = inHold:
      val entry = beginMark()

      if !more then false
      else if peek == LF || peek == CR then
        // A bare keyword line: no inline atoms.
        consumeLineEnding()
        compoundLineRemark = Unset
        true
      else if peek != SP then
        false
      else
        advance()

        if !more then { rewindTo(entry); false }
        else
          val b1 = peek

          // A second space (hard-space mode), a sigil (a remark, or an atom
          // opening with one) or a line ending (a trailing space) all take
          // the general path.
          if b1 == SP || b1 == LF || b1 == CR || b1 == sigil then
            rewindTo(entry)
            false
          else
            val atomStart = beginMark()
            val startPos = pos

            // Find the atom's end within the buffered window, a word at a
            // time; the window's edge (a refill would be needed) takes the
            // general path.
            var endPos = -1
            var scan = pos

            while endPos < 0 && scan + 8 <= bufEnd do
              val word: Long = Words.load(cells, scan)
              val stops = Parser.contentStops(word)

              if stops != 0L
              then endPos = scan + (java.lang.Long.numberOfTrailingZeros(stops) >> 3)
              else scan += 8

            if endPos < 0 then
              rewindTo(entry)
              false
            else
              pos = endPos

              if peek == SP then
                // More atoms, a remark or a trailing space follow: general.
                rewindTo(entry)
                false
              else
                // A single-atom line, wholly in the window: capture the
                // primary in the requested mode, then consume the ending —
                // `parseCompoundLineRest`'s exit, with no trailing space
                // possible (the atom's last byte precedes the ending).
                val len = endPos - startPos

                def finish(): Boolean =
                  consumeLineEnding()
                  compoundLineRemark = Unset
                  true

                mode match
                  case PrimaryLong | PrimaryInt =>
                    var index = startPos
                    var neg = false

                    if cells(index) == '-'.toByte then
                      neg = true
                      index += 1

                    // Eighteen digits can never overflow; anything else —
                    // `+`, nineteen digits, non-digits — is
                    // `parseArenaLong`'s to judge, on the general path.
                    val digits = endPos - index
                    var ok = digits >= 1 && digits <= 18
                    var value = 0L

                    while ok && index < endPos do
                      val digit = cells(index) - '0'.toByte

                      if digit < 0 || digit > 9 then ok = false else
                        value = value*10L + digit
                        index += 1

                    if ok then
                      val signed = if neg then -value else value

                      directPrimaryPresent = true

                      if mode == PrimaryInt &&
                        (signed < Int.MinValue.toLong || signed > Int.MaxValue.toLong)
                      then
                        // In `Long` range but not `Int`: `NotScalar`, with
                        // the atom's text for the error.
                        directPrimaryOk = false
                        directPrimaryText = sliceText(atomStart)
                      else
                        directPrimaryOk = true
                        directPrimaryLongVal = signed

                      finish()
                    else
                      rewindTo(entry)
                      false

                  case PrimaryBoolean =>
                    directPrimaryPresent = true

                    if len == 4 && cells(startPos) == 't'.toByte &&
                      cells(startPos + 1) == 'r'.toByte &&
                      cells(startPos + 2) == 'u'.toByte &&
                      cells(startPos + 3) == 'e'.toByte
                    then
                      directPrimaryOk = true
                      directPrimaryBoolVal = true
                    else if len == 5 && cells(startPos) == 'f'.toByte &&
                      cells(startPos + 1) == 'a'.toByte &&
                      cells(startPos + 2) == 'l'.toByte &&
                      cells(startPos + 3) == 's'.toByte &&
                      cells(startPos + 4) == 'e'.toByte
                    then
                      directPrimaryOk = true
                      directPrimaryBoolVal = false
                    else
                      directPrimaryOk = false
                      directPrimaryText = sliceText(atomStart)

                    finish()

                  case _ =>
                    directPrimaryPresent = true
                    directPrimaryText = sliceText(atomStart)
                    finish()

    // The entry's primary atom as text — the first atom's, of any presentation
    // form (a source/literal atom supplies it when the line itself carries no
    // inline atom), mirroring `Tel#primaryAtom`. Backs the `Text`/text-codec
    // primitive readers.
    private[stratiform] update def directAtomText()(using Tactic[Tel.Error]): Optional[Text] =
      consumeDirectEntry(PrimaryText)
      val captured = directPrimaryText
      if captured == null then Unset else Optional(captured.tt)

    // The entry's primary atom parsed straight from its bytes as an integer, or
    // Unset for a missing / non-integer atom — the `Int`/`Long` readers, saving
    // the value `String` the `Text` path would materialize only to re-scan.
    private[stratiform] update def directAtomLong()(using Tactic[Tel.Error]): Optional[Long] =
      consumeDirectEntry(PrimaryLong)
      if directPrimaryPresent && directPrimaryOk then Optional(directPrimaryLongVal) else Unset

    // As `directAtomLong`, additionally requiring the value to fit `Int`.
    private[stratiform] update def directAtomInt()(using Tactic[Tel.Error]): Optional[Int] =
      consumeDirectEntry(PrimaryInt)

      if directPrimaryPresent && directPrimaryOk then Optional(directPrimaryLongVal.toInt)
      else Unset

    // The entry's primary atom parsed straight from its bytes as a boolean, or
    // Unset for a missing atom or anything but `true` / `false`.
    private[stratiform] update def directAtomBoolean()(using Tactic[Tel.Error]): Optional[Boolean] =
      consumeDirectEntry(PrimaryBoolean)
      if directPrimaryPresent && directPrimaryOk then Optional(directPrimaryBoolVal) else Unset

    // Consume the rest of the entry's own line (atoms, remark) and any
    // source/literal continuation, but not its child lines — the step before
    // a nested record parses those children one level deeper.
    private[stratiform] update def directFinishLine()(using Tactic[Tel.Error]): Unit =
      val spaces = directEntrySpaces
      val indent = directEntryIndent
      val tabulated = directTabulation.present

      // A record entry is usually a bare `keyword` line: nothing to scan.
      val bare = inHold:
        if more && (peek == LF || peek == CR) then
          consumeLineEnding()
          compoundLineRemark = Unset
          true
        else
          false

      if !bare then
        val atomsStart = atomScratchIx
        parseCompoundLineRest(directEntryLine)
        atomScratchIx = atomsStart

      prevContentLeadingSpaces = spaces
      prevLineWasBoundary = false
      fillHead()

      val extraAtom: Optional[Tel.Atom] =
        if tabulated then Unset else parseSourceOrLiteralAtomIfPresent(spaces)

      // After a source/literal atom (or on a tabulated row) the AST path
      // parses no children, so a deeper line is over-indented there; fail
      // the same way rather than letting the nested field loop consume it.
      if (tabulated || extraAtom.present) && !head.eof && !head.separator && !head.blank &&
        head.indentLevels > indent
      then errorAt(directOverIndentReason, head.startLine, 1, head.leadingSpaces.max(1))

    // As `directFinishLine`, but capturing the entry line's atoms — including
    // the source/literal continuation, which §14/§15 append to the atom
    // sequence — for the derived record parser's §19.2 positional pre-pass.
    private[stratiform] update def directFinishLineAtoms()(using Tactic[Tel.Error])
    :   Array[Tel.Atom]^{} =

      val spaces = directEntrySpaces
      val indent = directEntryIndent
      val tabulated = directTabulation.present

      // A record entry is usually a bare `keyword` line: nothing to scan.
      val bare = inHold:
        if more && (peek == LF || peek == CR) then
          consumeLineEnding()
          compoundLineRemark = Unset
          true
        else
          false

      val atomsStart = atomScratchIx
      if !bare then parseCompoundLineRest(directEntryLine)
      prevContentLeadingSpaces = spaces
      prevLineWasBoundary = false
      fillHead()

      val extraAtom: Optional[Tel.Atom] =
        if tabulated then Unset else parseSourceOrLiteralAtomIfPresent(spaces)

      extraAtom match
        case atom: Tel.Atom => pushAtom(atom)
        case _              => ()

      val atoms = takeAtoms(atomScratchIx - atomsStart)

      // As in `directFinishLine`: after a source/literal atom or on a
      // tabulated row, a deeper line is over-indented.
      if (tabulated || extraAtom.present) && !head.eof && !head.separator && !head.blank &&
        head.indentLevels > indent
      then errorAt(directOverIndentReason, head.startLine, 1, head.leadingSpaces.max(1))

      atoms

    // Skip the whole entry — line remainder, continuation and subtree —
    // discarding it. Used for unknown keywords and duplicate non-repeatable
    // fields (where the AST's `field()` keeps the first match).
    private[stratiform] update def directSkipEntry(indent: Int)(using Tactic[Tel.Error]): Unit =
      directCompound(indent)

    // Materialize this one entry as a `Tel` — the AST bridge for field types
    // that only carry a `Tel.Decodable`.
    private[stratiform] update def directValue(indent: Int)(using Tactic[Tel.Error]): Tel =
      Tel.make(directCompound(indent))

    // Materialize everything that remains as a document-rooted `Tel` — the
    // AST bridge for a whole-input read of a `Decodable`-only type.
    private[stratiform] update def directDocument()(using Tactic[Tel.Error]): Tel =
      Tel.make(Tel.Document(Unset, Unset, lineEndings, margin, parseChildren(-1)))

    // Peek whether the current entry has substance — an atom of any
    // presentation form (§14/§15 append source/literal atoms to the atom
    // sequence), or a child compound beneath it — the exact test the AST's
    // `optionalDecodable` performs. The entry is parsed in full under a mark
    // and then rewound, restoring every piece of parser state the parse
    // touched, so the caller can still consume the entry either way.
    private[stratiform] update def directEntrySubstance()(using Tactic[Tel.Error]): Boolean =
      inHold:
        val mk = beginMark()

        val savedHead = (head.leadingSpaces, head.indentLevels, head.blank, head.eof,
                         head.startLine, head.separator)

        val savedLineNo = lineNo
        val savedBoundary = prevLineWasBoundary
        val savedContentSpaces = prevContentLeadingSpaces
        val savedNonBlank = hasConsumedNonBlankLine
        val savedEndsLf = documentEndsWithLf
        val savedArenaPos = arenaPos
        val savedInFlight = inFlightStart
        val savedAtomIx = atomScratchIx
        val savedCommentIx = commentScratchIx
        val savedCompoundIx = compoundScratchIx
        val savedBlockIx = blockScratchIx

        val compound = directCompound(directEntryIndent)

        val substance =
          compound.atoms.length > 0 || compound.children.exists(_.compounds.length > 0)

        syncTo()
        cursor.cue(mk)
        syncFrom()
        head.leadingSpaces = savedHead._1
        head.indentLevels  = savedHead._2
        head.blank         = savedHead._3
        head.eof           = savedHead._4
        head.startLine     = savedHead._5
        head.separator     = savedHead._6
        lineNo = savedLineNo
        prevLineWasBoundary = savedBoundary
        prevContentLeadingSpaces = savedContentSpaces
        hasConsumedNonBlankLine = savedNonBlank
        documentEndsWithLf = savedEndsLf
        // The probe's atoms are discarded; only the write positions rewind
        // (atoms committed before the probe are self-contained slices).
        arenaPos = savedArenaPos
        inFlightStart = savedInFlight
        atomScratchIx = savedAtomIx
        commentScratchIx = savedCommentIx
        compoundScratchIx = savedCompoundIx
        blockScratchIx = savedBlockIx
        substance

  // TelError → Tel.Error
  object Error:

    object Position:
      given communicable: Position is Communicable =
        position => m"line ${position.line}, column ${position.column}"

    // Render a `Line`-mode `Span` — the location carried by a `Tel.Error` — in the
    // parser's own 1-indexed terms. A span wider than one character names its
    // extent too, so a diagnostic reads "line 2, columns 5-8".
    def describe(span: Span): Text =
      val line   = span.startLine.lay(1)(_.n1)
      val column = span.startColumn.lay(1)(_.n1)
      val length = span.length.or(0)

      if length > 1 then t"line $line, columns $column-${column + length - 1}"
      else t"line $line, column $column"

    // The `Line`-mode `Span` for a token of `length` characters starting at the
    // parser's 1-indexed `line`/`column`. `Span`'s own coordinates are 0-based, and
    // its `Line` mode packs the column and length into 19 bits each (the line into
    // 23), so each is clamped rather than allowed to wrap: a span into the far
    // reaches of an implausibly long line saturates instead of pointing elsewhere.
    def spanAt(line: Int, column: Int, length: Int): Span =
      Span.line
        ( (line - 1).max(0).min(0x7fffff).z,
          (column - 1).max(0).min(0x7ffff).z,
          length.max(0).min(0x7ffff) )

    // 1-indexed source position attached to a `Tel.Error` raised by the
    // TEL parser, so a caller capturing the error can point at the
    // offending line in the source. `column = 1` refers to the first
    // character of the line (including any leading spaces). Parse errors
    // that pre-date the document body (e.g. `BomPresent` at offset 0)
    // report `(1, 1)`. Post-parse / validation errors always leave the
    // `Tel.Error`'s own `span` empty: their coordinates are carried on the
    // accrued `Tel.Focus` instead, filled in from a tracked document's
    // `PositionIndex` by `Tel.supplementPositions` / `Tel.Focus.withSpan`.
    //
    // Aliased as `Tel.Position`. This is also the `Positionable` `Result` for
    // `tel.locate(pointer)`, so it
    // extends zephyrine's `Parse.Format.Position` — `line`/`column` stay 1-based here
    // while the uniform, public `span` is 0-based (mirrors `Json.Ast.Position` /
    // `Yaml.Ast.Position`). `length` is the length in characters of the located
    // token (a compound's keyword), enabling precise LSP ranges.
    case class Position
      ( line:                Int,
        column:              Int,
        override val offset: Optional[Int] = Unset,
        override val length: Optional[Int] = Unset )
    extends Parse.Format.Position derives Discernible:
      def describe: Text = t"line $line, column $column"

      override def span: Span =
        Span.line((line - 1).max(0).z, (column - 1).max(0).z, length.or(0))

    // Recovery strategies prescribed by §19.5 of the TEL specification. Each
    // reason carries the recovery strategy declared for its E-code.
    //
    // `RestartFromPragma` is the name E102's recovery had when a misplaced
    // pragma restarted the parse. It no longer does: the line is reported and
    // stays an ordinary compound. The name is kept for those who match on it.
    enum Recovery:
      case SkipBom
      case RestartFromPragma
      case AllowOversize
      case IgnoreVersion
      case UseDefaultSigil
      case AdjustMargin
      case ShallowerIndent
      case StripTrailing
      case AttachComment
      case SkipOverIndented
      case IgnoreDuplicateAtom
      case PayloadToEof
      case SuppressColumnAlignment
      case CollapseLineEndings
      case IgnorePhrase
      case IgnoreMisplacedPhrase
      case ReorderLayerSelections
      case CollapseHardSpace
      case DiscardAtom
      case UseInlineSchema
      case IgnoreErroneousNode

    object Reason:
      given communicable: Reason is Communicable =
        case BomPresent     => m"the document begins with a byte-order mark"
        case PragmaNotFirst => m"the pragma is not the first non-blank line"
        case PragmaTooLong  => m"the pragma extends beyond the first 4096 bytes"
        case BadVersion     => m"the pragma version is not of the form x.y"
        case BadSigil       => m"the pragma sigil is not a permitted symbolic character"
        case LessThanMargin => m"the line begins with fewer spaces than the document margin"
        case OddIndentation => m"the relative indentation after the margin is odd"
        case TrailingSpaces => m"the non-blank line has trailing spaces"

        case CommentNotPreceded =>
          m"the comment is not preceded by a blank line, comment, start, or lesser indent"

        case UnmatchedDedent =>
          m"the line indent does not match any open compound"

        case OverIndentation =>
          m"the line is indented more than one level deeper than the previous compound"

        case ChildOfNonCompound =>
          m"the line is indented as a child of a tabulated row"

        case DuplicateSource =>
          m"the compound already has a source or literal atom"

        case DuplicateLiteral =>
          m"the compound already has a source or literal atom"

        case UnclosedLiteral =>
          m"the literal atom reaches end of file before its closing delimiter"

        case RowWrongIndent =>
          m"the tabulated row has a different indent from its tabulation line"

        case HardSpaceWrongPosition =>
          m"a hard space or consecutive-space run does not end at a column boundary"

        case ColumnValueTooWide =>
          m"the column value or keyword portion overflows into the next column's separator"

        case BadTabulationHeading =>
          m"the tabulation line heading is malformed"

        case BadLineEnding =>
          m"line endings are inconsistent or a CR is not followed by an LF"

        case BadPragmaPhrase =>
          m"the pragma phrase matches no pragma form"

        case MisplacedPragmaPhrase =>
          m"the pragma phrase violates the pragma's phrase order or multiplicity"

        case LayerOrderMismatch =>
          m"the layer selections are not in the schema's declaration order"

        case PragmaHardSpace =>
          m"the pragma line has a run of two or more spaces"

        case PragmaAtom =>
          m"a source or literal atom is attached to the pragma line"

        case IdentifiedInlineSchema =>
          m"the pragma has a schema reference or layer selection beside its inline schema"

        case InlineSignatureMismatch =>
          m"the pragma signature is not the composed signature of the inline schema"

        case DuplicateKeywordInStruct => m"the same keyword appears more than once in a struct"
        case EmptySelectVariants      => m"the SelectDefinition has an empty variants list"
        case DefaultOnOptional        => m"a non-required member must not specify a default"
        case DuplicateLayerName       => m"two or more layers share the same name"
        case LayerKeywordCollision    => m"the layer introduces a keyword colliding with the base"
        case LayerFieldTypeMismatch   => m"a layer Field's declared type conflicts with the base"
        case BadSchemaSigil           => m"the schema sigil is not a permitted symbolic character"
        case TelKeywordReserved       => m"the keyword `tel` is reserved in user schemas"
        case UnresolvedReference      => m"a Reference or SelectRef names an undeclared TypeName"
        case DuplicateDefinition      => m"two or more Definitions share the same name"
        case ExcludeMissingVariant    => m"Exclude names a variant absent from the base"

        case ExcludeEmptiesRequired =>
          m"Exclude would empty a SelectDefinition that a required SelectRef references"

        case LayerVariantAddition =>
          m"a layer SelectDefinition introduces a variant absent from the base"

        case LayerLoosenRequired =>
          m"a layer cannot loosen the `required` axis"

        case LayerLoosenRepeatable    => m"a layer cannot loosen the `repeatable` axis"
        case ExcludeOutsideSelect     => m"Exclude appears outside a SelectDefinition body"

        case ReferenceKindMismatch =>
          m"a Reference / SelectRef resolves to a Definition of the wrong kind"

        case EncodingConflict =>
          m"a layer declares an encoding conflicting with the base ScalarDefinition's"

        case KeyOnNonScalar           => m"a key field's type does not resolve to a Scalar"

        case KeyOnLooseMember =>
          m"a key field must be effectively required and non-repeatable"

        case MultipleKeyFields        => m"more than one member of the Struct is key-flagged"
        case InvalidPattern           => m"a `pattern` value is not a valid RE2 pattern"

        case PatternNotContained =>
          m"a layer's patterns are not contained in the patterns they replace"

        case WidthNotDecimal          => m"a `width` is not a canonical positive decimal"

        case WidthConflict =>
          m"a `width` conflicts with the width already declared, or with its codec's fixed width"

        case WidthWithoutEncoding     => m"a scalar declares a `width` but no `encoding`"

        case IndexNotApplicable =>
          m"an `index` is declared on a field which is not repeatable, or not a Struct or Scalar"

        case IndexPathInvalid =>
          m"an `index` path is not a valid TELP, or is the root path on a Struct-typed field"

        case IndexPathUnresolved =>
          m"an `index` path does not resolve to a Scalar within the field's type"

        case WidthWithIntern          => m"a scalar declares both a `width` and `intern`"

        case NonStructCompound =>
          m"the compound's type is not a Struct"

        case TooManyAtoms             => m"more atoms than assignable member positions"
        case AtomAtNonAssignablePos   => m"the atom is at a non-atom-assignable member position"

        case AtomVariantUnmatched =>
          m"the atom text matches no variant keyword of the SelectRef"

        case AtomFlagKeywordMismatch  => m"the atom text does not match the Flag member's keyword"
        case UnknownKeyword           => m"the compound keyword is not recognised for the parent"
        case RequiredMemberAbsent     => m"a required member is absent and has no default"
        case NonRepeatableTooMany     => m"a non-repeatable member is filled more than once"
        case MembersNonContiguous     => m"compound children of the same member are not contiguous"

        case ValidatorRejected(message) =>
          m"a scalar value or struct failed a named validator: $message"

        case FlagWithContent          => m"the Flag-typed compound has atoms or compound children"
        case EncodingRejected         => m"a scalar value was rejected by its encoding's codec"
        case EncodingUnresolved       => m"a scalar's declared encoding is not bound to a codec"
        case PatternRejected          => m"a scalar value does not match a declared pattern"

        case DuplicateKeyValue =>
          m"two keyed children of the same parent have equal key values"

        case Absent                   => m"a required value was absent"

        case NotScalar(value, expected) =>
          m"the value $value could not be parsed as $expected"

        case NestingLimitExceeded =>
          m"the document nesting exceeds the supported limit of 256"

      // The §19.5 recovery strategy for a parse/validation reason, or `Unset` for a
      // decode reason (E4xx), which accrues through `Foci` rather than the parser's
      // recovery model.
      def recoveryOf(reason: Reason): Optional[Recovery] = reason match
        case BomPresent               => Recovery.SkipBom
        case PragmaNotFirst           => Recovery.RestartFromPragma
        case PragmaTooLong            => Recovery.AllowOversize
        case BadVersion               => Recovery.IgnoreVersion
        case BadSigil                 => Recovery.UseDefaultSigil
        case LessThanMargin           => Recovery.AdjustMargin
        case OddIndentation           => Recovery.ShallowerIndent
        case TrailingSpaces           => Recovery.StripTrailing
        case CommentNotPreceded       => Recovery.AttachComment
        case UnmatchedDedent          => Recovery.ShallowerIndent
        case OverIndentation          => Recovery.SkipOverIndented
        case ChildOfNonCompound       => Recovery.ShallowerIndent
        case DuplicateSource          => Recovery.IgnoreDuplicateAtom
        case DuplicateLiteral         => Recovery.IgnoreDuplicateAtom
        case UnclosedLiteral          => Recovery.PayloadToEof
        case RowWrongIndent           => Recovery.SuppressColumnAlignment
        case HardSpaceWrongPosition   => Recovery.SuppressColumnAlignment
        case ColumnValueTooWide       => Recovery.SuppressColumnAlignment
        case BadTabulationHeading     => Recovery.SuppressColumnAlignment
        case BadLineEnding            => Recovery.CollapseLineEndings
        case BadPragmaPhrase          => Recovery.IgnorePhrase
        case MisplacedPragmaPhrase    => Recovery.IgnoreMisplacedPhrase
        case LayerOrderMismatch       => Recovery.ReorderLayerSelections
        case PragmaHardSpace          => Recovery.CollapseHardSpace
        case PragmaAtom               => Recovery.DiscardAtom
        case IdentifiedInlineSchema   => Recovery.UseInlineSchema
        case InlineSignatureMismatch  => Recovery.UseInlineSchema

        // E2xx and E3xx recoveries: discard the offending node and
        // continue validation; the document is reported as invalid but
        // remaining nodes are still inspected.
        case DuplicateKeywordInStruct | EmptySelectVariants
          | DefaultOnOptional | DuplicateLayerName | LayerKeywordCollision
          | LayerFieldTypeMismatch | BadSchemaSigil | TelKeywordReserved
          | UnresolvedReference | DuplicateDefinition | ExcludeMissingVariant
          | ExcludeEmptiesRequired | LayerVariantAddition | LayerLoosenRequired
          | LayerLoosenRepeatable | ExcludeOutsideSelect | ReferenceKindMismatch
          | EncodingConflict | KeyOnNonScalar | KeyOnLooseMember | MultipleKeyFields
          | InvalidPattern | PatternNotContained
          | WidthNotDecimal | WidthConflict | WidthWithoutEncoding | IndexNotApplicable
          | IndexPathInvalid | IndexPathUnresolved | WidthWithIntern
          | NonStructCompound | TooManyAtoms | AtomAtNonAssignablePos
          | AtomVariantUnmatched | AtomFlagKeywordMismatch | UnknownKeyword
          | RequiredMemberAbsent | NonRepeatableTooMany | MembersNonContiguous
          | ValidatorRejected(_) | FlagWithContent | EncodingRejected | EncodingUnresolved
          | DuplicateKeyValue | PatternRejected =>
          Recovery.IgnoreErroneousNode

        // E4xx decode reasons and implementation-reserved resource errors have
        // no parser-level recovery.
        case Absent | NotScalar(_, _) | NestingLimitExceeded =>
          Unset

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case BomPresent              extends Reason(101)
      case PragmaNotFirst          extends Reason(102)
      case PragmaTooLong           extends Reason(103)
      case BadVersion              extends Reason(104)
      case BadSigil                extends Reason(105)
      case LessThanMargin          extends Reason(106)
      case OddIndentation          extends Reason(107)
      case TrailingSpaces          extends Reason(108)
      case CommentNotPreceded      extends Reason(109)
      case UnmatchedDedent         extends Reason(110)
      case OverIndentation         extends Reason(111)
      case ChildOfNonCompound      extends Reason(112)
      case DuplicateSource         extends Reason(113)
      case DuplicateLiteral        extends Reason(114)
      case UnclosedLiteral         extends Reason(115)
      case RowWrongIndent          extends Reason(116)
      // Spec E117 covers both the hard-space misalignment and the
      // consecutive-space cases; the former `ConsecutiveSpacesInValue`
      // (never raised) is folded in.
      case HardSpaceWrongPosition  extends Reason(117)
      case ColumnValueTooWide      extends Reason(118)
      case BadTabulationHeading    extends Reason(119)
      case BadLineEnding           extends Reason(120)
      case BadPragmaPhrase         extends Reason(121)
      case MisplacedPragmaPhrase   extends Reason(122)
      // Spec E123 (ill-formed UTF-8) is unimplemented: input arrives as
      // already-decoded text, so the condition cannot arise here.
      // E124: pragma layer selections not in the schema's declaration
      // order (§8.1). Raised at schema resolution, when the declaration
      // order is known — not at pragma parse time.
      case LayerOrderMismatch      extends Reason(124)
      // E125–E126: the constraints which let the pragma line be read by
      // splitting it at each space (§8). E127–E128: a pragma which carries
      // an inline schema (§8.4) may not also refer to one, and a signature
      // beside it must be the one the schema body composes to.
      case PragmaHardSpace         extends Reason(125)
      case PragmaAtom              extends Reason(126)
      case IdentifiedInlineSchema  extends Reason(127)
      case InlineSignatureMismatch extends Reason(128)

      // E2xx — schema validity errors per §20.1.
      case DuplicateKeywordInStruct extends Reason(201)
      case EmptySelectVariants     extends Reason(202)
      case DefaultOnOptional       extends Reason(203)
      case DuplicateLayerName      extends Reason(204)
      case LayerKeywordCollision   extends Reason(205)
      case LayerFieldTypeMismatch  extends Reason(206)
      case BadSchemaSigil          extends Reason(207)
      case TelKeywordReserved      extends Reason(208)
      case UnresolvedReference     extends Reason(209)
      case DuplicateDefinition     extends Reason(210)
      case ExcludeMissingVariant   extends Reason(211)
      case ExcludeEmptiesRequired  extends Reason(212)
      case LayerVariantAddition    extends Reason(213)
      case LayerLoosenRequired     extends Reason(214)
      case LayerLoosenRepeatable   extends Reason(215)
      case ExcludeOutsideSelect    extends Reason(216)
      case ReferenceKindMismatch   extends Reason(217)
      case EncodingConflict        extends Reason(218)
      case KeyOnNonScalar          extends Reason(219)
      case KeyOnLooseMember        extends Reason(220)
      case MultipleKeyFields       extends Reason(221)
      case InvalidPattern          extends Reason(222)
      case PatternNotContained     extends Reason(223)
      // E224 (a scalar declaring neither `validate` nor `pattern`) is withdrawn and reserved:
      // an unconstrained scalar is valid (TEL §20).

      // E225–E231: the storage-layout annotations of tels 2.1.0 (§20, *Layout annotations*).
      case WidthNotDecimal         extends Reason(225)
      case WidthConflict           extends Reason(226)
      case WidthWithoutEncoding    extends Reason(227)
      case IndexNotApplicable      extends Reason(228)
      case IndexPathInvalid        extends Reason(229)
      case IndexPathUnresolved     extends Reason(230)
      case WidthWithIntern         extends Reason(231)

      // E3xx — validation errors per §19.3 / §21.
      case NonStructCompound       extends Reason(301)
      case TooManyAtoms            extends Reason(302)
      case AtomAtNonAssignablePos  extends Reason(303)
      case AtomVariantUnmatched    extends Reason(304)
      case AtomFlagKeywordMismatch extends Reason(305)
      case UnknownKeyword          extends Reason(306)
      case RequiredMemberAbsent    extends Reason(307)
      case NonRepeatableTooMany    extends Reason(308)
      case MembersNonContiguous    extends Reason(309)
      case ValidatorRejected(message: Text) extends Reason(310)
      case FlagWithContent         extends Reason(311)
      case EncodingRejected        extends Reason(312)
      case EncodingUnresolved      extends Reason(313)
      case DuplicateKeyValue       extends Reason(314)
      case PatternRejected         extends Reason(315)

      // E4xx — decode errors (mapping a TEL value onto a Scala type). Surfaced via
      // `Foci`-based accrual at decode time, not the §19.5 parser/validation
      // recovery model, so they carry no `Recovery` strategy.
      case Absent                                 extends Reason(401)
      case NotScalar(value: Text, expected: Text) extends Reason(402)

      // Implementation-reserved (§20.2 assigns no TEL error code): resource
      // limits that are properties of the implementation, not the document.
      case NestingLimitExceeded                   extends Reason(501)

  // `span` locates the offending text in the source: a `Line`-mode `Span` giving
  // the 0-based line and column at which it starts and its extent in characters,
  // so a caller can highlight the token itself and not merely the line. It is
  // empty (`Span.empty` is in-band, so no `Optional` boxing) for post-parse and
  // validation errors, whose coordinates apply to AST nodes rather than source
  // bytes and are carried on the accrued `Tel.Focus`.
  case class Error(reason: Tel.Error.Reason, span: Span = Span.empty)(using Diagnostics)
  extends fulminate.Error
    ( 118, 1, reason.number )
    ( if span.vacant then m"the TEL document is invalid because $reason"
      else m"the TEL document is invalid at ${Tel.Error.describe(span)} because $reason" ):

    // A reason the TEL Specification numbers is the specification's own error, which this one
    // carries: `E107` there is ↯/t.1.7, and here ↯/s.118.1/t.1.7. A reason which is this
    // implementation's own is a variant.
    override def bolt: Bolt =
      val number = reason.number

      if number < 100 || number >= 400 then super.bolt
      else Bolt(Bolt.Soundness, module, this.number).carrying(Bolt('t', number/100, number%100))

  // TelFlag → Tel.Flag
  // Flags for `open[Tel]`.
  enum Flag derives Discernible:
    // Serialize and write back on scope close even when no mutation was
    // applied: a canonicalizing rewrite of the source.
    case Force

  // TelHandle/TelOpenable/TelViewOpenable → Tel.Handle/Tel.Openable/Tel.ViewOpenable
  // Scoped machine editing of a TEL source through aperture's `Openable`:
  // `source.open[Tel](Read & Write) { handle ?=> ... }` parses the source on
  // entry and provides a `Handle` for the duration of the block. The
  // grant-gated operations below expose the §22.2 machine-operation set: a
  // handle with the Read grant offers the current document snapshot, and one
  // with the Write grant offers the mutation operations, each applied
  // eagerly — a rejected operation aborts `Mutation.Error` at its call site
  // and provably leaves the document unchanged. On normal completion of a
  // writable open, the document is serialized (preserving the interpreter
  // directive, pragma, and line endings) and written back to the source; an
  // abort or exception skips the write-back entirely.

  // Flags for `open[Tel]`.
  object Handle:
    extension (handle: (Handle & Granting[Grant.Read])^)
      // The current document: an immutable `Tel` snapshot, so the whole
      // navigation and decoding surface applies to it, and it may safely
      // outlive the block — only the handle itself is confined. Named
      // `current` because `tel` is claimed by the generic encoding
      // extension and `snapshot` by rudiments.
      transparent inline def current: Tel = handle.current0

      transparent inline def metadata: Optional[Tel.Metadata] = handle.metadata0

    extension (handle: (Handle & Granting[Grant.Write])^)
      // The general seam: apply any §22.2 machine operation, or a composed
      // `Revision` op-log, to the document.
      transparent inline def mutate(op: Mutation.Op)(using Tactic[Mutation.Error]): Unit =
        handle.mutate0(op)

      transparent inline def revise(revision: Revision)(using Tactic[Mutation.Error]): Unit =
        handle.revise0(revision)

      // §22.2 `update-value` — rewrite the primary (or `atomIndex`-th) atom.
      transparent inline def update(pointer: Tel.Pointer, text: Text)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.UpdateAtom(pointer, 0, text))

      transparent inline def update(pointer: Tel.Pointer, atomIndex: Int, text: Text)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.UpdateAtom(pointer, atomIndex, text))

      // §22.2 `insert` — natural-position insertion under the parent at `pointer`.
      transparent inline def insert(pointer: Tel.Pointer, compound: Tel.Compound)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.Insert(pointer, compound))

      transparent inline def insertBefore(pointer: Tel.Pointer, compound: Tel.Compound)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.InsertBefore(pointer, compound))

      transparent inline def insertAfter(pointer: Tel.Pointer, compound: Tel.Compound)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.InsertAfter(pointer, compound))

      // §22.2 `insert-into-block` — append a row to the `blockIndex`-th child
      // block of the parent at `pointer`.
      transparent inline def insertIntoBlock
        ( pointer: Tel.Pointer, blockIndex: Int, compound: Tel.Compound )
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.InsertIntoBlock(pointer, blockIndex, compound))

      // §22.2 `delete` — named `remove` because galilei claims `delete`.
      transparent inline def remove(pointer: Tel.Pointer)(using Tactic[Mutation.Error]): Unit =
        handle.mutate0(Mutation.Op.Delete(pointer))

      transparent inline def replace(pointer: Tel.Pointer, compound: Tel.Compound)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.Replace(pointer, compound))

      transparent inline def attachRemark(pointer: Tel.Pointer, text: Text)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.AttachRemark(pointer, text))

      transparent inline def removeRemark(pointer: Tel.Pointer)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.RemoveRemark(pointer))

      transparent inline def setFlag(pointer: Tel.Pointer, keyword: Text)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.SetFlag(pointer, keyword))

      transparent inline def unsetFlag(pointer: Tel.Pointer, keyword: Text)
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.UnsetFlag(pointer, keyword))

      transparent inline def reorderWithinGroup
        ( pointer: Tel.Pointer, keyword: Text, oldIndex: Int, newIndex: Int )
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.ReorderWithinGroup(pointer, keyword, oldIndex, newIndex))

      transparent inline def reorderGroups
        ( pointer:      Tel.Pointer,
          keyword:      Text,
          otherKeyword: Text,
          placement:    Mutation.Placement )
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0(Mutation.Op.ReorderGroups(pointer, keyword, otherKeyword, placement))

      transparent inline def resizeTabulation
        ( pointer: Tel.Pointer, blockIndex: Int, plannedRows: Tel.Compound* )
        ( using Tactic[Mutation.Error] )
      :   Unit =

        handle.mutate0
          ( Mutation.Op.ResizeTabulation(pointer, blockIndex, plannedRows.to[Array]) )

  // The scoped handle to a TEL document under edit. Public `*0` members
  // rather than private: the grant-gated operations are transparent-inline
  // extensions, and a private member's inline accessor bridge fails capture
  // checking. Mutable: an edit replaces the current document, which only the exclusive
  // handle may do.
  class Handle private[stratiform] (initial: Tel) extends caps.Mutable:
    var current0: Tel = initial
    var dirty0: Boolean = false

    def metadata0: Optional[Tel.Metadata] = current0.subtree match
      case document: Tel.Document =>
        Tel.Metadata
          ( document.interpreterDirective,
            document.pragma,
            document.lineEndings,
            document.continuation )

      case _ =>
        Unset

    // `Mutation` is pure and assignment happens only on success, so a
    // rejected operation cannot leave a partially-applied document.
    update def mutate0(op: Mutation.Op)(using Tactic[Mutation.Error]): Unit =
      current0 = Mutation(current0, op)
      dirty0 = true

    update def revise0(revision: Revision)(using Tactic[Mutation.Error]): Unit =
      current0 = revision(current0)
      dirty0 = true

  // Named classes rather than anonymous given instances: instantiating an
  // anonymous subclass freshens the handle's capability type in the
  // inferred `Result` member (see the equivalent comment on galilei's
  // `FileOpenable`).
  class Openable[source]
    ( using readable: (source is Readable to Tel)^,
            writable: (source is Writable by Data)^ )
  extends aperture.Openable:
    type Self = source
    type Form = Tel
    type Operand = Tel.Flag
    type Result = Handle

    def open[grants <: Grant, result]
      ( value: source, mode: Mode granting grants, flags: List[Tel.Flag] )
      ( block: ((Handle & Granting[grants])^) ?=> result )
    :   result =

      // Read first: an argument evaluated inside the anonymous subclass would be charged to its
      // self type.
      val document = readable.read(value)
      val handle = new Handle(document) with Granting[grants] {}
      val outcome = block(using handle)

      // Write-back happens only on normal completion — an abort or an
      // exception skips it — and only when the document was mutated or the
      // `Force` flag asks for a canonicalizing rewrite. TEL text is
      // UTF-8-encoded by specification, independent of any ambient encoder.
      if mode.atoms.has(Write) && (handle.dirty0 || flags.has(Tel.Flag.Force)) then
        writable.write(value, Stream(Tel.utf8(handle.current0.show)))

      outcome

  // The read-only counterpart, for sources that can be parsed but offer no
  // write-back: a `Write` mode is refused at open time.
  class ViewOpenable[source]
    ( using readable: (source is Readable to Tel)^, mutationError: Tactic[Mutation.Error] )
  extends aperture.Openable:
    type Self = source
    type Form = Tel
    type Operand = Tel.Flag
    type Result = Handle

    def open[grants <: Grant, result]
      ( value: source, mode: Mode granting grants, flags: List[Tel.Flag] )
      ( block: ((Handle & Granting[grants])^) ?=> result )
    :   result =

      if mode.atoms.has(Write) then abort(Mutation.Error(Mutation.Error.Reason.WriteUnsupported))

      val document = readable.read(value)
      block(using new Handle(document) with Granting[grants] {})

class Tel private[stratiform]
  ( private[stratiform] val subtree:       Tel.Subtree,
    private[stratiform] val positionIndex: Optional[Tel.PositionIndex] = Unset,
    private[stratiform] val bodyIndex:     Optional[Tel.PositionIndex] = Unset )
extends scala.Dynamic, Documentary, Topical, Original:
  type Self = Tel
  type Metadata = Tel.Metadata

  // The schema body of this document's inline schema (§8.4): the children of
  // its pragma, as the schema document they would be if written alone, or
  // `Unset` if the pragma has no child compound. It is a part of this document,
  // so when this was parsed under `parsing.trackPositions` its positions are
  // positions in this document's source, and the E2xx and E3xx errors of an
  // invalid schema body are located there. `SchemaResolver.inlineSchema` gives the
  // document schema it defines.
  def schemaBody: Optional[Tel] =
    document.let(_.pragma).let(_.body).let: body =>
      if bodyIndex.absent then body else new Tel(body.subtree, bodyIndex)

  // Decode, then locate every focus the decoders accrued against this root —
  // the per-field pointers are built by the derivation and by
  // `Parsable.focusing`; `supplementPositions` supplies their source positions
  // when this document was parsed under `parsing.trackPositions`. (jacinta
  // routes the same enrichment through `distillate.Decodable.position`, which
  // needs a `Locus`-fixing mixin and a lowest-priority adapter given; here the
  // focus type is already fixed by the `tracks Tel.Focus` clause, so the
  // enrichment is called directly.)
  inline def as[value](using value: (value is Decodable in Tel)^)
  :   value raises Tel.Error tracks Tel.Focus =

    val result = value.decoded(this)
    Tel.supplementPositions(this)
    result

  // The offset-to-node lookup (#1463), the reverse of `locate`/`locateKey`: the
  // innermost compound enclosing the 1-indexed source coordinate, with the
  // keyword path that reaches it. Requires a document parsed under
  // `parsing.trackPositions` (hence carrying a `positionIndex`); otherwise, and
  // for a coordinate enclosed only by the document root, yields `Unset`.
  def enclosing(line: Int, column: Int): Optional[Tel.Enclosure] =
    Tel.enclosingAt(this, line, column)

  // Total field access used by the schema-typed navigation macros and by
  // internal optics: an empty `Tel` for a missing field, never raising.
  private[stratiform] def selectField(field: String): Tel =
    val match0 = childCompounds.seek(_.keyword == Tel.camelToKebab(field))
    match0.lay(Tel.empty)(Tel(_))

  // Total child-by-index access under a field: an empty `Tel` when the index is
  // out of range. Used by the positional optics / plain dynamic access, where a
  // field compound contains the indexed children.
  private[stratiform] def selectFieldIndex(field: String, index: Int): Tel =
    val cs = selectField(field).childCompounds
    if index < 0 || index >= cs.length then Tel.empty else Tel(cs.readUnchecked(index))

  // Indexed access into a *repeated* (collection) field: a `List`/`Set` field is
  // encoded as repeated keyword compounds (per `#1291`), so index the n-th sibling
  // sharing the field's keyword. Used by schema-typed navigation for collection
  // positions. An empty `Tel` when the index is out of range.
  private[stratiform] def selectRepeatedField(field: String, index: Int): Tel =
    val cs = childCompounds.filter(_.keyword == Tel.camelToKebab(field))
    if index < 0 || index >= cs.length then Tel.empty else Tel(cs.readUnchecked(index))

  // Dynamic field access: `tel.firstName` looks up the kebab-case keyword
  // "first-name". For a schema-typed `Tel of P from R` the macro checks `P` has
  // the field and yields `Tel of <field-type> from R` (no `Dynamical`
  // permission needed); for a plain `Tel` it requires `Tel is Dynamical`.
  transparent inline def selectDynamic(field: String): Tel = ${Stratiform.select('this, 'field)}

  // Chained access: `tel.contacts(0)`. For a schema-typed `Tel of P from R`
  // where the field is a collection, the macro yields `Tel of <element> from R`;
  // for a plain `Tel` it returns the n-th child compound, as before.
  transparent inline def applyDynamic(field: String)(index: Int): Tel =
    ${Stratiform.applied('this, 'field, 'index)}

  // Keyword of this node — empty for the document root, otherwise the
  // compound's keyword text.
  def keyword: Text = subtree match
    case c: Tel.Compound  => c.keyword
    case _: Tel.Document  => t""

  // Flat list of atom texts attached to this node, in atom order: inline
  // atoms first, then the source or literal atom if one follows the line
  // (§14/§15 append it to the same atom sequence). For the document root
  // this is always empty since the root has no atoms.
  def atomTexts: Array[Text]^{} = subtree match
    case c: Tel.Compound =>
      c.atoms.map:
        case Tel.Atom.Inline(text, _)  => text
        case Tel.Atom.Source(text)     => text
        case Tel.Atom.Literal(_, text) => text

    case _: Tel.Document => Array.empty

  // The node's atoms in presentation order (all three forms); empty for the
  // document root.
  private[stratiform] def atoms: Array[Tel.Atom]^{} = subtree match
    case c: Tel.Compound => c.atoms
    case _: Tel.Document => Array.empty

  // First atom text (of any presentation form) or empty string if none.
  // Used by primitive Decodable instances which interpret a compound's
  // first atom as its scalar value.
  def primaryAtom: Text =
    atomTexts.at(denominative.Prim).or(t"")

  // All child compounds, flattened across the node's blocks (presentation-
  // level comments and tabulations are dropped from this view).
  def childCompounds: Array[Tel.Compound]^{} =
    subtree.children.bind(_.compounds)

  // The node's blocks: its child compounds as they are laid out, each block with its comments,
  // its tabulation and the blank lines which follow it. `childCompounds` is the same compounds
  // without the layout.
  def blocks: Array[Tel.Block]^{} = subtree.children

  // This value with `lambda` applied to every compound beneath it, depth-first: a compound is
  // given to `lambda` once its own children have been transformed. Everything which is not a
  // compound is kept as it was: the directive, pragma, line endings and margin of a document,
  // and every block's comments, tabulation and blank lines.
  def transform(lambda: Tel.Compound => Tel.Compound): Tel =
    def blocks(blocks: Array[Tel.Block]^{}): Array[Tel.Block]^{} =
      Tel.mapChildCompounds(blocks, compound)

    def compound(compound: Tel.Compound): Tel.Compound =
      lambda(compound.copy(children = blocks(compound.children)))

    subtree match
      case document: Tel.Document => Tel.make(document.copy(children = blocks(document.children)))
      case root: Tel.Compound     => Tel.make(root.copy(children = blocks(root.children)))

  // First child compound whose keyword matches `target`, if any.
  def field(target: Text): Optional[Tel] =
    val matched = childCompounds.seek(_.keyword == target)
    matched.let(Tel(_))

  // All child compounds whose keyword matches `target`. Useful for
  // schema-repeatable fields that produce multiple compounds with the
  // same keyword in the presentation tree.
  def fields(target: Text): Array[Tel]^{} =
    childCompounds.filter(_.keyword == target).remap(Tel(_))

  // The parsed document this value wraps: its interpreter directive, pragma, line endings,
  // margin and blocks, exactly as they were read. `Unset` for a compound reached by
  // navigation, or a value which was encoded and not read.
  def document: Optional[Tel.Document] = subtree match
    case d: Tel.Document => d
    case _               => Unset

  // Replace (or insert) the child compound with the given field name.
  // Used by the §22 `modify` mutation primitive and the Panopticon Lens
  // given. The new compound carries `value`'s atoms, remark, and
  // children; its keyword is taken from `fieldName` (translated to
  // kebab-case). When the field is missing it is appended to the last
  // block; when present it is replaced in place, preserving surrounding
  // formatting.
  //
  // The field is named by a value, and nothing is selected dynamically from the result, so
  // this needs no `Dynamical` permission: only reading a field back by name does.
  def modify(fieldName: Text, value: Tel): Tel =
    val name = Tel.camelToKebab(fieldName.s)

    val newCompound = value.subtree match
      case c: Tel.Compound => c.copy(keyword = name)

      case d: Tel.Document =>
        Tel.Compound(name, Array.empty[Tel.Atom], Unset, d.children)

    val newChildren = Tel.replaceOrAppendCompound(subtree.children, name, newCompound)

    val newSubtree = subtree match
      case d: Tel.Document => d.copy(children = newChildren)
      case c: Tel.Compound => c.copy(children = newChildren)

    Tel.make(newSubtree)
