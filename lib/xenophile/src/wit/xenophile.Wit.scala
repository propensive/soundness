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
package xenophile

import anticipation.*
import contingency.*
import denominative.{nil, size}
import fulminate.*
import gossamer.*
import hypotenuse.*
import murmuration.to
import prepositional.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import symbolism.*
import vacuous.*

import Wit.Error.Reason

// The WIT (WebAssembly Interface Types) ecosystem: `Interoperable` markers associating Scala types
// with the WIT types `Wit.Dialect` reads from `.wit` files. WIT's sized integers map to
// Hypotenuse's fixed-width numeric types, preserving signedness and width; no runtime
// representation is used.
object Wit:
  // The WIT grammar for foreign navigation: a *projection* of `Wit.Parser`'s declaration model
  // onto the flat form the wasm backend marshals against — one reader per language, two views,
  // exactly as `Typescript.Dialect` projects from `Typescript.Parser`.
  //
  // The parser retains the declared surface faithfully — enum and variant cases, package
  // structure, `use` clauses — and this projection deliberately erases what an invocation cannot
  // use: `record`s become navigable foreign types whose members are their fields, an interface's
  // functions become members of a type named after the interface, `enum`s collapse to the
  // unsigned discriminant that holds their cases and `flags` to a bit-vector, `option<T>`
  // becomes the union `T | none`, a `result` always carries exactly two arms (missing ones
  // padded with `_`), and `type` aliases are resolved transitively. The `package` declaration
  // qualifies each interface's functions with their Component Model module id
  // (`wasi:random/random@0.2.0`).
  object Dialect extends xenophile.Dialect:
    // The imports and exports of a `world` declaration, as Component Model interface ids. A world
    // states which host capabilities a component needs and which interfaces it offers — which is
    // precisely what a Wasm OCI Artifact's config records, so a packager can describe a component
    // from the world it was linked against without disassembling the component itself.
    case class World(name: Text, imports: List[Text], exports: List[Text])

    // Total, as `CHeader.Dialect.parse` is.
    def parse(source: Text): Map[Text, Map[Text, Prototype]] = safely(parse0(source)).or(Map())

    // Every `world` declared in a source, by name. A bare interface name (`import
    // monotonic-clock;`, naming an interface in the same package) is qualified with the package
    // id, so every id in the result is a full Component Model id.
    def worlds(source: Text): Map[Text, World] raises Wit.Error = worlds0(source)

    private def packageOf(document: Wit.Document): Optional[Text] =
      document.packageName.let: name =>
        document.version.let { version => t"$name@$version" }.or(name)

    private def worlds0(source: Text)(using Tactic[Wit.Error]): Map[Text, World] =
      Wit.Parser.parse(source).bind: document =>
        val pkg = packageOf(document)

        def qualify(id: Text): Text =
          if id.contains(":") then id else moduleId(pkg, id).or(id)

        document.worlds.map: world =>
          world.name ->
            World(world.name, world.imports.map(qualify(_)), world.exports.map(qualify(_)))

      . to[Map]

    private def parse0(source: Text)(using Tactic[Wit.Error]): Map[Text, Map[Text, Prototype]] =
      val documents: List[Wit.Document] = Wit.Parser.parse(source)

      val types: Registry[Text, Map[Text, Prototype]]^ = Registry()
      val typedefs: Registry[Text, Foreign.Type]^ = Registry()

      for
        document  <- documents
        interface <- document.interfaces
      do
        val pkg = packageOf(document)
        val module = moduleId(pkg, interface.name)
        val functions: Registry[Text, Prototype]^ = Registry()

        def signature(fn: Wit.Function, resource: Optional[Text]): Prototype =
          // The `Optional` result is bound to a typed local before it is read (`wildApprox`).
          val result0: Optional[Foreign.Type] = fn.result

          Prototype
            ( fn.parameters.map { (_, typed) => project(typed) },
              if fn.constructor then Foreign.Type.Named(resource.or(""))
              else result0.let(project(_)).or(Foreign.Type.Named("unit")),
              module,
              resource,
              fn.static || fn.constructor )

        interface.items.each:
          case Wit.Item.Function(fn) =>
            functions(fn.name) = signature(fn, Unset)

          case Wit.Item.Record(name, fields) =>
            val members = fields.map: (field, typed) => field -> Prototype(Unset, project(typed))

            types(name) = members.to[Map]

          // An `enum` collapses to the unsigned discriminant that holds its cases, and `flags`
          // to the bit-vector that holds its members, so the FFM layouts stay correct.
          case Wit.Item.Enumeration(name, cases) =>
            val count = cases.size
            val topic = if count <= 256 then "u8" else if count <= 65536 then "u16" else "u32"
            typedefs(name) = Foreign.Type.Named(topic)

          case Wit.Item.Flags(name, names) =>
            val count = names.size

            val topic =
              if count <= 8 then "b8" else if count <= 16 then "b16"
              else if count <= 32 then "b32" else "b64"

            typedefs(name) = Foreign.Type.Named(topic)

          case Wit.Item.Alias(name, target) =>
            typedefs(name) = project(target)

          // A variant (or a bodyless resource) has no navigable members, but must still record
          // which module defines it, so functions in *other* interfaces that mention it (e.g. in
          // a `result` error arm) resolve its facade class: a single unnameable member carries
          // the module.
          case Wit.Item.Variant(name, _) =>
            types(name) = declaration(name, module)

          case Wit.Item.Resource(name, methods) =>
            if methods.nil then types(name) = declaration(name, module)
            else
              val members = methods.map: method => method.name -> signature(method, name)

              types(name) = members.to[Map]

          case Wit.Item.Use(_, _) => ()

        // Merge, rather than overwrite: a resource or variant sharing the interface's own name
        // (e.g. the `network` resource in `interface network`) has already recorded its module
        // under this key, which a plain overwrite with the interface's (possibly empty)
        // functions would discard.
        val declared: Map[Text, Prototype] = Map.freeze(functions)
        types(interface.name) = types.fetch(interface.name, Map()) + declared

      resolve(Map.freeze(types), Map.freeze(typedefs))

    // Collapses the parser's faithful types to the marshalling vocabulary: `option<T>` is the
    // union `T | none` (an `Optional`), and a `result` always carries exactly two arms.
    private def project(typed: Foreign.Type): Foreign.Type = typed match
      case Foreign.Type.Named(name) =>
        if name == "result" then padded(Nil) else typed

      case applied: Foreign.Type.Applied =>
        val arguments: List[Foreign.Type] = applied.arguments.map(project(_))

        // `option<T>` takes exactly one argument; the sole argument is bound to a typed local
        // before it is read (`wildApprox`), and anything else falls through unchanged, as before.
        val single: Optional[Foreign.Type] = if arguments.size == 1 then arguments.head else Unset

        if applied.constructor == "option"
        then single.lay(Foreign.Type.Applied(applied.constructor, arguments)): inner =>
          Foreign.Type.Union(List(inner, Foreign.Type.Named("none")))
        else if applied.constructor == "result" then padded(arguments)
        else Foreign.Type.Applied(applied.constructor, arguments)

      case Foreign.Type.Union(members) =>
        Foreign.Type.Union(members.map(project(_)))

    private def padded(args: List[Foreign.Type]): Foreign.Type =
      val unit = Foreign.Type.Named("_")
      Foreign.Type.Applied("result", (args + List(unit, unit)).keep(2))

    // The pseudo-member recording, for a memberless type declaration, the module that defines it.
    private def declaration(name: Text, module: Optional[Text]): Map[Text, Prototype] =
      Map("" -> Prototype(Unset, Foreign.Type.Named(name), module))

    // Resolves every `type` alias appearing in a type, transitively.
    private def resolve
      ( definitions: Map[Text, Map[Text, Prototype]], typedefs: Map[Text, Foreign.Type] )
    :   Map[Text, Map[Text, Prototype]] =

      def expand(foreign: Foreign.Type): Foreign.Type = foreign match
        case Foreign.Type.Named(name) =>
          typedefs.at(name).lay(foreign)(expand)

        case Foreign.Type.Union(members) =>
          Foreign.Type.Union(members.map(expand))

        case Foreign.Type.Applied(constructor, arguments) =>
          Foreign.Type.Applied(constructor, arguments.map(expand))

      def signature(sig: Prototype): Prototype =
        Prototype
          ( sig.parameters.let(_.map(expand)),
            expand(sig.result),
            sig.module,
            sig.resource,
            sig.static )

      // `Map#map` maps values with the keys preserved.
      definitions.map: members => members.map(signature(_))

    // Builds the Component Model module id for an interface from the enclosing package id:
    // package `wasi:random@0.2.0` and interface `random` give `wasi:random/random@0.2.0` — the
    // interface name is spliced in before the `@version`. `Unset` when there is no `package`
    // declaration.
    private def moduleId(pkg: Optional[Text], iface: Text): Optional[Text] = pkg.let: id =>
      id.cut("@") match
        case base :: version :: _ => t"$base/$iface@$version"
        case _                    => t"$id/$iface"

  given s8: (S8 is Interoperable in Wit of "s8") = Interoperable[S8, Wit, "s8"]()
  given s16: (S16 is Interoperable in Wit of "s16") = Interoperable[S16, Wit, "s16"]()
  given s32: (S32 is Interoperable in Wit of "s32") = Interoperable[S32, Wit, "s32"]()
  given s64: (S64 is Interoperable in Wit of "s64") = Interoperable[S64, Wit, "s64"]()
  given u8: (U8 is Interoperable in Wit of "u8") = Interoperable[U8, Wit, "u8"]()
  given u16: (U16 is Interoperable in Wit of "u16") = Interoperable[U16, Wit, "u16"]()
  given u32: (U32 is Interoperable in Wit of "u32") = Interoperable[U32, Wit, "u32"]()
  given u64: (U64 is Interoperable in Wit of "u64") = Interoperable[U64, Wit, "u64"]()
  given f32: (F32 is Interoperable in Wit of "f32") = Interoperable[F32, Wit, "f32"]()
  given f64: (F64 is Interoperable in Wit of "f64") = Interoperable[F64, Wit, "f64"]()

  // `flags` types resolve (in `Wit.Dialect`) to a Hypotenuse bit-vector sized to hold their
  // members.
  given b8: (B8 is Interoperable in Wit of "b8") = Interoperable[B8, Wit, "b8"]()
  given b16: (B16 is Interoperable in Wit of "b16") = Interoperable[B16, Wit, "b16"]()
  given b32: (B32 is Interoperable in Wit of "b32") = Interoperable[B32, Wit, "b32"]()
  given b64: (B64 is Interoperable in Wit of "b64") = Interoperable[B64, Wit, "b64"]()
  given boolean: (Boolean is Interoperable in Wit of "bool") = Interoperable[Boolean, Wit, "bool"]()
  given char: (Char is Interoperable in Wit of "char") = Interoperable[Char, Wit, "char"]()
  given string: (Text is Interoperable in Wit of "string") = Interoperable[Text, Wit, "string"]()

  // Binary data (an immutable byte array) corresponds to a WIT `list<u8>`.
  given data: (Data is Interoperable in Wit of ("list" over "u8")) =
    Interoperable[Data, Wit, ("list" over "u8")]()

  // A WIT `list<T>` corresponds to a Scala `List` of the element type.
  given list: [element, topic]
  =>  ( element is Interoperable in Wit of topic )
  =>  ( List[element] is Interoperable in Wit of ("list" over topic) ) =
    Interoperable[List[element], Wit, ("list" over topic)]()

  // WIT `none` (produced by reading `option<T>` as `T | none`) is the absent `Optional` value.
  given none: (Unset.type is Interoperable in Wit of "none") =
    Interoperable[Unset.type, Wit, "none"]()

  // A WIT `option<T>` (read as `T | none`) corresponds to a Scala `Optional`. The `Mandatable`
  // constraint identifies the mandatory type `inner`, so the instance applies only to genuine
  // optionals and never competes with `inner`'s instance.
  given optional: [inner <: value, value >: Unset.type: Mandatable to inner, topic]
  =>  ( inner is Interoperable in Wit of topic )
  =>  ( value is Interoperable in Wit of (topic | "none") ) =
    Interoperable[value, Wit, (topic | "none")]()

  // The WIT declaration model, formerly the toplevel WitFunction, WitItem, WitInterface,
  // WitWorldModel, WitDocument and WitParseError
  // The declaration model of a WIT document, as `wit/1` atomizes it (`wit.md`). Unlike
  // `Wit.Dialect`, which flattens what foreign navigation does not need — enum and variant case
  // names, package structure, worlds' contents — this model retains the declared surface whole.
  case class Function
    ( name:        Text,
      parameters:  List[(Text, Foreign.Type)],
      result:      Optional[Foreign.Type] = Unset,
      static:      Boolean               = false,
      constructor: Boolean               = false )

  enum Item:
    case Alias(name: Text, target: Foreign.Type)
    case Record(name: Text, fields: List[(Text, Foreign.Type)])
    case Variant(name: Text, cases: List[(Text, Optional[Foreign.Type])])
    case Enumeration(name: Text, cases: List[Text])
    case Flags(name: Text, names: List[Text])
    case Resource(name: Text, methods: List[Wit.Function])
    case Function(function: Wit.Function)

    // One `use` clause: the interface it draws from (package-qualified or same-package) and the
    // (original, local) name pairs it introduces. Transparent to atomization — references are
    // encoded fully qualified — but load-bearing for the qualification itself.
    case Use(from: Text, names: List[(Text, Text)])

    def named: Text = this match
      case Alias(name, _)          => name
      case Record(name, _)         => name
      case Variant(name, _)        => name
      case Enumeration(name, _)    => name
      case Flags(name, _)          => name
      case Resource(name, _)       => name
      case Item.Function(function) => function.name
      case Use(from, _)            => from

  case class Interface(name: Text, items: List[Item])

  // A world's referenced imports and exports are interface ids; its *inline* items — `import
  // name: func(…)`, `export name: interface { … }` — define rather than reference, and are
  // carried as (name, function) pairs, the function absent for an inline interface.
  case class WorldModel
    ( name:          Text,
      imports:       List[Text],
      exports:       List[Text],
      inlineImports: List[(Text, Optional[Function])] = List(),
      inlineExports: List[(Text, Optional[Function])] = List() )

  case class Document
    ( packageName: Optional[Text],
      version:     Optional[Text],
      interfaces:  List[Interface],
      worlds:      List[WorldModel] )

  object Error:
    enum Reason(val number: Int) extends Clarification:
      case Syntax(detail: Text, near: Text)  extends Reason(1)
      case Unsupported(construct: Text)      extends Reason(2)
      case Duplicate(name: Text)             extends Reason(3)
      case Unresolved(name: Text)            extends Reason(4)

    given communicable: Reason is Communicable =
      case Reason.Syntax(detail, near) => m"$detail, near $near"

      case Reason.Unsupported(construct) =>
        m"the construct $construct is outside the grammar this parser accepts"

      case Reason.Duplicate(name)  => m"the definition $name appears twice"
      case Reason.Unresolved(name) => m"the type $name resolves to no declaration"

  // A WIT document could not be read. `Unsupported` is deliberately an error and not a silent
  // skip: a contract read partially is a smaller contract than the file declares, and every
  // claim computed from it would be unsound. `@unstable` items are `Unsupported` by design
  // (`wit.md` §4): an unstable item in a published contract would be a stable claim about an
  // unstable surface.
  case class Error(reason: Wit.Error.Reason)(using Diagnostics)
  extends fulminate.Error(59, 3, reason.number)(m"the WIT could not be read because $reason")

  // WitParser → Wit.Parser
  // A declaration parser for WIT (WebAssembly Interface Types), retaining what `wit/1` atomizes:
  // packages with their versions, interfaces with their full item vocabulary — records, variants,
  // enums, flags, resources, aliases, functions, `use` clauses — and worlds with their imports
  // and exports.
  //
  // A construct outside the vocabulary is a hard error, never a skip (`wit.md` §4). `@since`
  // gates are consumed — the lineage already records when an item arrived — while `@unstable`
  // is refused: an unstable item in a published contract would be a stable claim about an
  // unstable surface.
  object Parser:
    // Scoped to the parser, not the file: a file-level `::`/`Nil` import would re-point
    // the cons pattern for every other member of `Wit` too.
    import scala.collection.immutable.List as SList
    import scala.collection.immutable.{::, Nil as SNil}

    // One `Document` per `package` section: a curated `.wit` file may hold several packages
    // (the WASI subsets the backends carry do), and every interface and world belongs to the
    // package declared above it.
    def parse(source: Text): List[Document] raises Error =
      (documents(tokenize(source))).to(List)

    private def fail(detail: Text, tokens: SList[String]): Nothing raises Error =
      val near = Text(tokens.take(5).mkString(" "))
      abort(Error(Reason.Syntax(detail, if Primitive.isEmpty(near) then "the end" else near)))

    private def unsupported(construct: Text): Nothing raises Error =
      abort(Error(Reason.Unsupported(construct)))

    // --- lexing ---------------------------------------------------------------------------------

    // WIT identifiers are kebab-case words; `%` escapes a keyword. Package references
    // (`wasi:io/streams@0.2.0`) are lexed as words including `:`, `/`, `@` and version dots, so
    // one token carries one reference.
    private def tokenize(source: String): SList[String] =
      def skipLine(index: Int): Int =
        if index >= source.length || Primitive.charAt(source, index) == '\n' then index + 1
        else skipLine(index + 1)

      def skipBlock(index: Int): Int =
        if index + 1 >= source.length then source.length
        else if Primitive.charAt(source, index) == '*' && Primitive.charAt(source, index + 1) == '/'
        then index + 2
        else skipBlock(index + 1)

      def ident(char: Char): Boolean =
        char.isLetterOrDigit || char == '-' || char == '_' || char == '%'

      // The reference punctuation (`:`, `/`, `@`, `.`) joins a token only *between* ident
      // characters, so `wasi:io/streams@0.2.0` is one token while `value: u64` splits at the
      // colon and `one.{id}` splits at the dot.
      def glue(char: Char): Boolean =
        char == ':' || char == '/' || char == '@' || char == '.'

      def recur(index: Int, current: String, tokens: SList[String]): SList[String] =
        val flushed = if Primitive.isEmpty(current) then tokens else current :: tokens

        if index >= source.length then flushed.reverse else
          val char = Primitive.charAt(source, index)
          val next = if index + 1 < source.length then Primitive.charAt(source, index + 1) else ' '

          if char == '/' && next == '/' then recur(skipLine(index), "", flushed)
          else if char == '/' && next == '*' then recur(skipBlock(index + 2), "", flushed)
          else if ident(char) then recur(index + 1, current + char, tokens)
          else if glue(char) && !Primitive.isEmpty(current) && ident(next) then
            recur(index + 1, current + char, tokens)
          else if char == '@' && Primitive.isEmpty(current) && ident(next) then
            recur(index + 1, "@", tokens)
          else if char.isWhitespace then
            recur(index + 1, "", flushed)
          else
            recur(index + 1, "", char.tt :: flushed)

      recur(0, "", SList())

    // --- gates ----------------------------------------------------------------------------------

    private def gates(tokens: SList[String]): SList[String] raises Error = tokens match
      case "@since" :: "(" :: rest =>
        rest.dropWhile(_ != ")") match
          case ")" :: more => gates(more)
          case other       => fail("an unterminated @since gate", other)

      case "@unstable" :: _ => unsupported("an @unstable item")
      case _                => tokens

    // --- types ----------------------------------------------------------------------------------

    private val primitives: Set[String] =
      Set("bool", "u8", "u16", "u32", "u64", "s8", "s16", "s32", "s64", "f32", "f64", "char",
          "string")

    private def typeOf(tokens: SList[String]): (Foreign.Type, SList[String]) raises Error =
      tokens match
        case ("stream" | "future") :: _ => unsupported("a stream or future type")

        case name :: "<" :: rest =>
          def arguments(tokens: SList[String], acc: SList[Foreign.Type])
          :   (SList[Foreign.Type], SList[String]) raises Error =

            val (arg, after) = tokens match
              case "_" :: more => (Foreign.Type.Named("_"), more)
              case _           => typeOf(tokens)

            after match
              case "," :: more => arguments(more, arg :: acc)
              case ">" :: more => ((arg :: acc).reverse, more)
              case _           => fail("a type argument must be followed by `,` or `>`", after)

          val (args, after) = arguments(rest, SList())
          (Foreign.Type.Applied(name, args.to(List)), after)

        case name :: rest
            if name.stdlib.headOption.exists { char => char.isLetter || char == '%' } =>

          (Foreign.Type.Named(Text(name.stdlib.stripPrefix("%"))), rest)

        case _ => fail("a type was expected", tokens)

    // --- functions ------------------------------------------------------------------------------

    private def parameters(tokens: SList[String])
    :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[(Text, Foreign.Type)])
      :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

        tokens match
          case ")" :: rest => (acc.reverse.to(List), rest)
          case "," :: rest => recur(rest, acc)

          case name :: ":" :: rest =>
            val (typed, after) = typeOf(rest)
            recur(after, (Text(name.stdlib.stripPrefix("%")), typed) :: acc)

          case _ => fail("a parameter was expected", tokens)

      tokens match
        case "(" :: rest => recur(rest, SList())
        case _           => fail("a parameter list was expected", tokens)

    private def functionType(name: Text, tokens: SList[String], static: Boolean)
    :   (Function, SList[String]) raises Error =

      val afterAsync = tokens match
        case "async" :: rest => unsupported("an async function")
        case _               => tokens

      afterAsync match
        case "func" :: rest =>
          val (params, afterParams) = parameters(rest)

          val (result, afterResult) = afterParams match
            case "-" :: ">" :: more =>
              val (typed, after) = typeOf(more)
              (Optional(typed), after)

            case _ => (Unset, afterParams)

          afterResult match
            case ";" :: more => (Function(name, params, result, static), more)
            case _           => fail("a `;` was expected", afterResult)

        case _ => fail("`func` was expected", afterAsync)

    // --- interface items ------------------------------------------------------------------------

    private def nameList(tokens: SList[String])
    :   (List[(Text, Text)], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[(Text, Text)])
      :   (List[(Text, Text)], SList[String]) raises Error =

        tokens match
          case "}" :: rest => (acc.reverse.to(List), rest)
          case "," :: rest => recur(rest, acc)

          case name :: "as" :: alias :: rest =>
            recur(rest, (name, alias) :: acc)

          case name :: rest => recur(rest, (name, name) :: acc)
          case SNil         => fail("a use list is unterminated", tokens)

      tokens match
        case "{" :: rest => recur(rest, SList())
        case _           => fail("a `{` was expected", tokens)

    private def fieldList(tokens: SList[String], closer: Text)
    :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[(Text, Foreign.Type)])
      :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

        gates(tokens) match
          case "}" :: rest => (acc.reverse.to(List), rest)
          case "," :: rest => recur(rest, acc)

          case name :: ":" :: rest =>
            val (typed, after) = typeOf(rest)
            recur(after, (Text(name.stdlib.stripPrefix("%")), typed) :: acc)

          case _ => fail("a field was expected", tokens)

      recur(tokens, SList())

    private def caseList(tokens: SList[String])
    :   (List[(Text, Optional[Foreign.Type])], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[(Text, Optional[Foreign.Type])])
      :   (List[(Text, Optional[Foreign.Type])], SList[String]) raises Error =

        gates(tokens) match
          case "}" :: rest => (acc.reverse.to(List), rest)
          case "," :: rest => recur(rest, acc)

          case name :: "(" :: rest =>
            val (typed, after) = typeOf(rest)

            after match
              case ")" :: more => recur(more, (name, Optional(typed)) :: acc)
              case _           => fail("a `)` was expected", after)

          case name :: rest => recur(rest, (name, Unset) :: acc)
          case SNil         => fail("a case list is unterminated", tokens)

      recur(tokens, SList())

    private def bareList(tokens: SList[String])
    :   (List[Text], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[Text])
      :   (List[Text], SList[String]) raises Error =

        gates(tokens) match
          case "}" :: rest  => (acc.reverse.to(List), rest)
          case "," :: rest  => recur(rest, acc)
          case name :: rest => recur(rest, name :: acc)
          case SNil         => fail("a name list is unterminated", tokens)

      recur(tokens, SList())

    private def resourceBody(tokens: SList[String])
    :   (List[Function], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[Function])
      :   (List[Function], SList[String]) raises Error =

        gates(tokens) match
          case "}" :: rest => (acc.reverse.to(List), rest)

          case "constructor" :: "(" :: rest =>
            val (params, afterParams) = parameters("(" :: rest)

            afterParams match
              case ";" :: more =>
                recur(more, Function("constructor", params, constructor = true) :: acc)

              case _ => fail("a `;` was expected", afterParams)

          case name :: ":" :: "static" :: rest =>
            val (function, after) = functionType(Text(name.stdlib.stripPrefix("%")), rest, true)
            recur(after, function :: acc)

          case name :: ":" :: rest =>
            val (function, after) = functionType(Text(name.stdlib.stripPrefix("%")), rest, false)
            recur(after, function :: acc)

          case _ => fail("a resource member was expected", tokens)

      recur(tokens, SList())

    private def interfaceBody(tokens: SList[String])
    :   (List[Item], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[Item])
      :   (List[Item], SList[String]) raises Error =

        gates(tokens) match
          case "}" :: rest => (acc.reverse.to(List), rest)

          case "use" :: from :: "." :: rest =>
            val (names, after) = nameList(rest)

            after match
              case ";" :: more => recur(more, Item.Use(from, names) :: acc)
              case _           => fail("a `;` was expected", after)

          case "type" :: name :: "=" :: rest =>
            val (typed, after) = typeOf(rest)

            after match
              case ";" :: more => recur(more, Item.Alias(name, typed) :: acc)
              case _           => fail("a `;` was expected", after)

          case "record" :: name :: "{" :: rest =>
            val (fields, after) = fieldList(rest, "}")
            recur(after, Item.Record(name, fields) :: acc)

          case "variant" :: name :: "{" :: rest =>
            val (cases, after) = caseList(rest)
            recur(after, Item.Variant(name, cases) :: acc)

          case "enum" :: name :: "{" :: rest =>
            val (cases, after) = bareList(rest)
            recur(after, Item.Enumeration(name, cases) :: acc)

          case "flags" :: name :: "{" :: rest =>
            val (names, after) = bareList(rest)
            recur(after, Item.Flags(name, names) :: acc)

          case "resource" :: name :: "{" :: rest =>
            val (methods, after) = resourceBody(rest)
            recur(after, Item.Resource(name, methods) :: acc)

          case "resource" :: name :: ";" :: rest =>
            recur(rest, Item.Resource(name, List()) :: acc)

          case name :: ":" :: rest =>
            val (function, after) = functionType(Text(name.stdlib.stripPrefix("%")), rest, false)
            recur(after, Item.Function(function) :: acc)

          case construct :: _ => unsupported(construct)
          case SNil           => fail("an interface body is unterminated", tokens)

      recur(tokens, SList())

    // --- worlds ---------------------------------------------------------------------------------

    private def worldBody(name: Text, tokens: SList[String])
    :   (WorldModel, SList[String]) raises Error =

      def recur
        ( tokens:        SList[String],
          imports:       SList[Text],
          exports:       SList[Text],
          inlineImports: SList[(Text, Optional[Function])],
          inlineExports: SList[(Text, Optional[Function])] )
      :   (WorldModel, SList[String]) raises Error =

        def inlineItem(name: String, tokens: SList[String])
        :   (Optional[Function], SList[String]) raises Error =

          tokens match
            case "func" :: _ =>
              val (function, after) =
                functionType(Text(name.stdlib.stripPrefix("%")), tokens, false)

              (Optional(function), after)

            // An inline interface's body is parsed — so its vocabulary is still checked — but
            // only its name enters the world model.
            case "interface" :: "{" :: body =>
              val (_, after) = interfaceBody(body)
              (Unset, after)

            case _ => fail("`func` or `interface` was expected", tokens)

        gates(tokens) match
          case "}" :: rest =>
            val world =
              WorldModel
                ( name,
                  imports.reverse.to(List),
                  exports.reverse.to(List),
                  inlineImports.reverse.to(List),
                  inlineExports.reverse.to(List) )

            (world, rest)

          case "import" :: name :: ":" :: rest =>
            val (function, after) = inlineItem(name, rest)
            recur(after, imports, exports, (name, function) :: inlineImports, inlineExports)

          case "export" :: name :: ":" :: rest =>
            val (function, after) = inlineItem(name, rest)
            recur(after, imports, exports, inlineImports, (name, function) :: inlineExports)

          case "import" :: name :: ";" :: rest =>
            recur(rest, name :: imports, exports, inlineImports, inlineExports)

          case "export" :: name :: ";" :: rest =>
            recur(rest, imports, name :: exports, inlineImports, inlineExports)

          case "include" :: _ => unsupported("a world include")
          case construct :: _ => unsupported(construct)
          case SNil           => fail("a world body is unterminated", tokens)

      recur(tokens, SList(), SList(), SList(), SList())

    // --- documents ------------------------------------------------------------------------------

    private def documents(tokens: SList[String]): SList[Document] raises Error =
      def flush
        ( pkg:        Optional[Text],
          version:    Optional[Text],
          interfaces: SList[Interface],
          worlds:     SList[WorldModel],
          acc:        SList[Document] )
      :   SList[Document] =

        if pkg.absent && interfaces.isEmpty && worlds.isEmpty then acc
        else
          Document(pkg, version, interfaces.reverse.to(List), worlds.reverse.to(List)) :: acc

      def recur
        ( tokens:     SList[String],
          pkg:        Optional[Text],
          version:    Optional[Text],
          interfaces: SList[Interface],
          worlds:     SList[WorldModel],
          acc:        SList[Document] )
      :   SList[Document] raises Error =

        gates(tokens) match
          case SNil =>
            flush(pkg, version, interfaces, worlds, acc).reverse

          case "package" :: name :: ";" :: rest =>
            val at = Primitive.indexOf(name, '@')

            val (bare, declared) =
              if at < 0 then (name, Unset)
              else (Primitive.substring(name, 0, at), Optional(Primitive.substring(name, at + 1)))

            recur(rest, bare, declared, SList(), SList(),
                flush(pkg, version, interfaces, worlds, acc))

          case "interface" :: name :: "{" :: rest =>
            val (items, after) = interfaceBody(rest)
            recur(after, pkg, version, Interface(name, items) :: interfaces, worlds, acc)

          case "world" :: name :: "{" :: rest =>
            val (world, after) = worldBody(name, rest)
            recur(after, pkg, version, interfaces, world :: worlds, acc)

          case construct :: _ => unsupported(construct)

      recur(tokens, Unset, Unset, SList(), SList(), SList())

trait Wit extends Ecosystem:
  type Grammar = Wit.Dialect.type
  type Emission = "xenophile.Wasm$Invoke"
