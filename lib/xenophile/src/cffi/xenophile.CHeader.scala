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
import distillate.*
import fulminate.*
import murmuration.to

// The C header front end: the declaration model a header parses to, the `Dialect` that
// projects it for the FFI backends, the parser itself, and the error it raises. `Dialect`
// and `Parser` each keep their own imports, whose scopes differ from this file's.
object CHeader:
  // CDeclaration → CHeader.Declaration, CHeaderError → CHeader.Error
  // The declaration model of a C header, as `cheader/1` atomizes it (`cheader.md`). Unlike
  // `Dialect`, which canonicalizes for FFI marshalling — collapsing signedness, pointer
  // depth and enumerators, none of which a downcall needs — this model retains the declared
  // surface: exact arithmetic spellings, pointer structure, struct and union fields, and
  // enumerator names with their values.
  enum Declaration:
    case Function
      ( name:       Text,
        result:     Foreign.Type,
        parameters: List[Foreign.Type],
        variadic:   Boolean = false )

    case Alias(name: Text, target: Foreign.Type)

    case Structure
      ( name:   Text,
        union:  Boolean,
        fields: List[(Text, Foreign.Type)],
        opaque: Boolean = false )

    case Enumeration(name: Text, cases: List[(Text, Long)])

    def named: Text = this match
      case Function(name, _, _, _)  => name
      case Alias(name, _)           => name
      case Structure(name, _, _, _) => name
      case Enumeration(name, _)     => name

  object Error:
    enum Reason(val number: Int) extends Clarification:
      case Syntax(detail: Text, near: Text)  extends Reason(1)
      case Unsupported(construct: Text)      extends Reason(2)

    given communicable: Reason is Communicable =
      case Reason.Syntax(detail, near) => m"$detail, near $near"

      case Reason.Unsupported(construct) =>
        m"the construct $construct is outside the grammar this parser accepts"

  // A C header could not be read as declarations. `Unsupported` is deliberately an error and not
  // a silent skip: a partially-read header understates the contract, and every claim computed
  // from it would be unsound.
  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(59, 4, reason.number)(m"the C header could not be read because $reason")

  // CHeaderDialect → CHeader.Dialect
  // The C grammar for foreign navigation: a *projection* of `Parser`'s declaration model
  // onto the flat form the FFI backends marshal against — one reader per language, two views,
  // exactly as `Typescript.Dialect` projects from `Typescript.Parser`.
  //
  // The parser retains the declared surface faithfully — exact arithmetic spellings, pointer
  // structure, enumerators — and this projection deliberately erases what a downcall cannot use:
  // `struct`/`union` definitions become navigable foreign types whose members are their fields,
  // top-level prototypes become members of a synthetic `"library"` type, `enum`s are treated as
  // `int`, `typedef` aliases are resolved transitively, signedness and pointer depth collapse to
  // keep the FFM layouts correct, and a plain `char*` is the C-string type. Array fields,
  // function-pointer typedefs and opaque tags are outside the marshalling vocabulary and are not
  // navigable.
  object Dialect extends xenophile.Dialect:
    import anticipation.*
    import contingency.*
    import rudiments.*
    import vacuous.*

    import denominative.nil

    val library: Text = "library"

    // `Dialect.parse` is total: a header that does not parse defines nothing, and the macro
    // reports "the foreign type is not defined" from the empty result.
    def parse(source: Text): Map[Text, Map[Text, Prototype]] = safely(parse0(source)).or(Map())

    private def parse0(source: Text)(using Tactic[CHeader.Error]): Map[Text, Map[Text, Prototype]] =
      val declarations: List[Declaration] = Parser.parse(source)

      val typedefs: Map[Text, Foreign.Type] =
        declarations.sweep:
          case Declaration.Enumeration(name, _) => name -> Foreign.Type.Named("int")

          case Declaration.Alias(name, target) if !functionPointer(target) =>
            name -> project(target)

        . to[Map]

      val structs: Map[Text, Map[Text, Prototype]] =
        declarations.sweep:
          case Declaration.Structure(name, _, fields, false) =>
            val members = fields.filter { (_, typed) => !array(typed) }.map:
              (field, typed) => field -> Prototype(Unset, project(typed))

            name -> members.to[Map]

        . to[Map]

      val functions: Map[Text, Prototype] =
        declarations.sweep:
          case Declaration.Function(name, result, parameters, _) =>
            name -> Prototype(parameters.map(project(_)), project(result))

        . to[Map]

      // one library's functions are added, once, to the structures
      import proscenium.dysasymptotics.linearEdit
      val all = if functions.nil then structs else structs.define(library, functions)
      resolve(all, typedefs)

    private def functionPointer(typed: Foreign.Type): Boolean = typed match
      case applied: Foreign.Type.Applied =>
        applied.constructor == "fn" || applied.constructor == "variadic"

      case _ => false

    private def array(typed: Foreign.Type): Boolean = typed match
      case applied: Foreign.Type.Applied => applied.constructor == "array"
      case _                             => false

    // Collapses the parser's faithful types to the marshalling vocabulary. Only a *plain* `char*`
    // is the C-string type: `unsigned char*`/`signed char*` conventionally mean a byte buffer,
    // not text, so they stay pointers.
    private def project(typed: Foreign.Type): Foreign.Type = typed match
      case Foreign.Type.Named(name) => Foreign.Type.Named(canonical(name))

      case applied: Foreign.Type.Applied =>
        if applied.constructor == "ptr" then
          val (base, count) = unwrap(typed)

          if base == "char" && count == 1 then Foreign.Type.Named("string")
          else Foreign.Type.Applied("ptr", List(Foreign.Type.Named(canonical(base))))
        else if applied.constructor == "const" then
          // A `const` wrapper always carries its one operand; the `Optional` head is bound to a
          // typed local before it is read (`wildApprox`).
          val inner: Optional[Foreign.Type] = applied.arguments.head
          inner.lay(typed)(project(_))
        else
          Foreign.Type.Applied(applied.constructor, applied.arguments.map(project(_)))

      case other => other

    // The innermost named base beneath `ptr` and `const` wrappers, with the pointer depth.
    private def unwrap(typed: Foreign.Type): (Text, Int) = typed match
      case Foreign.Type.Named(name) => (name, 0)

      case applied: Foreign.Type.Applied =>
        // `const` and `ptr` always carry their one operand; the `Optional` head is bound to a
        // typed local before it is read (`wildApprox`).
        val operand: Optional[Foreign.Type] = applied.arguments.head

        if applied.constructor == "const" then operand.lay(("*", 0))(unwrap(_))
        else if applied.constructor == "ptr" then operand.lay(("*", 0)): argument =>
          val (base, inner) = unwrap(argument)
          (base, inner + 1)
        else ("*", 0)

      case _ => ("*", 0)

    // The width-exact and sign-qualified names map to the primitive of the same size, so the FFM
    // layout stays correct; widths without a matching primitive are left as-is.
    private def canonical(name: Text): Text = name match
      case "unsigned-int" | "int32_t" | "uint32_t"              => "int"
      case "unsigned-char" | "signed-char"                      => "char"
      case "unsigned-short"                                     => "short"
      case "long-long" | "unsigned-long" | "unsigned-long-long" => "long"
      case "int64_t" | "uint64_t" | "intptr_t" | "uintptr_t"    => "long"
      case "size_t" | "ssize_t"                                 => "long"
      case "long-double"                                        => "long double"
      case _                                                    => name

    // Resolves every `typedef` alias appearing in a type, transitively.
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
        Prototype(sig.parameters.let(_.map(expand)), expand(sig.result))

      // `Map#map` maps values with the keys preserved.
      definitions.map: members => members.map(signature(_))

  // CHeaderParser → CHeader.Parser
  // A declaration parser for C headers, retaining what `cheader/1` atomizes: prototypes with
  // exact arithmetic spellings and pointer structure, typedefs, structs and unions with their
  // fields, and enumerations with their enumerator values.
  //
  // Preprocessor lines are skipped by sanction (`cheader.md` §6: macros are not part of the
  // parsed vocabulary), and comments likewise; any other unrecognized construct is a hard error.
  object Parser:
    import scala.collection.immutable.List as SList
    import scala.collection.immutable.{::, Nil as SNil}

    import anticipation.*
    import contingency.*
    import gossamer.*
    import vacuous.*

    import Error.Reason

    def parse(source: Text): List[Declaration] raises Error =
      var tokens = tokenize(source)

      List.build[Declaration]: declarations =>
        while tokens.nonEmpty do
          val (declaration, rest) = item(tokens)
          declaration.let: value => declarations.add(value)
          tokens = rest

    private def fail(detail: Text, tokens: SList[String]): Nothing raises Error =
      val near = Text(tokens.take(6).mkString(" "))
      abort(Error(Reason.Syntax(detail, if Primitive.isEmpty(near) then "the end" else near)))

    private def unsupported(construct: Text): Nothing raises Error =
      abort(Error(Reason.Unsupported(construct)))

    // --- lexing ---------------------------------------------------------------------------------

    private def tokenize(source: String): SList[String] =
      def skipLine(index: Int): Int =
        if index >= source.length || Primitive.charAt(source, index) == '\n' then index + 1
        else skipLine(index + 1)

      def skipBlock(index: Int): Int =
        if index + 1 >= source.length then source.length
        else if Primitive.charAt(source, index) == '*' && Primitive.charAt(source, index + 1) == '/'
        then index + 2
        else skipBlock(index + 1)

      def ident(char: Char): Boolean = char.isLetterOrDigit || char == '_'

      def recur(index: Int, current: String, tokens: SList[String], line: Boolean)
      :   SList[String] =

        val flushed = if Primitive.isEmpty(current) then tokens else current :: tokens

        if index >= source.length then flushed.reverse else
          val char = Primitive.charAt(source, index)
          val next = if index + 1 < source.length then Primitive.charAt(source, index + 1) else ' '
          val next2 = if index + 2 < source.length then Primitive.charAt(source, index + 2) else ' '

          if char == '/' && next == '/' then recur(skipLine(index), "", flushed, true)
          else if char == '/' && next == '*' then recur(skipBlock(index + 2), "", flushed, line)
          else if char == '#' && line then recur(skipLine(index), "", flushed, true)
          else if char == '.' && next == '.' && next2 == '.' then
            recur(index + 3, "", "..." :: flushed, false)
          else if ident(char) then
            recur(index + 1, current + char, tokens, false)
          else if char == '\n' then
            recur(index + 1, "", flushed, true)
          else if char.isWhitespace then
            recur(index + 1, "", flushed, line)
          else
            recur(index + 1, "", char.tt :: flushed, false)

      recur(0, "", SList(), true)

    // --- types ----------------------------------------------------------------------------------

    // The canonical arithmetic spellings (`cheader.md` §7): sign and length normalize to one
    // hyphenated name, so `unsigned int` and `int unsigned` could never hash apart (the latter
    // is not accepted; C headers do not write it).
    private def baseType(tokens: SList[String]): (Foreign.Type, SList[String]) raises Error =
      def named(name: Text, rest: SList[String]): (Foreign.Type, SList[String]) =
        (Foreign.Type.Named(name), rest)

      tokens match
        case "unsigned" :: "long" :: "long" :: "int" :: rest => named("unsigned-long-long", rest)
        case "unsigned" :: "long" :: "long" :: rest          => named("unsigned-long-long", rest)
        case "unsigned" :: "long" :: "int" :: rest           => named("unsigned-long", rest)
        case "unsigned" :: "long" :: rest                    => named("unsigned-long", rest)
        case "unsigned" :: "short" :: "int" :: rest          => named("unsigned-short", rest)
        case "unsigned" :: "short" :: rest                   => named("unsigned-short", rest)
        case "unsigned" :: "char" :: rest                    => named("unsigned-char", rest)
        case "unsigned" :: "int" :: rest                     => named("unsigned-int", rest)
        case "unsigned" :: rest                              => named("unsigned-int", rest)
        case "signed" :: "char" :: rest                      => named("signed-char", rest)
        case "signed" :: "int" :: rest                       => named("int", rest)
        case "signed" :: rest                                => named("int", rest)
        case "long" :: "long" :: "int" :: rest               => named("long-long", rest)
        case "long" :: "long" :: rest                        => named("long-long", rest)
        case "long" :: "int" :: rest                         => named("long", rest)
        case "long" :: "double" :: rest                      => named("long-double", rest)
        case "long" :: rest                                  => named("long", rest)
        case "short" :: "int" :: rest                        => named("short", rest)
        case "short" :: rest                                 => named("short", rest)

        case ("struct" | "union" | "enum") :: tag :: rest =>
          named(tag, rest)

        case name :: rest
            if name.stdlib.headOption.exists { char => char.isLetter || char == '_' } =>

          named(name, rest)

        case _ => fail("a type was expected", tokens)

    // A type as it appears in a parameter, return or field position: qualifiers, a base, then
    // pointer structure. `const` on a by-value type is not contract and drops away; `const`
    // through a pointer is, and folds (`cheader.md` §7).
    private def typeOf(tokens: SList[String]): (Foreign.Type, SList[String]) raises Error =
      val (constant, afterConst) = tokens match
        case "const" :: rest    => (true, rest)
        case "volatile" :: rest => (false, rest)
        case _                  => (false, tokens)

      val (base, afterBase) = baseType(afterConst)

      def pointers(tokens: SList[String], typed: Foreign.Type, constant: Boolean)
      :   (Foreign.Type, SList[String]) =

        tokens match
          case "*" :: rest =>
            val pointee = if constant then Foreign.Type.Applied("const", List(typed)) else typed
            pointers(rest, Foreign.Type.Applied("ptr", List(pointee)), false)

          case "const" :: rest => pointers(rest, typed, constant)
          case _               => (typed, tokens)

      pointers(afterBase, base, constant)

    // --- parameters -----------------------------------------------------------------------------

    private def parameters(tokens: SList[String])
    :   (List[Foreign.Type], Boolean, SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[Foreign.Type])
      :   (List[Foreign.Type], Boolean, SList[String]) raises Error =

        tokens match
          case ")" :: rest          => (acc.reverse.to(List), false, rest)
          case "," :: rest          => recur(rest, acc)
          case "..." :: ")" :: rest => (acc.reverse.to(List), true, rest)

          case _ =>
            val (typed, afterType) = typeOf(tokens)

            // The parameter name is optional and never contract (C calls are positional); an
            // array suffix degrades to a pointer, which is what the caller passes.
            val afterName = afterType match
              case name :: rest if name.stdlib.headOption.exists { c => c.isLetter || c == '_' } =>
                rest
              case rest                                                                   => rest

            val (adjusted, afterArray) = afterName match
              case "[" :: "]" :: rest      => (Foreign.Type.Applied("ptr", List(typed)), rest)
              case "[" :: _ :: "]" :: rest => (Foreign.Type.Applied("ptr", List(typed)), rest)
              case rest                    => (typed, rest)

            recur(afterArray, adjusted :: acc)

      tokens match
        case "(" :: "void" :: ")" :: rest => (List(), false, rest)
        case "(" :: rest                  => recur(rest, SList())
        case _                            => fail("a parameter list was expected", tokens)

    // --- declarations ---------------------------------------------------------------------------

    private def fieldList(tokens: SList[String])
    :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

      def recur(tokens: SList[String], acc: SList[(Text, Foreign.Type)])
      :   (List[(Text, Foreign.Type)], SList[String]) raises Error =

        tokens match
          case "}" :: rest => (acc.reverse.to(List), rest)

          case _ =>
            val (typed, afterType) = typeOf(tokens)

            afterType match
              case name :: ";" :: rest => recur(rest, (name, typed) :: acc)

              case name :: "[" :: size :: "]" :: ";" :: rest =>
                val array = Foreign.Type.Applied("array", List(typed,
                    Foreign.Type.Named(size)))

                recur(rest, (name, array) :: acc)

              case _ => fail("a field was expected", afterType)

      recur(tokens, SList())

    // An enumerator's value in the forms `Long.decode` reads: an optional sign, then decimal,
    // `0x`/`0X`/`#` hexadecimal, or octal after a leading `0`.
    private def enumerator(value: String): Optional[Long] =
      val negative = Primitive.startsWith(value, "-")

      val unsigned =
        if negative || Primitive.startsWith(value, "+")
        then Primitive.substring(value, 1)
        else value

      val (digits, radix) =
        if Primitive.startsWith(unsigned, "0x") || Primitive.startsWith(unsigned, "0X")
        then (Primitive.substring(unsigned, 2), 16)
        else if Primitive.startsWith(unsigned, "#") then (Primitive.substring(unsigned, 1), 16)
        else if unsigned.length > 1 && Primitive.startsWith(unsigned, "0")
        then (Primitive.substring(unsigned, 1), 8)
        else (unsigned, 10)

      if Primitive.startsWith(digits, "-") || Primitive.startsWith(digits, "+") then Unset
      else Numerals.long((if negative then "-"+digits else digits), radix)(Unset)

    private def enumerators(tokens: SList[String])
    :   (List[(Text, Long)], SList[String]) raises Error =

      def recur(tokens: SList[String], next: Long, acc: SList[(Text, Long)])
      :   (List[(Text, Long)], SList[String]) raises Error =

        tokens match
          case "}" :: rest => (acc.reverse.to(List), rest)
          case "," :: rest => recur(rest, next, acc)

          case name :: "=" :: value :: rest =>
            val parsed =
              enumerator(value).or(fail("an enumerator value must be numeric", tokens))

            recur(rest, parsed + 1, (name, parsed) :: acc)

          case name :: rest => recur(rest, next + 1, (name, next) :: acc)
          case SNil         => fail("an enumerator list is unterminated", tokens)

      recur(tokens, 0L, SList())

    private def item(tokens: SList[String])
    :   (Optional[Declaration], SList[String]) raises Error =

      tokens match
        case ";" :: rest      => (Unset, rest)
        case "extern" :: rest => item(rest)
        case "static" :: rest => item(rest)

        case "typedef" :: ("struct" | "union") :: rest =>
          val union = tokens(1) == "union"

          rest match
            case tag :: "{" :: body =>
              val (fields, after) = fieldList(body)

              after match
                case alias :: ";" :: more =>
                  (Declaration.Structure(alias, union, fields), more)

                case _ => fail("a typedef name was expected", after)

            case "{" :: body =>
              val (fields, after) = fieldList(body)

              after match
                case alias :: ";" :: more =>
                  (Declaration.Structure(alias, union, fields), more)

                case _ => fail("a typedef name was expected", after)

            case tag :: alias :: ";" :: more =>
              (Declaration.Alias(alias, Foreign.Type.Named(tag)), more)

            case _ => fail("a struct typedef was expected", rest)

        case "typedef" :: "enum" :: rest =>
          rest match
            case "{" :: body =>
              val (cases, after) = enumerators(body)

              after match
                case alias :: ";" :: more => (Declaration.Enumeration(alias, cases), more)
                case _                    => fail("a typedef name was expected", after)

            case tag :: "{" :: body =>
              val (cases, after) = enumerators(body)

              after match
                case alias :: ";" :: more => (Declaration.Enumeration(alias, cases), more)
                case _                    => fail("a typedef name was expected", after)

            case _ => fail("an enum typedef was expected", rest)

        case "typedef" :: rest =>
          val (typed, afterType) = typeOf(rest)

          afterType match
            // A function-pointer typedef: `typedef ret (*name)(params);`.
            case "(" :: "*" :: name :: ")" :: more =>
              val (params, variadic, after) = parameters(more)
              val fn = Foreign.Type.Applied("fn", typed :: params)

              after match
                case ";" :: rest2 =>
                  val target = if variadic then Foreign.Type.Applied("variadic", List(fn)) else fn
                  (Declaration.Alias(name, target), rest2)

                case _ => fail("a `;` was expected", after)

            case name :: ";" :: more => (Declaration.Alias(name, typed), more)
            case _                   => fail("a typedef name was expected", afterType)

        case ("struct" | "union") :: tag :: "{" :: body =>
          val union = tokens.head == "union"
          val (fields, after) = fieldList(body)

          after match
            case ";" :: more => (Declaration.Structure(tag, union, fields), more)
            case _           => fail("a `;` was expected", after)

        case ("struct" | "union") :: tag :: ";" :: rest =>
          (Declaration.Structure(tag, tokens.head == "union", List(), opaque = true), rest)

        case "enum" :: tag :: "{" :: body =>
          val (cases, after) = enumerators(body)

          after match
            case ";" :: more => (Declaration.Enumeration(tag, cases), more)
            case _           => fail("a `;` was expected", after)

        case _ =>
          val (result, afterType) = typeOf(tokens)

          afterType match
            case name :: "(" :: _ =>
              val (params, variadic, after) = parameters(afterType.tail)

              after match
                case ";" :: more =>
                  (Declaration.Function(name, result, params, variadic), more)

                case _ => fail("a `;` was expected", after)

            case construct :: _ => unsupported(construct)
            case SNil           => fail("a declaration was expected", afterType)
