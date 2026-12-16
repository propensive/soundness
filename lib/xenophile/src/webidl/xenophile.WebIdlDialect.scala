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

import java.util.concurrent.atomic as juca

import anticipation.*
import contingency.*
import denominative.*
import gossamer.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

// The WebIDL grammar for foreign navigation: a *projection* of `WebIdl.Parser`'s declaration
// model onto the flat form the JS backend marshals against — one reader per language, two
// views, exactly as `TypescriptDialect` projects from `Typescript.Parser`.
//
// The parser retains the declared surface faithfully — partiality, mixin identity, `[Exposed]`
// scopes, required-versus-optional dictionary members, enumeration values — and this
// projection deliberately erases what a navigation cannot use. An `interface` becomes a
// navigable foreign type whose members are its attributes, constants and named operations; a
// `dictionary` a record; an `enum` a `string`. Inheritance is flattened, so an inherited
// member (`Node`'s `nodeName` on an `HTMLElement`) resolves: each type's members include its
// base chain's and those of every mixin applied by `includes`, with its own overriding.
// `partial` bodies merge into the type they extend, and `typedef`/`enum` aliases resolve
// transitively. Special operations and intrinsic declarations are not navigable; constructors
// are not members, and are given apart, as `constructors`.
object WebIdlDialect extends Dialect:

  // Total, as `CHeader.Dialect.parse` is.
  def parse(source: Text): Map[Text, Map[Text, Prototype]] = safely(parse0(source)).or(Map())

  // The definitions last read, with the source they were read from. Each view of the
  // definitions is asked for with the same source, which is read once for them all.
  private val last: juca.AtomicReference[Optional[(Text, List[WebIdl.Definition])]] =
    juca.AtomicReference(Unset)

  private def read(source: Text): List[WebIdl.Definition] =
    // An absent value is a null reference, which this may hold.
    val held: Optional[(Text, List[WebIdl.Definition])] =
      Universal.cast[Optional[(Text, List[WebIdl.Definition])]](last.get())

    held.let { (text, definitions) => if text == source then definitions else Unset }.or:
      val definitions: List[WebIdl.Definition] = safely(WebIdl.Parser.parse(source)).or(Nil)
      last.set((source, definitions))

      definitions

  // The static members of an interface are those of the object of its name.
  override def statics(name: Text): Text = t"typeof $name"

  // An interface is found where its `[Exposed]` attribute says. One with no such attribute,
  // as a mixin or a dictionary has none, is found wherever what refers to it is.
  override def exposure(source: Text): Map[Text, List[Text]] =
    read(source).bind:
      case WebIdl.Definition.Interface(name, _, exposed, _, _, false, _, _) =>
        if exposed.nil then Nil else List(name -> exposed, statics(name) -> exposed)

      case _ =>
        Nil

    . to[Map]

  // An interface or dictionary may stand in for each type it inherits from, and for each mixin
  // it includes, or one of those does.
  override def ancestors(source: Text): Map[Text, List[Text]] =
    val definitions: List[WebIdl.Definition] = read(source)

    val direct: List[(Text, Text)] = definitions.bind:
      case WebIdl.Definition.Interface(name, parent, _, _, _, _, _, _) =>
        parent.lay(Nil): base => List(name -> base)

      case WebIdl.Definition.Dictionary(name, parent, _, _) =>
        parent.lay(Nil): base => List(name -> base)

      case WebIdl.Definition.Includes(target, mixin) =>
        List(target -> mixin)

      case _ =>
        Nil

    def above(name: Text, seen: List[Text]): List[Text] =
      direct.filter(_(0) == name).map(_(1)).filter(!seen.has(_)).fold(seen): (seen, base) =>
        above(base, seen + List(base))

    direct.map(_(0)).map { name => name -> above(name, Nil) }.to[Map]

  private def parse0(source: Text)(using Tactic[WebIdl.Error]): Map[Text, Map[Text, Prototype]] =
    val definitions: List[WebIdl.Definition] = read(source)

    val types: Registry[Text, Map[Text, Prototype]]^ = Registry()
    val parents: Registry[Text, Text]^ = Registry()
    val includes: Registry[Text, List[Text]]^ = Registry()
    val typedefs: Registry[Text, Foreign.Type]^ = Registry()

    def record(name: Text, parent: Optional[Text], members: Map[Text, Prototype]): Unit =
      types(name) = types.fetch(name, Map()) + members
      parent.let: base => parents(name) = base

    // The prototypes of a name which is overloaded are kept with the first of them.
    def overloaded(members: List[(Text, Prototype)]): Map[Text, Prototype] =
      members.fold(Map[Text, Prototype]()): (seen, member) =>
        val (name, prototype) = member

        val merged: Prototype = seen.at(name).lay(prototype): first =>
          first.copy(alternatives = first.alternatives + List(prototype))

        seen + Map(name -> merged)

    def navigable(members: List[WebIdl.Member], static: Boolean): Map[Text, Prototype] =
      overloaded:
        members.filter(_.static == static).bind: member =>
          // The `Optional` special keyword is bound to a typed local before it is read
          // (`wildApprox`).
          val special: Optional[Text] = member.special

          member.kind match
            case WebIdl.Member.Kind.Attribute | WebIdl.Member.Kind.Constant =>
              List(member.name -> Prototype(Unset, member.typed, writable = !member.readonly))

            case WebIdl.Member.Kind.Operation =>
              // A getter which takes a number is how a value of the type is indexed. It is
              // kept under a name no member has, whether or not it has a name of its own.
              val indexed: Boolean = special.lay(false)(_ == t"getter") && member.arguments.match
                case argument :: Nil => numbers.has(argument.typed.text)
                case _               => false

              val getter: List[(Text, Prototype)] =
                if !indexed then Nil
                else List(Dialect.Index -> Prototype(member.arguments.map(_.typed), member.typed))

              if member.name.s.isEmpty || special.present && !indexed then getter
              else
                val parameters = member.arguments.map(_.typed)
                val prototype = Prototype(parameters, member.typed, optional = spare(member))
                (member.name -> prototype) :: getter

            case WebIdl.Member.Kind.Constructor => Nil

    definitions.each:
      case WebIdl.Definition.Interface(name, parent, _, members, _, _, _, _) =>
        record(name, parent, navigable(members, false))
        val shared = navigable(members, true)
        val entries: List[(Text, Prototype)] = shared.to[List]
        if !entries.nil then record(statics(name), Unset, shared)

      case WebIdl.Definition.Dictionary(name, parent, fields, _) =>
        val members = fields.map: field =>
          field.name -> Prototype(Unset, field.typed, writable = true)

        record(name, parent, members.to[Map])

      case WebIdl.Definition.Namespace(name, _, members, _) =>
        record(name, Unset, navigable(members, false))

      case WebIdl.Definition.Enumeration(name, _) =>
        typedefs(name) = Foreign.Type.Named(t"string")

      case WebIdl.Definition.Alias(name, typed) =>
        typedefs(name) = typed

      case WebIdl.Definition.Includes(target, mixin) =>
        includes(target) = includes.at(target).or(Nil) + List(mixin)

      case WebIdl.Definition.CallbackFunction(_, _, _) => ()

    resolve
      ( flatten(Map.freeze(types), Map.freeze(parents), Map.freeze(includes)),
        Map.freeze(typedefs) )

  private val numbers: Set[Text] = Set(t"u8", t"u16", t"u32", t"u64", t"s8", t"s16", t"s32", t"s64")

  // How many of an operation's arguments, counted from the last, may be left out.
  private def spare(member: WebIdl.Member): Int =
    member.arguments.reverse.fold((0, true)): (state, argument) =>
      val (count, trailing) = state

      if trailing && (argument.optional || argument.variadic) then (count + 1, true)
      else (count, false)

    . apply(0)

  private def aliases(definitions: List[WebIdl.Definition]): Map[Text, Foreign.Type] =
    definitions.bind:
      case WebIdl.Definition.Enumeration(name, _) => List(name -> Foreign.Type.Named(t"string"))
      case WebIdl.Definition.Alias(name, typed)   => List(name -> typed)
      case _                                      => Nil

    . to[Map]

  // An interface is made by its constructor, or by one of them.
  override def constructors(source: Text): Map[Text, Prototype] =
    val definitions: List[WebIdl.Definition] = read(source)
    val typedefs: Map[Text, Foreign.Type] = aliases(definitions)

    definitions.bind:
      case WebIdl.Definition.Interface(name, _, _, members, _, _, _, _) =>
        val made = members.bind: member =>
          member.kind match
            case WebIdl.Member.Kind.Constructor =>
              val parameters = member.arguments.map: argument => expand(typedefs, argument.typed)
              List(Prototype(parameters, Foreign.Type.Named(name), optional = spare(member)))

            case _ =>
              Nil

        made match
          case prototype :: others => List(name -> prototype.copy(alternatives = others))
          case _                   => Nil

      case _ =>
        Nil

    . to[Map]

  // A dictionary is a record. A value of it must have each member it declares as `required`,
  // and each which a dictionary it inherits from does.
  override def records(source: Text): Map[Text, List[Text]] =
    val definitions: List[WebIdl.Definition] = read(source)

    val own: List[(Text, Optional[Text], List[Text])] = definitions.bind:
      case WebIdl.Definition.Dictionary(name, parent, fields, _) =>
        List((name, parent, fields.filter(_.required).map(_.name)))

      case _ =>
        Nil

    def required(name: Text, seen: List[Text]): List[Text] =
      if seen.has(name) then Nil
      else own.filter(_(0) == name).bind: (_, parent, fields) =>
        fields + parent.lay(Nil): base => required(base, name :: seen)

    own.map(_(0)).map { name => name -> required(name, Nil) }.to[Map]

  // A type with every `typedef`/`enum` alias in it resolved, transitively.
  private def expand(typedefs: Map[Text, Foreign.Type], foreign: Foreign.Type): Foreign.Type =
    foreign match
      case Foreign.Type.Named(name) =>
        typedefs.at(name).lay(foreign)(expand(typedefs, _))

      case Foreign.Type.Union(members) =>
        Foreign.Type.Union(members.map(expand(typedefs, _)))

      case Foreign.Type.Applied(constructor, arguments) =>
        Foreign.Type.Applied(constructor, arguments.map(expand(typedefs, _)))

  // A `callback` is a function type. So is a `callback interface`, which a function may
  // stand in for: it is called as the interface's one operation.
  override def callbacks(source: Text): Map[Text, Prototype] =
    val definitions: List[WebIdl.Definition] = read(source)

    val typedefs: Map[Text, Foreign.Type] = aliases(definitions)

    def function(arguments: List[WebIdl.Argument], result: Foreign.Type): Prototype =
      val parameters = arguments.map: argument => expand(typedefs, argument.typed)
      Prototype(parameters, expand(typedefs, result))

    definitions.bind:
      case WebIdl.Definition.CallbackFunction(name, result, arguments) =>
        List(name -> function(arguments, result))

      case WebIdl.Definition.Interface(name, _, _, members, _, _, _, true) =>
        val operations = members.bind: member =>
          member.kind match
            case WebIdl.Member.Kind.Operation => List(function(member.arguments, member.typed))
            case _                            => Nil

        operations match
          case operation :: _ => List(name -> operation)
          case _              => Nil

      case _ =>
        Nil

    . to[Map]

  // Flattens inheritance: each type's members are those of its base chain, then of every
  // applied mixin, then its own (so a type's own members override inherited ones of the same
  // name). A visited set guards against cycles.
  private def flatten
    ( types:    Map[Text, Map[Text, Prototype]],
      parents:  Map[Text, Text],
      includes: Map[Text, List[Text]] )
  :   Map[Text, Map[Text, Prototype]] =

    val empty = Map[Text, Prototype]()

    def collect(name: Text, visiting: Set[Text]): Map[Text, Prototype] =
      if visiting.has(name) then types.at(name).or(empty)
      else
        // the names on the path from the root, shared by every branch below, and as few as the
        // hierarchy is deep
        import proscenium.dysasymptotics.linearEdit
        val visiting2 = visiting :+ name
        val own = types.at(name).or(empty)

        val inherited = parents.at(name).lay(empty): base => collect(base, visiting2)

        val mixedIn = includes.at(name).or(Nil).fold(inherited): (acc, mixin) =>
          acc + collect(mixin, visiting2)

        mixedIn + own

    // The key is needed here, and `Map#map` maps values alone, so this goes through the pairs.
    types.to[List].map { (name, _) => (name, collect(name, Set())) }.to[Map]

  // Resolves every `typedef`/`enum` alias appearing in a member's types.
  private def resolve
    ( definitions: Map[Text, Map[Text, Prototype]], typedefs: Map[Text, Foreign.Type] )
  :   Map[Text, Map[Text, Prototype]] =

    def signature(sig: Prototype): Prototype =
      sig.copy
        ( parameters   = sig.parameters.let(_.map(expand(typedefs, _))),
          result       = expand(typedefs, sig.result),
          alternatives = sig.alternatives.map(signature(_)) )

    // `Map#map` maps values with the keys preserved.
    definitions.map: members => members.map(signature(_))
