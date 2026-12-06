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
package adversaria

import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import panopticon.*
import prepositional.*
import rudiments.*
import vacuous.*

object internal:
  // The annotations among some which are of a type, as the set a derivation is given: the
  // last one written first.
  private def matching[operand: Lucid](annotations: List[Term])(using Quotes)
  :   Term of Set[operand] =

    // `@experimental` is on every definition compiled with an experimental language feature
    // enabled, put there by the compiler; it is nobody's annotation, so it is never reported.
    val found =
      annotations.filter(_.tpe <:< Type[operand])
      . filter(!_.tpe.<:<(Type[scala.annotation.experimental]))
      . map(_.narrow[operand])
      . reverse

    '{Set(${Term.varargs[operand](found)}*)}

  def general[operand <: StaticAnnotation: Lucid, self: Lucid, plane: Lucid, limit: Lucid]
    ( using Quotes )
  :   Term of (? <: (self is Annotated by operand on plane under limit)) =

    if Type[limit] =:= Type[Any] then
      val parameters = fieldSymbols(Type[self])
      val annotations = matching[operand](Type[self].symbol.lay(List[Term]())(_.annotations))

      // Whether a field carries one of the annotations sought, `@experimental` aside.
      def carries(parameter: Symbol.Field): Boolean =
        parameter.annotations.exists: annotation =>
          annotation.tpe <:< Type[operand]
          && !annotation.tpe.<:<(Type[scala.annotation.experimental])

      // A field named by the plane must exist: the structure is known here, so a name which is
      // not a field is a mistake to report, not an empty answer (#2448). The named field is
      // the answer even if it carries none of the annotations, so that its lens is available.
      // Without a plane, a field is listed only if it carries one of them.
      val annotated: List[Symbol.Field] = Type[plane] match
        case Type.Constant(name: String) =>
          List(parameters.seek(_.name.s == name).or(halt(missing(Type[self], name.tt))))

        case _ =>
          parameters.filter(carries)

      val entries: List[Term of (Text, Set[operand])] = annotated.map: parameter =>
        '{(${Term(parameter.name.s)}.tt, ${matching[operand](parameter.annotations)})}

      val fields: Term of Map[Text, Set[operand]] =
        '{Map(${Term.varargs[(Text, Set[operand])](entries)}*)}

      annotated match
        case field :: more if List.size(more) == 0 =>
          (field.info, Type.Constant(field.name.s)).absolve match
            case ('[topic], '[type target <: Label; target]) =>
              ' {
                  Annotated.AnnotatedField[operand, self, plane, limit, topic, target]
                    ( $annotations, $fields )
                }

        case _ =>
          '{Annotated.AnnotatedFields[operand, self, plane, limit]($annotations, $fields)}

    else
      val children = Type[limit].symbol.let:
        case Symbol.Class(limit) => limit.children
        case _                   => Unset

      val subtypes: List[Term of (Text, Set[operand])] = children.or(List()).map: subtype =>
        '{(${Term(subtype.name.s)}.tt, ${matching[operand](subtype.annotations)})}

      ' {
          Annotated.AnnotatedSubtypes[operand, self, plane, limit]
            ( Map(${Term.varargs[(Text, Set[operand])](subtypes)}*) )
        }


  // Why a type has no field `name`, with the fields it does have.
  private def missing(self: Type, name: Text)(using Quotes): Message =
    val names: Text = List.iterator(fieldSymbols(self)).map(_.name.s).mkString(", ").tt
    val typeName: Text = classOf(self).lay(self.show)(_.name)

    if names.s.isEmpty then m"$typeName has no field $name; it has no fields"
    else m"$typeName has no field $name; its fields are $names"

  // The reason there is no `Annotated` instance, for the diagnostic given; it always aborts.
  def absent[operand <: StaticAnnotation: Lucid, self: Lucid, plane: Lucid, limit: Lucid]
    ( using Quotes )
  :   Term of (? <: (self is Annotated by operand on plane under limit)) =

    Type[plane] match
      case Type.Constant(name: String) =>
        if !fieldSymbols(Type[self]).exists(_.name.s == name)
        then halt(missing(Type[self], name.tt))

      case _ =>
        ()

    halt(m"the annotations of ${Type[self].show} cannot be read")

  // The class a derivation is about. `classSymbol`, not `symbol`: wisteria derives
  // `derivation & Product`, and an intersection has no type symbol, but its class symbol is
  // the class — `Order & Product` is `Order`.
  private def classOf(self: Type)(using Quotes): Optional[Symbol.Class] =
    self.dealias.classSymbol

  // The primary constructor's term parameters: a case class's fields, in declaration order.
  private def fieldSymbols(self: Type)(using Quotes): List[Symbol.Field] =
    classOf(self).lay(List[Symbol.Field]()): symbol =>
      symbol.constructor.parameters.seek(List.size(_) > 0).or(List())

  // The string an annotation argument denotes when it is written as a literal — a bare `"…"`,
  // or a `t"…"` with no insertions, which gossamer expands to `"…".tt`, or `Text("…")`. A
  // derivation then bakes the string into its code as a constant, where it would otherwise
  // rebuild the annotation and read it back at runtime. Anything else is `Unset`, and the
  // caller falls back to rebuilding.
  private def literalText(term: Term)(using Quotes): Optional[String] = term match
    case Term.Inlined(bindings, body) if List.size(bindings) == 0 => literalText(body)
    case Term.Typed(body, _)                                      => literalText(body)
    case Term.Block(statements, body) if List.size(statements) == 0 => literalText(body)
    case Term.Literal(string: String)                             => string

    case Term.Apply(function, argument) =>
      function.symbol.let: symbol =>
        val wrapper = symbol.name.s == "tt" || symbol.name.s == "apply"
        val owner = symbol.owner.lay("")(_.fullName.s)
        if wrapper && owner.startsWith("anticipation.") then literalText(argument) else Unset

    case _ =>
      Unset

  // The `@name` renames among `symbols` (fields or variants), resolved at expansion: a
  // `@name[format]` overrides a bare `@name` (`name[Any]`) on the same symbol, and a symbol
  // without either is absent. The result is the same `Map` the `Annotated`-based reading
  // produced, but as a literal: a rename written as a literal string is a constant in the
  // generated code, and one that is not is rebuilt and read once, at the derivation site —
  // rather than every `name` on every field being reconstructed inside a `Set` inside a `Map`
  // and filtered back out, at every expansion.
  private def renames[format: Lucid](symbols: List[Symbol])(using Quotes)
  :   Term of Map[Text, Text] =

    def rename(symbol: Symbol, operand: Type): Optional[Term of Text] =
      symbol.annotations.filter(_.tpe <:< operand).reverse match
        case annotation :: _ =>
          val literal: Optional[Term of Text] = annotation match
            case Term.Apply(_, argument) =>
              literalText(argument).let: string => '{${Term(string)}.tt}

            case _ =>
              Unset

          // Not written as `or`'s argument: a quote passed directly to an inline method defined
          // in another file crashes the compiler before Scala 3.10.1.
          def spliced: Term of Text = '{${annotation.narrow[name[?]]}.name}

          literal.or(spliced)

        case _ =>
          Unset

    val pairs = symbols.bind: symbol =>
      val label: Term of String = Term(symbol.name.s)
      val general = rename(symbol, Type[name[Any]])
      val specific = rename(symbol, Type[name[format]])

      specific.or(general).lay(List[Term of (Text, Text)]()): text =>
        val pair: Term of (Text, Text) = '{($label.tt, $text)}
        List(pair)

    '{Map(${Term.varargs[(Text, Text)](pairs)}*)}

  def relabelling[self: Lucid, format: Lucid](using Quotes): Term of Map[Text, Text] =
    renames[format](fieldSymbols(Type[self]))

  def variantRelabelling[self: Lucid, format: Lucid](using Quotes): Term of Map[Text, Text] =
    renames[format](classOf(Type[self]).lay(List[Symbol]())(_.children))

  // The names of the fields carrying an `annotation`, as a literal `Set` of constants.
  def annotatedFields[self: Lucid, annotation: Lucid](using Quotes): Term of Set[Text] =
    val annotated =
      fieldSymbols(Type[self]).filter(_.annotations.exists(_.tpe <:< Type[annotation]))

    val names: List[Term of Text] = annotated.map: field => '{${Term(field.name.s)}.tt}

    '{Set(${Term.varargs[Text](names)}*)}

  // The `annotation` on the type itself, rebuilt once at the expansion site — the last one
  // declared, as `Annotated`'s `annotations.head` read it — or `Unset`.
  def typeAnnotation[self: Lucid, annotation: Lucid](using Quotes)
  :   Term of Optional[annotation] =

    val annotations = classOf(Type[self]).lay(List[Term]())(_.annotations)

    annotations.filter(_.tpe <:< Type[annotation]).reverse match
      case term :: _ => '{${term.narrow[annotation]}: Optional[annotation]}
      case _         => '{Unset: Optional[annotation]}

  def dereferenceable[entity: Lucid, value: Lucid](using Quotes)
  :   Term of (? <: (entity is Dereferenceable to value)) =

    // The class of the type's values, which for an object's type is the object's own.
    val symbol: Symbol.Class =
      Type[entity].classSymbol.or(halt(m"the type ${Type[entity].show} has no class"))

    val parameters: List[Symbol.Field] = symbol.constructor.parameters.bind(identity(_))

    // The fields in the order they are declared (#2447): the primary constructor's parameters
    // first, then the rest of the class's own in the order it declares them, then those it
    // inherits. A class's values are in no particular order, and a definition read from a
    // class file has no position to sort by.
    val readable: List[Symbol.Field] =
      val fields = symbol.values.filter(_.info <:< Type[value])
      def among(names: List[Symbol.Field]): List[Symbol.Field] = names.bind: named =>
        fields.seek(_.name == named.name).lay(List[Symbol.Field]())(List(_))

      def within(found: List[Symbol.Field], field: Symbol.Field): Boolean =
        found.exists(_.name == field.name)

      val declared: List[Symbol.Field] = among(parameters)
      val own: List[Symbol.Field] = among(symbol.ownValues).filter(!within(declared, _))

      val inherited: List[Symbol.Field] = fields.filter: field =>
        !within(declared, field) && !within(own, field)

      List(declared, own, inherited).bind(identity(_))

    def label(field: Symbol): Term of Text = '{${Term(field.name.s)}.tt}

    val readers: List[Term of (? <: (Text, entity => value))] = readable.map: field =>
      '{(${label(field)}, (value: entity) => ${'value.term.select(field).narrow[value]})}

    // A lens for each discovered field which is also a parameter of the primary constructor, so
    // that it can be written as well as read: the setter rebuilds the entity from its own fields
    // with one replaced. A field which is not a constructor parameter — a `val` computed in the
    // body — remains readable through `select` but has no lens, since there is nothing to write.
    // Nor does a field whose type is narrower than `value` (#1954): the setter would have to put
    // an arbitrary `value` into it, so a heterogeneous record dereferenced `to Any` reads every
    // field but writes none, rather than failing to derive at all. The lens's `Self` is the
    // field-name singleton, matching panopticon's own `deref`.
    val writable: List[Symbol.Field] =
      readable.filter(Type[value] <:< _.info).filter: field =>
        parameters.exists(_.name == field.name)

    val writers: List[Term of (? <: (Text, Lens from entity onto value))] = writable.map: field =>
      Type.Constant(field.name.s).absolve match
        case '[type label; label] =>
          ' {
              ( ${label(field)},
                Lens[label, entity, value]
                  ( (entity: entity) => ${'entity.term.select(field).narrow[value]},
                    (entity: entity, replacement: value) =>
                      $ {
                          val arguments: List[Term] = parameters.map: parameter =>
                            if parameter.name == field.name then 'replacement.term else
                              val member = symbol.values.seek(_.name == parameter.name).or:
                                halt(m"the parameter ${parameter.name} is not a field")

                              'entity.term.select(member)

                          Term.construct(Type[entity], arguments*).narrow[entity]
                        } ) )
            }

    ' {
        new Dereferenceable:
          type Self = entity
          type Result = value

          private val lambdas: scala.collection.immutable.Map[Text, Self => Result] =
            scala.collection.immutable.Map(${Term.varargs[(Text, entity => value)](readers)}*)

          private val lenses
          :   scala.collection.immutable.Map[Text, Lens from entity onto value] =

            scala.collection.immutable.Map
              ( ${Term.varargs[(Text, Lens from entity onto value)](writers)}* )

          def names(entity: Self): List[Text] = List(${Term.varargs[Text](readable.map(label))}*)
          def select(entity: entity, name: Text): Result = lambdas(name)(entity)

          override def lens(name: Text): Optional[Lens from Self onto Result] =
            lenses.get(name).optional
      }
