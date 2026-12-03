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

import scala.collection.immutable.{List, Nil}
import scala.quoted.{Type, *}

import anticipation.*
import gigantism.*
import panopticon.*
import prepositional.*
import rudiments.*
import vacuous.*

object internal:
  def general[operand <: StaticAnnotation: Type, self: Type, plane: Type, limit: Type]
  :   Macro[self is Annotated by operand on plane under limit] =

    import quotes.reflect.{Annotated as _, *}

    val self = TypeRepr.of[self]
    val plane = TypeRepr.of[plane]
    val operand = TypeRepr.of[operand]
    val limit = TypeRepr.of[limit]
    val paramss = self.classSymbol.get.primaryConstructor.paramSymss
    val params = paramss.find(_.headOption.fold(false)(_.isTerm)).getOrElse(Nil)

    // `@experimental` is on every definition compiled with an experimental language feature
    // enabled, put there by the compiler; it is nobody's annotation, so it is never reported.
    val experimental = TypeRepr.of[scala.annotation.experimental].typeSymbol

    def field(name: String, annotations: List[Term]): Expr[(Text, Set[operand])] =
      '{(${Expr(name)}.tt, ${matching(annotations)}.pipe(_.to(Set)))}

    def matching(annotations: List[Term]): Expr[List[operand]] =
      Expr.ofList:
        annotations.filter(_.tpe <:< operand).filter(_.tpe.typeSymbol != experimental)
        . map(_.asExprOf[operand])
        . reverse

    if limit =:= TypeRepr.of[Any] then
      val annotations = matching(self.typeSymbol.annotations)

      // A field named by the plane must exist: the structure is known here, so a name which is
      // not a field is a mistake to report, not an empty answer (#2448). The named field is
      // the answer even if it carries none of the annotations, so that its lens is available.
      // Without a plane, a field is listed only if it carries one of them.
      val annotated: List[(String, Expr[(Text, Set[operand])])] =
        params.flatMap: param =>
          val found = param.annotations.filter(_.tpe <:< operand)

          if found.forall(_.tpe.typeSymbol == experimental) then Nil
          else List(param.name -> field(param.name, param.annotations))

      val fields = plane.literal[String].lay(annotated): name =>
        params.find(_.name == name) match
          case Some(param) =>
            List(name -> field(name, param.annotations))

          case None =>
            report.errorAndAbort(missing(self, name))

      if fields.size == 1
      then
        val name: String = fields.head(0)
        val target: TypeRepr = ConstantType(StringConstant(name))

        (params.find(_.name == name).get.info.asType, target.asType).absolve match
          case ('[topic], '[type target <: Label; target]) =>
            ' {
                Annotated.AnnotatedField[operand, self, plane, limit, topic, target]
                  ( $annotations.pipe(_.to(Set)),
                    ${Expr.ofList(fields.map(_(1)))}.pipe(_.to(Map)) )
              }
      else
        ' {
            Annotated.AnnotatedFields[operand, self, plane, limit]
              ( $annotations.pipe(_.to(Set)),
                ${Expr.ofList(fields.map(_(1)))}.pipe(_.to(Map)) )
          }

    else
      val subtypes = limit.typeSymbol.children.map: subtype =>
        '{(${Expr(subtype.name)}.tt, ${matching(subtype.annotations)}.pipe(_.to(Set)))}

      ' {
          Annotated.AnnotatedSubtypes[operand, self, plane, limit]
            ( ${Expr.ofList(subtypes)}.pipe(_.to(Map)) )
        }


  // Why a type has no field `name`, with the fields it does have.
  private def missing(using Quotes)(self: quotes.reflect.TypeRepr, name: String): String =
    val names = fieldSymbols(self).map(_.name).mkString(", ")
    val typeName = classOf(self).name

    if names.isEmpty then s"$typeName has no field $name; it has no fields"
    else s"$typeName has no field $name; its fields are $names"

  // The reason there is no `Annotated` instance, for the diagnostic given; it always aborts.
  def absent[operand <: StaticAnnotation: Type, self: Type, plane: Type, limit: Type]
  :   Macro[self is Annotated by operand on plane under limit] =

    import quotes.reflect.*

    val self = TypeRepr.of[self]
    val fields = fieldSymbols(self).map(_.name)

    TypeRepr.of[plane].literal[String].let: name =>
      if !fields.contains(name) then report.errorAndAbort(missing(self, name))

    report.errorAndAbort(s"the annotations of ${self.show} cannot be read")

  // The class a derivation is about. `classSymbol`, not `typeSymbol`: wisteria derives
  // `derivation & Product`, and an intersection has no type symbol, but its class symbol is
  // the class — `Order & Product` is `Order`.
  private def classOf(using Quotes)(self: quotes.reflect.TypeRepr): quotes.reflect.Symbol =
    val dealiased = self.dealias
    dealiased.classSymbol.getOrElse(dealiased.typeSymbol)

  // The primary constructor's term parameters: a case class's fields, in declaration order.
  private def fieldSymbols(using Quotes)(self: quotes.reflect.TypeRepr)
  :   List[quotes.reflect.Symbol] =

    classOf(self).primaryConstructor.paramSymss
    . find(_.headOption.fold(false)(_.isTerm))
    . getOrElse(Nil)

  // The string an annotation argument denotes when it is written as a literal — a bare `"…"`,
  // or a `t"…"` with no insertions, which gossamer expands to `"…".tt`, or `Text("…")`. A
  // derivation then bakes the string into its code as a constant, where it would otherwise
  // rebuild the annotation and read it back at runtime. Anything else is `Unset`, and the
  // caller falls back to rebuilding.
  private def literalText(using Quotes)(term: quotes.reflect.Term): Optional[String] =
    import quotes.reflect.*

    term match
      case Inlined(_, Nil, expr)           => literalText(expr)
      case Typed(expr, _)                  => literalText(expr)
      case Block(Nil, expr)                => literalText(expr)
      case Literal(StringConstant(string)) => string

      case Apply(function, List(argument)) =>
        val symbol = function.symbol
        val wrapper = symbol.name == "tt" || symbol.name == "apply"

        if wrapper && symbol.owner.fullName.startsWith("anticipation.") then literalText(argument)
        else Unset

      case _ =>
        Unset

  // The `@name` renames among `symbols` (fields or variants), resolved at expansion: a
  // `@name[format]` overrides a bare `@name` (`name[Any]`) on the same symbol, and a symbol
  // without either is absent. The result is the same `Map` the `Annotated`-based reading
  // produced, but as a literal: a rename written as a literal string is a constant in the
  // generated code, and one that is not is rebuilt and read once, at the derivation site —
  // rather than every `name` on every field being reconstructed inside a `Set` inside a `Map`
  // and filtered back out, at every expansion.
  private def renames[format: Type](using Quotes)(symbols: List[quotes.reflect.Symbol])
  :   Expr[Map[Text, Text]] =

    import quotes.reflect.*

    def rename(symbol: Symbol, operand: TypeRepr): Optional[Expr[Text]] =
      symbol.annotations.filter(_.tpe <:< operand).reverse.headOption match
        case None =>
          Unset

        case Some(annotation: Term) =>
          val literal: Optional[Expr[Text]] = annotation match
            case Apply(_, List(argument)) =>
              literalText(argument).let: string => '{${Expr(string)}.tt}

            case _ =>
              Unset

          // Not written as `or`'s argument: a quote passed directly to an inline method defined
          // in another file crashes the compiler before Scala 3.10.1.
          def spliced: Expr[Text] = '{${annotation.asExprOf[name[?]]}.name}

          literal.or(spliced)

    val pairs: List[Expr[(Text, Text)]] = symbols.flatMap: symbol =>
      val label: Expr[String] = Expr(symbol.name)
      val general = rename(symbol, TypeRepr.of[name[Any]])
      val specific = rename(symbol, TypeRepr.of[name[format]])

      specific.or(general).option.map: text => '{($label.tt, $text)}

    if pairs.isEmpty then '{Map[Text, Text]()} else '{Map.from(${Expr.ofList(pairs)})}

  def relabelling[self: Type, format: Type]: Macro[Map[Text, Text]] =
    import quotes.reflect.*
    renames[format](fieldSymbols(TypeRepr.of[self]))

  def variantRelabelling[self: Type, format: Type]: Macro[Map[Text, Text]] =
    import quotes.reflect.*
    renames[format](classOf(TypeRepr.of[self]).children)

  // The names of the fields carrying an `annotation`, as a literal `Set` of constants.
  def annotatedFields[self: Type, annotation: Type]: Macro[Set[Text]] =
    import quotes.reflect.*

    val operand = TypeRepr.of[annotation]

    val names: List[Expr[Text]] =
      fieldSymbols(TypeRepr.of[self]).filter(_.annotations.exists(_.tpe <:< operand)).map: field =>
        '{${Expr(field.name)}.tt}

    if names.isEmpty then '{Set[Text]()} else '{Set.from(${Expr.ofList(names)})}

  // The `annotation` on the type itself, rebuilt once at the expansion site — the last one
  // declared, as `Annotated`'s `annotations.head` read it — or `Unset`.
  def typeAnnotation[self: Type, annotation: Type]: Macro[Optional[annotation]] =
    import quotes.reflect.*

    val operand = TypeRepr.of[annotation]
    val found = classOf(TypeRepr.of[self]).annotations.filter(_.tpe <:< operand).reverse

    found.headOption match
      case Some(term) => '{${term.asExprOf[annotation]}: Optional[annotation]}
      case None       => '{Unset: Optional[annotation]}

  def dereferenceable[entity: Type, value: Type]: Macro[entity is Dereferenceable to value] =
    import quotes.reflect.*

    // The fields in the order they are declared (#2447): the primary constructor's parameters
    // first, then the rest by their position in the source. `fieldMembers` is in no particular
    // order.
    val members: List[Symbol] =
      val symbol = TypeRepr.of[entity].typeSymbol
      val parameters = symbol.primaryConstructor.paramSymss.flatten.filter(!_.isTypeParam)
      val fields = symbol.fieldMembers.filter(_.info <:< TypeRepr.of[value])
      val (declared, others) = fields.partition: field => parameters.exists(_.name == field.name)
      val ordered = parameters.flatMap: parameter => declared.find(_.name == parameter.name)

      ordered ++ others.sortBy(_.pos.fold(Int.MaxValue)(_.start))

    def namesList: Expr[List[Text]] = Expr.ofList:
      members.map: field => '{${Literal(StringConstant(field.name)).asExprOf[String]}.tt}

    def lambdaMap: Expr[List[(Text, entity => value)]] = Expr.ofList:
      members
      . map: field =>
          val name = '{${Literal(StringConstant(field.name)).asExprOf[String]}.tt}
          '{($name, (value: entity) => ${'value.asTerm.select(field).asExprOf[value]})}

    // A lens for each discovered field which is also a parameter of the primary constructor, so
    // that it can be written as well as read: the setter rebuilds the entity from its own fields
    // with one replaced. A field which is not a constructor parameter — a `val` computed in the
    // body — remains readable through `select` but has no lens, since there is nothing to write.
    // Nor does a field whose type is narrower than `value` (#1954): the setter would have to put
    // an arbitrary `value` into it, so a heterogeneous record dereferenced `to Any` reads every
    // field but writes none, rather than failing to derive at all. The lens's `Self` is the
    // field-name singleton, matching panopticon's own `deref`.
    def lensMap: Expr[List[(Text, Lens from entity onto value)]] =
      val symbol = TypeRepr.of[entity].typeSymbol
      val parameters = symbol.primaryConstructor.paramSymss.flatten.filter(!_.isTypeParam)
      val names = parameters.map(_.name).toSet

      Expr.ofList:
        members
        . filter(TypeRepr.of[value] <:< _.info)
        . filter: field => names.contains(field.name)
        . map: field =>
            val name = '{${Literal(StringConstant(field.name)).asExprOf[String]}.tt}

            val get: Expr[entity => value] =
              '{(entity: entity) => ${'entity.asTerm.select(field).asExprOf[value]}}

            val set: Expr[(entity, value) => entity] =
              '{ (entity: entity, replacement: value) =>
                  $ {
                      val arguments = parameters.map: parameter =>
                        if parameter.name == field.name then 'replacement.asTerm
                        else 'entity.asTerm.select(symbol.fieldMember(parameter.name))

                      Select(New(TypeTree.of[entity]), symbol.primaryConstructor)
                      . appliedToArgs(arguments)
                      . asExprOf[entity]
                    } }

            ConstantType(StringConstant(field.name)).asType.absolve match
              case '[type label; label] =>
                '{($name, Lens[label, entity, value]($get, $set))}

    ' {
        new Dereferenceable:
          type Self = entity
          type Result = value

          private val lambdas: scala.collection.immutable.Map[Text, Self => Result] =
            ${lambdaMap}.toMap

          private val lenses
          :   scala.collection.immutable.Map[Text, Lens from entity onto value] =

            ${lensMap}.toMap

          def names(entity: Self): proscenium.List[Text] = (${namesList}).to(proscenium.List)
          def select(entity: entity, name: Text): Result = lambdas(name)(entity)

          override def lens(name: Text): Optional[Lens from Self onto Result] =
            lenses.get(name).optional
      }
