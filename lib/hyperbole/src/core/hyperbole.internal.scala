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
package hyperbole

import scala.quoted.{Type, *}

import dotty.tools.*, dotc.util as dtdu

import anticipation.*
import contingency.*
import denominative.*
import escapade.*
import fulminate.*
import gigantism.*
import gossamer.*
import harlequin.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object internal:
  def introspection[value](value: Term of value, inlining: Term of Boolean): Macro[Tasty.Tree] =
    def serialize(tree: Tasty.Tree): Term of Tasty.Tree = tree match
      case Tasty.Tree(tag, typeName, name, expr, source, nodes, param, term, definitional) =>
        val nodes2: List[Term of Tasty.Tree] = nodes.map(serialize(_))
        // A concrete-scrutinee match, not an Optional combinator: an inline lambda whose
        // arms are quote literals crashes pickleQuotes (the aviation.internal caveat).
        val param2: Term of (? <: Optional[Text]) = param.absolve match
          case Unset       => '{Unset}
          case param: Text => Term(param)

        ' {
            Tasty.Tree
              ( ${Term(tag)},
                ${Term(typeName)},
                ${Term(name)},
                ${Term(expr)},
                ${Term(source)},
                ${Term.list[Tasty.Tree](nodes2)},
                Universal.cast[Optional[Text]]($param2),
                ${Term(term)},
                ${Term(definitional)} )
          }

    serialize(tastyTree[value](value, inlining))

  // What follows names every node, flag and property of the stock `quotes.reflect` API as that
  // API has them — it is a view of the stock tree, for whoever is working with it — and so it
  // is written against that API, as are the `semantics` macros which hand it a stock symbol.
  def tastyTree[value](expr: Expr[value], inlining0: Expr[Boolean])(using Quotes): Tasty.Tree =
    import quotes.reflect.*

    val inlining = inlining0.valueOrAbort
    val sources: Registry.Shared[Text, SourceCode] = Registry.Shared()

    def source(tree: Tree): Text = tree.pos match
      case position: dtdu.SourcePosition =>
        val init: Ordinal = position.lineContent.where(_ != ' ').or(Prim)

        val content: Text =
          val path = position.source.path

          val sourceCode = sources(_.at(path)).or:
            val highlighted = Scala.highlight(position.source.textContent)
            sources(_(path) = highlighted)
            highlighted

          // An inlined tree may be positioned in a source whose content is unavailable, so the
          // line may not exist at all: the read is inside the `try` as well as the segment.
          try
            val lineContent: Text = sourceCode.lines.readUnchecked(position.line).map(_.show).join
            lineContent.segment(position.startColumn.z thru position.endColumn.u)
          catch case e: Exception => ""

        ((" "*(position.startColumn - init.n0))+content)

      case _ =>
        ""

    extension (tastyTree: Tasty.Tree)
      def children(nodes2: Tree*): Tasty.Tree =
        tastyTree.copy(nodes = tastyTree.nodes + nodes2.map(TreeBuilder.expand(' ', _)))

      def typeChildren(nodes2: TypeRepr*): Tasty.Tree =
        tastyTree.copy(nodes = tastyTree.nodes + nodes2.map(TreeBuilder.expandType(_)))

      def typed(nodes2: Tree*): Tasty.Tree =
        tastyTree.copy(nodes = tastyTree.nodes + nodes2.map(TreeBuilder.expand('t', _)))

      def add(tag: Char, nodes2: Tree*): Tasty.Tree =
        tastyTree.copy(nodes = tastyTree.nodes + nodes2.map(TreeBuilder.expand(tag, _)))

    object TreeBuilder:
      def apply
        ( tag:       Char,
          typeName:  Text,
          name:      Text,
          tree:      Optional[Tree],
          repr:      Optional[Text] = Unset,
          parameter: Optional[Text] = Unset )
      :   Tasty.Tree =

        val shown = tree.let(_.show).or(repr.let(_.show)).or("")
        val code = tree.let(source(_)).or("")

        new Tasty.Tree(tag, typeName, name, shown, code, Nil, parameter, true, false)


      def repr(name: Text, repr: Optional[TypeRepr], parameter: Optional[Text] = Unset)
      :   Tasty.Tree =

        apply(' ', "", name, Unset, repr.let(stenography.internal.name(_)), parameter).typeNode

      def expandType(repr: TypeRepr): Tasty.Tree =
        repr match
          case TypeRef(ref, name) => TreeBuilder.repr("TypeRef", repr, name)

          case AndType(left, right) =>
            TreeBuilder.repr("AndType", repr).typeChildren(left, right)

          case OrType(left, right) =>
            TreeBuilder.repr("OrType", repr).typeChildren(left, right)

          case AppliedType(tycon, arguments) =>
            TreeBuilder.repr("AppliedType", repr).typeChildren(tycon :: arguments*)

          case AnnotatedType(underlying, term) =>
            TreeBuilder.repr("AnnotatedType", repr).typeChildren(underlying).children(term)

          case Refinement(parent, name, info) =>
            TreeBuilder.repr("Refinement", repr, name)
            . typeChildren(parent, info)

          case MatchType(bound, scrutinee, cases) =>
            TreeBuilder.repr("MatchType", repr).typeChildren(bound :: scrutinee :: cases*)

          case SuperType(thisType, superType) =>
            TreeBuilder.repr("SuperType", repr).typeChildren(thisType, superType)

          case ByNameType(byName) =>
            TreeBuilder.repr("ByNameType", repr).typeChildren(byName)

          case ParamRef(lambdaType, n) =>
            TreeBuilder.repr("ParamRef", repr, n.show).typeChildren(lambdaType)

          case ThisType(thisType) =>
            TreeBuilder.repr("ThisType", repr).typeChildren(thisType)

          case RecursiveThis(thisType) =>
            TreeBuilder.repr("RecursiveThis", repr).typeChildren(thisType)

          case RecursiveType(recursive) =>
            TreeBuilder.repr("RecursiveType", repr).typeChildren(recursive)

          case MethodType(names, params, result) =>
            TreeBuilder.repr("MethodType", repr, names.join(", "))
            . typeChildren(params :+ result*)

          case PolyType(names, bounds, result) =>
            TreeBuilder.repr("PolyType", repr, names.join(", "))
            . typeChildren(bounds :+ result*)

          case TypeLambda(names, bounds, result) =>
            TreeBuilder.repr("TypeLambda", repr, names.join(", "))
            . typeChildren(bounds :+ result*)

          case MatchCase(pattern, rhs) =>
            TreeBuilder.repr("MatchCase", repr).typeChildren(pattern, rhs)

          case TypeBounds(low, high) =>
            TreeBuilder.repr("TypeBounds", repr).typeChildren(low, high)

          case NoPrefix() =>
            TreeBuilder.repr("NoPrefix", repr)

          case FlexibleType(tpe) =>
            TreeBuilder.repr("FlexibleType", repr).typeChildren(tpe)

          case constant: ConstantType =>
            def value = Universal.toString(constant.constant.value)

            constant.constant.absolve match
              case BooleanConstant(_) => TreeBuilder.repr("BooleanConstant", repr, value)
              case ByteConstant(_)    => TreeBuilder.repr("ByteConstant", repr, value)
              case ShortConstant(_)   => TreeBuilder.repr("ShortConstant", repr, value)
              case IntConstant(_)     => TreeBuilder.repr("IntConstant", repr, value)
              case LongConstant(_)    => TreeBuilder.repr("LongConstant", repr, value)
              case FloatConstant(_)   => TreeBuilder.repr("FloatConstant", repr, value)
              case DoubleConstant(_)  => TreeBuilder.repr("DoubleConstant", repr, value)
              case CharConstant(_)    => TreeBuilder.repr("CharConstant", repr, value)
              case StringConstant(_)  => TreeBuilder.repr("StringConstant", repr, value)
              case UnitConstant()     => TreeBuilder.repr("UnitConstant", repr, "()")
              case NullConstant()     => TreeBuilder.repr("NullConstant", repr, "null")
              case ClassOfConstant(_) => TreeBuilder.repr("ClassOfConstant", repr, value)

          case TermRef(qual, name) =>
            TreeBuilder.repr("TermRef", repr, name).typeChildren(qual)

          case _ =>
            TreeBuilder.repr("unknown", repr)

      def expand(tag: Char, tree: Tree): Tasty.Tree =
        val typeName =
          safely:
            tree.asExpr match
              case '{$term: tpe} => stenography.internal.name[tpe]
              case _             => Unset

          . or("")

        tree match
          case typeTree: TypeTree => expandType(typeTree.tpe)

          case PackageClause(ref, chs) =>
            TreeBuilder(tag, typeName, "PackageClause", tree)
            . add('r', ref)
            . children(chs*)
            . definition

          case Import(expr, selectors) =>
            TreeBuilder(tag, typeName, "Import", tree)

          case Export(tree, selectors) =>
            TreeBuilder(tag, typeName, "Export", tree)

          case ClassDef(name, constructor, parents, selfOpt, body) =>
            TreeBuilder(tag, typeName, "ClassDef", tree, parameter = name)
            . children(body*)
            . definition

          case TypeDef(name, rhs) =>
            TreeBuilder(tag, typeName, "TypeDef", tree, parameter = name)
            . children(rhs)
            . typeNode
            . definition

          case Wildcard() =>
            TreeBuilder(tag, typeName, "Wildcard", tree)

          case This(qual) =>
            TreeBuilder(tag, typeName, "This", tree, parameter = qual.getOrElse(""))

          case New(tpt) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "New", tree)
            . children(tpt)

          case NamedArg(name, argument) =>
            TreeBuilder(tag, typeName, "NamedArg", tree, parameter = name)
            . add('a', argument)

          case Bind(name, term) =>
            TreeBuilder(tag, typeName, "Bind", tree, parameter = name)
            . children(term)

          case Typed(expr, tpt) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "Typed", tree)
            . children(expr)
            . typed(tpt)

          case TypedOrTest(focus, tpt) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "TypedOrTest", tree)
            . children(focus)
            . typed(tpt)

          case Inlined(call, bindings, child) =>
            if inlining then expand(tag, child) else
              TreeBuilder(tag, typeName, "Inlined", tree)
              . add('c', call.to(List)*)
              . add('b', bindings*)
              . children(child)

          case Apply(fun, arguments) =>
            TreeBuilder(tag, typeName, "Apply", tree)
            . children(fun)
            . add('a', arguments*)

          case Assign(lhs, rhs) =>
            TreeBuilder(tag, typeName, "Assign", tree)
            . add('d', lhs)
            . children(rhs)

          case TypeApply(fun, arguments) =>
            TreeBuilder(tag, typeName, "TypeApply", tree)
            . children(fun)
            . add('a', arguments*)

          case Select(qualifier, name) =>
            TreeBuilder(tag, typeName, "Select", tree, parameter = name)
            . children(qualifier)

          case SelectOuter(qualifier, name, levels) =>
            TreeBuilder(tag, typeName, "SelectOuter", tree, parameter = t"$name^$levels")
            . children(qualifier)

          case Singleton(ref) =>
            TreeBuilder(tag, typeName, "Singleton", tree)
            . typeNode
            . children(ref)

          case Super(qual, mix) =>
            TreeBuilder(tag, typeName, "Super", tree, parameter = mix.getOrElse(""))
            . children(qual)

          case Ident(name) =>
            TreeBuilder(tag, typeName, "Ident", tree, parameter = name)

          case If(cond, thenp, elsep) =>
            TreeBuilder(tag, typeName, "If", tree)
            . add('p', cond)
            . add('t', thenp)
            . add('f', elsep)

          case While(cond, body) =>
            TreeBuilder(tag, typeName, "While", tree)
            . add('p', cond)
            . children(body)

          case TypeIdent(name) =>
            TreeBuilder(tag, typeName, "TypeIdent", tree, parameter = name)
            . typeNode

          case TypeProjection(qualifier, name) =>
            TreeBuilder(tag, typeName, "TypeProjection", tree, parameter = name)
            . typeNode
            . children(qualifier)

          case TypeSelect(term, name) =>
            TreeBuilder(tag, typeName, "TypeIdent", tree, parameter = name)
            . typeNode
            . children(term)

          case Try(expr, cases, finalizer) =>
            TreeBuilder(tag, typeName, "Try", tree)
            . add('t', expr)
            . add('c', cases*)
            . add('f', finalizer.to(List)*)

          case Block(statements, last) =>
            TreeBuilder(tag, typeName, "Block", tree)
            . children(statements*)
            . add('r', last)

          case ByName(result) =>
            TreeBuilder(tag, typeName, "ByName", tree)
            . children(result)

          case Closure(focus, tpe) =>
            TreeBuilder(tag, typeName, "Closure", tree)
            . children(focus)

          case Literal(value) =>
            TreeBuilder(tag, typeName, "Literal", tree, parameter = value.show)

          case Lambda(defs, term) =>
            TreeBuilder(tag, typeName, "Lambda", tree)
            . add('a', defs*)
            . children(term)

          case LambdaTypeTree(tparams, body) =>
            TreeBuilder(tag, typeName, "LambdaTypeTree", tree)
            . add('a', tparams*)
            . children(body)
            . typeNode

          case TypeBoundsTree(low, high) =>
            TreeBuilder(tag, typeName, "TypeBoundsTree", tree)
            . add('l', low)
            . add('h', high)
            . typeNode

          case WildcardTypeTree() =>
            TreeBuilder(tag, typeName, "WildcardTypeTree", tree)
            . typeNode

          case TypeBind(name, tpt) =>
            val typeName = tpt.show
            TreeBuilder(tag, typeName, "TypeBind", tree, parameter = name)
            . typed(tpt)

          case TypeBlock(aliases, tpt) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "TypeBlock", tree)
            . add('a', aliases*)
            . typed(tpt)
            . typeNode

          case Match(selector, cases) =>
            TreeBuilder(tag, typeName, "Match", tree)
            . add('s', selector)
            . add('c', cases*)

          case MatchTypeTree(bound, selector, cases) =>
            TreeBuilder(tag, typeName, "MatchTypeTree", tree)
            . add('b', bound.to(List)*)
            . add('s', selector)
            . add('c', cases*)
            . typeNode

          case Applied(tpt, arguments) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "Applied", tree)
            . typed(tpt)
            . add('a', arguments*)
            . typeNode

          case Annotated(argument, annotation) =>
            TreeBuilder(tag, typeName, "Annotated", tree)
            . add('a', argument)
            . children(annotation)

          case Repeated(elems, tpt) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "Repeated", tree)
            . children(elems*)
            . typed(tpt)

          case Refined(tpt, refinements) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "Refined", tree)
            . typed(tpt)
            . add('m', refinements*)
            . typeNode

          case Return(expr, from) =>
            TreeBuilder(tag, typeName, "Return", tree)
            . children(expr)

          case Unapply(fun, implicits, patterns) =>
            TreeBuilder(tag, typeName, "Unapply", tree)
            . children(fun)
            . add('i', implicits*)
            . add('p', patterns*)

          case Alternatives(patterns) =>
            TreeBuilder(tag, typeName, "Alternatives", tree)
            . add('p', patterns*)
            . typeNode

          case TypeCaseDef(pattern, rhs) =>
            TreeBuilder(tag, typeName, "TypeCaseDef", tree)
            . add('p', pattern)
            . children(rhs)
            . typeNode

          case DefDef(name, paramss, tpt, rhs) =>
            val typeName = stenography.internal.name(tpt.tpe)

            val clauses = paramss.map:
              case TermParamClause(params) =>
                TreeBuilder('a', typeName, "TermParamClause", tree).add('a', params*)

              case TypeParamClause(params) =>
                TreeBuilder('t', typeName, "TypeParamClause", tree).add('a', params*)

              case clause =>
                panic(m"unexpected parameter clause: ${Universal.toString(clause)}")

            TreeBuilder(tag, typeName, "DefDef", tree, parameter = name)
            . copy(nodes = clauses.to(List))
            . typed(tpt)
            . children(rhs.to(List)*)
            . definition

          case SummonFrom(cases) =>
            TreeBuilder(tag, typeName, "SummonFrom", tree)
            . add('c', cases*)

          case ValDef(name, tpt, rhs) =>
            val typeName = stenography.internal.name(tpt.tpe)
            TreeBuilder(tag, typeName, "ValDef", tree, parameter = name)
            . typed(tpt)
            . children(rhs.to(List)*)
            . definition

          case CaseDef(pattern, guard, rhs) =>
            TreeBuilder(tag, typeName, "CaseDef", tree)
            . add('p', pattern)
            . add('g', guard.to(List)*)
            . children(rhs)

          case _ =>
            TreeBuilder
              ( tag,
                typeName,
                t"?${Universal.toString(tree)}: ${runtimeClass(tree).getName.nn}",
                tree )

    TreeBuilder.expand(' ', expr.asTerm)

  def semantics[meta: Type](using Quotes): Expr[Tasty.Symbol] =
    import quotes.reflect.*
    introspect(TypeRepr.of[meta].dealias.typeSymbol)

  def semantics()(using Quotes): Expr[Tasty.Symbol] =
    import quotes.reflect.*
    introspect(Symbol.spliceOwner)

  def semantics(expr: Expr[Any])(using Quotes): Expr[Tasty.Symbol] =
    import quotes.reflect.*

    introspect:
      expr.asTerm match
        case Inlined(_, _, value) => value.symbol
        case other                => other.symbol

  def introspect(using Quotes)(symbol: quotes.reflect.Symbol): Expr[Tasty.Symbol] =
    serialize(tastySymbol(symbol))

  def tastySymbol(using Quotes)(symbol: quotes.reflect.Symbol): Tasty.Symbol =
    import quotes.reflect.*

    def render(term: Term): Text = term match
      case Select(New(tree), right) => stenography.internal.name(tree.tpe)
      case Select(left, right)      => t"${render(left)}.$right"
      case Apply(left, params)      => t"${render(left)}(${params.map(render(_)).join(", ")})"
      case New(tree)                => stenography.internal.name(tree.tpe).show

      case TypeApply(subject, params) =>
        val params2 = params.map(_.tpe).map(stenography.internal.name(_)).join(", ")
        t"${render(subject)}[$params2]"

      case _ =>
        term.show.unless(_ => term.show.length > 12).or("...")

    def annotation(term: Term): Teletype = e"@${render(term)}"

    val flags: List[(Text, Boolean)] =
      List
        ( "abstract"          -> symbol.flags.is(Flags.Abstract),
          "abs-override"      -> symbol.flags.is(Flags.AbsOverride),
          "artifact"          -> symbol.flags.is(Flags.Artifact),
          "case"              -> symbol.flags.is(Flags.Case),
          "case-accessor"     -> symbol.flags.is(Flags.CaseAccessor),
          "contravariant"     -> symbol.flags.is(Flags.Contravariant),
          "covariant"         -> symbol.flags.is(Flags.Covariant),
          "deferred"          -> symbol.flags.is(Flags.Deferred),
          "empty-flags"       -> symbol.flags.is(Flags.EmptyFlags),
          "enum"              -> symbol.flags.is(Flags.Enum),
          "erased"            -> symbol.flags.is(Flags.Erased),
          "exported"          -> symbol.flags.is(Flags.Exported),
          "extension-method"  -> symbol.flags.is(Flags.ExtensionMethod),
          "field-accessor"    -> symbol.flags.is(Flags.FieldAccessor),
          "final"             -> symbol.flags.is(Flags.Final),
          "given"             -> symbol.flags.is(Flags.Given),
          "has-default"       -> symbol.flags.is(Flags.HasDefault),
          "implicit"          -> symbol.flags.is(Flags.Implicit),
          "infix"             -> symbol.flags.is(Flags.Infix),
          "inline"            -> symbol.flags.is(Flags.Inline),
          "invisible"         -> symbol.flags.is(Flags.Invisible),
          "java-defined"      -> symbol.flags.is(Flags.JavaDefined),
          "java-static"       -> symbol.flags.is(Flags.JavaStatic),
          "java-annotation"   -> symbol.flags.is(Flags.JavaAnnotation),
          "lazy"              -> symbol.flags.is(Flags.Lazy),
          "local"             -> symbol.flags.is(Flags.Local),
          "macro"             -> symbol.flags.is(Flags.Macro),
          "method"            -> symbol.flags.is(Flags.Method),
          "module"            -> symbol.flags.is(Flags.Module),
          "mutable"           -> symbol.flags.is(Flags.Mutable),
          "no-inits"          -> symbol.flags.is(Flags.NoInits),
          "opaque"            -> symbol.flags.is(Flags.Opaque),
          "open"              -> symbol.flags.is(Flags.Open),
          "override"          -> symbol.flags.is(Flags.Override),
          "package"           -> symbol.flags.is(Flags.Package),
          "param"             -> symbol.flags.is(Flags.Param),
          "param-accessor"    -> symbol.flags.is(Flags.ParamAccessor),
          "private"           -> symbol.flags.is(Flags.Private),
          "private-local"     -> symbol.flags.is(Flags.PrivateLocal),
          "protected"         -> symbol.flags.is(Flags.Protected),
          "scala2x"           -> symbol.flags.is(Flags.Scala2x),
          "sealed"            -> symbol.flags.is(Flags.Sealed),
          "stable-realizable" -> symbol.flags.is(Flags.StableRealizable),
          "synthetic"         -> symbol.flags.is(Flags.Synthetic),
          "trait"             -> symbol.flags.is(Flags.Trait),
          "transparent"       -> symbol.flags.is(Flags.Transparent) )

    val properties: List[(Text, Boolean)] =
      List
        ( "abstractType"        -> symbol.isAbstractType,
          "aliasType"           -> symbol.isAliasType,
          "anonymousClass"      -> symbol.isAnonymousClass,
          "anonymousFunction"   -> symbol.isAnonymousFunction,
          "bind"                -> symbol.isBind,
          "classConstructor"    -> symbol.isClassConstructor,
          "classDef"            -> symbol.isClassDef,
          "defDef"              -> symbol.isDefDef,
          "definedInCurrentRun" -> symbol.isDefinedInCurrentRun,
          "exists"              -> symbol.exists,
          "localDummy"          -> symbol.isLocalDummy,
          "noSymbol"            -> symbol.isNoSymbol,
          "packageDef"          -> symbol.isPackageDef,
          "refinementClass"     -> symbol.isRefinementClass,
          "superAccessor"       -> symbol.isSuperAccessor,
          "term"                -> symbol.isTerm,
          "type"                -> symbol.isType,
          "typeDef"             -> symbol.isTypeDef,
          "typeParam"           -> symbol.isTypeParam,
          "valDef"              -> symbol.isValDef )

    val prefix = symbol.fullName.skip(symbol.name.length, Rtl)

    def position: Text =
      symbol.pos.map: position =>
        if position.start == 0 then t"${position.sourceFile.path}"
        else if position.start == position.end
        then t"${position.sourceFile.name}:${position.start}"
        else t"${position.sourceFile.name}:${position.start}-${position.end}"

      . getOrElse("")

    val details: List[(Text, Text | List[Text])] =
      List
        ( "Owner"            -> symbol.owner.fullName,
          "Info"             -> symbol.info.show,
          "Position"         -> position,
          "Private within"   -> symbol.privateWithin.map(_.show).getOrElse(""),
          "Protected within" -> symbol.protectedWithin.map(_.show).getOrElse(""),
          "Documentation"    -> symbol.docstring.getOrElse(""),
          "Annotations"      -> (symbol.annotations.map(annotation(_).plain)).to(List),
          "Declared fields"  -> symbol.declaredFields.sortBy(_.name).map(_.name).to(List),
          "Field members"    -> symbol.fieldMembers.sortBy(_.name).map(_.name).to(List),
          "Declared methods" -> symbol.declaredMethods.sortBy(_.name).map(_.name).to(List),
          "Method members"   -> symbol.methodMembers.sortBy(_.name).map(_.name).to(List),
          "Declared types"   -> symbol.declaredTypes.sortBy(_.name).map(_.name).to(List),
          "Type members"     -> symbol.typeMembers.sortBy(_.name).map(_.name).to(List),
          "Declarations"     -> symbol.declarations.sortBy(_.name).map(_.name).to(List),
          "Children"         -> symbol.children.sortBy(_.name).map(_.name).to(List),

          "Parameters" ->
            (symbol.paramSymss.map(_.map(_.name).join("(", " ", ")"))).to(List),

          "All overridden symbols" -> symbol.allOverriddenSymbols.map(_.name).to(List),

          "Primary constructor" -> symbol.primaryConstructor.name,

          "Case fields" ->
            symbol.caseFields.map: field =>
              t"${field.name}: ${field.info}"

            . join("\n"),

          "Signature"        -> symbol.signature.resultSig,

          "Module class" ->
            (if symbol.moduleClass.exists then symbol.moduleClass.fullName else ""),

          "Companion class" ->
            (if symbol.companionClass.exists then symbol.companionClass.fullName else ""),

          "Companion module" ->
            (if symbol.companionModule.exists then symbol.companionModule.fullName else "") )

    Tasty.Symbol(prefix, symbol.name, flags, properties, details)

  def serialize(symbol: Tasty.Symbol): Macro[Tasty.Symbol] =
    // Lifted as a `String`, reconstructing the `Text` at runtime (`.tt`): `ToExpr[Text]` would
    // lift a reach capability into the generated code.
    def liftText(text: Text): Term of Text = Term(text)

    // Named defs, not combinator-lambda bodies: an inline lambda whose body is a quote literal
    // crashes wildApprox.
    def liftFlag(pair: (Text, Boolean)): Term of (Text, Boolean) =
      '{(${liftText(pair(0))}, ${Term(pair(1))})}

    def liftDetail(pair: (Text, List[Text] | Text)): Term of (? <: (Text, List[Text] | Text)) =
      pair.absolve match
        case (key, text: Text) => '{(${liftText(key)}, ${liftText(text)})}

        case (key, list: List[Text] @unchecked) =>
          '{(${liftText(key)}, ${Term.list[Text]((list: List[Text]).map(liftText))})}

    val flags = symbol.flags.map(liftFlag)
    val properties = symbol.properties.map(liftFlag)
    val details = symbol.details.map(liftDetail)

    ' {
        Tasty.Symbol
          ( ${Term(symbol.prefix)},
            ${Term(symbol.name)},
            ${Term.list[(Text, Boolean)](flags)},
            ${Term.list[(Text, Boolean)](properties)},
            ${Term.list[(Text, List[Text] | Text)](details)} )
      }
