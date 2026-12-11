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
package gigantism

import scala.quoted.Quotes
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.changeNonLocalOwners
import dotty.tools.dotc.core.{Contexts, Symbols, Types}
import dotty.tools.dotc.typer.Implicits

import anticipation.*
import vacuous.*

// The shapes of a term which decide what is evaluated, and of one which is a function: they
// are members of `Term`, as its other shapes are, and are written here only so that neither
// file is long.
trait TermShapes:
  // The shape of a term which chooses a value by the first of its cases to match a scrutinee.
  opaque type Match <: Term = Term

  object Match:
    given test: TypeTest[Optional[Tree], Match] = shapeTest(_.isInstanceOf[tpd.Match])

    def apply(scrutinee: Term, cases: List[Case])(using Quotes): Match =
      given Contexts.Context = context
      val raw = List.iterator(cases).map(value => Universal.cast[tpd.CaseDef](value.rawTree)).toList
      positioned(tpd.Match(scrutinee.tree, raw))

    def unapply(term: Match): (Term, List[Case]) = (term.scrutinee, term.cases)

    extension (term: Match)
      def scrutinee: Term = wrapTerm(Universal.cast[tpd.Match](term.tree).selector)

      def cases: List[Case] =
        Universal.cast[List[Case]](List.from(Universal.cast[tpd.Match](term.tree).cases))

  // A case of a `match`, or of a partial function: a pattern, perhaps a guard, and the term
  // which is its value where the pattern matches and the guard holds. It is not itself a term.
  opaque type Case <: Tree = Tree

  object Case:
    given test: TypeTest[Optional[Tree], Case] = shapeTest(_.isInstanceOf[tpd.CaseDef])

    def apply(pattern: Pattern, guard: Optional[Term], body: Term)(using Quotes): Case =
      given Contexts.Context = context

      val condition: tpd.Tree =
        if Universal.cast[AnyRef | Null](guard) == null then tpd.EmptyTree
        else Universal.cast[tpd.Tree](guard)

      positioned(tpd.CaseDef(pattern.rawTree, condition, body.tree))

    def apply(pattern: Pattern, body: Term)(using Quotes): Case = apply(pattern, Unset, body)

    def unapply(clause: Case): (Pattern, Optional[Term], Term) =
      (clause.pattern, clause.guard, clause.body)

    extension (clause: Case)
      def pattern: Pattern = Universal.cast[Pattern]
        ( Universal.cast[tpd.CaseDef](clause.rawTree).pat )
      def body: Term = wrapTerm(Universal.cast[tpd.CaseDef](clause.rawTree).body)

      def guard: Optional[Term] =
        val guard = Universal.cast[tpd.CaseDef](clause.rawTree).guard
        if guard.isEmpty then Unset else wrapTerm(guard)

  // The shape of a term which is one of two, by a condition.
  opaque type If <: Term = Term

  object If:
    given test: TypeTest[Optional[Tree], If] = shapeTest(_.isInstanceOf[tpd.If])

    def apply(condition: Term, affirmative: Term, negative: Term)(using Quotes): If =
      positioned(tpd.If(condition.tree, affirmative.tree, negative.tree)(using context))

    def unapply(term: If): (Term, Term, Term) =
      val raw = Universal.cast[tpd.If](term.tree)
      (wrapTerm(raw.cond), wrapTerm(raw.thenp), wrapTerm(raw.elsep))

  // The shape of a term which evaluates another for as long as a condition holds.
  opaque type While <: Term = Term

  object While:
    given test: TypeTest[Optional[Tree], While] = shapeTest(_.isInstanceOf[tpd.WhileDo])

    def apply(condition: Term, body: Term)(using Quotes): While =
      positioned(tpd.WhileDo(condition.tree, body.tree)(using context))

    def unapply(term: While): (Term, Term) =
      val raw = Universal.cast[tpd.WhileDo](term.tree)
      (wrapTerm(raw.cond), wrapTerm(raw.body))

  // The shape of a term which gives a `var` a new value.
  opaque type Assign <: Term = Term

  object Assign:
    given test: TypeTest[Optional[Tree], Assign] = shapeTest(_.isInstanceOf[tpd.Assign])

    def apply(target: Term, value: Term)(using Quotes): Assign =
      positioned(tpd.Assign(target.tree, value.tree)(using context))

    def unapply(term: Assign): (Term, Term) =
      val raw = Universal.cast[tpd.Assign](term.tree)
      (wrapTerm(raw.lhs), wrapTerm(raw.rhs))

  // The shape of a term which is `this`: the instance of the class it names.
  opaque type This <: Term = Term

  object This:
    given test: TypeTest[Optional[Tree], This] = shapeTest(_.isInstanceOf[tpd.This])

    def apply(symbol: Symbol.Class)(using Quotes): This =
      given Contexts.Context = context
      positioned(tpd.This(symbol.raw.asClass))

    def unapply(term: This)(using Quotes): Some[Symbol] =
      Some(wrapSymbol(term.tree.symbol(using context)))

  // The shape of what `Term.search` leaves when it finds no given instance. It is not a term
  // which can be spliced. A search which found no candidate at all leaves a bare
  // `Term.Ident`; one which found a candidate that needs another given it could not find
  // leaves the application of that candidate, a `Term.Apply`, or, of an inline one, a
  // `Term.Inlined` whose `call` it is.
  opaque type Failure <: Term = Term

  object Failure:
    given test: TypeTest[Optional[Tree], Failure] =
      shapeTest(_.tpe.isInstanceOf[Implicits.SearchFailureType])

    def unapply(term: Failure)(using Quotes): Some[Text] = Some(term.explanation)

    extension (term: Failure)
      // The compiler's account of the failure, in the words it would use to report it.
      def explanation(using Quotes): Text =
        Universal.cast[Implicits.SearchFailureType](term.tree.tpe).explanation(using context).tt

      // The account which a diagnostic given, one that aborts with a message of its own
      // instead of being an instance, gave of the failure, if one was a candidate.
      def diagnosis(using Quotes): Optional[Text] = term.tree.tpe match
        case failure: Implicits.DiagnosticFailure => failure.msg(using context).message.tt
        case _                                    => Unset

  // The shape of a term which is `new` of a type, before its constructor is applied; a new
  // instance is made with `Term.construct`.
  opaque type New <: Term = Term

  object New:
    given test: TypeTest[Optional[Tree], New] = shapeTest(_.isInstanceOf[tpd.New])
    def unapply(term: New): Some[Type] = Some(wrapType(Universal.cast[tpd.New](term.tree).tpt.tpe))

  // The shape of a term which is the elements of a repeated argument, written out. It is found
  // beneath a `Term.Typed`; `Term.Variadic` matches the two together, and `Term.variadic` makes
  // them.
  opaque type Repeated <: Term = Term

  object Repeated:
    given test: TypeTest[Optional[Tree], Repeated] = shapeTest(_.isInstanceOf[tpd.SeqLiteral])

    // The elements alone, of a given type, which are not yet an argument: `Term.Typed` makes
    // them one, at the type of the repeated parameter they are for, where that is not the
    // compiler's own `element*`, which `Term.variadic` ascribes.
    def apply(element: Type, elements: Term*)(using Quotes): Repeated =
      given Contexts.Context = context
      val raw = List.iterator(elements).map(_.tree).toList
      positioned(tpd.SeqLiteral(raw, typeTree(element.rawType)))

    def unapplySeq(term: Repeated): Some[scala.Seq[Term]] =
      Some(Universal.cast[tpd.SeqLiteral](term.tree).elems.map(wrapTerm(_)))

  // The shape of a term which makes a function value of a method: what a lambda ends in,
  // after the definition of the method which is its body.
  opaque type Closure <: Term = Term

  object Closure:
    given test: TypeTest[Optional[Tree], Closure] = shapeTest(_.isInstanceOf[tpd.Closure])

    def unapply(term: Closure): Some[Term] =
      Some(wrapTerm(Universal.cast[tpd.Closure](term.tree).meth))

  // The shape of a term which is a function literal: its parameters, and its body. A partial
  // function written as cases is one, whose body is a `Term.Match`, and so is a context
  // function, whose parameters are those it takes implicitly.
  opaque type Lambda <: Term = Term

  object Lambda:
    private def method(tree: tpd.Tree)(using Contexts.Context): tpd.DefDef | Null = tree match
      case tpd.Block(scala.List(definition: tpd.DefDef), closure: tpd.Closure) =>
        val parameters = definition.paramss
        val values = parameters.length == 1 && parameters.head.forall(_.isInstanceOf[tpd.ValDef])
        if values && closure.meth.symbol == definition.symbol then definition else null

      case _ =>
        null

    given test: Quotes => TypeTest[Optional[Tree], Lambda] =
      val ctx = context
      shapeTest(method(_)(using ctx) != null)

    // A function of the given parameters, each a name and a type, whose body is made from the
    // terms which refer to them.
    def apply(parameters: List[(Text, Type)], result: Type)(body: List[Term] => Term)
      ( using Quotes )
    :   Lambda =

      given Contexts.Context = context
      val signature = Universal.cast[Types.MethodType](Type.Method(parameters, result).rawType)

      // The function's method becomes the owner of whatever its body defines, as a new
      // definition's does: of the definitions the macro made, and of those in a term which was
      // written where the macro is expanded, or was found there by a search, whose owner is
      // not the macro's own.
      val method = Symbols.newAnonFun(context.owner, signature)

      positioned:
        tpd.Closure
          ( method,
            arguments =>
              body(Universal.cast[List[Term]](List.from(arguments.head))).tree
              . changeNonLocalOwners(method) )

    def unapply(term: Lambda)(using Quotes): (List[Symbol.Field], Term) =
      (term.parameters, term.body)

    extension (term: Lambda)
      def parameters(using Quotes): List[Symbol.Field] =
        given Contexts.Context = context

        Universal.cast[List[Symbol.Field]]:
          List.from(method(term.tree).nn.paramss.head.map(_.symbol))

      def body(using Quotes): Term =
        given Contexts.Context = context
        wrapTerm(method(term.tree).nn.rhs)

  // An object of no name which extends an interface — a trait, or a class whose constructor
  // takes nothing — and defines some of its methods: the term which is that object, after its
  // definition. The body of each method is made from the interface's method which it defines,
  // and from the terms which refer to its parameters, in order; whatever the body defines is
  // the new method's, whose `Quotes` it is given.
  def implementation(interface: Type, methods: List[Symbol.Method])
    ( body: Quotes ?=> (Symbol.Method, List[Term]) => Term )
    ( using quotes: Quotes )
  :   Term =

    import quotes.reflect as stock

    val parent = Universal.cast[stock.TypeRepr](interface.rawType)
    val parents = scala.List(stock.Inferred(stock.TypeRepr.of[Object]), stock.Inferred(parent))
    val declared = List.iterator(methods).map(Universal.cast[stock.Symbol](_)).toList

    def declarations(owner: stock.Symbol): scala.List[stock.Symbol] = declared.map: method =>
      stock.Symbol.newMethod
        ( owner, method.name, method.info, stock.Flags.EmptyFlags, stock.Symbol.noSymbol )

    val module =
      stock.Symbol.newModule
        ( owner         = stock.Symbol.spliceOwner,
          name          = stock.Symbol.freshName(parent.typeSymbol.name),
          modFlags      = stock.Flags.EmptyFlags,
          clsFlags      = stock.Flags.EmptyFlags,
          parents       = _ => parents.map(_.tpe),
          decls         = declarations(_),
          privateWithin = stock.Symbol.noSymbol )

    // The methods are found again in the order they were declared, so that one of several
    // overloads is defined by its own body.
    val definitions = declared.zip(module.moduleClass.declaredMethods).map: (method, definition) =>
      stock.DefDef
        ( definition,
          parameters =>
            val arguments = Universal.cast[List[Term]](List.from(parameters.flatten))

            val made =
              body(using definition.asQuotes)(Universal.cast[Symbol.Method](method), arguments)

            Some(Universal.cast[stock.Term](made.tree)) )

    val (value, definition) = stock.ClassDef.module(module, parents, body = definitions)

    wrapTerm:
      Universal.cast[tpd.Tree](stock.Block(scala.List(value, definition), stock.Ref(module)))
