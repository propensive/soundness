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

import scala.quoted.runtime.impl.{ExprImpl, QuotesImpl, SpliceScope}
import scala.quoted.{Expr, Quotes}
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.underlyingArgument
import dotty.tools.dotc.core.{Contexts, Flags, Names, Scopes, Symbols, Types}
import dotty.tools.dotc.typer.{Implicits, Typer}

import anticipation.*
import murmuration.*
import prepositional.*
import vacuous.*

// A term of a program, as a macro sees it. One type stands for what `scala.quoted` splits into
// `Expr[topic]` and `quotes.reflect.Term`. A `Term of Int` is a term whose static type is `Int`.
// A term whose syntactic shape is known has a subtype of `Term` — a `Term.Apply` is an
// application — which is refined in the same way, so a `Term.Apply of Int` is both. A bare
// `Term` is known to be neither: its shape is unknown, and it need not be a value at all (the
// `fun` of a `Term.Apply` is a method reference), which is why only a `Term of topic` converts
// to an `Expr[topic]`.
//
// The representation is the compiler's own tree, so no value of this type is path-dependent on
// a `Quotes`; operations which need the compiler's context take a `Quotes` as usual.
// It is `caps.Pure`, an erased marker, since a tree holds no capability: without it, a `Term`
// bound to a name is a tracked capability to the capture checker.
// Its representation is the compiler's own, but is not named in this alias: a library which uses
// the type would otherwise have to be compiled against the compiler, as would any which merely
// resolves an overload that mentions it.
//
// The bound is a refinement of `Statement`, and must not be an intersection with one: the
// compiler compares a refinement of a type whose bound has an intersection in it by first
// dropping the refinement, so `Term { type Topic <: Lantern } <: Term { type Topic <: topic }`
// would be decided by the unrefined `Term`, whose `Topic` is bounded by `Any`, and `topic`
// inferred as `Any`. That is what the conversion to an `Expr` below infers a bounded term's
// topic by, when a splice in selection position (`$lantern.burn()`) expects no type.
into opaque type Term <: Statement { type Topic } = Statement { type Topic }

@unexported
object Term extends scala.caps.Pure, TermShapes:
  given test: TypeTest[Optional[Tree], Term] = shapeTest(_.isTerm)

  // A term is an `Expr` of its static type, or, where that is known only by a bound — a
  // `Term of (? <: topic)` — of the bound: a term of a narrower type may stand wherever one of
  // a wider type is wanted, and needs no conversion to be passed, collected or returned as
  // one. The topic is found through the evidence, and not from the type of the conversion's
  // parameter, so that it is the term's own type, or its bound, and never a type member of
  // the term, which no quote could name.
  given termIsExpr: [topic, term <: Term]
  =>  ( Quotes, Bounded[term, Term { type Topic <: topic }] )
  =>  Conversion[term, Expr[topic]] =
    term => Universal.cast[Term of topic](term).expr

  given exprIsTerm: [topic] => Conversion[Expr[topic], Term of topic] = _.term

  // The term for a value which is known when the macro runs. Its static type may be any
  // supertype of the value's — the one the context expects — so that the value's own type is
  // still what decides how it is lifted.
  def apply[value, topic >: value](value: value)(using quotable: value is Quotable, quotes: Quotes)
  :   Term of topic =

    Universal.cast[Term of topic](quotable.quote(value))

  // The given instance of a type which is in scope where the macro is expanded, if there is
  // one. It is a term known by a bound: what is found for a type is an instance of it, whose
  // own type is often narrower — a refinement, an object, a type with a capture set — and a
  // capability (a `Tactic`, a reader) can be the bound of a term's topic, where it cannot be
  // the topic. In a quote it is a value of the type asked for, as it would be were it exact.
  def summon[topic: Lucid](using Quotes): Optional[Term of (? <: topic)] =
    Expr.summon[topic] match
      case Some(expr) => expr.term
      case None       => Unset

  // Every given instance of a type which is in scope where the macro is expanded, in the order
  // in which the compiler prefers them: each search ignores the instances already found. Two
  // which are ambiguous with each other are both found, which the stock API reports only as a
  // failure, so the compiler's own account of the ambiguity is read here.
  def summonAll[topic: Lucid](using quotes: Quotes): List[Term of (? <: topic)] =
    import quotes.reflect as stock
    import dotty.tools.dotc.typer.Implicits.AmbiguousImplicits

    def underlying(tree: stock.Term): stock.Symbol = tree match
      case stock.Inlined(_, _, body)    => underlying(body)
      case stock.Apply(function, _)     => underlying(function)
      case stock.TypeApply(function, _) => underlying(function)
      case stock.Block(_, result)       => underlying(result)
      case stock.Typed(body, _)         => underlying(body)
      case other                        => other.symbol

    def collect(ignored: scala.List[stock.Symbol], found: scala.List[stock.Term])
    :   scala.List[stock.Term] =

      def unusable(symbol: stock.Symbol): Boolean = symbol.isNoSymbol || ignored.contains(symbol)

      stock.Implicits.searchIgnoring(stock.TypeRepr.of[topic])(ignored*) match
        case success: stock.ImplicitSearchSuccess =>
          val symbol = underlying(success.tree)
          if unusable(symbol) then found else collect(symbol :: ignored, success.tree :: found)

        case failure =>
          Universal.cast[tpd.Tree](failure).tpe match
            case ambiguous: AmbiguousImplicits =>
              val first = Universal.cast[stock.Term](ambiguous.alt1.tree)
              val second = Universal.cast[stock.Term](ambiguous.alt2.tree)
              val symbols = scala.List(underlying(first), underlying(second))

              if symbols.exists(unusable(_)) then found
              else collect(symbols ::: ignored, second :: first :: found)

            case _ =>
              found

    List.from(collect(scala.Nil, scala.Nil).reverse.map(_.asExprOf[topic].term))

  // The given instance of a type which is held as a value, if there is one, from a search
  // which passes over the given definitions it is told to ignore.
  def summon(tpe: Type, ignoring: Symbol*)(using quotes: Quotes): Optional[Term] =
    import quotes.reflect as stock
    val ignored = lowered(ignoring): value => Universal.cast[stock.Symbol](value.raw)

    stock.Implicits.searchIgnoring(Universal.cast[stock.TypeRepr](tpe.rawType))(ignored*) match
      case success: stock.ImplicitSearchSuccess => wrapTerm(Universal.cast[tpd.Tree](success.tree))
      case _                                    => Unset

  // What the same search leaves: the given instance, or, where there is none, a
  // `Term.Failure`, which is as much of one as the compiler had put together when it gave up.
  def search(tpe: Type, ignoring: Symbol*)(using quotes: Quotes): Term =
    import quotes.reflect as stock
    val ignored = lowered(ignoring): value => Universal.cast[stock.Symbol](value.raw)

    stock.Implicits.searchIgnoring(Universal.cast[stock.TypeRepr](tpe.rawType))(ignored*) match
      case success: stock.ImplicitSearchSuccess => wrapTerm(Universal.cast[tpd.Tree](success.tree))
      case failure                              => wrapTerm(Universal.cast[tpd.Tree](failure))

  // The compiler's account of why the same search finds no given instance — that there is
  // none, that two are ambiguous, that one was found which needs another that is missing — in
  // the words it would use to report it; and nothing, where the search finds one.
  def unavailable(tpe: Type, ignoring: Symbol*)(using quotes: Quotes): Optional[Text] =
    import quotes.reflect as stock
    val ignored = lowered(ignoring): value => Universal.cast[stock.Symbol](value.raw)

    stock.Implicits.searchIgnoring(Universal.cast[stock.TypeRepr](tpe.rawType))(ignored*) match
      case failure: stock.ImplicitSearchFailure => failure.explanation.tt
      case _                                    => Unset

  // The given instance of a type, if there is one, from a search in which a given instance of
  // each of some other types is taken to be in scope, though none is: what would be found if
  // they were. The term which is found may refer to them, and can then only be examined, not
  // spliced. There is no such search in the stock API.
  def assuming(givens: Type*)(tpe: Type)(using Quotes): Optional[Term] =
    val outer: Contexts.Context = context
    given Contexts.Context = outer

    val assumed = lowered(givens).zipWithIndex.map: (assumption, index) =>
      Symbols.newSymbol
        ( outer.owner, Names.termName("assumed$"+index), Flags.Given, assumption.rawType )

    val scope = outer.fresh.setScope(Scopes.newScopeWith(assumed*))

    val result =
      new Typer(0).inferImplicit(tpe.rawType, tpd.EmptyTree, outer.owner.span)(using scope)

    result match
      case success: Implicits.SearchSuccess => wrapTerm(success.tree)
      case _                                => Unset

  // The term for a tuple of terms, in order, whatever the type of each.
  def tuple(terms: List[Term])(using Quotes): Term of Tuple =
    val scope = SpliceScope.getCurrent(using context)
    Expr.ofTupleFromSeq(lowered(terms) { term => ExprImpl(term.tree, scope) }).term

  // The term for a function of one parameter, or of two, each given as its name and its type,
  // whose body is made from the terms which refer to them; `Term.Lambda` makes one of any
  // number of parameters.
  def lambda(parameter: (Text, Type))(result: Type)(body: Term => Term)(using Quotes): Term =
    // The function is called with as many arguments as it has parameters.
    Lambda(List(parameter), result): arguments =>
      arguments.absolve match
        case argument :: _ => body(argument)

  def lambda(first: (Text, Type), second: (Text, Type))(result: Type)(body: (Term, Term) => Term)
    ( using Quotes )
  :   Term =

    Lambda(List(first, second), result): arguments =>
      arguments.absolve match
        case one :: two :: _ => body(one, two)

  // The term for a list of terms, and for a list of terms as a repeated argument.
  // The class of a type's values, as `classOf` gives it.
  def classOf(tpe: Type)(using Quotes): Term of Class[?] =
    Universal.cast[Term of Class[?]](positioned[Term](tpd.clsOf(tpe.rawType)(using context)))

  // The term which makes a new instance of a class, from the arguments of its primary
  // constructor; the class's type arguments are those of the type.
  def construct(tpe: Type, arguments: Term*)(using Quotes): Term =
    given Contexts.Context = context
    positioned(tpd.New(tpe.rawType, lowered(arguments)(_.tree)))

  // The same, from the arguments of one of the class's `constructors`: a Java class has no
  // primary constructor, and may have several.
  def construct(tpe: Type, constructor: Symbol.Method, arguments: Term*)(using Quotes): Term =
    given Contexts.Context = context

    positioned:
      tpd.New(tpe.rawType, constructor.raw.asTerm, lowered(arguments)(_.tree))

  // The elements may each be of a narrower type than the list's.
  def list[element: Lucid](terms: List[Term of (? <: element)])(using Quotes)
  :   Term of List[element] =

    '{List[element](${variadic[element](terms).expr}*)}.term

  // The term for a frozen array of terms, each of which may be of a narrower type than the
  // array's; a list or an array of them is given with `*`. The `ClassTag` of its elements is
  // found where the macro is expanded.
  def array[element: Lucid](terms: (Term of (? <: element))*)(using quotes: Quotes)
  :   Term of (Array[element]^{}) =

    arrayOf[element](terms)

  // `array`, of a list: what this library calls, since a call of the repeated form from
  // another file of it is not accepted by the capture checker.
  private[gigantism] def arrayOf[element: Lucid](terms: List[Term of (? <: element)])
    ( using quotes: Quotes )
  :   Term of (Array[element]^{}) =

    summon[scala.reflect.ClassTag[element]] match
      case Unset =>
        quotes.reflect.report.errorAndAbort
          ( "gigantism: no ClassTag is available for the elements of the array" )

      case classTag =>
        val tag = Universal.cast[Term of scala.reflect.ClassTag[element]](classTag)

        // A frozen array's `^{}` is made `any.rd` again inside a quote, so the type of the
        // term is stated here, once, for every macro which makes an array.
        // [quote-wall] a frozen literal built inside the quote re-minted at the splice
        Universal.cast[Term of (Array[element]^{})]:
          '{Array[element](${variadic[element](terms).expr}*)(using ${tag.expr})}.term

  def variadic[element: Lucid](terms: List[Term of (? <: element)])(using Quotes)
  :   Term of gigantism.Variadic[element] =

    // The compiler's `Varargs` takes a stdlib `Seq`: the hop is confined here.
    val elements = lowered(terms): value => Universal.cast[Term of element](value).expr
    Universal.cast[Term of gigantism.Variadic[element]](scala.quoted.Varargs(elements).term)

  // A list of terms as a repeated argument whose element type is held as a value: that of a
  // parameter of a method the macro has looked up. The terms are not checked against it.
  def variadic(element: Type, terms: List[Term])(using Quotes): Term =
    given Contexts.Context = context
    val repeated = Symbols.defn.RepeatedParamType.appliedTo(element.rawType)
    positioned(tpd.Typed(Repeated(element, terms*).tree, typeTree(repeated)))

  // The list some terms are the elements of, however many they are. A method holds 64 KB of
  // code and no more, which the construction of a few hundred values exceeds, so the list is
  // made a run of elements at a time, each run in a method of its own, and the runs are joined.
  def listed[element: Lucid](terms: List[Term], run: Int = 48)(using Quotes)
  :   Term of List[element] =

    def runs(rest: List[Term], count: Int, current: List[Term], done: List[List[Term]])
    :   List[List[Term]] =

      rest match
        case Nil =>
          current match
            case Nil => done.reverse
            case _   => (current.reverse :: done).reverse

        case head :: tail =>
          if count < run then runs(tail, count + 1, head :: current, done)
          else runs(tail, 1, List(head), current.reverse :: done)

    def one(terms: List[Term]): Term of List[element] =
      ' {
          def elements: List[element] =
            List[element](${variadic[element](terms.map(_.narrow[element]))}*)

          elements
        }

    runs(terms, 0, Nil, Nil) match
      case Nil         => '{List[element]()}
      case sole :: Nil => one(sole)

      case several =>
        '{List[List[element]](${variadic(several.map(one(_)))}*).bind { run => run }}

  extension [element](term: Term of (? <: scala.Seq[element]))
    // A term which is a sequence, read as the repeated argument it was written as; its elements
    // are then matched with `Term.Variadic`.
    def repeated: Term of gigantism.Variadic[element] =
      Universal.cast[Term of gigantism.Variadic[element]](term)

  extension [topic](term: Term of topic)
    def expr(using Quotes): Expr[topic] =
      Universal.cast[Expr[topic]](ExprImpl(term.tree, SpliceScope.getCurrent(using context)))

    // The value of a term which is a constant, or is built only of constants; a macro which
    // needs one says what is wrong where there is none, with `.or(halt(..))`.
    def value(using spliceable: topic is Spliceable, quotes: Quotes): Optional[topic] =
      spliceable.splice(term)

  extension (term: Term)
    def show(using Quotes): Text = term.tree.show(using context).tt

    // The same term, at a static type it is checked to have; a term which does not is an
    // error in the macro, reported where it is expanded.
    def narrow[result: Lucid](using Quotes): Term of result =
      ExprImpl(term.tree, SpliceScope.getCurrent(using context)).asExprOf[result].term
    def tpe(using Quotes): Type = wrapType(term.tree.tpe)

    // The term an argument stands for. Inlining binds an argument to a name and refers to it by
    // that name; here each such name, and any other local value, is replaced by what it is
    // defined as, and the wrappers which inlining leaves around a term are removed.
    def underlying(using Quotes): Term =
      wrapTerm(term.tree.underlyingArgument(using context))

    // The term a name stands for, where the term is a name which inlining bound an argument
    // to, without the wrappers inlining leaves around it. Nothing within the term is
    // replaced, as `underlying` replaces every such name: a macro which writes out what
    // `underlying` gives it evaluates again whatever those names were bound to.
    def referent(using Quotes): Term =
      given Contexts.Context = context

      def recur(tree: tpd.Tree): tpd.Tree = tree match
        case tpd.Inlined(_, Nil, argument) => recur(argument)
        case tpd.Block(Nil, argument)      => recur(argument)
        case tpd.NamedArg(_, argument)     => recur(argument)

        case ident: tpd.Ident if ident.symbol.is(Flags.InlineProxy) =>
          ident.symbol.defTree match
            case definition: tpd.ValOrDefDef => recur(definition.rhs)
            case _                           => tree

        case _ =>
          tree

      wrapTerm(recur(term.tree))

    // The definition a term refers to, if it refers to one.
    def symbol(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      optional(term.tree.symbol)

    // Where the term was written.
    def position(using Quotes): Position =
      wrapPosition(term.tree.sourcePos(using context))

    // The term which selects a member of this one: a method or a field of its type.
    def select(member: Symbol.Method | Symbol.Field)(using Quotes): Term =
      given Contexts.Context = context
      positioned(tpd.select(term.tree)(member.raw))

    // The term which selects the member of a given name, where this term's type has one
    // member of that name; one of several overloads is selected by its symbol.
    def select(name: Text)(using Quotes): Term =
      given Contexts.Context = context
      positioned(tpd.select(term.tree)(Names.termName(name.s)))

    // The application of the member of a given name to types and to arguments, where this
    // term's type may have several members of that name: the overload is resolved, as the
    // compiler would resolve it for a call which was written, from the arguments' types.
    def call(name: Text, types: Type*)(arguments: Term*)(using quotes: Quotes): Term =
      import quotes.reflect as stock
      val targets = lowered(types): value => Universal.cast[stock.TypeRepr](value.rawType)
      val operands = lowered(arguments): value => Universal.cast[stock.Term](value.tree)
      val receiver = Universal.cast[stock.Term](term.tree)

      wrapTerm:
        Universal.cast[tpd.Tree](stock.Select.overloaded(receiver, name.s, targets, operands))

  // The same term, with a function literal which is applied where it is written replaced by
  // its body, and its parameters by their arguments.
  // A term whose static type is not known is reduced in the same way, and its type is still
  // not known.
  extension (term: Term)
    def betaReduce(using Quotes): Term of term.Topic =
      given Contexts.Context = context
      val expr = ExprImpl(term.tree, SpliceScope.getCurrent(using context))
      val reduced: Term = Expr.betaReduce(expr).term

      // The reduction defines anew the names which inlining had bound within the function,
      // and each is told here what it is defined as, for `referent` to find.
      val anchor = new tpd.TreeTraverser:
        def traverse(tree: tpd.Tree)(using Contexts.Context): Unit =
          tree match
            case definition: tpd.ValDef if definition.symbol.is(Flags.InlineProxy) =>
              tpd.setDefTree(definition)

            case _ =>
              ()

          traverseChildren(tree)

      anchor.traverse(reduced.tree)
      Universal.cast[Term of term.Topic](reduced)

  // The term beneath the `Inlined` wrappers which the argument of an inline method arrives in,
  // and the term itself where there are none; a macro applies it to any term whose shape it is
  // about to match on. What is known of the term's static type is kept; its shape is not.
  extension [topic](term: Term of topic)
    def uninlined: Term of topic = term.tree match
      case tpd.Inlined(_, Nil, expansion) =>
        Universal.cast[Term of topic](wrapTerm(expansion)).uninlined

      case _ =>
        term

  // The literal parts of an interpolated string, as they were written, in order: each has the
  // position of its own text in the source, which is where an error about it belongs. There
  // are none where the `StringContext` was not written out as literals.
  extension [topic <: StringContext](term: Term of topic)
    def parts: List[Literal of String] =
      def recur(tree: tpd.Tree, found: scala.List[tpd.Tree]): scala.List[tpd.Tree] = tree match
        case tpd.Literal(constant) if constant.value.isInstanceOf[String] => tree :: found
        case tpd.Inlined(_, _, body)                                      => recur(body, found)
        case tpd.Typed(body, _)                                           => recur(body, found)
        case tpd.Block(_, body)                                           => recur(body, found)

        case tpd.Apply(function, arguments) =>
          arguments.foldLeft(recur(function, found)): (found, next) => recur(next, found)

        case tpd.SeqLiteral(elements, _) =>
          elements.foldLeft(found): (found, next) => recur(next, found)

        case _ =>
          found

      Universal.cast[List[Literal of String]](recur(term.tree, scala.Nil).reverse.to(List))

  // The terms of a repeated argument, where they were written out one by one: the counterpart
  // of `Term.variadic`.
  object Variadic:
    def unapply[element](term: Term of gigantism.Variadic[element])(using Quotes)
    :   Option[List[Term of element]] =

      val sequence = Universal.cast[Expr[scala.Seq[element]]](term.expr)
      scala.quoted.Varargs.unapply(sequence).map(List.from(_).map(_.term))

  // The shape of a term which applies a function to one clause of arguments.
  opaque type Apply <: Term = Term

  object Apply:
    given test: TypeTest[Optional[Tree], Apply] = shapeTest(_.isInstanceOf[tpd.Apply])

    // Its arguments are written out, or are a list followed by `*`.
    def apply(function: Term, arguments: Term*)(using Quotes): Apply =
      val raw = lowered(arguments)(Universal.cast[tpd.Tree](_))
      positioned(tpd.Apply(function.tree, raw)(using context))

    // Matched with its arguments written out, `Term.Apply(function, argument)`, or all
    // together, `Term.Apply(function, arguments*)`.
    def unapplySeq(term: Apply): (Term, List[Term]) = (term.fun, term.args)

    extension (term: Apply)
      def fun: Term = wrapTerm(Universal.cast[tpd.Apply](term.tree).fun)

      def args: List[Term] =
        List.from(Universal.cast[tpd.Apply](term.tree).args).map(wrapTerm(_))

  // The shape of a term which applies a function to types.
  opaque type TypeApply <: Term = Term

  object TypeApply:
    given test: TypeTest[Optional[Tree], TypeApply] = shapeTest(_.isInstanceOf[tpd.TypeApply])

    def apply(function: Term, arguments: Type*)(using Quotes): TypeApply =
      given Contexts.Context = context
      val raw = lowered(arguments): argument => typeTree(argument.rawType)
      positioned(tpd.TypeApply(function.tree, raw))

    def unapplySeq(term: TypeApply)(using Quotes): (Term, List[Type]) =
      val applied = Universal.cast[tpd.TypeApply](term.tree)
      (wrapTerm(applied.fun), List.from(applied.args.map { argument => wrapType(argument.tpe) }))

  // The shape of a term which selects a member of a qualifier.
  opaque type Select <: Term = Term

  object Select:
    given test: TypeTest[Optional[Tree], Select] = shapeTest(_.isInstanceOf[tpd.Select])

    def unapply(term: Select): (Term, Text) = (term.qualifier, term.name)

    extension (term: Select)
      def qualifier: Term = wrapTerm(Universal.cast[tpd.Select](term.tree).qualifier)
      def name: Text = scala.Universal.toString(Universal.cast[tpd.Select](term.tree).name).tt

  // The shape of a term which is a bare identifier.
  opaque type Ident <: Term = Term

  object Ident:
    given test: TypeTest[Optional[Tree], Ident] = shapeTest(_.isInstanceOf[tpd.Ident])

    def unapply(term: Ident): Some[Text] = Some(term.name)

    extension (term: Ident)
      def name: Text = scala.Universal.toString(Universal.cast[tpd.Ident](term.tree).name).tt

  // The shape of a term which is a literal constant.
  opaque type Literal <: Term = Term

  object Literal:
    given test: TypeTest[Optional[Tree], Literal] = shapeTest(_.isInstanceOf[tpd.Literal])

    def unapply(term: Literal): Some[Any] = Some(term.value)

    extension (term: Literal) def value: Any = Universal.cast[tpd.Literal](term.tree).const.value

  // The shape of a term which an inline method's call, or its argument, has been expanded to:
  // the definitions the expansion binds, and the term they are in scope for.
  opaque type Inlined <: Term = Term

  object Inlined:
    given test: TypeTest[Optional[Tree], Inlined] = shapeTest(_.isInstanceOf[tpd.Inlined])

    def unapply(term: Inlined): (List[Definition], Term) = (term.bindings, term.body)

    extension (term: Inlined)
      def body: Term = wrapTerm(Universal.cast[tpd.Inlined](term.tree).expansion)

      def bindings: List[Definition] =
        Universal.cast[List[Definition]](List.from(Universal.cast[tpd.Inlined](term.tree).bindings))

      // The call which was expanded: the application of the inline method, with its
      // arguments as they were written. The argument of an inline method has none.
      def call: Optional[Term] =
        val call = Universal.cast[tpd.Inlined](term.tree).call
        if call.isEmpty then Unset else wrapTerm(call)

      // The same expansion — of the same call, with the same bindings — of another body.
      def wrap(body: Term)(using Quotes): Inlined =
        val inlined = Universal.cast[tpd.Inlined](term.tree)

        Universal.cast[Inlined]:
          wrapTerm:
            tpd.cpy.Inlined(inlined)(inlined.call, inlined.bindings, body.tree)(using context)

  // The shape of a term which is ascribed a type.
  opaque type Typed <: Term = Term

  object Typed:
    given test: TypeTest[Optional[Tree], Typed] = shapeTest(_.isInstanceOf[tpd.Typed])

    def apply(term: Term, tpe: Type)(using Quotes): Typed =
      given Contexts.Context = context
      positioned(tpd.Typed(term.tree, typeTree(tpe.rawType)))

    def unapply(term: Typed): (Term, Type) = (term.body, term.ascription)

    extension (term: Typed)
      def body: Term = wrapTerm(Universal.cast[tpd.Typed](term.tree).expr)
      def ascription: Type = wrapType(Universal.cast[tpd.Typed](term.tree).tpt.tpe)

  // The shape of a term which is a block: its statements, and the term which is its value.
  opaque type Block <: Term = Term

  object Block:
    given test: TypeTest[Optional[Tree], Block] = shapeTest(_.isInstanceOf[tpd.Block])

    def apply(statements: List[Statement], result: Term)(using Quotes): Block =
      val raw = lowered(statements)(Universal.cast[tpd.Tree](_))
      positioned(tpd.Block(raw, result.tree)(using context))

    def unapply(term: Block): (List[Statement], Term) = (term.statements, term.result)

    extension (term: Block)
      def result: Term = wrapTerm(Universal.cast[tpd.Block](term.tree).expr)

      def statements: List[Statement] =
        Universal.cast[List[Statement]](List.from(Universal.cast[tpd.Block](term.tree).stats))

// A tree which Gigantism makes has no position of its own, and the compiler requires one of
// every tree it is given: it takes that of the macro's expansion.
private[gigantism] def positioned[shape <: Tree](tree: tpd.Tree)(using Quotes): shape =
  given Contexts.Context = context

  val placed = dotty.tools.dotc.quoted.MacroExpansion.position match
    case Some(position) => tree.withSpan(position.span)
    case None           => tree

  Universal.cast[shape](placed)

private[gigantism] def context(using quotes: Quotes): Contexts.Context =
  Universal.cast[QuotesImpl](quotes).ctx

// The bridge between a term and the compiler's tree, for the shapes defined in other files,
// where `Term` is opaque.
private[gigantism] def wrapTerm(tree: tpd.Tree): Term = Universal.cast[Term](tree)
extension (term: Term) private[gigantism] def tree: tpd.Tree = Universal.cast[tpd.Tree](term)

extension [topic](expr: Expr[topic])
  def term: Term of topic = Universal.cast[Term of topic](Universal.cast[ExprImpl](expr).tree)

// The same, as a term which does not say what its type is. Under capture checking, a type
// which captures — a capability, such as a `Tactic`, or an impure function — cannot be a
// `Topic`, which is invariant, so `expr.term` does not check for an `Expr` of one; this does,
// as `Type.untyped` does for a type.
extension (expr: Expr[Any])
  def untyped: Term = Universal.cast[Term](Universal.cast[ExprImpl](expr).tree)
