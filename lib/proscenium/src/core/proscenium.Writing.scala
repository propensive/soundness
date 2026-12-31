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
package proscenium

import scala.collection.immutable as sci
import scala.quoted.*

// EXPERIMENT (branch `tuple-literals`): the macros behind `Written`, in a file of their own
// since a macro may not be called from the file which defines it.
object Writing:
  private def strip(using Quotes)(term: quotes.reflect.Term): quotes.reflect.Term =
    import quotes.reflect.*

    term match
      case Inlined(_, bindings, inner) if bindings.isEmpty => strip(inner)
      case Typed(inner, _)                                 => strip(inner)
      case Block(sci.Nil, inner)                           => strip(inner)
      case other                                           => other

  // What the conversion was applied to: the definition of the value the inliner bound it to.
  // `None` in the body which is kept for a call through `Conversion`, where it is a parameter.
  private def written(using Quotes)(term: quotes.reflect.Term): Option[quotes.reflect.Term] =
    import quotes.reflect.*

    strip(term) match
      case ident: Ident if ident.symbol.flags.is(Flags.Param) => None

      case ident: Ident =>
        try ident.symbol.tree match
          case ValDef(_, _, Some(rhs)) => Some(strip(rhs))
          case _                       => Some(ident)
        catch case error: Throwable => Some(ident)

      case other =>
        Some(other)

  // The body kept for a call through `Conversion`: the conversion given to something as a
  // function, which no source that merely writes a tuple does.
  private def retained(using Quotes): Expr[Nothing] =
    '{throw new java.lang.UnsupportedOperationException("a written collection, not a function")}

  def vacant[result: Type](unit: Expr[Unit], empty: Expr[result])(using Quotes): Expr[result] =
    import quotes.reflect.*

    written(unit.asTerm) match
      case None                          => retained
      case Some(Literal(UnitConstant())) => empty

      case Some(other) =>
        report.errorAndAbort("only `()` itself is an empty collection, not a value of `Unit`", unit)

  private def parts(using Quotes)(tpe: quotes.reflect.TypeRepr): sci.List[quotes.reflect.TypeRepr] =
    import quotes.reflect.*

    tpe.widen.dealias match
      case AppliedType(cons, sci.List(head, tail)) if cons.typeSymbol.name == "*:" =>
        head :: parts(tail)

      case AppliedType(_, arguments) => arguments
      case _                         => sci.Nil

  // The trees of a tuple's elements, where the tuple is written out: the arguments of a
  // tuple class's `apply`, or of the array a longer tuple is made from.
  private def terms(using Quotes)(tree: Option[quotes.reflect.Term])
  :   sci.List[quotes.reflect.Term] =

    import quotes.reflect.*

    tree.map(strip(_)) match
      case Some(TypeApply(Select(inner, _), _))                      => terms(Some(inner))
      case Some(Apply(_, sci.List(Typed(Repeated(elements, _), _)))) => elements
      case Some(Apply(TypeApply(Select(_, "apply"), _), elements))   => elements
      case _                                                         => sci.Nil

  // Refuses arguments which the compiler made a tuple of: `eldest(80, 48, 29)` for a method
  // which takes one list. A tuple which is written begins with its parenthesis, and one made
  // of a method's arguments begins with the first of them.
  private def deliberate(using Quotes)(tuple: quotes.reflect.Term): Unit =
    import quotes.reflect.*

    written(tuple).foreach: tree =>
      if terms(Some(tree)).nonEmpty && !tree.pos.sourceCode.forall(_.startsWith("(")) then
        report.errorAndAbort("several arguments are not a collection: write them as a tuple", tree.pos)

  // Whether a tree is literals alone, or tuples of them.
  private def constant(using Quotes)(term: quotes.reflect.Term): Boolean =
    import quotes.reflect.*

    strip(term) match
      case Literal(_) => true

      case Apply(TypeApply(Select(prefix, "apply"), _), elements) =>
        prefix.symbol.fullName.startsWith("scala.Tuple") && elements.forall(constant(_))

      case _ =>
        false

  // The key and the value of an entry, through whatever an inline `->` bound them to.
  private def pair(using Quotes)(term: quotes.reflect.Term)
  :   Option[(quotes.reflect.Term, quotes.reflect.Term)] =

    import quotes.reflect.*

    def bind(bound: sci.Map[Symbol, Term], bindings: sci.List[Definition])
    :   sci.Map[Symbol, Term] =

      bindings.foldLeft(bound):
        case (bound, value: ValDef) => value.rhs.fold(bound)(bound.updated(value.symbol, _))
        case (bound, _)             => bound

    def side(term: Term, bound: sci.Map[Symbol, Term]): Term = term match
      case Inlined(_, bindings, body) => side(body, bind(bound, bindings))
      case Typed(body, _)             => side(body, bound)

      case reference: Ident if bound.contains(reference.symbol) =>
        side(bound(reference.symbol), bound)

      case other =>
        other

    def resolve(term: Term, bound: sci.Map[Symbol, Term]): Option[(Term, Term)] = term match
      case Inlined(_, bindings, body) => resolve(body, bind(bound, bindings))
      case Typed(body, _)             => resolve(body, bound)
      case Block(sci.Nil, body)       => resolve(body, bound)

      case reference: Ident if bound.contains(reference.symbol) =>
        resolve(bound(reference.symbol), bound)

      case Apply(_, sci.List(key, value)) => Some((side(key, bound), side(value, bound)))

      // `key -> value` as it is written: a transparent conversion is expanded before `->` is.
      case Apply(arrow, sci.List(value)) =>
        def applied(term: Term): Option[Term] = term match
          case TypeApply(inner, _) => applied(inner)

          case Apply(inner, sci.List(key)) if inner.symbol.name == "->" => Some(key)
          case _                                                        => None

        applied(arrow).map { key => (side(key, bound), side(value, bound)) }

      case _ =>
        None

    resolve(term, sci.Map())

  // Whether a tree may be written a second time: a literal, or a value which is neither
  // computed nor changed, so that the tuple it was written in, left unused, is not made.
  private def stable(using Quotes)(term: quotes.reflect.Term): Boolean =
    import quotes.reflect.*

    def fixed(symbol: Symbol): Boolean =
      symbol.isTerm && !symbol.flags.is(Flags.Mutable) && !symbol.flags.is(Flags.Lazy)
      && !symbol.flags.is(Flags.Method)

    strip(term) match
      case Literal(_)             => true
      case This(_)                => true
      case ident: Ident           => fixed(ident.symbol)
      case select@Select(qual, _) => fixed(select.symbol) && stable(qual)
      case _                      => false

  // Whether `adapt` can make the one type of the other.
  private def fits[target: Type](using Quotes)
    ( part: quotes.reflect.TypeRepr, tree: Option[quotes.reflect.Term] )
  :   Boolean =

    import quotes.reflect.*
    val target = TypeRepr.of[target]

    part <:< target || part.widen.asType.match
      case '[part] =>
        val number = tree.map(strip(_)) match
          case Some(Literal(IntConstant(_))) =>
            target =:= TypeRepr.of[Long] || target =:= TypeRepr.of[Double]

          case _ =>
            false

        number || Expr.summon[Conversion[part, target]].isDefined

      case _ =>
        false

  // A value of one type as another: itself, a literal number widened, or what a conversion
  // in scope makes of it. Never a cast: what is made is checked as it is written.
  private def adapt[target: Type](using Quotes)
    ( part:     quotes.reflect.TypeRepr,
      value:    quotes.reflect.Term,
      tree:     Option[quotes.reflect.Term],
      index:    Int,
      position: quotes.reflect.Position )
  :   Expr[target] =

    import quotes.reflect.*
    val target = TypeRepr.of[target]

    if part <:< target then value.asExprOf[target] else part.widen.asType match
      case '[part] =>
        tree.map(strip(_)) match
          case Some(Literal(IntConstant(int))) if target =:= TypeRepr.of[Long] =>
            Literal(LongConstant(int.toLong)).asExprOf[target]

          case Some(Literal(IntConstant(int))) if target =:= TypeRepr.of[Double] =>
            Literal(DoubleConstant(int.toDouble)).asExprOf[target]

          case stripped => Expr.summon[Conversion[part, target]] match
            // What is written with literals alone is handed on as it is written, so that the
            // conversion of it sees what this one does.
            case Some(conversion) if stripped.exists(constant(_)) =>
              '{$conversion.apply(${stripped.get.asExprOf[part]})}

            case Some(conversion) =>
              '{$conversion.apply(${value.asExprOf[part]})}

            case None =>
              report.errorAndAbort
                ( "element "+(index + 1)+" is a "+part.show+", not a "+target.show,
                  tree.fold(position)(_.pos) )

      case _ =>
        report.errorAndAbort("a tuple's element has a type which has no values", position)

  // The tuple's elements as terms: each as it is written, if every one of them may be
  // written twice, so that nothing refers to the tuple and it is never made; or else each
  // taken from the tuple by its place, so that it is evaluated once, where the tuple is made.
  private def places(using Quotes)
    ( tuple: quotes.reflect.Term, types: sci.List[quotes.reflect.TypeRepr],
      trees: sci.List[quotes.reflect.Term] )
  :   sci.List[quotes.reflect.Term] =

    import quotes.reflect.*

    if trees.length == types.length && trees.forall(stable(_)) then trees
    else if types.length <= 22 then types.indices.map { index => Select.unique(tuple, "_"+(index + 1)) }.to(sci.List)
    else types.zipWithIndex.map: (part, index) =>
      part.widen.asType match
        case '[part] =>
          '{Universal.cast[part](${tuple.asExprOf[Tuple]}.productElement(${Expr(index)}))}.asTerm

        case _ =>
          report.errorAndAbort("a tuple's element has a type which has no values")

  private def elements[element: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   sci.List[Expr[element]] =

    import quotes.reflect.*
    deliberate(tuple.asTerm)
    val trees = terms(written(tuple.asTerm))
    val types = parts(TypeRepr.of[tuple])
    val each = types.zipWithIndex.forall { (part, index) => fits[element](part, trees.lift(index)) }

    // A tuple which is itself an element, and whose own elements are not: the one element of
    // the collection, since one element in parentheses is no tuple — `List[(Int, Text)]` from
    // `(1, t"one")`.
    val result =
      if !each && TypeRepr.of[tuple] <:< TypeRepr.of[element]
      then sci.List(tuple.asExprOf[element])
      else
        val values = places(tuple.asTerm, types, trees)

        types.zipWithIndex.map: (part, index) =>
          adapt[element](part, values(index), trees.lift(index), index, tuple.asTerm.pos)

    result

  // The entries of the tuple, each a key and a value, and the key as it is written if it is
  // a literal.
  private def entries[key: Type, value: Type, tuple <: Tuple: Type](tuple: Expr[tuple])
    ( using Quotes )
  :   sci.List[(Option[Expr[key]], Expr[key], Expr[value])] =

    import quotes.reflect.*
    deliberate(tuple.asTerm)
    val whole = written(tuple.asTerm)
    val trees = terms(whole)
    val types = parts(TypeRepr.of[tuple])
    val paired = types.forall(_ <:< TypeRepr.of[(Any, Any)])

    def entry
      ( part: TypeRepr, term: Term, tree: Option[Term], index: Int, position: Position )
    :   (Option[Expr[key]], Expr[key], Expr[value]) =

      part.widen.dealias match
        case AppliedType(_, sci.List(keyPart, valuePart)) if part <:< TypeRepr.of[(Any, Any)] =>
          val sides = tree.flatMap(pair(_))
          val twice = sides.exists { (key, value) => stable(key) && stable(value) }
          val keyTerm = if twice then sides.get(0) else Select.unique(term, "_1")
          val valueTerm = if twice then sides.get(1) else Select.unique(term, "_2")

          val literal: Option[Expr[key]] = sides.map(_(0)).filter: side =>
            constant(side) && side.tpe <:< TypeRepr.of[key]
          . map(_.asExprOf[key])

          ( literal,
            adapt[key](keyPart, keyTerm, sides.map(_(0)), index, position),
            adapt[value](valuePart, valueTerm, sides.map(_(1)), index, position) )

        case _ =>
          report.errorAndAbort
            ( "entry "+(index + 1)+" is a "+part.show+", not a key and a value", position )

    // A key and a value which are not themselves entries: the one entry of the map.
    val result = if !paired && types.length == 2
    then sci.List(entry(TypeRepr.of[tuple], tuple.asTerm, whole, 0, tuple.asTerm.pos))
    else
      val every = trees.length == types.length && trees.forall: tree =>
        pair(tree).exists { (key, value) => stable(key) && stable(value) }

      types.zipWithIndex.map: (part, index) =>
        val tree = trees.lift(index)
        val term = if every || types.length > 22 then tuple.asTerm else Select.unique(tuple.asTerm, "_"+(index + 1))
        if !every && types.length > 22 then report.errorAndAbort("more than 22 entries must each be a literal or a value", tuple)
        entry(part, term, tree, index, tree.fold(tuple.asTerm.pos)(_.pos))

    result

  private def instance[key: Type](using Quotes): Expr[key is Discernible] =
    import quotes.reflect.*

    Expr.summon[key is Discernible].getOrElse:
      report.errorAndAbort("there is no `Discernible` instance for "+TypeRepr.of[key].show)

  // While a transparent conversion is expanded the element type may be a variable which
  // nothing has decided: it is used as it stands, and each element which is tested against
  // it bounds it from below, so that where nothing is expected it is the least type which
  // holds them all.
  def list[element: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[List[element] & Populated & inscription.Written.Exactly[element]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained else
      val values = elements[element, tuple](tuple)

      // The constructor of that many elements, which knows that the list is not empty; past
      // the twelve it is written for, the first element put before a list of the rest.
      val made: Expr[List[element] & Populated] =
        if values.length <= 12 then
          Select.overloaded
            ( '{List}.asTerm, "apply", sci.List(TypeRepr.of[element]), values.map(_.asTerm) )
          . asExprOf[List[element] & Populated]
        else '{List.prepend(List[element](${Varargs(values.tail)}*), ${values.head})}

      '{inscription.Written.exact[List[element] & Populated, element]($made)}

  def sequence[element: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[Sequence[element] & inscription.Written.Exactly[element]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained else
      val values = Varargs(elements[element, tuple](tuple))
      '{inscription.Written.exact[Sequence[element], element](Sequence[element]($values*))}

  def chain[element: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[Chain[element] & inscription.Written.Exactly[element]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained else
      val values = Varargs(elements[element, tuple](tuple))
      '{inscription.Written.exact[Chain[element], element](Chain[element]($values*))}

  def set[element: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[Set[element]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained
    else '{Set[element](${Varargs(elements[element, tuple](tuple))}*)(using ${instance[element]})}

  def map[key: Type, value: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[Map[key, value] & inscription.Written.Exactly[value]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained else
      val all = entries[key, value, tuple](tuple)

      // Every key a literal: the map is laid out as the code is compiled, as `Map.fixed` has it.
      val made: Expr[Map[key, value]] =
        if all.forall(_(0).isDefined) && all.length <= PerfectMap.Limit then
          val pairs = all.map { (literal, _, value) => '{(${literal.get}, $value)} }
          '{Map.fixed[key, value](${Varargs(pairs)}*)}
        else
          val pairs = all.map { (_, key, value) => '{($key, $value)} }
          '{Map[key, value](${Varargs(pairs)}*)(using ${instance[key]})}

      '{inscription.Written.exact[Map[key, value], value]($made)}

  def ledger[key: Type, value: Type, tuple <: Tuple: Type](tuple: Expr[tuple])(using Quotes)
  :   Expr[Ledger[key, value] & inscription.Written.Exactly[value]] =

    import quotes.reflect.*

    if written(tuple.asTerm).isEmpty then retained else
      val pairs = entries[key, value, tuple](tuple).map { (_, key, value) => '{($key, $value)} }

      '{inscription.Written.exact[Ledger[key, value], value](Ledger[key, value](${Varargs(pairs)}*)(using ${instance[key]}))}
