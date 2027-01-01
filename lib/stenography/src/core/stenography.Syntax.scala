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
package stenography

private def sciList[element](elements: element*): scala.collection.immutable.List[element] =
  scala.collection.immutable.List(elements*)

import java.util.IdentityHashMap

import scala.collection.immutable as sci
import scala.collection.mutable as scm
import scala.quoted.*
import scala.util.control.NonFatal

import anticipation.*
import denominative.*
import fulminate.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

// `stenography` sits below `gossamer`, so `Text` has no `join` here; this is the native-`List`
// stand-in for the stdlib `mkString` forms this file renders syntax through.
private def joined
  ( texts:     List[Text],
    separator: String = "",
    left:      String = "",
    right:     String = "" )
:   String =

  val builder = TextBuilder()
  builder.append(left)

  texts.each: text =>
    if ordinal.n0 > 0 then builder.append(separator)
    builder.append(text)

  builder.append(right)
  builder()

object Syntax:
  object Designator:
    // Every designator is interned: the constructors of its cases are private, and `top`, `term`
    // and `member` (and so `apply`, `child`, `companionObject` and `companionType`) are the only
    // ways to one. So two designators which are the same name are the same instance, and each
    // is told apart by the serial number it was given when it was first made. Rendering a name
    // looks designators up in the sets of an `Imports` many times over, and comparing nested
    // designators structurally was prominent in the cost of explaining a missing given (#2318).
    //
    // A designator is found by what it is made of: which case it is, its parent's number and
    // its name. The table holds each weakly, so it keeps no designator alive, and forgets the
    // key of one which has been collected. A number is never used twice, and is not the same
    // from one run to the next.
    given discernible: Designator is Discernible = Discernible.by[Designator](_.id)

    private case class Key(form: Int, parent: Long, name: Text)

    private final class Entry
      ( designator: Designator, val key: Key, queue: java.lang.ref.ReferenceQueue[Designator] )
    extends java.lang.ref.WeakReference[Designator](designator, queue)

    private val interned: java.util.HashMap[Key, Entry] = java.util.HashMap()
    private val collected: java.lang.ref.ReferenceQueue[Designator] = java.lang.ref.ReferenceQueue()

    private val serial: java.util.concurrent.atomic.AtomicLong =
      java.util.concurrent.atomic.AtomicLong()

    private val mutex: Mutex = Mutex()

    private[stenography] def next(): Long = serial.incrementAndGet()

    private def intern(form: Int, parent: Long, name: Text)(make: => Designator)
    :   Designator =

      mutex:
        var stale = collected.poll()

        // Terminated by the queue's own state.
        while stale != null do
          val entry = Universal.cast[Entry](stale)
          interned.remove(entry.key, entry)
          stale = collected.poll()

        val key = Key(form, parent, name)
        val existing = interned.get(key)
        val instance = if existing == null then null else existing.get()

        if instance != null then instance else
          val designator = make
          interned.put(key, Entry(designator, key, collected))
          designator

    def top(name: Text): Designator = intern(0, 0L, name)(new Top(name))

    def term(parent: Designator, name: Text): Designator =
      intern(1, parent.id, name)(new Term(parent, name))

    def member(parent: Designator, name: Text): Designator =
      intern(2, parent.id, name)(new Type(parent, name))

    def apply(text: Text): Designator =
      def recur(i: Ordinal, start: Ordinal, designator: Optional[Designator]): Designator =
        def next = text.segment(start thru i - 1)

        text(i) match
          case Unset => designator.lay(top(next))(term(_, next))
          case '.'   => recur(i + 1, i + 1, designator.lay(top(next))(term(_, next)))
          case '#'   => recur(i + 1, i + 1, designator.lay(top(next))(member(_, next)))
          case char  => recur(i + 1, start, designator)

      recur(Prim, Prim, Unset)

  enum Designator:
    case Top private[stenography] (name: Text)
    case Term private[stenography] (parent0: Designator, name: Text)
    case Type private[stenography] (parent0: Designator, name: Text)

    // The number this designator was given when it was made, which no other has.
    val id: Long = Designator.next()

    // Interning makes a designator the only one of its name, so it is equal to itself alone:
    // the instance compares the number, and a standard-library set or map which is still keyed
    // by designators compares references, which is the same.

    def name: Text

    def child(name: Text, isType: Boolean) =
      if isType then Designator.member(this, name) else Designator.term(this, name)

    def qualified: Text = text(using Imports.empty)

    def companionObject: Designator = this match
      case Type(parent, name) => Designator.term(parent, name)
      case other              => other

    def companionType: Designator = this match
      case Term(parent, name) => Designator.member(parent, name)
      case other              => other

    def parent: Optional[Designator] = this match
      case Type(parent, _) => parent
      case Term(parent, _) => parent
      case Top(_)          => Unset

    def symbol(typeSymbol: Text = "#", termSymbol: Text = "."): Text = parent match
      case Type(_, _) => typeSymbol
      case Term(_, _) => termSymbol
      case Top(_)     => termSymbol
      case _          => ""

    def render: Text = this match
      case Top(name)          => name
      case Type(parent, name) => s"${parent.render}${symbol("⌗")}$name"
      case Term(parent, name) => s"${parent.render}${symbol("⌗")}$name"

    def text(using imports: Imports): Text =
      if imports.hasDirect(this) then name else parent.lay(name): parent =>
        if imports.has(parent) then name else s"${parent.text}${symbol("#")}$name"

  object Imports:
    val empty: Imports = Imports(sci.Set(), sci.Set())

    // A designator's fully-qualified dotted name, as the compiler's denotations look it up.
    private def path(designator: Designator): String =
      designator.parent.lay(designator.name): parent => s"${path(parent)}.${designator.name}"

    // The designators reachable by their leaf name through the `export` aliases declared in
    // `scope`, a package or object such as `soundness`: each alias's target type, and its
    // companion. This is the non-macro counterpart of the harvest `internal.name` performs for
    // every wildcard import at a macro expansion site, for callers which render types outside
    // any macro (a REPL abbreviating a diagnostic against the session's imports) and so must
    // build their `Imports` by hand. Rendering a target goes through `Syntax`, which needs the
    // quote cache installed on the context — a macro's context has it; a standalone one must
    // install it, as `delicious.Reifier` does. A scope which does not resolve, or whose
    // declarations cannot be read, contributes nothing: a rendering must never throw.
    def exports(scope: Designator)(using context: dotty.tools.dotc.core.Contexts.Context)
    :   sci.Set[Designator] =

      import dotty.tools.dotc.core.Denotations
      import dotty.tools.dotc.core.Names.termName

      try
        val denotation = Denotations.staticRef(termName(path(scope)), generateStubs = false)

        if !denotation.exists then sci.Set() else
          given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()
          given Bindings = Bindings()
          stenography.internal.scopeInfo(denotation.symbol)(0).toSet
      catch case NonFatal(_) => sci.Set()

    // `Imports(designators, direct)`, with `direct` extended by the `exports` of every one of
    // `designators`, so that a type reached through a wildcard-imported prelude renders as the
    // user would write it.
    // The infix type aliases declared in `scope` which each refine a single type member, by that
    // member's name: what lets `Play { type Form = Json }` be written `Play in Json` where `scope`
    // is wildcard-imported. Where two aliases claim a member, the one first by name wins, as in
    // a macro's harvest.
    def infixAliases(scope: Designator)(using context: dotty.tools.dotc.core.Contexts.Context)
    :   sci.Map[String, Text] =

      import dotty.tools.dotc.core.Denotations
      import dotty.tools.dotc.core.Names.termName

      try
        val denotation = Denotations.staticRef(termName(path(scope)), generateStubs = false)

        if !denotation.exists then sci.Map() else
          given quotes: scala.quoted.Quotes = scala.quoted.runtime.impl.QuotesImpl()
          given Bindings = Bindings()

          stenography.internal.scopeInfo(denotation.symbol)(1).groupBy(_(0)).view
          . mapValues: candidates => candidates.map(_(1)).min
          . toMap
      catch case NonFatal(_) => sci.Map()

    def resolve(designators: sci.Set[Designator], direct: sci.Set[Designator])
      ( using dotty.tools.dotc.core.Contexts.Context )
    :   Imports =

      val aliases: sci.Map[String, Text] =
        designators.toList.flatMap(infixAliases(_).toList).groupBy(_(0)).view.mapValues:
          candidates => candidates.map(_(1)).min

        . toMap

      Imports(designators, direct ++ designators.flatMap(exports), aliases)

  // `aliases` maps a refined member's name to the infix type alias in scope which refines it,
  // for `Syntax.text` to prefer; empty unless resolved against a compiler context.
  //
  // `pureFuns` records whether the code being written to has pure functions enabled (which
  // capture checking implies). It decides how a function type with no capture set is written:
  // as `->` when pure functions are on, and as `=>` when they are off, since `A => B` desugars to
  // `ImpureFunctionN` only in the former case. Without a compiler context to consult, the
  // pure-functions reading is assumed, so that `->` and `=>` at least stay distinguishable.
  case class Imports
    ( designators: sci.Set[Designator],
      direct:      sci.Set[Designator],
      aliases:     sci.Map[String, Text] = sci.Map(),
      pureFuns:    Boolean               = true ):

    def has(designator: Designator): Boolean = designators.contains(designator)
    def hasDirect(designator: Designator): Boolean = direct.contains(designator)

  // The state shared by the construction of `Syntax` trees: the names given to the binders of
  // recursive types, and a cache of the trees already built. Nothing in it depends on where a tree
  // will be written, since every choice which does (the qualification of names, the arrows of
  // function types, and infix type aliases) is made by `Syntax.text` against an `Imports`; so
  // `internal.name` shares one `Bindings` across a compilation run.
  final class Bindings():
    private val names = IdentityHashMap[AnyRef, Text]()
    private val counters = scm.HashMap[Text, Int]()
    private[stenography] val cache = scm.HashMap[Any, Syntax]()

    // Each `export` forwarder met while building a tree, with the type at the end of its chain of
    // forwarders. A forwarder is recorded rather than replaced by its target, because whether the
    // target is any shorter to write depends on the scope, which a tree does not know.
    private[stenography] val forwarders = scm.HashMap[Designator, Designator]()

    // The forwarders, and their companions, whose target `reachable` says can be written by its
    // leaf alone, and which have that same leaf: they name the same type, so are written likewise.
    def forwarded(reachable: Designator => Boolean): scala.collection.immutable.List[Designator] =
      forwarders.iterator.collect:
        case (forwarder, target) if forwarder.name == target.name && reachable(target) =>
          scala.collection.immutable.List(forwarder, forwarder.companionObject)

      . flatten.toList

    def nameFor(binder: Matchable, candidate: => Text): Text =
      val key = Universal.cast[AnyRef](binder)
      val existing = names.get(key)

      if existing != null then existing
      else
        val base = candidate
        val n = counters.getOrElse(base, 0)
        counters(base) = n + 1
        val fresh = if n == 0 then base else s"$base${n + 1}"
        names.put(key, fresh)

        fresh

  inline def name[designator <: AnyKind]: Text = ${stenography.internal.designator[designator]}

  // Capture sets survive into a macro's view of a type as ordinary annotations, since a macro
  // runs long before the capture checker turns them into capturing types. `T^{a, b}` carries
  // `@retains[a.type | b.type]`, `T^` carries `@retainsCap`, and an impure by-name type
  // carries `@retainsByName`. The refinements a capability can have within a set — reach,
  // read-only and the classifier restrictions `only` and `except` — are annotations on the
  // reference itself. These are compared by full name rather than by symbol so that a compiler
  // version which does not define one of them cannot break the others.
  private val Into = "scala.annotation.internal.$into"
  private val Retains = "scala.annotation.retains"
  private val RetainsCap = "scala.annotation.retainsCap"
  private val Reach = "scala.annotation.internal.reachCapability"
  private val ReadOnly = "scala.annotation.internal.readOnlyCapability"
  private val Only = "scala.annotation.internal.onlyCapability"
  private val Except = "scala.annotation.internal.exceptCapability"
  private val RetainsByName = "scala.annotation.retainsByName"
  private val CapSet = "scala.caps.CapSet"

  val Space: Symbolic = Symbolic(" ")
  val Colon: Symbolic = Symbolic(": ")
  val Comma: Symbolic = Symbolic(", ")
  val Open: Symbolic = Symbolic("(")
  val Close: Symbolic = Symbolic(")")
  val OpenType: Symbolic = Symbolic("[")
  val CloseType: Symbolic = Symbolic("]")
  val Plus: Symbolic = Symbolic("+")
  val Minus: Symbolic = Symbolic("-")

  def symbolic(name: Text): Symbolic =
    Symbolic(if scala.Primitive.startsWith(name, "_$") then name.stdlib.drop(2) else name)

  private def candidateName(using Quotes)(rt: quotes.reflect.RecursiveType): Text =
    import quotes.reflect.*

    def base(repr: TypeRepr): String = repr.absolve match
      case Refinement(parent, _, _) => base(parent)
      case AppliedType(tycon, _)    => base(tycon)
      case TypeRef(_, name)         => name
      case other                    => other.typeSymbol.name

    val raw = base(rt.underlying)

    if scala.Primitive.isEmpty(raw)
    then "self"
    else scala.Primitive.charAt(raw, 0).toLower.tt + scala.Primitive.substring(raw, 1)

  // The elements of a `@retains[…]` capture set. Several capabilities are joined into a single
  // type argument with `|`, and `Nothing` stands for the empty set.
  private def retained(using Quotes)(annotation: quotes.reflect.TypeRepr)
  :   scala.List[quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    def elements(repr: TypeRepr): scala.List[TypeRepr] = repr.absolve match
      case OrType(left, right) => elements(left) ++ elements(right)

      case repr =>
        if Universal.eq(repr.typeSymbol, defn.NothingClass) then scala.Nil else sciList(repr)

    annotation.absolve match
      case AppliedType(_, scala.List(argument)) => elements(argument)
      case _                                    => sciList()


  // A single capability within a capture set. Unlike a singleton type in any other position, a
  // capability is written without a `.type` suffix, and the roots are named as the compiler
  // prints them rather than by their qualified paths.
  private def captureRef(using Quotes, Bindings)(repr: quotes.reflect.TypeRepr): Syntax =
    import quotes.reflect.*

    def reference(repr: TypeRepr): Syntax =
      val symbol = repr.termSymbol

      if symbol.exists && symbol.owner.fullName == "scala.caps" then symbol.name match
        case name@("any" | "fresh" | "cap") => Symbolic(name)
        case _                              => plain(repr)
      else plain(repr)

    def plain(repr: TypeRepr): Syntax = apply(repr) match
      case Value(designator) => Simple(designator)
      case syntax            => syntax

    repr.absolve match
      case AnnotatedType(tpe, annotation) =>
        annotation.tpe.typeSymbol.fullName match
          case Reach    => Suffix(captureRef(tpe), "*")
          case ReadOnly => Suffix(captureRef(tpe), ".rd")

          case name@(Only | Except) => annotation.tpe.absolve match
            case AppliedType(_, scala.List(classifier)) =>
              val restriction = if name == Only then ".only[" else ".except["

              val restricted: List[Syntax] =
                List(Primitive(restriction), apply(classifier), Primitive("]"))

              Compound(captureRef(tpe) :: restricted)

            case _ =>
              captureRef(tpe)

          case _ =>
            captureRef(tpe)

      case repr =>
        reference(repr)

  // The capture set attached to one bound of a capture-set parameter, or `Unset` if the bound
  // is trivial (a bare `CapSet`, or the universal set written `CapSet^`).
  private def captureBound(using Quotes, Bindings)(repr: quotes.reflect.TypeRepr)
  :   Optional[List[Syntax]] =

    import quotes.reflect.*

    repr.absolve match
      case AnnotatedType(tpe, annotation) => annotation.tpe.typeSymbol.fullName match
        case Retains    => (retained(annotation.tpe).map(captureRef(_))).to(List)
        case RetainsCap => Unset
        case _          => captureBound(tpe)

      case _ =>
        Unset

  private def derivesFromCapSet(using Quotes)(repr: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*

    repr.absolve match
      case AnnotatedType(tpe, _) => derivesFromCapSet(tpe)
      case repr                  => repr.typeSymbol.fullName == CapSet

  // A capture-set parameter, `C^`, is encoded as the bounds `>: CapSet <: CapSet^`. Rendering
  // those bounds literally would expose the encoding, so show the parameter as it was written,
  // with only whichever of its bounds are nontrivial.
  private def captureVarBounds(using Quotes, Bindings)
    ( sub: Syntax, lower: quotes.reflect.TypeRepr, upper: quotes.reflect.TypeRepr )
  :   Optional[Syntax] =

    if !derivesFromCapSet(lower) || !derivesFromCapSet(upper) then Unset else
      // The bounds are written after the `^`, so they compose by concatenation rather than as
      // infix operators, which would parenthesise the `^`.
      def bound(operator: Text, refs: List[Syntax]): List[Syntax] =
        List(Primitive(operator), Sequence('{', refs))

      val lowered = captureBound(lower).lay(Nil): refs =>
        if refs.nil then Nil else bound(" >: ", refs)

      val uppered = captureBound(upper).lay(Nil)(bound(" <: ", _))

      Compound(Capturing(sub, Unset) :: (lowered + uppered))


  def typeBounds(using Quotes, Bindings)
    ( sub: Syntax, lower: quotes.reflect.TypeRepr, upper: quotes.reflect.TypeRepr )
  :   Syntax =

    import quotes.reflect.*

    captureVarBounds(sub, lower, upper).or:
      if Universal.equal(lower, upper) then apply(lower)
      else if Universal.eq(lower.typeSymbol, defn.NothingClass) &&
        Universal.eq(upper.typeSymbol, defn.AnyClass)
      then sub
      else if Universal.eq(lower.typeSymbol, defn.NothingClass) then Infix(sub, "<:", apply(upper))
      else if Universal.eq(upper.typeSymbol, defn.AnyClass) then Infix(sub, ">:", apply(lower))
      else Infix(Infix(sub, ">:", apply(lower)), "<:", apply(upper))


  def contextBounds(using Quotes, Bindings)(clauses: List[quotes.reflect.ParamClause])
  :   scala.collection.immutable.Map[Text, Syntax] =

    import quotes.reflect.*

    clauses.bind:
      case TermParamClause(defs) =>
        defs.collect:
          case ValDef(name, meta, default) if scala.Primitive.startsWith(name, "evidence$") =>

          apply(meta.tpe) match
            case Infix(Simple(designator), "is", right)          => sciList(designator -> right)
            case Application(Simple(designator), List(right), _) => sciList(designator -> right)
            case _                                               => sciList()

      case _ =>
        sciList()

    . flatMap { elements => elements }.group(_(0).name)
    . stdlib
    . view
    . mapValues:
        case List(bound) => bound(1)
        case bounds      => Sequence('{', bounds.map(_(1)))

    . to(scala.collection.immutable.Map)


  def clause(using Quotes, Bindings)
    ( clause: quotes.reflect.ParamClause, showUsing: Boolean, context: Map[Text, Syntax] )
  :   Syntax =

    import quotes.reflect.*

    clause.absolve match
      case TermParamClause(termDefs) =>
        val contextual = termDefs.exists(_.symbol.flags.is(Flags.Given))

        val items0 = termDefs.filter:
          case ValDef(name, _, _) if !scala.Primitive.startsWith(name, "evidence$") => true
          case _                                                   => false

        var parens = items0.length != 1 || showUsing

        val items = items0.map: value =>
          value.absolve match
            case valDef@ValDef(name, meta, default)
                if !scala.Primitive.startsWith(name, "evidence$") =>

              val evidence = scala.Primitive.startsWith(name, "x$")

              val syntax =
                if evidence then apply(meta.tpe)
                else
                  parens = true
                  Named(contextual && showUsing, name, apply(meta.tpe))

              if valDef.symbol.flags.is(Flags.Inline) then Prefix("inline", syntax) else syntax

        if !parens then items(0) else Sequence('(', items.to(List))

      case TypeParamClause(typeDefs) =>
        val items = typeDefs.map:
          case typeDef@TypeDef(name, bounds) =>
            val flags = typeDef.symbol.flags

            val ref = symbolic(name)

            val syntax = bounds match
              case LambdaTypeTree(typeDefs, other) => symbolic(name) // FIXME: todo

              case TypeBoundsTree(lower, upper) =>
                typeBounds(symbolic(name), lower.tpe, upper.tpe)

              case other =>
                symbolic(name)

            context(name).lay(syntax)(Infix(syntax, ": ", _))

        Sequence('[', items.to(List))


  def signature(using Quotes, Bindings)(name: Text, repr: quotes.reflect.TypeRepr): Declaration =
    import quotes.reflect.*

    repr.absolve match
      case MethodType(arguments0, types, result) =>
        val params =
          arguments0.zip(types).map: (argument, tpe) => Named(false, argument, apply(tpe))

        Declaration(true, List(Sequence('(', params.to(List))), apply(result))

      case ByNameType(tpe) =>
        Declaration(true, List(), apply(tpe))

      case TypeBounds(lower, upper) =>
        Declaration(false, Nil, typeBounds(symbolic("?"), lower, upper))

      case TypeLambda(arguments0, bounds, tpe) =>
        val arguments = arguments0.zip(bounds).map:
          case (argument, TypeBounds(lower, upper)) => typeBounds(symbolic(argument), lower, upper)

        Declaration(false, List(Sequence('[', arguments.to(List))), apply(tpe))

      case other =>
        Declaration(true, List(), apply(other))

  // Render a method type as a function type. This is the shape a dependent function type takes
  // inside its `apply` refinement, and the shape a polymorphic function type's body takes.
  private def methodSyntax(using Quotes, Bindings)
    ( method: quotes.reflect.MethodType, refs: List[Syntax], impure: Boolean )
  :   Syntax =

    import quotes.reflect.*

    method.absolve match
      case MethodType(names, types, result) =>
        val unnamed = names.all(scala.Primitive.startsWith(_, "x$"))

        val parameters =
          if names.isEmpty then Sequence('(', Nil)
          else if unnamed && names.length == 1 then apply(types.head)
          else if unnamed then Sequence('(', (types.map(apply(_))).to(List))
          else
            val parameters2 = names.zip(types).map: (name, typ) => Named(false, name, apply(typ))

            Sequence('(', parameters2.to(List))

        Function(parameters, method.isContextual, impure, refs, apply(result))


  // Render `repr` as a function type, or `Unset` if it is not one. `refs` is the capture set
  // from an enclosing `@retains` annotation, and `universal` records whether that annotation
  // was instead `@retainsCap`, which is how `A => B` reaches here once its `ImpureFunctionN`
  // alias has been expanded.
  private def functionSyntax(using Quotes)(using bindings: Bindings)
    ( repr: quotes.reflect.TypeRepr, refs: List[Syntax], universal: Boolean )
  :   Optional[Syntax] =

    import quotes.reflect.*

    // Whether pure functions are in scope at the use site is not decided here, so that the
    // tree depends on the type alone: without them `A => B` is a bare `FunctionN`, and `text`
    // writes every function arrow as `=>`.
    def impure(base: TypeRepr): Boolean =
      universal || scala.Primitive.startsWith(base.typeSymbol.name, "Impure")

    repr.absolve match
      case typ@Refinement(base, "apply", method: MethodType) if typ.isFunctionType =>
        methodSyntax(method, refs, impure(base))

      case typ@AppliedType(base, arguments) if typ.isFunctionType =>
        val parameters = arguments.init match
          case scala.List(one) => apply(one)
          case many            => Sequence('(', (many.map(apply(_))).to(List))

        val result = apply(arguments.last)

        Function(parameters, typ.isContextFunctionType, impure(base), refs, result)

      case _ =>
        Unset


  def term(using Quotes, Bindings)(repr: quotes.reflect.TermRef): Designator = apply(repr) match
    case Value(value) => value
    case _            => panic(m"expected a Value")

  // A skolem, which the compiler writes `?1`, stands for a value with no stable path but a known
  // type: the unstable argument of a dependent method, say. The Quotes API has no view of one,
  // so it is recognised, and the type it stands for read, through the compiler's own types.
  private def isSkolem(using Quotes)(repr: quotes.reflect.TypeRepr): Boolean =
    repr.absolve match
      case _: dotty.tools.dotc.core.Types.SkolemType => true
      case _                                         => false

  private def skolemInfo(using Quotes)(repr: quotes.reflect.TypeRepr): quotes.reflect.TypeRepr =
    repr.absolve match
      case skolem: dotty.tools.dotc.core.Types.SkolemType =>
        Universal.cast[quotes.reflect.TypeRepr](skolem.info)

  // What a type member aliases, where it is an alias rather than a bounded member, taken one
  // step in, so that an alias the member names is kept rather than dealiased away. The Quotes
  // API offers only a full `dealias`, so the member's info is read through the compiler's own
  // types, which needs the context a macro's `Quotes` carries.
  private def memberAlias(using Quotes)(ref: quotes.reflect.TypeRef)
  :   Optional[quotes.reflect.TypeRepr] =

    import dotty.tools.dotc.core.Types

    quotes.absolve match
      case impl: scala.quoted.runtime.impl.QuotesImpl =>
        given dotty.tools.dotc.core.Contexts.Context = impl.ctx

        Universal.cast[Types.TypeRef](ref).info match
          case Types.TypeAlias(alias) => Universal.cast[quotes.reflect.TypeRepr](alias)
          case _                      => Unset

      case _ =>
        Unset

  // What an `export` forwarder forwards to, where `ref` is one and merely renames its target.
  private def forwarded(using Quotes)(ref: quotes.reflect.TypeRef)
  :   Optional[quotes.reflect.TypeRepr] =

    import dotty.tools.dotc.core.{Flags, Types}

    quotes.absolve match
      case impl: scala.quoted.runtime.impl.QuotesImpl =>
        given dotty.tools.dotc.core.Contexts.Context = impl.ctx
        val typeRef = Universal.cast[Types.TypeRef](ref)

        if !typeRef.symbol.is(Flags.Exported) then Unset else typeRef.info match
          case Types.TypeAlias(alias) =>
            stenography.internal.renamed(alias).fold(Unset): target =>
              Universal.cast[quotes.reflect.TypeRepr](target)

          case _ =>
            Unset

      case _ =>
        Unset

  // Whether a type constructor is `NamedTuple.NamedTuple`, by its symbol. A subtype check
  // against the unpickled type asserts (`NoDenotation.owner`) outside a macro expansion for an
  // applied type whose head is an opaque type seen from outside its scope — proscenium's
  // `List`, `Map` and `Optional`, say, from a tool rendering a classpath's signatures — so the
  // type is recognised without one.
  private def isNamedTuple(using Quotes)(base: quotes.reflect.TypeRepr): Boolean =
    val symbol = base.typeSymbol
    !symbol.isNoSymbol && symbol.name == "NamedTuple" && symbol.owner.name == "NamedTuple$"

  def apply(using Quotes)(using bindings: Bindings = Bindings())
    ( repr: quotes.reflect.TypeRepr, retry: Boolean = true )
  :   Syntax =

    bindings.cache.establish(repr):
      import quotes.reflect.*

      def isPackage(name: String): Boolean =
        scala.Primitive.endsWith(name, "$package") || name == "package"

      repr.absolve match
        case ThisType(ref) =>
          apply(ref) match
            case Simple(Designator.Type(parent, name)) => Simple(Designator.term(parent, name))
            case syntax                                => syntax

        case typeRef@TypeRef(NoPrefix(), name) =>
          Simple(Designator.top(name))

        // A type member selected from a skolem, `?1.Alias`, is what the type the skolem stands
        // for says it is: the member's alias, where that type aliases it, and otherwise, where
        // it only bounds it, a projection on that type. The typer reduces such a selection itself
        // when it can see the member in the type, so the ones which reach here have it behind a
        // type alias, as a typeclass written `Play is Staged to Act` does.
        case typeRef@TypeRef(prefix, name) if isSkolem(prefix) =>
          memberAlias(typeRef).lay(Projection(apply(skolemInfo(prefix)), name))(apply(_))

        // A bare skolem is written as the type it stands for.
        case repr if isSkolem(repr) =>
          apply(skolemInfo(repr))

        case typeRef@TypeRef(prefix, name) =>
          val module = typeRef.typeSymbol.flags.is(Flags.Module)
          val name2 = if module then name.stdlib.dropRight(1) else name

          val syntax =
            if prefix.typeSymbol.flags.is(Flags.Package)
            then Simple(Designator.member(Designator(prefix.show), name2))
            else apply(prefix) match
              case value@Value(designator) =>
                if isPackage(name2) then value else Simple(Designator.member(designator, name2))

              case simple@Simple(designator) =>
                if isPackage(name2) then simple else Simple(Designator.member(designator, name2))

              case refined@Structural(base, members, defs) =>
                members(name).or(Projection(refined, name))

              case symbolic@Symbolic(_) =>
                Selection(symbolic, name)

              case selection: Selection =>
                Selection(selection, name)

              // Any other prefix is a type rather than a path, so this is a projection from it:
              // an applied alias such as `Play is Staged to Act`, which is what the compiler leaves
              // when it replaces a skolem with the type it stands for. As with a skolem, the
              // member is written as its alias where the prefix aliases it.
              case other =>
                memberAlias(typeRef).lay(Projection(other, name))(apply(_))

          // A forwarder is written as itself, but noted with the type it forwards to, so that
          // `internal.name` can write it by its leaf where that type is written so.
          syntax match
            case Simple(forwarder) => forwarded(typeRef).let(apply(_)) match
              case Simple(target) =>
                bindings.forwarders(forwarder) = bindings.forwarders.getOrElse(target, target)

              case _ =>
                ()

            case _ =>
              ()

          syntax

        case termRef@TermRef(NoPrefix(), name) =>
          Value(Designator.top(name))

        case termRef@TermRef(ThisType(TypeRef(NoPrefix(), "<root>")), name) =>
          Value(Designator.top(name))

        case termRef@TermRef(prefix, name) =>
          apply(prefix) match
            case value@Value(designator) =>
              if isPackage(name) then value else Value(Designator.term(designator, name))

            case simple@Simple(designator) =>
              if isPackage(name) then simple else Value(Designator.term(designator, name))

            case refined@Structural(base, members, defs) =>
              members(name).or(Projection(refined, name))

            case symbolic@Symbolic(_) =>
              Selection(symbolic, name)

            case selection: Selection =>
              Selection(selection, name)

            case other =>
              Primitive("<unknown>")

        case AnnotatedType(tpe, annotation) =>
          annotation.tpe.typeSymbol.fullName match
            case Into =>
              Prefix("into", apply(tpe))

            // A capture set on a function type belongs in its arrow, and anywhere else it is
            // written after the type with a `^`.
            case Retains =>
              val refs = (retained(annotation.tpe).map(captureRef(_))).to(List)
              functionSyntax(tpe, refs, false).or(Capturing(apply(tpe), refs))

            case RetainsCap =>
              functionSyntax(tpe, Nil, true).or(Capturing(apply(tpe), Unset))

            case Reach | ReadOnly | Only | Except =>
              captureRef(repr)

            // Every other annotation, including the markers the capture checker leaves on
            // inferred and declared types, is invisible in the type's source form.
            case _ =>
              apply(tpe)

        case OrType(left, right) =>
          Infix(apply(left), "|", apply(right))

        case AndType(left, right) =>
          Infix(apply(left), "&", apply(right))

        // An impure by-name type, `=> T`, carries a `@retainsByName` annotation; without it the
        // type is the pure by-name type, `-> T`, which `text` writes `=> T` where pure functions
        // are not in scope.
        case ByNameType(tpe) =>
          tpe.absolve match
            case AnnotatedType(tpe, annotation)
            if annotation.tpe.typeSymbol.fullName == RetainsByName =>
              Prefix("=>", apply(tpe))

            case _ =>
              Prefix("->", apply(tpe))

        case FlexibleType(tpe) =>
          Suffix(apply(tpe), "?")

        case typ@AppliedType(base, arguments0) =>
          if typ.isFunctionType then
            functionSyntax(typ, Nil, false).or(Primitive("<unknown>"))
          else if Universal.eq(typ.typeSymbol, defn.RepeatedParamClass)
          then
            Suffix(apply(arguments0.head), " *")
          else if arguments0.length == 2 && repr.typeSymbol.flags.is(Flags.Infix)
          then
            Application(apply(base), (arguments0.map(apply(_))).to(List), true)
          else if defn.isTupleClass(base.typeSymbol)
          then
            Sequence('(', (arguments0.map(apply(_))).to(List))
          else if isNamedTuple(base)
          then
            arguments0(0).absolve match
              case AppliedType(_, names) => apply(arguments0(1)).absolve match
                case Sequence(_, elements) =>
                  // stdlib bridge: `names` is the compiler's own stdlib `List` of type arguments.
                  val named = names.zip(elements.stdlib).map:
                    _.absolve match
                      case (ConstantType(StringConstant(name)), element) =>
                        Named(false, name, element)

                  Sequence('(', named.to(List))

              case ref@TypeRef(prefix, name) =>
                apply(ref)

          else
            Application(apply(base), (arguments0.map(apply(_))).to(List), false)

        case ConstantType(constant) =>
          constant.absolve match
            case ByteConstant(byte)     => Primitive(s"$byte.toByte")
            case ShortConstant(short)   => Primitive(s"$short.toShort")
            case IntConstant(int)       => Primitive(int.tt)
            case LongConstant(long)     => Primitive(s"${long}L")
            case BooleanConstant(true)  => Primitive("true")
            case BooleanConstant(false) => Primitive("false")
            case StringConstant(string) => Primitive(s"\"$string\"")
            case CharConstant(char)     => Primitive(s"'$char'")
            case DoubleConstant(double) => Primitive(Text(double))
            case FloatConstant(float)   => Primitive(s"${Text(float)}F")
            case UnitConstant()         => Primitive("()")
            case NullConstant()         => Primitive("null")

            case ClassOfConstant(cls) =>
              Application(Primitive("classOf"), List(apply(cls)), false)

        // A dependent function type. Its purity is carried by the refined function class, not
        // by the method type, so the two have to be rendered together.
        case typ@Refinement(base, "apply", member) =>
          functionSyntax(typ, Nil, false).or(apply(member))

        // A type member which is an alias, `type Form = Json`, is kept as the bare type it
        // aliases rather than as a `Declaration`, which is how `text` knows that an infix type
        // alias in scope could write it: `Play { type Form = Json }` as `Play in Json`. Whether one
        // is in scope is decided there, so that the tree depends on the type alone. A bounded
        // member, `type Form <: Json`, is not what `Play in Json` expands to, so it stays a
        // `Declaration`.
        case Refinement(base, name, member) =>
          if name == "Self" then Infix(apply(member), "is", apply(base))
          else
            // One member joins the few a refinement has.
            import proscenium.dysasymptotics.linearEdit

            val refined: Structural = apply(base) match
              case refined@Structural(base, members, defs) => refined

              case other =>
                Structural(other, Ledger(), Ledger())

            member match
              case TypeBounds(lower, upper) if Universal.equal(lower, upper) =>
                refined.copy(types = refined.types.define(name, apply(lower)))

              case _ =>
                signature(name, member) match
                  case signature@Declaration(method, _, _) =>
                    if method then refined.copy(terms = refined.terms.define(name, signature))
                    else refined.copy(types = refined.types.define(name, signature))

        case TypeBounds(lower, upper) =>
          typeBounds(Symbolic("?"), lower, upper)

        case method: MethodType =>
          methodSyntax(method, Nil, false)

        case typ@PolyType(arguments0, types, result) =>
          val arguments = arguments0.zip(types).map:
            case (name, TypeBounds(lower, upper)) =>
              typeBounds(symbolic(name), lower, upper)

          Infix(Sequence('[', arguments.to(List)), "=>", apply(result))

        case TypeLambda(arguments0, bounds, tpe) =>
          val arguments = arguments0.zip(bounds).map:
            case (argument, TypeBounds(lower, upper)) =>
              typeBounds(symbolic(argument), lower, upper)

          Infix(Sequence('[', arguments.to(List)), "=>>", apply(tpe))

        case ParamRef(binder, n) =>
          binder match
            case TypeLambda(params, _, _) => symbolic(params(n))
            case MethodType(params, _, _) => symbolic(params(n))
            case PolyType(params, _, _)   => symbolic(params(n))
            case other                    => Primitive("ParamRef")

        case rt@RecursiveType(body) =>
          bindings.nameFor(rt, candidateName(rt))
          apply(body)

        case RecursiveThis(binder) =>
          Symbolic(bindings.nameFor(binder, candidateName(binder)))

        case MatchType(_, scrutinee, cases) =>
          def renderCase(case0: TypeRepr): Syntax = case0.absolve match
            case TypeLambda(_, _, body) => renderCase(body)
            case other                  => apply(other)

          Syntax.Match(apply(scrutinee), cases.map(renderCase).to(List))

        case MatchCase(pattern, rhs) =>
          Prefix("case", Infix(apply(pattern), "=>", apply(rhs)))

        case SuperType(_, _) =>
          Symbolic("super")

        case NoPrefix() =>
          Primitive("")

        case repr =>
          if retry then apply(repr.typeSymbol.typeRef, false) else Primitive("<unknown>")

enum Syntax derives Discernible:
  case Simple(designator: Syntax.Designator)
  case Symbolic(text: Text)
  case Primitive(text: Text)
  case Projection(base: Syntax, text: Text)
  case Structural(syntax: Syntax, types: Ledger[Text, Syntax], terms: Ledger[Text, Syntax])
  case Infix(left: Syntax, middle: Text, right: Syntax)
  case Prefix(middle: Text, right: Syntax)
  case Suffix(left: Syntax, suffix: Text)
  case Application(left: Syntax, elements: List[Syntax], infix: Boolean)
  case Selection(left: Syntax, right: Text)
  case Named(isUsing: Boolean, name: Text, syntax: Syntax)
  case Sequence(style: '(' | '[' | '{', syntaxes: List[Syntax])
  case Declaration(method: Boolean, syntaxes: List[Syntax], result: Syntax)
  case Value(designator: Syntax.Designator)
  case Compound(syntaxes: List[Syntax])
  case Match(scrutinee: Syntax, cases: List[Syntax])

  // A capture set of `Unset` is the universal one, written `T^`, as distinct from the empty
  // one, written `T^{}`.
  case Capturing(base: Syntax, refs: Optional[List[Syntax]])

  // A function type, whose arrow records both whether the function is pure and, if it has been
  // given one, its capture set.
  case Function
    ( parameters: Syntax,
      contextual: Boolean,
      impure:     Boolean,
      refs:       List[Syntax],
      result:     Syntax )

  def precedence: Int = this match
    case Structural(_, _, _)     => 0
    case Prefix(_, _)            => 0
    case Named(_, _, _)          => 0
    case Suffix(_, _)            => 0
    case Function(_, _, _, _, _) => 4
    case Capturing(_, _)         => 9
    case Match(_, _)             => 10
    case Infix(_, "<:", _)       => 10
    case Infix(_, ">:", _)       => 10
    case Projection(_, _)        => 9
    case Compound(_)             => 10
    case Simple(_)               => 10
    case Symbolic(_)             => 10
    case Primitive(_)            => 10
    case Application(_, _, _)    => 10
    case Selection(_, _)         => 10
    case Sequence(_, _)          => 10
    case Declaration(_, _, _)    => 10
    case Value(_)                => 10

    case Infix(_, middle, _) =>
      scala.Primitive.charAt(middle, 0) match
        case '|'                   => 1
        case '^'                   => 2
        case '&'                   => 3
        case '!' | '='             => 4
        case '<' | '>'             => 5
        case ':'                   => 6
        case '+' | '-'             => 7
        case '%' | '*' | '/'       => 8
        case char if char.isLetter => 0
        case _                     => 9

  def qualified: Text = text(using Syntax.Imports.empty)

  // An infix alias is written infix when it can be written unqualified: its parent is imported,
  // or it is reachable by its leaf through an export. The choice is made here, apart from the
  // rendering, so that a rendering which parenthesises by the precedence of what it encloses
  // can make it first.
  private def infixed(using imports: Syntax.Imports): Syntax = this match
    case Application(Simple(Syntax.Designator.Type(parent, name)), List(first, second), true)
    if imports.has(parent) || imports.hasDirect(Syntax.Designator.member(parent, name)) =>
      Infix(first, name, second)

    case other =>
      other

  def text(using imports: Syntax.Imports): Text = this match
    case Simple(designator)                      => designator.text
    case Symbolic(text)                          => text
    case Primitive(text)                         => text
    case Selection(left, right)                  => s"${left.text}.${right}"
    case Prefix("->", base) if !imports.pureFuns => s"=> ${base.text}"
    case Prefix(prefix, base)                    => s"$prefix ${base.text}"
    case Suffix(base, suffix)                    => s"${base.text}$suffix"
    case Sequence('(', elements)                 => s"(${joined(elements.map(_.text), ", ")})"
    case Sequence('[', elements)                 => s"[${joined(elements.map(_.text), ", ")}]"
    case Sequence('{', elements)                 => s"{${joined(elements.map(_.text), ", ")}}"
    case Value(designator)                       => s"${designator.text}.type"
    case Compound(syntaxes)                      => joined(syntaxes.map(_.text))

    // A refinement or an infix type under a projection needs parentheses: `Play { type Q = Int }#R`
    // would project from `Int`.
    case Projection(base, text) =>
      val base2 = base.infixed
      val base3 = if base2.precedence < precedence then Sequence('(', List(base2)) else base2
      s"${base3.text}#$text"

    case Capturing(base, refs) =>
      val base2 = if base.precedence < precedence then Sequence('(', List(base)) else base

      refs.lay(s"${base2.text}^"): refs =>
        s"${base2.text}^{${joined(refs.map(_.text), ", ")}}"

    case Function(parameters, contextual, impure, refs, result) =>
      // Function types are right-associative, so a function to the left of the arrow needs
      // parentheses where one to the right does not.
      val wrap = parameters.precedence <= precedence
      val left = if wrap then Sequence('(', List(parameters)) else parameters
      val right = if result.precedence < precedence then Sequence('(', List(result)) else result
      val set = if refs.nil then "" else joined(refs.map(_.text), ", ", "{", "}")
      val impure2 = impure || !imports.pureFuns
      val arrow = s"${if contextual then "?" else ""}${if impure2 then "=>" else "->"}$set"

      s"${left.text} $arrow ${right.text}"

    case Match(scrutinee, cases) =>
      s"${scrutinee.text} match { ${joined(cases.map(_.text), "; ")} }"

    case Declaration(method, syntaxes, result) =>
      s"${joined(syntaxes.map(_.text))}${if method then ": " else ""}${result.text}"

    case Application(left, elements, _) =>
      infixed match
        case infix: Infix => infix.text
        case _            => left.text+joined(elements.map(_.text), ", ", "[", "]")

    // A refinement's type members which are aliases, where an infix type alias in scope
    // (`imports.aliases`) refines them, are written with those aliases: `Play { type Form = Json }`
    // as `Play in Json`. A bounded member is kept as a `Declaration`, which is not what an alias
    // expands to, so it stays in the refinement. Members are taken in order, as the compiler
    // nests them, so `Play { type A = X; type B = Y }`, with an alias only for `B`, is
    // `Play { type A = X } by Y`, and with one only for `A`, `Play in X { type B = Y }`.
    case Structural(base, members, defs) =>
      def aliasable(name: Text, syntax: Syntax): Boolean =
        imports.aliases.contains(name) && (syntax match
          case Declaration(_, _, _) => false
          case _                    => true)

      val entries = members.to[List]

      if entries.exists(aliasable(_, _)) then
        // The members which stay are those of one refinement: a few, kept one at a time.
        import proscenium.dysasymptotics.linearEdit

        val written = entries.fold(base): (left, entry) =>
          val (name, syntax) = entry

          if aliasable(name, syntax) then Infix(left, imports.aliases(name), syntax)
          else left match
            case Structural(base, types, terms) =>
              Structural(base, types.define(name, syntax), terms)

            case other =>
              Structural(other, Ledger(name -> syntax), Ledger())

        val written2 =
          if defs.nil then written else written match
            case Structural(base, types, terms) => Structural(base, types, terms + defs)
            case other                          => Structural(other, Ledger(), defs)

        written2.text
      else
        val members2: List[Text] = members.remap: (name, syntax) =>
          s"type $name = ${syntax.text}"

        val defs2: List[Text] = defs.remap: (name, syntax) => s"def $name${syntax.text}"
        s"${base.text} { ${joined(members2 + defs2, "; ")} }"

    case Infix(left: Syntax, middle, right: Syntax) =>
      val left2 = if left.precedence < precedence then Sequence('(', List(left)) else left
      val right2 = if right.precedence < precedence then Sequence('(', List(right)) else right
      s"${left2.text} $middle ${right2.text}"

    case Named(isUsing, name, syntax) =>
      if isUsing then s"using $name: ${syntax.text}" else s"$name: ${syntax.text}"
