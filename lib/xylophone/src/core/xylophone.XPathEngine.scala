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
package xylophone

import scala.annotation.tailrec

import anticipation.*
import contingency.*
import denominative.{nil, size}
import gossamer.*
import vacuous.*

// Index paths are tree-depth-short, so the linear `last` and `lead` they need are
// acknowledged rather than avoided.
import proscenium.dysasymptotics.linearSize
import rudiments.*
import symbolism.*
import rudiments.sortingAlgorithms.timsort

private[xylophone] object XPathEngine:
  import XPath.{Axis, Error, Expression, Locus, NodeTest, Origin, Step, Value}
  import Error.Reason

  private case class Context
    ( locus: Locus, position: Int, size: Int, variables: Map[Text, Value], scope: Scope )

  def evaluate
    ( xml: Xml, expression: Expression, variables: Map[Text, Value], scope: Scope = Scope.xml )
    ( using Tactic[Error] )
  :   Value =

    evaluate(expression, Context(Locus.root(xml), 1, 1, variables, scope))

  // The resolved name of an element locus. An element resolves its own prefix through its
  // scope and declarations; one built in code under ancestors declaring namespaces only as
  // attributes resolves through them.
  private def qualifiedName(locus: Locus): Optional[Xml.Name] = locus.subject match
    case element: Xml.Element =>
      val (prefix, local) = Xml.Name.split(element.label)

      element.bindings.resolve(prefix).lay(Xml.Name(ancestralScope(locus).resolve(prefix), local)):
        uri => Xml.Name(uri, local)

    case _ =>
      Unset

  private def ancestralScope(locus: Locus): Scope =
    ancestorLoci(locus).reverse.fold(Scope.xml): (scope, ancestor) =>
      ancestor.subject match
        case element: Xml.Element => scope ++ element.bindings
        case _                    => scope

  // The namespace of an attribute locus: an unprefixed attribute is in none
  private def attributeNamespace(locus: Locus): Optional[Text] = locus.attributeName.let: key =>
    val (prefix, _) = Xml.Name.split(key)

    prefix.let: prefix =>
      locus.subject match
        case element: Xml.Element =>
          element.bindings.resolve(prefix).or(ancestralScope(locus).resolve(prefix))

        case _ =>
          Unset

  private def evaluate(expression: Expression, context: Context)(using Tactic[Error])
  :   Value =

    expression match
      case Expression.Or(left, right) =>
        Value.Truth(evaluate(left, context).truth || evaluate(right, context).truth)

      case Expression.And(left, right) =>
        Value.Truth(evaluate(left, context).truth && evaluate(right, context).truth)

      case Expression.Equal(left, right) =>
        Value.Truth(equalTest(evaluate(left, context), evaluate(right, context), true))

      case Expression.Unequal(left, right) =>
        Value.Truth(equalTest(evaluate(left, context), evaluate(right, context), false))

      case Expression.Less(left, right) =>
        Value.Truth(relationalTest(evaluate(left, context), evaluate(right, context), _ < _))

      case Expression.LessOrEqual(left, right) =>
        Value.Truth(relationalTest(evaluate(left, context), evaluate(right, context), _ <= _))

      case Expression.Greater(left, right) =>
        Value.Truth(relationalTest(evaluate(left, context), evaluate(right, context), _ > _))

      case Expression.GreaterOrEqual(left, right) =>
        Value.Truth(relationalTest(evaluate(left, context), evaluate(right, context), _ >= _))

      case Expression.Add(left, right) =>
        Value.Numeric(evaluate(left, context).number + evaluate(right, context).number)

      case Expression.Subtract(left, right) =>
        Value.Numeric(evaluate(left, context).number - evaluate(right, context).number)

      case Expression.Multiply(left, right) =>
        Value.Numeric(evaluate(left, context).number * evaluate(right, context).number)

      case Expression.Divide(left, right) =>
        Value.Numeric(evaluate(left, context).number / evaluate(right, context).number)

      case Expression.Modulo(left, right) =>
        Value.Numeric(evaluate(left, context).number % evaluate(right, context).number)

      case Expression.Negate(operand) =>
        Value.Numeric(-evaluate(operand, context).number)

      case Expression.Union(left, right) =>
        (evaluate(left, context), evaluate(right, context)) match
          case (Value.NodeSet(left), Value.NodeSet(right)) =>
            Value.NodeSet(sortDedup(left + right))

          case _ =>
            abort(Error(Reason.NotNodeSet))

      case Expression.Literal(text)  => Value.Textual(text)
      case Expression.Number(value)  => Value.Numeric(value)

      case Expression.Variable(prefix, name) =>
        val key = XPath.qualify(prefix, name)

        context.variables.at(key).lay(abort(Error(Reason.UnboundVariable(key))))(identity(_))

      case Expression.Call(prefix, name, arguments) =>
        prefix match
          case prefix: Text =>
            abort(Error(Reason.UnknownFunction(XPath.qualify(prefix, name))))

          case _ =>
            call(name, arguments.map(evaluate(_, context)), context)

      case Expression.Route(origin, steps) =>
        Value.NodeSet(route(origin, steps, context))

      case Expression.Substitution(_) =>
        abort(Error(Reason.Unresolved))

  // Comparison semantics (§3.4): node-sets compare existentially over their
  // members' string-values (or numbers, for relational operators); mixed
  // plain comparisons promote to boolean, then number, then string.
  private def equalTest(left: Value, right: Value, equal: Boolean): Boolean = (left, right) match
    case (Value.NodeSet(left), Value.NodeSet(right)) =>
      val rights = right.map(_.stringValue)

      left.exists: locus =>
        val value = locus.stringValue
        rights.exists: other => (value == other) == equal

    case (Value.NodeSet(loci), other) => nodeSetTest(loci, other, equal)
    case (other, Value.NodeSet(loci)) => nodeSetTest(loci, other, equal)

    case (left, right) => (left, right) match
      case (Value.Truth(_), _) | (_, Value.Truth(_))     => (left.truth == right.truth) == equal

      case (Value.Numeric(_), _) | (_, Value.Numeric(_)) =>
        left.number.coincides(right.number) == equal

      case _                                             => (left.text == right.text) == equal

  private def nodeSetTest(loci: List[Locus], other: Value, equal: Boolean): Boolean =
    other match
      case Value.Truth(value) => (!loci.nil == value) == equal

      case Value.Numeric(value) =>
        loci.exists: locus => XPath.parseNumber(locus.stringValue).coincides(value) == equal

      case Value.Textual(value) =>
        loci.exists: locus => (locus.stringValue == value) == equal

      case _ =>
        false

  private def relationalTest(left: Value, right: Value, test: (Double, Double) => Boolean)
  :   Boolean =

    def numberOf(locus: Locus): Double = XPath.parseNumber(locus.stringValue)

    (left, right) match
      case (Value.NodeSet(left), Value.NodeSet(right)) =>
        left.exists: a =>
          right.exists: b => test(numberOf(a), numberOf(b))

      case (Value.NodeSet(loci), other) =>
        val number = other.number
        loci.exists: locus => test(numberOf(locus), number)

      case (other, Value.NodeSet(loci)) =>
        val number = other.number
        loci.exists: locus => test(number, numberOf(locus))

      case (left, right) =>
        test(left.number, right.number)

  // Document order and identity, both from the index path: lexicographic
  // comparison, ancestors before descendants, and an element before its
  // attributes.
  private def attributeIndexOf(locus: Locus): Int = locus.attributeIndex match
    case index: Int => index
    case _          => -1

  private def compareLoci(a: Locus, b: Locus): Int =
    @tailrec
    def recur(left: List[Int], right: List[Int]): Int = (left, right) match
      case (x :: xs, y :: ys) => if x != y then x - y else recur(xs, ys)
      case (_ :: _, Nil)      => 1
      case (Nil, _ :: _)      => -1
      case _                  => attributeIndexOf(a) - attributeIndexOf(b)

    recur(a.path, b.path)

  // Document order is a total order on loci, so it is expressed as a `Comparable`
  // and the sort is the native one.
  private given locusOrder: Locus is Comparable =
    (left, right) => Comparison(compareLoci(left, right))

  private def sortDedup(loci: List[Locus]): List[Locus] =
    var previous: Optional[Locus] = Unset

    List.build[Locus]: buffer =>
      loci.sort.each: locus =>
        if previous.lay(true)(compareLoci(_, locus) != 0) then
          buffer.add(locus)
          previous = locus

  private def treeNode(node: Xml.Node): Boolean = node match
    case _: Xml.Header | _: Xml.Doctype => false
    case _                              => true

  private def appendIndex(path: List[Int], index: Int): List[Int] = path + List(index)

  private def childLoci(locus: Locus): List[Locus] =
    if attributeIndexOf(locus) >= 0 then Nil else locus.subject match
      case element: Xml.Element =>
        val children = element.children
        var i = 0

        List.build[Locus]: buffer =>
          while i < children.length do
            val child = children.readUnchecked(i)

            if treeNode(child) then
              buffer.add(Locus(locus.document, appendIndex(locus.path, i), child, Unset))

            i += 1

      case _: Xml.Node =>
        Nil

      case _ => locus.document match
        case fragment: Xml.Fragment =>
          fragment.nodes.zipWithIndex.collect:
            case (node, index) if treeNode(node) =>
              Locus(locus.document, appendIndex(locus.path, index), node, Unset)

          . to(List)

        case node: Xml.Node =>
          if treeNode(node)
          then List(Locus(locus.document, appendIndex(locus.path, 0), node, Unset))
          else Nil

  private def descendantLoci(locus: Locus): List[Locus] =
    childLoci(locus).flatMap: child => child :: descendantLoci(child)

  private def nodeAt(locus: Locus, index: Int): Xml.Node = locus.subject match
    case element: Xml.Element => element.children.readUnchecked(index)

    case _ => locus.document match
      case fragment: Xml.Fragment => fragment.nodes(index)
      case node: Xml.Node         => node

  private def resolve(document: Xml, path: List[Int]): Locus =
    path.fold(Locus.root(document)): (locus, index) =>
      Locus(document, appendIndex(locus.path, index), nodeAt(locus, index), Unset)

  private def parentLocus(locus: Locus): List[Locus] =
    if attributeIndexOf(locus) >= 0
    then List(Locus(locus.document, locus.path, locus.subject, Unset))
    else
      // a path is as short as the document is deep
      import proscenium.dysasymptotics.linearEdit
      locus.path.occupied.lay(Nil): path => List(resolve(locus.document, path.lead))

  // Nearest-first, as a reverse axis requires for proximity positions.
  private def ancestorLoci(locus: Locus): List[Locus] = parentLocus(locus) match
    case parent :: _ => parent :: ancestorLoci(parent)
    case _           => Nil

  private def siblingLoci(locus: Locus, following: Boolean): List[Locus] =
    if attributeIndexOf(locus) >= 0 then Nil else locus.path.last.lay(Nil): mine =>
      parentLocus(locus).head.lay(Nil): parent =>
        // Every child's path ends in its own index, so `last` is present; the
        // absent case cannot arise and excludes the candidate.
        val all = childLoci(parent)

        if following then all.filter(_.path.last.let(_ > mine).or(false))
        else all.filter(_.path.last.let(_ < mine).or(false)).reverse

  // A strict prefix: `prefix` matches a leading run of `path` and is shorter,
  // so a locus is never its own ancestor. Recursive rather than length-based,
  // since both are `List`s and neither length is needed in full.
  @tailrec
  private def isPrefix(prefix: List[Int], path: List[Int]): Boolean = (prefix, path) match
    case (Nil, _ :: _)      => true
    case (x :: xs, y :: ys) => x == y && isPrefix(xs, ys)
    case _                  => false

  private def followingLoci(locus: Locus): List[Locus] =
    val root = Locus.root(locus.document)

    descendantLoci(root).filter: candidate =>
      compareLoci(locus, candidate) < 0 && !isPrefix(locus.path, candidate.path)

  // Nearest-first (reverse document order), as a reverse axis requires.
  private def precedingLoci(locus: Locus): List[Locus] =
    val root = Locus.root(locus.document)

    descendantLoci(root).filter: candidate =>
      compareLoci(candidate, locus) < 0 && !isPrefix(candidate.path, locus.path)

    . reverse

  private def attributeLoci(locus: Locus): List[Locus] =
    if attributeIndexOf(locus) >= 0 then Nil else locus.subject match
      case element: Xml.Element =>
        var i = 0

        List.build[Locus]: buffer =>
          while i < element.attributes.size do
            buffer.add(Locus(locus.document, locus.path, element, i))
            i += 1

      case _ =>
        Nil

  private def axisLoci(axis: Axis, locus: Locus)(using Tactic[Error])
  :   List[Locus] =

    axis match
      case Axis.Child            => childLoci(locus)
      case Axis.Descendant       => descendantLoci(locus)
      case Axis.DescendantOrSelf => locus :: descendantLoci(locus)
      case Axis.Self             => List(locus)
      case Axis.Parent           => parentLocus(locus)
      case Axis.Ancestor         => ancestorLoci(locus)
      case Axis.AncestorOrSelf   => locus :: ancestorLoci(locus)
      case Axis.FollowingSibling => siblingLoci(locus, true)
      case Axis.PrecedingSibling => siblingLoci(locus, false)
      case Axis.Following        => followingLoci(locus)
      case Axis.Preceding        => precedingLoci(locus)
      case Axis.Attribute        => attributeLoci(locus)

      case Axis.Namespace =>
        abort(Error(Reason.Unsupported("the namespace axis")))

  // Node tests, with the principal node type of the axis (§2.3): a name or
  // wildcard on the attribute axis matches attributes; on every other axis,
  // elements. A prefixed name whose prefix the path's scope binds matches by
  // resolved name, whatever prefix the document uses; otherwise names match
  // the raw label, so `svg:rect` matches the literal label `svg:rect`.
  private def testLocus(test: NodeTest, axis: Axis, locus: Locus, scope: Scope): Boolean =
    val attributeAxis = axis == Axis.Attribute
    val isAttribute = attributeIndexOf(locus) >= 0

    test match
      case NodeTest.Name(prefix, local) =>
        val qname = XPath.qualify(prefix, local)
        val uri = prefix.let(scope.resolve(_))

        if attributeAxis then locus.attributeName match
          case name: Text =>
            uri.lay(name == qname): uri =>
              Xml.Name.split(name)(1) == local && attributeNamespace(locus) == uri

          case _ =>
            false
        else if isAttribute then false
        else locus.subject match
          case element: Xml.Element =>
            uri.lay(element.label == qname): uri => qualifiedName(locus) == Xml.Name(uri, local)

          case _ =>
            false

      case NodeTest.Wildcard =>
        if attributeAxis then isAttribute
        else
          !isAttribute && (locus.subject match
            case _: Xml.Element => true
            case _              => false)

      case NodeTest.PrefixWildcard(prefix) =>
        val start = t"$prefix:"

        if attributeAxis then locus.attributeName match
          case name: Text => name.starts(start)
          case _          => false
        else if isAttribute then false
        else locus.subject match
          case element: Xml.Element => element.label.starts(start)
          case _                    => false

      case NodeTest.Node =>
        true

      case NodeTest.Textual =>
        !isAttribute && (locus.subject match
          case _: Xml.Text | _: Xml.Cdata => true
          case _                          => false)

      case NodeTest.Comment =>
        !isAttribute && (locus.subject match
          case _: Xml.Comment => true
          case _              => false)

      case NodeTest.Instruction(target) =>
        !isAttribute && (locus.subject match
          case Xml.ProcessingInstruction(target0, _) => target match
            case target: Text => target0 == target
            case _            => true

          case _ =>
            false)

  // Predicates evaluate over the candidate list in axis order, so that
  // `position()` is the proximity position (§2.4): a numeric result keeps
  // the candidate at that position; anything else coerces to boolean.
  private def filterPredicates
    ( candidates: List[Locus],
      predicates: List[Expression],
      context:    Context )
    ( using Tactic[Error] )
  :   List[Locus] =

    predicates.fold(candidates): (current, predicate) =>
      // `last()` reports the candidate count, so the size is needed in full.
      val size = current.size

      current.indexed.filter: (locus, ordinal) =>
        val inner = Context(locus, ordinal.n1, size, context.variables, context.scope)

        evaluate(predicate, inner) match
          case Value.Numeric(value) => value.coincides(ordinal.n1)
          case value                => value.truth

      . map(_(0))

  private def evaluateStep(step: Step, inputs: List[Locus], context: Context)
    ( using Tactic[Error] )
  :   List[Locus] =

    val collected = inputs.flatMap: input =>
      val candidates =
        axisLoci(step.axis, input).filter(testLocus(step.test, step.axis, _, context.scope))

      filterPredicates(candidates, step.predicates, context)

    sortDedup(collected)

  private def route(origin: Origin, steps: List[Step], context: Context)
    ( using Tactic[Error] )
  :   List[Locus] =

    val start: List[Locus] = origin match
      case Origin.Root => List(Locus.root(context.locus.document))
      case Origin.Here => List(context.locus)

      case Origin.Filter(expression, predicates) =>
        evaluate(expression, context) match
          case Value.NodeSet(loci) =>
            filterPredicates(sortDedup(loci), predicates, context)

          case _ =>
            abort(Error(Reason.NotNodeSet))

    steps.fold(start): (loci, step) => evaluateStep(step, loci, context)

  // The name of a node, as `name()` reports it: an element's label, an
  // attribute's key, a processing instruction's target; empty otherwise.
  private def nodeNameOf(locus: Locus): Text = locus.attributeName match
    case name: Text => name

    case _ => locus.subject match
      case element: Xml.Element                 => element.label
      case Xml.ProcessingInstruction(target, _) => target
      case _                                    => ""

  // The rounding used by `round()` and `substring()` (§4.2, §4.4):
  // floor(x + 0.5), with NaN and the infinities passing through.
  private def xpathRound(value: Double): Double =
    if value.nan || java.lang.Double.isInfinite(value) then value else Math.floor(value + 0.5)

  // The core function library (§4). Zero-argument forms of `string`,
  // `number`, `string-length`, `normalize-space`, `name` and friends default
  // to the context node.
  private def call(name: Text, arguments: List[Value], context: Context)
    ( using Tactic[Error] )
  :   Value =

    def misapplied: Nothing = abort(Error(Reason.BadArity(name)))

    // Each function takes its arguments by a pattern of the arity it requires, so none is
    // read by position.
    def none(): Unit = if !arguments.nil then misapplied

    def one: Value = arguments match
      case value :: Nil => value
      case _            => misapplied

    def two: (Value, Value) = arguments match
      case first :: second :: Nil => (first, second)
      case _                      => misapplied

    def nodeSetArgument(value: Value): List[Locus] = value match
      case Value.NodeSet(loci) => sortDedup(loci)
      case _                   => abort(Error(Reason.NotNodeSet))

    // The one argument of a function which takes the context node when it is given none.
    def defaulted: Value = arguments match
      case Nil          => Value.NodeSet(List(context.locus))
      case value :: Nil => value
      case _            => misapplied

    name match
      case "last" =>
        none()
        Value.Numeric(context.size)

      case "position" =>
        none()
        Value.Numeric(context.position)

      case "count" =>
        Value.Numeric(nodeSetArgument(one).size)

      case "id" =>
        abort(Error(Reason.Unsupported("the id() function")))

      case "local-name" | "name" | "namespace-uri" =>
        val loci = nodeSetArgument(defaulted)

        if name == "namespace-uri" then
          val uri = loci.head.let: locus =>
            if attributeIndexOf(locus) >= 0 then attributeNamespace(locus)
            else qualifiedName(locus).let(_.namespace)

          Value.Textual(uri.or(""))
        else
          val qualified = loci.head.let(nodeNameOf(_)).or("")

          if name == "name" then Value.Textual(qualified)
          else Value.Textual(Xml.Name.split(qualified)(1))

      case "string" =>
        Value.Textual(defaulted.text)

      case "concat" =>
        arguments match
          case _ :: _ :: _ =>
            val builder = TextBuilder()
            arguments.each: argument => builder.append(argument.text)
            Value.Textual(builder())

          case _ =>
            misapplied

      case "starts-with" =>
        val (whole, prefix) = two
        Value.Truth(whole.text.starts(prefix.text))

      case "contains" =>
        val (whole, part) = two
        Value.Truth(whole.text.contains(part.text))

      case "substring-before" =>
        val (subject, mark) = two
        val whole = subject.text
        val index = Primitive.indexOf(whole, mark.text)
        Value.Textual(if index < 0 then "" else Primitive.substring(whole, 0, index))

      case "substring-after" =>
        val (subject, mark) = two
        val whole = subject.text
        val part = mark.text
        val index = Primitive.indexOf(whole, part)
        Value.Textual(if index < 0 then "" else Primitive.substring(whole, index + part.length))

      case "substring" =>
        val (subject, from, extent) = arguments match
          case subject :: from :: Nil           => (subject, from, Unset)
          case subject :: from :: extent :: Nil => (subject, from, extent)
          case _                                => misapplied

        val whole = subject.text
        val start = xpathRound(from.number)

        val limit =
          extent.lay(Double.PositiveInfinity): extent => start + xpathRound(extent.number)

        val builder = TextBuilder()
        var position = 1

        while position <= whole.length do
          if position >= start && position < limit
          then builder.append(Primitive.charAt(whole, position - 1))

          position += 1

        Value.Textual(builder())

      case "string-length" =>
        Value.Numeric(defaulted.text.length)

      case "normalize-space" =>
        val whole = defaulted.text
        val builder = TextBuilder()
        var pending = false
        var index = 0

        while index < whole.length do
          val char = Primitive.charAt(whole, index)

          if char == ' ' || char == '\t' || char == '\r' || char == '\n' then
            if builder.length > 0 then pending = true
          else
            if pending then builder.append(' ')
            pending = false
            builder.append(char)

          index += 1

        Value.Textual(builder())

      case "translate" =>
        val (whole, from, to) = arguments match
          case subject :: from :: to :: Nil => (subject.text, from.text, to.text)
          case _                            => misapplied

        val builder = TextBuilder()
        var index = 0

        while index < whole.length do
          val char = Primitive.charAt(whole, index)
          val mapping = Primitive.indexOf(from, char)

          if mapping < 0 then builder.append(char)
          else if mapping < to.length then builder.append(Primitive.charAt(to, mapping))

          index += 1

        Value.Textual(builder())

      case "boolean" =>
        Value.Truth(one.truth)

      case "not" =>
        Value.Truth(!one.truth)

      case "true" =>
        none()
        Value.Truth(true)

      case "false" =>
        none()
        Value.Truth(false)

      case "lang" =>
        val wanted = one.text.lower

        val declared = (context.locus :: ancestorLoci(context.locus)).flatMap: locus =>
          locus.subject match
            case element: Xml.Element if attributeIndexOf(locus) < 0 =>
              element.attributes.fetch("xml:lang") match
                case value: Text => List(value.lower)
                case _           => Nil

            case _ =>
              Nil

        Value.Truth:
          declared.head.let: language => language == wanted || language.starts(t"$wanted-")
          . or(false)

      case "number" =>
        Value.Numeric(defaulted.number)

      case "sum" =>
        var total = 0.0

        nodeSetArgument(one).foreach: locus => total += XPath.parseNumber(locus.stringValue)

        Value.Numeric(total)

      case "floor" =>
        Value.Numeric(Math.floor(one.number))

      case "ceiling" =>
        Value.Numeric(Math.ceil(one.number))

      case "round" =>
        Value.Numeric(xpathRound(one.number))

      case _ =>
        abort(Error(Reason.UnknownFunction(name)))
