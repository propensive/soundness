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
┃    Soundness, version 0.63.0.                                                                    ┃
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

import scala.caps
import scala.collection.immutable as sci
import scala.quoted.*

object Switchable:
  // The constant a pattern is, if it is one: a literal, or a reference to a value whose type
  // is a literal's.
  def literal(using Quotes)(pattern: quotes.reflect.Tree): Option[Any] =
    import quotes.reflect.*

    pattern match
      case Literal(constant) => Some(constant.value)

      case term: Term => term.tpe.widenTermRefByName.dealias match
        case ConstantType(constant) => Some(constant.value)
        case _                      => None

      case _ => None

  // A whole number, whichever of the integral types the pattern was written as.
  private def integral(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] =
    literal(pattern) match
      case Some(value: Int)   => Some(value.toLong)
      case Some(value: Long)  => Some(value)
      case Some(value: Short) => Some(value.toLong)
      case Some(value: Byte)  => Some(value.toLong)
      case Some(value: Char)  => Some(value.toLong)
      case _                  => None

  object Ints extends Switchable:
    type Self = Int
    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] = integral(pattern)
    def word(value: Expr[Int])(using Quotes): Expr[Long] = '{$value.toLong}

  object Longs extends Switchable:
    type Self = Long
    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] = integral(pattern)
    def word(value: Expr[Long])(using Quotes): Expr[Long] = value

  object Shorts extends Switchable:
    type Self = Short
    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] = integral(pattern)
    def word(value: Expr[Short])(using Quotes): Expr[Long] = '{$value.toLong}

  object Bytes extends Switchable:
    type Self = Byte
    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] = integral(pattern)
    def word(value: Expr[Byte])(using Quotes): Expr[Long] = '{$value.toLong}

  object Chars extends Switchable:
    type Self = Char
    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] = integral(pattern)
    def word(value: Expr[Char])(using Quotes): Expr[Long] = '{$value.toLong}

  object Booleans extends Switchable:
    type Self = Boolean

    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] =
      literal(pattern) match
        case Some(value: Boolean) => Some(if value then 1L else 0L)
        case _                    => None

    def word(value: Expr[Boolean])(using Quotes): Expr[Long] = '{if $value then 1L else 0L}

  // By the digest its `Discernible` instance gives, which is its hash code: the language
  // specifies that, so the one computed here, while the macro expands, is the one the running
  // program computes. Two strings can share one, and then their cases are reached together
  // and told apart by matching.
  object Strings extends Switchable:
    type Self = String

    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] =
      literal(pattern) match
        case Some(value: String) => Some(Discernible.Strings.digest(value))
        case _                   => None

    def word(value: Expr[String])(using Quotes): Expr[Long] =
      '{Discernible.Strings.digest($value)}

    override def cost: Int = 4

  // A case of an enumeration, by its ordinal: the cases are the enumeration's children, in
  // the order they are declared.
  object Enumerations extends Switchable:
    type Self = scala.reflect.Enum

    def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long] =
      import quotes.reflect.*

      pattern match
        case term: Term if term.symbol.flags.is(Flags.Enum) && term.symbol.flags.is(Flags.Case) =>
          val ordinal = term.symbol.owner.companionClass.children.indexOf(term.symbol)
          if ordinal < 0 then None else Some(ordinal.toLong)

        case _ =>
          None

    def word(value: Expr[scala.reflect.Enum])(using Quotes): Expr[Long] =
      '{$value.ordinal.toLong}

  given int: (Int is Switchable) = Ints
  given long: (Long is Switchable) = Longs
  given short: (Short is Switchable) = Shorts
  given byte: (Byte is Switchable) = Bytes
  given char: (Char is Switchable) = Chars
  given boolean: (Boolean is Switchable) = Booleans
  given string: (String is Switchable) = Strings

  given enumeration: [enumeration <: scala.reflect.Enum] => (enumeration is Switchable) =
    scala.Universal.cast[enumeration is Switchable](Enumerations)

  // `switch`: a `match` whose cases are reached in one jump. Every case must fix a constant at
  // some position of the value that every other case fixes too — a literal, an enumeration's
  // case, or whatever a `Switchable` instance reads as one. The words of those positions are
  // hashed by a `PerfectHash` found for exactly these cases, the hash selects the one case a
  // value could match, and that case is then matched as it was written, which confirms the
  // constants, tests whatever else it tests, and binds its names.
  //
  // A position which is `_` or a name in any case is left out of the hash for every case, and
  // is tested only once a case has been reached. The last case may match everything, and is
  // then where a value goes which reaches no case, or fails the one it reaches.
  //
  // What cannot be switched is an error, and not a slower `match`: a `switch` which compiles is
  // a jump.

  // What the tests of a `match` must cost before a hash is cheaper than making them: the
  // most different constants any one position has, times what a test of that position costs.
  // Below it the cases are matched in turn, as they are written. Measured: thirty-two pairs of
  // integers are matched as quickly as they are switched, and sixteen in half the time; pairs
  // of texts are switched sooner, since a text costs more to compare.
  inline val Worth = 32

  def expand[value: Type, result: Type]
    ( subject: Expr[value], cases: Expr[PartialFunction[value, result]] )
    ( using Quotes )
  :   Expr[result] =

    new Expansion[quotes.type, value, result](using quotes, Type.of[value], Type.of[result])
    . expand(subject, cases, Worth)

  // The same, whatever the tests would cost: for seeing the hash of a few cases.
  def always[value: Type, result: Type]
    ( subject: Expr[value], cases: Expr[PartialFunction[value, result]] )
    ( using Quotes )
  :   Expr[result] =

    new Expansion[quotes.type, value, result](using quotes, Type.of[value], Type.of[result])
    . expand(subject, cases, 0)

  private final class Expansion[context <: Quotes & scala.Singleton, value, result]
    ( using val quotes: context, subjectType: Type[value], resultType: Type[result] ):

    import quotes.reflect.*

    // One position of the value which a pattern fixes: the fields which lead to it, its
    // type, and the instance which reads it.
    final class Column(val path: sci.List[Symbol], val tpe: TypeRepr, val instance: Switchable)

    // The positions one alternative of a pattern fixes, each with the word it fixes it to.
    type Fixed = sci.Map[sci.List[Int], Long]

    // What has been learnt while the patterns are read, held in references because a
    // class of the macro's is not one whose fields may vary.
    private val found =
      new java.util.concurrent.atomic.AtomicReference[sci.Map[sci.List[Int], Column]](sci.Map.empty)

    private val known =
      new java.util.concurrent.atomic.AtomicReference[sci.List[(TypeRepr, Switchable)]](sci.Nil)

    private def columns: sci.Map[sci.List[Int], Column] = found.get().nn
    private def instances: sci.List[(TypeRepr, Switchable)] = known.get().nn

    private def refuse(tree: Tree, reason: String): Nothing =
      report.errorAndAbort(s"this case cannot be switched: $reason; use `match` instead", tree.pos)

    // The name the JVM knows a class or an object's class by.
    private def binaryName(symbol: Symbol): String =
      val owner = symbol.owner

      if owner.flags.is(Flags.Package)
      then if owner.fullName == "<root>" then symbol.name else s"${owner.fullName}.${symbol.name}"
      else
        val prefix = binaryName(owner)
        if Primitive.endsWith(prefix, "$") then prefix + symbol.name else s"$prefix$$${symbol.name}"

    // The value a static reference has, in this compiler: an object, or a member of one.
    private def loaded(symbol: Symbol): AnyRef =
      val loader = classOf[Switchable].getClassLoader

      if symbol.flags.is(Flags.Module) then
        val name = binaryName(symbol.moduleClass)
        Class.forName(name, true, loader).nn.getField("MODULE$").nn.get(null).nn
      else
        val owner = loaded(symbol.owner.companionModule)
        scala.Universal.getClass(owner).getMethod(symbol.name).nn.invoke(owner).nn

    private def reference(term: Term): Symbol = term match
      case Inlined(_, sci.Nil, inner) => reference(inner)
      case Typed(inner, _)            => reference(inner)
      case TypeApply(inner, _)        => reference(inner)
      case Apply(inner, sci.Nil)      => reference(inner)
      case Block(sci.Nil, inner)      => reference(inner)
      case other                      => other.symbol

    // The instance for a type, found as a given and then loaded to be run here.
    private def switchable(tpe: TypeRepr, tree: Tree): Switchable =
      instances.find(_(0) =:= tpe) match
        case Some(entry) => entry(1)

        case None =>
          val instance = tpe.asType match
            case '[self] => Expr.summon[self is Switchable] match
              case None =>
                refuse(tree, s"${tpe.show} is not Switchable, and this is not a wildcard")

              case Some(found) =>
                try scala.Universal.cast[Switchable](loaded(reference(found.asTerm)))
                catch case error: Exception =>
                  val advice = "it must be an object, or a member of one, compiled already"
                  refuse(tree, s"the Switchable instance for ${tpe.show} could not be run; $advice")

          known.set((tpe, instance) :: instances)
          instance

    // Whether `function` is the `unapply` the compiler writes for a case class, and so takes
    // a value apart into its fields without running anything.
    private def structural(function: Term, tpe: TypeRepr): Option[Symbol] =
      val symbol = function.symbol
      val product = symbol.owner.companionClass

      val synthetic =
        symbol.name == "unapply" && symbol.flags.is(Flags.Synthetic) && product.exists &&
          product.flags.is(Flags.Case)

      if synthetic && tpe.derivesFrom(product) then Some(product) else None

    // Every way a pattern can be satisfied, as the positions each fixes. A pattern with no
    // alternatives has one way.
    private def fixed(pattern: Tree, tpe: TypeRepr, path: sci.List[Int], fields: sci.List[Symbol])
    :   sci.List[Fixed] =

      pattern match
        case Wildcard() =>
          sci.List(sci.Map.empty)

        case Bind(_, inner) =>
          fixed(inner, tpe, path, fields)

        case Alternatives(patterns) =>
          patterns.flatMap(fixed(_, tpe, path, fields))

        case TypedOrTest(inner, tpt) =>
          if tpe <:< tpt.tpe then fixed(inner, tpe, path, fields)
          else refuse(pattern, s"it tests whether a ${tpe.show} is a ${tpt.tpe.show}")

        case Typed(inner: Tree, tpt) =>
          if tpe <:< tpt.tpe then fixed(inner, tpe, path, fields)
          else refuse(pattern, s"it tests whether a ${tpe.show} is a ${tpt.tpe.show}")

        case Unapply(function, sci.Nil, patterns)
          if structural(function, tpe).isDefined =>

          val product = structural(function, tpe).get
          val parts = product.caseFields

          if parts.length != patterns.length then refuse(pattern, "its fields cannot be read")

          var ways: sci.List[Fixed] = sci.List(sci.Map.empty)
          var index = 0

          parts.zip(patterns).foreach: (field, inner) =>
            val part = tpe.memberType(field).widenByName.widen
            val within = fixed(inner, part, path :+ index, fields :+ field)
            ways = ways.flatMap: way => within.map(way ++ _)
            index += 1

          ways

        case _ =>
          val plain = tpe.widen
          val instance = switchable(plain, pattern)

          instance.constant(pattern) match
            case Some(word) =>
              if !columns.contains(path) then
                found.set(columns.updated(path, Column(fields, plain, instance)))

              sci.List(sci.Map(path -> word))

            case None =>
              refuse(pattern, s"it is not a constant ${plain.show}")

    // The cases of the partial function, as they were written.
    private def clauses(term: Term): sci.List[CaseDef] = term match
      case Inlined(_, _, inner)                                        => clauses(inner)
      case Typed(inner, _)                                             => clauses(inner)
      case Block(sci.List(DefDef(_, _, _, Some(body))), Closure(_, _)) => clauses(body)
      case Block(sci.Nil, inner)                                       => clauses(inner)
      case Match(_, cases)                                             => cases

      case other =>
        report.errorAndAbort("the cases of a switch must be written out where it is called")

    def expand
      ( subject: Expr[value], cases: Expr[PartialFunction[value, result]], worth: Int )
    :   Expr[result] =

      val written = clauses(cases.asTerm)
      val root = TypeRepr.of[value]

      val read: sci.List[sci.List[Fixed]] =
        written.map: clause => fixed(clause.pattern, root, sci.Nil, sci.Nil)

      // A case which fixes nothing matches every value: `_`, a name, or a case class of
      // nothing but those. The last case alone may be one, and only without a guard.
      def open(ways: sci.List[Fixed]): Boolean = ways.exists(_.isEmpty)

      val general = written.lastOption.filter: last => open(read.last) && last.guard.isEmpty

      val switched = if general.isDefined then written.init else written
      val ways: sci.List[sci.List[Fixed]] = if general.isDefined then read.init else read

      if switched.isEmpty then
        report.errorAndAbort("a switch needs a case which matches a constant; use `match` instead")

      switched.zip(ways).foreach: (clause, ways) =>
        if open(ways) then
          val reason =
            if clause.guard.isEmpty then "it fixes no constant, and is not the last case"
            else "it fixes no constant, and has a guard"

          refuse(clause.pattern, reason)

      // The positions every way of every case fixes: only these can be hashed.
      val shared = ways.flatten.map(_.keySet).reduce(_.intersect(_))
      val paths = columns.keys.filter(shared.contains).toList.sortBy(_.mkString(","))

      if paths.isEmpty then
        report.errorAndAbort
          ( "these cases cannot be switched: no position is a constant in every one of them; use " +
            "`match` instead" )

      val width = paths.length

      // Each case's keys, and every distinct key in the order it is first seen.
      var keys: sci.List[sci.List[Long]] = sci.Nil

      val keyed: sci.List[sci.List[Int]] = ways.map: alternatives =>
        alternatives.map: way =>
          val key = paths.map(way(_))
          val index = keys.indexOf(key)
          if index >= 0 then index else { keys = keys :+ key; keys.length - 1 }

        . distinct

      // What matching the cases in turn would cost, at the position which costs most.
      val saved: Int =
        paths.zipWithIndex.map: (path, index) =>
          keys.map(_(index)).distinct.length*columns(path).instance.cost

        . max

      ' {
          val scrutinee: value = $subject

          $ {
              val reference = 'scrutinee.asTerm

              if saved < worth then
                Match(reference, written).changeOwner(Symbol.spliceOwner).asExprOf[result]
              else
                val words: scala.Array[Long]^ = new scala.Array[Long](keys.length*width)
                var position = 0

                keys.foreach: key =>
                  key.foreach: word =>
                    words(position) = word
                    position += 1

                // A program without a table is sought first, in a table of up to four times
                // as many slots as there are keys: a slot is one entry of the jump table, and
                // costs less than the reading of a displacement. Failing that, a program
                // which reads a table, which is spliced as a text.
                val direct = PerfectHash.search(words, width, tabled = false)

                val hash =
                  if direct != null then direct else
                    val displaced = PerfectHash.search(words, width)
                    if displaced == null || displaced.tableText == null then null else displaced

                if hash == null then
                  report.errorAndAbort
                    ( "these cases cannot be switched: no perfect hash of them was found; use " +
                      "`match` instead" )
                else
                  dispatch(hash, words, width, paths, keyed, switched, general, reference)
            }
        }

    // The switch itself: the words of the hashed positions, the hash of them, and a case
    // for every slot, which matches the cases whose keys have that slot.
    private def dispatch
      ( hash:      PerfectHash,
        words:     scala.Array[Long]^{scala.caps.any.rd},
        width:     Int,
        paths:     sci.List[sci.List[Int]],
        keyed:     sci.List[sci.List[Int]],
        switched:  sci.List[CaseDef],
        general:   Option[CaseDef],
        reference: Term )
      ( using Quotes )
    :   Expr[result] =

      // The slots each case can be reached through, and the groups of slots which share a
      // case: a case with alternatives is written once, so its slots are one jump's target.
      val slots: sci.List[sci.List[Int]] = keyed.map(_.map { key => hash.slot(words, key*width) })

      val single: sci.Map[Int, Int] =
        sci.Map.from((0 until hash.capacity).map { slot => slot -> slot })

      val group: sci.Map[Int, Int] = slots.foldLeft(single): (group, reached) =>
        val joined = reached.map(group).toSet
        val least = joined.min
        group.map: (slot, root) => slot -> (if joined.contains(root) then least else root)

      def find(slot: Int): Int = group(slot)

      val taken: sci.Set[Int] = slots.flatten.toSet

      def run(rest: Option[Expr[result]]): Expr[result] =
        def miss: Term = rest match
          case Some(call) => call.asTerm
          case None       => '{throw new scala.MatchError(${reference.asExpr})}.asTerm

        // Only the words the program reads are computed.
        val read: sci.Set[Int] = sci.Set.from:
          sci.List.from(List.iterator(hash.steps)).collect:
            case PerfectHash.Step.Load(word) => word
            case PerfectHash.Step.Xor(word)  => word
            case PerfectHash.Step.Add(word)  => word

        val inputs: sci.List[Expr[Long]] = paths.zipWithIndex.map: (path, index) =>
          if !read.contains(index) then '{0L} else
            val column = columns(path)
            val part = column.path.foldLeft(reference)(_.select(_))
            column.instance.word(scala.Universal.cast[Expr[column.instance.Self]](part.asExpr))

        def branches(using Quotes): sci.List[CaseDef] =
          val roots = taken.map(find).toList.sorted

          val reached = roots.map: root =>
            val members = (0 until hash.capacity).filter(find(_) == root).toList

            val clauses = switched.zip(slots).collect:
              case (clause, reached) if reached.exists(find(_) == root) => clause

            val fallback = CaseDef(Wildcard(), None, miss)
            val body = Match(reference, clauses :+ fallback)
            CaseDef(labels(members.filter(taken.contains)), None, body)

          val empty = (0 until hash.capacity).filterNot(taken.contains).toList

          val unused =
            if empty.isEmpty then sci.Nil else sci.List(CaseDef(labels(empty), None, miss))

          reached ::: unused ::: sci.List(CaseDef(Wildcard(), None, miss))

        val text: String = hash.tableText.nn

        val computed = hash.quotedBy(List.of(inputs)): index =>
          '{Primitive.charAt(${Expr(text)}, $index).toInt}

        ' {
            val slot: Int = $computed
            ${Match('slot.asTerm, branches).changeOwner(Symbol.spliceOwner).asExprOf[result]}
          }

      general match
        case None =>
          run(None)

        case Some(clause) =>
          ' {
              def rest(): result =
                $ {
                    Match(reference, sci.List(clause)).changeOwner(Symbol.spliceOwner)
                    . asExprOf[result]
                  }

              ${run(Some('{rest()}))}
            }

    private def labels(slots: sci.List[Int]): Tree = slots match
      case sci.List(slot) => Literal(IntConstant(slot))
      case several        => Alternatives(several.map { slot => Literal(IntConstant(slot)) })

// How a `switch` reads one position of its patterns, for a type whose values can be told apart
// by a word: an instance says which word a pattern stands for, while the macro expands, and
// gives the code which reads the same word from a running value. The macro hashes the words
// of every case together, and so reaches the one case a value could match in a single jump.
//
// An instance is *run by the compiler*: `switch` finds it as a given, and then loads it from
// the classpath to ask it about each pattern. It must therefore be an object, or a member of
// one, compiled before the code which switches on its type — as a macro must be.
//
// The two methods must agree: for a value which matches a pattern, `word` must compute what
// `constant` gave for that pattern. A disagreement cannot choose a wrong case, since every
// case is still matched in full once it has been reached, but it does make a case
// unreachable.
trait Switchable extends caps.Pure:
  type Self

  // The word of the one value `pattern` matches, or `None` if it is not a pattern this
  // instance can read as a constant.
  def constant(using Quotes)(pattern: quotes.reflect.Tree): Option[Long]

  // The word of a running value.
  def word(value: Expr[Self])(using Quotes): Expr[Long]

  // What it costs a `match` to test a value against one constant, where comparing two
  // integers costs one: a `switch` is a jump only when the tests it saves would cost more.
  def cost: Int = 1
