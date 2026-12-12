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
package phalanx

import scala.quoted.{Expr, Quotes}

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import zephyrine.*

// The reader of a loop, and the generator of its sequential kernel.
//
// A nest of binders arrives as nested markers, `internal.bound`, each holding a collection,
// its instance and a lambda of one lane. `Reader` turns the innermost lambda into
// a `Plan`: the values stored, the reductions accumulated, and the loop-invariant operands,
// which are evaluated once, before the loop. Everything a lambda may say is one of the shapes
// matched here, and anything else is refused where it stands.
//
// A plan is then written out twice: by `Vectors`, as a loop of Vector API instructions over as
// many whole vectors as the collections hold, and here, as a loop of one element at a time,
// which finishes what the vector loop leaves and is the whole loop where there is none. Both
// are made from the same plan, so they cannot disagree about what the lambda means.
object protointernal:
  // What the elements of a loop's lanes are. Every lane of one loop is of the same kind.
  enum Kind:
    case Bytes, Shorts, Ints, Longs, Floats, Doubles

  // The operations of two elements. The lesser and greater are of the order of the loop's
  // elements, which is that of unsigned numbers for the `Unsigned` cases; the saturating sums
  // and differences stop at the ends of the signed or unsigned range of the element's width.
  enum Operator:
    case Add, Subtract, Multiply, Divide, And, Or, Xor
    case Least, Greatest, UnsignedLeast, UnsignedGreatest
    case SaturatingAdd, SaturatingSubtract, UnsignedSaturatingAdd, UnsignedSaturatingSubtract

  // How two elements are compared. The last four are the order of elements which are
  // unsigned: that of the numbers their bits are when no bit is a sign.
  enum Comparison:
    case Equal, Unequal, Less, LessOrEqual, Greater, GreaterOrEqual
    case Lower, LowerOrEqual, Higher, HigherOrEqual

  // Which of a loop's two kernels its backend has generated: the vector one alone, the
  // sequential one alone, or both, for the loop to choose between when it runs.
  enum Dispatch:
    case Vector, Sequential, Adaptive

  // A value in every lane: an element loaded from the collection of that number, an operand
  // evaluated before the loop, or what an instruction makes of others.
  enum Value:
    case Element(lane: Int)
    case Constant(index: Int)

    // What a kernel has at each position beside the elements it loads there: the `Extra` of
    // that number, which is one more lane. The extras come after the elements, the last
    // first, so that each is found from the end, however many collections the loop has.
    case Extra(slot: Int)
    case Binary(operator: Operator, left: Value, right: Value)
    case Negation(value: Value)
    case Complement(value: Value)

    // The size of each element: itself, or its negation if it is negative.
    case Absolute(value: Value)
    case Blend(condition: Condition, affirmative: Value, negative: Value)

    // The bits of each element moved up or down by a number of places which is written in
    // the loop.
    case Shifted(shift: Shift, value: Value, places: Int)

    // A lane of which only the elements which satisfy a condition are there. It is only ever
    // the whole of what is reduced, swept or stored.
    case Filtered(value: Value, condition: Condition)

  enum Extra:
    // The position of each element, counted from where the loop began, as a value of the
    // lanes' type.
    case Position

    // A neighbor: the element of a collection which is some distance from the one at the
    // loop's position, and nought where that is outside the loop. It is read through the
    // lane of that number, `shift` ahead of the position, which is behind it if negative.
    // The distance is an expression of the lambda's until the loop evaluates it, once, and
    // a value after.
    case Neighbor(lane: Int, shift: Expr[Int])

    // One of each group of a collection's elements: the element of the lane of that number
    // which is `start` from the first of the group the loop is at. The collection is taken a
    // group at a time, of as many elements as its binder's `stride`, and so is loaded as far
    // along as that many times the loop's position.
    case Phase(lane: Int, start: Int)

    // The element of another kind which the bytes of each group are: the bytes of the lane
    // of that number, as many as an element of `kind` has, taken as one, the least
    // significant first unless `big`. It is of a kind of its own, and so is converted to the
    // one the loop works in as an element of a collection of that kind would be.
    case Packed(lane: Int, kind: Kind, unsigned: Boolean, big: Boolean)

    // What a table has for each element: the entry which the low bits of a value number, as
    // many as the table has, of the table of that number. Unlike the two above, it is made
    // from another value, so it is worked out once the lanes it is made from are there, and
    // takes its place then.
    case Lookup(table: Int, index: Value)

    // A value which the lambda names with a `val`, worked out once at each position, as the
    // two above are, and then read wherever the name is. Without it, a value used twice would
    // be written out twice, and a chain of them, each used twice by the next, as the mixing
    // of a hash is, would double in size at every step.
    case Local(value: Value)

    // The total of a value so far: of its elements up to and including the one at the loop's
    // position. What it has come to is kept from each element to the next, in a variable of
    // its own after those of the loop's reductions.
    case Running(value: Value)

  // A table which a loop looks elements up in: sixteen entries, lent to the loop as an array
  // which is long enough to be loaded as a vector of any width.
  // A table of `2^bits` entries, numbered by the low `bits` bits of an element.
  case class Table
    ( collection: Term,
      bits:       Int                 = 4,
      array:      Optional[Term]      = Unset,
      offset:     Optional[Expr[Int]] = Unset )

  // Which way an element's bits are moved: up; down, with the sign bit kept in the places
  // left empty; or down, with noughts there; or round, up or down, with the bits moved out of
  // one end coming back in at the other.
  enum Shift:
    case Left, Right, Logical, RotateLeft, RotateRight

  enum Condition:
    case Compare(comparison: Comparison, left: Value, right: Value)
    case Conjunction(left: Condition, right: Condition)
    case Disjunction(left: Condition, right: Condition)
    case Inversion(condition: Condition)

  enum Reduction:
    case Sum(value: Value)

    // The `&`, `|` or `^` of every element, which is all the operator can be.
    case Combined(operator: Operator, value: Value)
    case Minimum(value: Value)
    case Maximum(value: Value)
    case Count(condition: Condition)
    case Exists(condition: Condition)
    case Forall(condition: Condition)
    case First(condition: Condition)
    case Last(condition: Condition)

  // A store into a lane's collection, of a value, perhaps only where a condition holds. A
  // `packed` store is of a filtered lane which is swept: its elements go next to one
  // another, each at the place given by the count of those before it, which is the
  // reduction of that number.
  // A store into a collection which is taken a group at a time is of one of each group: the
  // element which is `phase` from the first of it.
  case class Store
    ( lane:      Int,
      value:     Value,
      condition: Optional[Condition],
      packed:    Optional[Int] = Unset,
      phase:     Optional[Int] = Unset,

      // A store of the bytes of an element of another kind, in the place of each group: the
      // kind, and whether its most significant byte is first.
      packing:   Optional[(Kind, Boolean)] = Unset )

  // The positions of the elements which satisfy a condition, which a loop gives as an array
  // of their own. Each is written into `target` at the place given by the count of those
  // before it, which is the reduction of the number `slot`. The loop is run twice: once to
  // count them, so that the array can be made as long as it must be, when there is no target
  // yet; and once to write them.
  case class Locating
    ( condition: Condition,
      slot:      Int                                      = 0,
      target:    Optional[Expr[scala.Array[Ordinal]^]]    = Unset )

  // The map of the elements which satisfy a condition, which a loop gives as an array of
  // words of sixty-four bits: a bit for each element, the lowest of each word first.
  case class Charting
    ( condition: Condition, target: Optional[Expr[scala.Array[hypotenuse.B64]^]] = Unset )

  // The condition by which a value is filtered, if it is.
  def sifted(value: Value): Optional[Condition] = value match
    case Value.Filtered(_, condition) => condition
    case _                            => Unset

  // A condition which a whole word of eight elements can be tested for at once, with the
  // arithmetic of `zephyrine.Words`: whether an element is a given operand, or is below one,
  // and either or both of two such conditions. The test of a word may say that an element
  // satisfies the condition when none does, but never the reverse, so a word which it clears
  // can be passed over, and one which it does not is gone through an element at a time. So
  // a condition which no word can be tested for is one which any element `May` satisfy: it
  // adds nothing beside another which must hold too, and beside one which need not, leaves
  // nothing to test for.
  enum Scan:
    case May
    case Matches(lane: Int, constant: Int)
    case Below(lane: Int, constant: Int, inclusive: Boolean)
    case Either(left: Scan, right: Scan)
    case Both(left: Scan, right: Scan)
  // A collection in the loop, with its instance, and whether the loop stores into it, which
  // is known once the whole of the loop has been read.
  // Its elements are of a kind of their own, which need not be the one the loop works in:
  // they are converted to that as they are loaded, and from it as they are stored.
  case class Binder
    ( collection: Term,
      instance:   Term,
      updater:    Optional[Term] = Unset,
      kind:       Kind           = Kind.Bytes,
      unsigned:   Boolean        = false,
      lane:       Optional[Type] = Unset,

      // How many of its elements the collection gives the loop at each position: one, unless
      // the loop takes it a group at a time.
      stride:     Int            = 1,

      // Whether the collection is an `Offheap`, and not one which lends an array: it is then
      // what stands in the place of the array, and is read and written through itself.
      foreign:    Boolean        = false )

  case class Plan
    ( kind:       Kind,
      binders:    List[Binder],
      constants:  Sequence[Term],
      stores:     List[Store],
      reductions: List[Reduction],
      visible:    Int,
      tuple:      Boolean,
      sequential: Boolean,
      swept:      Optional[Value],
      permit:     Optional[Term],
      dispatch:   Dispatch,
      located:    Optional[Locating] = Unset,
      extras:     List[Extra]        = List(),

      // How far the neighbors which the loop reads are behind the position, at most, and
      // how far ahead of it, once that is known.
      margin:     Optional[(Expr[Int], Expr[Int])] = Unset,

      // The type of the loop's lanes, if it is not the primitive which `kind` says they are
      // underneath, but a `Broadcastable` type of that form; and whether its order is that of
      // unsigned numbers.
      lane:       Optional[Type] = Unset,
      unsigned:   Boolean        = false,
      charted:    Optional[Charting] = Unset,
      tables:     Sequence[Table]        = Sequence() )

  // A local variable of the generated code: how it is read, and how it is assigned.
  class Variable[value](val read: Expr[value], val assign: Expr[value] => Expr[Unit])

  // What a read of a table gives when the plan does not hold what it names. The reader numbers
  // every lane, constant, table and accumulator as it adds it, so a number it gave is one the
  // table has; a read which finds none is a defect of the reader, and stops the expansion.
  def unplanned: Nothing = panic(m"the plan of a loop names a slot which it does not hold")

  private def strip(term: Term): Term = term match
    case Term.Inlined(_, inner)                                      => strip(inner)
    case Term.Block(statements, inner) if statements.nil => strip(inner)
    case Term.Typed(inner, _)                                        => strip(inner)
    case other                                                       => other

  // Reads a nest of binders, from the outermost marker inwards; or, for a duct, the one lambda
  // which gives each element of its output from an element of its input.
  private def plan(tree: Term, duct: Boolean, dispatch: Dispatch)(using Quotes): Plan =
    // A loop has a handful of binders, stores, reductions and extras. Each is appended once,
    // where the lambda says it, and numbered by how many there were; afterwards they are only
    // matched from the head. So the copy an append makes and the walk a count makes are of a
    // few entries, and the lists stay lists, which is what the generators take apart.
    import dysasymptotics.{linearEdit, linearSize}

    var kind: Optional[Kind] = Unset
    var binders: List[Binder] = List()
    var parameters: List[Symbol] = List()
    var constants: Sequence[Term] = Sequence()
    var stores: List[Store] = List()
    var reductions: List[Reduction] = List()
    var reduced: Boolean = false
    var tuple: Boolean = false
    var swept: Optional[Value] = Unset
    var located: Optional[Condition] = Unset
    var charted: Optional[Condition] = Unset
    var extras: List[Extra] = List()
    var tables: Sequence[Table] = Sequence()
    var laneType: Optional[Type] = Unset
    var unsigned: Boolean = false
    var sequential: Boolean = false
    var strides: List[(Int, Int)] = List()
    var values: List[(Symbol, Value)] = List()
    var conditions: List[(Symbol, Condition)] = List()

    def find[entry](entries: List[(Symbol, entry)], symbol: Symbol): Optional[entry] =
      entries match
        case (key, entry) :: tail => if key == symbol then entry else find(tail, symbol)
        case _                    => Unset

    // The size of the groups which the collection of a lane is taken in, if it is.
    def striding(lane: Int): Optional[Int] =
      def recur(strides: List[(Int, Int)]): Optional[Int] = strides match
        case (key, size) :: tail => if key == lane then size else recur(tail)
        case _                   => Unset

      recur(strides)

    def position(symbols: List[Symbol], symbol: Symbol, index: Int): Optional[Int] =
      symbols match
        case head :: tail => if head == symbol then index else position(tail, symbol, index + 1)
        case _            => Unset

    def lane(term: Term): Optional[Int] = term match
      case ident: Term.Ident => ident.symbol.let(position(parameters, _, 0))
      case _                 => Unset

    def laned(term: Term): Boolean = term.tpe <:< Type[Lane[?]]
    def masked(term: Term): Boolean = term.tpe <:< Type[Mask]

    // Whether a tree mentions a lane, or a value made from one.
    def mentions(tree: Tree): Boolean =
      tree.fold(false): (found, next) =>
        found || next.match
          case ident: Term.Ident =>
            ident.symbol.lay(false): symbol =>
              position(parameters, symbol, 0).present || find(values, symbol).present ||
                find(conditions, symbol).present

          case _ =>
            false

    // What the elements of a lane are, from its type: the primitive they are, whether they
    // are ordered as unsigned numbers, and their type if it is not that primitive.
    def classify(parameter: Type, position: Term): (Kind, Boolean, Optional[Type]) =
      def refuse(): Nothing =
        val message =
          m"""
            a loop can be compiled over lanes of bytes, shorts, ints, longs, floats and
            doubles, and of types which are `Broadcastable` as one of those, and no others
          """

        halt(151, 4, message, position.position)

      if parameter <:< Type[Lane[Byte]] then (Kind.Bytes, false, Unset)
      else if parameter <:< Type[Lane[Short]] then (Kind.Shorts, false, Unset)
      else if parameter <:< Type[Lane[Int]] then (Kind.Ints, false, Unset)
      else if parameter <:< Type[Lane[Long]] then (Kind.Longs, false, Unset)
      else if parameter <:< Type[Lane[Float]] then (Kind.Floats, false, Unset)
      else if parameter <:< Type[Lane[Double]] then (Kind.Doubles, false, Unset)
      else
        // A lane of any other type is one of a primitive, if its type has an instance to
        // say which, and how it is ordered.
        val lane: Type = parameter.widen.dealias.arguments match
          case head :: Nil => head
          case _           => refuse()

        val (form, order) = broadcast(lane).or(refuse())
        (form, order, lane)

    // A loop works in one type: every operation in it is that type's. It is the type of the
    // first lane which the loop does anything with, and every lane after it must be of the
    // same. A collection of another type takes part by being converted, as it is loaded or
    // as it is stored into.
    def work(term: Term): Unit =
      val (found, order, lane) = classify(term.tpe.widen, term)

      def same(known: Type): Boolean = lane.lay(false): lane => known <:< lane && lane <:< known

      if kind.absent then
        kind = found
        unsigned = order
        laneType = lane
      else if kind.lay(false)(_ != found) || laneType.lay(lane.present)(!same(_)) then
        val message =
          m"""
            the lanes of one loop must all be of the same type where they are used, and this
            one is not of the type the loop works in: convert each element as it is loaded,
            as in `x.int`, and what is stored as it is stored, as in `x() = y.byte`
          """

        halt(151, 4, message, term.position)

    // Whether a lane is of patterns of bits, which are not numbers.
    def patterns(lane: Type): Boolean =
      val primitive: Boolean =
        lane <:< Type[Lane[Byte]] || lane <:< Type[Lane[Short]] || lane <:< Type[Lane[Int]] ||
          lane <:< Type[Lane[Long]] || lane <:< Type[Lane[Float]] || lane <:< Type[Lane[Double]]

      !primitive && lane.dealias.arguments.match
        case head :: Nil =>
          head.absolve match
            case '[element] => Expr.summon[element is Broadcastable.Bitwise].isDefined

        case _ =>
          false

    // Refuses what would treat a pattern of bits as a number.
    def numeric(term: Term): Unit =
      if patterns(term.tpe.widen) then
        val message =
          m"""
            a lane of patterns of bits has the bitwise operations and equality, and no others:
            a pattern of bits is not a number, so it is not added to, ordered, totaled or
            converted
          """

        halt(151, 4, message, term.position)

    // The kind which a conversion gives, if a method is one.
    def conversion(name: Text): Optional[Kind] = name.s match
      case "byte"   => Kind.Bytes
      case "short"  => Kind.Shorts
      case "int"    => Kind.Ints
      case "long"   => Kind.Longs
      case "float"  => Kind.Floats
      case "double" => Kind.Doubles
      case _        => Unset

    // Whether a term is something a kernel loads: an element of a collection, a neighbor
    // of one, or its position. Those are what can be converted as they are loaded.
    def loaded(term: Term): Boolean = term match
      case ident: Term.Ident =>
        lane(ident).present

      case Term.Apply(Term.Select(receiver, name), _) =>
        (name.s == "earlier" || name.s == "later" || name.s == "every") &&
          lane(strip(receiver)).present

      case Term.Apply(Term.Select(receiver, name), _, _) =>
        name.s == "every" && lane(strip(receiver)).present

      case Term.Select(receiver, name) =>
        name.s == "index" && lane(strip(receiver)).present

      case Term.TypeApply(Term.Select(receiver, name), _*) =>
        (name.s == "littleEndian" || name.s == "bigEndian") && lane(strip(receiver)).present

      case _ =>
        false

    // The elements of another type which a collection's bytes are, `x.littleEndian[Int]` or
    // `x.bigEndian[Int]`, if a term is that: the lane, the kind of the elements, whether they
    // are unsigned, and whether their most significant byte is first. The collection is one
    // of bytes, and is taken in groups of as many as one such element has.
    def reinterpreted(term: Term): Optional[(Int, Kind, Boolean, Boolean)] = term match
      case Term.TypeApply(Term.Select(receiver, name), _*)
      if laned(receiver) && (name.s == "littleEndian" || name.s == "bigEndian") =>
        val source: Int = lane(strip(receiver)).or:
          val message =
            m"""
              only the elements of a collection are the bytes of others, and this is a value
              made from one: take them so first, as in `x.littleEndian[Int] + 1`
            """

          halt(151, 12, message, receiver.position)

        val (origin, _, _) = classify(receiver.tpe.widen, receiver)
        val (form, order, _) = classify(term.tpe.widen, term)

        if origin != Kind.Bytes || form == Kind.Bytes then
          val message =
            m"""
              the bytes of a collection of bytes are taken as elements of a type which has
              more than one: ${plural(origin)} are not taken as ${plural(form)}
            """

          halt(151, 12, message, term.position)

        if duct then
          val message = m"the lambda of a duct cannot take its elements in groups"
          halt(151, 8, message, term.position)

        if sequential then
          val message = m"a source which arrives in parts cannot be taken in groups"
          halt(151, 7, message, term.position)

        val size: Int = width(form)/8

        striding(source).let: known =>
          if known != size then
            val message =
              m"""
                a collection is taken in groups of one size, and this one is taken in groups
                of $known elsewhere in the loop
              """

            halt(151, 12, message, term.position)

        if striding(source).absent then strides = (source, size) :: strides
        (source, form, order, name.s == "bigEndian")

      case _ =>
        Unset

    // One of each group of a collection's elements, `x.every(count)` or
    // `x.every(count, start)`, if a term is that: the lane, and which of each group it is.
    // The size of the group and the place in it are numbers written in the loop, since the
    // code of a loop depends upon them; and a collection is taken in groups of one size.
    def grouped(term: Term): Optional[(Int, Int)] =
      def literal(term: Term, least: Int, most: Int, what: Message): Int = strip(term) match
        case Term.Literal(value: Int) if value >= least && value <= most =>
          value

        case other =>
          val message = m"$what must be a number from $least to $most, written in the loop"
          halt(151, 12, message, other.position)

      def group(receiver: Term, count: Term, start: Optional[Term]): (Int, Int) =
        val source: Int = lane(strip(receiver)).or:
          val message =
            m"""
              only the elements of a collection are taken in groups, and this is a value made
              from one: take the group first, as in `x.every(2) + 1`
            """

          halt(151, 12, message, receiver.position)

        if duct then
          val message = m"the lambda of a duct cannot take its elements in groups"
          halt(151, 8, message, term.position)

        if sequential then
          val message = m"a source which arrives in parts cannot be taken in groups"
          halt(151, 7, message, term.position)

        val size: Int = literal(count, 2, 8, m"the size of a group")

        val place: Int = start.lay(0): start =>
          literal(start, 0, size - 1, m"the place of an element in a group of $size")

        striding(source).let: known =>
          if known != size then
            val message =
              m"""
                a collection is taken in groups of one size, and this one is taken in groups
                of $known elsewhere in the loop
              """

            halt(151, 12, message, term.position)

        if striding(source).absent then strides = (source, size) :: strides
        (source, place)

      term match
        case Term.Apply(Term.Select(receiver, name), count)
        if laned(receiver) && name.s == "every" =>
          group(receiver, count, Unset)

        case Term.Apply(Term.Select(receiver, name), count, start)
        if laned(receiver) && name.s == "every" =>
          group(receiver, count, start)

        case _ =>
          Unset

    // An operand which is the same in every lane, and so is evaluated before the loop. A
    // literal is made a value of the lanes' type, if it is one; anything else must be of that
    // type already.
    def constant(term: Term): Value =
      val sort: Kind = kind.or:
        halt(151, 1, m"this loop over lanes has no collection", term.position)

      def whole(value: Long): Term =
        val fits: Boolean = sort match
          case Kind.Bytes  => value >= (if unsigned then 0 else -128) && value <= 255
          case Kind.Shorts => value >= (if unsigned then 0 else -32768) && value <= 65535

          case Kind.Ints =>
            if unsigned then value >= 0 && value <= 0xffffffffL
            else value >= Int.MinValue && value <= Int.MaxValue

          case Kind.Longs => !unsigned || value >= 0
          case _          => true

        if !fits then
          val message = m"the value $value does not fit in a lane of ${plural(sort)}"
          halt(151, 3, message, term.position)

        integral(sort, value)

      def fraction(value: Double): Term = sort match
        case Kind.Floats  => Expr(value.toFloat).term
        case Kind.Doubles => Expr(value).term

        case _ =>
          val message = m"a lane of ${plural(sort)} cannot hold a number with a fraction"
          halt(151, 3, message, term.position)

      val operand: Term = term match
        case Term.Literal(value: Byte)   => whole(value.toLong)
        case Term.Literal(value: Short)  => whole(value.toLong)
        case Term.Literal(value: Int)    => whole(value.toLong)
        case Term.Literal(value: Long)   => whole(value)
        case Term.Literal(value: Char)   => whole(value.toLong)
        case Term.Literal(value: Float)  => fraction(value.toDouble)
        case Term.Literal(value: Double) => fraction(value)

        case other =>
          val expected: Type = laneType.or(element(sort))

          if !(other.tpe <:< expected) then
            val message =
              m"""
                every operand in a loop over lanes of ${plural(sort)} must be of type
                ${expected.show}, and this one is of type ${other.tpe.widen.show}
              """

            halt(151, 3, message, other.position)

          // An operand of a `Broadcastable` type is the primitive which that type is.
          if laneType.absent then other else element(sort).absolve match
            case '[form] => '{scala.Universal.cast[form](${other.narrow[Any].expr})}.untyped

      val index = constants.size
      constants = constants :+ operand
      Value.Constant(index)

    // A value which is every element of a lane, and so can be an operand.
    def whole(term: Term): Value = value(term) match
      case Value.Filtered(_, _) =>
        val message = m"a filtered lane can only be reduced, swept or stored"
        halt(151, 6, message, term.position)

      case other =>
        other

    // The entry of a table of `2^bits` entries for each element of a lane of bytes.
    def lookup(receiver: Term, table: Term, bits: Int, term: Term): Value =
      val operand: Value = whole(receiver)

      if kind.lay(true)(_ != Kind.Bytes) then
        val message = m"only lanes of bytes are looked up in a table"
        halt(151, 4, message, term.position)

      if duct then
        val message = m"the lambda of a duct cannot look an element up in a table"
        halt(151, 8, message, term.position)

      if mentions(table) then
        val message = m"a table is the same for every element of a loop"
        halt(151, 3, message, table.position)

      tables = tables :+ Table(table, bits)
      extras = extras :+ Extra.Lookup(tables.size - 1, operand)
      Value.Extra(extras.size - 1)

    // A value, which is of the type the loop works in; or a conversion to that type of
    // something a kernel loads, which is of its collection's.
    def value(term: Term): Value =
      val stripped = strip(term)

      stripped match
        case Term.Select(receiver, name) if laned(receiver) && conversion(name).present =>
          val inner: Term = strip(receiver)
          numeric(inner)
          val (before, _, _) = classify(inner.tpe.widen, inner)

          // A conversion of a lane to the type it has already is no conversion.
          val idle: Boolean =
            conversion(name).lay(false)(_ == before) && inner.tpe.widen <:< stripped.tpe.widen

          if loaded(inner) then
            work(stripped)
            read(inner)
          else if idle then
            value(inner)
          else
            val message =
              m"""
                only an element of a collection can be converted, as it is loaded: write
                `a.int + b.int`, and not `(a + b).int`; or convert what is stored, as in
                `x() = (a + b).int`
              """

            halt(151, 4, message, stripped.position)

        case _ =>
          if laned(stripped) then work(stripped)
          read(stripped)

    def read(stripped: Term): Value =
      stripped match
        case Term.Apply(Term.Select(receiver, name), argument)
        if laned(receiver) && name.s == "filter" =>
          Value.Filtered(whole(receiver), condition(argument))

        case ident: Term.Ident if lane(ident).present =>
          lane(ident).lay(constant(ident))(Value.Element(_))

        case Term.Apply(Term.Select(receiver, name), distance)
        if laned(receiver) && (name.s == "earlier" || name.s == "later") =>
          val source: Int = lane(strip(receiver)).or:
            val message =
              m"""
                only an element of a collection has neighbors, and this is a value made from
                one: take the neighbor first, as in `x.earlier(1) + 1`
              """

            halt(151, 11, message, receiver.position)

          if duct then
            val message = m"the lambda of a duct cannot use the neighbors of an element"
            halt(151, 8, message, stripped.position)

          if mentions(distance) then
            val message = m"the distance to a neighbor must be the same for every element"
            halt(151, 11, message, distance.position)

          val reach: Expr[Int] = distance.narrow[Int].expr
          val shift: Expr[Int] = if name.s == "earlier" then '{-$reach} else reach
          extras = extras :+ Extra.Neighbor(source, shift)
          Value.Extra(extras.size - 1)

        case Term.TypeApply(Term.Select(receiver, name), _*)
        if laned(receiver) && (name.s == "littleEndian" || name.s == "bigEndian") =>
          def unread: Nothing = halt(151, 12, m"these bytes cannot be read", stripped.position)

          reinterpreted(stripped).lay(unread): (source, form, order, big) =>
            extras = extras :+ Extra.Packed(source, form, order, big)
            Value.Extra(extras.size - 1)

        case Term.Apply(Term.Select(receiver, name), _*)
        if laned(receiver) && name.s == "every" =>
          grouped(stripped).lay(halt(151, 12, m"this group cannot be read", stripped.position)):
            (source, place) =>
              extras = extras :+ Extra.Phase(source, place)
              Value.Extra(extras.size - 1)

        case Term.Apply(Term.Select(receiver, name), table)
        if laned(receiver) && name.s == "lookup" =>
          lookup(receiver, table, 4, stripped)

        case Term.Apply(Term.Select(receiver, name), table, bits)
        if laned(receiver) && name.s == "lookup" =>
          val size: Int = strip(bits) match
            case Term.Literal(value: Int) if value >= 1 && value <= 6 =>
              value

            case _ =>
              val message =
                m"""
                  the bits which number an entry of a table are from one to six, written in the
                  loop
                """

              halt(151, 3, message, bits.position)

          lookup(receiver, table, size, stripped)

        case Term.Select(receiver, name) if laned(receiver) && name.s == "totals" =>
          numeric(stripped)
          val operand: Value = whole(receiver)

          if duct then
            val message = m"the lambda of a duct cannot keep a running total"
            halt(151, 8, message, stripped.position)

          extras = extras :+ Extra.Running(operand)
          Value.Extra(extras.size - 1)

        case Term.Apply(Term.Select(receiver, name), count)
        if laned(receiver) && (name.s == "<<" || name.s == ">>" || name.s == ">>>" ||
          name.s == "rotateLeft" || name.s == "rotateRight") =>
          val operand: Value = whole(receiver)

          val sort: Kind = kind.or:
            halt(151, 1, m"this loop over lanes has no collection", stripped.position)

          if floating(sort) then
            val message = m"lanes of floats and doubles have no bitwise operations"
            halt(151, 4, message, stripped.position)

          val places: Int = strip(count) match
            case Term.Literal(value: Int) if value >= 0 && value < width(sort) =>
              value

            case _ =>
              val message =
                m"""
                  a lane of ${plural(sort)} is shifted or rotated by a number of places which is
                  written in the loop, from nought to ${width(sort) - 1}
                """

              halt(151, 3, message, count.position)

          val shift: Shift = name.s match
            case "<<"          => Shift.Left
            case ">>"          => Shift.Right
            case "rotateLeft"  => Shift.RotateLeft
            case "rotateRight" => Shift.RotateRight
            case _             => Shift.Logical

          Value.Shifted(shift, operand, places)

        // Every lane of a loop is at the same position, so whose index it is does not matter.
        case Term.Select(receiver, name) if laned(receiver) && name.s == "index" =>
          numeric(stripped)
          if lane(strip(receiver)).absent then whole(receiver)

          if duct then
            val message = m"the lambda of a duct cannot use the position of an element"
            halt(151, 8, message, stripped.position)

          extras = extras :+ Extra.Position
          Value.Extra(extras.size - 1)

        case ident: Term.Ident if ident.symbol.lay(false)(find(values, _).present) =>
          ident.symbol.let(find(values, _)).or(constant(ident))

        case Term.Apply(Term.Select(receiver, name), argument) if laned(receiver) =>
          // The receiver is read first, since it may be what says how the loop's elements are
          // ordered, which chooses between the signed and unsigned forms below.
          val left: Value = whole(receiver)

          val operator: Operator = name.s match
            case "+"   => Operator.Add
            case "-"   => Operator.Subtract
            case "*"   => Operator.Multiply
            case "/"   => Operator.Divide
            case "&"   => Operator.And
            case "|"   => Operator.Or
            case "^"   => Operator.Xor
            case "min" => if unsigned then Operator.UnsignedLeast else Operator.Least
            case "max" => if unsigned then Operator.UnsignedGreatest else Operator.Greatest

            case "saturatingAdd" =>
              if unsigned then Operator.UnsignedSaturatingAdd else Operator.SaturatingAdd

            case "saturatingSubtract" =>
              if unsigned then Operator.UnsignedSaturatingSubtract else Operator.SaturatingSubtract

            case _ =>
              halt(151, 1, m"the operation $name cannot make a lane", stripped.position)

          val fractional: Boolean = kind.lay(false)(floating(_))

          operator match
            case Operator.And | Operator.Or | Operator.Xor =>
              ()

            case _ =>
              numeric(stripped)

          operator match
            case Operator.Divide if !fractional =>
              val message = m"only lanes of floats and doubles can be divided"
              halt(151, 4, message, stripped.position)

            case Operator.And | Operator.Or | Operator.Xor if fractional =>
              val message = m"lanes of floats and doubles have no bitwise operations"
              halt(151, 4, message, stripped.position)

            case Operator.SaturatingAdd | Operator.SaturatingSubtract if fractional =>
              val message =
                m"only lanes of whole numbers have saturating additions and subtractions"

              halt(151, 4, message, stripped.position)

            case _ =>
              ()

          Value.Binary(operator, left, whole(argument))

        case Term.Select(receiver, name) if laned(receiver) && name.s == "unary_-" =>
          numeric(stripped)
          Value.Negation(whole(receiver))

        case Term.Select(receiver, name) if laned(receiver) && name.s == "abs" =>
          numeric(stripped)
          val operand: Value = whole(receiver)

          if unsigned then
            val message =
              m"an element of an unsigned type is its own size, so a lane of them has no `abs`"

            halt(151, 4, message, stripped.position)

          Value.Absolute(operand)

        case Term.Select(receiver, name) if laned(receiver) && name.s == "unary_~" =>
          if kind.lay(false)(floating(_)) then
            val message = m"lanes of floats and doubles have no bitwise operations"
            halt(151, 4, message, stripped.position)

          Value.Complement(whole(receiver))

        case Term.If(test, affirmative, negative) =>
          Value.Blend(condition(test), whole(affirmative), whole(negative))

        case other =>
          if mentions(other) then
            val message = m"this expression cannot be compiled into a loop over lanes"
            halt(151, 1, message, other.position)

          constant(other)

    def condition(term: Term): Condition =
      val stripped = strip(term)

      stripped match
        case ident: Term.Ident if ident.symbol.lay(false)(find(conditions, _).present) =>
          ident.symbol.let(find(conditions, _)).or:
            halt(151, 1, m"this condition cannot be read", stripped.position)

        // The conversion which lets a mask be the condition of an `if`.
        case Term.Apply(Term.Select(_, name), inner) if name.s == "apply" && masked(inner) =>
          condition(inner)

        case Term.Apply(Term.Select(receiver, name), argument) if laned(receiver) =>
          // What is compared is read first, since it may be what says how the loop's
          // elements are ordered.
          val left: Value = whole(receiver)

          if name.s != "==" && name.s != "!=" then numeric(strip(receiver))

          val comparison: Comparison = name.s match
            case "==" => Comparison.Equal
            case "!=" => Comparison.Unequal
            case "<"  => if unsigned then Comparison.Lower else Comparison.Less
            case "<=" => if unsigned then Comparison.LowerOrEqual else Comparison.LessOrEqual
            case ">"  => if unsigned then Comparison.Higher else Comparison.Greater
            case ">=" => if unsigned then Comparison.HigherOrEqual else Comparison.GreaterOrEqual

            case _ =>
              halt(151, 1, m"the operation $name cannot make a mask", stripped.position)

          Condition.Compare(comparison, left, whole(argument))

        case Term.Apply(Term.Select(receiver, name), argument) if masked(receiver) =>
          name.s match
            case "&&" => Condition.Conjunction(condition(receiver), condition(argument))
            case "||" => Condition.Disjunction(condition(receiver), condition(argument))

            case _ =>
              halt(151, 1, m"the operation $name cannot make a mask", stripped.position)

        case Term.Select(receiver, name) if masked(receiver) && name.s == "unary_!" =>
          Condition.Inversion(condition(receiver))

        case other =>
          halt(151, 1, m"this condition cannot be compiled into a loop over lanes", other.position)

    def reduction(term: Term): Optional[Reduction] = strip(term) match
      case Term.Select(receiver, name) if laned(receiver) =>
        if name.s == "total" || name.s == "minimum" || name.s == "maximum"
        then numeric(strip(receiver))

        // The receiver is read first, since reading it is what settles the loop's kind.
        def combined(operator: Operator): Reduction =
          val operand: Value = value(receiver)

          if kind.lay(false)(floating(_)) then
            val message = m"lanes of floats and doubles have no bitwise operations"
            halt(151, 4, message, term.position)

          Reduction.Combined(operator, operand)

        name.s match
          case "total"       => Reduction.Sum(value(receiver))
          case "minimum"     => Reduction.Minimum(value(receiver))
          case "maximum"     => Reduction.Maximum(value(receiver))
          case "conjunction" => combined(Operator.And)
          case "disjunction" => combined(Operator.Or)
          case "exclusion"   => combined(Operator.Xor)
          case _             => Unset

      case Term.Select(receiver, name) if masked(receiver) => name.s match
        case "count"  => Reduction.Count(condition(receiver))
        case "exists" => Reduction.Exists(condition(receiver))
        case "all"    => Reduction.Forall(condition(receiver))
        case "first"  => Reduction.First(condition(receiver))
        case "last"   => Reduction.Last(condition(receiver))
        case _        => Unset

      case _ =>
        Unset

    def guarded(guard: Optional[Condition], condition: Condition): Condition =
      guard.lay(condition)(Condition.Conjunction(_, condition))

    def store
      ( lane:    Int,
        phase:   Optional[Int],
        packing: Optional[(Kind, Boolean)],
        value:   Value,
        guard:   Optional[Condition],
        term:    Term )
    :   Unit =

      def unconditional(stores: List[Store]): Boolean = stores match
        case head :: tail =>
          (head.lane == lane && head.phase == phase && head.condition.absent) || unconditional(tail)

        case _ =>
          false

      // The elements of a group are stored one by one, or all together as the bytes of one
      // element of another type: a loop which did both would store into a place twice.
      def otherwise(stores: List[Store]): Boolean = stores match
        case head :: tail =>
          (head.lane == lane && head.packing.present != packing.present) || otherwise(tail)

        case _ =>
          false

      if otherwise(stores) then
        val message =
          m"""
            a collection is stored into as one of each group, or as the bytes of elements of
            another type, and not as both in one loop
          """

        halt(151, 12, message, term.position)

      if guard.absent && unconditional(stores)
      then halt(151, 5, m"this lane has already been stored into", term.position)

      // A filtered lane is stored where its condition holds.
      value match
        case Value.Filtered(inner, condition) =>
          val sifted: Condition = guarded(guard, condition)
          stores = stores :+ Store(lane, inner, sifted, Unset, phase, packing)

        case other =>
          stores = stores :+ Store(lane, other, guard, Unset, phase, packing)

    // Whether a term is something a loop can store into: a lane, one of each group of a
    // lane's collection, or the bytes of one as elements of another type.
    def storable(term: Term): Boolean =
      lane(term).present || grouped(term).present || reinterpreted(term).present

    // Reads a statement, which gives nothing: a store, a conditional of statements, or a
    // sequence of them. Anything else is not a statement, and is left for the caller.
    def statement(term: Term, guard: Optional[Condition]): Boolean =
      val stripped = strip(term)

      stripped match
        case Term.Apply(Term.Select(receiver, name), argument)
        if name.s == "update" && storable(strip(receiver)) =>

          val operand: Term = strip(argument)

          // The lane which is stored into; which of each of its groups, if it is taken in
          // groups; and the kind of the elements whose bytes are stored, if it is their bytes.
          val group: Optional[(Int, Int)] = grouped(strip(receiver))
          val bytes: Optional[(Int, Kind, Boolean, Boolean)] = reinterpreted(strip(receiver))

          val target: Int =
            lane(strip(receiver)).or(group.lay(bytes.lay(0)(_(0)))(_(0)))

          val phase: Optional[Int] = group.let(_(1))
          val packing: Optional[(Kind, Boolean)] = bytes.let: found => (found(1), found(3))

          // What is stored may be converted to its collection's type as it is stored: the
          // value is then what is converted, in the type the loop works in.
          val stored: Value = operand match
            case Term.Select(inner, name)
            if laned(inner) && conversion(name).present && !loaded(strip(inner)) =>
              numeric(strip(inner))
              value(inner)

            case _ =>
              // A store of an operand alone is in the type of what it is stored into.
              if !laned(operand) && kind.absent then work(strip(receiver))
              value(operand)

          store(target, phase, packing, stored, guard, stripped)
          true

        case Term.If(test, affirmative, negative) if stripped.tpe <:< Type[Unit] =>
          val mask = condition(test)

          statement(affirmative, guarded(guard, mask)) &&
            statement(negative, guarded(guard, Condition.Inversion(mask)))

        case Term.Literal(_: Unit) =>
          true

        case Term.Block(statements, result) =>
          var accepted = true

          statements.each:
            case Definition.Val(symbol, body) =>
              body.let(define(symbol, _))

            case inner: Term =>
              if !statement(inner, guard) then accepted = false

            case other =>
              accepted = false

          accepted && statement(result, guard)

        case _ =>
          false

    def define(symbol: Symbol, body: Term): Unit =
      if masked(body) then conditions = (symbol, condition(body)) :: conditions
      else
        val found: Value = value(body)

        // A value which is already one lane, or which is not an operand, is read as it is.
        val named: Value = found match
          case Value.Element(_) | Value.Constant(_) | Value.Extra(_) | Value.Filtered(_, _) =>
            found

          case _ =>
            if duct then found else
              extras = extras :+ Extra.Local(found)
              Value.Extra(extras.size - 1)

        values = (symbol, named) :: values

    def reduce(found: List[Reduction], several: Boolean, term: Term): Unit =
      if reduced then halt(151, 6, m"a loop can give only one result", term.position)
      reduced = true
      reductions = found
      tuple = several

    // The marker which a binder leaves: its collection, its instance and its lambda.
    def marker(term: Term): Optional[(Term, Term, Term)] = term match
      case applied@Term.Apply(Term.Apply(_, collection, instance), lambda) =>
        applied.symbol.let: method =>
          val owned = method.owner.lay(false)(_.fullName.s.startsWith("phalanx.internal"))
          if owned && method.name.s == "bound" then (collection, instance, lambda) else Unset

      case _ =>
        Unset

    // Reads what a lambda gives, and gives back the lane, if any, which it leaves unused.
    def body(term: Term): Optional[Value] =
      val stripped = strip(term)

      marker(stripped).lay(result(stripped)): (collection, instance, lambda) =>
        bind(collection, instance, lambda)

    def result(term: Term): Optional[Value] = term match
      case Term.Block(statements, last) =>
        statements.each:
          case Definition.Val(symbol, body) =>
            body.let(define(symbol, _))

          case inner: Term =>
            if !statement(inner, Unset) then
              val message = m"this statement cannot be compiled into a loop over lanes"
              halt(151, 1, message, inner.position)

          case other =>
            halt(151, 1, m"only a value can be defined in a loop over lanes", term.position)

        body(last)

      case Term.Select(receiver, name) if laned(receiver) && name.s == "sweep" =>
        if sequential then
          val message = m"the elements of a source which arrives in parts cannot be swept"
          halt(151, 7, message, term.position)

        reduce(List(), false, term)
        swept = value(receiver)
        Unset

      case Term.Select(receiver, name) if masked(receiver) && name.s == "positions" =>
        if sequential then
          val message =
            m"the positions in a source which arrives in parts cannot be made into an array"

          halt(151, 7, message, term.position)

        reduce(List(), false, term)
        located = condition(receiver)
        Unset

      case Term.Select(receiver, name) if masked(receiver) && name.s == "bitmap" =>
        if sequential then
          val message =
            m"the bitmap of a source which arrives in parts cannot be made into an array"

          halt(151, 7, message, term.position)

        reduce(List(), false, term)
        charted = condition(receiver)
        Unset

      case other =>
        if statement(other, Unset) then Unset else reduction(other).lay(several(other)): found =>
          reduce(List(found), false, other)
          Unset

    // A tuple of reductions, or else a lane.
    def several(term: Term): Optional[Value] = term match
      case Term.Apply(Term.TypeApply(Term.Select(_, name), _*), elements*)
      if name.s == "apply" && term.tpe <:< Type[Tuple] =>
        var found: List[Reduction] = List()

        elements.foreach: element =>
          val next: Reduction = reduction(element).or:
            halt(151, 6, m"every element of a loop's result must be a reduction", element.position)

          found = found :+ next

        reduce(found, true, term)
        Unset

      case other =>
        value(other)

    def bind(collection: Term, instance: Term, lambda: Term): Optional[Value] =

      val inner: Term = strip(lambda) match
        case Term.Lambda(_ :: Nil, inner) => strip(inner)
        case other                        => other

      inner match
        case Term.Lambda(parameter :: Nil, inner) =>
          val (form, order, lane) = classify(parameter.info, collection)
          val parts = instance.tpe <:< Type[Vectorizable.Chunked]

          if parts && (form != Kind.Bytes || lane.present) then
            val message = m"a source which arrives in parts is one of bytes"
            halt(151, 7, message, collection.position)

          if sequential || parts && !binders.nil then
            val message =
              m"a source which arrives in parts must be the only collection of its loop"

            halt(151, 7, message, collection.position)

          sequential = parts
          val remote: Boolean = instance.tpe <:< Type[Vectorizable.Detached]

          binders =
            binders :+ Binder(collection, instance, Unset, form, order, lane, 1, remote)

          parameters = parameters :+ parameter
          body(inner)

        case other =>
          halt(151, 1, m"a loop over lanes must be written as a lambda", lambda.position)

    // The lambda of a duct: its parameter is the first lane, the input, and what it gives is
    // stored into the second, the output.
    def stage(lambda: Term): Unit = strip(lambda) match
      case Term.Lambda(parameter :: Nil, inner) =>
        val (form, _, lane) = classify(parameter.info, lambda)

        if form != Kind.Bytes || lane.present then
          val message = m"only lanes of bytes can be compiled into a duct so far"
          halt(151, 8, message, lambda.position)

        kind = Kind.Bytes

        parameters = List(parameter)

        val made: Value = body(inner).or:
          val message = m"the lambda of a duct must give a lane, the element of its output"
          halt(151, 8, message, inner.position)

        if reduced || !stores.nil || sifted(made).present then
          val message = m"the lambda of a duct can only give the element of its output"
          halt(151, 8, message, inner.position)

        stores = List(Store(1, made, Unset))

      case other =>
        halt(151, 8, m"a duct over lanes must be written as a lambda", lambda.position)

    val escaped: Optional[Value] =
      if duct then
        stage(tree)
        Unset
      else
        marker(tree).lay(halt(151, 1, m"this loop over lanes cannot be read")):
          (collection, instance, lambda) => bind(collection, instance, lambda)

    if escaped.present then
      val message =
        m"""
          a lane cannot leave its loop: reduce it, as in `(x + y).total`, sweep it, as in
          `(x + y).sweep`, or store it into a lane, as in `x() = x + y`
        """

      halt(151, 2, message, tree.position)

    // The collections which the loop writes are those whose lanes it stores into.
    def stored(lane: Int, stores: List[Store]): Boolean = stores match
      case head :: tail => head.lane == lane || stored(lane, tail)
      case _            => false

    // A loop which does nothing with its lanes works in the type of its first collection.
    if kind.absent then binders match
      case first :: _ =>
        kind = first.kind
        unsigned = first.unsigned
        laneType = first.lane

      case _ =>
        ()

    val sort: Kind = kind.or(halt(151, 1, m"this loop over lanes has no collection"))

    // A loop which reads the neighbors of an element reads its collection at positions it
    // has passed, or has yet to reach. A source which arrives in parts has only the part it
    // is at. And a collection which the same loop stored into would give neighbors which had
    // already been written, or had not, as the loop happened to run.
    def remote(lane: Int, binders: List[Binder]): Boolean = binders match
      case head :: tail => if lane == 0 then head.foreign else remote(lane - 1, tail)
      case _            => false

    def neighborly(extras: List[Extra]): Unit = extras match
      case Extra.Neighbor(lane, _) :: tail =>
        if sequential then
          val message =
            m"a source which arrives in parts does not have the neighbors of an element to read"

          halt(151, 7, message, tree.position)

        if stored(lane, stores) then
          val message =
            m"""
              a collection whose elements are read as neighbors cannot be stored into by the
              same loop: store into another collection
            """

          halt(151, 5, message, tree.position)

        // An `Offheap` may be the memory of another collection, by another name, and cannot
        // be told from it or copied as an array is.
        if remote(lane, binders) && !stores.nil then
          val message =
            m"""
              a loop which reads the neighbors of the bytes of an `Offheap` stores into
              nothing: sweep what it makes, or reduce it
            """

          halt(151, 5, message, tree.position)

        neighborly(tail)

      case _ :: tail =>
        neighborly(tail)

      case _ =>
        ()

    neighborly(extras)

    // A collection which is stored into is lent to the loop by its `Updatable` instance, which
    // is looked for only now that the loop is known to store into it.
    def updater(binder: Binder): Term =
      val collection: Term = binder.collection

      def refused: Nothing =
        val message =
          m"""
            this collection cannot be stored into: it is an `Offheap`, which a loop may read,
            and only one which is a `Holding` is stored into
          """

        halt(151, 5, message, collection.position)

      // An `Offheap` is stored into if it is a `Holding`, which its type says: the instance
      // is then only a mark that it is.
      def holding: Term =
        if collection.tpe.widen <:< Type[Holding] then '{phalanx.internal.offheap}.untyped
        else refused

      if binder.foreign then holding else collection.tpe.widen.absolve match
        case '[collection] => binder.lane.or(element(binder.kind)).absolve match
          case '[element] =>
            Expr.summon[Updatable.For[collection, element]].map(_.untyped).getOrElse:
              val message =
                m"""
                  this collection cannot be stored into: it is `Vectorizable`, so a loop may
                  read it, but it is not `Updatable`
                """

              halt(151, 5, message, collection.position)

    def written(binders: List[Binder], lane: Int): List[Binder] = binders match
      case head :: tail =>
        val binder: Binder =
          if stored(lane, stores) then head.copy(updater = updater(head)) else head

        binder.copy(stride = striding(lane).or(1)) :: written(tail, lane + 1)

      case _ =>
        List()

    // The sum of floats or doubles is not the same in every order of adding them, and a
    // vector loop adds them in another order than a loop of one at a time would.
    def summed(reductions: List[Reduction]): Boolean = reductions match
      case Reduction.Sum(_) :: _ => true
      case _ :: tail             => summed(tail)
      case _                     => false

    def running(extras: List[Extra]): Boolean = extras match
      case Extra.Running(_) :: _ => true
      case _ :: tail             => running(tail)
      case _                     => false

    val permit: Optional[Term] =
      if !floating(sort) || !(summed(reductions) || running(extras)) then Unset
      else Expr.summon[Reassociation].map(_.untyped).getOrElse:
        val message =
          m"""
            the sum of floats or doubles depends on the order in which they are added, which a
            vector loop changes: import `simdPermits.permitReassociation` to allow it
          """

        halt(151, 9, message, tree.position)

    // The least or the greatest of a filtered lane is nothing if no element satisfied the
    // condition, so each has a count of those which did, after the reductions the loop gives.
    def counts(reductions: List[Reduction]): List[Reduction] = reductions match
      case Reduction.Minimum(Value.Filtered(_, condition)) :: tail =>
        Reduction.Count(condition) :: counts(tail)

      case Reduction.Maximum(Value.Filtered(_, condition)) :: tail =>
        Reduction.Count(condition) :: counts(tail)

      case _ :: tail =>
        counts(tail)

      case _ =>
        List()

    val made: Plan =
      Plan
        ( sort, written(binders, 0), constants, stores,
          reductions + counts(reductions), reductions.size, tuple, sequential,
          swept, permit, dispatch, located.let(Locating(_)), extras, Unset, laneType, unsigned,
          charted.let(Charting(_)), tables )

    // A collection which is taken in groups gives the loop several elements at each position,
    // so there is no one element which its lane is: it is read, and stored into, only as one
    // of each group.
    def wholly(lane: Int): Boolean =
      def neighbor(extras: List[Extra]): Boolean = extras match
        case Extra.Neighbor(source, _) :: tail => source == lane || neighbor(tail)
        case _ :: tail                         => neighbor(tail)
        case _                                 => false

      def plainly(stores: List[Store]): Boolean = stores match
        case head :: tail =>
          (head.lane == lane && head.phase.absent && head.packing.absent) || plainly(tail)

        case _            => false

      used(made).has(lane) || neighbor(extras) || plainly(stores)

    strides.each: (lane, size) =>
      if wholly(lane) then
        val message =
          m"""
            a collection which is taken in groups of $size has $size elements at each position
            of the loop: its lane is read, and stored into, as one of each group, as in
            `x.every($size)`, and has no neighbors
          """

        halt(151, 12, message, tree.position)

    made

  // What is known of a kind: the type of its elements; the type of a variable wide enough
  // to accumulate them in, which for bytes and shorts is `Int`, as their arithmetic is; and
  // what its lanes are called.
  private def element(kind: Kind)(using Quotes): Type = kind match
    case Kind.Bytes   => Type[Byte]
    case Kind.Shorts  => Type[Short]
    case Kind.Ints    => Type[Int]
    case Kind.Longs   => Type[Long]
    case Kind.Floats  => Type[Float]
    case Kind.Doubles => Type[Double]

  private def wide(kind: Kind)(using Quotes): Type = kind match
    case Kind.Bytes | Kind.Shorts | Kind.Ints => Type[Int]
    case Kind.Longs                           => Type[Long]
    case Kind.Floats                          => Type[Float]
    case Kind.Doubles                         => Type[Double]

  def floating(kind: Kind): Boolean = kind == Kind.Floats || kind == Kind.Doubles

  // How many bits an element of a kind is.
  def width(kind: Kind): Int = kind match
    case Kind.Bytes                => 8
    case Kind.Shorts               => 16
    case Kind.Ints | Kind.Floats   => 32
    case Kind.Longs | Kind.Doubles => 64

  // An element with its bits moved, within the width of its kind: a byte or a short is
  // shifted as the bits it has, and not as the `Int` which Scala would make of it first.
  def shifted(kind: Kind, shift: Shift, term: Term, places: Int)(using Quotes): Term =
    val count: Expr[Int] = Expr(places)

    kind match
      case Kind.Bytes =>
        val byte = term.narrow[Byte].expr

        shift match
          case Shift.Left    => '{($byte << $count).toByte}.untyped
          case Shift.Right   => '{($byte >> $count).toByte}.untyped
          case Shift.Logical => '{(($byte & 0xff) >>> $count).toByte}.untyped

          case Shift.RotateLeft =>
            '{((($byte & 0xff) << $count) | (($byte & 0xff) >>> ((8 - $count) & 7))).toByte}
            . untyped

          case Shift.RotateRight =>
            '{((($byte & 0xff) >>> $count) | (($byte & 0xff) << ((8 - $count) & 7))).toByte}
            . untyped

      case Kind.Shorts =>
        val short = term.narrow[Short].expr

        shift match
          case Shift.Left    => '{($short << $count).toShort}.untyped
          case Shift.Right   => '{($short >> $count).toShort}.untyped
          case Shift.Logical => '{(($short & 0xffff) >>> $count).toShort}.untyped

          case Shift.RotateLeft =>
            val bits = '{$short & 0xffff}
            '{(($bits << $count) | ($bits >>> ((16 - $count) & 15))).toShort}.untyped

          case Shift.RotateRight =>
            val bits = '{$short & 0xffff}
            '{(($bits >>> $count) | ($bits << ((16 - $count) & 15))).toShort}.untyped

      case Kind.Ints =>
        val int = term.narrow[Int].expr

        shift match
          case Shift.Left        => '{$int << $count}.untyped
          case Shift.Right       => '{$int >> $count}.untyped
          case Shift.Logical     => '{$int >>> $count}.untyped
          case Shift.RotateLeft  => '{Integer.rotateLeft($int, $count)}.untyped
          case Shift.RotateRight => '{Integer.rotateRight($int, $count)}.untyped

      case Kind.Longs =>
        val long = term.narrow[Long].expr

        shift match
          case Shift.Left        => '{$long << $count}.untyped
          case Shift.Right       => '{$long >> $count}.untyped
          case Shift.Logical     => '{$long >>> $count}.untyped
          case Shift.RotateLeft  => '{java.lang.Long.rotateLeft($long, $count)}.untyped
          case Shift.RotateRight => '{java.lang.Long.rotateRight($long, $count)}.untyped

      case _ =>
        term

  private def plural(kind: Kind): Text = kind match
    case Kind.Bytes   => "bytes".tt
    case Kind.Shorts  => "shorts".tt
    case Kind.Ints    => "ints".tt
    case Kind.Longs   => "longs".tt
    case Kind.Floats  => "floats".tt
    case Kind.Doubles => "doubles".tt

  // A whole number as an element of a kind.
  def integral(kind: Kind, value: Long)(using Quotes): Term = kind match
    case Kind.Bytes   => Expr(value.toByte).term
    case Kind.Shorts  => Expr(value.toShort).term
    case Kind.Ints    => Expr(value.toInt).term
    case Kind.Longs   => Expr(value).term
    case Kind.Floats  => Expr(value.toFloat).term
    case Kind.Doubles => Expr(value.toDouble).term

  // The primitive which a type is underneath, and whether it is ordered as unsigned numbers
  // are, if it has a `Broadcastable` instance to say so. The instance is looked for by each
  // form and order it could have, so that what is learnt does not depend on how exactly the
  // type of the one which is found has been kept.
  private def broadcast(lane: Type)(using Quotes): Optional[(Kind, Boolean)] =
    lane.absolve match
      case '[lane] =>
        def has[instance: Lucid]: Boolean = Expr.summon[instance].isDefined

        // A type of bit patterns is of no order, and is kept as unsigned since it has to be
        // one or the other: nothing in a loop over such lanes is ordered.
        if has[lane is Broadcastable.Bitwise in Byte] then (Kind.Bytes, true)
        else if has[lane is Broadcastable.Bitwise in Short] then (Kind.Shorts, true)
        else if has[lane is Broadcastable.Bitwise in Int] then (Kind.Ints, true)
        else if has[lane is Broadcastable.Bitwise in Long] then (Kind.Longs, true)
        else if has[lane is Broadcastable.Unsigned in Byte] then (Kind.Bytes, true)
        else if has[lane is Broadcastable.Unsigned in Short] then (Kind.Shorts, true)
        else if has[lane is Broadcastable.Unsigned in Int] then (Kind.Ints, true)
        else if has[lane is Broadcastable.Unsigned in Long] then (Kind.Longs, true)
        else if has[lane is Broadcastable.Signed in Byte] then (Kind.Bytes, false)
        else if has[lane is Broadcastable.Signed in Short] then (Kind.Shorts, false)
        else if has[lane is Broadcastable.Signed in Int] then (Kind.Ints, false)
        else if has[lane is Broadcastable.Signed in Long] then (Kind.Longs, false)
        else if has[lane is Broadcastable.Signed in Float] then (Kind.Floats, false)
        else if has[lane is Broadcastable.Signed in Double] then (Kind.Doubles, false)
        else Unset

  // The least or the greatest element of a kind: of unsigned whole numbers, nought and the
  // one whose every bit is set.
  def extremity(kind: Kind, greatest: Boolean, unsigned: Boolean = false)(using Quotes): Term =
    if unsigned && !floating(kind) then integral(kind, if greatest then -1 else 0)
    else signedExtremity(kind, greatest)

  private def signedExtremity(kind: Kind, greatest: Boolean)(using Quotes): Term = kind match
    case Kind.Bytes   => integral(kind, if greatest then 127 else -128)
    case Kind.Shorts  => integral(kind, if greatest then 32767 else -32768)
    case Kind.Ints    => integral(kind, if greatest then Int.MaxValue else Int.MinValue)
    case Kind.Longs   => integral(kind, if greatest then Long.MaxValue else Long.MinValue)

    case Kind.Floats =>
      if greatest then '{Float.PositiveInfinity}.term else '{Float.NegativeInfinity}.term

    case Kind.Doubles =>
      if greatest then '{Double.PositiveInfinity}.term else '{Double.NegativeInfinity}.term

  // The reductions which a loop gives: those its lambda named, without the counts which
  // follow them.
  private def shown(plan: Plan): List[Reduction] =
    def recur(reductions: List[Reduction], left: Int): List[Reduction] = reductions match
      case head :: tail if left > 0 => head :: recur(tail, left - 1)
      case _                        => List()

    recur(plan.reductions, plan.visible)

  private def operands[element: Lucid](plan: Plan)(using Quotes): List[Expr[element]] =
    plan.constants.to[List].map(_.narrow[element].expr)

  // What a backend generates. It is read from the type of the backend in scope, which has to
  // be one of the three which `simdBackends` has: a loop is compiled where it is written, so
  // a backend which is known only when the loop runs could not have decided its code. Where
  // no vector kernel can be generated, which is everywhere but a JVM, the backend which
  // adapts has only the sequential one to choose, and the one which is the Vector API is
  // refused.
  private def dispatch(backend: Expr[SimdBackend])(using Quotes): Dispatch =
    val term: Term = strip(backend.untyped)

    if term.tpe <:< Type[SimdBackend.Soundness] then Dispatch.Sequential
    else if term.tpe <:< Type[SimdBackend.Adaptive]
    then if Vectors.generated then Dispatch.Adaptive else Dispatch.Sequential
    else if term.tpe <:< Type[SimdBackend.JdkIncubatorVector] then
      if Vectors.generated then Dispatch.Vector else
        val message =
          m"""
            the Vector API is part of the JVM alone: a loop for another platform is compiled
            with `simdBackends.adaptiveSimd` or `simdBackends.soundnessSimd`
          """

        halt(151, 10, message, term.position)
    else
      val message =
        m"""
          a loop is compiled for its backend where it is written, so the backend must be one
          of `simdBackends.adaptiveSimd`, `simdBackends.jdkIncubatorVector` and
          `simdBackends.soundnessSimd`, and not one which is known only when the loop runs
        """

      halt(151, 10, message, term.position)

  // The kernel which a loop runs. The vector one is the body of a class of its own, which is
  // loaded only when it runs. Where the backend has generated both, the vector one runs if
  // the Vector API was found when the first loop ran and there is at least a vector's worth
  // to do, and the sequential one otherwise. A loop which packs the elements it keeps runs
  // one at a time unless `Engine.packing` says its vectors are those `Packing` has shuffles
  // for, since bringing the kept elements of a vector together is an instruction which only
  // some processors have, and where it is not one it is far slower than not using vectors at
  // all; and a loop which keeps a running total always runs one at a time.
  private def chosen[result: Lucid](plan: Plan, length: Expr[Int])
    ( kernel: Boolean => Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    // A running total carries from each element to the next, so a vector of them is made in
    // as many steps as its width has bits, which is slower than one element at a time.
    def carried(extras: List[Extra]): Boolean = extras match
      case Extra.Running(_) :: _ => true
      case _ :: tail             => carried(tail)
      case _                     => false

    def vectors: Expr[result] =
      ' {
          // It captures what the loop does: the arrays it stores into, now that they are lent
          // inline, where they were the parameters of a lambda.
          val vectors: phalanx.internal.Kernel[result]^ = new phalanx.internal.Kernel[result]:
            def run(): result = ${kernel(true)}

          vectors.run()
        }

    // A table is looked up in a vector of sixteen lanes or more, which a loop whose collections
    // are of several kinds need not have.
    val narrow: Boolean = mixed(plan) && (!Vectors.widths || !plan.tables.nil)

    if narrow then kernel(false) else plan.dispatch match
      case Dispatch.Sequential => kernel(false)
      case Dispatch.Vector     => vectors

      case Dispatch.Adaptive =>
        if carried(plan.extras) then kernel(false)
        else if packing(plan) then
          // The kept elements are brought together by a shuffle looked up for the vector's
          // mask. Measured on vectors of 128 bits, that is about twice as quick as one at a
          // time for bytes and shorts, of which a shuffle moves eight, and no quicker for
          // ints, of which it moves four; so only loops of bytes or of shorts take it.
          val suited: Boolean =
            !mixed(plan) && !grouping(plan) && (plan.kind == Kind.Bytes || plan.kind == Kind.Shorts)

          if !suited then kernel(false)
          else '{if Engine.packing && $length >= 16 then $vectors else ${kernel(false)}}
        else '{if Engine.vectorized && $length >= 16 then $vectors else ${kernel(false)}}

  def loop(marker: Expr[Any], backend: Expr[SimdBackend]): Macro[Any] =
    val found: Plan = plan(strip(marker.untyped), false, dispatch(backend))

    // The type of what the loop gives, if its elements are of a type.
    def yielded[element: Lucid]: Type =
      val results: List[Type] = shown(found).map(resultType[element])

      if found.tuple then Type.tuple(results*) else results match
        case head :: _ => head
        case _         => Type[Unit]

    // The loop is compiled over the primitive which its elements are. If their type is a
    // `Broadcastable` one, which is that primitive when the loop runs, what the loop gives is
    // of the primitive, and is given as what it would be of the type.
    element(found.kind).absolve match
      case '[element] =>
        // A swept lane leaves the loop in a `Swept`, since the type of a frozen array
        // cannot be named to the lenders the loop runs inside.
        if found.swept.present then
          val swept: Expr[phalanx.internal.Swept[element]] =
            assemble[element, phalanx.internal.Swept[element]](found)

          found.lane.lay('{$swept.array}.untyped.narrow[Any]): lane =>
            lane.absolve match
              case '[lane] =>
                '{scala.Universal.cast[Array[lane]^{}]($swept.array)}.untyped.narrow[Any]

        else if found.located.present then
          '{${assemble[element, phalanx.internal.Located](found)}.array}.untyped.narrow[Any]
        else if found.charted.present then
          '{${assemble[element, phalanx.internal.Charted](found)}.array}.untyped.narrow[Any]
        else
          yielded[element].absolve match
            case '[result] =>
              val made: Expr[result] = assemble[element, result](found)

              found.lane.lay(made.term): lane =>
                lane.absolve match
                  case '[lane] => yielded[lane].absolve match
                    case '[typed] => '{scala.Universal.cast[typed]($made)}.untyped.narrow[Any]

  // A duct whose every step is one loop: over as many elements as its input holds and its
  // output has room for, each element of the output made from the one at the same place in
  // the input. The operands from outside the lambda are evaluated before each of those loops,
  // as they are before any other.
  //
  // The loop is an `internal.Loop`, a class of its own, which is given the arrays of each step
  // and so holds none: the vector one where the Vector API was found, which is the only case
  // in which its class is loaded, and otherwise the sequential one.
  def duct(lambda: Expr[Any], backend: Expr[SimdBackend]): Macro[Any] =
    val found: Plan = plan(strip(lambda.untyped), true, dispatch(backend))

    def loop(vector: Boolean): Expr[phalanx.internal.Loop] =
      ' {
          new phalanx.internal.Loop:
            def run
              ( input:       scala.Array[Byte],
                origin:      Int,
                output:      scala.Array[Byte]^,
                destination: Int,
                length:      Int )
            :   Unit =

              $ {
                  lets[Byte, Unit](operands[Byte](found)): constants =>
                    kernel[Byte, Unit]
                      ( found,
                        Sequence('input.untyped, 'output.untyped),
                        Sequence(Unset, 'output.untyped),
                        Sequence('origin, 'destination),
                        'length,
                        constants.to[Sequence],
                        vector )
                }
        }

    val made = found.dispatch match
      case Dispatch.Sequential => '{phalanx.internal.Stage(${loop(false)})}
      case Dispatch.Vector     => '{phalanx.internal.Stage(${loop(true)})}

      case Dispatch.Adaptive =>
        ' {
            if Engine.vectorized then phalanx.internal.Stage(${loop(true)})
            else phalanx.internal.Stage(${loop(false)})
          }

    made.term

  private def resultType[element: Lucid](reduction: Reduction)(using Quotes): Type =
    reduction match
      case Reduction.Sum(_)         => Type[element]
      case Reduction.Combined(_, _) => Type[element]
      case Reduction.Minimum(_)     => Type[Optional[element]]
      case Reduction.Maximum(_)     => Type[Optional[element]]
      case Reduction.Count(_)       => Type[Int]
      case Reduction.Exists(_)      => Type[Boolean]
      case Reduction.Forall(_)      => Type[Boolean]
      case Reduction.First(_)       => Type[Optional[Ordinal]]
      case Reduction.Last(_)        => Type[Optional[Ordinal]]

  // The pieces of generated code: a value bound once, several of them, a variable, and a
  // sequence of statements.
  def let[value: Lucid, result: Lucid](value: Expr[value])(body: Expr[value] => Expr[result])
    ( using Quotes )
  :   Expr[result] =

    ' {
        val bound: value = $value
        ${body('bound)}
      }

  def lets[value: Lucid, result: Lucid](values: List[Expr[value]])
    ( body: List[Expr[value]] => Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    values match
      case head :: tail =>
        def remainder(bound: Expr[value]): Expr[result] = lets(tail): rest => body(bound :: rest)
        let(head)(remainder)

      case _ =>
        body(List())

  def variable[value: Lucid, result: Lucid](initial: Expr[value])
    ( body: Variable[value] => Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    ' {
        var cell: value = $initial

        $ {
            def assign(value: Expr[value]): Expr[Unit] =
              Term.Assign('cell.term.underlying, value.term).narrow[Unit].expr

            body(Variable('cell, assign))
          }
      }

  def sequence(statements: List[Expr[Unit]])(using Quotes): Expr[Unit] = statements match
    case head :: tail =>
      ' {
          $head
          ${sequence(tail)}
        }

    case _ =>
      '{()}

  // A variable which a reduction accumulates in. One which holds a count or a place is an
  // `Int`, and is read and assigned as one. One which holds a sum, or a least or a greatest
  // element, is of the type which is wide enough for the kind of the loop, and is read and
  // assigned as a term of that type.
  class Accumulator(variable: Variable[Any], val tpe: Type):
    def count: Expr[Int] = scala.Universal.cast[Expr[Int]](variable.read)
    def put(value: Expr[Int]): Expr[Unit] = variable.assign(value)
    def held(using Quotes): Term = variable.read.untyped
    def hold(value: Term)(using Quotes): Expr[Unit] = variable.assign(value.narrow[Any].expr)

  // Several accumulators, each with its first value and its type.
  private def accumulating[result: Lucid](initials: List[(Term, Type)])
    ( body: Sequence[Accumulator] => Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    initials match
      case (initial, tpe) :: tail =>
        tpe.absolve match
          case '[value] =>
            variable[value, result](initial.narrow[value].expr): cell =>
              accumulating(tail): rest =>
                body(Accumulator(scala.Universal.cast[Variable[Any]](cell), tpe) +: rest)

      case _ =>
        body(Sequence())

  // What each reduction's accumulator holds before the first element.
  private def initials(plan: Plan)(using Quotes): List[(Term, Type)] =
    def initial(reduction: Reduction): (Term, Type) = reduction match
      case Reduction.Sum(_) =>
        (widened(plan.kind, integral(plan.kind, 0)), wide(plan.kind))

      case Reduction.Combined(operator, _) =>
        (widened(plan.kind, integral(plan.kind, identity(operator))), wide(plan.kind))

      case Reduction.Minimum(_) =>
        ( ranked(plan.kind, plan.unsigned, extremity(plan.kind, true, plan.unsigned)),
          wide(plan.kind) )

      case Reduction.Maximum(_) =>
        ( ranked(plan.kind, plan.unsigned, extremity(plan.kind, false, plan.unsigned)),
          wide(plan.kind) )

      case Reduction.Count(_)  => ('{0}.untyped, Type[Int])
      case Reduction.Exists(_) => ('{0}.untyped, Type[Int])
      case Reduction.Forall(_) => ('{0}.untyped, Type[Int])
      case Reduction.First(_)  => ('{-1}.untyped, Type[Int])
      case Reduction.Last(_)   => ('{-1}.untyped, Type[Int])

    // A running total begins at nought, and is kept as an element.
    def totals(extras: List[Extra]): List[(Term, Type)] = extras match
      case Extra.Running(_) :: tail => (integral(plan.kind, 0), element(plan.kind)) :: totals(tail)
      case _ :: tail                => totals(tail)
      case _                        => List()

    plan.reductions.map(initial) + totals(plan.extras)

  // The place, among a loop's variables, of the one which the running total at some place
  // among its extras is kept in: they follow those of the reductions, in order.
  def tally(plan: Plan, slot: Int): Int =
    def before(extras: List[Extra], left: Int, count: Int): Int = extras match
      case Extra.Running(_) :: tail if left > 0 => before(tail, left - 1, count + 1)
      case _ :: tail if left > 0                => before(tail, left - 1, count)
      case _                                    => count

    // A loop has a few reductions, and they are counted once for each running total.
    import dysasymptotics.linearSize

    plan.reductions.size + before(plan.extras, slot, 0)

  // The lanes a plan reads, so that no element is loaded which nothing uses.
  def used(plan: Plan): List[Int] =
    var found: List[Int] = List()

    def read(value: Value): Unit = value match
      case Value.Element(lane) =>
        found = lane :: found

      case Value.Constant(_) =>
        ()

      case Value.Extra(_) =>
        ()

      case Value.Shifted(_, inner, _) =>
        read(inner)

      case Value.Binary(_, left, right) =>
        read(left)
        read(right)

      case Value.Negation(inner) =>
        read(inner)

      case Value.Complement(inner) =>
        read(inner)

      case Value.Absolute(inner) =>
        read(inner)

      case Value.Blend(test, affirmative, negative) =>
        tested(test)
        read(affirmative)
        read(negative)

      case Value.Filtered(inner, condition) =>
        read(inner)
        tested(condition)

    def tested(condition: Condition): Unit = condition match
      case Condition.Compare(_, left, right) =>
        read(left)
        read(right)

      case Condition.Conjunction(left, right) =>
        tested(left)
        tested(right)

      case Condition.Disjunction(left, right) =>
        tested(left)
        tested(right)

      case Condition.Inversion(inner) =>
        tested(inner)

    plan.stores.each: store =>
      read(store.value)
      store.condition.let(tested(_))

    plan.located.let(_.condition).let(tested(_))
    plan.charted.let(_.condition).let(tested(_))

    plan.extras.each:
      case Extra.Lookup(_, index) => read(index)
      case Extra.Running(value)   => read(value)
      case Extra.Local(value)     => read(value)
      case _                      => ()

    plan.reductions.each:
      case Reduction.Sum(inner)         => read(inner)
      case Reduction.Combined(_, inner) => read(inner)
      case Reduction.Minimum(inner)     => read(inner)
      case Reduction.Maximum(inner)     => read(inner)
      case Reduction.Count(inner)       => tested(inner)
      case Reduction.Exists(inner)      => tested(inner)
      case Reduction.Forall(inner)      => tested(inner)
      case Reduction.First(inner)       => tested(inner)
      case Reduction.Last(inner)        => tested(inner)

    found

  // Whether the loop must go on: always, if it stores anything or accumulates over every
  // element, and otherwise only until each of its searches is settled.
  def continuing(plan: Plan, accumulators: Sequence[Accumulator])(using Quotes)
  :   Optional[Expr[Boolean]] =

    def recur(reductions: List[Reduction], accumulators: List[Accumulator])
    :   Optional[Expr[Boolean]] =

      (reductions, accumulators) match
        case (reduction :: reductions, accumulator :: accumulators) =>
          val unsettled: Optional[Expr[Boolean]] = reduction match
            case Reduction.Exists(_) => '{${accumulator.count} == 0}
            case Reduction.Forall(_) => '{${accumulator.count} == 0}
            case Reduction.First(_)  => '{${accumulator.count} < 0}
            case _                   => Unset

          unsettled.let: unsettled =>
            recur(reductions, accumulators).let: rest => '{$unsettled || $rest}

        case _ =>
          '{false}

    if !plan.stores.nil || plan.reductions.nil then Unset
    else recur(plan.reductions, accumulators.to[List])

  // The definitions of the lanes and the extras, made in turn, as the statements of one block
  // before its result: as many nested blocks as a loop has lanes and `val`s would be deeper
  // than the compiler goes.
  def flat(made: List[Statement], result: Expr[Unit])(using Quotes): Expr[Unit] =
    Term.Block(reversed(made, List()), result.untyped).narrow[Unit].expr

  // A new `val` for each of a list of values, to be the statements of one block.
  def locally[value: Lucid](values: List[Expr[value]], index: Int)(using Quotes)
  :   List[Definition.Val] =

    values match
      case head :: tail =>
        Definition.Val(s"lane$index".tt, Type[value], head.untyped) :: locally(tail, index + 1)

      case _ =>
        List()

  def reversed[entry](entries: List[entry], done: List[entry]): List[entry] = entries match
    case head :: tail => reversed(tail, head :: done)
    case _            => done

  // A position, as a value of a kind: it wraps, or is rounded, as any number that large is
  // when it is made one of that kind.
  def positional(kind: Kind, position: Expr[Int])(using Quotes): Term = kind match
    case Kind.Bytes   => '{$position.toByte}.untyped
    case Kind.Shorts  => '{$position.toShort}.untyped
    case Kind.Ints    => position.untyped
    case Kind.Longs   => '{$position.toLong}.untyped
    case Kind.Floats  => '{$position.toFloat}.untyped
    case Kind.Doubles => '{$position.toDouble}.untyped

  // The arithmetic of one element. An operator is the elements' own, found as the compiler
  // would find it; for bytes and shorts, whose arithmetic is that of `Int`, what it gives is
  // brought back to their width, which is how the lanes of a vector wrap.
  def narrowed[element: Lucid](kind: Kind, term: Term)(using Quotes): Expr[element] =
    val made: Term = kind match
      case Kind.Bytes  => '{${term.narrow[Int].expr}.toByte}.untyped
      case Kind.Shorts => '{${term.narrow[Int].expr}.toShort}.untyped
      case _           => term

    made.narrow[element].expr

  // An element as a value of the type its kind is accumulated in.
  def widened(kind: Kind, term: Term)(using Quotes): Term = kind match
    case Kind.Bytes  => '{${term.narrow[Byte].expr}.toInt}.untyped
    case Kind.Shorts => '{${term.narrow[Short].expr}.toInt}.untyped
    case _           => term

  // The kind of the elements of a kernel's lane of some number, and whether they are
  // unsigned: those of its collection, or, of a lane which the loop has made for what it
  // sweeps, those the loop works in.
  def laneKind(plan: Plan, lane: Int): (Kind, Boolean) =
    def recur(binders: List[Binder], index: Int): (Kind, Boolean) = binders match
      case head :: tail => if index == 0 then (head.kind, head.unsigned) else recur(tail, index - 1)
      case _            => (plan.kind, plan.unsigned)

    recur(plan.binders, lane)

  // How many elements the collection of a lane gives the loop at each position.
  def stride(plan: Plan, lane: Int): Int =
    def recur(binders: List[Binder], index: Int): Int = binders match
      case head :: tail => if index == 0 then head.stride else recur(tail, index - 1)
      case _            => 1

    recur(plan.binders, lane)

  // Whether the collection of a lane is an `Offheap`, and not one which lends an array.
  def foreign(plan: Plan, lane: Int): Boolean =
    def recur(binders: List[Binder], index: Int): Boolean = binders match
      case head :: tail => if index == 0 then head.foreign else recur(tail, index - 1)
      case _            => false

    recur(plan.binders, lane)

  // The object whose `load8`, `store8` and the rest read and write what stands for the
  // collection of a lane: an array, or an `Offheap`.
  def reader(plan: Plan, lane: Int)(using Quotes): Term =
    if foreign(plan, lane) then '{phalanx.internal.offheap}.untyped else '{phalanx.internal}.untyped

  // Whether a loop takes any of its collections a group at a time.
  def grouping(plan: Plan): Boolean =
    def recur(binders: List[Binder]): Boolean = binders match
      case head :: tail => head.stride > 1 || recur(tail)
      case _            => false

    recur(plan.binders)

  // Whether any collection of a loop is of another kind than the loop works in.
  // Whether a loop packs the elements it keeps, as a swept filter does.
  def packing(plan: Plan): Boolean =
    def recur(stores: List[Store]): Boolean = stores match
      case head :: tail => head.packed.present || recur(tail)
      case _            => false

    recur(plan.stores)

  def mixed(plan: Plan): Boolean =
    def recur(binders: List[Binder]): Boolean = binders match
      case head :: tail => head.kind != plan.kind || recur(tail)
      case _            => false

    recur(plan.binders)

  // A value of one kind as the value of another which its conversion gives: what `toInt` and
  // the rest give of a primitive, which is what the vector instructions give too. An
  // unsigned whole number is converted as the number it stands for. To a float or a double,
  // an unsigned int or long is converted as the signed number with its bits, and then, if
  // that was negative, put right by adding the two to the power of its width which it is
  // short by: the instructions have no other way, and the two kernels must agree to the last
  // bit.
  def converted(from: Kind, unsigned: Boolean, to: Kind, term: Term)(using Quotes): Term =
    // Every whole number is a long, from which it is narrowed or made a float as it would
    // have been from the type it was.
    def whole(wide: Expr[Long]): Term = to match
      case Kind.Bytes   => '{$wide.toByte}.untyped
      case Kind.Shorts  => '{$wide.toShort}.untyped
      case Kind.Ints    => '{$wide.toInt}.untyped
      case Kind.Longs   => wide.untyped
      case Kind.Floats  => '{$wide.toFloat}.untyped
      case Kind.Doubles => '{$wide.toDouble}.untyped

    if from == to then term else from match
      case Kind.Bytes =>
        val byte = term.narrow[Byte].expr
        whole(if unsigned then '{$byte & 0xffL} else '{$byte.toLong})

      case Kind.Shorts =>
        val short = term.narrow[Short].expr
        whole(if unsigned then '{$short & 0xffffL} else '{$short.toLong})

      case Kind.Ints =>
        val int = term.narrow[Int].expr

        if !unsigned then whole('{$int.toLong}) else to match
          case Kind.Floats =>
            val righted =
              ' {
                  val signed: Float = $int.toFloat
                  if $int < 0 then signed + 4294967296.0f else signed
                }

            righted.untyped

          case Kind.Doubles =>
            '{$int.toDouble + (if $int < 0 then 4294967296.0 else 0.0)}.untyped

          case _ =>
            whole('{$int & 0xffffffffL})

      case Kind.Longs =>
        val long = term.narrow[Long].expr

        if !unsigned then whole(long) else to match
          case Kind.Floats =>
            val righted =
              ' {
                  val signed: Float = $long.toFloat
                  if $long < 0L then signed + 18446744073709551616.0f else signed
                }

            righted.untyped

          case Kind.Doubles =>
            val righted =
              ' {
                  val signed: Double = $long.toDouble
                  if $long < 0L then signed + 18446744073709551616.0 else signed
                }

            righted.untyped

          case _ =>
            whole(long)

      case Kind.Floats =>
        val float = term.narrow[Float].expr

        to match
          case Kind.Bytes   => '{$float.toInt.toByte}.untyped
          case Kind.Shorts  => '{$float.toInt.toShort}.untyped
          case Kind.Ints    => '{$float.toInt}.untyped
          case Kind.Longs   => '{$float.toLong}.untyped
          case Kind.Floats  => term
          case Kind.Doubles => '{$float.toDouble}.untyped

      case Kind.Doubles =>
        val double = term.narrow[Double].expr

        to match
          case Kind.Bytes   => '{$double.toInt.toByte}.untyped
          case Kind.Shorts  => '{$double.toInt.toShort}.untyped
          case Kind.Ints    => '{$double.toInt}.untyped
          case Kind.Longs   => '{$double.toLong}.untyped
          case Kind.Floats  => '{$double.toFloat}.untyped
          case Kind.Doubles => term

  // An element as a value which can be compared, and accumulated as a least or a greatest,
  // with the comparisons of its accumulated type: itself, widened, if it is signed. An
  // unsigned byte or short is the number it stands for, which an `Int` has room for; an
  // unsigned int or long has its top bit turned, which puts the numbers with it set above
  // those without, as they are.
  def ranked(kind: Kind, unsigned: Boolean, term: Term)(using Quotes): Term =
    if !unsigned then widened(kind, term) else kind match
      case Kind.Bytes  => '{${term.narrow[Byte].expr} & 0xff}.untyped
      case Kind.Shorts => '{${term.narrow[Short].expr} & 0xffff}.untyped
      case Kind.Ints   => '{${term.narrow[Int].expr} ^ Int.MinValue}.untyped
      case Kind.Longs  => '{${term.narrow[Long].expr} ^ Long.MinValue}.untyped
      case _           => term

  // The element which a ranked value was made from.
  def unranked[element: Lucid](kind: Kind, unsigned: Boolean, term: Term)(using Quotes)
  :   Expr[element] =

    if !unsigned then narrowed[element](kind, term) else kind match
      case Kind.Ints  => '{${term.narrow[Int].expr} ^ Int.MinValue}.untyped.narrow[element].expr
      case Kind.Longs => '{${term.narrow[Long].expr} ^ Long.MinValue}.untyped.narrow[element].expr
      case _          => narrowed[element](kind, term)

  // What a bitwise reduction begins at, which changes nothing it is combined with: every bit
  // set, for `&`, and none, for `|` and `^`.
  def identity(operator: Operator): Long = if operator == Operator.And then -1L else 0L

  // The name of the method which a bitwise reduction combines two accumulated values with.
  def symbol(operator: Operator): Text = operator match
    case Operator.And => "&".tt
    case Operator.Or  => "|".tt
    case _            => "^".tt

  // The lesser or the greater of two accumulated values, as `Math.min` and `Math.max` have
  // it, which is how the vector instructions have it too.
  def extreme(kind: Kind, greater: Boolean, left: Term, right: Term)(using Quotes): Term =
    kind match
      case Kind.Bytes | Kind.Shorts | Kind.Ints =>
        val (first, second) = (left.narrow[Int].expr, right.narrow[Int].expr)

        if greater then '{Math.max($first, $second)}.untyped
        else '{Math.min($first, $second)}.untyped

      case Kind.Longs =>
        val (first, second) = (left.narrow[Long].expr, right.narrow[Long].expr)

        if greater then '{Math.max($first, $second)}.untyped
        else '{Math.min($first, $second)}.untyped

      case Kind.Floats =>
        val (first, second) = (left.narrow[Float].expr, right.narrow[Float].expr)

        if greater then '{Math.max($first, $second)}.untyped
        else '{Math.min($first, $second)}.untyped

      case Kind.Doubles =>
        val (first, second) = (left.narrow[Double].expr, right.narrow[Double].expr)

        if greater then '{Math.max($first, $second)}.untyped
        else '{Math.min($first, $second)}.untyped

  // The sum or difference of two elements which stops at the ends of the range of the element's
  // width, signed or unsigned as the operator is, instead of wrapping. It is worked out in a
  // wider type where there is one, and from the signs of the operands and the result where
  // there is not. The operands are widened, as `widened` makes them: a byte or a short is an
  // `Int`.
  def saturated(kind: Kind, operator: Operator, left: Term, right: Term)(using Quotes): Term =
    def clamped(low: Expr[Int], high: Expr[Int], value: Expr[Int]): Expr[Int] =
      '{Math.min($high, Math.max($low, $value))}

    kind match
      case Kind.Bytes | Kind.Shorts =>
        val bits = if kind == Kind.Bytes then 8 else 16
        val (first, second) = (left.narrow[Int].expr, right.narrow[Int].expr)
        val mask: Expr[Int] = Expr((1 << bits) - 1)
        val top: Expr[Int] = Expr((1 << (bits - 1)) - 1)
        val bottom: Expr[Int] = Expr(-(1 << (bits - 1)))

        val made: Expr[Int] = operator match
          case Operator.SaturatingAdd      => clamped(bottom, top, '{$first + $second})
          case Operator.SaturatingSubtract => clamped(bottom, top, '{$first - $second})

          case Operator.UnsignedSaturatingAdd =>
            clamped('{0}, mask, '{($first & $mask) + ($second & $mask)})

          case _ =>
            clamped('{0}, mask, '{($first & $mask) - ($second & $mask)})

        made.untyped

      case Kind.Ints =>
        val (first, second) = (left.narrow[Int].expr, right.narrow[Int].expr)

        val made: Expr[Long] = operator match
          case Operator.SaturatingAdd =>
            '{Math.min(Int.MaxValue.toLong, Math.max(Int.MinValue.toLong, $first.toLong + $second))}

          case Operator.SaturatingSubtract =>
            '{Math.min(Int.MaxValue.toLong, Math.max(Int.MinValue.toLong, $first.toLong - $second))}

          case Operator.UnsignedSaturatingAdd =>
            '{Math.min(0xffffffffL, ($first & 0xffffffffL) + ($second & 0xffffffffL))}

          case _ =>
            '{Math.max(0L, ($first & 0xffffffffL) - ($second & 0xffffffffL))}

        '{$made.toInt}.untyped

      case _ =>
        val (first, second) = (left.narrow[Long].expr, right.narrow[Long].expr)

        val made: Expr[Long] = operator match
          case Operator.SaturatingAdd =>
            ' {
                val sum = $first + $second

                if (($first ^ sum) & ($second ^ sum)) < 0
                then (if $first < 0 then Long.MinValue else Long.MaxValue)
                else sum
              }

          case Operator.SaturatingSubtract =>
            ' {
                val difference = $first - $second

                if (($first ^ $second) & ($first ^ difference)) < 0
                then (if $first < 0 then Long.MinValue else Long.MaxValue)
                else difference
              }

          case Operator.UnsignedSaturatingAdd =>
            ' {
                val sum = $first + $second
                if java.lang.Long.compareUnsigned(sum, $first) < 0 then -1L else sum
              }

          case _ =>
            '{if java.lang.Long.compareUnsigned($first, $second) < 0 then 0L else $first - $second}

        made.untyped

  private def negated[element: Lucid](kind: Kind, value: Expr[element])(using Quotes)
  :   Expr[element] =

    val term: Term = value.untyped

    val made: Term = kind match
      case Kind.Bytes   => '{-${term.narrow[Byte].expr}}.untyped
      case Kind.Shorts  => '{-${term.narrow[Short].expr}}.untyped
      case Kind.Ints    => '{-${term.narrow[Int].expr}}.untyped
      case Kind.Longs   => '{-${term.narrow[Long].expr}}.untyped
      case Kind.Floats  => '{-${term.narrow[Float].expr}}.untyped
      case Kind.Doubles => '{-${term.narrow[Double].expr}}.untyped

    narrowed[element](kind, made)

  private def complemented[element: Lucid](kind: Kind, value: Expr[element])(using Quotes)
  :   Expr[element] =

    val term: Term = value.untyped

    val made: Term = kind match
      case Kind.Bytes  => '{~${term.narrow[Byte].expr}}.untyped
      case Kind.Shorts => '{~${term.narrow[Short].expr}}.untyped
      case Kind.Ints   => '{~${term.narrow[Int].expr}}.untyped
      case _           => '{~${term.narrow[Long].expr}}.untyped

    narrowed[element](kind, made)

  private def scalar[element: Lucid]
    ( kind: Kind, value: Value, lanes: Sequence[Expr[element]], constants: Sequence[Expr[element]] )
    ( using Quotes )
  :   Expr[element] =

    value match
      case Value.Element(lane)   => lanes.at(lane.z).or(unplanned)
      case Value.Constant(index) => constants.at(index.z).or(unplanned)
      case Value.Extra(slot)     => lanes.at((lanes.size - 1 - slot).z).or(unplanned)

      case Value.Shifted(shift, inner, places) =>
        shifted(kind, shift, scalar(kind, inner, lanes, constants).untyped, places)
        . narrow[element].expr

      case Value.Binary(operator, left0, right0) =>
        val left = scalar(kind, left0, lanes, constants).untyped
        val right = scalar(kind, right0, lanes, constants).untyped

        def called(name: Text): Expr[element] = narrowed[element](kind, left.call(name)(right))

        operator match
          case Operator.Add      => called("+".tt)
          case Operator.Subtract => called("-".tt)
          case Operator.Multiply => called("*".tt)
          case Operator.Divide   => called("/".tt)
          case Operator.And      => called("&".tt)
          case Operator.Or       => called("|".tt)
          case Operator.Xor      => called("^".tt)

          case Operator.Least | Operator.Greatest =>
            val greater = operator == Operator.Greatest
            val extremum = extreme(kind, greater, widened(kind, left), widened(kind, right))
            narrowed[element](kind, extremum)

          case Operator.UnsignedLeast | Operator.UnsignedGreatest =>
            val greater = operator == Operator.UnsignedGreatest
            val ranks = (ranked(kind, true, left), ranked(kind, true, right))
            unranked[element](kind, true, extreme(kind, greater, ranks(0), ranks(1)))

          case _ =>
            val made = saturated(kind, operator, widened(kind, left), widened(kind, right))
            narrowed[element](kind, made)

      case Value.Absolute(inner) =>
        val element = scalar(kind, inner, lanes, constants)
        val positive = widened(kind, element.untyped)
        val negative = widened(kind, negated(kind, element).untyped)
        narrowed[element](kind, extreme(kind, true, positive, negative))

      case Value.Negation(inner) =>
        negated(kind, scalar(kind, inner, lanes, constants))

      case Value.Complement(inner) =>
        complemented(kind, scalar(kind, inner, lanes, constants))

      case Value.Blend(condition, affirmative, negative) =>
        ' {
            if ${test(kind, condition, lanes, constants)}
            then ${scalar(kind, affirmative, lanes, constants)}
            else ${scalar(kind, negative, lanes, constants)}
          }

      // Whether the element is there is for whatever reduces or stores it to say.
      case Value.Filtered(inner, _) =>
        scalar(kind, inner, lanes, constants)

  private def test[element: Lucid]
    ( kind:      Kind,
      condition: Condition,
      lanes:     Sequence[Expr[element]],
      constants: Sequence[Expr[element]] )
    ( using Quotes )
  :   Expr[Boolean] =

    condition match
      case Condition.Compare(comparison, left0, right0) =>
        val left = scalar(kind, left0, lanes, constants).untyped
        val right = scalar(kind, right0, lanes, constants).untyped

        def signed(name: Text): Expr[Boolean] = left.call(name)(right).narrow[Boolean].expr

        // Unsigned elements are compared as the values they rank as.
        def ranking(name: Text): Expr[Boolean] =
          ranked(kind, true, left).call(name)(ranked(kind, true, right)).narrow[Boolean].expr

        comparison match
          case Comparison.Equal          => signed("==".tt)
          case Comparison.Unequal        => signed("!=".tt)
          case Comparison.Less           => signed("<".tt)
          case Comparison.LessOrEqual    => signed("<=".tt)
          case Comparison.Greater        => signed(">".tt)
          case Comparison.GreaterOrEqual => signed(">=".tt)
          case Comparison.Lower          => ranking("<".tt)
          case Comparison.LowerOrEqual   => ranking("<=".tt)
          case Comparison.Higher         => ranking(">".tt)
          case Comparison.HigherOrEqual  => ranking(">=".tt)

      case Condition.Conjunction(left, right) =>
        '{${test(kind, left, lanes, constants)} && ${test(kind, right, lanes, constants)}}

      case Condition.Disjunction(left, right) =>
        '{${test(kind, left, lanes, constants)} || ${test(kind, right, lanes, constants)}}

      case Condition.Inversion(inner) =>
        '{!${test(kind, inner, lanes, constants)}}

  // One element's worth of the loop: load what is read, work out everything which is to be
  // stored before storing any of it, so that every lane is the element which was loaded, and
  // then accumulate.
  private def iteration[element: Lucid]
    ( plan:         Plan,
      arrays:       Sequence[Term],
      targets:      Sequence[Optional[Term]],
      offsets:      Sequence[Expr[Int]],
      length:       Expr[Int],
      constants:    Sequence[Expr[element]],
      accumulators: Sequence[Accumulator],
      index:        Expr[Int],
      base:         Expr[Int] )
    ( using Quotes )
  :   Expr[Unit] =

    val reads = used(plan)
    val kind = plan.kind
    val nothing: Expr[element] = integral(kind, 0).narrow[element].expr

    // An element of a collection, as a value of the kind the loop works in: converted, if
    // its collection is of another.
    def fetch(lane: Int, array: Term, place: Expr[Int]): Expr[element] =
      val (source, order) = laneKind(plan, lane)

      protointernal.element(source).absolve match
        case '[source] =>
          val loaded: Term =
            if foreign(plan, lane)
            then '{phalanx.internal.offheap}.untyped.call("load8".tt)(array, place.untyped)
            else '{${array.narrow[scala.Array[source]].expr}($place)}.untyped

          converted(source, order, kind, loaded).narrow[element].expr

    def loads(lane: Int): List[Expr[element]] =
      arrays.at(lane.z).lay(List()): array =>
        offsets.at(lane.z).lay(List()): offset =>
          val load: Expr[element] =
            if !reads.has(lane) then nothing else fetch(lane, array, '{$offset + $index})

          load :: loads(lane + 1)

    // A neighbor is loaded if it is within the loop, and is nought if it is not.
    def extra(extra: Extra): Expr[element] = extra match
      case Extra.Position =>
        positional(kind, '{$base + $index}).narrow[element].expr

      case Extra.Neighbor(lane, shift) =>
        val array = arrays.at(lane.z).or(unplanned)
        val offset = offsets.at(lane.z).or(unplanned)

        ' {
            val place: Int = $index + $shift

            if place >= 0 && place < $length then ${fetch(lane, array, '{$offset + place})}
            else $nothing
          }

      // One of each group: the group the loop is at begins as far along its collection as
      // the position times the size of a group.
      case Extra.Phase(lane, start) =>
        val offset = offsets.at(lane.z).or(unplanned)
        val size: Expr[Int] = Expr(stride(plan, lane))
        fetch(lane, arrays.at(lane.z).or(unplanned), '{$offset + $index*$size + ${Expr(start)}})

      // The bytes of a group, taken as one element of another kind, and converted from it.
      case Extra.Packed(lane, sort, order, big) =>
        val offset = offsets.at(lane.z).or(unplanned)
        val size: Expr[Int] = Expr(stride(plan, lane))
        val place: Expr[Int] = '{$offset + $index*$size}

        // The bytes as a whole number, least significant first, read from the array or the
        // segment of memory which the collection lends.
        def bits(method: Text): Term =
          reader(plan, lane).call(method)(arrays.at(lane.z).or(unplanned), place.untyped)

        val loaded: Term = sort match
          case Kind.Shorts =>
            val bits16: Expr[Short] = bits("load16".tt).narrow[Short].expr
            (if big then '{java.lang.Short.reverseBytes($bits16)} else bits16).untyped

          case Kind.Ints =>
            val bits32: Expr[Int] = bits("load32".tt).narrow[Int].expr
            (if big then '{java.lang.Integer.reverseBytes($bits32)} else bits32).untyped

          case Kind.Floats =>
            val bits32: Expr[Int] = bits("load32".tt).narrow[Int].expr

            val ordered: Expr[Int] =
              if big then '{java.lang.Integer.reverseBytes($bits32)} else bits32

            '{java.lang.Float.intBitsToFloat($ordered)}.untyped

          case Kind.Doubles =>
            val bits64: Expr[Long] = bits("load64".tt).narrow[Long].expr

            val ordered: Expr[Long] =
              if big then '{java.lang.Long.reverseBytes($bits64)} else bits64

            '{java.lang.Double.longBitsToDouble($ordered)}.untyped

          case _ =>
            val bits64: Expr[Long] = bits("load64".tt).narrow[Long].expr
            (if big then '{java.lang.Long.reverseBytes($bits64)} else bits64).untyped

        converted(sort, order, kind, loaded).narrow[element].expr

      // Worked out below, from the lanes which are there by then.
      case Extra.Lookup(_, _) | Extra.Running(_) | Extra.Local(_) =>
        nothing

    val every: List[Expr[element]] =
      loads(0) + reversed(plan.extras.map(extra), List())

    // An extra which is made from other lanes, as a value of the lanes so far.
    type Lanes = Sequence[Expr[element]]

    def derived(extra: Extra, slot: Int, lanes: Lanes): Optional[Expr[element]] = extra match
      // The total so far is what it was with this element added, and is kept for the next.
      case Extra.Running(value) =>
        val state: Accumulator = accumulators.at(tally(plan, slot).z).or(unplanned)
        val addend: Term = scalar(kind, value, lanes, constants).untyped

        ' {
            val next: element = ${narrowed[element](kind, state.held.call("+".tt)(addend))}
            ${state.hold('next.untyped)}
            next
          }

      case Extra.Local(value) =>
        scalar(kind, value, lanes, constants).untyped.narrow[element].expr

      case Extra.Lookup(table, index) =>
        val found: Table = plan.tables.at(table.z).or(unplanned)
        val operand: Expr[Byte] = scalar(kind, index, lanes, constants).untyped.narrow[Byte].expr

        found.array.let: array =>
          found.offset.let: offset =>
            val entries: Expr[scala.Array[Byte]] = array.narrow[scala.Array[Byte]].expr
            val mask: Expr[Int] = Expr((1 << found.bits) - 1)
            '{$entries($offset + ($operand & $mask))}.untyped.narrow[element].expr

      case _ =>
        Unset

    // The lanes, each extra which is made from others having been worked out in its turn and
    // put in its place among them.
    def staged(basic: List[Expr[element]])(body: Lanes => Expr[Unit]): Expr[Unit] =
      def recur(extras: List[Extra], slot: Int, lanes: Lanes, made: List[Statement])
      :   Expr[Unit] =

        extras match
          case extra :: tail =>
            derived(extra, slot, lanes).lay(recur(tail, slot + 1, lanes, made)): value =>
              val name: Text = s"derived$slot".tt
              val local: Definition.Val = Definition.Val(name, Type[element], value.untyped)
              val place: Int = lanes.size - 1 - slot
              val read: Expr[element] = local.ref.narrow[element].expr
              recur(tail, slot + 1, lanes.define(place.z, read), local :: made)

          case _ =>
            flat(made, body(lanes))

      val locals: List[Definition.Val] = locally[element](basic, 0)
      val reads: List[Expr[element]] = locals.map(_.ref.narrow[element].expr)
      recur(plan.extras, 0, reads.to[Sequence], reversed(locals, List()))

    staged(every): lanes =>
      val values = plan.stores.map(store => scalar(kind, store.value, lanes, constants))

      def guard(store: Store): Expr[Boolean] =
        store.condition.lay('{true})(test(kind, _, lanes, constants))

      val guards: List[Expr[Boolean]] = plan.stores.map(guard)

      lets[element, Unit](values): values =>
        lets[Boolean, Unit](guards): guards =>
          def writes
            ( stores: List[Store], values: List[Expr[element]], guards: List[Expr[Boolean]] )
          :   List[Expr[Unit]] =

            (stores, values, guards) match
              case (store :: stores, value :: values, guard :: guards) =>
                val offset = offsets.at(store.lane.z).or(unplanned)

                val write: Expr[Unit] = targets.at(store.lane.z).lay('{()}): target =>
                  // The array's own `update`, which is what `array(place) = value` is, of
                  // the value as one of the kind of the collection it is stored into.
                  def single(place: Expr[Int]): Expr[Unit] =
                    val (sort, _) = laneKind(plan, store.lane)
                    val suited: Term = converted(kind, plan.unsigned, sort, value.untyped)

                    val written: Term =
                      if !foreign(plan, store.lane)
                      then target.call("update".tt)(place.untyped, suited)
                      else reader(plan, store.lane).call("store8".tt)(target, place.untyped, suited)

                    written.narrow[Unit].expr

                  // The bytes of the value, as an element of another kind, in the place of
                  // a group: its bits as a whole number, turned about if the most
                  // significant byte is to be first, and stored a byte at a time.
                  def several(place: Expr[Int], sort: Kind, big: Boolean): Expr[Unit] =
                    val suited: Term = converted(kind, plan.unsigned, sort, value.untyped)

                    def short(bits: Expr[Short]): Term =
                      (if big then '{java.lang.Short.reverseBytes($bits)} else bits).untyped

                    def int(bits: Expr[Int]): Term =
                      (if big then '{java.lang.Integer.reverseBytes($bits)} else bits).untyped

                    def long(bits: Expr[Long]): Term =
                      (if big then '{java.lang.Long.reverseBytes($bits)} else bits).untyped

                    val bits: Term = sort match
                      case Kind.Shorts =>
                        short(suited.narrow[Short].expr)

                      case Kind.Ints =>
                        int(suited.narrow[Int].expr)

                      case Kind.Floats =>
                        int('{java.lang.Float.floatToRawIntBits(${suited.narrow[Float].expr})})

                      case Kind.Doubles =>
                        long('{java.lang.Double.doubleToRawLongBits(${suited.narrow[Double].expr})})

                      case _ =>
                        long(suited.narrow[Long].expr)

                    val method: Text =
                      if width(sort) == 16 then "store16".tt
                      else if width(sort) == 32 then "store32".tt
                      else "store64".tt

                    reader(plan, store.lane).call(method)(target, place.untyped, bits)
                    . narrow[Unit].expr

                  def put(place: Expr[Int]): Expr[Unit] =
                    store.packing.lay(single(place)): (sort, big) => several(place, sort, big)

                  // Where the element is: at the loop's position; or, in a collection
                  // which is taken in groups, at its place in the group at that position.
                  val size: Expr[Int] = Expr(stride(plan, store.lane))
                  val start: Expr[Int] = Expr(store.phase.or(0))

                  val place: Expr[Int] =
                    if store.phase.absent && store.packing.absent then '{$offset + $index}
                    else '{$offset + $index*$size + $start}

                  def placed: Expr[Unit] =
                    if store.condition.absent then put(place) else '{if $guard then ${put(place)}}

                  store.packed.lay(placed): slot =>
                    val kept: Expr[Int] = accumulators.at(slot.z).or(unplanned).count
                    '{if $guard then ${put('{$offset + $kept})}}

                write :: writes(stores, values, guards)

              case _ =>
                List()

          def updates(reductions: List[Reduction], accumulators: List[Accumulator])
          :   List[Expr[Unit]] =

            (reductions, accumulators) match
              case (reduction :: reductions, accumulator :: accumulators) =>
                val current = accumulator.count

                def met(condition: Condition): Expr[Boolean] =
                  test(kind, condition, lanes, constants)

                def wider(value: Value): Term =
                  widened(kind, scalar(kind, value, lanes, constants).untyped)

                // What a filtered lane is reduced by is done only where its condition holds.
                def sifting(value: Value, update: Expr[Unit]): Expr[Unit] =
                  sifted(value).lay(update): condition => '{if ${met(condition)} then $update}

                def bounded(value: Value, greatest: Boolean): Expr[Unit] =
                  val ranking: Term =
                    ranked(kind, plan.unsigned, scalar(kind, value, lanes, constants).untyped)

                  accumulator.hold(extreme(kind, greatest, accumulator.held, ranking))

                val update: Expr[Unit] = reduction match
                  case Reduction.Sum(value) =>
                    sifting(value, accumulator.hold(accumulator.held.call("+".tt)(wider(value))))

                  case Reduction.Combined(operator, value) =>
                    val combined = accumulator.held.call(symbol(operator))(wider(value))
                    sifting(value, accumulator.hold(combined))

                  case Reduction.Minimum(value) =>
                    sifting(value, bounded(value, false))

                  case Reduction.Maximum(value) =>
                    sifting(value, bounded(value, true))

                  case Reduction.Count(condition) =>
                    '{if ${met(condition)} then ${accumulator.put('{$current + 1})}}

                  case Reduction.Exists(condition) =>
                    ' {
                        if $current == 0 && ${met(condition)}
                        then ${accumulator.put('{$base + $index + 1})}
                      }

                  case Reduction.Forall(condition) =>
                    ' {
                        if $current == 0 && !${met(condition)}
                        then ${accumulator.put('{$base + $index + 1})}
                      }

                  case Reduction.First(condition) =>
                    ' {
                        if $current < 0 && ${met(condition)}
                        then ${accumulator.put('{$base + $index})}
                      }

                  case Reduction.Last(condition) =>
                    '{if ${met(condition)} then ${accumulator.put('{$base + $index})}}

                update :: updates(reductions, accumulators)

              case _ =>
                List()

          // The position of an element which is being located goes after those found before
          // it, of which the count is taken before this element is added to it.
          val placed: List[Expr[Unit]] = plan.located.lay(List()): locating =>
            locating.target.lay(List()): target =>
              val found: Expr[Int] = accumulators.at(locating.slot.z).or(unplanned).count

              val place: Expr[Unit] =
                ' {
                    if ${test(kind, locating.condition, lanes, constants)}
                    then $target($found) = Ordinal.zerary($base + $index)
                  }

              List(place)

          // The bit of an element which is being mapped is set if it satisfies the condition.
          val marked: List[Expr[Unit]] = plan.charted.lay(List()): charting =>
            charting.target.lay(List()): target =>
              val mark: Expr[Unit] =
                ' {
                    if ${test(kind, charting.condition, lanes, constants)}
                    then phalanx.internal.imprint(1L, $base + $index, $target)
                  }

              List(mark)

          sequence:
            List.concat
              ( writes(plan.stores, values, guards) + (placed + marked),
                updates(plan.reductions, accumulators.to[List]) )

  // What the loop gives, from what it has accumulated over `length` elements.
  private def outcome[element: Lucid, result: Lucid]
    ( plan: Plan, accumulators: Sequence[Accumulator], length: Expr[Int] )
    ( using Quotes )
  :   Expr[result] =

    val every: Sequence[Accumulator] = accumulators

    // `left` is how many of the reductions are still to be given, and `count` the place, in
    // the reductions the loop does not give, of the next count of a filtered lane's elements.
    def results
      ( reductions: List[Reduction], accumulators: List[Accumulator], left: Int, count: Int )
    :   List[Term] =

      (reductions, accumulators) match
        case (reduction :: reductions, accumulator :: accumulators) if left > 0 =>
          val current = accumulator.count
          def narrow: Expr[element] = narrowed[element](plan.kind, accumulator.held)

          def bound: Expr[element] =
            unranked[element](plan.kind, plan.unsigned, accumulator.held)

          // How many elements the least or the greatest was taken of.
          def among(value: Value): Expr[Int] =
            if sifted(value).absent then length else every.at(count.z).or(unplanned).count

          def next(value: Value): Int = if sifted(value).absent then count else count + 1

          val found: (Term, Int) = reduction match
            // Ascribed, since a tuple is made of its elements' types, and that of a bare
            // conversion is the method's, not the element's.
            case Reduction.Sum(_) | Reduction.Combined(_, _) =>
              ('{$narrow: element}, count)

            case Reduction.Minimum(value) =>
              ( '{(if ${among(value)} == 0 then Unset else $bound): Optional[element]},
                next(value) )

            case Reduction.Maximum(value) =>
              ( '{(if ${among(value)} == 0 then Unset else $bound): Optional[element]},
                next(value) )

            case Reduction.Count(_) =>
              (current, count)

            case Reduction.Exists(_) =>
              ('{$current != 0}, count)

            case Reduction.Forall(_) =>
              ('{$current == 0}, count)

            case Reduction.First(_) | Reduction.Last(_) =>
              ( '{(if $current < 0 then Unset else Ordinal.zerary($current)): Optional[Ordinal]},
                count )

          found(0) :: results(reductions, accumulators, left - 1, found(1))

        case _ =>
          List()

    val terms = results(plan.reductions, accumulators.to[List], plan.visible, plan.visible)

    if plan.tuple then Term.tuple(terms).narrow[result].expr else terms match
      case head :: _ => head.narrow[result].expr
      case _         => '{()}.term.narrow[result].expr

  // The condition under which a loop without the Vector API can pass over a word at a time:
  // its lanes are of bytes, it stores nothing, every one of its reductions is a search, and each
  // search is for a condition a word can be tested for. What is given is the condition that
  // any of the searches has found something, and it must be upon a single lane.
  private def scan(plan: Plan): Optional[Scan] =
    def read(condition: Condition): Scan = condition match
      case Condition.Compare(comparison, Value.Element(lane), Value.Constant(constant)) =>
        comparison match
          case Comparison.Equal       => Scan.Matches(lane, constant)
          case Comparison.Less        => Scan.Below(lane, constant, false)
          case Comparison.LessOrEqual => Scan.Below(lane, constant, true)
          case _                      => Scan.May

      case Condition.Disjunction(left, right) =>
        either(read(left), read(right))

      case Condition.Conjunction(left, right) =>
        (read(left), read(right)) match
          case (Scan.May, right) => right
          case (left, Scan.May)  => left
          case (left, right)     => Scan.Both(left, right)

      case _ =>
        Scan.May

    def either(left: Scan, right: Scan): Scan = (left, right) match
      case (Scan.May, _) => Scan.May
      case (_, Scan.May) => Scan.May
      case _             => Scan.Either(left, right)

    def search(reduction: Reduction): Scan = reduction match
      case Reduction.First(condition)  => read(condition)
      case Reduction.Exists(condition) => read(condition)
      case _                           => Scan.May

    def all(reductions: List[Reduction]): Scan = reductions match
      case head :: Nil  => search(head)
      case head :: tail => either(search(head), all(tail))
      case _            => Scan.May

    def uniform(scan: Scan, expected: Int): Boolean = scan match
      case Scan.May                 => false
      case Scan.Matches(lane, _)    => lane == expected
      case Scan.Below(lane, _, _)   => lane == expected
      case Scan.Either(left, right) => uniform(left, expected) && uniform(right, expected)
      case Scan.Both(left, right)   => uniform(left, expected) && uniform(right, expected)

    // A word is eight bytes of a collection, so a loop which works in bytes by converting a
    // collection of something else has no words to scan.
    if !plan.stores.nil || plan.kind != Kind.Bytes || mixed(plan) then Unset else
      val found = all(plan.reductions)
      if uniform(found, scanned(found)) then found else Unset

  // The lane which a scan is upon.
  private def scanned(scan: Scan): Int = scan match
    case Scan.May               => 0
    case Scan.Matches(lane, _)  => lane
    case Scan.Below(lane, _, _) => lane
    case Scan.Either(left, _)   => scanned(left)
    case Scan.Both(left, _)     => scanned(left)

  // The words a scan is compared with, each made once, before the loop: for an operand to be
  // matched, the operand in every lane; and for one to be below, the bound in every lane, and
  // a word which flags every lane if every element is below the bound. An element is below
  // a bound if it is negative, or is less than it as the non-negative numbers they then both
  // are; a bound which is not positive has only the negative elements below it.
  private def comparands(scan: Scan, constants: Sequence[Expr[Byte]])(using Quotes)
  :   List[Expr[Long]] =

    scan match
      case Scan.May =>
        List()

      case Scan.Matches(_, constant) =>
        List('{Words.replicate(${constants.at(constant.z).or(unplanned)}.toInt)})

      case Scan.Below(_, constant, inclusive) =>
        val operand: Expr[Int] = '{${constants.at(constant.z).or(unplanned)}.toInt}
        val bound: Expr[Int] = if inclusive then '{$operand + 1} else operand

        List
          ( '{Words.replicate(Math.max(0, Math.min($bound, 127)))},
            '{if $bound > 127 then Words.HighBits else 0L} )

      case Scan.Either(left, right) =>
        comparands(left, constants) + comparands(right, constants)

      case Scan.Both(left, right) =>
        comparands(left, constants) + comparands(right, constants)

  // The lanes of a word which may satisfy a scan, flagged in their high bits, and the
  // comparands which the scan did not use.
  private def flags(scan: Scan, word: Expr[Long], comparands: List[Expr[Long]])(using Quotes)
  :   (Expr[Long], List[Expr[Long]]) =

    scan match
      case Scan.May =>
        ('{Words.HighBits}, comparands)

      case Scan.Matches(_, _) =>
        comparands match
          case operand :: rest => ('{Words.matches($word, $operand)}, rest)
          case _               => ('{0L}, comparands)

      case Scan.Below(_, _, _) =>
        comparands match
          case bound :: every :: rest =>
            ('{Words.below($word, $bound) | Words.nonAscii($word) | $every}, rest)

          case _ =>
            ('{0L}, comparands)

      case Scan.Either(left0, right0) =>
        val (left, rest) = flags(left0, word, comparands)
        val (right, last) = flags(right0, word, rest)
        ('{$left | $right}, last)

      case Scan.Both(left0, right0) =>
        val (left, rest) = flags(left0, word, comparands)
        val (right, last) = flags(right0, word, rest)
        ('{$left & $right}, last)

  // The loop over one stretch of elements which are all there: the vector loop, if there is
  // to be one, then the sequential loop from wherever that stopped. Both accumulate into the
  // same variables, and both number the elements from `base`, which is how many the loop
  // had seen before this stretch.
  private def window[element: Lucid, result: Lucid]
    ( plan:         Plan,
      arrays:       Sequence[Term],
      targets:      Sequence[Optional[Term]],
      offsets:      Sequence[Expr[Int]],
      length:       Expr[Int],
      constants:    Sequence[Expr[element]],
      accumulators: Sequence[Accumulator],
      base:         Expr[Int],
      vector:       Boolean,
      memories:     Sequence[Optional[Term]] = Sequence() )
    ( conclusion: Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    variable[Int, result]('{0}): index =>
      val vectors: Expr[Unit] =
        if !vector then '{()} else
          Vectors.loop[element]
            ( plan, arrays, targets, offsets, length, constants, accumulators, index, base,
              memories )

      val proceed: Expr[Boolean] = continuing(plan, accumulators).or('{true})
      val position: Expr[Int] = index.read

      val each: Expr[Unit] =
        iteration
          ( plan, arrays, targets, offsets, length, constants, accumulators, position, base )

      // Where there are no vectors, a loop over bytes which only searches goes a word of
      // eight elements at a time for as long as there is a whole word left, and looks at an
      // element only if it may be what the loop is searching for.
      def wordwise(scan: Scan): Expr[Unit] =
        val array: Expr[scala.Array[Byte]] =
          arrays.at(scanned(scan).z).or(unplanned).narrow[scala.Array[Byte]].expr

        val offset: Expr[Int] = offsets.at(scanned(scan).z).or(unplanned)
        val bytes: Sequence[Expr[Byte]] = constants.map(_.untyped.narrow[Byte].expr)

        lets[Long, Unit](comparands(scan, bytes)): comparands =>
          ' {
              while ${index.read} + 8 <= $length && $proceed do
                val word: Long = Words.load($array, $offset + ${index.read})
                val flagged: Long = ${flags(scan, 'word, comparands)(0)}

                if flagged == 0L then ${index.assign('{${index.read} + 8})} else
                  // No element before the first which is flagged can satisfy the condition,
                  // so that one is looked at, and the next word begins after it.
                  ${index.assign('{${index.read} + Words.first(flagged)})}
                  $each
                  ${index.assign('{${index.read} + 1})}
            }

      // An `Offheap` is not read a word at a time: only an array is.
      val words: Expr[Unit] = if vector then '{()} else scan(plan).lay('{()}): scan =>
        if foreign(plan, scanned(scan)) then '{()} else wordwise(scan)

      def singly(limit: Expr[Int]): Expr[Unit] =
        ' {
            while ${index.read} < $limit && $proceed do
              $each
              ${index.assign('{${index.read} + 1})}
          }

      // The vector loop of a loop which reads neighbors begins where every neighbor behind
      // the position is within the loop, so the elements before that are taken one at a time.
      val lead: Expr[Unit] = if !vector then '{()} else plan.margin.lay('{()}): (behind, ahead) =>
        singly('{Math.min($behind, $length)})

      ' {
          $lead
          $vectors
          $words
          ${singly(length)}
          $conclusion
        }

  // One kernel, for collections which are all there: a single stretch, and then what it has
  // accumulated.
  private def kernel[element: Lucid, result: Lucid]
    ( plan:      Plan,
      arrays:    Sequence[Term],
      targets:   Sequence[Optional[Term]],
      offsets:   Sequence[Expr[Int]],
      length:    Expr[Int],
      constants: Sequence[Expr[element]],
      vector:    Boolean,
      memories:  Sequence[Optional[Term]] = Sequence() )
    ( using Quotes )
  :   Expr[result] =

    accumulating[result](initials(plan)): accumulators =>
      window[element, result]
        ( plan, arrays, targets, offsets, length, constants, accumulators, '{0}, vector,
          memories )
        ( outcome[element, result](plan, accumulators, length) )

  // The kernel which runs, of the two for collections which are all there.
  private def kernels[element: Lucid, result: Lucid]
    ( plan:      Plan,
      arrays:    Sequence[Term],
      targets:   Sequence[Optional[Term]],
      offsets:   Sequence[Expr[Int]],
      length:    Expr[Int],
      constants: Sequence[Expr[element]] )
    ( using Quotes )
  :   Expr[result] =

    // Whether every collection of the loop lends an array.
    def grounded(binders: List[Binder]): Boolean = binders match
      case head :: tail => !head.foreign && grounded(tail)
      case _            => true

    def plain(vector: Boolean, memories: Sequence[Optional[Term]]): Expr[result] =
      kernel[element, result]
        ( plan, arrays, targets, offsets, length, constants, vector, memories )

    // The vector kernel of a loop which has an `Offheap` among its collections reads and
    // writes the memory which the `Offheap` gives. One which gives none leaves the loop to
    // take one element at a time. The memory is asked for, and not lent to a lambda which
    // the kernel would run inside: so deep in calls, the JIT compiler no longer makes the
    // Vector API's own methods part of the loop, which then runs five times slower.
    def lent(lane: Int, pending: List[Term], memories: Sequence[Optional[Term]]): Expr[result] =
      pending match
        case array :: tail =>
          if !foreign(plan, lane) then lent(lane + 1, tail, memories :+ Unset) else
            val view: Expr[Offheap] = array.narrow[Offheap].expr

            def inside(memory: Expr[zephyrine.Segment]): Expr[result] =
              lent(lane + 1, tail, memories :+ memory.untyped)

            ' {
                $view.memory.lay(${plain(false, Sequence())}): memory =>
                  val segment: zephyrine.Segment = memory
                  ${inside('segment)}
              }

        case _ =>
          plain(true, memories)

    chosen[result](plan, length): vector =>
      if !vector then plain(false, Sequence())
      else if !grounded(plan.binders) then lent(0, arrays.to[List], Sequence())
      else plain(true, Sequence())

  // What a loop which reads neighbors needs before it runs. The distances are evaluated,
  // once; how far they reach behind the position and ahead of it is worked out from them;
  // and a collection whose neighbors are read is copied if it turns out to be one which
  // the loop stores into too, by another name. A lane is the element which was loaded, and
  // a neighbor which had already been written over would not be: the loop would give one
  // thing with vectors and another without.
  private def neighboring[element: Lucid, result: Lucid]
    ( plan:    Plan,
      arrays:  Sequence[Term],
      targets: Sequence[Optional[Term]] )
    ( body: (Plan, Sequence[Term]) => Expr[result] )
    ( using Quotes )
  :   Expr[result] =

    // The distances of the neighbors, in the order of the extras they are among.
    def distances(extras: List[Extra]): List[Expr[Int]] = extras match
      case Extra.Neighbor(_, shift) :: tail => shift :: distances(tail)
      case _ :: tail                        => distances(tail)
      case _                                => List()

    def evaluated(extras: List[Extra], shifts: List[Expr[Int]]): List[Extra] =
      (extras, shifts) match
        case (Extra.Neighbor(lane, _) :: extras, shift :: shifts) =>
          Extra.Neighbor(lane, shift) :: evaluated(extras, shifts)

        case (extra :: extras, shifts) =>
          extra :: evaluated(extras, shifts)

        case _ =>
          List()

    def reach(shifts: List[Expr[Int]], behind: Boolean): Expr[Int] = shifts match
      case shift :: tail =>
        if behind then '{Math.max(-$shift, ${reach(tail, behind)})}
        else '{Math.max($shift, ${reach(tail, behind)})}

      case _ =>
        '{0}

    def tapped(lane: Int, extras: List[Extra]): Boolean = extras match
      case Extra.Neighbor(source, _) :: tail => source == lane || tapped(lane, tail)
      case _ :: tail                         => tapped(lane, tail)
      case _                                 => false

    def shared(array: Expr[AnyRef], targets: List[Optional[Term]]): Expr[Boolean] =
      targets match
        case target :: tail =>
          target.lay(shared(array, tail)): target =>
            '{Universal.eq($array, ${target.narrow[AnyRef].expr}) || ${shared(array, tail)}}

        case _ =>
          '{false}

    // The arrays, with a copy in place of each whose neighbors are read and which turns out
    // to be one the loop stores into. Each is an array of its own collection's elements.
    def sources(lane: Int, done: Sequence[Term])(body: Sequence[Term] => Expr[result])
    :   Expr[result] =

      arrays.at(lane.z).lay(body(done)): array =>
        if !tapped(lane, plan.extras) || foreign(plan, lane)
        then sources(lane + 1, done :+ array)(body)
        else
          protointernal.element(laneKind(plan, lane)(0)).absolve match
            case '[form] =>
              val typed: Expr[scala.Array[form]] = array.narrow[scala.Array[form]].expr
              val aliased: Expr[Boolean] = shared(array.narrow[AnyRef].expr, targets.to[List])

              let[scala.Array[form], result]('{if $aliased then $typed.clone() else $typed}):
                source => sources(lane + 1, done :+ source.untyped)(body)

    if distances(plan.extras).nil then body(plan, arrays) else
      lets[Int, result](distances(plan.extras)): shifts =>
        let[Int, result](reach(shifts, true)): behind =>
          let[Int, result](reach(shifts, false)): ahead =>
            sources(0, Sequence()): arrays =>
              val margin = (behind, ahead)
              body(plan.copy(extras = evaluated(plan.extras, shifts), margin = margin), arrays)

  private def assemble[element: Lucid, result: Lucid](plan: Plan)(using Quotes): Expr[result] =
    def least(lengths: List[Expr[Int]]): Expr[Int] = lengths match
      case head :: Nil  => head
      case head :: tail => '{Math.min($head, ${least(tail)})}
      case _            => '{0}

    def nest
      ( binders:   List[Binder],
        arrays:    Sequence[Term],
        targets:   Sequence[Optional[Term]],
        offsets:   Sequence[Expr[Int]],
        lengths:   Sequence[Expr[Int]],
        constants: Sequence[Expr[element]] )
    :   Expr[result] =

      binders match
        case binder :: rest =>
          // The rest of the nest, with this collection's array, and with the same array to
          // write through, if the loop stores into it.
          def within(array: Term, target: Optional[Term], offset: Expr[Int], length: Expr[Int])
          :   Expr[result] =

            // A collection which is taken in groups has as many positions as whole groups.
            val positions: Expr[Int] =
              if binder.stride == 1 then length else '{$length/${Expr(binder.stride)}}

            nest
              ( rest,
                arrays :+ array,
                targets :+ target,
                offsets :+ offset,
                lengths :+ positions,
                constants )

          // A collection lends an array of its own elements, which need not be those the
          // loop works in. If they are of a `Broadcastable` type, the array is one of the
          // primitive which that type is, and the loop reads it as one.
          def lending(exclusive: Boolean): Term = protointernal.element(binder.kind).absolve match
            case '[form] =>
              def plain: Term =
                if exclusive then
                  val lambda =
                    ' {
                        (array: scala.Array[form]^, offset: Int, length: Int) =>
                          ${within('array.untyped, 'array.untyped, 'offset, 'length)}
                      }

                  lambda.untyped
                else
                  val lambda =
                    ' {
                        (array: scala.Array[form], offset: Int, length: Int) =>
                          ${within('array.untyped, Unset, 'offset, 'length)}
                      }

                  lambda.untyped

              def viewed(lane: Type): Term = lane.absolve match
                case '[lane] =>
                  if exclusive then
                    val lambda =
                      ' {
                          (array: scala.Array[lane]^, offset: Int, length: Int) =>
                            val view: scala.Array[form]^ = scala.Universal.cast[scala.Array[form]^](array)
                            ${within('view.untyped, 'view.untyped, 'offset, 'length)}
                        }

                    lambda.untyped
                  else
                    val lambda =
                      ' {
                          (array: scala.Array[lane], offset: Int, length: Int) =>
                            val view: scala.Array[form] = scala.Universal.cast[scala.Array[form]](array)
                            ${within('view.untyped, Unset, 'offset, 'length)}
                        }

                    lambda.untyped

              binder.lane.lay(plain)(viewed(_))

          // An array which the instances for arrays would lend is taken directly instead,
          // whole, through `internal.readable` or `internal.writable`, and the rest of the
          // loop follows in the same block.
          def primitive(instance: Term, owner: Text): Boolean =
            binder.lane.absent && strip(instance).symbol.lay(false): symbol =>
              symbol.name.s == "primitives" &&
                symbol.owner.lay(false)(_.fullName.s.startsWith(owner.s))

          def direct(exclusive: Boolean): Expr[result] =
            protointernal.element(binder.kind).absolve match
              case '[form] =>
                val method: Text = if exclusive then "writable".tt else "readable".tt

                val taken: Term =
                  '{phalanx.internal}.untyped.call(method, Type[form])(binder.collection)

                // `writable` has checked that the reference is exclusive; the expression is
                // only typed here, and its value is held as the exclusive array it is.
                if exclusive then
                  val array: Expr[scala.Array[form]] = taken.narrow[scala.Array[form]].expr

                  ' {
                      val lent: scala.Array[form]^ = $array
                      ${within('lent.untyped, 'lent.untyped, '{0}, '{lent.length})}
                    }
                else
                  val array: Expr[scala.Array[form]] = taken.narrow[scala.Array[form]].expr

                  ' {
                      val lent: scala.Array[form] = $array
                      ${within('lent.untyped, Unset, '{0}, '{lent.length})}
                    }

          // A window of bytes, which `region.simd(range)` makes, gives its array, offset and
          // length directly too.
          def windowed: Boolean =
            strip(binder.instance).symbol.lay(false): symbol =>
              symbol.name.s == "vectorizable" &&
                symbol.owner.lay(false): owner =>
                  owner.fullName.s.replace("$", "").nn.startsWith("phalanx.internal.Window.Reading")

          def window: Expr[result] =
            val collection: Expr[phalanx.internal.Window.Reading] =
              binder.collection.narrow[phalanx.internal.Window.Reading].expr

            ' {
                val window: phalanx.internal.Window.Reading = $collection
                val lent: scala.Array[Byte] = window.array
                val start: Int = window.offset
                val size: Int = window.length
                ${within('lent.untyped, Unset, 'start, 'size)}
              }

          def reading: Expr[result] =
            if primitive(binder.instance, "phalanx.Vectorizable".tt) then direct(false)
            else if windowed then window
            else
              Term.Apply
                ( binder.instance.call("lend".tt, Type[result])(binder.collection),
                  lending(false) )

              . narrow[result].expr

          def entrusted(updater: Term): Expr[result] =
            if primitive(updater, "phalanx.Updatable".tt) then direct(true) else
              Term.Apply
                ( updater.call("entrust".tt, Type[result])(binder.collection), lending(true) )

              . narrow[result].expr

          // An `Offheap` stands for itself in the loop, whole: the loop begins at its first
          // byte. It is lent as a `Holding` if the loop stores into it.
          def remote: Expr[result] =
            def writing: Expr[Any] =
              ' {
                  (view: Holding^) =>
                    val length: Int = Math.toIntExact(view.size)
                    ${within('view.untyped, 'view.untyped, '{0}, 'length)}
                }

            def reading: Expr[Any] =
              ' {
                  (view: Offheap^) =>
                    val length: Int = Math.toIntExact(view.size)
                    ${within('view.untyped, Unset, '{0}, 'length)}
                }

            val lambda: Term = (if binder.updater.present then writing else reading).untyped

            val method: Text = if binder.updater.present then "held".tt else "viewed".tt

            Term.Apply
              ( '{phalanx.internal}.untyped.call(method, Type[result])(binder.collection), lambda )

            . narrow[result].expr

          if binder.foreign then remote else binder.updater.lay(reading)(entrusted(_))

        case _ =>
          let[Int, result](least(lengths.to[List])): length =>
            neighboring[element, result](plan, arrays, targets):
              leaf(length, targets, offsets, constants)

    // The tables of a loop, each lent as its first `2^bits` entries in an array long enough
    // for every vector a lookup loads: the padding is nought, which is what a table has
    // beyond its end.
    def tabled(index: Int, done: Sequence[Table])(body: Sequence[Table] => Expr[result])
    :   Expr[result] =

      plan.tables.at(index.z).lay(body(done)): table =>
        val lane: Type = plan.lane.or(protointernal.element(plan.kind))

        lane.absolve match
          case '[lane] =>
            val tag: Expr[scala.reflect.ClassTag[lane]] =
              Expr.summon[scala.reflect.ClassTag[lane]].getOrElse:
                halt(151, 4, m"only lanes of bytes are looked up in a table")

            val lambda =
              ' {
                  (array: scala.Array[lane], offset: Int, length: Int) =>
                    val view: scala.Array[Byte] = scala.Universal.cast[scala.Array[Byte]](array)

                    $ {
                        val lent = table.copy(array = 'view.untyped, offset = 'offset)
                        tabled(index + 1, done :+ lent)(body)
                      }
                }

            val lender: Term =
              '{phalanx.internal}.untyped
              . call("tabled".tt, lane, Type[result])
                ( table.collection, tag.untyped, Expr(table.bits).untyped )

            Term.Apply(lender, lambda.untyped).narrow[result].expr

    // The loop, once every collection has been lent, and then every table.
    def leaf
      ( length:    Expr[Int],
        targets:   Sequence[Optional[Term]],
        offsets:   Sequence[Expr[Int]],
        constants: Sequence[Expr[element]] )
      ( plan: Plan, arrays: Sequence[Term] )
    :   Expr[result] =

      tabled(0, Sequence()): tables =>
        loops(length, targets, offsets, constants)(plan.copy(tables = tables), arrays)

    // The loop itself.
    def loops
      ( length:    Expr[Int],
        targets:   Sequence[Optional[Term]],
        offsets:   Sequence[Expr[Int]],
        constants: Sequence[Expr[element]] )
      ( plan: Plan, arrays: Sequence[Term] )
    :   Expr[result] =

      def unswept: Expr[result] =
        kernels[element, result](plan, arrays, targets, offsets, length, constants)

      // The positions of the elements which satisfy a condition are counted by one
      // run of the loop, and written by a second into an array of that length.
      // The map of the elements which satisfy a condition is made in one run of the loop,
      // in an array of as many words as hold a bit for each of its elements.
      def unlocated: Expr[result] = plan.charted.lay(unswept): charting =>
        val built: Expr[phalanx.internal.Charted] =
          ' {
              phalanx.internal.chart($length): bits =>
                $ {
                    kernels[element, Unit]
                      ( plan.copy(charted = charting.copy(target = 'bits)),
                        arrays,
                        targets,
                        offsets,
                        length,
                        constants )
                  }
            }

        built.untyped.narrow[result].expr

      def plain: Expr[result] = plan.located.lay(unlocated): locating =>
        val count: List[Reduction] = List(Reduction.Count(locating.condition))
        val counting = plan.copy(reductions = count, visible = 1, located = Unset)

        val built: Expr[phalanx.internal.Located] =
          ' {
              val total: Int =
                $ {
                    kernels[element, Int]
                      ( counting, arrays, targets, offsets, length, constants )
                  }

              phalanx.internal.locate(total): positions =>
                $ {
                    val placing =
                      plan.copy
                        ( reductions = count,
                          visible    = 0,
                          located    = locating.copy(target = 'positions) )

                    kernels[element, Unit]
                      ( placing, arrays, targets, offsets, length, constants )
                  }
            }

        built.untyped.narrow[result].expr

      plan.swept.lay(plain): value =>
        // A swept lane is stored into an array of its own, which is one more
        // collection in the loop, made for it and frozen when the loop is done.
        // The loop's collections are counted once, to number the one which is added, and the
        // store into it is added once to the few the loop has.
        import dysasymptotics.{linearEdit, linearSize}

        val lane: Int = plan.binders.size

        val tag: Expr[scala.reflect.ClassTag[element]] =
          Expr.summon[scala.reflect.ClassTag[element]].getOrElse:
            halt(151, 6, m"the elements of this loop cannot be swept")

        val built: Expr[phalanx.internal.Swept[element]] = value match
          // The elements of a filtered lane are packed together, and the loop gives
          // how many there were, which is the length of what is swept.
          case Value.Filtered(inner, condition) =>
            val store = Store(lane, inner, condition, 0)

            val packing =
              plan.copy
                ( stores     = plan.stores :+ store,
                  reductions = List(Reduction.Count(condition)),
                  visible    = 1,
                  tuple      = false )

            ' {
                phalanx.internal.gather[element]($length, $tag): array =>
                  $ {
                      kernels[element, Int]
                        ( packing,
                          arrays :+ 'array.untyped,
                          targets :+ 'array.untyped,
                          offsets :+ '{0},
                          length,
                          constants )
                    }
              }

          case other =>
            val store = Store(lane, other, Unset)
            val sweeping = plan.copy(stores = plan.stores :+ store)

            ' {
                phalanx.internal.sweep[element]($length, $tag): array =>
                  $ {
                      kernels[element, Unit]
                        ( sweeping,
                          arrays :+ 'array.untyped,
                          targets :+ 'array.untyped,
                          offsets :+ '{0},
                          length,
                          constants )
                    }
              }

        built.untyped.narrow[result].expr

    val made: Expr[result] = lets[element, result](operands[element](plan)): operands =>
      val constants: Sequence[Expr[element]] = operands.to[Sequence]

      if !plan.sequential then nest(plan.binders, Sequence(), Sequence(), Sequence(), Sequence(), constants)
      else
        // A source which arrives in parts is one of bytes, whatever the loop works in.
        relay[element, result](plan, constants)

    // The permit which a sum of floats or doubles needed is named in the loop, so that the
    // import which supplied it is seen to be used.
    plan.permit.lay(made): permit =>
      ' {
          phalanx.internal.permitted(${permit.narrow[Reassociation].expr})
          $made
        }

  // Where a loop which only searches has stopped: at the element which settled the last of
  // its searches.
  private def settled(reductions: List[Reduction], accumulators: List[Accumulator])
    ( using Quotes )
  :   Expr[Int] =

    (reductions, accumulators) match
      case (reduction :: reductions, accumulator :: accumulators) =>
        val place: Expr[Int] = reduction match
          case Reduction.First(_) => accumulator.count
          case _                  => '{${accumulator.count} - 1}

        if reductions.nil then place
        else '{Math.max($place, ${settled(reductions, accumulators)})}

      case _ =>
        '{0}

  // One part of a source which arrives in parts: a stretch of the loop, run on variables of
  // its own, which begin as what the loop has accumulated so far and are stored back when the
  // stretch is done. It gives the number of elements it has taken, which is all of them unless
  // the loop has found everything it was searching for.
  private def part[element: Lucid]
    ( plan:      Plan,
      array:     Expr[scala.Array[Byte]],
      offset:    Expr[Int],
      length:    Expr[Int],
      constants: Sequence[Expr[element]],
      carried:   Sequence[Accumulator],
      base:      Variable[Int],
      vector:    Boolean )
    ( using Quotes )
  :   Expr[Int] =

    accumulating[Int](carried.to[List].map(outer => (outer.held, outer.tpe))): accumulators =>
      def carry(carried: List[Accumulator], accumulators: List[Accumulator])
      :   List[Expr[Unit]] =

        (carried, accumulators) match
          case (outer :: carried, inner :: accumulators) =>
            outer.hold(inner.held) :: carry(carried, accumulators)

          case _ =>
            List()

      val count: Expr[Int] = continuing(plan, accumulators).lay(length): unsettled =>
        val place: Expr[Int] = settled(plan.reductions, accumulators.to[List])
        '{if $unsettled then $length else $place - ${base.read}}

      val conclusion: Expr[Int] =
        ' {
            ${sequence(carry(carried.to[List], accumulators.to[List]))}
            val taken: Int = $count
            ${base.assign('{${base.read} + taken})}
            taken
          }

      window[element, Int]
        ( plan, Sequence(array.untyped), Sequence(Unset), Sequence(offset), length, constants,
          accumulators,
          base.read, vector )
        ( conclusion )

  // The loop over a source which arrives in parts: what it accumulates is carried from one
  // part to the next, with the number of elements seen so far, and becomes the loop's result
  // when the source has no more parts or the loop needs none.
  private def relay[element: Lucid, result: Lucid](plan: Plan, constants: Sequence[Expr[element]])
    ( using Quotes )
  :   Expr[result] =

    plan.binders match
      case binder :: _ =>
        accumulating[result](initials(plan)): carried =>
          variable[Int, result]('{0}): base =>
            val lambda =
              ' {
                  (array: scala.Array[Byte], offset: Int, length: Int) =>
                    $ {
                        chosen[Int](plan, 'length): vector =>
                          part[element]
                            ( plan, 'array, 'offset, 'length, constants, carried, base, vector )
                      }
                }

            val relayed: Expr[Unit] =
              Term.Apply(binder.instance.call("relay".tt)(binder.collection), lambda.untyped)
              . narrow[Unit].expr

            ' {
                $relayed
                ${outcome[element, result](plan, carried, base.read)}
              }

      case _ =>
        halt(151, 1, m"this loop over lanes has no collection")
