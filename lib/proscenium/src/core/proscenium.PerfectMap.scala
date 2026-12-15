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

object PerfectMap extends caps.Pure:
  // What a map's keys are, which decides how a key becomes the word that is hashed: a text by
  // its hash code, which the language specifies and the JVM keeps once it has it; a number or
  // a character by its value. Keys of any other kind have no perfect map.
  enum Kind:
    case Textual, Integral, Wide, Symbolic

  object Kind:
    // Written by hand, since a derivation here would be a macro expanded in its own module.
    given discernible: (Kind is Discernible) = new Discernible.Exact[Kind]:
      def word(value: Kind): Long = value.ordinal.toLong

  def kind(key: Any): Kind | Null = key match
    case _: String              => Kind.Textual
    case _: java.lang.Integer   => Kind.Integral
    case _: java.lang.Long      => Kind.Wide
    case _: java.lang.Character => Kind.Symbolic
    case _                      => null

  def word(key: Any): Long = key match
    case text: String                => scala.Universal.hashCode(text).toLong
    case number: java.lang.Integer   => number.intValue.toLong
    case number: java.lang.Long      => number.longValue
    case symbol: java.lang.Character => symbol.charValue.toLong
    case _                           => 0L

  // The body of `locate` for a map whose keys are kept by an exact `Discernible`: the program
  // run over the word the instance gives a key. `table` is as for `PerfectHash.quoted`.
  def discerning(hash: PerfectHash, word: Expr[Long])
    ( table: => Expr[scala.Array[Int]^{caps.any.rd}] )
    ( using Quotes )
  :   Expr[Int] =

    hash.quoted(List.of(sci.List(word)))(table)

  // The body of `index` for keys of one kind: the program run over the key's word, or -1 for
  // a value of any other kind. `table` is as for `PerfectHash.quoted`.
  def indexing(kind: Kind, hash: PerfectHash, key: Expr[Any])
    ( table: => Expr[scala.Array[Int]^{caps.any.rd}] )
    ( using Quotes )
  :   Expr[Int] =

    def slot(word: Expr[Long]): Expr[Int] = discerning(hash, word)(table)

    kind match
      case Kind.Textual =>
        ' {
            $key match
              case text: String => ${slot('{scala.Universal.hashCode(text).toLong})}
              case _            => -1
          }

      case Kind.Integral =>
        ' {
            $key match
              case number: java.lang.Integer => ${slot('{number.intValue.toLong})}
              case _                         => -1
          }

      case Kind.Wide =>
        ' {
            $key match
              case number: java.lang.Long => ${slot('{number.longValue})}
              case _                      => -1
          }

      case Kind.Symbolic =>
        ' {
            $key match
              case symbol: java.lang.Character => ${slot('{symbol.charValue.toLong})}
              case _                           => -1
          }

  // The table of a map whose layout a macro worked out: entry i goes to slot `positions(i)`.
  // Trusted, since the macro that calls it placed each key by running the very program the
  // map will read by.
  def slots[key, value]
    ( capacity: Int, positions: scala.Array[Int]^{caps.any.rd}, entries: sci.Seq[(key, value)] )
  :   scala.Array[Any]^{} =

    val table: scala.Array[Any]^ = new scala.Array[Any](capacity << 1)
    val iterator = entries.iterator
    var index = 0

    // Terminated by the source's own state.
    while iterator.hasNext do
      val entry = iterator.next()
      val at = positions(index)
      table(at << 1) = entry._1
      table((at << 1) + 1) = entry._2
      index += 1

    // [transfer] freeze: the table is written only above, and never after this
    caps.unsafe.unsafeAssumePure(table)

  // A hash's table, frozen, for generated code to hand to the map it makes.
  def tabled(entries: Int*): scala.Array[Int]^{} =
    // [construction-fresh] a fresh array no writer can alias
    caps.unsafe.unsafeAssumePure(entries.toArray)

  // The most entries `Map.fixed` lays out: the class it generates carries its layout as a
  // literal, and the JVM limits the size of the method that would build a longer one.
  inline val Limit = 1024

  // `Map.fixed`: the keys are read from the source, a perfect hash of them is found, and the
  // map is generated as a `PerfectMap` whose `index` is that hash, written out. Whatever
  // prevents that is an error where the map is written, never an ordinary map in its place:
  // a map asked to be fixed either is, or does not compile.
  def fixed[key: Type, value: Type](entries: Expr[sci.Seq[(key, value)]])(using Quotes)
  :   Expr[Map[key, value]] =

    import quotes.reflect.*

    // An inline `->` binds its operands to values before it pairs them, so a key is sought
    // through the bindings of whatever was inlined around it.
    def resolve(term: Term, bound: sci.Map[Symbol, Term]): (Term, sci.Map[Symbol, Term]) =
      def binding(bound: sci.Map[Symbol, Term], definition: Definition | Statement)
      :   sci.Map[Symbol, Term] =

        definition match
          case value: ValDef => value.rhs.fold(bound)(bound.updated(value.symbol, _))
          case _             => bound

      term match
        case Inlined(_, bindings, body) => resolve(body, bindings.foldLeft(bound)(binding))
        case Block(statements, body)    => resolve(body, statements.foldLeft(bound)(binding))
        case Typed(body, _)             => resolve(body, bound)

        case reference: Ident if bound.contains(reference.symbol) =>
          resolve(bound(reference.symbol), bound)

        case other =>
          (other, bound)

    // A key's value: a literal, or a literal in the one-argument wrapper a text literal is.
    def constant(term: Term, bound: sci.Map[Symbol, Term]): Any =
      resolve(term, bound) match
        case (Literal(constant), _)                           => constant.value
        case (Apply(_, sci.List(argument)), bound2)           => constant(argument, bound2)
        case (Apply(Apply(_, sci.List(argument)), _), bound2) => constant(argument, bound2)

        case (other, _) =>
          report.errorAndAbort("a key of a fixed map must be a literal", other.pos)

    def keyOf(pair: Expr[(key, value)]): Any =
      resolve(pair.asTerm, sci.Map()) match
        case (Apply(_, sci.List(key, _)), bound) =>
          constant(key, bound)

        case (other, _) =>
          report.errorAndAbort("an entry of a fixed map must be a key and a value", other.pos)

    entries match
      case Varargs(pairs) =>
        val keys: sci.List[Any] = sci.List.from(pairs.map(keyOf(_)))
        val count = keys.length

        if count == 0 then report.errorAndAbort("a fixed map must have at least one entry")

        if count > Limit then
          val advice = "build it with `Map.build` instead"
          report.errorAndAbort(s"a fixed map can have at most $Limit entries, not $count; $advice")

        val instance: Expr[key is Discernible] =
          Expr.summon[key is Discernible].getOrElse:
            report.errorAndAbort("the keys of a fixed map must have a `Discernible` instance")

        // The instance the map will be read by, as the program will have it: the words of the
        // literal keys are worked out here by its own rule, and so agree with it when it runs.
        val discernible: Any is Discernible = Universal.cast[Any is Discernible](evaluate(instance))
        val exact = discernible.isInstanceOf[Discernible.Exact[?]]

        def words(seed: Long): sci.List[Long] =
          try
            keys.map: key =>
              if exact then Universal.cast[Discernible.Exact[Any]](discernible).word(key)
              else if seed == 0L then discernible.digest(key)
              else discernible.hash(key, seed)

          catch case _: ClassCastException =>
            report.errorAndAbort("the keys of a fixed map are not of the type its instance keeps")

        // Bounded by the keys: each is compared with those after it, by the instance.
        keys.zipWithIndex.foreach: (key, index) =>
          if keys.drop(index + 1).exists(discernible.equal(key, _))
          then report.errorAndAbort(s"the key $key is given more than once in a fixed map")

        // A seed of zero is the digest; others are tried only when digests are the same for two
        // keys, and an exact instance's words never are.
        val seeds = if exact then sci.List(0L) else sci.List.tabulate(Seeds)(_.toLong)

        val found: Option[(Long, sci.List[Long], PerfectHash)] =
          seeds.iterator.map: seed =>
            val keyed = words(seed)
            PerfectHash.search(scala.Array.from(keyed), 1) match
              case null              => None
              case hash: PerfectHash => Some((seed, keyed, hash))
          . collectFirst { case Some(found) => found }

        found match
          case None =>
            val reason = s"none of $Seeds hashes of the keys separated them"
            report.errorAndAbort(s"no perfect hash was found for this fixed map's keys; $reason")

          case Some((seed, keyed, hash)) =>
            val capacity = hash.capacity
            val array = scala.Array.from(keyed)
            val slotted = sci.List.tabulate(count)(hash.slot(array, _))
            val positions = slotted.map(Expr(_))
            val table = sci.List.tabulate(hash.table.length): index => Expr(hash.table(index))
            val byPosition = slotted.zip(keyed).toMap
            val laid = sci.List.tabulate(capacity) { at => Expr(byPosition.getOrElse(at, 0L)) }

            val made: Expr[PerfectMap[key, value]] =
              if exact then
                ' {
                    new PerfectMap.Worded[key, value]
                      ( slots(${Expr(capacity)}, scala.Array[Int](${Varargs(positions)}*), $entries),
                        worded(${Varargs(laid)}*),
                        ${Expr(count)},
                        tabled(${Varargs(table)}*),
                        Universal.cast[Discernible.Exact[key]]($instance) ):

                      def locate(word: Long, table: scala.Array[Int]): Int =
                        ${discerning(hash, 'word)('table)}
                  }
              else
                ' {
                    new PerfectMap.Digested[key, value]
                      ( slots(${Expr(capacity)}, scala.Array[Int](${Varargs(positions)}*), $entries),
                        worded(${Varargs(laid)}*),
                        ${Expr(count)},
                        tabled(${Varargs(table)}*),
                        $instance,
                        ${Expr(seed)} ):

                      def locate(word: Long, table: scala.Array[Int]): Int =
                        ${discerning(hash, 'word)('table)}
                  }

            '{Map.perfected[key, value]($made)}

      case _ =>
        report.errorAndAbort("the entries of a fixed map must be written out where it is made")

  // The most seeds tried for a fixed map whose keys' digests are not all different.
  inline val Seeds = 64

  // The value of a given, read where the code that summons it is being compiled: the object it
  // is a member of is loaded, by the classloader this macro was, and the given is read from it.
  // Only a given which is a member of an object, or of one nested in an object, and has no
  // parameters but types, can be read this way, which every library's instances are; one
  // defined in the code being compiled cannot be, since that code is not yet compiled.
  private def evaluate(instance: Expr[Any])(using Quotes): Any =
    import quotes.reflect.*

    def unreadable(term: Tree): Nothing =
      val reason =
        "its instance must be a given of a library, so that the map's keys can be hashed by it "+
        "as it is compiled"

      report.errorAndAbort(s"this map cannot be fixed: $reason", term.pos)

    def binary(symbol: Symbol): String =
      if symbol.owner.isPackageDef
      then
        val prefix = symbol.owner.fullName
        if prefix == "<empty>" then symbol.name else s"$prefix.${symbol.name}"
      else s"${binary(symbol.owner)}${symbol.name}"

    def module(symbol: Symbol, term: Tree): Any =
      val loader = Option(Thread.currentThread.nn.getContextClassLoader)
        . getOrElse(runtimeClass(this).getClassLoader)

      try Class.forName(binary(symbol.moduleClass), true, loader).nn.getField("MODULE$").nn.get(null)
      catch case _: ReflectiveOperationException | _: LinkageError => unreadable(term)

    def read(term: Term): Any = term match
      case Inlined(_, sci.Nil, body)  => read(body)
      case Typed(body, _)            => read(body)
      case Block(sci.Nil, body)      => read(body)
      case TypeApply(function, _)    => read(function)
      case _ if term.symbol.flags.is(Flags.Module) => module(term.symbol, term)

      case Select(qualifier, name) =>
        val owner = read(qualifier)

        try runtimeClass(owner).getMethod(name).nn.invoke(owner)
        catch case _: ReflectiveOperationException | _: LinkageError => unreadable(term)

      case Ident(name) if term.symbol.owner.flags.is(Flags.Module) =>
        val owner = module(term.symbol.owner.companionModule, term)

        try runtimeClass(owner).getMethod(name).nn.invoke(owner)
        catch case _: ReflectiveOperationException | _: LinkageError => unreadable(term)

      case other =>
        unreadable(other)

    read(instance.asTerm)

  // The word kept beside each slot of a fixed map, frozen, for the code `fixed` generates.
  def worded(words: Long*): scala.Array[Long]^{} =
    // [construction-fresh] a fresh array no writer can alias
    caps.unsafe.unsafeAssumePure(words.toArray)

  // A perfect map whose keys are kept by an exact `Discernible`: the instance gives each key one
  // word that no unequal key shares, so the word is what is hashed, and a read is confirmed by
  // comparing it with the word kept beside the slot — one comparison of two `Long`s, with no
  // call to the key and no key fetched.
  abstract class Worded[key, +value]
    ( slots:         scala.Array[Any]^{},
      words:         scala.Array[Long]^{},
      count:         Int,
      displacements: scala.Array[Int]^{},
      exact:         Discernible.Exact[key] )
  extends PerfectMap[key, value](slots, words, count, displacements, exact):

    def word(key: key): Long = exact.word(key)
    protected def confirm(key: key, at: Int): Boolean = true

  // A perfect map whose keys are kept by any other instance — a text's, or a record's of more
  // than one word. What is hashed is the key's digest, or, where two keys' digests are the same,
  // its hash under `seed`, which reads the whole of the key; the digest or hash kept beside the
  // slot rejects almost every absent key without the key being fetched, and `residual` settles
  // the rest. A `seed` of zero means the digest.
  abstract class Digested[key, +value]
    ( slots:         scala.Array[Any]^{},
      words:         scala.Array[Long]^{},
      count:         Int,
      displacements: scala.Array[Int]^{},
      discernible:   key is Discernible,
      val seed:      Long )
  extends PerfectMap[key, value](slots, words, count, displacements, discernible):

    def word(key: key): Long =
      if seed == 0L then discernible.digest(key) else discernible.hash(key, seed)

    protected def confirm(key: key, at: Int): Boolean =
      discernible.residual(key, Universal.cast[key](slots(at << 1)))

  // The first perfect map, which predates `Discernible`, and is to go: a map whose keys were all
  // known when it was made, read through a perfect hash of them: the
  // slot a key would occupy is computed, not searched for, so a read is that computation and
  // one comparison, whether or not the key is there, and the table holds no hashes and need be
  // no larger than its entries. Slot i holds its key at 2i and its value at 2i + 1; an empty
  // slot's key is `null`, and no key is.
  //
  // The hash is the one abstract member, `locate`, because the class that supplies it is
  // generated for one set of keys: by `Map.fixed`, a macro, for keys written in the source, or
  // by code staged when the keys become known (murmuration's `optimize`). A subclass rather
  // than a function held in a field: a call site which only ever sees one such map can then
  // have the hash inlined into its read, where a shared field's call could not be.
  //
  // Like a table from `Map.build`, it stands behind the opaque `Map` as a `MapTable`, equal to
  // the others and hashed like them, and an edit copies its entries into an ordinary table.
  //
  // `displacements` is the table a displacing hash reads, empty for any other. It is held here,
  // frozen, and handed to `locate` as an argument. The generated subclass cannot hold it, since
  // a field there would be an array the checker could not know to be immutable; nor can its
  // code reach a member of this class from inside a splice, which the compiler cannot pickle
  // for an anonymous class.
  abstract class Universal[key, +value]
    ( slots: scala.Array[Any]^{}, count: Int, displacements: scala.Array[Int]^{} )
  extends MapTable[key, value]:

    // The hash, which the generated subclass supplies: the slot `key` occupies if it is
    // defined — always a slot of the table, for any value of the kind the keys are — and -1 for
    // a value of any other kind. `table` is the displacement table.
    def locate(key: Any, table: scala.Array[Int]): Int

    final def index(key: Any): Int = locate(key, displacements)


    // A value of another kind than the keys can still equal one of them, as `1L` equals `1`,
    // so it is looked for the slow way. Bounded by the table.
    private def scan(key: Any): Int =
      var from = 0
      var result = -1

      while result < 0 && from < slots.length do
        val found = slots(from)
        if found != null && Universal.equal(key, found) then result = from >> 1
        from += 2

      result

    private def slot(key: key): Int =
      val at = index(key)

      if at < 0 then scan(key) else if java.util.Objects.equals(key, slots(at << 1)) then at else -1

    def kept: Hashtable.Policy | Null = null
    override def size: Int = count
    override def knownSize: Int = count
    override def isEmpty: Boolean = false
    override def contains(key: key): Boolean = slot(key) >= 0

    override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
      val at = slot(key)
      if at < 0 then default else Universal.cast[value](slots((at << 1) + 1))

    def iterator: scala.collection.Iterator[(key, value)] =
      def occupied(at: Int): Boolean = slots(at << 1) != null

      scala.collection.Iterator.range(0, slots.length >> 1).filter(occupied(_)).map: at =>
        (Universal.cast[key](slots(at << 1)), Universal.cast[value](slots((at << 1) + 1)))

    override def foreachEntry[result](lambda: (key, value) => result): Unit =
      var from = 0

      // Bounded by the table.
      while from < slots.length do
        val key = slots(from)
        if key != null then lambda(Universal.cast[key](key), Universal.cast[value](slots(from + 1)))
        from += 2

// A map whose keys were all known when it was made, read through a perfect hash of them: the
// slot a key would occupy is computed, not searched for, so a read is that computation and one
// or two comparisons, whether or not the key is there, and the table holds no more slots than
// its hash needs. Slot i holds its key at 2i and its value at 2i + 1, and the word that was
// hashed for that key at `words(i)`; an empty slot's key is `null`, and no key is.
//
// The keys are kept by `discernible`, as any other map's are: what is hashed is a word that
// instance gives each key, `word`, and a read is confirmed by `confirm`, which the strategy
// supplies (`PerfectMap.Worded` or `PerfectMap.Digested`).
//
// The hash is `locate`, because the class that supplies it is generated for one set of keys:
// by `Map.fixed`, a macro, for keys written in the source, or by code staged when the keys
// become known (murmuration's `optimize`). A subclass rather than a function held in a field:
// a call site which only ever sees one such map can then have the hash inlined into its read,
// where a shared field's call could not be.
//
// Like a table from `Map.build`, it stands behind the opaque `Map` as a `MapTable`, equal to
// the others and hashed like them, and an edit copies its entries into an ordinary table kept
// by the same instance.
//
// `displacements` is the table a displacing hash reads, empty for any other. It is held here,
// frozen, and handed to `locate` as an argument. The generated subclass cannot hold it, since
// a field there would be an array the checker could not know to be immutable; nor can its
// code reach a member of this class from inside a splice, which the compiler cannot pickle
// for an anonymous class.
abstract class PerfectMap[key, +value]
  ( slots:            scala.Array[Any]^{},
    words:            scala.Array[Long]^{},
    count:            Int,
    displacements:    scala.Array[Int]^{},
    val discernible:  key is Discernible )
extends MapTable[key, value]:

  // The hash, which the generated subclass supplies: the slot a key with this word occupies if
  // it is defined, and always a slot of the table. `table` is the displacement table.
  def locate(word: Long, table: scala.Array[Int]): Int

  final def index(word: Long): Int = locate(word, displacements)

  // The word that is hashed for `key`, and kept beside its slot.
  def word(key: key): Long

  // Whether `key`, whose word is the one kept at slot `at`, is the key there.
  protected def confirm(key: key, at: Int): Boolean

  private def slot(key: key): Int =
    val word = this.word(key)
    val at = index(word)
    if words(at) == word && slots(at << 1) != null && confirm(key, at) then at else -1

  // Kept as a table from `Map.build` would keep them: by nothing of its own when the instance
  // agrees with `==` and `##`.
  def kept: Hashtable.Policy | Null =
    if discernible.native then null else Hashtable.policy(discernible)

  override def size: Int = count
  override def knownSize: Int = count
  override def isEmpty: Boolean = false
  override def contains(key: key): Boolean = slot(key) >= 0

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val at = slot(key)
    if at < 0 then default else Universal.cast[value](slots((at << 1) + 1))

  def iterator: scala.collection.Iterator[(key, value)] =
    def occupied(at: Int): Boolean = slots(at << 1) != null

    scala.collection.Iterator.range(0, slots.length >> 1).filter(occupied(_)).map: at =>
      (Universal.cast[key](slots(at << 1)), Universal.cast[value](slots((at << 1) + 1)))

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    var from = 0

    // Bounded by the table.
    while from < slots.length do
      val key = slots(from)
      if key != null then lambda(Universal.cast[key](key), Universal.cast[value](slots(from + 1)))
      from += 2
