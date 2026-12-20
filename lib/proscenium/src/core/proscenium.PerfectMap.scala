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
  // The body of `locate`: the program run over the word of a key. `table` is as for
  // `PerfectHash.quoted`.
  def discerning(hash: PerfectHash, word: Expr[Long])
    ( table: => Expr[scala.Array[Int]^{caps.any.rd}] )
    ( using Quotes )
  :   Expr[Int] =

    hash.quoted(List.of(sci.List(word)))(table)

  // The instance by which the standard library's own types are kept, for a key of one of them:
  // the instance which a map kept by `==` and `##` has, which it does not record. `null` for a
  // key of any other type.
  def native(key: Any): (Any is Discernible) | Null = key match
    case _: String              => Universal.cast[Any is Discernible](Discernible.Strings)
    case _: java.lang.Integer   => Universal.cast[Any is Discernible](Discernible.Ints)
    case _: java.lang.Long      => Universal.cast[Any is Discernible](Discernible.Longs)
    case _: java.lang.Character => Universal.cast[Any is Discernible](Discernible.Chars)
    case _: java.lang.Short     => Universal.cast[Any is Discernible](Discernible.Shorts)
    case _: java.lang.Byte      => Universal.cast[Any is Discernible](Discernible.Bytes)
    case _                      => null

  // Whether `key` is of the type which `instance`, one of the standard library's, keeps.
  def fits(instance: Any is Discernible, key: Any): Boolean = (instance, key) match
    case (Discernible.Strings, _: String)              => true
    case (Discernible.Ints, _: java.lang.Integer)      => true
    case (Discernible.Longs, _: java.lang.Long)        => true
    case (Discernible.Chars, _: java.lang.Character)   => true
    case (Discernible.Shorts, _: java.lang.Short)      => true
    case (Discernible.Bytes, _: java.lang.Byte)        => true
    case _                                             => false

  // The word `discernible` gives `key` under `seed`: an exact instance's word, whatever the
  // seed; another's digest for a seed of zero, and its seeded hash for any other.
  def word(discernible: Any is Discernible, seed: Long, key: Any): Long = discernible match
    case exact: Discernible.Exact[?] => Universal.cast[Discernible.Exact[Any]](exact).word(key)
    case _ if seed == 0L             => discernible.digest(key)
    case _                           => discernible.hash(key, seed)

  // The most seeds tried for keys whose digests are not all different.
  inline val Seeds = 64

  // What `search` finds for some keys: the seed, the word of each key under it, and either a
  // perfect hash of those words or, when they are every value of a range, `base`, the first of
  // the range, from which a key's slot is its word's distance. Such keys need no hash at all.
  final class Found
    ( val seed: Long, val words: sci.List[Long], val hash: PerfectHash | Null, val base: Long )
  extends caps.Pure:

    def dense: Boolean = hash == null

    def capacity: Int = hash match
      case null              => words.length
      case hash: PerfectHash => hash.capacity

    // The slot of each key, in order.
    def slots: sci.List[Int] = hash match
      case null =>
        words.map: word => (word - base).toInt

      case hash: PerfectHash =>
        val array = scala.Array.from(words)
        sci.List.tabulate(words.length)(hash.slot(array, _))

    // The displacement table the hash reads, if it reads one.
    def table: sci.List[Int] = hash match
      case null              => sci.Nil
      case hash: PerfectHash => sci.List.tabulate(hash.table.length)(hash.table(_))

  // A perfect hash of `keys` by `discernible`. An exact instance's words are tried once, and
  // need no hash if they are every value of a range; any other instance's digests are tried,
  // and then hashes under one seed after another, until some separate the keys.
  def search(keys: sci.Seq[Any], discernible: Any is Discernible): Option[Found] =
    val exact = discernible.isInstanceOf[Discernible.Exact[?]]

    def attempt(seed: Long): Option[Found] =
      if seed >= Seeds then None else
        val words = sci.List.from(keys.map(word(discernible, seed, _)))

        PerfectHash.search(scala.Array.from(words), 1) match
          case null              => if exact then None else attempt(seed + 1)
          case hash: PerfectHash => Some(Found(seed, words, hash, 0L))

    if exact && !keys.isEmpty then
      val words = sci.List.from(keys.map(word(discernible, 0L, _)))
      val base = words.min

      if words.max - base == words.length - 1 then Some(Found(0L, words, null, base))
      else attempt(0L)
    else
      attempt(0L)

  // A perfect map's class, for code which a macro or the staging compiler generates: a subclass
  // of `PerfectMap.Worded` for an exact instance, and of `PerfectMap.Digested` for any other,
  // whose `locate` is `hash` and whose `word` is the instance's own rule, written out inline for
  // the standard library's types, so that a read makes no call to the instance at all.
  def generate[key: Type, value: Type]
    ( instance: Any is Discernible,
      found:    Found,
      layout:   Expr[Layout],
      kept:     Expr[key is Discernible] )
    ( using Quotes )
  :   Expr[PerfectMap[key, value]] =

    val seed = found.seed

    def rule(key: Expr[key]): Expr[Long] = instance match
      case Discernible.Strings if seed == 0L =>
        '{scala.Universal.hashCode(Universal.cast[String]($key)).toLong}

      case Discernible.Ints   => '{Universal.cast[Int]($key).toLong}
      case Discernible.Longs  => '{Universal.cast[Long]($key)}
      case Discernible.Chars  => '{Universal.cast[Char]($key).toLong}
      case Discernible.Shorts => '{Universal.cast[Short]($key).toLong}
      case Discernible.Bytes  => '{Universal.cast[Byte]($key).toLong}

      case _: Discernible.Exact[?] =>
        '{Universal.cast[Discernible.Exact[key]]($kept).word($key)}

      case _ =>
        if seed == 0L then '{$kept.digest($key)} else '{$kept.hash($key, ${Expr(seed)})}

    if found.dense then
      ' {
          new PerfectMap.Dense[key, value]
            ( $layout, Universal.cast[Discernible.Exact[key]]($kept), ${Expr(found.base)} ):

            override def word(key: key): Long = ${rule('key)}
        }
    else if instance.isInstanceOf[Discernible.Exact[?]] then
      ' {
          new PerfectMap.Worded[key, value]
            ( $layout, Universal.cast[Discernible.Exact[key]]($kept) ):

            def locate(word: Long, table: scala.Array[Int]): Int =
              ${discerning(found.hash.nn, 'word)('table)}

            override def word(key: key): Long = ${rule('key)}
        }
    else
      ' {
          new PerfectMap.Digested[key, value]($layout, $kept, ${Expr(seed)}):

            def locate(word: Long, table: scala.Array[Int]): Int =
              ${discerning(found.hash.nn, 'word)('table)}

            override def word(key: key): Long = ${rule('key)}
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

    val table = laid[key, value](entries, "map")
    '{Map.perfected[key, value]($table)}

  // `Set.fixed`: the same, for a set, whose elements are a perfect map's keys, each with no
  // value.
  def fixedSet[element: Type](elements: Expr[sci.Seq[element]])(using Quotes)
  :   Expr[Set[element]] =

    elements match
      case Varargs(items) =>
        val entries = Varargs(items.map { item => '{($item, ())} })
        val table = laid[element, Unit](entries, "set")
        '{Set.perfected[element]($table)}

      case _ =>
        quotes.reflect.report.errorAndAbort
          ( "the elements of a fixed set must be written out where it is made" )

  // The perfect table of a fixed map or set, of which `noun` is the name in any error.
  private def laid[key: Type, value: Type](entries: Expr[sci.Seq[(key, value)]], noun: String)
    ( using Quotes )
  :   Expr[PerfectMap[key, value]] =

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
          report.errorAndAbort(s"a key of a fixed $noun must be a literal", other.pos)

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

        if count == 0 then report.errorAndAbort(s"a fixed $noun must have at least one entry")

        if count > Limit then
          val advice =
            if noun == "map" then "build it with `Map.build` instead"
            else "build it with `Set.build` instead"

          report.errorAndAbort
            ( s"a fixed $noun can have at most $Limit entries, not $count; $advice" )

        val instance: Expr[key is Discernible] =
          Expr.summon[key is Discernible].getOrElse:
            report.errorAndAbort(s"the keys of a fixed $noun must have a `Discernible` instance")

        // The instance the map will be read by, as the program will have it: the words of the
        // literal keys are worked out here by its own rule, and so agree with it when it runs.
        val discernible: Any is Discernible = Universal.cast[Any is Discernible](evaluate(instance))

        try
          // Bounded by the keys: each is compared with those after it, by the instance.
          keys.zipWithIndex.foreach: (key, index) =>
            if keys.drop(index + 1).exists(discernible.equal(key, _))
            then report.errorAndAbort(s"the key $key is given more than once in a fixed $noun")

          search(keys, discernible) match
            case None =>
              val reason = s"none of $Seeds hashes of the keys separated them"

              report.errorAndAbort
                ( s"no perfect hash was found for this fixed $noun's keys; $reason" )

            case Some(found) =>
              val capacity = found.capacity
              val slotted = found.slots
              val positions = slotted.map(Expr(_))
              val table = found.table.map(Expr(_))
              val byPosition = slotted.zip(found.words).toMap

              // A dense table reads no words, so it is given none.
              val laid =
                if found.dense then sci.Nil
                else sci.List.tabulate(capacity): at => Expr(byPosition.getOrElse(at, 0L))

              val made =
                generate[key, value]
                  ( discernible,
                    found,
                    ' {
                        Layout
                          ( slots
                              ( ${Expr(capacity)},
                                scala.Array[Int](${Varargs(positions)}*),
                                $entries ),
                            worded(${Varargs(laid)}*),
                            ${Expr(count)},
                            tabled(${Varargs(table)}*) )
                      },
                    instance )

              made

        catch case _: ClassCastException =>
          report.errorAndAbort(s"the keys of a fixed $noun are not of the type its instance keeps")

      case _ =>
        report.errorAndAbort(s"the entries of a fixed $noun must be written out where it is made")

  // The value of a given, read where the code that summons it is being compiled: the object it
  // is a member of is loaded, by the classloader this macro was, and the given is read from it.
  // Only a given which is a member of an object, or of one nested in an object, and has no
  // parameters but types, can be read this way, which every library's instances are; one
  // defined in the code being compiled cannot be, since that code is not yet compiled.
  private def evaluate(instance: Expr[Any])(using Quotes): Any =
    import quotes.reflect.*

    def unreadable(term: Tree): Nothing =
      val reason =
        "its instance must be a given of a library, so that the map's keys can be hashed by it " +
          "as it is compiled"

      report.errorAndAbort(s"this cannot be fixed: $reason", term.pos)

    def binary(symbol: Symbol): String =
      if symbol.owner.isPackageDef
      then
        val prefix = symbol.owner.fullName
        if prefix == "<empty>" then symbol.name else s"$prefix.${symbol.name}"
      else
        s"${binary(symbol.owner)}${symbol.name}"

    def module(symbol: Symbol, term: Tree): Any =
      val loader = Option(Thread.currentThread.nn.getContextClassLoader)
        . getOrElse(runtimeClass(this).getClassLoader)

      try
        Class.forName(binary(symbol.moduleClass), true, loader).nn.getField("MODULE$").nn.get(null)
      catch case _: ReflectiveOperationException | _: LinkageError => unreadable(term)

    def read(term: Term): Any = term match
      case Inlined(_, sci.Nil, body)               => read(body)
      case Typed(body, _)                          => read(body)
      case Block(sci.Nil, body)                    => read(body)
      case TypeApply(function, _)                  => read(function)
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

  // The tables of a perfect map: slot i holds its key at `slots(2i)` and its value at
  // `slots(2i + 1)`, and the word that was hashed for that key at `words(i)`; an empty slot's
  // key is `null`, and no key is. `displacements` is the table a displacing hash reads, empty
  // for any other. One value, so that code generated for a map can hand all of them on at once.
  final class Layout
    ( val slots:         scala.Array[Any]^{},
      val words:         scala.Array[Long]^{},
      val count:         Int,
      val displacements: scala.Array[Int]^{} )
  extends caps.Pure

  // A perfect map whose keys are kept by an exact `Discernible`: the instance gives each key one
  // word that no unequal key shares, so the word is what is hashed, and a read is confirmed by
  // comparing it with the word kept beside the slot — one comparison of two `Long`s, with no
  // call to the key and no key fetched.
  abstract class Worded[key, +value](layout: Layout, exact: Discernible.Exact[key])
  extends PerfectMap[key, value](layout, exact):
    def word(key: key): Long = exact.word(key)
    protected def confirm(key: key, at: Int): Boolean = true

  // A perfect map whose keys are kept by any other instance — a text's, or a record's of more
  // than one word. What is hashed is the key's digest, or, where two keys' digests are the same,
  // its hash under `seed`, which reads the whole of the key; the digest or hash kept beside the
  // slot rejects almost every absent key without the key being fetched, and `residual` settles
  // the rest. A `seed` of zero means the digest.
  abstract class Digested[key, +value]
    ( layout: Layout, discernible: key is Discernible, val seed: Long )
  extends PerfectMap[key, value](layout, discernible):

    def word(key: key): Long =
      if seed == 0L then discernible.digest(key) else discernible.hash(key, seed)

    protected def confirm(key: key, at: Int): Boolean =
      discernible.residual(key, Universal.cast[key](layout.slots(at << 1)))

  // A perfect map whose keys are kept by an exact instance and whose words are every value of
  // a range, from `base`, as an enumeration's are: a key's slot is its word's distance from
  // `base`, and every slot is full, so a read is a subtraction and a comparison, and no word is
  // kept or compared. The keys are kept, for the map to be traversed, but never read.
  abstract class Dense[key, +value](layout: Layout, exact: Discernible.Exact[key], val base: Long)
  extends Worded[key, value](layout, exact):
    private val count: Int = layout.count

    final def locate(word: Long, table: scala.Array[Int]): Int =
      val at = word - base
      if at >= 0L && at < count then at.toInt else 0

    override protected def slot(key: key): Int =
      val at = this.word(key) - base
      if at >= 0L && at < count then at.toInt else -1

// A map whose keys were all known when it was made, read through a perfect hash of them: the
// slot a key would occupy is computed, not searched for, so a read is that computation and one
// or two comparisons, whether or not the key is there, and the table holds no more slots than
// its hash needs. Its tables are a `PerfectMap.Layout`.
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
// The displacement table is held here, frozen, and handed to `locate` as an argument. The
// generated subclass cannot hold it, since a field there would be an array the checker could
// not know to be immutable; nor can its code reach a member of this class from inside a
// splice, which the compiler cannot pickle for an anonymous class.
abstract class PerfectMap[key, +value]
  ( layout: PerfectMap.Layout, val discernible: key is Discernible )
extends MapTable[key, value]:
  private val slots: scala.Array[Any]^{} = layout.slots
  private val words: scala.Array[Long]^{} = layout.words
  private val count: Int = layout.count
  private val displacements: scala.Array[Int]^{} = layout.displacements

  // The hash, which the generated subclass supplies: the slot a key with this word occupies if
  // it is defined, and always a slot of the table. `table` is the displacement table.
  def locate(word: Long, table: scala.Array[Int]): Int

  final def index(word: Long): Int = locate(word, displacements)

  // The word that is hashed for `key`, and kept beside its slot.
  def word(key: key): Long

  // Whether `key`, whose word is the one kept at slot `at`, is the key there.
  protected def confirm(key: key, at: Int): Boolean

  protected def slot(key: key): Int =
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
