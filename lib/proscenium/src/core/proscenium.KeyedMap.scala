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

import scala.collection.immutable as sci

// A persistent map whose keys are kept by a `Discernible`: what a table of such keys becomes
// on its first update (see `DiscernedMap`), and stays through every one after. It stands
// behind the opaque `Map` as a standard-library immutable map, and keeps its instance through
// everything which gives another map of the same keys.
//
// It is a hash-array-mapped trie in the compressed form (CHAMP; Steindorfer and Vinju, 2015),
// the structure of the standard library's `HashMap`, which cannot be used here because it is
// written for `==` and `##`. A node branches thirty-two ways on five bits of a key's hash,
// lowest first, and holds only the entries and subnodes it has, located by two bitmaps. Every
// entry's hash is kept beside it in full, so a lookup that reaches an entry compares hashes
// and then asks only the instance's `residual`. An update copies the nodes on one path and
// shares every other.
private[proscenium] object KeyedMap:
  import Hashtable.Policy

  // What `get` gives for a key that is not there. Its `equals` is identity.
  object Missing

  inline val Bits = 5
  inline val Depth = 64

  inline def fragment(hash: Long, shift: Int): Int = (hash >>> shift).toInt & 31

  // Whether two values are the same object, which is how an update knows it changes nothing.
  // Values of any type are compared, so each is seen as a reference first.
  private def identical(left: Any, right: Any): Boolean =
    Universal.eq(Universal.cast[AnyRef](left), Universal.cast[AnyRef](right))

  // [construction-fresh] an array made and filled by the method that hands it here, and never
  // written again
  private def frozen(array: scala.Array[Any]^): scala.Array[Any]^{} =
    scala.caps.unsafe.unsafeAssumePure(array)

  // [construction-fresh] as for the entries
  private def frozen(array: scala.Array[Long]^): scala.Array[Long]^{} =
    scala.caps.unsafe.unsafeAssumePure(array)

  sealed abstract class Node extends scala.caps.Pure:
    def size: Int

    // The value for `key`, or `Missing`.
    def get(key: Any, hash: Long, shift: Int, policy: Policy): Any

    // This node if nothing changes, which is how a caller knows that nothing did. A key already
    // held is kept, as a standard-library map keeps it: only the value changes.
    def updated(key: Any, value: Any, hash: Long, shift: Int, policy: Policy): Node

    // This node if the key is not there. A node left with one entry is returned as a `Branch`
    // of that entry alone, laid out as a root, for the node above to take the entry from.
    def removed(key: Any, hash: Long, shift: Int, policy: Policy): Node

    def iterator: scala.collection.Iterator[(Any, Any)]
    def foreach(lambda: (Any, Any) => Any): Unit

  val empty: Branch =
    new Branch(0, 0, frozen(new scala.Array[Any](0)), frozen(new scala.Array[Long](0)), 0)

  private def single(key: Any, value: Any, hash: Long): Branch =
    val content: scala.Array[Any]^ = new scala.Array[Any](2)
    content(0) = key
    content(1) = value
    val hashes: scala.Array[Long]^ = new scala.Array[Long](1)
    hashes(0) = hash
    new Branch(1 << fragment(hash, 0), 0, frozen(content), frozen(hashes), 1)

  // The node for two entries with different keys, which share every bit of their hashes below
  // `shift`.
  private def pair
    ( key0: Any, value0: Any, hash0: Long, key1: Any, value1: Any, hash1: Long, shift: Int )
  :   Node =

    if shift >= Depth then
      val content: scala.Array[Any]^ = new scala.Array[Any](4)
      content(0) = key0
      content(1) = value0
      content(2) = key1
      content(3) = value1
      new Collision(hash0, frozen(content))
    else
      val fragment0 = fragment(hash0, shift)
      val fragment1 = fragment(hash1, shift)

      if fragment0 == fragment1 then
        val content: scala.Array[Any]^ = new scala.Array[Any](1)
        content(0) = pair(key0, value0, hash0, key1, value1, hash1, shift + Bits)
        new Branch(0, 1 << fragment0, frozen(content), frozen(new scala.Array[Long](0)), 2)
      else
        val content: scala.Array[Any]^ = new scala.Array[Any](4)
        val hashes: scala.Array[Long]^ = new scala.Array[Long](2)
        val first = if fragment0 < fragment1 then 0 else 1
        content(first << 1) = key0
        content((first << 1) + 1) = value0
        hashes(first) = hash0
        content((1 - first) << 1) = key1
        content(((1 - first) << 1) + 1) = value1
        hashes(1 - first) = hash1
        new Branch((1 << fragment0) | (1 << fragment1), 0, frozen(content), frozen(hashes), 2)

  // Entries lie at the front of `content`, key then value, in the order of their bits in
  // `entries`, with their hashes in the same order in `hashes`; subnodes lie at the back, in
  // the reverse of the order of their bits in `nodes`. No bit is set in both.
  final class Branch
    ( val entries: Int,
      val nodes:   Int,
      val content: scala.Array[Any]^{},
      val hashes:  scala.Array[Long]^{},
      val size:    Int )
  extends Node:

    private inline def entry(bit: Int): Int = Integer.bitCount(entries & (bit - 1))

    private inline def place(bit: Int): Int =
      content.length - 1 - Integer.bitCount(nodes & (bit - 1))

    def get(key: Any, hash: Long, shift: Int, policy: Policy): Any =
      val bit = 1 << fragment(hash, shift)

      if (entries & bit) != 0 then
        val index = entry(bit)

        if hashes(index) == hash && policy.residual(key, content(index << 1))
        then content((index << 1) + 1)
        else Missing
      else if (nodes & bit) != 0 then
        Universal.cast[Node](content(place(bit))).get(key, hash, shift + Bits, policy)
      else
        Missing

    def updated(key: Any, value: Any, hash: Long, shift: Int, policy: Policy): Node =
      val bit = 1 << fragment(hash, shift)

      if (entries & bit) != 0 then
        val index = entry(bit)
        val held = content(index << 1)
        val current = content((index << 1) + 1)

        if hashes(index) == hash && policy.residual(key, held) then
          if identical(current, value) then this else
            val content2: scala.Array[Any]^ = content.clone()
            content2((index << 1) + 1) = value
            new Branch(entries, nodes, frozen(content2), hashes, size)
        else
          val below = pair(held, current, hashes(index), key, value, hash, shift + Bits)
          lowered(bit, index, below)
      else if (nodes & bit) != 0 then
        val at = place(bit)
        val below = Universal.cast[Node](content(at))
        val below2 = below.updated(key, value, hash, shift + Bits, policy)

        if Universal.eq(below2, below) then this else
          val content2: scala.Array[Any]^ = content.clone()
          content2(at) = below2
          new Branch(entries, nodes, frozen(content2), hashes, size - below.size + below2.size)
      else
        inserted(bit, key, value, hash)

    def removed(key: Any, hash: Long, shift: Int, policy: Policy): Node =
      val bit = 1 << fragment(hash, shift)

      if (entries & bit) != 0 then
        val index = entry(bit)

        if hashes(index) != hash || !policy.residual(key, content(index << 1)) then this
        else if size == 2 && nodes == 0 then
          val other = 1 - index
          single(content(other << 1), content((other << 1) + 1), hashes(other))
        else
          deleted(bit, index)
      else if (nodes & bit) != 0 then
        val at = place(bit)
        val below = Universal.cast[Node](content(at))
        val below2 = below.removed(key, hash, shift + Bits, policy)

        if Universal.eq(below2, below) then this
        else if below2.size == 1 then
          // The subnode is down to one entry. If it was all this node had, the entry goes on
          // up; otherwise it is taken into this node in the subnode's place.
          if size == below.size then below2 else raised(bit, at, Universal.cast[Branch](below2))
        else
          val content2: scala.Array[Any]^ = content.clone()
          content2(at) = below2
          new Branch(entries, nodes, frozen(content2), hashes, size - 1)
      else
        this

    // A new entry at `bit`, which is set in neither bitmap.
    private def inserted(bit: Int, key: Any, value: Any, hash: Long): Branch =
      val index = entry(bit)
      val count = hashes.length
      val content2: scala.Array[Any]^ = new scala.Array[Any](content.length + 2)
      val hashes2: scala.Array[Long]^ = new scala.Array[Long](count + 1)
      java.lang.System.arraycopy(content, 0, content2, 0, index << 1)
      content2(index << 1) = key
      content2((index << 1) + 1) = value

      java.lang.System.arraycopy
        ( content, index << 1, content2, (index << 1) + 2, content.length - (index << 1) )

      java.lang.System.arraycopy(hashes, 0, hashes2, 0, index)
      hashes2(index) = hash
      java.lang.System.arraycopy(hashes, index, hashes2, index + 1, count - index)
      new Branch(entries | bit, nodes, frozen(content2), frozen(hashes2), size + 1)

    // Without the entry at `bit`, which is the entry numbered `index`.
    private def deleted(bit: Int, index: Int): Branch =
      val count = hashes.length
      val content2: scala.Array[Any]^ = new scala.Array[Any](content.length - 2)
      val hashes2: scala.Array[Long]^ = new scala.Array[Long](count - 1)
      java.lang.System.arraycopy(content, 0, content2, 0, index << 1)

      java.lang.System.arraycopy
        ( content, (index << 1) + 2, content2, index << 1, content.length - (index << 1) - 2 )

      java.lang.System.arraycopy(hashes, 0, hashes2, 0, index)
      java.lang.System.arraycopy(hashes, index + 1, hashes2, index, count - index - 1)
      new Branch(entries ^ bit, nodes, frozen(content2), frozen(hashes2), size - 1)

    // The entry numbered `index`, at `bit`, replaced by the subnode `below`, which holds it
    // and one more.
    private def lowered(bit: Int, index: Int, below: Node): Branch =
      val count = hashes.length
      val content2: scala.Array[Any]^ = new scala.Array[Any](content.length - 1)
      val hashes2: scala.Array[Long]^ = new scala.Array[Long](count - 1)
      // Where the subnode goes among the others, counted from the back of the new content.
      val at = content2.length - 1 - Integer.bitCount(nodes & (bit - 1))
      java.lang.System.arraycopy(content, 0, content2, 0, index << 1)
      java.lang.System.arraycopy(content, (index << 1) + 2, content2, index << 1, at - (index << 1))
      content2(at) = below
      java.lang.System.arraycopy(content, at + 2, content2, at + 1, content.length - at - 2)
      java.lang.System.arraycopy(hashes, 0, hashes2, 0, index)
      java.lang.System.arraycopy(hashes, index + 1, hashes2, index, count - index - 1)
      new Branch(entries ^ bit, nodes | bit, frozen(content2), frozen(hashes2), size + 1)

    // The subnode at `bit`, which lies at `at`, replaced by the one entry `below` is down to.
    private def raised(bit: Int, at: Int, below: Branch): Branch =
      val index = entry(bit)
      val count = hashes.length
      val content2: scala.Array[Any]^ = new scala.Array[Any](content.length + 1)
      val hashes2: scala.Array[Long]^ = new scala.Array[Long](count + 1)
      java.lang.System.arraycopy(content, 0, content2, 0, index << 1)
      content2(index << 1) = below.content(0)
      content2((index << 1) + 1) = below.content(1)
      java.lang.System.arraycopy(content, index << 1, content2, (index << 1) + 2, at - (index << 1))
      java.lang.System.arraycopy(content, at + 1, content2, at + 2, content.length - at - 1)
      java.lang.System.arraycopy(hashes, 0, hashes2, 0, index)
      hashes2(index) = below.hashes(0)
      java.lang.System.arraycopy(hashes, index, hashes2, index + 1, count - index)
      new Branch(entries | bit, nodes ^ bit, frozen(content2), frozen(hashes2), size - 1)

    // Over the positions rather than a cursor of its own: the standard library's range
    // iterators hold the place, and the closures hold only this node.
    def iterator: scala.collection.Iterator[(Any, Any)] =
      val count = hashes.length

      val own = scala.collection.Iterator.range(0, count).map: index =>
        (content(index << 1), content((index << 1) + 1))

      val below = scala.collection.Iterator.range(count << 1, content.length).flatMap: at =>
        Universal.cast[Node](content(at)).iterator

      own ++ below

    def foreach(lambda: (Any, Any) => Any): Unit =
      val count = hashes.length
      var index = 0

      // Bounded by the entries.
      while index < count do
        lambda(content(index << 1), content((index << 1) + 1))
        index += 1

      index = count << 1

      // Bounded by the subnodes.
      while index < content.length do
        Universal.cast[Node](content(index)).foreach(lambda)
        index += 1

  // Entries whose hashes are the same in every bit, key then value: they are told apart by
  // the instance alone. There are always at least two.
  final class Collision(val hash: Long, val content: scala.Array[Any]^{}) extends Node:
    def size: Int = content.length >> 1

    // The position of the key in `content`, or -1.
    private def find(key: Any, policy: Policy): Int =
      var index = 0
      var result = -1

      // Bounded by the entries.
      while result < 0 && index < content.length do
        if policy.residual(key, content(index)) then result = index else index += 2

      result

    def get(key: Any, hash: Long, shift: Int, policy: Policy): Any =
      val index = if hash == this.hash then find(key, policy) else -1
      if index < 0 then Missing else content(index + 1)

    def updated(key: Any, value: Any, hash: Long, shift: Int, policy: Policy): Node =
      val index = find(key, policy)

      if index < 0 then
        val content2: scala.Array[Any]^ = new scala.Array[Any](content.length + 2)
        java.lang.System.arraycopy(content, 0, content2, 0, content.length)
        content2(content.length) = key
        content2(content.length + 1) = value
        new Collision(hash, frozen(content2))
      else if identical(content(index + 1), value) then
        this
      else
        val content2: scala.Array[Any]^ = content.clone()
        content2(index + 1) = value
        new Collision(hash, frozen(content2))

    def removed(key: Any, hash: Long, shift: Int, policy: Policy): Node =
      val index = if hash == this.hash then find(key, policy) else -1

      if index < 0 then this
      else if content.length == 4 then
        val other = 2 - index
        single(content(other), content(other + 1), hash)
      else
        val content2: scala.Array[Any]^ = new scala.Array[Any](content.length - 2)
        java.lang.System.arraycopy(content, 0, content2, 0, index)
        java.lang.System.arraycopy(content, index + 2, content2, index, content.length - index - 2)
        new Collision(hash, frozen(content2))

    def iterator: scala.collection.Iterator[(Any, Any)] =
      scala.collection.Iterator.range(0, content.length >> 1).map: index =>
        (content(index << 1), content((index << 1) + 1))

    def foreach(lambda: (Any, Any) => Any): Unit =
      var index = 0

      // Bounded by the entries.
      while index < content.length do
        lambda(content(index), content(index + 1))
        index += 2

  def empty[key, value](discernible: key is Discernible): KeyedMap[key, value] =
    new KeyedMap(discernible, empty)

private[proscenium] final class KeyedMap[key, +value]
  ( val discernible: key is Discernible, root: KeyedMap.Node )
extends sci.AbstractMap[key, value]:

  private def policy: Hashtable.Policy = Hashtable.policy(discernible)
  private def find(key: key): Any = root.get(key, discernible.hash(key), 0, policy)

  override def size: Int = root.size
  override def knownSize: Int = root.size
  override def isEmpty: Boolean = root.size == 0
  override def contains(key: key): Boolean = !Universal.equals(KeyedMap.Missing, find(key))

  override def apply(key: key): value =
    val found = find(key)
    if Universal.equals(KeyedMap.Missing, found) then default(key) else Universal.cast[value](found)

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val found = find(key)
    if Universal.equals(KeyedMap.Missing, found) then default else Universal.cast[value](found)

  def get(key: key): scala.Option[value] =
    val found = find(key)
    if Universal.equals(KeyedMap.Missing, found) then scala.None else scala.Some(Universal.cast[value](found))

  def iterator: scala.collection.Iterator[(key, value)] =
    Universal.cast[scala.collection.Iterator[(key, value)]](root.iterator)

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    root.foreach(Universal.cast[(Any, Any) => Any](lambda))

  def removed(key: key): KeyedMap[key, value] =
    val root2 = root.removed(key, discernible.hash(key), 0, policy)
    if Universal.eq(root2, root) then this else new KeyedMap(discernible, root2)

  def updated[value2 >: value](key: key, value: value2): KeyedMap[key, value2] =
    val root2 = root.updated(key, value, discernible.hash(key), 0, policy)
    if Universal.eq(root2, root) then this else new KeyedMap[key, value2](discernible, root2)
