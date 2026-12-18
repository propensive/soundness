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

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import quantitative.*
import sedentary.*
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// Whether keeping a map's keys by a `Discernible` costs anything against `equals` and
// `hashCode`. Each key type is declared twice with the same fields: once deriving an instance,
// so that its maps are tables hashed and compared by it, and once plain, so that its maps are
// the universal table. `Trusted` is the plain keys in the table of the first, by the universal
// instance: what the universal table would cost if there were only the one. The standard
// library's persistent map of the plain keys is the last engine. The maps are read through the `stdlib` bridge, as the standard library's own is, so
// that all three engines are called the same way.
enum Engine:
  case Discerned, Trusted, Universal, Stdlib

// The same question of a set, which has no table of its own: it is the keys of a map. And of
// the persistent trie a map of discerned keys grows when it is updated, against the standard
// library's, which is what a universal map grows.
enum Kept:
  case Discerned, Universal, Stdlib

enum Grown:
  case Discerned, Stdlib

// A map from `Int` to `Int`: the unboxed table `Map.build` makes, the generic table of boxes,
// and the standard library's.
enum Unboxing:
  case Unboxed, Generic, Stdlib

// Whether the instance's own `equal` and `hash` cost more than a case class's `==` and `##`.
enum Comparison:
  case Instance, Native

// Two exact fields: every comparison is of words, and a stored hash that matches leaves one
// field to compare.
case class Scene(act: Int, number: Int) derives Discernible
case class PlainScene(act: Int, number: Int)

object PlainScene:
  // By the universal `==` and `##`, which is what the plain keys are measured with.
  given discernible: PlainScene is Discernible =
    Universal.cast[PlainScene is Discernible](Equatable.Universal)

// A string and an exact field: the string is compared by its own `equals`, and a stored hash
// that matches spares the integer.
case class Role(name: String, act: Int) derives Discernible
case class PlainRole(name: String, act: Int)

object PlainRole:
  // By the universal `==` and `##`, as `PlainScene` is.
  given discernible: PlainRole is Discernible =
    Universal.cast[PlainRole is Discernible](Equatable.Universal)

object Benchmarks extends Suite("discernible-bench", m"Proscenium key benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  inline val size = 1024

  // Small enough to stay in the nearest cache, and large enough to leave it.
  val few: IntData = new IntData(1024)
  val many: IntData = new IntData(1 << 20)

  val names: Array[String]^{} = Array.tabulate(size) { index => "player-"+index }

  // Keys looked up are fresh objects equal to those stored, never the stored ones, so that a
  // reference comparison settles nothing.
  val scenes: Array[Scene]^{} =
    Array.tabulate(size) { index => Scene(index%37, index) }

  val scenes2: Array[Scene]^{} =
    Array.tabulate(size) { index => Scene(index%37, index) }

  val plainScenes: Array[PlainScene]^{} =
    Array.tabulate(size) { index => PlainScene(index%37, index) }

  val plainScenes2: Array[PlainScene]^{} =
    Array.tabulate(size) { index => PlainScene(index%37, index) }

  val roles: Array[Role]^{} =
    Array.tabulate(size) { index => Role(names(index), index%5) }

  val roles2: Array[Role]^{} =
    Array.tabulate(size) { index => Role(new String(names(index)), index%5) }

  val plainRoles: Array[PlainRole]^{} =
    Array.tabulate(size) { index => PlainRole(names(index), index%5) }

  val plainRoles2: Array[PlainRole]^{} =
    Array.tabulate(size) { index => PlainRole(new String(names(index)), index%5) }

  def buildScenes(): sci.Map[Scene, Int] =
    val built = Map.build[Scene, Int]: map =>
      (0 until size).foreach { index => map(scenes(index)) = index }

    built.stdlib

  def buildPlainScenes(): sci.Map[PlainScene, Int] =
    val built = Map.build[PlainScene, Int]: map =>
      (0 until size).foreach { index => map(plainScenes(index)) = index }

    built.stdlib

  // The plain keys by the universal instance, in the table that is hashed by an instance.
  def trusted[key](keys: Array[key]^{}): sci.Map[key, Int] =
    val policy = Hashtable.policy(Universal.cast[key is Discernible](Equatable.Universal))
    val builder: Registry[key, Int]^ = new Registry[key, Int](policy)
    var index = 0

    // Bounded by the keys.
    while index < size do
      builder(keys(index)) = index
      index += 1

    builder.result().view

  def buildTrustedScenes(): sci.Map[PlainScene, Int] = trusted(plainScenes)
  def buildTrustedRoles(): sci.Map[PlainRole, Int] = trusted(plainRoles)

  def buildStdlibScenes(): sci.Map[PlainScene, Int] =
    val builder = sci.HashMap.newBuilder[PlainScene, Int]
    (0 until size).foreach { index => builder.addOne((plainScenes(index), index)) }
    builder.result()

  def buildRoles(): sci.Map[Role, Int] =
    val built = Map.build[Role, Int]: map =>
      (0 until size).foreach { index => map(roles(index)) = index }

    built.stdlib

  def buildPlainRoles(): sci.Map[PlainRole, Int] =
    val built = Map.build[PlainRole, Int]: map =>
      (0 until size).foreach { index => map(plainRoles(index)) = index }

    built.stdlib

  def buildStdlibRoles(): sci.Map[PlainRole, Int] =
    val builder = sci.HashMap.newBuilder[PlainRole, Int]
    (0 until size).foreach { index => builder.addOne((plainRoles(index), index)) }
    builder.result()

  lazy val sceneMap: sci.Map[Scene, Int] = buildScenes()
  lazy val plainSceneMap: sci.Map[PlainScene, Int] = buildPlainScenes()
  lazy val trustedSceneMap: sci.Map[PlainScene, Int] = buildTrustedScenes()
  lazy val trustedRoleMap: sci.Map[PlainRole, Int] = buildTrustedRoles()
  lazy val stdlibSceneMap: sci.Map[PlainScene, Int] = buildStdlibScenes()
  lazy val roleMap: sci.Map[Role, Int] = buildRoles()
  lazy val plainRoleMap: sci.Map[PlainRole, Int] = buildPlainRoles()
  lazy val stdlibRoleMap: sci.Map[PlainRole, Int] = buildStdlibRoles()

  // Every key looked up once, and the values summed so that no lookup can be dropped.
  def lookup[key](map: sci.Map[key, Int], keys: Array[key]^{}): Int =
    var total = 0
    var index = 0

    // Bounded by the keys.
    while index < size do
      total += map.getOrElse(keys(index), -1)
      index += 1

    total

  def lookupScenes(): Int = lookup(sceneMap, scenes2)
  def lookupPlainScenes(): Int = lookup(plainSceneMap, plainScenes2)
  def lookupTrustedScenes(): Int = lookup(trustedSceneMap, plainScenes2)
  def lookupTrustedRoles(): Int = lookup(trustedRoleMap, plainRoles2)
  def lookupStdlibScenes(): Int = lookup(stdlibSceneMap, plainScenes2)
  def lookupRoles(): Int = lookup(roleMap, roles2)
  def lookupPlainRoles(): Int = lookup(plainRoleMap, plainRoles2)
  def lookupStdlibRoles(): Int = lookup(stdlibRoleMap, plainRoles2)

  def buildSceneSet(): sci.Set[Scene] =
    val built = Set.build[Scene]: set =>
      (0 until size).foreach { index => set.add(scenes(index)) }

    built.stdlib

  def buildPlainSceneSet(): sci.Set[PlainScene] =
    val built = Set.build[PlainScene]: set =>
      (0 until size).foreach { index => set.add(plainScenes(index)) }

    built.stdlib

  def buildStdlibSceneSet(): sci.Set[PlainScene] =
    val builder = sci.HashSet.newBuilder[PlainScene]
    (0 until size).foreach { index => builder.addOne(plainScenes(index)) }
    builder.result()

  def buildRoleSet(): sci.Set[Role] =
    val built = Set.build[Role]: set =>
      (0 until size).foreach { index => set.add(roles(index)) }

    built.stdlib

  def buildPlainRoleSet(): sci.Set[PlainRole] =
    val built = Set.build[PlainRole]: set =>
      (0 until size).foreach { index => set.add(plainRoles(index)) }

    built.stdlib

  def buildStdlibRoleSet(): sci.Set[PlainRole] =
    val builder = sci.HashSet.newBuilder[PlainRole]
    (0 until size).foreach { index => builder.addOne(plainRoles(index)) }
    builder.result()

  lazy val sceneSet: sci.Set[Scene] = buildSceneSet()
  lazy val plainSceneSet: sci.Set[PlainScene] = buildPlainSceneSet()
  lazy val stdlibSceneSet: sci.Set[PlainScene] = buildStdlibSceneSet()
  lazy val roleSet: sci.Set[Role] = buildRoleSet()
  lazy val plainRoleSet: sci.Set[PlainRole] = buildPlainRoleSet()
  lazy val stdlibRoleSet: sci.Set[PlainRole] = buildStdlibRoleSet()

  // Every element asked for once, by a fresh object equal to the one in the set.
  def members[element](set: sci.Set[element], present: Array[element]^{}): Int =
    var total = 0
    var index = 0

    // Bounded by the elements.
    while index < size do
      if set.contains(present(index)) then total += 1
      index += 1

    total

  def membersScenes(): Int = members(sceneSet, scenes2)
  def membersPlainScenes(): Int = members(plainSceneSet, plainScenes2)
  def membersStdlibScenes(): Int = members(stdlibSceneSet, plainScenes2)
  def membersRoles(): Int = members(roleSet, roles2)
  def membersPlainRoles(): Int = members(plainRoleSet, plainRoles2)
  def membersStdlibRoles(): Int = members(stdlibRoleSet, plainRoles2)

  // A persistent map grown one key at a time from empty: the trie of discerned keys against
  // the standard library's.
  lazy val noScenes: sci.Map[Scene, Int] = Map.build[Scene, Int] { map => () }.stdlib
  lazy val noRoles: sci.Map[Role, Int] = Map.build[Role, Int] { map => () }.stdlib

  def grow[key](empty: sci.Map[key, Int], keys: Array[key]^{}): sci.Map[key, Int] =
    var map = empty
    var index = 0

    // Bounded by the keys.
    while index < size do
      map = map.updated(keys(index), index)
      index += 1

    map

  // The table behind a view, which is what `stdlib` gives of a map or a set.
  def table(collection: Any): Any = Universal.cast[Matchable](collection) match
    case view: MapView[?, ?] => view.table
    case view: SetView[?]    => view.table
    case other               => other

  def growScenes(): sci.Map[Scene, Int] = grow(noScenes, scenes)
  def growStdlibScenes(): sci.Map[PlainScene, Int] = grow(sci.HashMap.empty, plainScenes)
  def growRoles(): sci.Map[Role, Int] = grow(noRoles, roles)
  def growStdlibRoles(): sci.Map[PlainRole, Int] = grow(sci.HashMap.empty, plainRoles)

  lazy val grownScenes: sci.Map[Scene, Int] = growScenes()
  lazy val grownStdlibScenes: sci.Map[PlainScene, Int] = growStdlibScenes()
  lazy val grownRoles: sci.Map[Role, Int] = growRoles()
  lazy val grownStdlibRoles: sci.Map[PlainRole, Int] = growStdlibRoles()

  def lookupGrownScenes(): Int = lookup(grownScenes, scenes2)
  def lookupGrownStdlibScenes(): Int = lookup(grownStdlibScenes, plainScenes2)
  def lookupGrownRoles(): Int = lookup(grownRoles, roles2)
  def lookupGrownStdlibRoles(): Int = lookup(grownStdlibRoles, plainRoles2)

  // Each key hashed, and compared with its equal and with its neighbour.
  def discernScenes(): Long =
    val discernible = summon[Scene is Discernible]
    var total = 0L
    var index = 0

    // Bounded by the keys.
    while index < size do
      val scene = scenes(index)
      total += discernible.hash(scene)
      if discernible.equal(scene, scenes2(index)) then total += 1
      if discernible.equal(scene, scenes2((index + 1)%size)) then total += 1
      index += 1

    total

  def nativeScenes(): Long =
    var total = 0L
    var index = 0

    // Bounded by the keys.
    while index < size do
      val scene = plainScenes(index)
      total += scene.hashCode
      if scene == plainScenes2(index) then total += 1
      if scene == plainScenes2((index + 1)%size) then total += 1
      index += 1

    total

  def discernRoles(): Long =
    val discernible = summon[Role is Discernible]
    var total = 0L
    var index = 0

    // Bounded by the keys.
    while index < size do
      val role = roles(index)
      total += discernible.hash(role)
      if discernible.equal(role, roles2(index)) then total += 1
      if discernible.equal(role, roles2((index + 1)%size)) then total += 1
      index += 1

    total

  def nativeRoles(): Long =
    var total = 0L
    var index = 0

    // Bounded by the keys.
    while index < size do
      val role = plainRoles(index)
      total += role.hashCode
      if role == plainRoles2(index) then total += 1
      if role == plainRoles2((index + 1)%size) then total += 1
      index += 1

    total

  def run(): Unit =
    val expected = size*(size - 1)/2
    assert(lookupScenes() == expected, "a discerned scene was not found")
    assert(lookupPlainScenes() == expected, "a universal scene was not found")
    assert(lookupTrustedScenes() == expected, "a trusted scene was not found")
    assert(lookupTrustedRoles() == expected, "a trusted role was not found")
    assert(lookupStdlibScenes() == expected, "a stdlib scene was not found")
    assert(lookupRoles() == expected, "a discerned role was not found")
    assert(lookupPlainRoles() == expected, "a universal role was not found")
    assert(lookupStdlibRoles() == expected, "a stdlib role was not found")
    assert(table(sceneMap).isInstanceOf[DiscernedMap[?, ?]], "scenes are not kept by their instance")
    assert(table(plainSceneMap).isInstanceOf[FlatMap[?, ?]], "plain scenes are not in the universal table")

    assert(membersScenes() == size, "a discerned scene is not in its set")
    assert(membersPlainScenes() == size, "a universal scene is not in its set")
    assert(membersStdlibScenes() == size, "a stdlib scene is not in its set")
    assert(membersRoles() == size, "a discerned role is not in its set")
    assert(membersPlainRoles() == size, "a universal role is not in its set")
    assert(membersStdlibRoles() == size, "a stdlib role is not in its set")
    assert(lookupGrownScenes() == expected, "a scene is not in the grown map")
    assert(lookupGrownStdlibScenes() == expected, "a scene is not in the grown stdlib map")
    assert(lookupGrownRoles() == expected, "a role is not in the grown map")
    assert(lookupGrownStdlibRoles() == expected, "a role is not in the grown stdlib map")
    assert(table(grownScenes).isInstanceOf[DiscernedMap[?, ?]], "grown scenes lost their instance")

    assert(few.sound, "the maps of a few integers disagree")
    assert(many.sound, "the maps of many integers disagree")
    assert(table(few.generic).isInstanceOf[FlatMap[?, ?]], "the generic map of integers is not a table")
    assert(table(few.unboxed.stdlib).isInstanceOf[Unboxed.IntInt], "the map of integers is boxed")
    assert(few.soundSets, "the sets of a few integers disagree")
    assert(many.soundSets, "the sets of many integers disagree")
    assert(table(few.unboxedSet.stdlib).isInstanceOf[Unboxed.IntRoster], "the set of integers is boxed")
    assert(table(few.genericSet).isInstanceOf[KeyedSet[?]], "the generic set of integers is not a table")

    assert(SwitchData.texts8Switched() == SwitchData.texts8Matched(), "a switch of 8 texts disagrees")
    assert(SwitchData.texts32Switched() == SwitchData.texts32Matched(), "a switch of 32 texts disagrees")
    assert(SwitchData.pairs8Switched() == SwitchData.pairs8Matched(), "a switch of 8 pairs disagrees")
    assert(SwitchData.pairs32Switched() == SwitchData.pairs32Matched(), "a switch of 32 pairs disagrees")

    assert(SwitchData.sonnets128Switched() == SwitchData.sonnets128Matched(), "a switch of 128 sonnets disagrees")
    assert(SwitchData.lines32Switched() == SwitchData.lines32Matched(), "a switch of 32 lines disagrees")
    assert(SwitchData.lines128Switched() == SwitchData.lines128Matched(), "a switch of 128 lines disagrees")
    assert(SwitchData.numbers32Switched() == SwitchData.numbers32Matched(), "a switch of 32 numbers disagrees")
    assert(SwitchData.numbers128Switched() == SwitchData.numbers128Matched(), "a switch of 128 numbers disagrees")
    assert(SwitchData.numbers128Switched() > 1024, "the pairs of integers reach no case")

    assert(SwitchData.lines16Switched() == SwitchData.lines16Matched(), "a switch of 16 lines disagrees")
    assert(SwitchData.lines64Switched() == SwitchData.lines64Matched(), "a switch of 64 lines disagrees")
    assert(SwitchData.numbers16Switched() == SwitchData.numbers16Matched(), "a switch of 16 numbers disagrees")
    assert(SwitchData.numbers64Switched() == SwitchData.numbers64Matched(), "a switch of 64 numbers disagrees")

    val bench = Bench()

    bench(m"Look up 1024 keys of two integers")
      ( target = 1*Second,
        baseline = Engine.Universal,
        comparison = Baseline(compare = Min) )

    . over(Engine):
        case Engine.Discerned => '{ proscenium.Benchmarks.lookupScenes() }
        case Engine.Trusted   => '{ proscenium.Benchmarks.lookupTrustedScenes() }
        case Engine.Universal => '{ proscenium.Benchmarks.lookupPlainScenes() }
        case Engine.Stdlib    => '{ proscenium.Benchmarks.lookupStdlibScenes() }

    bench(m"Look up 1024 keys of a string and an integer")
      ( target = 1*Second,
        baseline = Engine.Universal,
        comparison = Baseline(compare = Min) )

    . over(Engine):
        case Engine.Discerned => '{ proscenium.Benchmarks.lookupRoles() }
        case Engine.Trusted   => '{ proscenium.Benchmarks.lookupTrustedRoles() }
        case Engine.Universal => '{ proscenium.Benchmarks.lookupPlainRoles() }
        case Engine.Stdlib    => '{ proscenium.Benchmarks.lookupStdlibRoles() }

    bench(m"Build a map of 1024 keys of two integers")
      ( target = 1*Second,
        baseline = Engine.Universal,
        comparison = Baseline(compare = Min) )

    . over(Engine):
        case Engine.Discerned => '{ proscenium.Benchmarks.buildScenes().size }
        case Engine.Trusted   => '{ proscenium.Benchmarks.buildTrustedScenes().size }
        case Engine.Universal => '{ proscenium.Benchmarks.buildPlainScenes().size }
        case Engine.Stdlib    => '{ proscenium.Benchmarks.buildStdlibScenes().size }

    bench(m"Build a map of 1024 keys of a string and an integer")
      ( target = 1*Second,
        baseline = Engine.Universal,
        comparison = Baseline(compare = Min) )

    . over(Engine):
        case Engine.Discerned => '{ proscenium.Benchmarks.buildRoles().size }
        case Engine.Trusted   => '{ proscenium.Benchmarks.buildTrustedRoles().size }
        case Engine.Universal => '{ proscenium.Benchmarks.buildPlainRoles().size }
        case Engine.Stdlib    => '{ proscenium.Benchmarks.buildStdlibRoles().size }

    bench(m"Hash and compare 1024 keys of two integers")
      ( target = 1*Second,
        baseline = Comparison.Native,
        comparison = Baseline(compare = Min) )

    . over(Comparison):
        case Comparison.Instance => '{ proscenium.Benchmarks.discernScenes() }
        case Comparison.Native   => '{ proscenium.Benchmarks.nativeScenes() }

    bench(m"Hash and compare 1024 keys of a string and an integer")
      ( target = 1*Second,
        baseline = Comparison.Native,
        comparison = Baseline(compare = Min) )

    . over(Comparison):
        case Comparison.Instance => '{ proscenium.Benchmarks.discernRoles() }
        case Comparison.Native   => '{ proscenium.Benchmarks.nativeRoles() }

    bench(m"Ask a set of 1024 keys of two integers for each")
      ( target = 1*Second,
        baseline = Kept.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Kept):
        case Kept.Discerned => '{ proscenium.Benchmarks.membersScenes() }
        case Kept.Universal => '{ proscenium.Benchmarks.membersPlainScenes() }
        case Kept.Stdlib    => '{ proscenium.Benchmarks.membersStdlibScenes() }

    bench(m"Ask a set of 1024 keys of a string and an integer for each")
      ( target = 1*Second,
        baseline = Kept.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Kept):
        case Kept.Discerned => '{ proscenium.Benchmarks.membersRoles() }
        case Kept.Universal => '{ proscenium.Benchmarks.membersPlainRoles() }
        case Kept.Stdlib    => '{ proscenium.Benchmarks.membersStdlibRoles() }

    bench(m"Build a set of 1024 keys of two integers")
      ( target = 1*Second,
        baseline = Kept.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Kept):
        case Kept.Discerned => '{ proscenium.Benchmarks.buildSceneSet().size }
        case Kept.Universal => '{ proscenium.Benchmarks.buildPlainSceneSet().size }
        case Kept.Stdlib    => '{ proscenium.Benchmarks.buildStdlibSceneSet().size }

    bench(m"Build a set of 1024 keys of a string and an integer")
      ( target = 1*Second,
        baseline = Kept.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Kept):
        case Kept.Discerned => '{ proscenium.Benchmarks.buildRoleSet().size }
        case Kept.Universal => '{ proscenium.Benchmarks.buildPlainRoleSet().size }
        case Kept.Stdlib    => '{ proscenium.Benchmarks.buildStdlibRoleSet().size }

    bench(m"Grow a persistent map by 1024 keys of two integers")
      ( target = 1*Second,
        baseline = Grown.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Grown):
        case Grown.Discerned => '{ proscenium.Benchmarks.growScenes().size }
        case Grown.Stdlib    => '{ proscenium.Benchmarks.growStdlibScenes().size }

    bench(m"Grow a persistent map by 1024 keys of a string and an integer")
      ( target = 1*Second,
        baseline = Grown.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Grown):
        case Grown.Discerned => '{ proscenium.Benchmarks.growRoles().size }
        case Grown.Stdlib    => '{ proscenium.Benchmarks.growStdlibRoles().size }

    bench(m"Look up 1024 keys of two integers in a grown map")
      ( target = 1*Second,
        baseline = Grown.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Grown):
        case Grown.Discerned => '{ proscenium.Benchmarks.lookupGrownScenes() }
        case Grown.Stdlib    => '{ proscenium.Benchmarks.lookupGrownStdlibScenes() }

    bench(m"Look up 1024 keys of a string and an integer in a grown map")
      ( target = 1*Second,
        baseline = Grown.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Grown):
        case Grown.Discerned => '{ proscenium.Benchmarks.lookupGrownRoles() }
        case Grown.Stdlib    => '{ proscenium.Benchmarks.lookupGrownStdlibRoles() }

    bench(m"Look up 1024 integer keys which are there")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.readUnboxed(0) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.readGeneric(0) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.readStdlib(0) }

    bench(m"Look up 1024 integer keys which are not there")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.readUnboxed(1) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.readGeneric(1) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.readStdlib(1) }

    bench(m"Build a map of 1024 integer keys")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.buildUnboxed().stdlib.size }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.buildGeneric().size }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.buildStdlib().size }

    bench(m"Look up a million integer keys which are there")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.readUnboxed(0) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.readGeneric(0) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.readStdlib(0) }

    bench(m"Look up a million integer keys which are not there")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.readUnboxed(1) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.readGeneric(1) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.readStdlib(1) }

    bench(m"Build a map of a million integer keys")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.buildUnboxed().stdlib.size }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.buildGeneric().size }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.buildStdlib().size }

    bench(m"Ask a set of 1024 integers for members")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.membersUnboxed(0) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.membersGeneric(0) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.membersStdlib(0) }

    bench(m"Ask a set of 1024 integers for strangers")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.membersUnboxed(1) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.membersGeneric(1) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.membersStdlib(1) }

    bench(m"Build a set of 1024 integers")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.few.gatherUnboxed().stdlib.size }
        case Unboxing.Generic => '{ proscenium.Benchmarks.few.gatherGeneric().size }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.few.gatherStdlib().size }

    bench(m"Ask a set of a million integers for members")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.membersUnboxed(0) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.membersGeneric(0) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.membersStdlib(0) }

    bench(m"Ask a set of a million integers for strangers")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.membersUnboxed(1) }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.membersGeneric(1) }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.membersStdlib(1) }

    bench(m"Build a set of a million integers")
      ( target = 1*Second,
        baseline = Unboxing.Generic,
        comparison = Baseline(compare = Min) )

    . over(Unboxing):
        case Unboxing.Unboxed => '{ proscenium.Benchmarks.many.gatherUnboxed().stdlib.size }
        case Unboxing.Generic => '{ proscenium.Benchmarks.many.gatherGeneric().size }
        case Unboxing.Stdlib  => '{ proscenium.Benchmarks.many.gatherStdlib().size }

    bench(m"Choose among 8 texts, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.texts8Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.texts8Matched() }

    bench(m"Choose among 32 texts, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.texts32Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.texts32Matched() }

    bench(m"Choose among 8 pairs of a text and a character, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.pairs8Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.pairs8Matched() }

    bench(m"Choose among 32 pairs of a text and a character, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.pairs32Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.pairs32Matched() }

    bench(m"Choose among 128 texts of one length, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.sonnets128Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.sonnets128Matched() }

    bench(m"Choose among 32 pairs of a text and a character, no text twice, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.lines32Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.lines32Matched() }

    bench(m"Choose among 128 pairs of a text and a character, no text twice, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.lines128Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.lines128Matched() }

    bench(m"Choose among 32 pairs of integers, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.numbers32Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.numbers32Matched() }

    bench(m"Choose among 128 pairs of integers, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.numbers128Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.numbers128Matched() }

    bench(m"Choose among 16 pairs of a text and a character, no text twice, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.lines16Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.lines16Matched() }

    bench(m"Choose among 64 pairs of a text and a character, no text twice, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.lines64Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.lines64Matched() }

    bench(m"Choose among 16 pairs of integers, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.numbers16Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.numbers16Matched() }

    bench(m"Choose among 64 pairs of integers, 1024 times")
      ( target = 1*Second,
        baseline = Choice.Matched,
        comparison = Baseline(compare = Min) )

    . over(Choice):
        case Choice.Switched => '{ proscenium.SwitchData.numbers64Switched() }
        case Choice.Matched  => '{ proscenium.SwitchData.numbers64Matched() }
