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

// Whether the instance's own `equal` and `hash` cost more than a case class's `==` and `##`.
enum Comparison:
  case Instance, Native

// Two exact fields: every comparison is of words, and a stored hash that matches leaves one
// field to compare.
case class Scene(act: Int, number: Int) derives Discernible
case class PlainScene(act: Int, number: Int)

// A string and an exact field: the string is compared by its own `equals`, and a stored hash
// that matches spares the integer.
case class Role(name: String, act: Int) derives Discernible
case class PlainRole(name: String, act: Int)

object Benchmarks extends Suite("discernible-bench", m"Proscenium key benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  inline val size = 1024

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
    val policy = Hashtable.policy(Equatable.universal[key])
    val builder: Map.Builder[key, Int]^ = new Map.Builder[key, Int](policy)
    var index = 0

    // Bounded by the keys.
    while index < size do
      builder(keys(index)) = index
      index += 1

    builder.result()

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
    assert(sceneMap.isInstanceOf[DiscernedMap[?, ?]], "scenes are not kept by their instance")
    assert(plainSceneMap.isInstanceOf[FlatMap[?, ?]], "plain scenes are not in the universal table")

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
