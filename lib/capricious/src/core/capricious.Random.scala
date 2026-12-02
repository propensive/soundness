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
package capricious

import scala.caps
import scala.language.experimental.genericNumberLiterals
import scala.util as su

import beneficence.*

object Random:
  // The underlying JDK generator is a plain (untracked) value, so it may be stored statically;
  // `global` mints a fresh capability wrapper around the same shared generator state each time
  // (a capability-typed field would force `Random`'s companion to become a capability itself).
  private lazy val globalGenerator: su.Random =
    randomization.unseededRandomization.initialize()

  def global: Random = new Random(globalGenerator)

  // As `global`, over a cryptographically secure generator: the source for a value which is to
  // be hard to guess, such as a session's identifier, where no `Random` is passed in.
  private lazy val secureGenerator: su.Random =
    randomization.secureUnseededRandomization.initialize()

  def secure: Random = new Random(secureGenerator)

  // The `Randomization` is resolved with `seed` in scope, as `Seed#stochastic` does, so that a
  // seeded randomization starts from this seed, not from an ambient one.
  inline def apply(seed: Seed): Random =
    given seed0: Seed = seed

    new Random(infer[Randomization].initialize())

  // RandomSize → Random.Size
  trait Size:
    def generate(random: Random): Int

// A `Random` is a *capability*: drawing from a pseudorandom generator is an effect (the
// generator's state advances), so code that consumes randomness carries `{random}` in its
// capture set. `caps.Unscoped` (like contingency's ambient strategies) rather than
// `SharedCapability`: a generator captures nothing scoped itself, and the deliberately-ambient
// `Random.global` (and `randomization`-package givens) must be storable statically, which the
// scoped classifiers forbid. (`Unscoped` is in the exclusive-classifier line, so it cannot be
// combined with `SharedCapability`.)
class Random(private val generator: su.Random) extends Findable, caps.Unscoped:
  def long(): Long = generator.nextLong()
  def gaussian(): Double = generator.nextGaussian()
  def unitInterval(): Double = generator.nextDouble()
  def apply[value: Randomizable](): value = value.randomize(this)

  transparent inline def shuffle[element](sequence: List[element]): List[element] =
    generator.shuffle(sequence.stdlib).to(List)
