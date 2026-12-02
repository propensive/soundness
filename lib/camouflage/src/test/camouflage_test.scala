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
package camouflage

import soundness.*

object Tests extends Suite("cache", m"Camouflage tests"):
  def run(): Unit =
    test(m"A cached value is kept until its lifetime has passed"):
      import abstractables.millisecondsAbstractable
      val time = java.util.concurrent.atomic.AtomicLong(0L)
      given clock: Timekeeper = () => time.get
      val cache = Cache[Long, Text](1000L)
      val first = cache.establish(t"first")
      time.set(999L)
      val second = cache.establish(t"second")
      (first, second)
    . assert(_ == (t"first", t"first"))

    test(m"A cached value is made again once its lifetime has passed"):
      import abstractables.millisecondsAbstractable
      val time = java.util.concurrent.atomic.AtomicLong(0L)
      given clock: Timekeeper = () => time.get
      val cache = Cache[Long, Text](1000L)
      cache.establish(t"first")
      time.set(1001L)
      cache.establish(t"second")
    . assert(_ == t"second")

    test(m"Check first entry is removed"):
      val cache = LruCache[Int, Text](4)
      cache(1)(t"one") // should be evicted
      cache(2)(t"two")
      cache(3)(t"three")
      cache(4)(t"four")
      cache(5)(t"five")
      cache(1)(t"ein")
    . assert(_ == t"ein")

    test(m"Check that an access stops an element being evicted"):
      val cache = LruCache[Int, Text](4)
      cache(1)(t"one")
      cache(2)(t"two")
      cache(3)(t"three")
      cache(4)(t"four")
      cache(1)(t"ein")
      cache(5)(t"five")
      cache(1)(t"un")
    . assert(_ == t"one")

    test(m"LRU eviction after sequence of accesses"):
      val cache = LruCache[Int, Text](4)
      cache(1)(t"one")
      cache(2)(t"two")
      cache(3)(t"three")
      cache(4)(t"four")
      cache(1)(t"ein")
      cache(2)(t"zwei")
      cache(3)(t"drei")
      cache(5)(t"five")
      cache(4)(t"vier")
    . assert(_ == t"vier")
