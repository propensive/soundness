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
package superlunary

import java.lang as jl

import scala.quoted.*

import soundness.*

import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory
import embeddings.automaticEmbedding
import strategies.throwUnsafely

case class Example(name: Text, count: Long)

// What the quotes staged for another platform name of this module.
object Verse:
  def couplet(line: Text): Text = t"$line, $line"

case class Sonnet(number: Int):
  def title: Text = t"Sonnet $number"

object Tests extends Suite("remote", m"Superlunary Tests"):
  def quatrains(sonnet: Int): Int = if sonnet == 126 then 0 else 3

  def run(): Unit =
    // Every dispatch below runs in a freshly-compiled, separately-loaded JVM, so a failure here
    // is a staging failure. It must be reported as one: this suite used to swallow every
    // `Throwable` and assert nothing, which made it permanently green.
    def fn(message: Example): Example = Jvm.dispatch:
      ' {
          val x = ${message.name}
          val y = ${message.count}
          Example(t"Time: $x $y ${jl.System.currentTimeMillis - ${message}.count}", 9)
        }

    suite(m"Dispatching to a compiled JVM"):
      test(m"a dispatched quote returns the value its body constructs"):
        fn(Example(t"one", jl.System.currentTimeMillis)).count
      . assert(_ == 9L)

      test(m"spliced values reach the staged body"):
        fn(Example(t"one", jl.System.currentTimeMillis)).name
      . assert(_.starts(t"Time: one "))

      test(m"a second dispatch of the same quote splices its own values"):
        fn(Example(t"two", jl.System.currentTimeMillis)).name
      . assert(_.starts(t"Time: two "))

    suite(m"Isolation"):
      test(m"a captured local is spliced into the isolated quote"):
        var count = 100

        Isolation.dispatch:
          '{"hello message"+($count + 1)}

      . assert(_ == "hello message101")

    if !Node.available then 
      jl.System.out.nn.println("superlunary: `node` is not on the path; its tests are skipped")
    else suite(m"Dispatching to Node"):
      given Classloader = Classloader[Tests.type]
      val node = Node()

      def describe(text: Text, count: Int): Text = node.dispatch:
        ' {
            val name: Text = ${text}
            val number: Int = ${count}
            val platform: Text = if jl.Double.toString(1.0) == "1" then t"script" else t"jvm"
            t"$name/${number + 1}/$platform"
          }

      test(m"a quote dispatched to Node returns the value its body constructs"):
        describe(t"one", 1)
      . assert(_ == t"one/2/script")

      test(m"a second dispatch of the same quote splices its own values"):
        describe(t"two", 41)
      . assert(_ == t"two/42/script")

      test(m"a quote whose body throws is a failure of its invocation"):
        capture[Rig.Error]:
          node.dispatch('{ if jl.Double.toString(1.0) == "1" then throw new RuntimeException("no") else 1 })
        . reason
      . assert(_ == Rig.Error.Reason.Invocation)

      // The build has made nothing of this file for Scala.js: what a quote names of it is
      // compiled there from its TASTy, as the quote is staged.
      test(m"a quote dispatched to Node may name an object of its own module"):
        node.dispatch('{ Verse.couplet(t"so long lives this") })
      . assert(_ == t"so long lives this, so long lives this")

      test(m"a quote dispatched to Node may name a class of its own module"):
        node.dispatch('{ Sonnet(18).title })
      . assert(_ == t"Sonnet 18")

      test(m"a quote dispatched to Node may name a member of its own suite"):
        node.dispatch('{ Tests.quatrains(18) })
      . assert(_ == 3)

      val wasm = Node(Node.Engine.WebAssembly)

      def sum(numbers: List[Int], scale: Long): Long = wasm.dispatch:
        ' {
            val values: List[Int] = ${numbers}
            val factor: Long = ${scale}
            values.fuse(0L)(state + next)*factor
          }

      test(m"a quote dispatched to Node's WebAssembly engine returns its value"):
        sum(List(1, 2, 3, 40), 1000000000000L)
      . assert(_ == 46000000000000L)

    if !Wasmtime.available then
      jl.System.out.nn.println("superlunary: `wasmtime` is not on the path; its tests are skipped")
    else suite(m"Dispatching to wasmtime"):
      given Classloader = Classloader[Tests.type]
      val wasmtime = Wasmtime()

      def lines(sonnet: Int, verse: Text): Text = wasmtime.dispatch:
        ' {
            val number: Int = ${sonnet}
            val line: Text = ${verse}
            t"${Sonnet(number).title}: ${Verse.couplet(line)} (${Tests.quatrains(number)})"
          }

      test(m"a quote dispatched to wasmtime returns the value its body constructs"):
        lines(18, t"so long lives this")
      . assert(_ == t"Sonnet 18: so long lives this, so long lives this (3)")

      test(m"a second dispatch to wasmtime splices its own values"):
        lines(126, t"o thou, my lovely boy")
      . assert(_ == t"Sonnet 126: o thou, my lovely boy, o thou, my lovely boy (0)")

      test(m"what a quote prints under wasmtime is not taken for its result"):
        wasmtime.dispatch:
          ' {
              jl.System.out.nn.println("the staged code printed this")
              Tests.quatrains(18) + 1
            }
      . assert(_ == 4)

    if !ScalaNative.available then
      jl.System.out.nn.println("superlunary: `clang` is not on the path; the native tests are skipped")
    else suite(m"Dispatching to a native executable"):
      given Classloader = Classloader[Tests.type]
      val native = ScalaNative()

      def lines(sonnet: Int, verse: Text): Text = native.dispatch:
        ' {
            val number: Int = ${sonnet}
            val line: Text = ${verse}
            t"${Sonnet(number).title}: ${Verse.couplet(line)} (${Tests.quatrains(number)})"
          }

      test(m"a quote dispatched to an executable returns the value its body constructs"):
        lines(18, t"so long lives this")
      . assert(_ == t"Sonnet 18: so long lives this, so long lives this (3)")

      test(m"a second dispatch to an executable splices its own values"):
        lines(126, t"o thou, my lovely boy")
      . assert(_ == t"Sonnet 126: o thou, my lovely boy, o thou, my lovely boy (0)")

      test(m"what a quote prints as an executable is not taken for its result"):
        native.dispatch:
          ' {
              jl.System.out.nn.println("the staged code printed this")
              Tests.quatrains(18) + 1
            }
      . assert(_ == 4)
