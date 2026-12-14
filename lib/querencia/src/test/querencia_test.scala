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
package querencia

import soundness.*

import environments.javaBaseEnvironment
import htmlDoms.html4Transitional
import logging.silentLogging
import stdios.javaLangSystemStdio
import strategies.throwUnsafely
import systems.javaBaseSystem
import termcaps.environmentTermcap
import workingDirectories.javaBaseWorkingDirectory
import html4Transitional.*

// Querencia navigates the DOM (described by WebIDL) at compile time, builds a `Foreign.Expression`,
// renders it to JavaScript, and lets such a value be used as a Honeycomb event handler. These tests
// assert the rendered JavaScript and the expression AST, and that a foreign DOM value is accepted
// as an `onclick` attribute (where plain text now is not).
object Tests extends Suite("dom", m"Querencia tests"):
  def run(): Unit =
    suite(m"DOM navigation and JavaScript rendering"):
      test(m"a navigated DOM call renders to JavaScript"):
        Javascript.serialize(document.getElementById(t"lear").focus().expr)
      . assert(_ == t"document.getElementById('lear').focus()")

      test(m"array indexing renders to a bracket access"):
        Javascript.serialize(document.querySelectorAll(t".btn")(0).click().expr)
      . assert(_ == t"document.querySelectorAll('.btn')[0].click()")

      test(m"the `window` global renders a method call"):
        Javascript.serialize(window.alert(t"hi").expr)
      . assert(_ == t"window.alert('hi')")

      test(m"navigating through `window.document` chains"):
        Javascript.serialize(window.document.getElementById(t"x").focus().expr)
      . assert(_ == t"window.document.getElementById('x').focus()")

      test(m"a string argument is escaped for the JavaScript string literal"):
        Javascript.serialize(document.getElementById(t"it's a \\ backslash").expr)
      . assert(_ == t"document.getElementById('it\\'s a \\\\ backslash')")

      test(m"a member access has the precise refined foreign type"):
        val element: Foreign of "HTMLElement" from Browser = document.getElementById(t"lear")

        element.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(root, member, owner), arguments) =>
            Javascript.serialize(root) == t"document" && member == t"getElementById"
            && owner == t"Document" && arguments.map(Javascript.serialize(_)) == scala.List(t"'lear'")

          case _ =>
            false

      test(m"indexing yields the element's foreign type"):
        val element: Foreign of "HTMLElement" from Browser = document.querySelectorAll(t".x")(0)

        element.expr
      . assert:
          case Foreign.Expression.Index(_, Foreign.Expression.Literal(index: Int)) => index == 0
          case _                                                                    => false

    suite(m"Honeycomb integration"):
      test(m"a foreign DOM expression is accepted as an `onclick` handler"):
        Button(onclick = document.getElementById(t"lear").focus()).show
      . assert(_.contains(t"onclick=\"document.getElementById('lear').focus()\""))

      test(m"a chained handler renders inside the rendered HTML"):
        Button(onclick = document.querySelector(t".x").click()).show
      . assert(_.contains(t"document.querySelector('.x').click()"))

    // Each quote is compiled with Scala.js and linked as this suite is compiled, so what is
    // tested here is a constant of this class. The scripts are run when Node.js is installed,
    // which `make attest` does not require.
    suite(m"Compiling quotes to JavaScript"):
      val challenge: Javascript = Javascript.script:
        '{java.lang.System.out.nn.println("Who's there?")}

      val census: Javascript = Javascript.script:
        '{
          val name: Text = t"Horatio"
          java.lang.System.out.nn.println(t"$name has ${name.length} letters".s)
        }

      val answer: Javascript = Javascript.module:
        '{java.lang.System.out.nn.println("Nay, answer me")}

      val ghost: Text = t"the \"King\" </script> walks \\ again"
      val hour: Int = 12

      def hail(name: Text): Javascript = Javascript.script:
        '{java.lang.System.out.nn.println("Hail, "+${Javascript.embed(name)}.s)}

      val sighting: Javascript = Javascript.script:
        ' {
            val seen: Text = ${Javascript.embed(ghost)}
            val time: Int = ${Javascript.embed(hour)}
            java.lang.System.out.nn.println(t"$seen at ${time + 1}".s)
          }

      val vigil: Javascript =
        import embeddings.scriptEmbedding
        Javascript.module('{java.lang.System.out.nn.println($ghost.s)})

      test(m"a quote compiles to a classic script"):
        challenge.kind
      . assert(_ == Javascript.Kind.Script)

      test(m"a quote compiles to a module"):
        answer.kind
      . assert(_ == Javascript.Kind.Module)

      test(m"a compiled script includes its string literals"):
        challenge.source.contains(t"Who's there?")
      . assert(_ == true)

      test(m"a script has the JavaScript media type"):
        challenge.mediaType.show
      . assert(_ == t"text/javascript; charset=UTF-8")

      if safely(sh"node --version".exec[Exit]()) != Exit.Ok
      then Out.println(t"Node.js is not installed; skipping the tests which run a script.")
      else
        test(m"a compiled script runs"):
          sh"node -e ${challenge.source}".exec[Text]().trim
        . assert(_ == t"Who's there?")

        test(m"a script which uses a Soundness library runs"):
          sh"node -e ${census.source}".exec[Text]().trim
        . assert(_ == t"Horatio has 7 letters")

        test(m"a compiled module runs"):
          sh"node --input-type=module -e ${answer.source}".exec[Text]().trim
        . assert(_ == t"Nay, answer me")

        test(m"a script reads the values spliced into it"):
          sh"node -e ${sighting.source}".exec[Text]().trim
        . assert(_ == t"the \"King\" </script> walks \\ again at 13")

        test(m"one compiled script takes different values"):
          List(t"Marcellus", t"Bernardo").map: name =>
            sh"node -e ${hail(name).source}".exec[Text]().trim
        . assert(_ == List(t"Hail, Marcellus", t"Hail, Bernardo"))

        test(m"a module reads a value spliced by conversion"):
          sh"node --input-type=module -e ${vigil.source}".exec[Text]().trim
        . assert(_ == t"the \"King\" </script> walks \\ again")

      test(m"a spliced string cannot close a script element"):
        sighting.source.contains(t"</script>")
      . assert(_ == false)

      test(m"a splice of anything but a value is rejected"):
        JavascriptErrors.spliced.map(_.message.contains("only a value may be spliced"))
      . assert(_ == List(true))

      test(m"a value from outside the quote is rejected"):
        JavascriptErrors.outside.map(_.message)
      . assert(_ == List("the quote refers to count, which is outside the quote"))

      test(m"a quote is rejected when the build passes no JavaScript classpath"):
        JavascriptErrors.unconfigured.map(_.message.contains("-Xmacro-settings:querencia.manifest"))
      . assert(_ == List(true))
