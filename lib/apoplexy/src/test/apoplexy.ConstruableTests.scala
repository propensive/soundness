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
package apoplexy

import soundness.*

import strategies.throwUnsafely
import logging.silentLogging
import codepages.utf8Codepage

// What `call` says when the response cannot be read as the type which is wanted. No
// `Construable` is imported for the whole file, as `ApiTests` does, so that each test chooses
// what is in scope.
object ConstruableTests extends Suite("openapi-construables", m"Api construable tests"):
  def run(): Unit =
    given Http.Backend = Recorder(() => Http.Response(Http.Ok)("{}"))
    val api = Api(cp"/openapi/local/petstore.json")

    test(m"a call typed as its carrier, with nothing to construe it, names the import"):
      demilitarize:
        import internetAccess.online
        val pet: Json = api.pets(42).get.call()
      . map(_.message).filter(!_.contains("yields the raw"))
      . map: line =>
          Primitive.replaceAll(Primitive.trim(line), "\\s+", " ")
    . assert:
        _ == List
              ( "the application/json response of get /pets/{petId} cannot be read as the type "
                + "which is wanted here, because nothing in scope construes it; import "
                + "construables.jsonConstruable" )

    test(m"a bare call with nothing to construe it only warns"):
      demilitarize:
        import internetAccess.online
        import errorDiagnostics.stackTracesDiagnostics
        api.pets(42).get.call()

      . map(_.message).filter(!_.contains("yields the raw"))
    . assert(_ == Nil)

    test(m"the warning names the import too"):
      demilitarize(api.pets(42).get.call()).map(_.message)
    . assert(_.exists(_.contains("import construables.jsonConstruable to read it as a value")))

    test(m"a call typed as something other than its carrier asks for the type"):
      demilitarize:
        import internetAccess.online
        import construables.jsonConstruable
        val pet: Text = api.pets(42).get.call()
      . map(value => Primitive.replaceAll(Primitive.trim(value.message), "\\s+", " "))
    . assert:
        _ == List
              ( "the application/json response of get /pets/{petId} is construed as Json, which "
                + "is not the type which is wanted here; give the type which the response is to "
                + "be read as, as call[Type]()" )
