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
package jacinta

import soundness.*


import codepages.utf8Codepage
import strategies.throwUnsafely
import parsing.trackPositions

object PositionTests extends Suite("json-positions", m"Jacinta position-index tests"):

  private def at(line: Int, column: Int, length: Int): Json.Ast.Position =
    Json.Ast.Position(line, column, length = length)

  def run(): Unit =
    suite(m"Single-line root primitives"):
      test(m"Locate a root number"):
        val json = "42".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 2))

      test(m"Locate a root string"):
        val json = """"hello"""".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 7))

      test(m"Locate a root boolean"):
        val json = "true".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 4))

      test(m"Locate a root null"):
        val json = "null".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 4))

      test(m"Locate a negative number includes the minus sign in length"):
        val json = "-42".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 3))

    // Lineation is reconciled eight bytes at a time: elements on lines of every indentation
    // and length put the newlines and the elements in every lane of a word.
    suite(m"Lines of every length"):
      test(m"Locate every element of a long multi-line array"):
        val indents = (0 until 80).map(index => index%13)
        val lengths = (0 until 80).map(index => (index*7)%50)

        val lines = (0 until 80).map: index =>
          Primitive.repeat(" ", indents(index))+"\""+Primitive.repeat("x", lengths(index))+"\""

        val json = ("[\n"+lines.mkString(",\n")+"\n]").read[Json]

        (0 until 80).count: index =>
          json.locate(JsonPointer()(index.z)) != at(index + 2, indents(index) + 1, lengths(index) + 2)

      . assert(_ == 0)

    suite(m"Single-line objects"):
      test(m"Locate the root object"):
        val json = """{"a":1,"b":2}""".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 13))

      test(m"Locate the value at key 'a'"):
        val json = """{"a":1,"b":2}""".read[Json]
        json.locate(JsonPointer()("a"))
      . assert(_ == at(1, 6, 1))

      test(m"Locate the value at key 'b'"):
        val json = """{"a":1,"b":2}""".read[Json]
        json.locate(JsonPointer()("b"))
      . assert(_ == at(1, 12, 1))

      test(m"Locate the key 'a' itself"):
        val json = """{"a":1,"b":2}""".read[Json]
        json.locateKey(JsonPointer()("a"))
      . assert(_ == at(1, 2, 3))

      test(m"Locate the key 'b' itself"):
        val json = """{"a":1,"b":2}""".read[Json]
        json.locateKey(JsonPointer()("b"))
      . assert(_ == at(1, 8, 3))

      test(m"Missing key returns Unset"):
        val json = """{"a":1}""".read[Json]
        json.locate(JsonPointer()("missing"))
      . assert(_ == Unset)

    suite(m"Single-line arrays"):
      test(m"Locate the root array"):
        val json = "[10,20,30]".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 10))

      test(m"Locate the first array element"):
        val json = "[10,20,30]".read[Json]
        json.locate(JsonPointer()(Prim))
      . assert(_ == at(1, 2, 2))

      test(m"Locate the last array element"):
        val json = "[10,20,30]".read[Json]
        json.locate(JsonPointer()(Ter))
      . assert(_ == at(1, 8, 2))

      test(m"Out-of-bounds index returns Unset"):
        val json = "[10,20]".read[Json]
        json.locate(JsonPointer()(Ter))
      . assert(_ == Unset)

      test(m"Empty array locates only the root"):
        val json = "[]".read[Json]
        json.locate(JsonPointer())
      . assert(_ == at(1, 1, 2))

    suite(m"Nested structures"):
      test(m"Locate a key in a nested object"):
        val json = """{"a":{"b":42}}""".read[Json]
        json.locate(JsonPointer()("a")("b"))
      . assert(_ == at(1, 11, 2))

      test(m"Locate an element of a nested array"):
        val json = """{"xs":[1,2,3]}""".read[Json]
        json.locate(JsonPointer()("xs")(Sec))
      . assert(_ == at(1, 10, 1))

      test(m"Locate an object inside an array"):
        val json = """[{"id":1},{"id":2}]""".read[Json]
        json.locate(JsonPointer()(Sec)("id"))
      . assert(_ == at(1, 17, 1))

    suite(m"Multi-line input"):
      test(m"Second-line key is on line 2"):
        val source = "{\n  \"a\": 42\n}"
        val json = source.read[Json]
        json.locate(JsonPointer()("a")).let(_.line)
      . assert(_ == 2)

      test(m"Second-line value column is past the indent"):
        val source = "{\n  \"a\": 42\n}"
        val json = source.read[Json]
        json.locate(JsonPointer()("a")).let(_.column)
      . assert(_ == 8)

      test(m"Third-line element is on line 3"):
        val source = "[\n  1,\n  2,\n  3\n]"
        val json = source.read[Json]
        json.locate(JsonPointer()(Sec)).let(_.line)
      . assert(_ == 3)

    suite(m"Number-array specialisations"):
      test(m"Small-BCD array still has per-element positions"):
        val json = "[1,2,3]".read[Json]
        json.locate(JsonPointer()(Sec))
      . assert(_ == at(1, 4, 1))

      test(m"BCD-Long array still has per-element positions"):
        val json = "[12345678901234,1]".read[Json]
        json.locate(JsonPointer()(Prim)).let(_.length)
      . assert(_ == 14)

    suite(m"Subsequence property"):
      test(m"A nested object's descriptor slice has length == slot 0"):
        val json = """{"a":{"b":42}}""".read[Json]
        json.positionIndex.let: index =>
          val data = index.ints
          val firstEntryOff = data.readUnchecked(5) // the header offsets the fixture is known to carry
          val valueDescOff = firstEntryOff + 3
          val valueSize = data.readUnchecked(valueDescOff)
          val slice = data.segment((valueDescOff).z till (valueDescOff + valueSize).z)
          slice.length == valueSize
      . assert(_ == true)

    suite(m"Non-tracking mode"):
      test(m"Plain parse leaves positionIndex Unset"):
        given PositionTracking = PositionTracking.Off
        "42".read[Json].positionIndex
      . assert(_.absent)

    suite(m"Span derivation"):
      test(m"a position's span carries its line as a 0-based ordinal"):
        at(2, 8, 3).span.startLine
      . assert(_ == 1.z)

      test(m"a position's span carries its column as a 0-based ordinal"):
        at(2, 8, 3).span.startColumn
      . assert(_ == 7.z)

      test(m"a position's span carries its length"):
        at(2, 8, 3).span.length
      . assert(_ == 3)
