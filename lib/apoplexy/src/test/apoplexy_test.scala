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
import apoplexy.OpenApi.*

import classloaders.threadContextClassloader
import charsets.utf8Charset
import errorDiagnostics.emptyDiagnostics
import strategies.throwUnsafely
import textSanitizers.skipSanitizer

object Tests extends Suite("openapi", m"OpenAPI tests"):
  val jsonSpec: Text =
    """{
      "openapi": "3.0.3",
      "info": { "title": "Petstore", "version": "1.0.0" },
      "paths": {
        "/pets": {
          "get": {
            "operationId": "listPets",
            "responses": {
              "200": {
                "description": "a list of pets",
                "content": {
                  "application/json": {
                    "schema": { "type": "array", "items": { "$ref": "#/components/schemas/Pet" } }
                  }
                }
              }
            }
          }
        },
        "/pets/{id}": {
          "get": {
            "operationId": "getPet",
            "parameters": [
              { "name": "id", "in": "path", "required": true, "schema": { "type": "integer" } }
            ],
            "responses": {
              "200": {
                "description": "a pet",
                "content": {
                  "application/json": { "schema": { "$ref": "#/components/schemas/Pet" } }
                }
              }
            }
          }
        }
      },
      "components": {
        "schemas": {
          "Pet": {
            "type": "object",
            "required": ["id", "name"],
            "properties": {
              "id": { "type": "integer" },
              "name": { "type": "string" },
              "owner": { "$ref": "#/components/schemas/Owner" }
            }
          },
          "Owner": {
            "type": "object",
            "properties": {
              "name": { "type": "string" },
              "pet": { "$ref": "#/components/schemas/Pet" }
            }
          }
        }
      }
    }""".tt

  val yamlSpec: Text =
    """openapi: "3.0.3"
info:
  title: Petstore
  version: "1.0.0"
paths:
  /pets:
    get:
      operationId: listPets
      responses:
        "200":
          description: a list of pets
          content:
            application/json:
              schema:
                type: array
                items:
                  $ref: "#/components/schemas/Pet"
  /pets/{id}:
    get:
      operationId: getPet
      parameters:
        - name: id
          in: path
          required: true
          schema:
            type: integer
      responses:
        "200":
          description: a pet
          content:
            application/json:
              schema:
                $ref: "#/components/schemas/Pet"
components:
  schemas:
    Pet:
      type: object
      required:
        - id
        - name
      properties:
        id:
          type: integer
        name:
          type: string
        owner:
          $ref: "#/components/schemas/Owner"
    Owner:
      type: object
      properties:
        name:
          type: string
        pet:
          $ref: "#/components/schemas/Pet"
""".tt

  def run(): Unit =
    val fromJson = jsonSpec.read[OpenApi]
    val fromYaml = yamlSpec.read[OpenApi]

    test(m"JSON and YAML specs decode to the same model")(fromYaml).assert(_ == fromJson)

    test(m"the operationId of GET /pets is read"):
      fromJson.paths(t"/pets").let(_.get).let(_.operationId)
    .assert(_ == t"listPets")

    test(m"the path parameter location is decoded as Path"):
      fromJson.paths(t"/pets/{id}").let(_.get).let(_.parameters.head)
    .assert:
      case parameter: OpenApi.Parameter => parameter.in == OpenApi.Parameter.In.Path
      case _                            => false

    test(m"a reference property is kept lazy"):
      fromJson.components.let(_.schemas(t"Pet"))
    .assert:
      case schema: JsonSchema.Object =>
        schema.properties(t"owner") match
          case JsonSchema.Ref(pointer, _, _) => pointer.encode == t"#/components/schemas/Owner"
          case _                             => false
      case _ => false

    test(m"a component reference resolves to its schema"):
      given OpenApi = fromJson
      JsonSchema.Ref(t"#/components/schemas/Pet".as[JsonPointer])()
    .assert:
      case _: JsonSchema.Object => true
      case _                    => false

    test(m"a cyclic reference resolves one hop without looping"):
      given OpenApi = fromJson
      JsonSchema.Ref(t"#/components/schemas/Owner".as[JsonPointer])()
    .assert:
      case _: JsonSchema.Object => true
      case _                    => false

    val refstore = cp"/openapi/local/refstore.json".read[Text].read[OpenApi]

    test(m"a referenced parameter decodes as a Ref"):
      refstore.paths(t"/items").let(_.get).let(_.parameters.head)
    .assert:
      case OpenApi.Ref(pointer) => pointer.encode == t"#/components/parameters/limit"
      case _                    => false

    test(m"a referenced parameter resolves through the components"):
      given OpenApi = refstore
      refstore.paths(t"/items").let(_.get).let(_.parameters.head).let(_()).let(_.name)
    .assert(_ == t"limit")

    test(m"a referenced response resolves through the components"):
      given OpenApi = refstore
      refstore.paths(t"/items/{itemId}").let(_.get).let(_.responses(t"200")).let(_()).let(_.description)
    .assert(_ == t"an item")

    test(m"a reference outside the components is an error"):
      given OpenApi = refstore
      capture[OpenApi.Error](Universal.cast[OpenApi.Referable[OpenApi.Parameter]](OpenApi.Ref(t"#/paths/x".as[JsonPointer]))())
    .assert(_.reason == OpenApi.Error.Reason.UnsupportedRef(t"#/paths/x"))

    test(m"a server URL resolves its variables to their defaults"):
      refstore.servers.head.let(_.resolved)
    .assert(_ == t"/v2")

    test(m"an operation requiring a credential nobody provides does not compile"):
      demilitarize:
        val refs = Api(cp"/openapi/local/refstore.json", base = url"https://ref.example.com")
        refs.items(7).get
      . nil
    .assert(_ == false)

    test(m"an unsupported OpenAPI version is rejected"):
      capture[OpenApi.Error]:
        """{"openapi": "2.0", "info": {"title": "x", "version": "1"}}""".tt.read[OpenApi]
    .assert(_.reason == OpenApi.Error.Reason.UnsupportedVersion(t"2.0"))

