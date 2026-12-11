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
package ypsiloid

import soundness.*


import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import discriminables.yamlByTypeDiscriminable
import denominative.dysasymptotics.linearSize
import denominative.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

case class DPerson(name: Text, age: Int, email: Text) derives Discernible
case class DContact(person: DPerson, city: Text) derives Discernible

enum DShape derives Discernible:
  case Circle(radius: Int)
  case Square(side: Int)

case class Issues2(items: List[(Text, Yaml.Error)] = Nil)(using Diagnostics)
extends Error(m"${items.size} validation issues"):
  def +(focus: Text, error: Yaml.Error): Issues2 = Issues2(items :+ (focus, error))

object YProbe:
  var constructions: Int = 0

// The body statement observes construction: decoding must never construct from garbage
// fallback values, so a decode with any failed field must leave the counter untouched.
case class YChecked(name: Text, age: Int) derives Discernible:
  YProbe.constructions += 1

case class YMix(shape: DShape, name: Text) derives Discernible

object DefaultPersonScope:
  given Default[DPerson] = () => DPerson(t"", 0, t"")

  def run(): Set[String] =
    val yaml = t"city: Verona\n".read[Yaml]
    validate[Yaml.Focus](Issues2()):
      case error: Yaml.Error =>
        accrual + (prior.let(_.pointer.encode).or(t"#"), error)
    . protect(yaml.as[DContact]).items.map(_(0).s).to[Set]

object DefaultShapeScope:
  given Default[DShape] = () => DShape.Circle(-1)

  def runIssues(): (Set[String], Int) =
    val yaml = t"type: Triangle\npuck: snug\n".read[Yaml]
    val issues = validate[Yaml.Focus](Issues2()):
      case error: Yaml.Error =>
        accrual + (prior.let(_.pointer.encode).or(t"#"), error)
    . protect(yaml.as[DShape])
    (issues.items.map(_(0).s).to[Set], issues.items.size)

object DefaultTests extends Suite("yaml-defaults", m"Ypsiloid Default-driven sentinel tests"):

  // Inline + direct `Validate` construction; see ypsiloid.AccrualTests and rep/DECISIONS.md.
  private inline def validateYaml[result](yaml: Yaml)
    (inline decode: Yaml => result raises Yaml.Error tracks Yaml.Focus)
  :   Issues2 =
    Validate[Issues2, [r] =>> r raises Yaml.Error, Yaml.Focus]
      ( Issues2(),
        { case error: Yaml.Error =>
            accrual + (prior.let(_.pointer.encode).or(t"#"), error) } )
    . protect(decode(yaml))

  def run(): Unit =
    suite(m"Default-driven sentinels"):
      test(m"Default[DPerson] collapses a missing nested into one error"):
        DefaultPersonScope.run()
      . assert(_ == Set("#/person"))

      test(m"Default[DShape] handles an unknown discriminator at the top level"):
        DefaultShapeScope.runIssues()
      . assert((paths, count) => count == 1 && paths == Set("#"))

      test(m"Without Default[DPerson], a missing nested still expands"):
        // Confirms the existing (no-Default) PR-3 accrual semantics
        // are unchanged for users who don't opt in.
        val yaml = t"city: Verona\n".read[Yaml]
        validateYaml(yaml)(_.as[DContact]).items.map(_(0).s).to[Set]
      . assert: paths =>
          paths == Set
           ( "#/person/name",
             "#/person/age",
             "#/person/email" )

      test(m"Without Default[DShape], unknown discriminator aborts cleanly"):
        // Outside a `Default[DShape]`, the disjunction calls `abort`,
        // which the surrounding `validate` captures as one accrual
        // entry. No `Variant.Error` punches through.
        val yaml = t"type: Triangle\npuck: snug\n".read[Yaml]
        validateYaml(yaml)(_.as[DShape]).items.size
      . assert(_ == 1)

      test(m"Without Default[DShape], absent discriminator aborts cleanly"):
        val yaml = t"puck: snug\n".read[Yaml]
        validateYaml(yaml)(_.as[DShape]).items.size
      . assert(_ == 1)

    suite(m"Gated construction"):
      test(m"Constructor does not run when any field failed"):
        YProbe.constructions = 0
        val yaml = t"name: Hal\n".read[Yaml]
        val issues = validateYaml(yaml)(_.as[YChecked])
        (issues.items.size, YProbe.constructions)
      . assert(_ == (1, 0))

      test(m"Constructor runs exactly once when all fields are clean"):
        YProbe.constructions = 0
        val yaml = t"name: Hal\nage: 5\n".read[Yaml]
        validateYaml(yaml)(_.as[YChecked])
        YProbe.constructions
      . assert(_ == 1)

      test(m"A failing sum field and a missing sibling both accrue"):
        val yaml = t"shape:\n  puck: snug\n".read[Yaml]
        validateYaml(yaml)(_.as[YMix]).items.map(_(0).s).to[Set]
      . assert(_ == Set("#/shape", "#/name"))
