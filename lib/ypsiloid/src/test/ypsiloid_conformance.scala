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

// Conformance runner against the YAML 1.2 test suite
// (https://github.com/yaml/yaml-test-suite).
//
// The Mill `yamlTestSuite` task on `ypsiloid.test` clones the suite at a
// pinned commit and exposes its path via the `ypsiloid.yaml-test-suite.path`
// system property (set on `forkArgs`). When invoked outside Mill, the suite
// path can be passed as the first program argument; falls back to
// `/tmp/yaml-test-suite` if neither is set.
//
// Each subdirectory of the test suite contains `in.yaml`, an optional
// `error` marker, optional `in.json`, and the suite's `tags/<category>/<id>`
// symlink forest classifies each test by feature.

import java.io.IOException
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.collection.immutable.{Map, Set}
import scala.Predef

import anticipation.Text
import contingency.strategies
import gossamer.t
import hieroglyph.codepages
import jacinta.Json
import rudiments.*
import rudiments.sortingAlgorithms.timsort
import turbulence.read

import strategies.throwUnsafely
import codepages.utf8Codepage

import denominative.*
import gossamer.collationComparable, gossamer.collations.codepointCollation
import proscenium.dysasymptotics.linearSize
import murmuration.to

object Conformance:
  // Tags whose test cases exercise YAML features outside the Ypsiloid
  // subset. Any test carrying one of these tags is reported as
  // out-of-scope: a known limitation rather than a bug.
  val excludedTags: Set[String] = Set(
    "directive",      // %TAG / %YAML directives
    "complex-key",    // ? complex keys
    "explicit-key",   // ? explicit keys (depends on complex-key support)
    "empty-key",      // empty keys (depends on ? syntax)
    "1.3-err",        // YAML 1.3-only error cases
    "1.3-mod",        // YAML 1.3-only modifications
    "local-tag",      // local !tag handling
    "unknown-tag",    // strict unknown-tag rejection
    "duplicate-key",  // duplicate-key detection
    "footer"          // ... document-end footer rules
  )

  enum Outcome:
    case Passed
    case ShouldHaveErrored
    case Mismatch(actual: String, expected: String)
    case UnexpectedError(message: String)

  case class TestCase
                ( id:           String,
                  description:  String,
                  yamlText:     String,
                  isError:      Boolean,
                  expectedJson: Option[String],
                  tags:         Set[String] )
  :
    def inScope: Boolean = !tags.exists(excludedTags.contains)

  case class Result(testCase: TestCase, outcome: Outcome):
    def passed: Boolean = outcome match
      case Outcome.Passed => true
      case _              => false

  def suitePath: String =
    val sysProp = System.getProperty("ypsiloid.yaml-test-suite.path")
    if sysProp != null && !Primitive.isEmpty(sysProp) then sysProp
    else "/tmp/yaml-test-suite"

  def available(rootStr: String = suitePath): Boolean =
    Files.isDirectory(Paths.get(rootStr))

  def loadTestCases(rootStr: String = suitePath): scala.collection.immutable.List[TestCase] =
    val root = Paths.get(rootStr).nn

    if !Files.isDirectory(root) then
      throw new RuntimeException(s"Test suite not found at: $rootStr")

    val tagsByTest = loadTagsByTest(root.resolve("tags").nn)

    Files.list(root).nn.iterator.nn.asScala
      .filter(p => Files.isDirectory(p) && Universal.toString(p.getFileName.nn) != "tags")
      .toList
      .sortBy(path => Universal.toString(path.getFileName.nn))
      .flatMap: dir =>
        val id = Universal.toString(dir.getFileName.nn)
        val inYaml = dir.resolve("in.yaml")
        if !Files.isReadable(inYaml) then None
        else
          val description =
            try Primitive.trim(new String(Files.readAllBytes(dir.resolve("===")).nn))
            catch case _: IOException => "?"

          val isError = Files.isReadable(dir.resolve("error"))
          val yamlText = new String(Files.readAllBytes(inYaml).nn, "UTF-8")

          val expectedJson =
            val inJson = dir.resolve("in.json")
            if Files.isReadable(inJson)
            then Some(new String(Files.readAllBytes(inJson).nn, "UTF-8"))
            else None

          Some(TestCase(id, description, yamlText, isError, expectedJson,
                        tagsByTest.getOrElse(id, Set.empty)))

  private def loadTagsByTest(tagsDir: Path): Map[String, Set[String]] =
    if !Files.isDirectory(tagsDir) then Map.empty
    else
      val accumulator = scala.collection.mutable.Map.empty[String, Set[String]]
      Files.list(tagsDir).nn.iterator.nn.each: tagDir =>
        if Files.isDirectory(tagDir) then
          val tagName = Universal.toString(tagDir.getFileName.nn)
          Files.list(tagDir).nn.iterator.nn.each: testLink =>
            val testId = Universal.toString(testLink.getFileName.nn)
            accumulator.update(testId, accumulator.getOrElse(testId, Set.empty) + tagName)
      accumulator.toMap

  def runTestCase(testCase: TestCase): Result =
    val outcome: Outcome =
      if testCase.isError then
        try
          Yaml.Parser.parseAll(Text(testCase.yamlText))
          Outcome.ShouldHaveErrored
        catch case _: Throwable => Outcome.Passed
      else
        try
          val docs = Yaml.Parser.parseAll(Text(testCase.yamlText))
          testCase.expectedJson match
            case None => Outcome.Passed
            case Some(expectedText) if Primitive.isEmpty(Primitive.trim(expectedText)) =>
              // Empty in.json: no comparison, pass if YAML parsed without error.
              Outcome.Passed
            case Some(expectedText) =>
              val expectedDocs = parseJsonStream(expectedText)
              val actualDocs = docs.map(yamlAstToJson)
              val actualStr = actualDocs.map(jsonString).stdlib.mkString(", ")
              val expectedStr = expectedDocs.map(jsonString).mkString(", ")
              // Compare via canonical jsonString rendering rather than
              // Json equality — jacinta's Json.equals has no `null` case
              // and reports `null == null` as false. Rendering produces
              // a stable canonical form for both sides.
              if actualDocs.size == expectedDocs.size && actualStr == expectedStr
              then Outcome.Passed
              else Outcome.Mismatch(actualStr, expectedStr)
        catch case e: Throwable =>
          Outcome.UnexpectedError(Universal.toString(e).stdlib.takeWhile(_ != '\n'))

    Result(testCase, outcome)

  // Parse a sequence of top-level JSON values from a single string.
  // The yaml-test-suite's `in.json` files for multi-document YAML
  // inputs concatenate one JSON value per output document, separated
  // by whitespace.
  private def parseJsonStream(text: String): scala.collection.immutable.List[Json] =
    val results = scala.collection.mutable.ArrayBuffer[Json]()
    var i = 0
    val n = Primitive.length(text)

    while i < n do
      while i < n && isJsonWhitespace(Primitive.charAt(text, i)) do i += 1
      if i >= n then return results.toList

      val start = i
      val c = Primitive.charAt(text, i)
      if c == '{' || c == '[' then
        val close: Char = if c == '{' then '}' else ']'
        var depth = 1
        var inString = false
        var escaped = false
        i += 1
        while i < n && depth > 0 do
          val ch = Primitive.charAt(text, i)
          if escaped then escaped = false
          else if inString then
            if ch == '\\' then escaped = true
            else if ch == '"' then inString = false
          else if ch == '"' then inString = true
          else if ch == '{' || ch == '[' then depth += 1
          else if ch == '}' || ch == ']' then depth -= 1
          i += 1
      else if c == '"' then
        i += 1
        var escaped = false
        while i < n && (escaped || Primitive.charAt(text, i) != '"') do
          if escaped then escaped = false
          else if Primitive.charAt(text, i) == '\\' then escaped = true
          i += 1
        if i < n then i += 1
      else
        while i < n && !isJsonWhitespace(Primitive.charAt(text, i)) do i += 1

      val valueText = Primitive.substring(text, start, i)
      results += Text(valueText).read[Json]

    results.toList

  private inline def isJsonWhitespace(c: Char): Boolean =
    c == ' ' || c == '\n' || c == '\t' || c == '\r'

  def main(args: scala.Array[String]): Unit =
    val suiteRoot = args.headOption.filterNot(Primitive.startsWith(_, "--")).getOrElse(suitePath)
    val verbose = args.contains("--verbose")
    val maxFailuresShown = if verbose then Int.MaxValue else 30

    val cases = loadTestCases(suiteRoot)
    val results = cases.map(runTestCase)
    val (inScopeResults, outOfScopeResults) = results.partition(_.testCase.inScope)
    val inScopePassed = inScopeResults.count(_.passed)
    val outOfScopePassed = outOfScopeResults.count(_.passed)
    val overallPassed = inScopePassed + outOfScopePassed
    val overallTotal = results.length

    val divider = Primitive.repeat("=", 80)
    Predef.println()
    Predef.println(divider)
    Predef.println("YAML Test Suite Conformance")
    Predef.println(divider)
    Predef.println(f"In-scope:     $inScopePassed%4d / ${inScopeResults.length}%-4d  "
          + f"(${pct(inScopePassed, inScopeResults.length)}%.1f%%)")
    Predef.println(f"Out-of-scope: $outOfScopePassed%4d / ${outOfScopeResults.length}%-4d "
          + f"  (${pct(outOfScopePassed, outOfScopeResults.length)}%.1f%%, informational)")
    Predef.println(f"Overall:      $overallPassed%4d / $overallTotal%-4d  "
          + f"(${pct(overallPassed, overallTotal)}%.1f%%)")
    Predef.println()

    val inScopeFailures = inScopeResults.filterNot(_.passed)
    if inScopeFailures.nonEmpty then
      val shown = inScopeFailures.length.min(maxFailuresShown)
      Predef.println(t"In-scope failures ($shown of ${inScopeFailures.length} shown):")
      inScopeFailures.take(maxFailuresShown).each: result =>
        printFailure(result)

    if args.contains("--out-of-scope") then
      val outFailures = outOfScopeResults.filterNot(_.passed)
      excludedTags.toList.sorted.each: tag =>
        val matching = outFailures.filter(_.testCase.tags.contains(tag))
        if matching.nonEmpty then
          Predef.println()
          Predef.println(t"== Out-of-scope tag '$tag' (${matching.length} failing):")
          matching.each: r =>
            val descShort = r.testCase.description.stdlib.linesIterator.next().stdlib.take(60)
            val tagsShort = r.testCase.tags.toList.sorted.mkString("{", ",", "}")
            Predef.println(t"  ${r.testCase.id} $tagsShort  $descShort")
            r.outcome match
              case Outcome.Mismatch(actual, expected) =>
                Predef.println(t"    expected: ${expected.stdlib.take(120)}")
                Predef.println(t"    actual:   ${actual.stdlib.take(120)}")
              case Outcome.ShouldHaveErrored =>
                Predef.println("    (should have errored)")
              case Outcome.UnexpectedError(msg) =>
                Predef.println(t"    error: ${msg.stdlib.take(120)}")
              case Outcome.Passed => ()

    if inScopeFailures.nonEmpty then System.exit(1)

  private def pct(n: Int, total: Int): Double =
    if total == 0 then 0.0 else n.toDouble / total * 100

  private def printFailure(result: Result): Unit =
    val descShort = result.testCase.description.stdlib.linesIterator.next().stdlib.take(60)
    val tagsShort = if result.testCase.tags.isEmpty then ""
                    else result.testCase.tags.toList.sorted.mkString(" {", ",", "}")
    result.outcome match
      case Outcome.Mismatch(actual, expected) =>
        Predef.println(t"  ${result.testCase.id} [$descShort]$tagsShort")
        Predef.println(t"    expected: ${expected.stdlib.take(120)}")
        Predef.println(t"    actual:   ${actual.stdlib.take(120)}")

      case Outcome.ShouldHaveErrored =>
        Predef.println(t"  ${result.testCase.id} [$descShort]$tagsShort: should have errored")

      case Outcome.UnexpectedError(msg) =>
        Predef.println(t"  ${result.testCase.id} [$descShort]$tagsShort: unexpected error: $msg")

      case Outcome.Passed => ()

  private def yamlAstToJson(yaml: Yaml.Ast): Json = (yaml: @unchecked) match
    case Yaml.Ast.Null       => Json.ast(Json.Ast(Json.JsonNull))
    case Yaml.Ast.Bool(b)    => Json.ast(Json.Ast(b))
    case Yaml.Ast.Integer(n) => Json.ast(Json.Ast(n))
    case Yaml.Ast.Decimal(d) => Json.ast(Json.Ast(d))
    case Yaml.Ast.Str(s)     => Json.ast(Json.Ast(s))

    case Yaml.Ast.Sequence(items) =>
      val converted: Array[Any] =
        items.map(item => Universal.cast[Any](Json.unseal(yamlAstToJson(item)))).to[Array]
      Json.ast(Json.Ast.arr(converted))

    case Yaml.Ast.Mapping(entries) =>
      val pairs = entries.sweep:
        case (Yaml.Ast.Str(s), v) => (s, Json.unseal(yamlAstToJson(v)))

      val keys: Array[String] = pairs.map(_._1).to[Array]
      val values: Array[Any] = pairs.map(value => Universal.cast[Any](value._2)).to[Array]
      Json.ast(Json.Ast.obj(keys, values))

  private def jsonString(json: Json): String =
    renderAny(Universal.cast[Any](Json.unseal(json)))

  private def renderAny(value: Any): String = value match
    case null              => "null"
    case b: Boolean        => String.valueOf(b).nn
    case n: Long           => String.valueOf(n).nn
    case d: Double         =>
      // Doubles whose value is a whole integer (e.g. 450.0 from a YAML
      // float literal `450.00`) render in integer form to match the
      // canonical JSON the test fixtures produce.
      if !d.nan && !d.isInfinity && d.coincides(d.toLong.toDouble)
      then String.valueOf(d.toLong).nn
      else Text(d)
    case s: String         => "\"" + s + "\""

    case nums: scala.Array[Double] @unchecked =>
      // jacinta stores number-only JSON arrays unboxed as `Array[Double]`.
      // Render as a flat JSON array.
      nums.iterator.map(d => renderAny(d)).mkString("[", ",", "]")

    case items: (Array[?]) @unchecked =>
      // JSON objects and (mixed-type) arrays share the same
      // `Array[Any]` runtime representation in jacinta: even length is
      // an object (alternating key, value, …), odd length is an array
      // (the last slot may be a sentinel pad when the logical element
      // count is even). Objects are rendered with sorted keys so the
      // comparison is independent of source order, which JSON treats
      // as insignificant.
      // The read-only stdlib view: `ArraySeq`'s member subscript serves the parity-indexed
      // reads below, which are bounded by `n` on both sides.
      val arr = items.stdlib
      val n = arr.length
      if (n & 1) == 0 then
        val pairs = (0 until n/2).map: i =>
          (Universal.cast[String](arr(i*2)), arr(i*2 + 1))
        pairs.order(_._1)
            .map((k, v) => "\"" + k + "\":" + renderAny(v))
            .mkString("{", ",", "}")
      else
        val last = arr(n - 1)
        val effective =
          if Universal.eq(Universal.cast[AnyRef](last), jacinta.Json.Ast.arrayPad) then n - 1
          else n
        (0 until effective).map(i => renderAny(arr(i))).mkString("[", ",", "]")

    case other => Universal.toString(other)
