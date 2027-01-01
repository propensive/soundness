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
package octogenarian

import anticipation.*
import contingency.*
import galilei.*
import gossamer.*
import prepositional.*
import rudiments.*
import serpentine.*
import symbolism.*
import turbulence.*
import vacuous.*

import ambience.systems.javaBaseSystem
import filesystemOptions.dereferenceSymlinks
import murmuration.to

// `.gitignore` semantics: a pattern with a slash (other than a trailing one) is anchored to the
// directory of the file it came from, a pattern without one matches a path's final component
// anywhere beneath; a trailing slash matches directories only; `!` negates; the last matching
// pattern wins; and an excluded directory excludes everything within it.
private[octogenarian] object Ignore:
  case class Rule
    ( regex:         java.util.regex.Pattern,
      negated:       Boolean,
      directoryOnly: Boolean,
      anchored:      Boolean,
      base:          Text )

  // A set of rules, from the repository's `info/exclude`, its root `.gitignore`, and the
  // `.gitignore` of every directory, each applying beneath its own directory.
  case class Rules(rules: List[Rule]):
    // Whether `path` (worktree-relative, no leading slash) is ignored; `directory` says whether it
    // names a directory.
    def ignored(path: Text, directory: Boolean): Boolean =
      def parentIgnored: Boolean =
        val slash = Primitive.lastIndexOf(path, '/')
        slash > 0 && ignored(path.keep(slash), true)

      def decide
        ( remaining: List[Rule], verdict: Optional[Boolean] )
      :   Optional[Boolean] =

        remaining match
          case rule :: rest =>
            val applies =
              (rule.base.length == 0 || path.starts(t"${rule.base}/")) &&
                (!rule.directoryOnly || directory) &&
                Ignore.matches(rule, path)

            decide(rest, if applies then !rule.negated else verdict)

          case _ => verdict

      decide(rules, Unset).or(parentIgnored)

  private def matches(rule: Rule, path: Text): Boolean =
    val relative = if rule.base.length == 0 then path else path.skip(rule.base.length + 1)

    val subject =
      if rule.anchored then relative else relative.skip(Primitive.lastIndexOf(relative, '/') + 1)

    rule.regex.matcher(subject).nn.matches

  // Translates a gitignore glob to a regular expression over a slash-separated path.
  def regex(glob: Text): java.util.regex.Pattern =
    val string = glob
    val builder = TextBuilder()

    def recur(index: Int): Unit = if index < string.length then
      val char = Primitive.charAt(string, index)

      if Primitive.startsWith(string, "**/", index) then
        builder.append("(?:.*/)?")
        recur(index + 3)
      else if Primitive.startsWith(string, "/**", index) && index + 3 == string.length then
        builder.append("/.*")
        recur(index + 3)
      else if Primitive.startsWith(string, "**", index) then
        builder.append(".*")
        recur(index + 2)
      else
        char match
          case '*' => builder.append("[^/]*")
          case '?' => builder.append("[^/]")

          case '[' =>
            val close = Primitive.indexOf(string, ']', index + 1)

            if close < 0 then builder.append("\\[") else
              val body = Primitive.substring(string, index + 1, close)
              val negated = Primitive.startsWith(body, "!")
              builder.append('[')
              if negated then builder.append('^')
              val members = if negated then Primitive.substring(body, 1) else body
              builder.append(Primitive.replace(members, "\\", "\\\\"))
              builder.append(']')
              return recur(close + 1)

          case '\\' if index + 1 < string.length =>
            val literal = Primitive.charAt(string, index + 1).tt
            builder.append(java.util.regex.Pattern.quote(literal).nn)
            return recur(index + 2)

          case other if Primitive.indexOf("\\.^$+{}()|", other) >= 0 =>
            builder.append('\\')
            builder.append(other)

          case other =>
            builder.append(other)

        recur(index + 1)

    recur(0)
    java.util.regex.Pattern.compile(builder()).nn

  def parse(text: Text, base: Text): List[Rule] =
    text.cut("\n").bind: line =>
      val trimmed = if line.ends("\\ ") then line else Primitive.stripTrailing(line)

      if trimmed.length == 0 || trimmed.starts("#") then Nil else
        val negated = trimmed.starts("!")
        val body0 = if negated then trimmed.skip(1) else trimmed
        val body1 = if body0.starts("\\!") || body0.starts("\\#") then body0.skip(1) else body0
        val directoryOnly = body1.ends("/")
        val body2 = if directoryOnly then body1.skip(1, Rtl) else body1
        val anchored = body2.contains("/")
        val body = if body2.starts("/") then body2.skip(1) else body2
        List(Rule(regex(body), negated, directoryOnly, anchored, base))

  // Every rule in force for a worktree: `info/exclude`, then each `.gitignore` found, deeper
  // files later so that they take precedence.
  def load(gitDir: Path on Local, worktree: Path on Local)
    ( using Tactic[Io.Error], Tactic[Git.Error] )
  :   Rules =

    val exclude = gitDir / "info" / "exclude"
    val global = if exclude.existent() then parse(Objects.text(exclude.read[Data]), "") else Nil

    def recur(directory: Path on Local, base: Text)(using Tactic[Git.Error]): List[Rule] =
      val file: Path on Local = Refstore.descend(directory, List(".gitignore"))
      val own = if file.existent() then parse(Objects.text(file.read[Data]), base) else Nil

      def visit(children: List[Path on Local], acc: List[Rule]): List[Rule] = children match
        case child :: rest =>
          if child.name == ".git" then visit(rest, acc)
          else if child.entry() == Directory then
            val childBase = if base.length == 0 then child.name else t"$base/${child.name}"
            visit(rest, acc + recur(child, childBase))
          else
            visit(rest, acc)

        case _ => acc

      visit(directory.children.to[List], own)

    Rules(global + recur(worktree, ""))
