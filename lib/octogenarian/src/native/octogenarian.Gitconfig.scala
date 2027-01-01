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
import aperture.*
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
import filesystemOptions.createParents
import filesystemOptions.deleteRecursively
import filesystemOptions.dereferenceSymlinks
import filesystemOptions.moveAtomically
import filesystemOptions.overwritePreexisting

// Git's configuration dialect: `[section]` and `[section "subsection"]` headers, `key = value`
// entries (a bare key meaning `true`), `#` and `;` comments, double-quoted values with escapes, and
// backslash continuation. A file is kept as its lines, so that a write changes only the line it
// concerns and preserves everything else as written.
private[octogenarian] object Gitconfig:
  enum Line derives Discernible:
    case Section(name: Text, subsection: Optional[Text], raw: Text)
    case Entry(key: Git.Config.Key, value: Text, raw: Text)
    case Other(raw: Text)

    def raw: Text

  def parse(text: Text): List[Line] =
    def recur(lines: List[Text], section: Optional[(Text, Optional[Text])], acc: List[Line])
    :   List[Line] =

      lines match
        case line :: rest =>
          val trimmed = line.trim

          if trimmed.starts("[") then
            val header = parseHeader(trimmed)
            recur(rest, header, Line.Section(header.lay("")(_(0)), header.let(_(1)), line) :: acc)
          else if trimmed.length == 0 || trimmed.starts("#") || trimmed.starts(";") then
            recur(rest, section, Line.Other(line) :: acc)
          else
            // A value ending in a backslash continues on the next line.
            val (whole, remaining) = continuation(line, rest)

            section.lay(recur(remaining, section, Line.Other(whole) :: acc)): (name, subsection) =>
              val (key, value) = parseEntry(whole.trim)
              val entry = Line.Entry(Git.Config.Key(name, subsection, key.lower), value, whole)
              recur(remaining, section, entry :: acc)

        case _ => acc.reverse

    recur(text.cut("\n"), Unset, Nil)

  private def continuation(line: Text, rest: List[Text]): (Text, List[Text]) =
    if !line.ends("\\") then (line, rest) else rest match
      case next :: remaining => continuation(t"${line.skip(1, Rtl)}\n$next", remaining)
      case _                 => (line, Nil)

  private def parseHeader(line: Text): Optional[(Text, Optional[Text])] =
    val close = Primitive.indexOf(line, ']')

    if close < 0 then Unset else
      val inner = line.keep(close).skip(1).trim
      val quote = Primitive.indexOf(inner, '"')

      if quote < 0 then
        // The deprecated `[section.subsection]` form keeps the subsection's case.
        val dot = Primitive.indexOf(inner, '.')
        if dot < 0 then (inner.lower, Unset) else (inner.keep(dot).lower, inner.skip(dot + 1))
      else
        val name = inner.keep(quote).trim.lower
        val subsection = unquote(inner.skip(quote))
        (name, subsection)

  private def parseEntry(text: Text): (Text, Text) =
    val equals = Primitive.indexOf(text, '=')

    if equals < 0 then (stripComment(text).trim, "true")
    else (text.keep(equals).trim, unquoteValue(text.skip(equals + 1).trim))

  private def stripComment(text: Text): Text =
    val hash = Primitive.indexOf(text, '#')
    val semicolon = Primitive.indexOf(text, ';')
    val cut = if hash < 0 then semicolon else if semicolon < 0 then hash else hash.min(semicolon)
    if cut < 0 then text else text.keep(cut)

  // Removes the outer quotes of a quoted value and resolves its escapes; an unquoted value is
  // trimmed and loses any trailing comment.
  private def unquoteValue(text: Text): Text =
    val builder = TextBuilder()
    val string = text

    def recur(index: Int, quoted: Boolean): Unit = if index < string.length then
      Primitive.charAt(string, index) match
        case '"'  => recur(index + 1, !quoted)

        case '\\' if index + 1 < string.length =>
          Primitive.charAt(string, index + 1) match
            case 'n'   => builder.append('\n')
            case 't'   => builder.append('\t')
            case 'b'   => builder.append('\b')
            case other => builder.append(other)

          recur(index + 2, quoted)

        case ('#' | ';') if !quoted => ()

        case other =>
          builder.append(other)
          recur(index + 1, quoted)

    recur(0, false)
    builder().trim

  private def unquote(text: Text): Text = unquoteValue(text)

  private def quote(value: Text): Text =
    val needs =
      value.contains("#") || value.contains(";") || value.starts(" ") || value.ends(" ")

    val escaped = Primitive.replace(Primitive.replace(value, "\\", "\\\\"), "\"", "\\\"")

    if needs || value.contains("\"") || value.contains("\\") then t"\"$escaped\"" else value

  def entries(lines: List[Line]): List[(Git.Config.Key, Text)] =
    lines.sweep { case Line.Entry(key, value, _) => (key, value) }

  private def header(key: Git.Config.Key): Text =
    key.subsection.lay(t"[${key.section}]"): subsection => t"[${key.section} \"$subsection\"]"

  private def sameSection(line: Line, key: Git.Config.Key): Boolean = line match
    case Line.Section(name, subsection, _) => name == key.section && subsection == key.subsection
    case _                                 => false

  // Sets `key` to `value`, replacing its last occurrence (or every occurrence, when `replaceAll`),
  // or adds it: at the end of its section if the section exists, else in a new section at the end.
  def set(lines: List[Line], key: Git.Config.Key, value: Text, replaceAll: Boolean): List[Line] =
    val entry = Line.Entry(key, value, t"\t${key.name} = ${quote(value)}")
    val occurrences = lines.filter { case Line.Entry(k, _, _) => k == key; case _ => false }

    if occurrences != Nil && !replaceAll then
      val last = occurrences.reverse.head
      lines.map: line => if Optional(line) == last then entry else line
    else if occurrences != Nil then
      lines.filter { case Line.Entry(k, _, _) => k != key; case _ => true }.pipe(add(_, key, value))
    else
      add(lines, key, value)

  // Adds an entry, keeping any existing ones.
  def add(lines: List[Line], key: Git.Config.Key, value: Text): List[Line] =
    val entry = Line.Entry(key, value, t"\t${key.name} = ${quote(value)}")

    def recur
      ( remaining: List[Line], inSection: Boolean, acc: List[Line] )
    :   List[Line] =

      remaining match
        case line :: rest =>
          val starts = sameSection(line, key)

          if inSection && line.isInstanceOf[Line.Section] then
            recur(rest, false, line :: entry :: acc)
          else
            recur(rest, inSection || starts, line :: acc)

        case _ =>
          if inSection then (entry :: acc).reverse
          else (entry :: Line.Section(key.section, key.subsection, header(key)) :: acc).reverse

    recur(lines, false, Nil)

  def unset(lines: List[Line], key: Git.Config.Key, all: Boolean): List[Line] =
    if all then lines.filter { case Line.Entry(k, _, _) => k != key; case _ => true }
    else
      val last = lines.filter { case Line.Entry(k, _, _) => k == key; case _ => false }.reverse.head
      lines.filter: line => Optional(line) != last

  def render(lines: List[Line]): Text = lines.map(_.raw).join("", "\n", "\n")

  def readFile(file: Path on Local)(using Tactic[Io.Error]): List[Line] =
    if file.existent() then parse(Objects.text(file.read[Data])) else Nil

  // Writes the file through a lock, as git does, so that two writers never interleave.
  def writeFile(file: Path on Local, lines: List[Line])
    ( using Tactic[Git.Error], Tactic[Io.Error] )
  :   Unit =

    val parent: Path on Local = file.parent.or(abort(Git.Error(Git.Error.Reason.Unexpected)))
    Refstore.ensureDirectory(parent)
    // The lock is the file's sibling; a name too long once suffixed is reported, not thrown.
    val lockFile: Path on Local =
      mitigate:
        case error: Path.Error => Git.Error(Git.Error.Reason.Unexpected)(using error.diagnostics)

      . protect(parent / t"${file.name}.lock")

    try lockFile.open[File](Write, OpenFlag.Create, OpenFlag.Exclusive): handle ?=> ()
    catch case error: Io.Error => abort(Git.Error(Git.Error.Reason.Locked(file.encode)))

    try
      lockFile.write(Objects.bytes(render(lines)))
      lockFile.moveTo(file)
    finally if lockFile.existent() then lockFile.delete()

  // The files git consults, from least to most specific: system, global, local, worktree.
  def files(gitDir: Path on Local, commonDir: Path on Local)
    ( using Tactic[Io.Error] )
  :   List[Path on Local] =

    val home: Optional[Text] = Optional(System.getProperty("user.home"))
    val xdgHome: Optional[Text] = Optional(System.getenv("XDG_CONFIG_HOME"))

    val xdgFile: Optional[Path on Local] = xdgHome match
      case directory: Text => path(directory).let(_ / "git" / "config")

      case _ => home match
        case directory: Text => path(directory).let(_ / ".config" / "git" / "config")
        case _               => Unset

    val globalFile: Optional[Path on Local] = home match
      case directory: Text => path(directory).let(_ / ".gitconfig")
      case _               => Unset

    val local = commonDir / "config"
    val worktree = gitDir / "config.worktree"
    val worktreeKey = Git.Config.Key("extensions", Unset, "worktreeconfig")
    val enabled = "true"

    val worktreeEnabled =
      entries(readFile(local)).exists: (key, value) => key == worktreeKey && value.lower == enabled

    systemFiles + xdgFile.let(List(_)).or(Nil) + globalFile.let(List(_)).or(Nil) +
      List(local) + (if worktreeEnabled then List(worktree) else Nil)

  // The system-wide file, which `git config --system` writes (#2528): `/etc/gitconfig`, or on
  // Windows the `etc\gitconfig` of the git installation on the `PATH`, which is the directory
  // above the one holding `git.exe`, or `mingw64\etc\gitconfig` there in an older installation.
  private def windows: Boolean =
    Optional(System.getProperty("os.name")).let { text => text.starts("Windows") }.or(false)

  def system: Path on Local =
    val unix: Path on Local = % / "etc" / "gitconfig"

    def exists(path: Path on Local): Boolean =
      java.nio.file.Files.exists(java.nio.file.Path.of(path.encode))

    if !windows then unix else
      val searched: List[Text] =
        Optional(System.getenv("PATH")).let { text => text.cut(";") }.or(Nil).filter(_ != "")

      def installation(entry: Text): Optional[Path on Local] =
        Refstore.absolute(entry).let: directory =>
          if !exists(directory / "git.exe") then Unset else directory.parent.let: parent =>
            if parent.name == "mingw64" then parent.parent else parent

      val root: Optional[Path on Local] =
        searched.bind { entry => installation(entry).let(List(_)).or(Nil) }.head

      root.lay(unix): root =>
        val current = root / "etc" / "gitconfig"
        val older = root / "mingw64" / "etc" / "gitconfig"
        if !exists(current) && exists(older) then older else current

  // The system-wide files git reads, least specific first: on Windows, the one shared by every
  // installation, `%PROGRAMDATA%\Git\config`, and then the installation's own.
  def systemFiles: List[Path on Local] =
    val shared: Optional[Path on Local] =
      if !windows then Unset else Optional(System.getenv("PROGRAMDATA")).let: directory =>
        Refstore.absolute(directory).let(_ / "Git" / "config")

    shared.let(List(_)).or(Nil) + List(system)

  // A configuration directory from the environment may be relative, which the XDG specification
  // says to ignore: such a file is simply absent.
  private def path(text: Text): Optional[Path on Local] = Refstore.absolute(text)

  // Every entry in force, in the order git lists them, with `include.path` files spliced in.
  def effective(gitDir: Path on Local, commonDir: Path on Local)
    ( using Tactic[Io.Error] )
  :   List[(Git.Config.Key, Text)] =

    files(gitDir, commonDir).bind(withIncludes(_, 0))

  private val includeKey: Git.Config.Key = Git.Config.Key("include", Unset, "path")

  def withIncludes(file: Path on Local, depth: Int)
    ( using Tactic[Io.Error] )
  :   List[(Git.Config.Key, Text)] =

    if depth > 10 || !file.existent() then Nil else
      def recur(remaining: List[(Git.Config.Key, Text)], acc: List[(Git.Config.Key, Text)])
      :   List[(Git.Config.Key, Text)] =

        remaining match
          case (`includeKey`, included) :: rest =>
            // An included path is absolute, or under the home directory, or else relative to
            // the file which includes it; git writes the relative ones with `/` on every host.
            def under(base: Optional[Path on Local], relative: Text): Optional[Path on Local] =
              base.let: base =>
                relative.cut("/").filter(_ != "").fold(base): (path: Path on Local, name: Text) =>
                  path.unsafeChild(name)(using Unsafe)

            val target: Optional[Path on Local] =
              path(included).or:
                if included.starts("~/")
                then under(path(System.getProperty("user.home").nn), included.skip(2))
                else under(file.parent, included)

            recur(rest, acc + target.lay(Nil)(withIncludes(_, depth + 1)))

          case entry :: rest => recur(rest, acc + List(entry))
          case _             => acc

      recur(entries(readFile(file)), Nil)
