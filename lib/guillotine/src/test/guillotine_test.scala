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
package guillotine

import soundness.*

import workingDirectories.javaBaseWorkingDirectory
import environments.javaBaseEnvironment
import abstractables.millisecondsAbstractable
import strategies.throwUnsafely
import errorDiagnostics.emptyDiagnostics

given silentExecEvent: ((Exec.Event is Loggable)^{}) = Loggable.silent[Exec.Event]


object Tests extends Suite("shell", m"Guillotine tests"):
  def run(): Unit =
    suite(m"Parsing"):
      test(m"parse simple command"):
        sh"ls -la"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"-la"))

      test(m"parse a substitution"):
        val flags = t"-la"
        sh"ls $flags"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"-la"))

      test(m"a substituted list gives an argument for each element"):
        val files = List(t"romeo.txt", t"juliet.txt")
        sh"cat -n $files"
      . assert:
          _.arguments == scala.collection.immutable.Seq(t"cat", t"-n", t"romeo.txt", t"juliet.txt")

      test(m"a substituted list joins the text on either side of it"):
        val files = List(t"romeo", t"juliet")
        sh"cat act-$files.txt"
      . assert(_.arguments == scala.collection.immutable.Seq(t"cat", t"act-romeo", t"juliet.txt"))

      test(m"an empty substituted list gives no argument"):
        val files = List[Text]()
        sh"cat $files -n"
      . assert(_.arguments == scala.collection.immutable.Seq(t"cat", t"-n"))

      test(m"an empty substituted list leaves the text beside it"):
        val files = List[Text]()
        sh"cat act-$files.txt"
      . assert(_.arguments == scala.collection.immutable.Seq(t"cat", t"act-.txt"))

      test(m"an empty list before an empty quotation gives an empty argument"):
        val files = List[Text]()
        sh"cat $files''"
      . assert(_.arguments == scala.collection.immutable.Seq(t"cat", t""))

      test(m"a substituted list within a quotation is a single argument"):
        val names = List(t"Romeo", t"Juliet")
        sh"echo 'O $names'"
      . assert(_.arguments == scala.collection.immutable.Seq(t"echo", t"O Romeo Juliet"))

      test(m"parse two substitutions"):
        val flags = t"-la"
        val file = t"filename"
        sh"ls $flags $file"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"-la", t"filename"))

      test(m"parse irregular spacing"):
        val flags = t"-la"
        val file = t"filename"
        sh"ls  $flags     $file"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"-la", t"filename"))

      test(m"parse irregular spacing 2"):
        val flags = t"-la"
        val file = t"filename"
        sh"ls  $flags $file"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"-la", t"filename"))

      test(m"adjacent substitutions"):
        val a = t"a"
        val b = t"b"
        sh"ls $a$b"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"ab"))

      test(m"substitute a list"):
        val a = List(t"a", t"b")
        sh"ls $a"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a", t"b"))

      test(m"substitute a single-quoted list"):
        val a = List(t"a", t"b")
        sh"ls '$a'"
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a b"))

      test(m"substitute in a double-quoted list"):
        val a = List(t"a", t"b")
        sh"""ls "$a""""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a b"))

      test(m"insertion after arg"):
        val a = List(t"a", t"b")
        sh"""ls ${a}x"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a", t"bx"))

      test(m"insertion before arg"):
        val a = List(t"a", t"b")
        sh"""ls x${a}"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"xa", t"b"))

      test(m"insertion before quoted arg"):
        val a = List(t"a", t"b")
        sh"""ls ${a}'x'"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a", t"bx"))

      test(m"insertion after quoted arg"):
        val a = List(t"a", t"b")
        sh"""ls 'x'${a}"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"xa", t"b"))

      test(m"empty list insertion unquoted"):
        val a = List()
        sh"""ls ${a}"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls"))

      test(m"empty list insertion quoted"):
        val a = List()
        sh"""ls '${a}'"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t""))

      test(m"empty parameters"):
        sh"""ls '' ''"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"", t""))

      test(m"three empty parameters"):
        sh"""ls '' '' ''"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"", t"", t""))

      test(m"one empty parameter, specified twice"):
        sh"""ls ''''"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t""))

      test(m"single quote inside double quotes"):
        sh"""ls "'" """
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"'"))

      test(m"double quote inside single quotes"):
        sh"""ls '"' """
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"\""))

      test(m"escaped double quote"):
        sh"""ls \" """
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"\""))

      test(m"escaped single quote"):
        sh"""ls \' """
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"'"))

      test(m"escape inside double quotes"):
        sh"""ls "a\"b" """
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a\"b"))

      test(m"backslash inside single quotes is literal"):
        sh"""ls 'a\b'"""
      . assert(_.arguments == scala.collection.immutable.Seq(t"ls", t"a\\b"))

      test(m"substitute a Pid"):
        val pid = Pid(42L)
        sh"echo $pid"
      . assert(_.arguments == scala.collection.immutable.Seq(t"echo", t"↯42"))

      test(m"substitute a Path on Linux"):
        val path: Path on Linux = (% / "etc" / "hosts").on[Linux]
        sh"cat $path"
      . assert(_.arguments == scala.collection.immutable.Seq(t"cat", t"/etc/hosts"))

    suite(m"Compile-time checking"):
      test(m"a value which is not a parameter is refused in plain words"):
        case class Scene(name: Text)
        val scene = Scene(t"balcony")

        demilitarize:
          sh"echo $scene"
        . map(_.message)
      . assert(_.exists(_.contains("a Scene cannot be substituted into a command")))

      test(m"unterminated single quote is a compile error"):
        demilitarize:
          sh"echo 'Hello world"
        . map(_.message)
      . assert(_.head.lay(false)(_.contains("single quote")))

      test(m"unterminated single quote focus is the opening quote"):
        demilitarize:
          sh"echo 'Hello world"
        . map(_.focus)
      . assert(_ == List("'"))

      test(m"unterminated double quote is a compile error"):
        demilitarize:
          sh"""echo "Hello"""
        . map(_.message)
      . assert(_.head.lay(false)(_.contains("double quote")))

      test(m"unterminated double quote focus is the opening quote"):
        demilitarize:
          sh"""echo "Hello"""
        . map(_.focus)
      . assert(_ == List("\""))

      test(m"trailing escape character is a compile error"):
        demilitarize:
          sh"""echo \"""
        . map(_.message)
      . assert(_.head.lay(false)(_.contains("escape character")))

      test(m"trailing escape character focus is the backslash"):
        demilitarize:
          sh"""echo \"""
        . map(_.focus)
      . assert(_ == List("\\"))

      test(m"escape character before a substitution is a compile error"):
        val file = t"file"
        demilitarize:
          sh"""ls \$file"""
        . map(_.message)
      . assert(_.head.lay(false)(_.contains("substitution")))

      test(m"quote opened after a substitution is positioned correctly"):
        val flags = t"-la"
        demilitarize:
          sh"ls $flags 'unclosed"
        . map(_.focus)
      . assert(_ == List("'"))

      test(m"a well-formed command produces no compile errors"):
        demilitarize:
          sh"""echo 'Hello world' "a b c" plain"""
      . assert(_ == Nil)

    suite(m"Showable, Inspectable, equality"):
      test(m"render simple command"):
        (sh"echo Hello World": Command).inspect
      . check(_ == t"""sh"echo Hello World"""")

      test(m"render command with quoted space"):
        (sh"echo 'Hello World'": Command).inspect
      . check(_ == t"""sh"echo 'Hello World'"""")

      test(m"render command with quote and space"):
        Command(t"echo", t"Don't stop").inspect
      . check(_ == t"sh\"\"\"echo \"Don't stop\"\"\"\"")

      test(m"render command with single and double quote"):
        Command(t"echo", t"single ' and double \" quotes").inspect
      . check(_ == t"sh\"\"\"echo \"single ' and double \\\" quotes\"\"\"\"")

      test(m"render command with tab"):
        Command(t"echo", t"a\tb").inspect
      . check(_ == t"""sh"echo 'a\tb'"""")

      test(m"render command with backslash"):
        Command(t"echo", t"back\\slash").inspect
      . check(_ == t"""sh"echo 'back\\slash'"""")

      test(m"render pipeline of two commands"):
        (sh"echo Hello" | sh"sed s/e/a/g").inspect
      . check(_ == t"""sh"echo Hello" | sh"sed s/e/a/g"""")

      test(m"render pipeline of three commands"):
        (sh"echo Hello" | sh"sed s/e/a/g" | sh"wc -c").inspect
      . check(_ == t"""sh"echo Hello" | sh"sed s/e/a/g" | sh"wc -c"""")

      test(m"command Showable produces unquoted form"):
        val cmd: Command = sh"echo hi"
        cmd.show
      . assert(_ == t"echo hi")

      test(m"pipeline Showable joins with pipe"):
        val pipe: Pipeline = sh"echo hi" | sh"cat"
        pipe.show
      . assert(_ == t"echo hi | cat")

      test(m"two commands written differently are equivalent"):
        sh"echo 'hello world'"
      . assert(_.arguments == sh"""echo "hello world"""".arguments)

      test(m"commands with different whitespace are equal"):
        sh"one two   three"
      . assert(_.arguments == sh"one   two three".arguments)

    suite(m"Pipeline construction"):
      test(m"pipe of two commands produces Pipeline of length 2"):
        (sh"echo a" | sh"cat").commands.length
      . assert(_ == 2)

      test(m"pipe of three commands flattens"):
        (sh"echo a" | sh"cat" | sh"wc").commands.length
      . assert(_ == 3)

      test(m"piping a Pipeline into a Command flattens"):
        ((sh"a" | sh"b")(sh"c")).commands.length
      . assert(_ == 3)

      test(m"piping a Command into a Pipeline flattens"):
        (sh"a"(sh"b" | sh"c")).commands.length
      . assert(_ == 3)

      test(m"piping two pipelines flattens to 4"):
        ((sh"a" | sh"b")(sh"c" | sh"d")).commands.length
      . assert(_ == 4)

      test(m"`|` and `apply` produce equal pipelines"):
        (sh"echo a" | sh"cat").commands.map(_.arguments)
        == sh"cat"(sh"echo a").commands.map(_.arguments)
      . assert(_ == true)

    suite(m"Parameterizable substitution"):
      test(m"Pid substitutes with no extra quoting"):
        val pid = Pid(42L)
        sh"kill $pid"
      . assert(_.arguments == scala.collection.immutable.Seq(t"kill", t"↯42"))

      test(m"Path substitutes encoded form"):
        val path: Path on Linux = (% / "tmp" / "x").on[Linux]
        sh"rm $path"
      . assert(_.arguments == scala.collection.immutable.Seq(t"rm", t"/tmp/x"))

      test(m"Custom Parameterizable via contramap"):
        case class Tag(value: Int)
        given Tag is Parameterizable = summon[Text is Parameterizable].contramap(t => t"<${t.value}>")
        sh"echo ${Tag(7)}"
      . assert(_.arguments == scala.collection.immutable.Seq(t"echo", t"<7>"))

    suite(m"Execution — result shapes"):
      test(m"echo string"):
        sh"echo hello".exec[Text]().trim
      . assert(_ == t"hello")

      test(m"substitute string into echo"):
        val text = t"Hello world!"
        sh"echo $text".exec[Text]().trim
      . assert(_ == t"Hello world!")

      test(m"pipe output through two commands"):
        (sh"echo 'Hello world'" | sh"sed s/e/a/g").exec[Text]().trim
      . assert(_ == t"Hallo world")

      test(m"pipe output through three commands"):
        (sh"echo 'a b c'" | sh"tr ' ' '\n'" | sh"wc -l").exec[Text]().trim
      . assert(_ == t"3")

      test(m"read stream of strings"):
        sh"echo 'Hello world'".exec[Chain[Text]]().to[List]
      . assert(_ == List(t"Hello world"))

      test(m"read list of strings"):
        sh"printf 'a\nb\nc\n'".exec[List[Text]]()
      . assert(_ == List(t"a", t"b", t"c"))

      test(m"read all bytes"):
        sh"echo 'Hello world'".exec[Data]().to[List]
      . assert(_ == Data(72, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100, 10).to[List])

      test(m"read as String"):
        sh"echo hi".exec[String]().trim
      . assert(_ == "hi")

      test(m"read Stderr"):
        sh"sh -c 'echo oops 1>&2'".exec[Stderr]().text.trim
      . assert(_ == t"oops")

      test(m"exec[Unit] succeeds"):
        sh"true".exec[Unit]()
      . assert(_ == ())

      test(m"successful Exit"):
        sh"true".exec[Exit]()
      . assert(_ == Exit.Ok)

      test(m"failed Exit"):
        sh"false".exec[Exit]()
      . assert(_ == Exit.Fail(1))

      test(m"non-default Exit code"):
        sh"sh -c 'exit 7'".exec[Exit]()
      . assert(_ == Exit.Fail(7))

    suite(m"Process lifecycle"):
      test(m"fork sleeping process is non-blocking"):
        val t0 = java.lang.System.currentTimeMillis
        sh"sleep 0.2".fork[Unit]()
        java.lang.System.currentTimeMillis - t0
      . assert(_ <= 100L)

      test(m"exec sleeping process blocks"):
        val t0 = java.lang.System.currentTimeMillis
        sh"sleep 0.2".exec[Unit]()
        java.lang.System.currentTimeMillis - t0
      . assert(_ >= 200L)

      test(m"fork and await"):
        val t0 = java.lang.System.currentTimeMillis
        val proc = sh"sleep 0.2".fork[Unit]()
        proc.await()
        java.lang.System.currentTimeMillis - t0
      . assert(_ >= 200L)

      test(m"fork and abort"):
        val t0 = java.lang.System.currentTimeMillis
        val proc = sh"sleep 0.2".fork[Unit]()
        proc.abort()
        java.lang.System.currentTimeMillis - t0
      . assert(_ <= 100L)

      test(m"fork and kill"):
        val t0 = java.lang.System.currentTimeMillis
        val proc = sh"sleep 0.2".fork[Unit]()
        proc.kill()
        java.lang.System.currentTimeMillis - t0
      . assert(_ <= 100L)

      test(m"alive flag is true after fork"):
        val proc = sh"sleep 0.5".fork[Unit]()
        val a = proc.alive
        proc.kill()
        a
      . assert(_ == true)

      test(m"alive flag is false after attend"):
        val proc = sh"sh -c 'exit 0'".fork[Unit]()
        proc.attend()
        proc.alive
      . assert(_ == false)

      test(m"exitStatus reflects exit code"):
        val proc = sh"sh -c 'exit 5'".fork[Unit]()
        proc.exitStatus()
      . assert(_ == Exit.Fail(5))

      test(m"await with timeout fires Async.Error"):
        val proc = sh"sleep 1".fork[Unit]()
        val outcome = capture[Async.Error](proc.await(50L))
        proc.kill()
        outcome
      . assert(_.reason == Async.Error.Reason.Timeout)

      test(m"await with sufficient duration returns"):
        val proc = sh"sleep 0.05".fork[Unit]()
        proc.await(2000L)
      . assert(_ == ())

    suite(m"Pseudoterminals"):
      test(m"a command on a pseudo-terminal finds a terminal"):
        sh"sh -c '[ -t 0 ] && [ -t 1 ] && [ -t 2 ] && echo terminal'".pty().exec[Text]().trim
      . assert(_ == t"terminal")

      test(m"the pseudo-terminal is a device"):
        sh"tty".pty().exec[Text]().s.startsWith("/dev/")
      . assert(_ == true)

      test(m"the pseudo-terminal has the requested size"):
        sh"stty size".pty(100, 30).exec[Text]().trim
      . assert(_ == t"30 100")

      test(m"standard error is written to the pseudo-terminal"):
        sh"sh -c 'echo err 1>&2'".pty().exec[Text]().trim
      . assert(_ == t"err")

      test(m"the exit status of a command on a terminal is reported"):
        sh"sh -c 'exit 3'".pty().exec[Exit]()
      . assert(_ == Exit.Fail(3))

      test(m"output written before a quick exit is not lost"):
        sh"echo hello".pty().session: terminal ?=>
          terminal.attend()
          terminal.text().trim
      . assert(_ == t"hello")

      test(m"text typed at the terminal reaches the command"):
        sh"head -n 1".pty().session: terminal ?=>
          t"hi\r".writeTo(terminal)
          terminal.text().s.replace("\r", "").nn.trim.nn.tt
      . assert(_ == t"hi\nhi")

      test(m"the end-of-file character ends a read from the terminal"):
        sh"cat".pty().session: terminal ?=>
          terminal.stdin(Stream(Data(104, 105, 13, 4)))
          terminal.await()
      . assert(_ == Exit.Ok)

      test(m"a raw terminal has no echo and no line editing"):
        sh"stty -a".pty(termios = Termios.raw).exec[Text]()
      . assert { report => report.contains(t"-echo") && report.contains(t"-icanon") }

      test(m"a raw terminal delivers each byte as it is typed"):
        sh"head -c 2".pty(termios = Termios.raw).session: terminal ?=>
          t"hi".writeTo(terminal)
          terminal.text()
      . assert(_ == t"hi")

      test(m"the line discipline can be read"):
        sh"sleep 5".pty(termios = Termios.raw).session: terminal ?=>
          val mode: Termios = terminal.mode
          mode
      . assert(_ == Termios.raw)

      test(m"the line discipline is cooked unless given"):
        sh"sleep 5".pty().session: terminal ?=>
          terminal.mode.canonical && terminal.mode.echo
      . assert(_ == true)

      test(m"the line discipline can be changed while the command runs"):
        sh"sh -c 'read line; stty -a'".pty().session: terminal ?=>
          terminal.mode = Termios.raw
          t"\n".writeTo(terminal)
          terminal.text()
      . assert(_.contains(t"-echo"))

      test(m"a resized terminal reports its new size"):
        sh"sh -c 'read line; stty size'".pty().session: terminal ?=>
          terminal.resize(132, 50)
          Data(13).writeTo(terminal)
          terminal.text().trim
      . assert(_ == t"50 132")

      test(m"a command on a terminal can be killed"):
        sh"sleep 10".pty().session: terminal ?=>
          terminal.kill()
          terminal.exitStatus()
      . assert(_ == Exit.Fail(137))

      test(m"a session hangs up on a command still running at its end"):
        val pid: Long = sh"sleep 30".pty().session: terminal ?=>
          terminal.pid.value

        ProcessHandle.of(pid).nn.isPresent
      . assert(_ == false)

      test(m"a session ends its command when its block throws"):
        val pids = scala.collection.mutable.ListBuffer[Long]()

        try sh"sleep 30".pty().session: terminal ?=>
          pids += terminal.pid.value
          throw Exception("abandoned")
        catch case _: Exception => ()

        List.from(pids).map(ProcessHandle.of(_).nn.isPresent)
      . assert(_ == List(false))

      test(m"a session ends though a background job holds the terminal"):
        // The background `sleep` ignores the hang-up and keeps the terminal open after `sh` exits,
        // so the terminal's output never ends; the session must end without waiting for it.
        val start = java.lang.System.nanoTime
        sh"sh -c '(trap \"\" HUP; sleep 5) & echo started'".pty().session: terminal ?=>
          terminal.attend()

        (java.lang.System.nanoTime - start)/1_000_000L < 3000L
      . assert(_ == true)

      test(m"interrupting a command run directly on a terminal stops it"):
        // `^C` reaches a program only through its terminal's foreground process group, which the
        // terminal has only if it is the program's controlling terminal.
        sh"cat".pty().session: terminal ?=>
          Data(3).writeTo(terminal)
          terminal.exitStatus()
      . assert(_ == Exit.Fail(130))

      test(m"a missing command on a terminal raises Exec.Error"):
        capture[Exec.Error](sh"definitely-not-a-binary-xyz".pty().exec[Text]())
      . assert(_.command.arguments.head == t"definitely-not-a-binary-xyz")

    suite(m"Stdin and stderr"):
      test(m"pipe Chain[Data] into stdin"):
        val proc = sh"cat".fork[Text]()
        proc.stdin(Stream(Data(104, 105, 10)))
        proc.await().trim
      . assert(_ == t"hi")

      test(m"drive a live process incrementally through its intake"):
        val proc = sh"cat".fork[Text]()
        val intake = proc.intake
        intake.put(Data(104, 105, 10))
        intake.flush()
        // The pipe is still open, so `cat` is still running and echoing.
        val alive = proc.alive
        intake.put(Data(98, 121, 101, 10))
        intake.finish()
        (alive, proc.await().trim)
      . assert(_ == (true, t"hi\nbye"))

      test(m"pipe Chain[Data] into the head of a pipeline"):
        val proc = (sh"cat" | sh"tr a-z A-Z").fork[Text]()
        proc.stdin(Stream(Data(104, 105, 10)))
        proc.await().trim
      . assert(_ == t"HI")

      test(m"drive a live pipeline incrementally through its intake"):
        val proc = (sh"cat" | sh"tr a-z A-Z").fork[Text]()
        val intake = proc.intake
        intake.put(Data(104, 105, 10))
        intake.flush()
        val alive = proc.alive
        intake.put(Data(98, 121, 101, 10))
        intake.finish()
        (alive, proc.await().trim)
      . assert(_ == (true, t"HI\nBYE"))

      test(m"a merged command's errors are in its output, in order"):
        sh"sh -c 'echo alarum; echo excursions 1>&2; echo retreat'".merged.exec[Text]().trim
      . assert(_ == t"alarum\nexcursions\nretreat")

      test(m"a merged command's own error stream is empty"):
        val proc = sh"sh -c 'echo alarum 1>&2'".merged.fork[Text]()
        val bytes = proc.stderr().memoize
        (proc.await().trim, bytes.utf8.s)
      . assert(_ == (t"alarum", ""))

      test(m"read stderr from a forked job"):
        val proc = sh"sh -c 'echo err 1>&2; sleep 0.05'".fork[Unit]()
        val bytes = proc.stderr().memoize
        proc.await()
        bytes.utf8.s.trim
      . assert(_ == "err")

    suite(m"Detached processes"):
      import filesystemBackends.javaBaseFilesystem
      import charsets.utf8Charset, textSanitizers.skipSanitizer
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory

      test(m"A detached command answers a pid"):
        sh"true".detach().value > 0L
      . assert(_ == true)

      test(m"A detached command's output is appended to its log, whose parents are made"):
        temporaryDirectory[Path on Linux].open[Scratch](Read & Write): handle ?=>
          val log: Path on Linux = handle.stem / "nested" / "out.log"
          sh"echo detached".detach(log)

          def read(remaining: Int): Text =
            // The log exists, empty, from the moment the process starts.
            val content: Text = safely(log.read[Text]).or(t"")
            if content != t"" || remaining == 0 then content
            else
              Thread.sleep(100)
              read(remaining - 1)

          read(30)
      . assert(_ == t"detached\n")

    suite(m"Pid"):
      test(m"Pid show formats with arrow"):
        Pid(123L).show
      . assert(_ == t"↯123")

      test(m"Pid encode formats with arrow"):
        Pid(123L).encode
      . assert(_ == t"↯123")

      test(m"decode Pid from numeric Text"):
        t"42".as[Pid]
      . assert(_ == Pid(42L))

      test(m"decode Pid from non-numeric Text raises Number.Error"):
        capture[Number.Error](t"abc".as[Pid])
      . assert(_.text == t"abc")

    suite(m"OS Process"):
      test(m"Process() returns the current process"):
        Process().pid.value
      . assert(_ == ProcessHandle.current.nn.pid)

      test(m"Process(pid) constructs from a valid pid"):
        val cur = Process()
        Process(cur.pid).pid
      . assert(_ == Process().pid)

      test(m"Process(invalid pid) raises Pid.Error"):
        // `.pid` rather than the `Process` itself: the fresh capability may not leak into
        // `capture`'s result.
        capture[Pid.Error](Process(Pid(Long.MaxValue)).pid)
      . assert(_.pid == Pid(Long.MaxValue))

      test(m"current process has a parent"):
        // A direct match rather than `let`/`or`: the `Optionality` evidence cannot span the
        // capability-typed element.
        Process().parent.lay(Pid(0L))(_.pid)
      . assert(_ != Pid(0L))

    suite(m"Job-as-Process"):
      test(m"Job exposes its OS process via .process"):
        val job = sh"sleep 0.3".fork[Unit]()
        val osProc = job.process
        val matched = osProc.pid == job.pid
        job.kill()
        matched
      . assert(_ == true)

    suite(m"Implied return type via Intelligible"):
      test(m"echo() returns Text"):
        sh"echo hi"().trim
      . assert(_ == t"hi")

      test(m"head() returns Chain[Text]"):
        sh"head -n 1 /dev/null"().to[List]
      . assert(_ == Nil)

      test(m"sleep() returns Exit"):
        sh"sleep 0.01"()
      . assert(_ == Exit.Ok)

    suite(m"Exec.Error"):
      test(m"running a missing binary raises Exec.Error"):
        capture[Exec.Error](sh"definitely-not-a-binary-xyz".exec[Text]())
      . assert(_.command.arguments.head == t"definitely-not-a-binary-xyz")

      test(m"Exec.Error reports the failing command"):
        val err = capture[Exec.Error](sh"definitely-not-a-binary-xyz".exec[Text]())
        err.command.arguments.length
      . assert(_ == 1)

    suite(m"Nested commands"):
      test(m"nested Command in sh -c"):
        val cmd = sh"echo 'Hello world'"
        sh"sh -c '$cmd'".exec[Text]().trim
      . assert(_ == t"Hello world")

      test(m"Command#escape wraps each argument in single quotes"):
        Command(t"echo", t"a b").escape
      . assert(_ == t"'echo' 'a b'")

    suite(m"Native-rendering coverage"):
      test(m"guillotine's types inspect natively"):
        Inspectable.fallbacks(Pid(1234L).inspect, sh"ls -la".inspect)
      . assert(_ == Nil)

      test(m"A PID shows its number, marked as a process"):
        Pid(1234L).inspect
      . assert(_ == t"↯1234")
