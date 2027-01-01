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
package virility

import soundness.*

object Tests extends Suite("roff", m"Virility Tests"):
  def run(): Unit =
    suite(m"Escaping tests"):
      test(m"Hyphens become hyphen-minus escapes"):
        Roff.escape("list-files")
      . assert(_ == "list\\-files")

      test(m"Backslashes become the rs escape"):
        Roff.escape("C:\\Users")
      . assert(_ == "C:\\[rs]Users")

      test(m"A backslash before a hyphen escapes both independently"):
        Roff.escape("a\\-b")
      . assert(_ == "a\\[rs]\\-b")

      test(m"Newlines become spaces"):
        Roff.escape("one\ntwo")
      . assert(_ == "one two")

      test(m"Quoted arguments escape embedded double quotes"):
        Roff.quote("a\"b")
      . assert(_ == "\"a\\[dq]b\"")

      test(m"Quoted arguments keep hyphens verbatim"):
        Roff.quote("2026-08-17")
      . assert(_ == "\"2026-08-17\"")

    suite(m"Serialization tests"):
      test(m"A minimal document is a TH line with trailing arguments dropped"):
        Roff("grep", 1).serialize
      . assert(_ == ".TH \"GREP\" \"1\"\n")

      test(m"Unset middle arguments are kept when later ones are set"):
        Roff("grep", 1, Unset, Unset, "User Commands").serialize
      . assert(_ == ".TH \"GREP\" \"1\" \"\" \"\" \"User Commands\"\n")

      test(m"A paragraph starting with a dot is protected"):
        Roff.Block.Paragraph(Roff.Inline.plain(".profile is read at startup")).serialize
      . assert(_ == List(".P", "\\&.profile is read at startup"))

      test(m"A paragraph starting with a quote is protected"):
        Roff.Block.Paragraph(Roff.Inline.plain("'quoted' words")).serialize
      . assert(_ == List(".P", "\\&'quoted' words"))

      test(m"Bold and italic serialize as font alternations"):
        Roff.Block.Paragraph
         (List(Roff.Inline.bold("ls"), Roff.Inline.Plain(" "), Roff.Inline.italic("file")))
        . serialize
      . assert(_ == List(".P", "\\fBls\\fP \\fIfile\\fP"))

      test(m"Examples pass through EX/EE with escaping"):
        Roff.Block.Example(List("grep -r pattern .", ".hidden")).serialize
      . assert(_ == List(".EX", "grep \\-r pattern .", "\\&.hidden", ".EE"))

      test(m"A tagged paragraph emits TP, tag line and body line"):
        Roff.Block.Tagged
         (List(Roff.Inline.bold("--verbose")), Roff.Inline.plain("Print more detail."))
        . serialize
      . assert(_ == List(".TP", "\\fB\\-\\-verbose\\fP", "Print more detail."))

      test(m"A tagged paragraph with no body emits only its tag"):
        Roff.Block.Tagged(List(Roff.Inline.bold("HOME")), Nil).serialize
      . assert(_ == List(".TP", "\\fBHOME\\fP"))

      test(m"Sections nest their blocks and indentation closes with RE"):
        Roff
         ("demo", 1, "2026-08-17", "demo 1.0", "User Commands",
          List
           (Roff.Block.Section
             ("Name",
              List
               (Roff.Block.Paragraph(Roff.Inline.plain("demo - a demonstration")),
                Roff.Block.Indented
                 (List(Roff.Block.Paragraph(Roff.Inline.plain("indented"))))))))
        . serialize
      . assert(_ == ".TH \"DEMO\" \"1\" \"2026-08-17\" \"demo 1.0\" \"User Commands\"\n"
                    + ".SH \"Name\"\ndemo \\- a demonstration\n.RS\n.P\nindented\n.RE\n")
