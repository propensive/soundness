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
package prophesy

import soundness.*

import prophesy.KeywordPattern.{Element, Expectation}
import prophesy.ScalaKeywords
import prophesy.Lexeme.Bracket

object Tests extends Suite("completions", m"Prophesy tests"):
  def run(): Unit =
    // A miniature tree exercising the lookup semantics; the real Scala tree is exercised
    // end-to-end from harlequin's tests. Reversed contexts read caret-outwards: the head is
    // the lexeme immediately before the caret.
    val statement = Keywords(Set("val", "var", "def", "if"))
    val definition = Keywords(Set("def", "given"))
    val parameter = Keywords(Set("using"), Expectation.TermBinding)

    val tree = KeywordPattern
      ( Unset,
        List
         ( Element.Exact(Lexeme.Break) -> KeywordPattern(statement),
           Element.Exact(Lexeme.Start) -> KeywordPattern(statement),
           Element.Exact(Lexeme.Symbol(".")) -> KeywordPattern
             ( Keywords(Set(), Expectation.Nothing) ),
           Element.Exact(Lexeme.Keyword("inline")) -> KeywordPattern
             ( definition,
               List
                ( Element.Exact(Lexeme.Keyword("transparent")) -> KeywordPattern(definition),
                  Element.Exact(Lexeme.Open(Bracket.Round)) -> KeywordPattern(parameter) ) ),
           Element.ValueEnd -> KeywordPattern(Keywords(Set("match"))) ) )

    suite(m"Keyword sets"):
      test(m"hard and soft keywords are disjoint"):
        ScalaKeywords.hard.filter(ScalaKeywords.soft.has(_))
      . assert(_.nil)

      test(m"the full set is the union of hard and soft"):
        ScalaKeywords.all
      . assert(_ == ScalaKeywords.hard + ScalaKeywords.soft)

      test(m"soft keywords are included"):
        List("inline", "using", "extension", "end").all { (word: Text) => ScalaKeywords.all.has(word) }
      . assert(_ == true)

    suite(m"Pattern-tree lookup"):
      test(m"an empty context yields the empty result"):
        tree(Nil)
      . assert(_ == Keywords.empty)

      test(m"a statement boundary offers statement keywords"):
        tree(List(Lexeme.Break))
      . assert(_ == statement)

      test(m"start of input offers statement keywords"):
        tree(List(Lexeme.Start))
      . assert(_ == statement)

      test(m"after a dot, keywords are impossible but members remain valid"):
        tree(List(Lexeme.Symbol(".")))
      . assert(_ == Keywords(Set(), Expectation.Nothing))

      test(m"the issue's example: transparent inline unambiguously offers definitions"):
        tree(List(Lexeme.Keyword("inline"), Lexeme.Keyword("transparent")))
      . assert(_ == definition)

      test(m"the same last token in a parameter list resolves differently"):
        tree
          ( List
             ( Lexeme.Keyword("inline"),
               Lexeme.Open(Bracket.Round),
               Lexeme.Term,
               Lexeme.Keyword("def") ) )
      . assert(_ == parameter)

      test(m"an unmatched deeper context falls back to the enclosing result"):
        tree(List(Lexeme.Keyword("inline"), Lexeme.Literal))
      . assert(_ == definition)

      test(m"a class element matches any of its members"):
        (tree(List(Lexeme.Term)), tree(List(Lexeme.Close(Bracket.Brace))))
      . assert(_ == (Keywords(Set("match")), Keywords(Set("match"))))

      test(m"an exact branch takes precedence over a later class branch"):
        // `Term` also matches `ValueEnd`, but the keyword branch is listed first for the
        // `inline` lexeme, which is not a `Term`; conversely a `Term` never reaches the
        // keyword branches.
        tree(List(Lexeme.Keyword("inline")))
      . assert(_ == definition)

      test(m"lookup consumes no more context than the tree's depth"):
        val deep: proscenium.List[Lexeme] =
          List.from((scala.collection.immutable.List.fill(10)(Lexeme.Term) :+ Lexeme.Break))
        tree(Lexeme.Symbol(".") :: deep)
      . assert(_ == Keywords(Set(), Expectation.Nothing))
