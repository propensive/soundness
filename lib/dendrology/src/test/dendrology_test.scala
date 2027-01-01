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
package dendrology

import soundness.*
import proscenium.dysasymptotics.{linearAccess, linearSize} // the suite counts and indexes small rendered lists

import strategies.throwUnsafely
import textMetrics.uniformMetric

object Tests extends Suite("tree", m"Dendrology tests"):

  case class Tree(value: Text, children: List[Tree] = Nil)

  val life = List(
    Tree("Plantae", List()),
    Tree("Fungi", List(
      Tree("Rozellomyceta", List()),
      Tree("Aphelidiomyceta", List()),
      Tree("Eumycota", List()),
    )),
    Tree("Protozoa", List()),
    Tree("Bacteria", List()),
    Tree("Animalia", List(
      Tree("Chordata", List(
        Tree("Mammalia", List(
          Tree("Carnivora", List(
            Tree("Feliadae", List()),
            Tree("Canidae", List(
              Tree("Canis", List()),
            )),
            Tree("Ursidae", List())
          ))
        ))
      ))
    ))
  )

  val types = Dag(
    "Any"           -> Set(),
    "Matchable"     -> Set("Any"),
    "AnyVal"        -> Set("Matchable"),
    "AnyRef"        -> Set("Matchable"),
    "Unit"          -> Set("AnyVal"),
    "Boolean"       -> Set("AnyVal"),
    "Int"           -> Set("AnyVal"),
    "String"        -> Set("AnyRef"),
    "List[Int]"     -> Set("AnyRef"),
    "Null"          -> Set("String", "List[Int]"),
    "Nothing"       -> Set("Null", "Unit", "Boolean", "Int")
  )

  def run(): Unit =
    import dagStyles.boxDrawingDagStyle
    DagDiagram(types).render { node => t"▪ $node" }

    test(m"Tree flow: node content wraps into follow-on rows"):
      import treeStyles.squareTreeStyle
      TreeDiagram.by[Tree](_.children)
        ( Tree("the quick brown fox"), Tree("leaf") )
      . flow(11)(_.value).to[List]
    . assert(_ == List("├─the quick", "│ brown fox", "└─leaf"))

    test(m"Tree flow: follow-on rows under a last child use space, not an extender"):
      import treeStyles.squareTreeStyle
      TreeDiagram.by[Tree](_.children)
        ( Tree("parent", List(Tree("the quick brown fox"))) )
      . flow(13)(_.value).to[List]
    . assert(_ == List("└─parent", "  └─the quick", "    brown fox"))

    test(m"Tree flow: wider follow-on tiles never overflow the width"):
      // The `space` replacing `last` on follow-on rows is a cell wider, so the wrap budget
      // must come from the follow-on prefix, or every continuation row overflows by one.
      given TreeDiagram.Style[Text] =
        TreeDiagram.TextualStyle(space = "  ", last = "└", branch = "├", extender = "│ ")

      TreeDiagram.by[Tree](_.children)
        ( Tree("parent", List(Tree("ab abcdef ghi jklmno"))) )
      . flow(13)(_.value).to[List]
    . assert(_ == List("└parent", "  └ab abcdef", "    ghi", "    jklmno"))

    test(m"Lane DAG: a wide glyph's column measures display cells, not chars"):
      import laneDagStyles.boxDrawingLaneDagStyle
      import hieroglyph.textMetrics.wideCharacterWidthMetric
      val dag = Dag("A" -> Set(), "B" -> Set("A"))
      val glyph = (n: Text) => if n == "A" then "日" else "● "
      LaneDagDiagram(dag).render(glyph, n => t" $n")
    . assert(_ == List("日 A", "│ ", "●  B"))

    test(m"Lane DAG: linear chain"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set(), "B" -> Set("A"), "C" -> Set("B"))
      LaneDagDiagram(dag).render(node => t" $node").join("\n")

    . assert(_ == "●  A\n│ \n●  B\n│ \n●  C")

    test(m"Lane DAG: diamond"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set("A"),
          "D" -> Set("B", "C") )
      LaneDagDiagram(dag).render(node => t" $node").size

    . assert(_ == 7)

    test(m"Lane DAG: diamond layout shapes"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set("A"),
          "D" -> Set("B", "C") )
      val rendered = LaneDagDiagram(dag).render(node => "")
      val nodeMark = '●'
      ( rendered.head.lay(false)(Primitive.indexOf(_, nodeMark) >= 0),
        rendered.last.lay(false)(Primitive.indexOf(_, nodeMark) >= 0),
        rendered.at(Sec).lay(false)(Primitive.indexOf(_, nodeMark) >= 0),
        rendered.at((rendered.size - 2).z).lay(false)(Primitive.indexOf(_, nodeMark) >= 0) )

    . assert(_ == (true, true, false, false))

    test(m"Lane DAG: a Hasse diagram draws directly"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val divisors = Hasse(Set(1, 2, 4))((a, b) => b%a == 0)
      LaneDagDiagram(divisors).render(node => t" $node").size

    . assert(_ == 5)

    test(m"Lane DAG: a frozen topology draws as its Dag does"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set(), "B" -> Set("A"), "C" -> Set("B"))
      val frozen: Topology[Text]^{} = dag.freeze
      val fromDag = LaneDagDiagram(dag).render(node => t" $node").join("\n")
      val fromFrozen = LaneDagDiagram(frozen).render(node => t" $node").join("\n")
      fromFrozen == fromDag && !Primitive.isEmpty(fromDag)

    . assert(_ == true)

    test(m"Lane DAG: single node"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set())
      LaneDagDiagram(dag).render(node => t" $node").join("\n")

    . assert(_ == "●  A")

    test(m"Lane DAG: high fan-out"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "root" -> Set(),
          "a"    -> Set("root"),
          "b"    -> Set("root"),
          "c"    -> Set("root"),
          "d"    -> Set("root") )
      LaneDagDiagram(dag).render(node => t" $node").size

    . assert(_ == 9)

    test(m"Lane DAG: high fan-in"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "a"    -> Set(),
          "b"    -> Set(),
          "c"    -> Set(),
          "d"    -> Set(),
          "sink" -> Set("a", "b", "c", "d") )
      LaneDagDiagram(dag).render(node => t" $node").size

    . assert(_ == 9)

    test(m"Lane DAG: linear chain detail"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set(), "B" -> Set("A"), "C" -> Set("B"))
      LaneDagDiagram(dag).render(node => t" $node")

    . assert(_ == List("●  A", "│ ", "●  B", "│ ", "●  C"))

    test(m"Lane DAG: crossing renders as horizontal not junction"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set(),
          "D" -> Set("A", "C") )
      LaneDagDiagram(dag).render(node => "").join("\n").cut("\n").size

    . assert(_ == 7)

    test(m"Lane DAG: per-vertex glyph"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set(), "B" -> Set("A"))
      val glyph = (n: Text) => if n == "A" then "★ " else "● "
      LaneDagDiagram(dag).render(glyph, n => t" $n")

    . assert(_ == List("★  A", "│ ", "●  B"))

    test(m"Lane DAG: compact preserves single-vertical row"):
      import laneDagStyles.boxDrawingLaneDagStyle
      // A→B is a direct edge: connector has exactly one Vertical, must stay.
      val dag = Dag("A" -> Set(), "B" -> Set("A"))
      LaneDagDiagram(dag).compact.render(n => t" $n").size

    . assert(_ == 3)

    test(m"Lane DAG: compact removes multi-vertical pass-through row"):
      import laneDagStyles.boxDrawingLaneDagStyle
      // A→D is long, B and C are between. After A's row a connector row of
      // pure pass-throughs (multi-vertical) appears; compact should drop it.
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set("B"),
          "D" -> Set("A", "C") )
      val full = LaneDagDiagram(dag).render(n => t" $n").size
      val compact = LaneDagDiagram(dag).compact.render(n => t" $n").size
      compact < full

    . assert(_ == true)

    test(m"Layered DAG: linear chain has one node per level"):
      val dag = Dag("A" -> Set(), "B" -> Set("A"), "C" -> Set("B"))
      LayeredDagDiagram(dag).rows.count((_, nodesAt) => !nodesAt.nil)

    . assert(_ == 3)

    test(m"Layered DAG: diamond packs siblings into one row"):
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set("A"),
          "D" -> Set("B", "C") )
      // Three node rows: [A], [B,C], [D]
      LayeredDagDiagram(dag).nodesAt.filter(!_.nil).map(_.size)

    . assert(_ == List(1, 2, 1))

    // Reached in order from `A`, `C` precedes `D`, so `A → D` would cross `B → C`; the layering
    // swaps them and the connector row needs no crossing tile.
    test(m"Layered DAG: crossing minimisation removes an avoidable crossing"):
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set(),
          "C" -> Set("A", "B"),
          "D" -> Set("A") )
      LayeredDagDiagram(dag).tiles.flat.has(DagDiagram.Tile.Crossing)

    . assert(_ == false)

    test(m"Layered DAG: balanced ranking sinks a source toward its dependent"):
      import rankings.balancedRanking
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set(),
          "C" -> Set("A"),
          "D" -> Set("B", "C") )
      LayeredDagDiagram(dag).nodesAt.filter(!_.nil).map(_.size)

    . assert(_ == List(1, 2, 1))

    test(m"Layered DAG: per-vertex glyph"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag("A" -> Set(), "B" -> Set("A"))
      val glyph = (n: Text) => if n == "A" then "★ " else "● "
      LayeredDagDiagram(dag).render(glyph)

    . assert(_ == List("★ ", "│ ", "● "))

    test(m"Layered DAG: variable column widths"):
      import laneDagStyles.boxDrawingLaneDagStyle
      // The B node has a wide glyph; column 0 should expand to fit it.
      val dag = Dag("A" -> Set(), "B" -> Set("A"))
      val glyph = (n: Text) => if n == "B" then "[long]" else "●     "
      LayeredDagDiagram(dag).render(glyph)

    . assert(_ == List("●     ", "│     ", "[long]"))

    test(m"Lane DAG: variable column widths in connectors"):
      import laneDagStyles.boxDrawingLaneDagStyle
      val dag = Dag
        ( "A" -> Set(),
          "B" -> Set("A"),
          "C" -> Set("A"),
          "D" -> Set("B", "C") )
      val glyph = (n: Text) => t"[$n]"
      val rendered = LaneDagDiagram(dag).render(glyph, n => "")
      // Connector tiles widen: a row of `├─╮` becomes `├──╮` etc when col widths grow.
      // We just check that all rows in the rendered output have equal width.
      rendered.map(_.length).distinct.size

    . assert(_ == 1)
