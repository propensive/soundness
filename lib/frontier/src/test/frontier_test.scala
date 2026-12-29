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
package frontier

import soundness.{every as _, *}
import gigantism.every

object Tests extends Suite("givens", m"Frontier Tests"):
  trait Plug

  object NoPlugs:
    def explicit: Int = every[Plug].values.length
    def viaSummon: Int = summon[Every[Plug]].values.length

  object OnePlug:
    given p1: Plug = new Plug {}

    def explicit: Int = every[Plug].values.length
    def viaSummon: Int = summon[Every[Plug]].values.length

  object TwoPlugs:
    given p1: Plug = new Plug {}
    given p2: Plug = new Plug {}

    def explicit: Int = every[Plug].values.length
    def viaSummon: Int = summon[Every[Plug]].values.length

  // Givens for the index of the classpath to find: three which can be imported, of which one
  // is for any type, and one which cannot.
  object Indexed:
    trait Rank extends Typeclass:
      def rank(value: Self): Int

    given intRank: Int is Rank = value => value
    given textRank: Text is Rank = text => text.length
    given anyRank: [value] => value is Rank = value => 0
    private[frontier] given longRank: Long is Rank = value => 1

  // A pair of givens told apart by a `NotGiven` guard, resolved at the test's
  // own compilation under the umbrella's catch-all (`import soundness.*` above).
  object Guarded:
    trait Policy

    trait Choice:
      def name: Text

    object Choice:
      given withPolicy: (Policy) => Choice = new Choice { def name = t"with" }

      given withoutPolicy: Choice prohibits Policy = new Choice { def name = t"without" }

    object WithPolicy:
      given policy: Policy = new Policy {}
      val chosen: Choice = summon[Choice]

    object WithoutPolicy:
      val chosen: Choice = summon[Choice]

  // An inline body whose `join` must resolve, at the test's own compilation
  // under the umbrella's catch-all, to the companion instance with `result`
  // inferred as `Text` (#2422).
  object Inlined:
    inline def joined(xs: List[Text]): Text = xs.join(t", ")

  def run(): Unit =
    suite(m"Rendering a diagnostic"):
      def found(name: Text): Diagnostic = Diagnostic.Found(name, Unset, Nil)

      test(m"a diagnostic longer than the limit ends with a count of the rest"):
        val leaves = List.tabulate(150)(index => found(t"Leaf$index"))
        val text = Diagnostic.render(Diagnostic.Resolving(t"Root", Unset, leaves)).s
        (text.split("✓").nn.length - 1, text.contains("… 50 more"))
      . assert(_ == (100, true))

      test(m"a diagnostic within the limit has no count of the rest"):
        val leaves = List.tabulate(100)(index => found(t"Leaf$index"))
        Diagnostic.render(Diagnostic.Resolving(t"Root", Unset, leaves)).s.contains("more")
      . assert(_ == false)

      test(m"a repeated subtree is written once, then as above"):
        val shared = Diagnostic.Requires(t"Shared", Unset, List(found(t"Inner")))
        val first = Diagnostic.Candidate(t"First", Unset, List(shared))
        val second = Diagnostic.Candidate(t"Second", Unset, List(shared))
        val text = Diagnostic.render(Diagnostic.Resolving(t"Root", Unset, List(first, second))).s
        (text.split("Inner").nn.length - 1, text.split("as above").nn.length - 1)
      . assert(_ == (1, 1))

      def unstyled(text: Text): Text = text.s.replaceAll("\u001B\\[[;\\d]*m", "").nn.tt

      val quarrel: Diagnostic =
        val shared = Diagnostic.Requires(t"Shared", Unset, List(found(t"Inner")))
        val first = Diagnostic.Candidate(t"first", Unset, List(shared))
        val second = Diagnostic.Candidate(t"second", t"a remark", List(shared))
        val absent = Diagnostic.Prohibits(t"Absent", t"absent", Nil)
        Diagnostic.Resolving(t"Root", Unset, List(first, second, absent))

      test(m"the markup, stripped of its markers, is the terminal's text without its colours"):
        delicious.Markup.plain(Diagnostic.markup(quarrel))
      . assert(_ == unstyled(Diagnostic.render(quarrel)))

      test(m"markup stripped is the terminal's text when the tree is cut short"):
        val leaves = List.tabulate(150)(index => found(t"Leaf$index"))
        val tree = Diagnostic.Resolving(t"Root", Unset, leaves)
        delicious.Markup.plain(Diagnostic.markup(tree)) == unstyled(Diagnostic.render(tree))
      . assert(_ == true)

      test(m"markup stripped is the terminal's text when the root has no children"):
        val tree = Diagnostic.Resolving(t"Root", Unset, Nil)
        (delicious.Markup.plain(Diagnostic.markup(tree)), unstyled(Diagnostic.render(tree)))
      . assert { (markup, text) => markup == text }

      test(m"the markup parses to the tree, with a repeated subtree marked as one"):
        def outline(node: delicious.Markup.Node): Text =
          val remark = node.note.lay(t"") { note => t"($note)" }
          val repeat = if node.repeated then t"*" else t""
          val inner = if node.nodes.nil then t"" else node.nodes.map(outline).join(t"[", t" ", t"]")
          t"${node.role.word}:${node.name}$remark$repeat$inner"

        delicious.SemanticMessage.parse(Diagnostic.markup(quarrel)).trees.bind(_.nodes).map(outline)
      . assert(_ == List(t"resolving:Root[candidate:first[requires:Shared[found:Inner]] candidate:second(a remark)[requires:Shared*] prohibits:Absent(absent)]"))

      test(m"markup of a tree cut short says how much was left out"):
        val leaves = List.tabulate(150)(index => found(t"Leaf$index"))
        val markup = Diagnostic.markup(Diagnostic.Resolving(t"Root", Unset, leaves))
        delicious.SemanticMessage.parse(markup).trees.map: tree =>
          (tree.omitted, tree.nodes.bind(_.nodes).fuse(0)(state + 1))
      . assert(_ == List((50, 100)))

    test(m"every[X] returns empty Every when no givens in scope"):
      NoPlugs.explicit
    . assert(_ == 0)

    test(m"summon[Every[X]] returns empty Every when no givens in scope"):
      NoPlugs.viaSummon
    . assert(_ == 0)

    test(m"every[X] with one given in scope returns 1"):
      OnePlug.explicit
    . assert(_ == 1)

    test(m"summon[Every[X]] with one given in scope returns 1"):
      OnePlug.viaSummon
    . assert(_ == 1)

    test(m"every[X] collects two ambiguous givens in scope"):
      TwoPlugs.explicit
    . assert(_ == 2)

    test(m"summon[Every[X]] collects two ambiguous givens in scope"):
      TwoPlugs.viaSummon
    . assert(_ == 2)

    test(m"every[X] compiles cleanly with givens in scope"):
      demilitarize:
        trait Widget
        given w1: Widget = new Widget {}
        given w2: Widget = new Widget {}
        val all: Every[Widget] = every[Widget]
      . map(_.message)
    . assert(_ == Nil)

    test(m"summon[Every[X]] compiles cleanly with givens in scope"):
      demilitarize:
        trait Widget
        given w1: Widget = new Widget {}
        given w2: Widget = new Widget {}
        val all: Every[Widget] = summon[Every[Widget]]
      . map(_.message)
    . assert(_ == Nil)

    test(m"every[X] compiles cleanly when no givens are in scope"):
      demilitarize:
        trait Widget
        val all: Every[Widget] = every[Widget]
      . map(_.message)
    . assert(_ == Nil)

    test(m"catch-all is in scope via plain import soundness.* without a given selector"):
      demilitarize:
        import soundness.*
        trait Absent
        summon[Absent]
      . map(_.message)
    . assert(_.exists(_.contains("contextual value not found")))

    test(m"another diagnostic given's account is reported in place of the tree"):
      demilitarize:
        import soundness.*
        case class Scene(heading: Text, number: Int)
        Scene(t"A heath", 1).lens(_.setting = t"A desert place")
      . map(_.message)
    . assert(_ == List(t"Scene has no field setting; its fields are heading, number"))

    test(m"a mismatched lens assignment is reported in the lens's words"):
      demilitarize:
        import soundness.*
        case class Scene(heading: Text, number: Int)
        Scene(t"A heath", 1).lens(_.number = t"one")
      . map(_.message)
    . assert(_ == List(t"a value of type Text was assigned where a value of type Int is wanted"))

    test(m"a lens with no permission for dynamic access names the import"):
      demilitarize:
        import soundness.*
        import strategies.throwUnsafely
        val json: Json = 1.in[Json]
        json.lens(_.number = 2)
      . map(_.message)
    . assert(_.exists(_.contains("import dynamicAccess.dynamicJson")))

    test(m"explainMissingContext lists classpath givens for missing implicit"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[rudiments.DecimalConverter]
      . map(_.message)
    . assert(_.exists(_.contains("decimalConverters.javaDecimalConverter")))

    // The classpath's givens are found in its TASTy, whatever their types: one need be of no
    // marked type to be proposed, and one which cannot be imported is not proposed.

    test(m"a given whose type is no typeclass is proposed from the classpath"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[murmuration.SortAlgorithm]
      . map(_.message)
    . assert(_.exists(_.contains("sortingAlgorithms.timsort")))

    test(m"a private given on the classpath is not proposed"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[gossamer.Decimalizer]
      . map(_.message)
    . assert: messages =>
        messages.exists(_.contains("fourDecimalPlaces")) && !messages.exists(_.contains("geodesy"))

    test(m"explainMissingContext shows type-parameter bindings for polymorphic givens"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[Char is symbolism.Concatenable]
      . map(_.message)
    . assert(_.exists(_.contains("textual = Char")))

    // Diagnostic-behavior tests: the catch-all is marked `@internal.explanation`,
    // so the compiler expands it for a search which has failed, and its abort
    // becomes the failure message. In a using-clause chain the tree is rooted
    // at the type asked for — with `summon[Alpha]` ← `mkAlpha(using Beta)` ←
    // `Beta?`, the user sees the tree rooted at Alpha, down to the missing Beta.

    test(m"explainMissingContext fires for a missing using-clause implicit"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait A
        trait B
        given mkA(using B): A = new A {}
        summon[A]
      . map(_.message)
    . assert(_.exists(_.contains("contextual value not found")))

    test(m"explainMissingContext fires across a two-deep using-chain"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait A
        trait B
        trait C
        given mkA(using B): A = new A {}
        given mkB(using C): B = new B {}
        summon[A]
      . map(_.message)
    . assert(_.exists(_.contains("contextual value not found")))

    // The catch-all is expanded once for a search, not again beneath its own search for each
    // candidate's requirements (#2629): the chain is still followed to its end, by the one
    // expansion, and where the compiler's own search reaches a requirement first, the tree is
    // still rooted there.

    test(m"a chain through three companions is followed to what is missing"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Absent
        trait Third
        object Third:
          given link: Absent => Third = new Third {}
        trait Second
        object Second:
          given link: Third => Second = new Second {}
        trait First
        object First:
          given link: Second => First = new First {}
        summon[First]
      . map(_.message)
    . assert: messages =>
        messages.exists: message =>
          message.contains("resolving") && message.contains("First") && message.contains("Second")
          && message.contains("Third") && message.contains("requires")
          && message.contains("contextual value not found: Absent")

    test(m"a chain through local givens and a companion is followed to what is missing"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Absent
        trait Third
        object Third:
          given link: Absent => Third = new Third {}
        trait Second
        trait First
        given second: Third => Second = new Second {}
        given first: Second => First = new First {}
        summon[First]
      . map(_.message)
    . assert: messages =>
        messages.exists: message =>
          message.contains("second") && message.contains("Third")
          && message.contains("contextual value not found: Absent")

    test(m"another diagnostic given's account of a requirement is reported"):
      demilitarize:
        import soundness.*
        case class Scene(heading: Text, number: Int)
        trait Almanac
        object Almanac:
          given staged: ("setting" is Optic from Scene) => Almanac = new Almanac {}
        summon[Almanac]
      . map(_.message)
    . assert: messages =>
        messages.exists(_.contains("Scene has no field setting"))
        && !messages.exists(_.contains("resolving"))

    test(m"a chain through companions which resolves compiles with the catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Third
        object Third:
          given leaf: Third = new Third {}
        trait Second
        object Second:
          given link: Third => Second = new Second {}
        trait First
        object First:
          given link: Second => First = new First {}
        summon[First]
        summon[First]
      . map(_.message)
    . assert(!_.exists(_.contains("contextual value")))

    test(m"explainMissingContext shows classpath alternatives at deepest in chain"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Holder
        given mkHolder(using rudiments.DecimalConverter): Holder = new Holder {}
        summon[Holder]
      . map(_.message)
    . assert: msgs =>
        msgs.exists: m =>
          m.contains("resolving") && m.contains("DecimalConverter")
          && m.contains("decimalConverters.javaDecimalConverter")

    // Types the umbrella exports are written as code under `import soundness.*` writes them,
    // however the type which is missing happens to name them (#2596).

    test(m"a second forwarder to an exported type is written by its leaf"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Quarto[value]
        trait Folio
        given folio(using Quarto[anticipation.Text]): Folio = new Folio {}
        summon[Folio]
      . map(_.message)
    . assert: messages =>
        messages.exists(_.contains("Quarto[Text]"))
        && !messages.exists(_.contains("anticipation.Text"))

    test(m"a type nested in an exported object is written through the object"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Quarto[value]
        trait Folio
        given folio(using Quarto[zephyrine.Parse.Error]): Folio = new Folio {}
        summon[Folio]
      . map(_.message)
    . assert: messages =>
        messages.exists(_.contains("Quarto[Parse.Error]"))
        && !messages.exists(_.contains("zephyrine."))

    // Regression tests for the old deferred-fail scheme, which made failing
    // searches spuriously succeed: with the catch-all in scope, constructs
    // that depend on ordinary search *failure* must still compile.

    test(m"explainMissingContext does not defeat NotGiven"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Absent
        summon[scala.util.NotGiven[Absent]]
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    // `NotGiven[X]` is resolved by inverting each candidate's result, so a
    // catch-all that *failed* for `NotGiven[X]` would be inverted into a success
    // regardless of whether `X` exists (#2123). The negative side above passes
    // either way; these check the positive side and that a guarded pair of
    // givens is still told apart.

    test(m"explainMissingContext does not make NotGiven hold for a present type"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[scala.util.NotGiven[scala.math.Ordering[Int]]]
      . filter(_.error).map(_.message)
    . assert(_ != Nil)

    // A type which is not found is reported as that alone: the catch-all has nothing to
    // explain, and Proscala 1.6.0 stopped on an assertion when it was asked to.
    test(m"a search for a type which is not found reports only that"):
      demilitarize:
        import frontier.context.explainMissingContext
        summon[scala.util.NotGiven[Unknown[Int]]]
      . filter(_.error).map(_.message)
    . assert: messages =>
        messages != Nil && messages.all(_.contains("Not found"))

    test(m"NotGiven of a present instance fails under import soundness.*"):
      demilitarize:
        import soundness.*
        summon[scala.util.NotGiven[scala.math.Ordering[Int]]]
      . filter(_.error).map(_.message)
    . assert(_ != Nil)

    test(m"NotGiven of a present local given fails with the catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Present
        given Present = new Present {}
        summon[scala.util.NotGiven[Present]]
      . filter(_.error).map(_.message)
    . assert(_ != Nil)

    test(m"a NotGiven guard tells two givens apart with the catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Policy
        trait Choice:
          def name: Text
        given policy: Policy = new Policy {}
        given withPolicy: (Policy) => Choice = new Choice { def name = t"with" }
        given withoutPolicy: scala.util.NotGiven[Policy] => Choice =
          new Choice { def name = t"without" }
        val chosen: Choice = summon[Choice]
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a NotGiven guard picks the guarded given when its subject is present"):
      Guarded.WithPolicy.chosen.name
    . assert(_ == t"with")

    test(m"a NotGiven guard picks the unguarded given when its subject is absent"):
      Guarded.WithoutPolicy.chosen.name
    . assert(_ == t"without")

    // A `NotGiven[X]` requirement is unwrapped in the tree: `⊘ prohibits X`,
    // with the `X` that violates it beneath, labelled with the given that
    // supplied it. A `prohibits` given is a context function, so its failure
    // is `name.apply(…)`, and the candidate must still be named after the given.

    test(m"a guard spelt with prohibits is selected when its subject is absent"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Policy
        trait Choice
        given withoutPolicy: Choice prohibits Policy = new Choice {}
        summon[Choice]
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a violated prohibits guard is unwrapped to the given that was found"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Policy
        trait Choice
        given policy: Policy = new Policy {}
        given withoutPolicy: Choice prohibits Policy = new Choice {}
        summon[Choice]
      . filter(_.error).map(_.message)
    . assert: msgs =>
        msgs.exists: m =>
          m.contains("candidate") && m.contains("withoutPolicy") && m.contains("prohibits")
          && m.contains("found") && m.contains("policy") && !m.contains("NotGiven")

    test(m"a violated NotGiven guard is unwrapped to the given that was found"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Policy
        trait Choice
        given policy: Policy = new Policy {}
        given only: scala.util.NotGiven[Policy] => Choice = new Choice {}
        summon[Choice]
      . filter(_.error).map(_.message)
    . assert: msgs =>
        msgs.exists: m =>
          m.contains("candidate") && m.contains("only") && m.contains("prohibits")
          && m.contains("found") && m.contains("policy") && !m.contains("NotGiven")

    test(m"explainMissingContext does not defeat default using arguments"):
      demilitarize:
        import frontier.context.explainMissingContext
        class Cfg
        def withDefault(using cfg: Cfg = new Cfg): Cfg = cfg
        withDefault
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"explainMissingContext does not defeat summonFrom fallback"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Absent
        inline def choose: Int =
          scala.compiletime.summonFrom:
            case _: Absent => 1
            case _         => 2
        val n: Int = choose
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    // The catch-all must never *succeed* as a candidate: the inliner instantiates
    // the open type variables of a tentative search (to `Any`) before the macro
    // runs, and a successful candidate would commit them. Frontier aborts even
    // when the search resolves without it, leaving inference of e.g. `join`'s
    // `element` to the compiler (#1942).

    test(m"a bare join over mapped elements compiles under import soundness.*"):
      demilitarize:
        import soundness.*
        val y = List(t"a", t"b").map(_.upper).join
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    // Inside an inline method's body no inline call is expanded, so the catch-all
    // cannot run its macro while it is tried; it must then fail as a candidate
    // instead of being accepted unexpanded ahead of the companion's instance,
    // which would both shadow that instance and leave the call's type variables
    // unconstrained until the enclosing method is inlined (#2422).

    test(m"a join inside an inline def resolves its companion given"):
      demilitarize:
        import soundness.*
        inline def joined(xs: List[Text]): Text = xs.join(t", ")
        val y: Text = joined(List(t"a", t"b"))
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a join inside an inline def's lambda resolves its companion given"):
      demilitarize:
        import soundness.*
        inline def render(xs: List[Text]): Text => Text = prefix => prefix+xs.join(t", ")
        val y: Text = render(List(t"a", t"b"))(t"> ")
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a join inside an inline def infers its result from the companion given"):
      Inlined.joined(List(t"a", t"b"))
    . assert(_ == t"a, b")

    test(m"a bare join compiles with the frontier.context catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        val y = List(t"a", t"b").map(_.upper).join
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"join with a separator compiles with the catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        val y = List(t"a", t"b").join(t", ")
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a stdlib List joins with the catch-all in scope"):
      demilitarize:
        import frontier.context.explainMissingContext
        val y = scala.collection.immutable.List(t"a", t"b").map(_.upper).join
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"the catch-all does not change join's inferred type"):
      demilitarize:
        import frontier.context.explainMissingContext
        val y = List(t"a", t"b").join
        val z: Text = y
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    test(m"a later using clause still pins a type parameter left open earlier"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Pin[self] { type Operand }
        type PinBy[self, element] = Pin[self] { type Operand = element }
        object Pin:
          given any: [self, element] => PinBy[self, element] =
            new Pin[self] { type Operand = element }
        trait Only[t]
        object Only:
          given int: Only[Int] = new Only[Int] {}
        extension [self, element, wide >: element](value: self)
          (using pin: PinBy[self, element])
          (using only: Only[wide])
          def pinned: wide = ???
        val n = 1.pinned
        val m: Int = n
      . filter(_.error).map(_.message)
    . assert(_ == Nil)

    // `read` now resolves an ordinary `Readable` instance, so a missing
    // decoder is an ordinary failed implicit search that Frontier explains —
    // listing the `Readable` pipelines and what each still requires.
    test(m"explainMissingContext advises on a missing read instance"):
      demilitarize:
        import frontier.context.explainMissingContext
        import turbulence.*
        trait Widget
        t"data".read[Widget]
      . map(_.message)
    . assert: msgs =>
        msgs.exists: m =>
          m.contains("resolving") && m.contains("Readable")
          && m.contains("candidate") && m.contains("Aggregable")

    // A given may take its context in more than one clause. What a later clause requires is
    // a requirement of the candidate too, and where it is all the closest candidate lacks, the
    // headline names it.
    test(m"what a candidate's later context clause lacks is listed, and named in the headline"):
      demilitarize:
        import frontier.context.explainMissingContext
        trait Opening
        trait Closing
        trait Wanted
        given opening: Opening = new Opening {}
        given wanted: (opening: Opening) => (closing: Closing) => Wanted = new Wanted {}
        summon[Wanted]
      . map(_.message)
    . assert: msgs =>
        msgs.exists: m =>
          m.contains("contextual value not found: ") && m.linesIterator.next().contains("Closing")
          && !m.linesIterator.next().contains("Opening") && m.contains("Opening")


    // A type may say why it is not there with a `Solvable` instance, which is read only here,
    // as a failed search is explained: its text leads, where what was sought has one, or
    // where what its closest candidate lacks has.
    suite(m"A type's own account of how its absence is solved"):
      test(m"the size of a list says what it costs, and which import accepts that"):
        demilitarize:
          import frontier.context.explainMissingContext
          val cast: List[Text] = List(t"Lear", t"Kent")
          cast.size
        . map(_.message)
      . assert: messages =>
          messages.exists: message =>
            message.contains("walking all of them") &&
              message.contains("import dysasymptotics.linearSize") &&
              message.contains("requires") && message.contains("Dysasymptotic.LinearSize")

      test(m"appending to a list says what it costs"):
        demilitarize:
          import frontier.context.explainMissingContext
          val cast: List[Text] = List(t"Lear", t"Kent")
          cast :+ t"Fool"
        . map(_.message)
      . assert(_.exists(_.contains("import dysasymptotics.linearEdit")))

      test(m"a list whose cost is accepted still compiles"):
        demilitarize:
          import frontier.context.explainMissingContext
          import dysasymptotics.linearSize
          val cast: List[Text] = List(t"Lear", t"Kent")
          cast.size
        . filter(_.error).map(_.message)
      . assert(_ == Nil)

      test(m"positional access to a list says what it costs"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[Dysasymptotic.LinearAccess]
        . map(_.message)
      . assert(_.exists(_.contains("import dysasymptotics.linearAccess")))

      test(m"the size of a chain says that it may not end"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[Dysasymptotic.UnboundedSize]
        . map(_.message)
      . assert(_.exists(_.contains("import dysasymptotics.unboundedSize")))

      test(m"a scan of a whole structure says what it costs"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[Dysasymptotic.LinearScan]
        . map(_.message)
      . assert(_.exists(_.contains("import dysasymptotics.linearScan")))

      test(m"a value which cannot be shown is named"):
        demilitarize:
          import frontier.context.explainMissingContext
          case class Purse(pence: Int)
          Purse(1099).show
        . map(_.message)
      . assert(_.exists(_.contains("a value of Purse is not Showable")))

      test(m"the width of a character asks for a text metric"):
        demilitarize:
          import frontier.context.explainMissingContext
          '身'.metrics
        . map(_.message)
      . assert(_.exists(_.contains("import one from `textMetrics`")))

      test(m"assuming an optional value says what it may throw"):
        demilitarize:
          import frontier.context.explainMissingContext
          val name: Optional[Text] = Unset
          name.assume
        . map(_.message)
      . assert: messages =>
          messages.exists: message =>
            message.contains("throws an Optional.Error") &&
              message.contains("import strategies.throwUnsafely")

      test(m"presuming a value with no default names its type"):
        demilitarize:
          import frontier.context.explainMissingContext
          case class Volume(level: Int)
          val setting: Optional[Volume] = Unset
          setting.presume
        . map(_.message)
      . assert(_.exists(_.contains("there is no default value of Volume to presume")))

      test(m"a task outside a supervisor says where it may be started"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[Monitor]
        . map(_.message)
      . assert(_.exists(_.contains("inside a `supervise` block")))

      test(m"use of the network says how it is allowed"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[Online]
        . map(_.message)
      . assert(_.exists(_.contains("import internetAccess.online")))

      test(m"reading the system's properties asks for their source"):
        demilitarize:
          import frontier.context.explainMissingContext
          summon[System]
        . map(_.message)
      . assert(_.exists(_.contains("import systems.javaBaseSystem")))

      test(m"an account may name the type it is about"):
        demilitarize:
          import frontier.context.explainMissingContext
          class Verse[metre]
          object Verse:
            transparent inline given solvable: [metre] => (Verse[metre] is Solvable) =
              Solvable("there is no verse in "+Solvable.name[metre])

          summon[Verse[List[Text]]]
        . map(_.message)
      . assert(_.exists(_.contains("there is no verse in List[Text]")))

      test(m"what was sought speaks before what its candidate lacks"):
        demilitarize:
          import frontier.context.explainMissingContext
          trait Prologue
          object Prologue:
            transparent inline given solvable: (Prologue is Solvable) = Solvable("no prologue")

          trait Play
          object Play:
            transparent inline given solvable: (Play is Solvable) = Solvable("no play")
            given staged: (prologue: Prologue) => Play = new Play {}

          summon[Play]
        . map(_.message)
      . assert: messages =>
          messages.exists: message =>
            message.linesIterator.next().contains("no play") &&
              !message.linesIterator.next().contains("no prologue") &&
              message.contains("requires")

      test(m"each thing a candidate lacks gives its own account"):
        demilitarize:
          import frontier.context.explainMissingContext
          trait Prologue
          object Prologue:
            transparent inline given solvable: (Prologue is Solvable) = Solvable("no prologue")

          trait Epilogue
          object Epilogue:
            transparent inline given solvable: (Epilogue is Solvable) = Solvable("no epilogue")

          trait Play
          object Play:
            given staged: (prologue: Prologue, epilogue: Epilogue) => Play = new Play {}

          summon[Play]
        . map(_.message)
      . assert: messages =>
          messages.exists: message =>
            message.contains("no prologue") && message.contains("no epilogue")

      test(m"a type with no account is reported as it was"):
        demilitarize:
          import frontier.context.explainMissingContext
          trait Interval
          summon[Interval]
        . map(_.message)
      . assert(_.exists(_.contains("contextual value not found")))

      test(m"an account is no instance of the type it speaks for"):
        demilitarize:
          import frontier.context.explainMissingContext
          trait Prologue
          object Prologue:
            transparent inline given solvable: (Prologue is Solvable) = Solvable("no prologue")

          def staged(using absent: scala.util.NotGiven[Prologue]): Int = 1
          staged
        . filter(_.error).map(_.message)
      . assert(_ == Nil)

    // The classpath is the jar, or the directory, which this suite was loaded from: under a
    // host it is the assembly of the module's tests, which has the standard library in it.
    suite(m"The givens of a classpath"):
      given (Text is Abstractable across Paths to Text) = identity(_)

      val location: Text =
        val source = runtimeClass(this).getProtectionDomain.nn.getCodeSource.nn
        java.io.File(source.getLocation.nn.toURI).getPath.nn.tt

      lazy val givens: Givens = Givens(List(location))
      val rank: Text = t"frontier.Tests.Indexed.Rank"

      test(m"a typeclass's importable instances are found by its path"):
        givens(rank).map(_.name).to[Set]
      . assert(_ == Set(t"intRank", t"textRank", t"anyRank"))

      test(m"an instance for another type is left out when a type is named"):
        givens(rank, t"scala.Int").map(_.name).to[Set]
      . assert(_ == Set(t"intRank", t"anyRank"))

      test(m"a type is named where it is defined, and not by an alias of it"):
        givens(rank, t"anticipation.internal.Text").map(_.name).to[Set]
      . assert(_ == Set(t"textRank", t"anyRank"))

      test(m"an instance has the path it is imported by"):
        givens(rank, t"scala.Int").map(_.path).to[Set]
      . assert: paths =>
          paths == Set(t"frontier.Tests.Indexed.intRank", t"frontier.Tests.Indexed.anyRank")

      test(m"an instance says which type it is for, if it is for one"):
        givens(rank).map { instance => instance.name -> instance.self }.to[Set]
      . assert: selves =>
          selves == Set
                     ( t"intRank" -> t"scala.Int",
                       t"textRank" -> t"anticipation.internal.Text",
                       t"anyRank" -> Unset )

      test(m"a given at the top level of a package is imported from the package"):
        givens(t"murmuration.SortAlgorithm").map(_.path).to[Set]
      . assert(_.has(t"murmuration.sortingAlgorithms.timsort"))

      test(m"every instance is listed, each under the classes it is an instance of"):
        givens.instances.filter(_.typeclasses.has(rank)).map(_.name).to[Set]
      . assert(_ == Set(t"intRank", t"textRank", t"anyRank"))

      // A compiler of its own, with the same classpath, as a tool which drives one has.
      lazy val compiler: dotty.tools.dotc.core.Contexts.Context =
        val base = dotty.tools.dotc.core.Contexts.ContextBase()
        val context = base.initialCtx.fresh
        context.setSetting(context.settings.classpath, location.s)
        base.initialize()(using context)
        context

      test(m"a compiler's type finds the instances of its class"):
        given dotty.tools.dotc.core.Contexts.Context = compiler
        val target = dotty.tools.dotc.core.Symbols.requiredClass(rank.s).typeRef
        Givens.of(compiler).lookup(target).map(_.name).to[Set]
      . assert(_ == Set(t"intRank", t"textRank", t"anyRank"))

      test(m"an instance is found again in a compiler, as a member of its object"):
        given dotty.tools.dotc.core.Contexts.Context = compiler

        givens(rank, t"scala.Int").bind(_.references).map: reference =>
          reference.show.tt
        . to[Set]
      . assert: references =>
          references == Set
                         ( t"frontier.Tests.Indexed.intRank.type",
                           t"frontier.Tests.Indexed.anyRank.type" )
