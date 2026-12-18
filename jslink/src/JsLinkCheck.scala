package jslink

import scala.scalajs.js

import soundness.*

import codepages.utf8Codepage

// A Scala.js entry point that exercises a representative slice of the JS-capable
// modules, so `jslink.fastLinkJS` forces their code reachable and the linker
// reports any reachable reference to a `java.*`/`javax.*` class Scala.js lacks —
// the runtime (link-level) counterpart to the static reference audit.
// The TypeScript definitions reused from xenophile's test resources; the `Interface` given points
// the `Foreign` navigation at them so `play.ping()` type-checks against the `ping(): string` member.
// Declared with the hellenism-free string-literal overload, so hellenism need not join the link.
type TsDefs = Interface in Typescript at "/xenophile/definitions.ts"
given tsDefs: TsDefs = Interface[Typescript]("/xenophile/definitions.ts")

object Main:
  case class Point(x: Int, y: Int)

  def main(args: Array[String]): Unit =
    val out = java.lang.System.out.nn

    // The program is run as well as linked (`jslink.run`), and a result which is not the one
    // expected stops it.
    def check(name: String, passed: Boolean): Unit =
      if !passed then throw new java.lang.AssertionError(name)

    // The global which the navigations below reach, as a page's script would have defined it.
    js.Dynamic.global.globalThis.updateDynamic("Play"):
      js.Dynamic.literal
        ( ping   = ((() => "pong"): js.Function0[String]),
          tags   = js.Array("tragedy", "revenge"),
          counts = js.Array(5, 20) )

    // xenophile (JS materializer): `Foreign["Play", Typescript].ping().call[Text]()` expands to a
    // real Scala.js dynamic call — `js.Dynamic.global.selectDynamic("Foo").applyDynamic("ping")()` —
    // decoded through the `Text` boundary codec. Linking it proves the emitted interop is valid.
    // The chain must be inline (not bound to a `val`), exactly like the `Wasm` `call`.
    out.println(Foreign["Play", Typescript].ping().call[Text]().s)

    // A foreign array (#2846): its length, an element by an index which is not a constant and
    // by an ordinal, and the whole of it as a `List` and as a `Sequence`. The index is written
    // as `apply`, since `tags(position)` on the selection itself would be a call of `tags`.
    val position: Int = args.length + 1
    check("a length", Foreign["Play", Typescript].tags.length.call[Int]() == 2)
    check("an index", Foreign["Play", Typescript].tags.apply(position).call[Text]() == t"revenge")
    check("an ordinal", Foreign["Play", Typescript].tags.apply(Prim).call[Text]() == t"tragedy")

    check
      ( "a list",
        Foreign["Play", Typescript].tags.call[List[Text]]() == List(t"tragedy", t"revenge") )

    check
      ( "a sequence",
        Foreign["Play", Typescript].counts.call[Sequence[Int]]().to[List] == List(5, 20) )

    // gossamer (Text) + kaleidoscope (regex, via interpolation/text ops)
    out.println(t"hello, ${args.length} args".s)

    // jacinta (JSON parse) + wisteria (derived decoder into a case class)
    val point: Point = unsafely(t"""{ "x": 1, "y": 2 }""".read[Json].as[Point])
    out.println(scala.Universal.toString(point.x))

    // ypsiloid (YAML parse — exercises the pooled-parser path)
    val yaml = unsafely(t"x: 1\ny: 2\n".read[Yaml])
    out.println(scala.Universal.toString(yaml))

    // hypotenuse (numeric / bit types)
    val n: U64 = 42
    out.println(scala.Universal.toString(n))

    // spectacular (Show)
    out.println(43.show.s)

    // aviation (calendar arithmetic — the SAM-fixed givens)
    out.println(scala.Universal.toString(calendars.gregorianCalendar.daysInYear(Year(2000))))

    // praxinoscope (#2848): a pattern which names a Unicode script and a general category, so
    // that the classes are resolved without `Character.UnicodeScript`, which Scala.js lacks.
    out.println(scala.Universal.toString(unsafely(Motif.parse(t"\\p{Greek}+\\p{Lu}")).pattern.s))

    // stratiform (#2848): reading a TEL document reaches `Motif` to check a schema's patterns.
    out.println(scala.Universal.toString(unsafely(t"play Hamlet\n".read[Tel])))

    // aviation's clock (#2849): reading the time initializes the companions of `Instant` and,
    // through the `soundness` exports, of `Timezone`, none of which may ask the JDK for anything.
    locally:
      import chronometries.unixChronometry
      out.println(scala.Universal.toString(now().long))

    // parasite (the eager single-threaded JavaScript threading model, #1450): forking, gathering
    // and awaiting must link without reaching any JVM threading primitive.
    locally:
      import threads.javascriptThreads
      import probates.cancelProbate
      val gathered = unsafely(supervise(List(async(6), async(7)).sequence.await()))
      out.println(scala.Universal.toString(gathered))
