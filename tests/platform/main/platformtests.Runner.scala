package platformtests

import anticipation.*
import gossamer.*
import probably.*
import rudiments.*
import turbulence.*

// A `Suite` has no `main`: on the JVM, fume finds each suite by its name and runs it. Off the
// JVM nothing can be found by its name, so the suites which are linked into a program are run
// by this, which is the same for every platform. What differs between platforms is where a
// program's arguments come from and how its status is given back, and each has an entry point
// of its own for that (`tests/platform/<platform>`).
//
// The arguments are those of `fume run`'s selection, after one of
//
//   --suites              which names each suite linked into the program, one to a line
//   --suite <name>        which runs that suite alone
//   --frames <name>       which runs that suite alone for a host such as fume
//
// and with none of them, every suite is run. The status is the worst of the suites': 0 where
// every test passed, 1 where one failed, and 2 where a suite threw or was not found.
//
// With `--frames` the suite's events are not printed: each is written to standard output as
// `probably.Streamer` frames it, the schema's fingerprint first, exactly as
// `probably.Standalone` writes them from a JVM, so that a host reads a run here as it reads
// one there, test by test as it happens. Standard output is then the frames' alone. How a
// platform writes bytes to it, and keeps what a test prints away from it, is its entry
// point's to say: `frames` is asked for the writer once, and only for this.
object Runner:
  private def name(suite: Suite[?]): Text =
    val name: Text = runtimeClass(suite).getName.nn.tt
    if name.ends(t"$$") then name.skip(1, Rtl) else name

  def apply(arguments: List[Text], suites: List[Suite[?]], frames: () => (Data => Unit)): Int =
    import stdios.javaLangSystemStdio, termcapDefinitions.basicTermcap

    arguments match
      case t"--suites" :: Nil =>
        suites.each { suite => Out.println(name(suite)) }
        0

      case t"--suite" :: chosen :: terms =>
        suites.filter(name(_) == chosen) match
          case suite :: _ => Suite.run(terms.join(t"\n"), suite)
          case _ =>
            Out.println(t"no suite named $chosen is linked into this program")
            2

      case t"--frames" :: chosen :: terms =>
        suites.filter(name(_) == chosen) match
          case suite :: _ => Streamer.stream(suite, terms.join(t"\n"), frames())
          case _          => 2

      case terms =>
        Suite.run(terms.join(t"\n"), suites*)
