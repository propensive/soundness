# Dependencies, drawn as arrows

A graph is written as it would be drawn on paper. `a -> b` says that `a` depends on `b`, and
a `Dag` is a list of such arrows, or of nodes each pointing at the set of its dependencies.

```scala fuel
compile
frame
  label One arrow for each edge
  highlight ->  depends on
    occurrence 1
  code
      import strategies.throwUnsafely

      val tragedy = Dag("duel" -> "play", "play" -> "ghost", "duel" -> "voyage")
frame
  label One arrow for each node
  highlight Set("play".."voyage")  everything the duel depends on
  code
      import strategies.throwUnsafely

      val tragedy = Dag
        ( "duel" -> Set("play", "voyage"),
          "play" -> Set("ghost"),
          "voyage" -> Set(),
          "ghost" -> Set() )
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(tragedy.linearized.inspect)
Out.println(tragedy.successors("duel").inspect)
```

[Building a graph](../../soundness/modules/graphs.md#building-a-graph) has the third form, which
takes a function.
