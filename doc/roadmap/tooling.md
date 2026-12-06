# The Toolchain

Soundness code should be written, built, tested, explored and debugged with tools that share its
philosophy. A tool designed for another era works against it: configuration in a format that
cannot be checked, errors as unstructured text, results that vanish when the terminal closes. The
end state is a developer, or an agent, who never has to leave the ecosystem.

The tools are separate projects, each written with Soundness. They share one framework,
Pyrocosm, which gives every tool the same commands, the same way of installing itself, the same
configuration files, written in TEL, and one model of an interface that appears in a terminal
or in a browser.

## Where it stands

```tabular
column  Tool
column  Purpose
column  Today
row  Flare  linting  checks style and project rules as a command and inside the compiler; counts unsafe constructs and records the count with each commit
row  Fume  testing and benchmarks  runs every Soundness test; selects tests by name; measures coverage; shows a live dashboard in the browser; runs on remote machines
row  Flame  the REPL  highlights code as it is typed, explains a failed search for a contextual value, and runs in the terminal or the browser
row  Fuel  documentation  compiles tutorials and API pages, serves them, and records presentations
row  Xek  packaging  turns an application into one executable for any platform, from any platform, with signed upgrades
row  Fury  building  checks a build definition and joins machines into a group that shares work
row  Fever  compiling  runs single-file scripts
```

Three more are libraries in Soundness itself: a language server for editors, a debugger, and a
server for the Model Context Protocol, through which agents use tools. The debugger sets
breakpoints, steps, and shows each value as its Soundness type, and not as the Java object that
represents it.

## What comes next

Fury is the largest piece (`tool-4`). Its design is a graph of steps whose results are stored by
their content and shared between machines, so that nothing is built twice anywhere. It cannot
yet build. Its test is Soundness itself, which is as demanding a Scala build as it will meet: it
must produce the same result, byte for byte, as the build used today. Fury compiles Scala
through Fever, which must first compile whole projects and serve editors (`tool-13`).

The tools keep pace with the libraries. Each is built against every release of Soundness before
that release is announced (`tool-1`), so the REPL and the test runner are never a version
behind.

Fume gains a watch mode that reruns tests as sources change (`tool-14`). It already measures
coverage and runs benchmarks. Both are to be recorded for every commit, stored with the
repository, so that the difference between any two commits is one command away and a regression
is seen when it lands (`tool-11`, `tool-12`). The stored record of a run matches what the live
dashboard showed (`tool-8`).

Fuel takes over the checking of examples (`tool-15`). Every example in the documentation is
compiled and run as the documentation is built, and one that no longer works stops the build.
Fuel already searches a compiled API by name, by kind and by the types of parameters and results.
That search is to cover every published release, on the website (`tool-7`).

The language server passes a scripted editing session in a real project: open a file, see its
errors, complete a name, go to a definition (`tool-3`). The server for agents answers from the
platform's own knowledge, so an agent can look up an error code, a tutorial or an item on this
roadmap without a copy of the repository (`tool-5`).

One question about testing is to be settled (`tool-6`). The test library explores a property
along declared axes and does not generate random data and shrink the failures. Either that
design is argued for in a page of its own, or generation with shrinking is added.

Last, TEL is the only configuration format any tool accepts (`tool-9`). The tools Soundness uses
already read nothing else.
