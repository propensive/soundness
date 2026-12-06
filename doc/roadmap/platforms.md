# Platform Parity

Software runs on the JVM, in browsers, as native executables, inside WebAssembly runtimes and on
Android devices. A platform that includes the batteries has to include them in all of those
places. Not every library can run everywhere, since a browser has no filesystem. But every
absence should be inherent to the platform, stated, and checked, and building for any target
should be no harder than building for the JVM.

## Where it stands

A table records, for each of the 148 libraries, which platforms it builds for and the reason for
each exclusion. The build regenerates the table and fails if it has changed, so support for a
platform cannot be lost unnoticed.

```tabular
column  Target
column  Today
row  JVM  every library
row  JavaScript  105 libraries
row  Native  115 libraries
row  WebAssembly  seven backends on the component model: the environment, clocks, randomness, standard streams, files, HTTP and TCP sockets
row  Android  applications are compiled, packaged and signed without the Android SDK, but not yet as part of every build
```

Cryptography no longer depends on the platform: a pure implementation of the common ciphers,
signatures and key exchanges serves JavaScript and native code. The reader for compiled Scala
interfaces works without the compiler on every platform.

## What comes next

Android joins the ordinary build, and every release produces a signed application (`plat-2`).
Two gaps close with it. Keystores are read, and Android packages signed, with the platform's own
cryptography and without the JDK (`plat-9`). PDF support, today tied to the JVM by
memory-mapped files and one cipher mode, moves to JavaScript and native (`plat-8`).

JavaScript and native then grow to include every library whose exclusion is not inherent
(`plat-3`), and the tool that reads compiled Scala interfaces drops its last dependency on the
compiler (`plat-7`).

The browser becomes a full application target (`plat-6`). Web APIs are reached through typed
interfaces generated from their standard definitions, and the proof is this website's own
front-end, written with Soundness and compiled to JavaScript.

WebAssembly grows as its standards allow (`plat-4`). Full HTTP and UDP wait on the standard
interfaces, which is the one dependency of this roadmap outside the ecosystem. The theme ends
when the reason for every exclusion in the table is one the platform itself imposes, and the
build checks that (`plat-5`).
