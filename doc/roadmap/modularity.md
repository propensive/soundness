# Module Boundaries

Each of the 148 libraries is meant to have one purpose that can be named. A user who needs JSON
should get JSON, and not a test framework or a PDF reader by way of some forgotten dependency.
Sharp boundaries keep applications small, keep builds fast, and keep each library small enough
to hold in mind.

Libraries grow, and code collects where it was first needed. The dependency graph shows it: a
long chain of libraries that must compile one after another, and the same algorithm written in
several places because the one existing copy lived somewhere awkward to depend on.

The work in this theme changes no behavior. Code is moved, split and joined, and the libraries
do exactly what they did before.

## Where it stands

Two audits of the whole build have been made, and most of what they found has been acted on.
Dependencies that nothing used are gone. Where a library depended on another for the sake of one
contextual instance, that instance now lives in a small integration module. Codecs and formats
that were bundled together are separate, so using one no longer compiles the rest. The longest
chain in the build is shorter, and checksums have a single home.

## What comes next

The foundational libraries shed their last unneeded dependencies (`mod-10`). Fewer libraries
then sit beneath the text library, which nearly everything uses. Libraries that still serve two
purposes are split (`mod-3`).

Each algorithm gets one implementation (`mod-5`). Huffman coding is written nine times, and the
variable-length integer about as often. Each copy is a place where a fix made to one of the
others is missing.

Six libraries generate fast codecs at compiletime, and each has its own copy of the machinery
that does it. They move to a shared kernel (`mod-6`), with the benchmarks as the proof that
nothing is lost.

Larger unifications have been proposed, such as a single engine for every format and a shared
tree for documents. None is scheduled. Each is considered on its merits before any work begins
(`mod-7`).
