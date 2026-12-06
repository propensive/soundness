# API Coherence

Predictability is a safety property. Someone who has learned one corner of Soundness should be
able to guess the next one correctly. Similar operations share one API. Variation is expressed
in parameters and not in names. Names are honest: two declarations with the same name are the
same thing, and two with different names differ in meaning. A surface that breaks these rules
costs every user something on every lookup. It costs AI agents most, because they generalize
from patterns faster and further than people do.

Soundness exports its libraries through one package, so that a single import brings the whole
platform into scope. That makes the exported names one shared space, and coherence a property of
the whole and not of each library.

## Where it stands

Every exported name has been inventoried and classified. No name is exported by two libraries.
Most multi-word names have moved inside the type that prefixed them, so a scene of a play is
`Play.Scene` and not `PlayScene`. The names of contextual instances are checked for uniqueness
by the build. Each release carries instructions, written for an agent, for every rename it
makes.

## What comes next

The remaining multi-word names are nested (`api-1`). Names with two meanings are unified or
renamed, and families of synonyms settle on one word (`api-2`), with a check in the build that
keeps them so. The last abbreviations are spelled out (`api-3`).

A harder case has no prefix to remove (`api-7`). A single general word, exported at the top
level, claims a whole concept when it names only one library's idea of it. Each is judged
individually. A name stays at the top level when it is its library's principal type, or when
the concept really is general.

The naming standards are then checked by the build and not only by review (`api-4`). When every
category is done, the inventory is deleted (`api-5`). Its absence marks the point where
coherence is something to maintain and no longer something to restore.

From then on the measure is discipline (`api-6`): ten consecutive releases in which every
change to the exported surface came with migration instructions. An API can be improved without
fear when moving to the new one is cheap.
