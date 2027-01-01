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
package soundness

import scala.compiletime

// The collection companions are forwarded as STABLE paths, not exported: an `export` of an
// object makes a `def` forwarder, and a companion member selected through that unstable prefix
// sees the opaque alias's right-hand side — `Sequence.empty[Int].toVector` compiled, exposing
// the whole stdlib API on every value built through the umbrella's companions. The types are
// ordinary parameterised aliases: a bare alias of an opaque constructor (`type List =
// proscenium.List`) is not seen through — `::`, `CanEqual` and the extension methods all
// treat it as a different `List` — whereas the applied alias dealiases as usual, and
// `xs.to[List]` still finds the same constructor through it.
type Sequence[+element] = proscenium.Sequence[element]
val Sequence: proscenium.Sequence.type = proscenium.Sequence
export proscenium.Comparison
export proscenium.Sized
export proscenium.PerfectHash
export proscenium.Switchable
export proscenium.Solvable

// Written out, and not exported: the annotation `switch` is exported below, and an export of
// the method would be a second definition of the name.
extension [value](inline subject: value)
  inline def switch[result](inline cases: PartialFunction[value, result]^): result =
    ${proscenium.Switchable.expand[value, result]('subject, 'cases)}

export proscenium.{Discernible, Equatable}
export proscenium.{coincides, identical, nan, `==`, `!=`}
export Predef.runtimeChecked as absolve
export scala.reflect.{ClassTag, Typeable}
export proscenium.{Pool, Queue, Register, Registry, Buffer}
export proscenium.Dysasymptotic
type Set[element] = proscenium.Set[element]
val Set: proscenium.Set.type = proscenium.Set
type Map[key, +value] = proscenium.Map[key, value]
val Map: proscenium.Map.type = proscenium.Map
type List[+element] = proscenium.List[element]
val List: proscenium.List.type = proscenium.List
type Chain[+element] = proscenium.Chain[element]
val Chain: proscenium.Chain.type = proscenium.Chain
export proscenium.{Nil, `::`, `#::`}
export scala.collection.immutable.{TreeMap, TreeSet}
export proscenium.TrieMap

export
  Predef
  . { $conforms, ArrowAssoc, assert, booleanArrayOps, byteArrayOps,
      byteWrapper, charArrayOps, charWrapper, doubleArrayOps, doubleWrapper,
      floatArrayOps, floatWrapper, genericArrayOps, identity, intArrayOps, intWrapper, is,
      locally, longArrayOps, longWrapper, nn, refArrayOps, shortArrayOps, shortWrapper,
      summon, unitArrayOps, valueOf, `???` }

export proscenium.{classOf, stdlib, stripMargin}

export scala.util.control.NonFatal

export scala.util.boundary, boundary.break

export
  scala.jdk.CollectionConverters
  . { EnumerationHasAsScala, IteratorHasAsScala, ListHasAsScala, MapHasAsJava, MapHasAsScala,
      SeqHasAsJava }

export
  scala.annotation
  . { implicitNotFound as missingContext, StaticAnnotation, switch, tailrec, targetName }

export scala.annotation.unchecked.{uncheckedCaptures, uncheckedStable, uncheckedVariance}

export scala.DummyImplicit as Void

export proscenium.{`~>`, Label, Mono, Nat, prohibits, unexported, Zero}

transparent inline def infer[context]: context = compiletime.summonInline[context]

export proscenium.provide

export Conversion.into

// Everything else Proscenium's prelude puts in scope, so that the umbrella is whole: a program
// compiled with `-Yno-predef -Yimports:java.lang,soundness` has all it had with `proscenium`
// as a root import, and needs no second root. Two roots which both give a name are no better
// than none where the name is an extension method — `==`, `!=` and `nan` are ambiguous between
// Proscenium's own and the forwarders exported above — which is why one root must be enough.
// Each line mirrors one of `proscenium.prelude.scala` or `proscenium_core.scala`, where the
// reason for each name, and for each absence (`Precise`, `Ordering`), is given.
export scala.{Any, AnyKind, AnyRef, AnyVal, Matchable, Nothing, Null, Singleton}
type Unit = scala.Unit
export scala.{`&`, `|`, `<:<`, `=:=`}

// `Byte` is the type alone, and not `scala.Byte`'s companion with it: as a term, `Byte` in the
// umbrella is Quantitative's unit of information (`soundness_quantitative_units.scala`), which
// has no type of that name, so the two do not meet. `scala.Byte.MaxValue` is written in full.
export scala.{Boolean, Char, Double, Float, Int, Long, Short}
type Byte = scala.Byte

export scala.{Either, Left, None, Option, Right, Some}
export scala.{EmptyTuple, NonEmptyTuple, Tuple, Tuple1, Tuple2, *:}
export scala.{Conversion, Dynamic, Function, PartialFunction, Product, Selectable, StringContext}
export scala.{BigDecimal, BigInt, Fractional, Integral, Numeric}
export scala.{deprecated, unchecked, volatile, transient, native, main}
export scala.unsafeExceptions
export scala.{CanThrow, DummyImplicit, MatchError, NamedTuple, Specializable, ValueOf}
export scala.NoSuchElementException
export scala.Iterable
export scala.StringBuilder
export scala.{Primitive, Universal}
export proscenium.{runtimeClass, `->`}

// The remaining collections: the opaque ones forwarded as a type and a stable path, as those
// above are, and for the same reason.
type Array[element] = proscenium.Array[element]
val Array: proscenium.Array.type = proscenium.Array
type Ledger[key, +value] = proscenium.Ledger[key, value]
val Ledger: proscenium.Ledger.type = proscenium.Ledger
export proscenium.{Aggregate, PerfectMap, Unboxed}

// The givens the compiler asks for by type wherever a sequence is gathered or taken apart
// (`-Zgatherable-varargs`, a `::` or `#::` pattern), which it finds in the lexical scope.
export proscenium.{chainSegments, consConstructor, lazyCons, listGatherable}

// The policies a map's keys can be kept by, other than the universal `==` and `##`.
package equalities:
  export proscenium.equalities.identityEquality

// Mirrors proscenium's own choice package, so that `import soundness.dysasymptotics.linearSize`
// opens a gate.
package dysasymptotics:
  export
    proscenium.dysasymptotics
    . { linearSize, linearAccess, unboundedSize, linearScan, linearEdit }
