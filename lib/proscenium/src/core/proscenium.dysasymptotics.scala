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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

// Gates for dysasymptotic operations. Each is a plain marker type — *not* a capability —
// required in a `using` position by the instance that provides the expensive operation. A
// downstream file opts into a whole class of such operations by importing the matching enabler
// from the `dysasymptotics` package, e.g. `import dysasymptotics.linearSize`, which leaves every
// acknowledgement greppable. Because they carry no authority, they need none of the
// `erased`/scope-function machinery a capability would; a harmless runtime residue is fine.
//
// An operation's *semantic scope* is the portion of the data involved that the operation's
// specification identifies as its subject: the data whose values must be observed, compared,
// transformed, replaced, or produced in order to yield the specified result. Data that is merely
// incorporated into the result unchanged, or traversed only to reach the subject, lies outside
// the semantic scope.
//
// An operation on a particular data structure is *dysasymptotic* when its computational cost
// grows more than logarithmically with some measure of the data outside its semantic scope —
// typically the size of the containing structure, or the distance of the subject from the
// structure's point of access — while the scope itself remains bounded with respect to that
// measure. Dysasymptoticity is a property of the operation on that *representation*, not of the
// operation in the abstract — `size` is free on `Sequence` but dysasymptotic on `List` — which
// is why the gates sit on typeclass instances rather than on methods. Cost that merely tracks
// the semantic scope is never gated, however large the scope grows: `fold` over an infinite
// `Chain` diverges semantically, not dysasymptotically, whereas `Chain.size` (bounded scope,
// unbounded cost) is dysasymptotic. (A few whole-scope operations on `List`, such as `iterate`
// and `retrace`, are gated only because they route through `Countable`, whose `size` is
// dysasymptotic there — a granularity artefact, not policy.)
object Dysasymptotic:
  // Computing the length of a strict linked structure — `List.size`, and the size-derived
  // ordinal operations `gamut`/`limit`/`ult`/`pen`/`ant`: O(n) in the data outside the scope.
  sealed trait LinearSize

  // Rebuilding a structure wholesale for a change to one of its elements — `define` and `omit`
  // on a `Map` or a `Ledger`, `:+` on a `Set` or a `List`, and `:+`/`+:`/`lead`/`define`/`omit` on
  // a frozen array: the one entry is the scope, and every other is copied, so the cost is O(n) in
  // the data outside it. A structure made by many such changes costs O(n²); it should be filled
  // in place — a `Registry`, a `Pool`, a `Register` or an exclusive `Array` — and frozen.
  @scala.annotation.implicitNotFound
    ( "this changes one entry by copying the whole collection, which is O(n): fill a Registry, a "+
      "Pool, a Register or an Array in place and freeze it where entries are added one at a "+
      "time, or accept the cost of this one change with `import dysasymptotics.linearEdit`" )
  sealed trait LinearEdit

  // Positional access into a strict linked structure — indexing a `List` via `at` — a walk
  // whose cost is the distance of the subject from the head. `prim`/`sec`/`ter` stay free:
  // their distance is bounded.
  sealed trait LinearAccess

  // Computing the size of a lazy structure — `Chain.size` — which forces the whole stream and
  // diverges on an infinite one: unbounded rather than merely linear.
  sealed trait UnboundedSize

  // Locating a bounded subject by scanning a structure that keeps no index for it — the
  // predecessors of one node in a graph that stores only its successors, and the operations
  // built on them: O(n + e) in the data outside the scope, with no notion of access distance
  // that could make it smaller.
  sealed trait LinearScan

  // What is said where an operation's gate has not been imported: read by whatever explains
  // the failed search (see `Solvable`), and never a candidate for the gate itself.
  transparent inline given linearSizeSolvable: (LinearSize is Solvable) =
    Solvable
      ( "this counts the elements of a linked list by walking all of them, which is O(n): " +
        "keep the size, or use a Sequence, where it is asked for often; or accept the cost with " +
        "`import dysasymptotics.linearSize`" )

  transparent inline given linearEditSolvable: (LinearEdit is Solvable) =
    Solvable
      ( "this changes one entry by copying the whole collection, which is O(n): fill a " +
        "Registry, a Pool, a Register or an Array in place and freeze it where entries are " +
        "added one at a time; or accept the cost of this one change with " +
        "`import dysasymptotics.linearEdit`" )

  transparent inline given linearAccessSolvable: (LinearAccess is Solvable) =
    Solvable
      ( "this reaches an element of a linked list by walking to it from the head, which is " +
        "O(n): use a Sequence where elements are read by position; or accept the cost with " +
        "`import dysasymptotics.linearAccess`" )

  transparent inline given unboundedSizeSolvable: (UnboundedSize is Solvable) =
    Solvable
      ( "this counts the elements of a lazy chain by forcing all of them, which does not end " +
        "if the chain does not: accept that with `import dysasymptotics.unboundedSize`" )

  transparent inline given linearScanSolvable: (LinearScan is Solvable) =
    Solvable
      ( "this finds its subject by scanning the whole structure, which keeps no index for it, " +
        "and is O(n): accept the cost with `import dysasymptotics.linearScan`" )

package dysasymptotics:
  given linearSize: Dysasymptotic.LinearSize = new Dysasymptotic.LinearSize {}
  given linearAccess: Dysasymptotic.LinearAccess = new Dysasymptotic.LinearAccess {}
  given unboundedSize: Dysasymptotic.UnboundedSize = new Dysasymptotic.UnboundedSize {}
  given linearScan: Dysasymptotic.LinearScan = new Dysasymptotic.LinearScan {}
  given linearEdit: Dysasymptotic.LinearEdit = new Dysasymptotic.LinearEdit {}
