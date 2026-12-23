## Collections

### About

Soundness has its own collection types: `List`, `Sequence`, `Set`, `Map` and the lazy `Chain`.
One vocabulary of operations works over all of them, and over [text](text.md), which is
traversed as its characters.

Each type is an [opaque type] over a structure of its own, with none of the standard library's
methods. Its API is smaller, and makes three promises:

- An operation which could fail gives an [optional](optional-values.md) value. It does not
  throw.
- An operation which is slower than its name suggests must be acknowledged with an import.
- Sorting names the algorithm it uses.

The operations are provided through [typeclasses][typeclass]. A new shape, such as a byte
buffer, a parsed document or a stream of records, gains the whole vocabulary by supplying one
instance, and the vocabulary reads the same whatever it is applied to.

### On collections

The standard library's collections are large, partial and quietly expensive:

```tabular
column  In the standard library
column  The pitfall
row  `head`  throws on an empty list
row  `apply` on a `List`  walks the list, but looks like reading an array
row  `sorted`  picks an algorithm unasked, and orders a `String` without asking in which language
row  every collection type  carries several hundred methods, many of them duplicates under other names
```

Soundness keeps the kinds of structure and replaces the surface. Nothing costs
more than before: a `List` is still a linked list. But the methods are the ones a program needs,
and each has a type which says what it can and cannot do.

Where a method's cost depends on the structure, the program must say that it knows. Counting a
linked list means walking all of it, so a `List`'s `size` is available only where the
*linear size* acknowledgment has been imported.

Everything comes from the `soundness` package. The samples throw any error as an exception, and
the last import lets them print their results:

```scala
import soundness.*
import strategies.throwUnsafely
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap
```

### The types

The five types differ in their structure, and so in what is cheap:

```tabular
column  Type
column  Holds
column  Cheap
column  `size` needs
row  `List`  a linked list  prepending, and traversing  `linearSize`
row  `Sequence`  an indexed sequence  reading at any position  nothing
row  `Set`  each element once, unordered  testing membership  nothing
row  `Map`  values paired with keys  reading a value by key  nothing
row  `Chain`  a lazy sequence, remembered once computed, and possibly infinite  forcing only the prefix demanded  `unboundedSize`
```

Each is constructed by applying its companion, and `Nil` is the empty list:

```scala
val numbers: List[Int] = List(3, 1, 2)
val letters = Sequence(t"a", t"b", t"c")
val primes = Set(2, 3, 5, 7)
val ages = Map(t"Lear" -> 80, t"Kent" -> 48)
val naturals: Chain[Int] = Chain.iterate(0)(_ + 1)
```

A list built from a known number of elements is typed as *populated*, and on that type `head`,
`last` and `tail` cannot fail. They are not available on a `List` of unknown length, where the
accessors which give an `Optional` are used instead.

### Positions and access

A position is an [ordinal](numbers.md), not an integer. `Prim`, `Sec` and `Ter` name the first
three positions, and `Ordinal.zerary` converts a zero-based index. Applying a collection to an
ordinal reads the element there, as an `Optional`, since the position may lie beyond the end.
`inspect` displays a present optional value between corner brackets, and an absent one as `○`:

```scala fuel
run
##
Out.println(letters(Sec).inspect)
Out.println(letters(Ordinal.zerary(7)).inspect)
Out.println(numbers.head.inspect)
```

`prim`, `sec` and `ter` read the first few elements directly.

Reading a `List` at a position means walking from its head. Counting one means walking all of
it. Neither is available until the cost has been acknowledged:

```scala fuel
compile
errors show
##
numbers.size
```

Each acknowledgment is a given in the package `dysasymptotics`:

```tabular
column  Acknowledgment
column  Gates
column  Because
row  `linearSize`  `size` and `last` of a `List`  each walks the whole list
row  `linearAccess`  reading a `List` at an ordinal beyond the first few  it walks from the head to the position
row  `unboundedSize`  `size` and `last` of a `Chain`  each forces the whole chain, which may be infinite
row  `linearEdit`  `define` and `omit` on a `Map`, and `:+` on a `Set` or a `List`  each copies the whole collection to change one entry
```

`linearEdit` is for a single change. A collection which is made by many of them costs the square
of its size, so it is filled in place and frozen instead: `Map.build` and `Set.build` lend a
builder to a block, and `Map.thaw` and `Set.thaw` give an editable copy of a collection which
already exists, which `Map.freeze` and `Set.freeze` make immutable again.

```scala
import dysasymptotics.{linearSize, linearAccess, linearEdit}
```

```scala fuel
run
##
Out.println(numbers.size.show)
Out.println(numbers(Ter).inspect)
Out.println(numbers.last.inspect)
```

A `Sequence` has neither cost, and needs no import. The imports are cheap to write, and they
say something true. A program which reads a linked list by position inside a loop has a
quadratic algorithm, and should know it.

### Traversing and transforming

Five operations cover most traversals:

```tabular
column  Operation
column  Does
row  `each`  visits every element, with the element's ordinal available as a contextual value
row  `map`  transforms each element
row  `filter`  keeps the elements which match a predicate
row  `bind`  transforms each element into a collection, and flattens the results
row  `flat`  flattens one level of nesting
```

```scala fuel
run
##
Out.println(numbers.map(_*2).inspect)
Out.println(numbers.filter(_ > 1).inspect)
Out.println(numbers.bind(n => List(n, n)).inspect)
Out.println(List(List(1, 2), List(3)).flat.inspect)
```

`bind` is the operation the standard library calls `flatMap`. It is available under that name
too, so that `for` comprehensions work:

```scala
val sums =
  for
    n <- numbers
    m <- List(10, 20)
  yield n + m
```

```scala fuel
run
##
Out.println(sums.inspect)
```

Every operation gives back the shape it was given. Mapping a `Set` gives a `Set`, and filtering
a `Chain` gives a lazy `Chain`. The exception is where the result cannot be that shape. `map` on
a `Map` transforms its values and keeps its keys. `remap` transforms its entries as pairs, and
gives a `Map` where the results are pairs, and a `List` where they are not:

```scala fuel
run
##
Out.println(ages.map(_ + 1).inspect)
Out.println(ages.remap { (name, age) => name }.inspect)
```

### Searching and measuring

`has` tests membership, `exists` tests a predicate, and `count` counts the matches. `fold`
accumulates from an initial state, and `trace` is a `fold` which keeps every intermediate
state, beginning with the initial one:

```scala fuel
run
##
Out.println(numbers.has(2).inspect)
Out.println(numbers.exists(_ > 2).inspect)
Out.println(numbers.count(_ > 1).show)
Out.println(numbers.fold(0)(_ + _).show)
Out.println(numbers.trace(0)(_ + _).inspect)
```

`minimum` and `maximum` give the least and greatest elements. Each is an `Optional`, since the
collection may be empty, and both are defined for any element type which can be compared:

```scala fuel
run
##
Out.println(numbers.minimum.inspect)
Out.println(numbers.maximum.inspect)
Out.println(List[Int]().maximum.inspect)
```

### Reshaping

These operations rearrange a collection without changing its elements:

```tabular
column  Operation
column  Gives
row  `excerpt(from, to)`  a run by position, excluding the end; bounds beyond the end are clamped, so it never fails
row  `zip(other)`  pairs of elements by position, stopping at the shorter side
row  `group(f)`  a `Map` from each key to the elements with that key
row  `partition(p)`  the elements which match, and those which do not, each in order
row  `span(p)`  the elements before the first which fails a predicate, and the rest
row  `batched(n)`  runs of at most `n` elements
```

```scala fuel
run
##
Out.println(numbers.excerpt(1, 3).inspect)
Out.println(numbers.excerpt(2, 99).inspect)
Out.println(numbers.zip(letters).inspect)
Out.println(List(1, 2, 3, 4).group(_%2).inspect)
Out.println(List(1, 2, 3, 4).partition(_%2 == 0).inspect)
Out.println(List(1, 2, 3, 4).span(_ < 3).inspect)
Out.println(List(1, 2, 3, 4, 5).batched(2).inspect)
```

`sweep` filters and maps in one pass, through a partial function:

```scala fuel
run
##
Out.println(numbers.sweep { case n if n > 1 => n*10 }.inspect)
```

`join` is the inverse of `batched`. Elements which are themselves joinable, such as collections
or text, are concatenated, with an optional separator of the same type between them. Elements
which are not joinable are interleaved with a separator which is itself an element, giving a
collection of the original shape:

```scala fuel
run
##
Out.println(List(List(1, 2), List(3), List(4, 5)).join.inspect)
Out.println(List(List(1, 2), List(3), List(4, 5)).join(List(0)).inspect)
Out.println(List(1, 2, 3).join(0).inspect)
```

### Duplicates and order

`distinct` drops repeated elements, keeping the first of each. `deduplicate` does the same by a
key. `reverse` reverses any shape which has an order, text included:

```scala fuel
run
##
Out.println(List(1, 2, 1, 3, 2).distinct.inspect)
Out.println(List(10, 43, 22, 71, 52).deduplicate(_%10).inspect)
Out.println(numbers.reverse.inspect)
Out.println(t"stressed".reverse)
```

A `Set` has no order, so it cannot be reversed, sorted, excerpted or deduplicated. Those
operations are absent from it, instead of being defined to do something arbitrary:

```scala fuel
compile
errors show
##
primes.reverse
```

### Sorting

Sorting has two ingredients, and both are explicit.

The *comparison* comes from a `Comparable` instance for the element type. The numeric types
have one. [Text](text.md#sorting-and-comparing-text) needs a collation to be chosen, since no
order of text is natural.

The *algorithm* is a given, selected by import. With no algorithm in scope, a sort does not
compile:

```scala fuel
compile
errors show
##
numbers.sort
```

The algorithms are the givens in the package `sortingAlgorithms`:

```tabular
column  Given
column  Stable
column  Suited to
row  `timsort`  yes  partly-ordered data; the JDK's own sort
row  `powersort`  yes  partly-ordered data
row  `quicksort`  no  bounded memory
row  `heapsort`  no  bounded memory
row  `insertionSort`  yes  tiny inputs
row  `bubbleSort`  yes  tiny inputs
```

The compiler insists on the choice because the algorithm decides things a program may depend
on: whether equal elements keep their order, and how the sort behaves on data which is nearly
sorted already. With two algorithms in scope, a sort is ambiguous, and does not compile either.

```scala
import sortingAlgorithms.timsort
```

`sort` orders elements by their own comparison, and `order` orders them by a key:

```scala fuel
run
##
Out.println(numbers.sort.inspect)
Out.println(numbers.order(-_).inspect)
Out.println(List(t"ccc", t"a", t"bb", t"d").order(_.length).inspect)
```

Timsort is stable, so `t"a"` and `t"d"`, which have the same length, keep their original order.

#### Searching what is sorted

Elements which are kept in order can be searched in logarithmic time. But such a search is only
right if the elements really are sorted, and sorted by the very order the search compares with.
A `Sorting` holds the two together: it is made from a collection and the key to sort by, keeps
the elements in that order, and searches by it.

```scala fuel
run
##
case class Player(name: Text, age: Int)

val players = List(Player(t"Orsino", 31), Player(t"Viola", 19), Player(t"Feste", 44))
val cast = Sorting(players)(_.age)

Out.println(cast.find(31).let(_.name).inspect)
Out.println(cast.find(25).inspect)
Out.println(cast.locate(19).let(_.n0).inspect)
```

`find` gives the element with a key, and `locate` its position, each `Unset` if there is none.
`lowerBound` is the position at which a key is, or would be inserted, and `upperBound` the
position after the last element with that key, so the two span the elements whose keys are
equal:

```scala fuel
run
##
val years = Sorting(List(31, 19, 44, 31, 28))

Out.println(years.lowerBound(31).n0.show)
Out.println(years.upperBound(31).n0.show)
Out.println(years.lowerBound(30).n0.show)
```

With no key given, the elements are sorted by their own comparison. The sorted elements
themselves are the `Sorting`'s `elements`.

### The operations at a glance

The operations of the sections above, in one place:

```tabular
column  Operation
column  Gives
row  `each(f)`  nothing; visits every element, with its ordinal in context
row  `map(f)`  each element transformed; a `Map`'s values, keeping its keys
row  `remap(f)`  a `Map`'s entries transformed as pairs
row  `filter(p)`  the elements matching a predicate
row  `bind(f)`, `flatMap(f)`  the results of `f`, flattened
row  `flat`  one level of nesting flattened
row  `sweep(pf)`  the elements a partial function is defined at, mapped by it
row  `has(x)`  whether an element is present
row  `exists(p)`  whether any element matches
row  `count(p)`  the number of matching elements
row  `fold(z)(f)`  the final state of an accumulation
row  `trace(z)(f)`  every state of an accumulation, initial first
row  `minimum`, `maximum`  the least or greatest element, as an `Optional`
row  `excerpt(from, to)`  a run by position, end-exclusive and clamped
row  `zip(other)`  pairs by position, to the shorter side
row  `group(f)`  a `Map` from each key to its elements
row  `partition(p)`  the matching and other elements, in order
row  `span(p)`  the prefix matching a predicate, and the rest
row  `batched(n)`  runs of at most `n` elements
row  `join`, `join(separator)`  the elements concatenated, or interleaved with a separator
row  `distinct`  the first of each repeated element
row  `deduplicate(f)`  the first element for each key
row  `reverse`  the elements in reverse order
row  `sort`  the elements in their own order
row  `order(f)`  the elements in the order of a key
```

### Sets and maps

A `Set` and a `Map` add operations of their own:

```tabular
column  Operation
column  On
column  Gives
row  `:+`  `Set`  the set with an element added
row  `concat`  `Set`  the union of two sets
row  `intersect`  `Set`  the elements in both sets
row  `except`  `Set`  the elements not in the other set
row  `has`  `Set`  whether an element is a member
row  `at`  `Map`  the value for a key, as an `Optional`
row  `defines`  `Map`  whether a key is present
row  `define`  `Map`  the map with a key's value added or replaced
row  `omit`  `Map`  the map without a key
row  `keys`, `values`  `Map`  the keys, or the values
```

```scala fuel
run
##
Out.println((primes :+ 11).inspect)
Out.println(primes.intersect(Set(2, 4)).inspect)
Out.println(primes.except(Set(2, 3)).inspect)
```

`intersect` and `except` are also defined for a `List`, a `Sequence` and a `Chain`, which they
treat as multisets. Each element of the operand accounts for at most one equal element of the
receiver, and the receiver's order is kept. So `except` counts what one list has beyond another,
with a repeated element counted once for each extra occurrence:

```scala fuel
run
##
val before = List(t"warn", t"warn", t"note")
val after = List(t"warn", t"warn", t"warn", t"note", t"halt")

Out.println(after.except(before).inspect)
Out.println(after.intersect(List(t"warn", t"halt", t"halt")).inspect)
```

Looking up a key which is not in a map gives `Unset`. It does not throw:

```scala fuel
run
##
Out.println(ages.at(t"Lear").inspect)
Out.println(ages.at(t"Edgar").inspect)
Out.println(ages.defines(t"Lear").inspect)
Out.println(ages.define(t"Edgar", 29).inspect)
Out.println(ages.omit(t"Kent").inspect)
Out.println(ages.keys.inspect)
```

A `Map` is [immutable]. `define` and `omit` give new maps, and `ages` is unchanged
after both, as [immutability](../../philosophy/immutability.md) asks of every value which is
shared. [Bit flags](flags.md) holds a set of an enumeration's cases in a single word.

A map with many entries is quicker to fill in place than to grow one `define` at a time.
`Map.build` lends a block a builder to write to, and gives back an ordinary `Map` when the
block ends:

```scala fuel
run
##
val court = Map.build[Text, Int]: map =>
  map(t"Lear") = 80
  map(t"Kent") = 48
  map(t"Gloucester") = 60

Out.println(court.at(t"Kent").inspect)
Out.println((court == ages.define(t"Gloucester", 60)).inspect)
```

Only the builder can write to the map, and the builder cannot leave its block: keeping a
reference to it for later is a compile error. So the map is immutable from the moment `build`
returns, and equal to any other map with the same entries, however that one was made. Filling
in place under a single owner is [checked mutation](../../philosophy/checked-mutation.md).

`Set.build` does the same for a set, whose builder has `add`:

```scala fuel
run
##
val small = Set.build[Int]: set =>
  set.add(2)
  set.add(3)
  set.add(2)

Out.println(small.inspect)
```

#### Keys told apart another way

Two keys of a map are the same key when they are equal. That is a policy, and `Map.build` and
`Set.build` take it from the context, as a `Discernible`: one instance which both says when two
keys are the same and hashes them. Equal keys must have equal hashes, or a map loses what was
put in it, and an instance cannot break that rule, because it cannot be written by hand. It is
derived from the type's fields, or made from projections of a value, and the equality and the
hash are both read from those same parts:

```scala fuel
run
##
case class Scene(act: Int, number: Int) derives Discernible

val lines = Map.build[Scene, Int]: map =>
  map(Scene(1, 1)) = 175
  map(Scene(1, 2)) = 258

Out.println(lines.at(Scene(1, 2)).inspect)

val anyCase = Discernible.by[Text](_.lower.s)
Out.println(anyCase.equal(t"Lear", t"LEAR").inspect)
```

A type with no instance of its own is compared by `==` and hashed by the ordinary hash.

One reason to choose another policy is to tell keys apart by *which object* they are. Notes
attached to the nodes of an immutable tree must not merge two nodes which happen to be equal,
and a large node should not be hashed through on every lookup.
`equalities.identityEquality` chooses that:

```scala fuel
run
##
case class Node(label: Text)

val first = Node(t"leaf")
val second = Node(t"leaf")

val depths =
  import equalities.identityEquality

  Map.build[Node, Int]: map =>
    map(first) = 1
    map(second) = 2

Out.println(depths.at(first).inspect)
Out.println(depths.at(second).inspect)
Out.println(depths.at(Node(t"leaf")).inspect)
```

The map keeps the policy it was built with. A key added to it with `define`, or removed with
`omit`, is compared the same way, and so are the keys of a map added to it with `+`. A map made
from it with *other* keys, by a conversion or a filter, is built afresh by whichever policy is
in scope there.

### Maps with keys known in advance

A map whose keys are all written where it is made can be read faster still. `Map.fixed` finds a
*perfect hash* of its keys while the code is compiled: a small calculation which sends each key
to a slot of its own. A read is then that calculation and one comparison, whether or not the
key is there:

```scala fuel
run
##
val cast = Map.fixed(t"Lear" -> 80, t"Kent" -> 48, t"Gloucester" -> 60, t"Edgar" -> 28)

Out.println(cast.at(t"Edgar").inspect)
Out.println(cast.at(t"Fool").inspect)
Out.println((cast == court.define(t"Edgar", 28)).inspect)
```

The keys must be literals: texts, numbers or characters, each given once. The values can be any
expressions. A fixed map keeps its keys by their `Discernible` instance, as any other map does,
so that instance must be found where the map is written; and since it is consulted while the
code is compiled, it must be one a library provides, not one defined beside the map. A fixed
map is an ordinary `Map` to everything which uses it, and `define` and `omit` work on it as on
any other.

A map which cannot be fixed does not compile, so a map made with `fixed` is never a slower one
in disguise. Giving a key twice, or two keys which the instance holds equal, is one such error:

```scala fuel
compile
errors show
##
Map.fixed(t"Lear" -> 80, t"Kent" -> 48, t"Lear" -> 81)
```

A key which is not a literal is another. A map of more than 1,024 entries is too large to write
out this way, and is better filled with `Map.build`.

`Set.fixed` does the same for a set, whose elements are the keys of a fixed map with no values:

```scala fuel
run
##
val vowels = Set.fixed('a', 'e', 'i', 'o', 'u')

Out.println(vowels.has('o').inspect)
Out.println(vowels.has('y').inspect)
```

When the keys are only known once the program is running, `optimize` gives an existing map the
same treatment. It finds the hash then, and compiles it with the Scala compiler:

```scala
import murmuration.optimize
```

```scala fuel
typecheck
##
val quick = court.optimize
```

The compiler must therefore be on the classpath when the program runs, which is why `optimize`
comes from a module of its own, in the `staged` bundle, and only on the JVM. Compiling takes
about a tenth of a second for each map, and several seconds for the first, so it suits a map
which is made once and read a great many times.

`set.optimize` does the same for a `Set`.

The map is hashed by its keys' `Discernible`, which must be one the map was built with, or that
of texts, numbers or characters. Keys whose instance gives each a single word, such as an
enumeration's or that of `Scene` above, are hashed by those words, and a read compares two
numbers; when the words are every value of a range, as an enumeration's usually are, there is
no hash at all, and a key's slot is its word's distance from the first. Any other keys, texts
and records of several fields among them, are hashed by their digests, and a read which finds a
match is confirmed by the instance.

Whether this is faster depends on the map. It gains most when keys are often absent, since a
perfect hash rejects almost every absent key at its first slot, and for records of several
fields, which a table built with `Map.build` must compare field by field. A map of texts or of
integers which are usually found reads no faster, and may read slower, than the table it was
built as; and a map of a hundred thousand entries or more is decided by the memory it occupies,
not by its hash. Measure before relying on it. A map of four entries or fewer, or one whose
keys are kept by no instance which can be found, is given back as it was.

### Matches reached by a hash

The same calculation can choose among the cases of a `match`. A `match` on texts, tuples or
case classes tests its cases one after another, so a value which fits the last of forty cases
is first compared with the other thirty-nine. A `switch` takes the same cases, finds a perfect
hash of their constants while the code is compiled, and goes straight to the one case its
subject could fit:

```scala fuel
run
##
def setting(play: Text, act: Char): Text = (play, act).switch:
  case (t"Hamlet", 'i')  => t"Elsinore"
  case (t"Hamlet", 'v')  => t"a churchyard"
  case (t"Macbeth", 'i') => t"a heath"
  case (t"Macbeth", 'v') => t"Dunsinane"
  case (t"Othello", 'i') => t"Venice"
  case (t"Othello", 'v') => t"Cyprus"
  case (play, _)         => t"somewhere in $play"

Out.println(setting(t"Macbeth", 'i'))
Out.println(setting(t"Othello", 'v'))
Out.println(setting(t"Othello", 'x'))
```

Each case is still the pattern it was written as. The names it binds, its guard and its
alternatives all work as they do in a `match`; the hash decides only which case is tried. A
subject which reaches a case and does not fit it goes to the last case, when that case matches
everything, as `case (play, _)` does here. With no such case it fails as a `match` would.

The constants which are hashed are literal numbers, characters, booleans and strings, `t"…"`
texts and the cases of an enumeration, whether they stand alone or inside tuples and case
classes, nested to any depth. A position which is `_` or a name in any case is left out of the
hash for every case, and is tested only once a case has been reached.

Cases which cannot be reached this way do not compile, so a `switch` is never a slower `match`
in disguise. A case which matches everything, and is not the last, is one such error:

```scala fuel
compile
errors show
##
def genre(play: Text): Text = play.switch:
  case t"Hamlet"   => t"tragedy"
  case other       => t"unknown"
  case t"Pericles" => t"romance"
```

A type test such as `case text: Text`, a floating-point constant, and a set of cases with no
position which is a constant in all of them are the others. Each is better written as a
`match`.

A `switch` does not hash where a hash would cost more than the tests it saves. Fewer than six
texts, or fewer than thirty-two numbers, are matched in turn, exactly as a `match` would match
them, so a `switch` of few cases costs nothing. It gains most among many texts, since every
`t"…"` pattern a `match` tests is put together before it is compared, and among tuples and
case classes. Choosing among the 43 element names of MathML takes a twelfth of the time, and
among 128 pairs of a text and a character an eighth. It gains nothing on a single `String`,
which the compiler already finds by its hash code. Measure before relying on it.

Two things are lost. The compiler does not warn that the cases of a `switch` leave a value
out, or that one of them can never be reached. And because `switch` is offered on every value,
it hides an extension method of the same name which would otherwise be found through its
receiver's companion; a method called `switch` which is a member of its type is not affected.

What counts as a constant is decided for each type by its `Switchable` instance, which the
compiler consults as it expands the `switch`. A type of your own can have one, provided it is
defined in a library and not beside the `switch` which needs it.

### A sequence written in place

A `Sequence` is immutable, and one which is made by many changes is better filled in place. The
mutable form of a `Sequence` is a `Buffer`. `Sequence.build` lends one to a block, and gives back
an ordinary `Sequence` when the block ends:

```scala fuel
run
##
val entrances = Sequence.build[Text]: buffer =>
  buffer.add(t"Kent")
  buffer.add(t"Gloucester")
  buffer.prepend(t"Lear")
  buffer(1) = t"Cordelia"

Out.println(entrances.inspect)
```

A `Buffer` adds and removes at either end, and writes at any position, without copying:
`add` and `pull` work at the end, `prepend` at the start, `insert` and `remove` anywhere, and
`truncate` and `clear` shorten it. It is read with `size`, with `each`, and with `at`, which
takes an ordinal and gives an `Optional`, since nothing ties a position to a buffer which may
shrink.

A `Buffer` does what a growable buffer is used for. `extend` adds a whole `Sequence`, or a run
of an array, at once. `has` says whether it holds an element, `where` gives the place of the
first one a predicate holds for, `seek` that element, and `last` its last, each as an `Optional`
where there may be none. `sort()` and `order` rearrange it where it is, by the sorting
algorithm in scope, and return nothing:

```scala fuel
run
##
val troupe = Buffer[Text]()
troupe.extend(Sequence(t"Cordelia", t"Kent", t"Oswald", t"Lear"))
troupe.order(_.length)

Out.println(troupe.where(_ == t"Oswald").inspect)
Out.println(troupe.last.inspect)
Out.println(troupe.has(t"Regan").inspect)
Out.println(Sequence.freeze(troupe).inspect)
```

`array()` gives its elements as a new array, and `copy` writes them into one which is already
there. A buffer which is emptied with `clear` keeps the arrays it had filled, and fills them
again, so one which is used over and over, as a buffer kept between the rows of a table is,
makes no more of them than it needed the first time.

A `Buffer` can also be made on its own, and kept for as long as it is needed. It is held
*exclusively*: only one reference may write to it, which the compiler checks, as
[checked mutation](../../philosophy/checked-mutation.md) describes. `Sequence.freeze` consumes
that reference and gives the `Sequence`, so nothing is left which could change it; it takes the
same time whatever the size, because the buffer's tree simply becomes the sequence:

```scala fuel
run
##
val daughters = Buffer[Text]()
daughters.add(t"Regan")
daughters.add(t"Goneril")

val early: Sequence[Text] = daughters.snapshot()
daughters.add(t"Cordelia")
val sisters: Sequence[Text] = Sequence.freeze(daughters)

Out.println(early.inspect)
Out.println(sisters.inspect)
```

`snapshot` gives the elements as they stand, also in constant time, and the buffer may go on
changing afterwards without the snapshot seeing it. `Sequence.thaw` goes the other way, and gives
a `Buffer` which starts with the elements of a `Sequence`, which is itself left as it was. None
of the three copies an element: the two forms share one tree, and a part of it is copied only
when the buffer first writes to it.

A `Sequence` of `Int`, `Long`, `Double`, `Float`, `Short`, `Char`, `Byte` or `Boolean` keeps its
elements unboxed, in arrays of that type, when it is made where the element type is known:
`Sequence(1, 2, 3)`, `Sequence.build[Double]` and the result of a `map` to `Int` all are. Nothing
need be written for it, and such a sequence is equal to one which holds the same numbers boxed.
It takes a quarter of the memory for an `Int`, and an element read or written where the type is
known is never boxed. Code which knows its elements only as a type parameter still reads such
a sequence, and pays for a box each time it does.
A sequence may still be widened, since `Sequence[Int]` is a `Sequence[Any]`, and keeps what it has
unboxed when a value of another type is added to it.

A sequence is added to at either end with `:+` and `+:`, and the same two names take one apart
in a pattern, which matches a sequence that has an element:

```scala fuel
run
##
val retinue = t"Lear" +: Sequence(t"Kent", t"Edgar")
val later = retinue :+ t"Oswald"

later match
  case first +: rest => Out.println(rest.inspect)
  case _             => Out.println(t"nobody")

later match
  case most :+ last => Out.println(last)
  case _            => Out.println(t"nobody")
```

### A queue

A `Queue` holds elements in the order they arrive: `add` puts one at the back, and `take` gives
the one at the front, the oldest, and removes it. Like a `Buffer`, it is mutable and held
exclusively, and it keeps `Int` and the other primitive types unboxed when it is made where its
element type is known.

```scala fuel
run
##
val watch = Queue[Text]()
watch.add(t"Francisco")
watch.add(t"Bernardo")
watch.add(t"Marcellus")

Out.println(watch.take())
Out.println(watch.head.inspect)
Out.println(watch.last.inspect)
Out.println(watch.size.inspect)
```

`head` and `last` read the front and the back without taking them, and are `Unset` when the
queue is empty; `take` on an empty queue is an error, so a loop which empties one asks its
`size` first. A queue is as cheap to use from its other end: `prepend` puts an element at the
front, to be taken next, and `pull` takes the newest from the back. `each` visits every element
from the front, `queue(index)` reads the one which is `index` places behind the front, and
`clear` empties the queue, which keeps the array it had.

### Lazy chains

A `Chain` computes its elements on demand, and remembers them. It can therefore describe an
infinite sequence, such as every natural number, or every line a process will print, provided
only a finite part of it is ever forced. These operations build and cut chains without forcing
what they leave alone:

```tabular
column  Operation
column  Gives
row  `x #:: chain`  the chain with `x` prepended, without forcing what follows
row  `Chain.iterate(seed)(f)`  `seed`, then `f` applied repeatedly
row  `Chain.unfold(seed)(f)`  the elements `f` generates from a seed
row  `Chain.continually(x)`  `x`, repeated
row  `keep(n)`  the first `n` elements, without forcing the rest
row  `skip(n)`  all but the first `n` elements, without forcing the rest
```

```scala
def evens: Chain[Int] = naturals.filter(_%2 == 0)
```

```scala fuel
run
##
Out.println(naturals.keep(5).to[List].inspect)
Out.println(naturals.skip(10).keep(2).to[List].inspect)
Out.println(Chain.continually(7).keep(3).to[List].inspect)
Out.println(evens.keep(3).to[List].inspect)
```

A chain may be unbounded, so `size` is not defined on it unless the program acknowledges, with
`dysasymptotics.unboundedSize`, that counting may never finish. A lazily parsed
[stream](streams.md), or a recurrence of [dates](time.md), is a `Chain` for exactly this reason:
the consumer decides how much is computed.

### Text as a collection

`Text` is traversed as its characters, so the same vocabulary applies to it directly. An
operation whose result is characters gives text back:

```scala fuel
run
##
Out.println(t"hello".has('e').inspect)
Out.println(t"hello".count(_ == 'l').show)
Out.println(t"hello".filter(_ != 'l'))
Out.println(t"hello world".subsumes(t"lo wo").inspect)
```

[Text](text.md) describes the operations which are particular to text.

### Crossing to the standard library

Some code must hand a collection to a library written against the standard library. `stdlib`
gives its standard-library form, which is a copy of a `List`, and the companion's `from` comes back:

```scala
val standard: scala.collection.immutable.List[Int] = numbers.stdlib
val returned: List[Int] = List.from(scala.collection.immutable.List(1, 2))
```

Keeping the crossing explicit, and easy to search for, is what lets the rest of a program be
written in the smaller vocabulary. The larger, partial API can still be reached, but only where
the code says so.
