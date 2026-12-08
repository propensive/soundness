## SIMD

### About

A processor can apply one instruction to sixteen, thirty-two or sixty-four bytes at once. This
is [SIMD](https://en.wikipedia.org/wiki/Single_instruction,_multiple_data), and it makes a
search through an array of bytes, or a count of them, several times faster than a loop which
takes one byte at a time.

A SIMD loop is written as a lambda on one element of a collection. The lambda is never run. It
is read as the code compiles, and compiled into a loop of vector instructions, so the body is
written once, for one element, and is applied to a whole register of elements at each step.

The vector instructions are those of the JVM's [Vector API](https://openjdk.org/jeps/537). The
same lambda is also compiled into an ordinary loop, which runs wherever the Vector API is not
available, and gives the same results. Which of the two a program's loops are is the choice
of a [backend](#backends), made by an import.

### On vector loops

A SIMD loop written by hand has more ways to go wrong than the loop it replaces. The array
must be divided into whole registers and the few elements left over. Each operation must be
chosen for the width of the element. A search must turn a register of answers into one
position. And the same code must still run on a machine, or a JVM, which has no vector
instructions to offer.

None of that is written here. The parameter of the lambda is a *lane*: a value which stands
for one element in every position of the register at once. Its operators are the vocabulary
of vector instructions and nothing more, so an expression which could not become vector
instructions does not compile. The division into registers, the elements left over, and the
loop for a JVM without the Vector API are all generated from the one lambda.

The JVM already turns the simplest loops into vector instructions by itself. It does not do so
for a loop which stops early, as a search does, or one which counts under a condition, and
those are the loops which gain the most.

Everything comes from the `soundness` package. The second import chooses the encoding of the
text in the samples, the third chooses the [backend](#backends) of their loops, and the last
lets them print their results:

```scala
import soundness.*
import codepages.utf8Codepage
import simdBackends.adaptiveSimd
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap
```

### Counting and searching

`simd` takes a collection into a loop, and names one of its elements for the lambda. A
comparison of that element gives a condition, and `count` is the number of elements which
satisfy it:

```scala
val speech: Data = t"To be, or not to be, that is the question".in[Data]

val commas: Int = speech.simd(byte => (byte == ',').count)
```

`first` and `last` search. Each gives the position of an element which satisfies the
condition, or `Unset` if there is none. `exists` asks only whether there is one, and `all`
whether every element is one:

```scala
val comma: Optional[Ordinal] = speech.simd(byte => (byte == ',').first)
val vowel: Optional[Ordinal] = speech.simd(byte => (byte == 'u' || byte == 'i').last)
val plain: Boolean = speech.simd(byte => (byte >= 0).all)
```

```scala fuel
run
##
Out.println(commas.inspect)
Out.println(comma.inspect)
Out.println(vowel.inspect)
Out.println(plain.inspect)
```

A position is an `Ordinal`, which `inspect` writes as the place it names, so the first comma
is the sixth byte. A present optional value is written between corner brackets. A search stops
at the first register which holds an answer, and does not read the rest of the collection.

`positions` gives the position of every element which satisfies the condition, in order, as
an array of their own. This is the index which a parser makes of the lines or the fields of a
text:

```scala
val pauses: Array[Ordinal]^{} = speech.simd(byte => (byte == ',').positions)
```

```scala fuel
run
##
Out.println(pauses.to[List].inspect)
```

The loop runs twice, once to count the positions and once to write them, so the array is
made exactly as long as it must be.

### Reducing

`total`, `minimum` and `maximum` reduce the elements themselves to one value: their sum, the
least of them and the greatest. The arithmetic is that of the vector instructions: an element
of a collection of bytes is a byte, so the total wraps at eight bits, as `x*2` does. `minimum`
and `maximum` are `Unset` for a collection with no elements.

A tuple of reductions is computed in a single pass:

```scala
val (least, greatest) = speech.simd(byte => (byte.minimum, byte.maximum))
```

```scala fuel
run
##
Out.println(least.inspect)
Out.println(greatest.inspect)
```

### Several collections

A `simd` inside the lambda of another adds its collection to the same loop. The nest is one
loop body, in which each lambda names one element of its own collection, at the same position:

```scala
val quarto: Data = t"O that this too too sallied flesh would melt".in[Data]
val folio: Data = t"O that this too too solid flesh would melt".in[Data]

val difference: Optional[Ordinal] =
  quarto.simd: left =>
    folio.simd: right =>
      (left != right).first
```

```scala fuel
run
##
Out.println(difference.inspect)
```

The loop runs over as many elements as the shortest of its collections holds.

### Storing

A lane is stored into with `x() = value`, which rewrites the element in its own collection.
A store under a condition leaves the other elements as they were:

```scala
val shout = Array.thaw(speech)

shout.simd: byte =>
  if byte >= 'a' && byte <= 'z' then byte() = byte - 32

val shouted: Data = Array.freeze(shout)
```

```scala fuel
run
##
Out.println(shouted.ascii)
```

The result may be stored into any collection of the loop: the first, the second, or a third
which is not read at all. Here two arrays are added, and neither is changed:

```scala
val ones: Data = Array.fill[Byte](8)(1)
val twos: Data = Array.fill[Byte](8)(2)
val threes = Array.allocate[Byte](8)

ones.simd: x =>
  twos.simd: y =>
    threes.simd: z =>
      z() = x + y
```

A lane always stands for the element which was loaded, even after a store into it. The order
of the statements in a loop therefore does not matter, and two results can be stored in one
pass, each computed from the original elements:

```scala
val sums = Array.thaw(ones)
val differences = Array.thaw(twos)

sums.simd: x =>
  differences.simd: y =>
    x() = x + y
    y() = x - y
```

`sweep` gives the result as a new array, without one having been made for it:

```scala
val sevens: Data = ones.simd(x => twos.simd(y => (x + y*3).sweep))
```

### Numbers

A lane is of whatever its collection holds: bytes, shorts, ints, longs, floats or doubles.
A loop works in one type, and its arithmetic is that type's own, so a lane of ints wraps as an
`Int` does:

```scala
val readings = Array.tabulate(1000)(index => (index*7919)%1000)

val high: Int = readings.simd(x => (x > 900).count)
val (lowest, highest) = readings.simd(x => (x.minimum, x.maximum))
```

Lanes of floats and doubles are divided, which the others are not, and have no bitwise
operations:

```scala
val weights = Array.tabulate(8)(index => index*0.25)
val samples = Array.tabulate(8)(index => index*2.0)

val halved = weights.simd(x => (x/2).sweep)
```

A lane may also be of a type which is one of those numbers underneath, such as the unsigned
`U8` and `U32`. Its arithmetic is the primitive's, and its order is the type's own, so a `U8`
of 200 is greater than one of 100, which the bytes they are would not be:

```scala
val levels: Array[U8]^{} = Array.tabulate(256)(index => U8(index.toByte.bits))

val loud: Int = levels.simd(level => (level > 200).count)
val (quietest, loudest) = levels.simd(level => (level.minimum, level.maximum))
```

```scala fuel
run
##
Out.println(loud.inspect)
Out.println(loudest.let(_.text).inspect)
```

An operand from outside such a loop is a literal which the type can hold, or a value of the
type itself.

`index` is the position of each element, as a lane of the same type as the one it is asked
of. It is an operand like any other, so it can number the elements of a collection, or weight
them:

```scala
val ramp = Array.allocate[Int](8)
ramp.simd(x => x() = x.index*10)

val weighted: Int = readings.simd(x => (x*x.index).total)
```

The index is a number of the lane's own type. In a lane of bytes it wraps after 256 elements,
as any byte does.

The sum of floats or doubles depends on the order in which they are added, and a vector loop
adds the elements of each lane before it adds the lanes together. Its result can differ in the
last digits from that of a loop which takes one element at a time, and from its own result on
a machine whose registers are wider. A loop which makes such a sum therefore does not
compile:

```scala fuel
compile
errors show
##
weights.simd(x => samples.simd(y => (x*y).total))
```

An import says that the difference is acceptable. Sums of whole numbers are exact, and need
none:

```scala
import simdPermits.permitReassociation

val product: Double = weights.simd(x => samples.simd(y => (x*y).total))
```

```scala fuel
run
##
Out.println(high.inspect)
Out.println(lowest.inspect)
Out.println(halved.to[List].inspect)
Out.println(product.inspect)
```

### Conversions

A loop works in one type, which is the type of every operation in it. A collection of another
type takes part by being converted. An element is converted as it is loaded, with `byte`,
`short`, `int`, `long`, `float` or `double`, which give what the conversion of a number to
that type gives. So the bytes of a text can be totaled as ints, and the total does not wrap at
eight bits:

```scala
val checksum: Int = speech.simd(byte => byte.int.total)
```

What a loop stores is converted as it is stored, when it is stored into a collection of
another type than the loop works in:

```scala
val wide = Array.allocate[Int](speech.length)
val narrow = Array.allocate[Byte](1000)

speech.simd: byte =>
  wide.simd: int =>
    int() = byte.int*1000

readings.simd: reading =>
  narrow.simd: byte =>
    byte() = (reading - 500).byte
```

```scala fuel
run
##
Out.println(checksum.inspect)
```

Those are the only conversions: of an element, a neighbor or an index as it is loaded, and of
the whole of what is stored. An expression in the middle of a loop is not converted, so
`a.int + b.int` is written, and not `(a + b).int`. An element of an unsigned type, such
as `U8`, is converted as the number it stands for.

With the Vector API, each step of such a loop takes as many elements as fit in a register of
the widest type in it: four at a time for bytes and ints, where a register holds sixteen bytes
or four ints.

### Filtering

`filter` gives the lane of only those elements which satisfy a condition. The total, the
least and the greatest of a filtered lane are taken over those elements alone, and the least
or greatest of none is `Unset`. Swept, a filtered lane is an array of just those elements,
next to one another:

```scala
val excess: Int = readings.simd(x => x.filter(x > 900).total)
val letters: Data = speech.simd(byte => byte.filter(byte >= 'a' && byte <= 'z').sweep)
```

```scala fuel
run
##
Out.println(excess.inspect)
Out.println(letters.ascii)
```

A filtered lane is not an operand, since its elements are no longer one to each position. It
may be stored, which stores it only where its condition holds.

### Neighbors

`earlier` and `later` give the neighbors of an element: the element of the same collection
which is some distance before it, or after it. A loop which uses them computes each result
from several elements, as a difference or a moving sum does:

```scala
val steps = Array.allocate[Int](1000)

readings.simd: x =>
  steps.simd: step =>
    step() = x - x.earlier(1)

val peaks: Int = readings.simd(x => (x > x.earlier(1) && x > x.later(1)).count)
```

```scala fuel
run
##
Out.println(peaks.inspect)
```

Where there is no neighbor, because it would be before the first element of the loop or
after its last, the neighbor is nought. So the first of the `steps` is the first reading
itself. The distance is evaluated once, before the loop, and is the same for every element.

Only an element of a collection has neighbors, so `x.earlier(1) + 1` is written, and not
`(x + 1).earlier(1)`. A collection whose neighbors are read cannot be stored into by the
same loop, since a neighbor which had already been written over would no longer be the
element that was there: the results go into another collection.

### Cursors and streams

A [cursor](streams.md#parsing-with-a-cursor) or a stream is a source whose elements arrive
in parts. A loop over one runs across the parts as if they were one collection, and what it
has accumulated is carried from each part to the next:

```scala
val lines: Data = t"To be, or not to be,\nthat is the question:\n".in[Data]

val newlines: Int = lines.stream.simd(byte => (byte == '\n').count)
```

A loop which only searches reads no further than it must. It stops at the element which
settles it, and leaves the source there, so a search of a cursor is a way of moving it:

```scala
val cursor = Cursor(lines)
val pause: Optional[Ordinal] = cursor.simd(byte => (byte == ',').first)
val place: Ordinal = cursor.position
```

```scala fuel
run
##
Out.println(newlines.inspect)
Out.println(pause.inspect)
Out.println(place.inspect)
```

A position is counted from where the source stood when the loop began. Nothing after the
element found is asked of the source, which matters to a parser reading from a connection
whose other end is waiting for a reply. `first`, `exists` and `all` stop like this. Every other
reduction reads the source to its end, and a stream which has been read to its end is closed.

A loop over such a source has no other collection, since the parts of two would not line up.
It cannot store, it cannot make an array with `sweep` or `positions`, and its elements have no
neighbors to read.

### Ducts

A [duct](streams.md#composing-a-pipeline) is a stage of a stream. `Duct.simd` makes one from
a lambda, which gives each element of the output from the element at the same place in the
input. Its type argument is the element:

```scala
val capitals = Duct.simd[Byte](byte => if byte >= 'a' && byte <= 'z' then byte - 32 else byte)
val shouting: Data = lines.stream.viaDuct(capitals).memoize
```

```scala fuel
run
##
Out.println(shouting.ascii)
```

The stage runs one loop for each part of the stream which passes through it.

### Exclusive and frozen arrays

Which collections a loop writes is read from its body. Only a collection whose lane is stored
into must be *exclusive*: an array which belongs to the code that made it, such as one fresh
from `Array.allocate` or `Array.thaw`. Every other collection in the loop is only read, and may
be shared.

A frozen array, such as a `Data`, can never be stored into, and capture checking rejects a
loop which tries. This is the same discipline as everywhere else an array is written to,
[checked mutation](../../philosophy/checked-mutation.md).

### The vocabulary of a loop

A loop body is an expression of lanes. A value from outside the loop may be used in it
wherever a lane may: it is evaluated once, before the loop, and is the same for every element.
A `val` in the body names an intermediate result:

```scala
val gain: Byte = 3

val scaled: Data = ones.simd: byte =>
  val doubled = byte*2
  (doubled*gain + doubled).sweep
```

The operations of a lane and of a condition:

```tabular
column  Operation
column  Applies to
column  Yields
row  `+`, `-`, `*`, unary `-`  lanes  a lane, wrapping at the element's width
row  `/`  lanes of floats or doubles  a lane
row  `&`, `|`, `^`, `~`  lanes of whole numbers  a lane
row  `==`, `!=`, `<`, `<=`, `>`, `>=`  lanes  a condition
row  `&&`, `||`, `!`  conditions  a condition
row  `if`…`then`…`else`  a condition and two lanes  a lane, chosen element by element
row  `byte`, `short`, `int`, `long`, `float`, `double`  an element, as it is loaded, or what is stored  a lane of that type
row  `index`  a lane  the lane of the positions of its elements
row  `earlier`, `later`  an element and a distance  the lane of its neighbors
row  `filter`  a lane and a condition  the lane of the elements which satisfy the condition
row  `total`  a lane  an element
row  `minimum`, `maximum`  a lane  an optional element
row  `sweep`  a lane  a new frozen array
row  `count`  a condition  an `Int`
row  `exists`, `all`  a condition  a `Boolean`
row  `first`, `last`  a condition  an optional `Ordinal`
row  `positions`  a condition  a new frozen array of `Ordinal`s
```

A lane cannot be used in any other way, since nothing else has a vector instruction. A loop
which would give a lane as its result has no meaning either, because the lane exists only
inside the loop:

```scala fuel
compile
errors show
##
speech.simd(byte => byte + 1)
```

### Backends

A loop is compiled where it is written, for the *backend* which is in scope there. A backend
is chosen by an import, and there is no default: a loop does not compile until one of the
three has been imported.

```tabular
column  Import
column  What each loop is
row  `simdBackends.adaptiveSimd`  both loops, of which the vector instructions run where the JVM has the Vector API, and the ordinary loop where it has not
row  `simdBackends.jdkIncubatorVector`  the vector instructions alone
row  `simdBackends.soundnessSimd`  the ordinary loop alone
```

The Vector API is an incubating module of the JVM, and a JVM offers it only when it is started
with `--add-modules jdk.incubator.vector`. With `adaptiveSimd`, a program need not be compiled
differently for it. Each loop asks, as it starts, whether the module is there, and runs its
vector instructions if it is, and its ordinary loop if it is not. On Scala.js and Scala Native
there is only the ordinary loop.

`jdkIncubatorVector` is for a program which is always started with the module. Its loops ask
nothing and hold no ordinary loop, so one which runs on a JVM without the module fails to
link, and the backend does not compile for Scala.js or Scala Native. `soundnessSimd` is its
opposite: no loop names the Vector API at all.

A backend must be known where its loop is written, since it decides the code which is
generated. A method which takes a `SimdBackend` as a `using` parameter cannot pass the choice
on to a loop in its body.

The backends give the same results, since both loops are compiled from the same lambda. Only
the speed differs. With the Vector API, a count, a search or a pair of reductions over bytes runs
several times faster than a loop written by hand. A loop which only stores a value computed
from each element gains little, because the JVM turns that loop into vector instructions
whoever writes it.

A search of bytes is fast even without the Vector API. Where its condition is made of
equalities and upper bounds, such as `byte == '"' || byte < ' '`, the ordinary loop tests
eight bytes at a time with the arithmetic of a 64-bit word, and looks at a byte only when the
test says it may be the one.

The sweep of a filtered lane is the one loop which `adaptiveSimd` always runs as an ordinary
loop. Bringing together the elements of a register which are kept is a single instruction on
some processors and a slow imitation of one on others, and the ordinary loop is faster than
the imitation. `jdkIncubatorVector` uses the Vector API for it all the same.

### The collections of a loop

A collection can be taken into a loop if it is `Vectorizable`, and a loop can store into one
of its lanes if the collection is `Updatable` as well. Each instance lends the collection's
storage to the loop through the same bounds-safe windows that [streams](streams.md) are read
through, so no loop reaches outside its collections.

A window of bytes which a cursor, a stream or a duct has lent is a collection too. Such a
window comes as a `Region` and the interval of it which may be read, and the two are given to
the loop together:

```scala
val window = Cursor(lines)

val newline: Optional[Ordinal] = window.lend[Optional[Ordinal]]: region =>
  range => region.simd(range)(byte => (byte == '\n').first)
```

The loop reads only what was lent, and does not move the cursor. A `Slate`, the window a duct
is given for its output, is taken into a loop in the same way, as `slate.simd(space)`, and
can be stored into; a `Region` cannot.

A type which is a primitive underneath can be the element of a lane if it is `Broadcastable`,
which says which primitive it is, and whether its values are signed numbers, unsigned numbers
or patterns of bits. Every one of the fixed-width types, `U8` to `U64`, `S8` to `S64`, `B8` to
`B64`, `F32` and `F64`, is.

A pattern of bits is not a number. A lane of `B8` to `B64` has the bitwise operations and
equality, and can be stored, filtered, swept and searched; it has no arithmetic, no order, no
total, least or greatest, and no conversion to a number, and a loop which asks for one does
not compile.

Arrays of every primitive type are both. Cursors and streams of bytes are `Vectorizable`
alone: what has been read from one is gone, so there is nothing to store into, and a loop
which tries does not compile. The second instance is asked for only where a loop stores, so a
type which can only ever be read needs just the first.

### Related

- [Binary data](binary-data.md) reads fixed-width records from the same arrays of bytes.
- [Streams](streams.md) covers bytes which arrive in parts, and are not all in one array.
- [Collections](collections.md) describes arrays, and how an exclusive one is frozen.
