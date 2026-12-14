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
package xenophile

import java.lang.foreign.*
import java.lang.invoke.MethodHandle

import anticipation.*
import fulminate.*
import gossamer.*
import rudiments.*
import vacuous.*
import murmuration.to

// A loaded native library, paired with the C signatures `CHeader.Dialect` read from
// a header. This is the runtime half of the `native` ecosystem — the Foreign /
// Memory (FFM) "evaluator" that turns a navigated foreign function into an actual
// downcall. The compile-time `Foreign` navigator type-checks calls against the same
// header; this executes them.
object ForeignLibrary:
  private def linker: Linker = Linker.nativeLinker.nn

  // Maps a C type (as canonicalised by `CHeader.Dialect`) to an FFM memory layout.
  // Every pointer and string is an `ADDRESS`; the numeric primitives map to their
  // same-width FFM value layout. Opaque/unknown named types are assumed to be
  // passed by pointer (the `extern "C"` convention for handles like `EVP_PKEY*`).
  def layout(tpe: Foreign.Type): MemoryLayout = tpe match
    case Foreign.Type.Named(t"int")    => ValueLayout.JAVA_INT.nn
    case Foreign.Type.Named(t"long")   => ValueLayout.JAVA_LONG.nn
    case Foreign.Type.Named(t"short")  => ValueLayout.JAVA_SHORT.nn
    case Foreign.Type.Named(t"char")   => ValueLayout.JAVA_BYTE.nn
    case Foreign.Type.Named(t"double") => ValueLayout.JAVA_DOUBLE.nn
    case Foreign.Type.Named(t"float")  => ValueLayout.JAVA_FLOAT.nn
    case Foreign.Type.Named(t"bool")   => ValueLayout.JAVA_BOOLEAN.nn
    case _                             => ValueLayout.ADDRESS.nn

  def descriptor(signature: Prototype): FunctionDescriptor =
    // One `appendArgumentLayouts` per parameter, rather than a single varargs splice: the
    // capture checker rejects any array value at a Java varargs formal (which it types as a
    // pure array), while per-element calls let the compiler build the tiny array itself.
    val base = signature.result match
      case Foreign.Type.Named(t"void") => FunctionDescriptor.ofVoid().nn
      case result                      => FunctionDescriptor.of(layout(result)).nn

    signature.parameters.or(Nil).fold(base): (acc, parameter) =>
      acc.appendArgumentLayouts(layout(parameter)).nn

  // Loads the first of `paths` that resolves as a symbol lookup bound to `arena`,
  // pairing it with the function signatures parsed from `header`.
  def apply(header: Text, paths: List[Text])(using arena: Arena): ForeignLibrary =
    def attempt(remaining: List[Text]): SymbolLookup = remaining.absolve match
      case path :: rest =>
        try SymbolLookup.libraryLookup(path.s, arena).nn
        catch case _: IllegalArgumentException => attempt(rest)

      case Nil =>
        throw IllegalArgumentException(t"no native library could be loaded from $paths".s)

    val signatures =
      CHeader.Dialect.parse(header)(CHeader.Dialect.library).or(Map[Text, Prototype]())

    new ForeignLibrary(attempt(paths), signatures)

  // The process-wide default lookup (the C standard library and already-loaded
  // images); useful for `libc` symbols without naming a library file.
  def system(header: Text): ForeignLibrary =
    val signatures =
      CHeader.Dialect.parse(header)(CHeader.Dialect.library).or(Map[Text, Prototype]())

    new ForeignLibrary(linker.defaultLookup.nn, signatures)

  // Copies bytes into freshly-allocated native memory in `arena`.
  def segment(bytes: Data)(using arena: Arena): MemorySegment =
    val source = Array.unsafeJvm(bytes)
    val target = arena.allocate(bytes.length.toLong).nn
    MemorySegment.copy(source, 0, target, ValueLayout.JAVA_BYTE, 0L, bytes.length)
    target

  // Reads `length` bytes back out of a native segment.
  def bytes(segment: MemorySegment, length: Int): Data =
    val array = Array.allocate[Byte](length)
    MemorySegment.copy(segment, ValueLayout.JAVA_BYTE, 0L, array.raw, 0, length)
    Array.freeze(array)

  //── Process-wide symbol resolution, for the macro `invoke` (`PanamaInvoke`) ─────────────────
  // A statically-linked native binary resolves every C symbol from one flat namespace
  // (`dlopen(null)`, which is what `NativeInvoke` emits); the JVM equivalent is the default
  // lookup (libc and already-loaded images) plus explicitly-loaded libraries. `register` loads
  // a library — by the first of several candidate paths that resolves, bound to the global
  // arena, since a registered library serves downcalls for the life of the process — into that
  // search path; `downcall` then finds a symbol wherever it lives and caches the bound handle.

  private val registered: java.util.concurrent.CopyOnWriteArrayList[SymbolLookup] =
    java.util.concurrent.CopyOnWriteArrayList()

  // Filled one handle at a time, so it is a shared registry and not a map copied on each fill.
  private val handles: Registry.Shared[Text, MethodHandle] = Registry.Shared()

  def register(paths: Text*): Unit =
    def attempt(remaining: List[Text]): SymbolLookup = remaining.absolve match
      case path :: rest =>
        try SymbolLookup.libraryLookup(path.s, Arena.global().nn).nn
        catch case _: IllegalArgumentException => attempt(rest)

      case Nil =>
        throw IllegalArgumentException("no native library could be loaded from "+paths)

    registered.add(attempt(paths))

  def downcall(symbol: Text, descriptor: FunctionDescriptor): MethodHandle =
    handles(_.at(symbol)).or:
      val bound = bind(symbol, descriptor)
      handles(_(symbol) = bound)
      bound

  private def bind(symbol: Text, descriptor: FunctionDescriptor): MethodHandle =
    def search(lookups: List[SymbolLookup]): MemorySegment = lookups.absolve match
      case lookup :: rest =>
        val found = lookup.find(symbol.s).nn
        if found.isPresent then found.get.nn else search(rest)

      case Nil =>
        panic(m"no such foreign symbol: $symbol (is its library `ForeignLibrary.register`ed?)")

    val lookups: List[SymbolLookup] =
      linker.defaultLookup.nn :: registered.to[List]

    linker.downcallHandle(search(lookups), descriptor).nn

  // Reads a NUL-terminated C string result back as `Text` (a downcall's `ADDRESS` result is a
  // zero-length segment, so it must be reinterpreted before reading).
  def text(segment: MemorySegment): Text =
    segment.reinterpret(java.lang.Long.MAX_VALUE).nn.getString(0L).nn.tt

class ForeignLibrary(lookup: SymbolLookup, signatures: Map[Text, Prototype]):
  // A bound `MethodHandle` for the named function, built from its parsed C
  // signature. Invoke it with `invokeWithArguments`, passing `MemorySegment`s for
  // pointer parameters and boxed primitives for the rest.
  def handle(function: Text): MethodHandle =
    val signature = signatures(function).or(panic(m"no such foreign function: $function"))
    val symbol = lookup.find(function.s).nn.orElseThrow().nn
    ForeignLibrary.linker.downcallHandle(symbol, ForeignLibrary.descriptor(signature)).nn
