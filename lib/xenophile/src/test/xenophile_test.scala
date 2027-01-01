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

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here
import soundness.collationComparable
import soundness.collations.codepointCollation
import soundness.sortingAlgorithms.timsort

import ambience.systems.javaBaseSystem

type TsInterface = Interface in Typescript at "/xenophile/definitions.ts"
given tsInterface: TsInterface = Interface[Typescript](cp"/xenophile/definitions.ts")

type NativeLibrary = Interface in Native at "/xenophile/library.h"
given nativeLibrary: NativeLibrary = Interface[Native](cp"/xenophile/library.h")

type WitApi = Interface in Wit at "/xenophile/api.wit"
given witApi: WitApi = Interface[Wit](cp"/xenophile/api.wit")

type WebIdlSample = Interface in WebIdl at "/xenophile/sample.idl"
given webIdlSample: WebIdlSample = Interface[WebIdl](cp"/xenophile/sample.idl")

// The real DOM source uses a second ecosystem so its `Interface` is summoned unambiguously
// alongside the synthetic `sample.idl`; both share `WebIdl.Dialect` as their grammar.
trait WebIdlDom extends Ecosystem:
  type Grammar = WebIdl.Dialect.type

type WebIdlDomSource = Interface in WebIdlDom at "/xenophile/dom.idl"
given webIdlDom: WebIdlDomSource = Interface[WebIdlDom](cp"/xenophile/dom.idl")

// Xenophile navigates and type-checks foreign types and builds a `Foreign.Expression`; it carries
// no runtime representation and performs no evaluation, so these tests assert static foreign types
// (by ascription) and the expression AST, plus the compile-time safety diagnostics.
object Tests extends Suite("ffi", m"Xenophile tests"):
  // An expression has no equality, since a literal holds any value; references and selections
  // are compared by this sketch of them, and anything else by its kind alone.
  def sketch(expression: Foreign.Expression): Text = expression match
    case Foreign.Expression.Reference(name)               => name
    case Foreign.Expression.Select(target, member, owner) => t"${sketch(target)}.$member:$owner"
    case Foreign.Expression.Apply(target, _)              => t"${sketch(target)}(…)"
    case Foreign.Expression.Index(target, _)              => t"${sketch(target)}[…]"
    case Foreign.Expression.Literal(_)                    => "literal"

  def run(): Unit =
    suite(m"Kotlin ecosystem"):
      test(m"a top-level Kotlin function call materializes as a direct JVM call"):
        Foreign["kotlin.internal.ProgressionUtilKt", Kotlin]
        . getProgressionLastElement(1, 10, 2)
        . call[Int]()
      . assert(_ == 9)

      test(m"a Kotlin navigation records the member's foreign result type"):
        val result = Foreign["kotlin.internal.ProgressionUtilKt", Kotlin]
        . getProgressionLastElement(1, 10, 2)

        (result: Foreign of "kotlin.Int" from Kotlin).expr
      . assert:
          case Foreign.Expression.Apply(_, arguments) => arguments.length == 3
          case _                                      => false

      test(m"a class absent from the classpath is rejected"):
        demilitarize:
          Foreign["kotlin.absent.NowhereKt", Kotlin].missing(1)
      . assert(!_.nil)

      test(m"an unknown member of a Kotlin type is rejected"):
        demilitarize:
          Foreign["kotlin.internal.ProgressionUtilKt", Kotlin].missing(1)
      . assert(!_.nil)

      test(m"a call with the wrong arity is rejected"):
        demilitarize:
          Foreign["kotlin.internal.ProgressionUtilKt", Kotlin].getProgressionLastElement(1)
      . assert(!_.nil)

      test(m"a call with a wrongly-typed argument is rejected"):
        demilitarize:
          Foreign["kotlin.internal.ProgressionUtilKt", Kotlin]
          . getProgressionLastElement("one", 10, 2)
      . assert(!_.nil)

    suite(m"Kotlin facades"):
      val pair = make[kotlin.Pair[Text, Text]]("a", "b")

      test(m"a Kotlin class constructs through its facade"):
        Universal.toString(pair.k)
      . assert(_ == "(a, b)")

      test(m"a property substitutes the facade's type arguments"):
        val first: Text = pair.first
        first
      . assert(_ == "a")

      test(m"the second component reads likewise"):
        val second: Text = pair.second
        second
      . assert(_ == "b")

      val regex = make[kotlin.text.Regex]("[0-9]+")

      test(m"an instance method accepts Text for a CharSequence parameter"):
        val matches: Boolean = regex.matches("123")
        matches
      . assert(_ == true)

      test(m"a non-matching input reports false"):
        val matches: Boolean = regex.matches("abc")
        matches
      . assert(_ == false)

      test(m"a nullable result is an Optional, absent on no match"):
        regex.find("abc", 0).absent
      . assert(_ == true)

      test(m"a nullable result is present on a match, as a facade"):
        regex.find("a1b2", 0).let { result => result.value: Text }
      . assert(_ == "1")

      test(m"a Kotlin String property reads as Text"):
        val pattern: Text = regex.pattern
        pattern
      . assert(_ == "[0-9]+")

      test(m"an unknown property is rejected"):
        demilitarize:
          make[kotlin.Pair[Text, Text]]("a", "b").third
      . assert(!_.nil)

      test(m"a wrongly-typed constructor argument is rejected"):
        demilitarize:
          make[kotlin.text.Regex](42)
      . assert(!_.nil)

      test(m"a companion object's members are reachable"):
        val escaped: Text = companion[kotlin.text.Regex].escape("a.b")
        escaped
      . assert(_ == "\\Qa.b\\E")

      test(m"an unknown member's error suggests near misses in Kotlin syntax"):
        demilitarize:
          make[kotlin.text.Regex]("x").matchez("y")
        . map(_.message)
      . assert(_.exists(_.contains("did you mean")))

      test(m"a class without a companion object is rejected"):
        demilitarize:
          companion[kotlin.Pair[Text, Text]]
      . assert(!_.nil)

      test(m"a Scala lambda satisfies a Kotlin function-type parameter"):
        val replaced: Text = regex.replace("a1b2",
            (m: Facade over kotlin.text.MatchResult) => t"<${m.value}>")

        replaced
      . assert(_ == "a<1>b<2>")

      test(m"a lambda's facade parameter navigates the Kotlin type inside"):
        val upper: Text = regex.replace("3x4", (m: Facade over kotlin.text.MatchResult) =>
            t"${m.value}${m.value}")

        upper
      . assert(_ == "33x44")

      test(m"a var property accepts assignment through its setter"):
        val parameter = make[kotlin.metadata.KmValueParameter]("x")
        parameter.name = "y"
        val name: Text = parameter.name
        name
      . assert(_ == "y")

      test(m"assignment to a val property is rejected"):
        demilitarize:
          make[kotlin.Pair[Text, Text]]("a", "b").first = "z"
      . assert(!_.nil)

      test(m"an object singleton's constant properties are reachable"):
        val quote: Char = singleton[kotlin.text.Typography].quote
        quote
      . assert(_ == '"')

      test(m"a class is not mistaken for an object singleton"):
        demilitarize:
          singleton[kotlin.Pair[Text, Text]]
      . assert(!_.nil)

      test(m"omitted trailing parameters fall back to Kotlin defaults"):
        regex.find("a7b").let(_.value)
      . assert(_ == "7")

      test(m"operator get is reachable as apply"):
        regex.find("a1b").let(_.groups(0)).let(_.value)
      . assert(_ == "1")

      // Note `unwrap.toString`: `toString`/`equals`/`hashCode` are real members of the facade
      // wrapper itself, so `Dynamic` cannot intercept them.
      test(m"a plain Java class resolves through the reflection fallback"):
        Universal.toString(make[java.lang.StringBuilder]("ab").reverse().k)
      . assert(_ == "ba")

      test(m"an enum entry is reachable by name, and usable as an argument"):
        val relaxed = make[kotlin.text.Regex]
          ( "[a-z]+", xenophile.enumEntry[kotlin.text.RegexOption]("IGNORE_CASE") )

        val matches: Boolean = relaxed.matches("ABC")
        matches
      . assert(_ == true)

      test(m"an unknown enum entry lists the real ones"):
        demilitarize:
          xenophile.enumEntry[kotlin.text.RegexOption]("IGNORE_CAES")
        . map(_.message)
      . assert(_.exists(_.contains("IGNORE_CASE")))

      test(m"a data class destructures into a typed tuple"):
        make[kotlin.Pair[Text, Text]]("a", "b").tuple
      . assert(_ == ("a", "b"))

      test(m"a Kotlin list result copies out as a Scala List of Text"):
        val parts: List[Text] = regex.split("a1b2").scala
        parts
      . assert(_ == List("a", "b", ""))

      test(m"a named argument selects its declared parameter"):
        regex.find(input = "a5b").let(_.value)
      . assert(_ == "5")

      test(m"named arguments reorder to their declared positions"):
        regex.find(startIndex = 2, input = "1a2b").let(_.value)
      . assert(_ == "2")

      test(m"an unknown parameter name lists the declared ones"):
        demilitarize:
          regex.find(inpit = "a5b")
        . map(_.message)
      . assert(_.exists(_.contains("input")))

      test(m"a Scala List argument satisfies a Java collection parameter"):
        val wrapped = make[java.util.ArrayList[Text]](List("a", "b").stdlib)
        val size: Int = wrapped.size()
        size
      . assert(_ == 2)

      test(m"surplus arguments collect into a vararg tail"):
        Universal.toString(make[java.util.Formatter]().format("[%s:%s]", "x", "y").k)
      . assert(_ == "[x:y]")

      test(m"a value-class member is rejected with a clear diagnostic"):
        demilitarize:
          companion[kotlin.time.Duration].parse("1s")
        . map(_.message)
      . assert(_.exists(_.contains("value class")))

      test(m"a typed lambda satisfies a Java functional-interface parameter"):
        val list = make[java.util.ArrayList[Text]](List("a", "bb", "ccc").stdlib)
        val _ = list.removeIf((text: Text) => text.length > 1)
        val size: Int = list.size()
        size
      . assert(_ == 1)

      test(m"an UNTYPED lambda infers against a functional-interface method"):
        val list = make[java.util.ArrayList[Text]](List("a", "bb", "ccc").stdlib)
        val _ = list.removeIf(text => text.length > 1)   // no ascription on `text`
        val size: Int = list.size()
        size
      . assert(_ == 1)

      test(m"an UNTYPED multi-argument lambda infers (an arity-2 interface)"):
        val list = make[java.util.ArrayList[Text]](List("ccc", "a", "bb").stdlib)
        val _ = list.sort((left, right) => left.length - right.length)   // no ascriptions
        Universal.toString(list.get(0).k)
      . assert(_ == "a")

      test(m"an UNTYPED lambda infers on a facade RETURNED from a method"):
        val list = make[java.util.ArrayList[Text]](List("a", "bb", "ccc", "d").stdlib)
        val sub = list.subList(0, 3)             // a facade returned from a call
        val _ = sub.removeIf(text => text.length > 1)    // untyped lambda on the returned facade
        sub.size()
      . assert(_ == 1)

      test(m"an Int argument widens to a Long parameter, no `L` suffix"):
        // Both the constructor and `addAndGet` take `long`; the arguments are plain `Int`s.
        val counter = make[java.util.concurrent.atomic.AtomicLong](0)
        val _ = counter.addAndGet(5)
        counter.get()
      . assert(_ == 5L)

      test(m"an in-scope Conversion fits an argument to a parameter"):
        given Conversion[Int, Text] = _.show
        // `ArrayList.add(E)` expects a `Text`; pass an `Int`, fitted by the conversion.
        val list = make[java.util.ArrayList[Text]](List().stdlib)
        val _ = list.add(42)
        Universal.toString(list.get(0).k)
      . assert(_ == "42")

      test(m"a Java bean getter reads as a short property name"):
        val entry: Text = make[java.util.zip.ZipEntry]("file.txt").name   // getName() -> .name
        entry
      . assert(_ == "file.txt")

      test(m"a Java bean setter writes via assignment"):
        val entry = make[java.util.zip.ZipEntry]("e")
        entry.comment = "hello"            // setComment(String) via `.comment = …`
        val comment: Text = entry.comment   // getComment() -> .comment
        comment
      . assert(_ == "hello")

      test(m"a Scala array bridges to a Java array parameter (element conversion)"):
        // The `E[]` constructor wants `CharSequence[]`; a Scala `Array[Text]` bridges to it.
        val strings: scala.Array[Text] = scala.Array("a", "bb")
        val list = make[java.util.concurrent.CopyOnWriteArrayList[CharSequence]](strings)
        list.size()
      . assert(_ == 2)

      test(m"a setX(interface) property is assignable, inferring the lambda"):
        val handler = make[java.util.logging.StreamHandler]()
        // `setFilter(Filter)` reached as a `var`; `record` is inferred (a `LogRecord`).
        handler.filter = (record => record.getLevel() != null)
        handler.getFilter().k != null
      . assert(_ == true)

      test(m"a setX(interface) property with a two-argument SAM is assignable"):
        var caught = false
        val thread = make[java.lang.Thread](() => ())
        // `setUncaughtExceptionHandler(UncaughtExceptionHandler)` reached as a `var`; the lambda's
        // `who`/`error` parameters are inferred. A package-private `uncaughtExceptionHandler(handler)`
        // method of the same name (JDK-internal) no longer shadows the generated setter.
        // [test-harness] test lambda mutates local var into thread property
        scala.caps.unsafe.unsafeAssumeSeparate:
          thread.uncaughtExceptionHandler = ((who, error) => caught = true)
        val installed = thread.getUncaughtExceptionHandler().k
        installed.uncaughtException(thread.k, RuntimeException("boom"))
        caught
      . assert(_ == true)

      test(m"a nullary lambda satisfies a Runnable parameter with no ascription"):
        var ran = false
        val thread = make[java.lang.Thread](() => ran = true)
        thread.run()
        ran
      . assert(_ == true)

    val play: Foreign of "Play" from Typescript = Foreign["Play", Typescript]

    suite(m"Foreign type navigation"):
      test(m"a member access has the precise refined static type"):
        val scene: Foreign of "Scene" from Typescript = play.scene
        scene.expr
      . assert:
          sketch(_) == "Play.scene:Play"

      test(m"navigate a cyclic foreign type graph"):
        val cyclic: Foreign of "Play" from Typescript = play.scene.play
        cyclic.expr
      . assert: expr =>
          val root = Foreign.Expression.Reference("Play")
          val inner = Foreign.Expression.Select(root, "scene", "Play")
          sketch(expr) == sketch(Foreign.Expression.Select(inner, "play", "Scene"))

    suite(m"Function application"):
      test(m"applyDynamic builds an `Apply` node typed by the method's result"):
        val greeting: Foreign of "string" from Typescript = play.greet("hello")
        greeting.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args) if args.length == 1 => m == "greet"
          case _                                                                      => false

      test(m"a Foreign argument of the declared parameter type is accepted"):
        val linked: Foreign of "Play" from Typescript = play.link(play.scene)
        linked.expr
      . assert:
          case Foreign.Expression.Apply(_, args__) if args__.length == 1 =>
            args__.head match
              case Foreign.Expression.Select(_, b, _) => b == "scene"
              case _                                  => false
          case _                                                                      => false

    suite(m"Conversion of Scala values to Foreign"):
      test(m"a Scala value converts into a `Foreign` literal"):
        val text: Foreign of "string" from Typescript = "hello"
        text.expr
      . assert:
          case Foreign.Expression.Literal(_) => true
          case _                             => false

      test(m"a Scala argument is converted to a `Foreign` literal upon application"):
        play.greet("hi").expr
      . assert:
          case Foreign.Expression.Apply(_, args__) if args__.length == 1 =>
            args__.head match
              case Foreign.Expression.Literal(_) => true
              case _                             => false
          case _                                                                 => false

      test(m"an Optional value converts to a `Foreign` literal (optional instance)"):
        val opt: Foreign of ("string" | "undefined") from Typescript = "hi": Optional[Text]
        opt.expr
      . assert:
          case Foreign.Expression.Literal(_) => true
          case _                             => false

    suite(m"Foreign type composition"):
      test(m"an array field is read as `Array<T>`"):
        val tags: Foreign of ("Array" over "string") from Typescript = play.tags
        tags.expr
      . assert:
          sketch(_) == "Play.tags:Play"

      test(m"indexing an array value yields the element's foreign type"):
        val tags: Foreign of ("Array" over "string") from Typescript = play.tags
        val tag: Foreign of "string" from Typescript = tags(0)
        tag.expr
      . assert:
          case Foreign.Expression.Index(_, Foreign.Expression.Literal(index: Int)) => index == 0
          case _                                                               => false

      test(m"an optional field is a union with `undefined`"):
        val nickname: Foreign of ("string" | "undefined") from Typescript = play.nickname
        nickname.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "nickname"
          case _                                   => false

      test(m"a union field has a bare-union foreign type"):
        val id: Foreign of ("string" | "number") from Typescript = play.id
        id.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "id"
          case _                                   => false

      test(m"a generic field has an `over` foreign type"):
        val lookup: Foreign of ("Map" over ("number", "string")) from Typescript = play.lookup
        lookup.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "lookup"
          case _                                   => false

    suite(m"Compile-time safety"):
      test(m"selecting an undefined member is a compile error"):
        demilitarize(play.nonexistent).map(_.message)
      . assert(_ == List("the foreign type Play has no member nonexistent"))

      test(m"calling a method with the wrong arity is a compile error"):
        demilitarize(play.greet("a", "b")).map(_.message)
      . assert(_ == List("greet expects 1 arguments, not 2"))

      test(m"passing an argument of the wrong foreign type is a compile error"):
        demilitarize(play.greet(42)).map(_.message)
      . assert(_ == List("greet expects an argument of foreign type string"))

    suite(m"Native (C headers)"):
      val library: Foreign of "library" from Native = Foreign["library", Native]

      test(m"FFM: call libc strlen through a parsed C header"):
        val arena = java.lang.foreign.Arena.global().nn
        val libc = ForeignLibrary.system("long strlen(const char* s);")
        val text = arena.allocateFrom("hello, world").nn
        Universal.cast[Long](libc.handle("strlen").invokeWithArguments(text).nn)
      . assert(_ == 12L)

      // The bare `invoke`, on a module that also depends on the Wasm, JS, Kotlin and Scala Native
      // backends: it resolves to Panama because the `Native` ecosystem names both C backends and
      // only `PanamaInvoke` is on this classpath. Before the backends shared one `invoke`, this
      // could not be written here at all.
      test(m"FFM: `invoke` materializes a C call as a Panama downcall"):
        library.abs(-5).call[Int]()
      . assert(_ == 5)

      test(m"a C struct field has the field's foreign type"):
        val point: Foreign of "Point" from Native = Foreign["Point", Native]
        point.x.expr
      . assert(sketch(_) == "Point.x:Point")

      test(m"applying a C function builds an `Apply` node typed by its result"):
        val absolute: Foreign of "int" from Native = library.abs(5)
        absolute.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "abs"
          case _                                                                      => false

      test(m"a function returning `const char*` has the C-string foreign type"):
        val version: Foreign of "string" from Native = library.version()
        version.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), Nil) => m == "version"
          case _                                                                  => false

      test(m"a `union` field has the field's foreign type"):
        val number: Foreign of "Number" from Native = Foreign["Number", Native]
        number.f.expr
      . assert(sketch(_) == "Number.f:Number")

      test(m"a `typedef` alias resolves to its underlying foreign type"):
        val counter: Foreign of "int" from Native = library.increment(1)
        counter.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "increment"
          case _                                                                      => false

      test(m"a fixed-width `int32_t` is canonicalised to `int`"):
        val value: Foreign of "int" from Native = library.identity(42)
        value.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "identity"
          case _                                                                      => false

      test(m"passing a C argument of the wrong foreign type is a compile error"):
        demilitarize(library.abs("five")).map(_.message)
      . assert(_ == List("abs expects an argument of foreign type int"))

    suite(m"Wit (WebAssembly Interface Types)"):
      val api: Foreign of "api" from Wit = Foreign["api", Wit]

      test(m"a WIT record field keeps its faithful (Hypotenuse-backed) type"):
        val point: Foreign of "point" from Wit = Foreign["point", Wit]
        point.x.expr
      . assert(sketch(_) == "point.x:point")

      // `greet` is declared after a `resource { … }` in the interface, so this also checks that the
      // resource's braces are skipped and the functions following it are still parsed.
      test(m"a function declared after a `resource` is typed by its result"):
        val greeting: Foreign of "string" from Wit = api.greet("hi")
        greeting.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "greet"
          case _                                                                      => false

      test(m"an `enum` is the unsigned discriminant sized to its cases"):
        val shade: Foreign of "u8" from Wit = api.shade()
        shade.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), Nil) => m == "shade"
          case _                                                                  => false

      test(m"a `flags` type is a Hypotenuse bit-vector sized to its members"):
        val caps: Foreign of "b8" from Wit = api.caps()
        caps.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), Nil) => m == "caps"
          case _                                                                  => false

      test(m"a WIT `list<T>` result has an `over` foreign type"):
        val tags: Foreign of ("list" over "string") from Wit = api.tags()
        tags.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), Nil) => m == "tags"
          case _                                                                  => false

      test(m"a WIT `option<T>` result is a union with `none`"):
        val found: Foreign of ("string" | "none") from Wit = api.lookup("k")
        found.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "lookup"
          case _                                                                      => false

      test(m"passing a WIT argument of the wrong foreign type is a compile error"):
        demilitarize(api.add("two", "three")).map(_.message)
      . assert(_ == List("add expects an argument of foreign type s32"))

      test(m"an interface function is qualified with its package's module id"):
        val wit = "package wasi:random@0.2.0; interface random { get-random-u64: func() -> u64; }"
        Wit.Dialect.parse(wit).at("random").let(_.at("get-random-u64")).let(_.module).or("")
      . assert(_ == "wasi:random/random@0.2.0")

    suite(m"Wit worlds"):
      val source =
        """package test:demo@1.0.0;
            world service {
              import wasi:io/streams@0.2.0;
              import wasi:clocks/monotonic-clock@0.2.0;
              export wasi:http/incoming-handler@0.2.0;
            }"""

      test(m"a world's imports are read in order, as Component Model ids"):
        unsafely(Wit.Dialect.worlds(source)).at("service").lay(Nil)(_.imports)
      . assert(_ == List("wasi:io/streams@0.2.0", "wasi:clocks/monotonic-clock@0.2.0"))

      test(m"a world's exports are read separately from its imports"):
        unsafely(Wit.Dialect.worlds(source)).at("service").lay(Nil)(_.exports)
      . assert(_ == List("wasi:http/incoming-handler@0.2.0"))

      test(m"a bare interface name is qualified with the package id"):
        val wit = "package test:demo@1.0.0; world w { import helper; }"
        unsafely(Wit.Dialect.worlds(wit)).at("w").lay(Nil)(_.imports)
      . assert(_ == List("test:demo/helper@1.0.0"))

      test(m"an inline function import references no interface"):
        val wit = "package test:demo@1.0.0; world w { import log: func(message: string); }"
        unsafely(Wit.Dialect.worlds(wit)).at("w").lay(Nil)(_.imports)
      . assert(_ == List())

      test(m"an inline interface export references no interface"):
        val wit = "package test:demo@1.0.0; world w { export handler: interface { go: func(); } }"
        unsafely(Wit.Dialect.worlds(wit)).at("w").lay(Nil)(_.exports)
      . assert(_ == List())

      test(m"a world does not capture items from an interface beside it"):
        val wit = "package test:demo@1.0.0; interface i { go: func(); } world w { import wasi:io/streams@0.2.0; }"
        unsafely(Wit.Dialect.worlds(wit)).at("w").lay(Nil)(_.imports)
      . assert(_ == List("wasi:io/streams@0.2.0"))

      test(m"every world in a source is read"):
        val wit = "package test:demo@1.0.0; world a { export x:y/z@1.0.0; } world b { import p:q/r@1.0.0; }"
        unsafely(Wit.Dialect.worlds(wit)).keys.to[List].sort
      . assert(_ == List("a", "b"))

    suite(m"WebIDL (synthetic sample)"):
      val shape: Foreign of "Shape" from WebIdl = Foreign["Shape", WebIdl]
      val circle: Foreign of "Circle" from WebIdl = Foreign["Circle", WebIdl]

      test(m"an attribute is read as a field of its declared foreign type"):
        val name: Foreign of "string" from WebIdl = shape.name
        name.expr
      . assert(sketch(_) == "Shape.name:Shape")

      test(m"`octet` canonicalises to the Hypotenuse-backed `u8`"):
        val sides: Foreign of "u8" from WebIdl = shape.sides
        sides.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "sides"
          case _                                   => false

      test(m"`unsigned long` canonicalises to `u32`"):
        val area: Foreign of "u32" from WebIdl = shape.area
        area.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "area"
          case _                                   => false

      test(m"a `sequence<T>` operation has an `over` foreign type"):
        val labels: Foreign of ("sequence" over "string") from WebIdl = shape.labels()
        labels.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), Nil) => m == "labels"
          case _                                                                  => false

      test(m"a nullable `T?` result is a union with `null`"):
        val described: Foreign of Optional["string"] from WebIdl = shape.describe("the ")
        described.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 => m == "describe"
          case _                                                                      => false

      test(m"an `enum` reference resolves to `string`"):
        val style: Foreign of "string" from WebIdl = shape.style
        style.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "style"
          case _                                   => false

      test(m"a `typedef` to a union resolves transitively"):
        val id: Foreign of ("string" | "s32") from WebIdl = shape.id
        id.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "id"
          case _                                   => false

      test(m"a `partial interface` member is merged into the interface"):
        val order: Foreign of "s32" from WebIdl = shape.order
        order.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "order"
          case _                                   => false

      test(m"an inherited attribute resolves on the derived interface"):
        val area: Foreign of "u32" from WebIdl = circle.area
        area.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "area"
          case _                                   => false

      test(m"a mixin member applied with `includes` resolves"):
        val visible: Foreign of "boolean" from WebIdl = circle.visible
        visible.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "visible"
          case _                                   => false

      test(m"a `dictionary` field is read as a field of its foreign type"):
        val options: Foreign of "ShapeOptions" from WebIdl = Foreign["ShapeOptions", WebIdl]
        val color: Foreign of "string" from WebIdl = options.color
        color.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "color"
          case _                                   => false

      test(m"a constructor is read apart from the members of its type"):
        val source = "interface Play { constructor(DOMString title, optional long acts); };"
        WebIdl.Dialect.constructors(source).at("Play").let: prototype =>
          (prototype.parameters.let(_.map(_.text)), prototype.result.text, prototype.optional)
      . assert(_ == (List("string", "s32"), "Play", 1))

      test(m"a type with no constructor has none"):
        WebIdl.Dialect.constructors("interface Play { attribute DOMString title; };").at("Play")
        . absent
      . assert(_ == true)

      test(m"the last arguments of an operation which may be left out are counted"):
        val source =
          "interface Play { undefined stage(optional long act, long scene, optional long line); };"

        WebIdl.Dialect.parse(source).at("Play").let(_.at("stage")).let(_.optional)
      . assert(_ == 1)

      test(m"a default value which is a fraction is passed over"):
        val source = "dictionary Storm { double thunder = 0.5; long lightning = 3; };"
        WebIdl.Dialect.parse(source).at("Storm").let(_.at("lightning")).let(_.result.text)
      . assert(_ == "s32")

      test(m"the prototypes of an overloaded operation are kept together"):
        val source =
          "interface Play { undefined stage(long act); undefined stage(DOMString scene); };"

        WebIdl.Dialect.parse(source).at("Play").let(_.at("stage")).let: prototype =>
          (prototype :: prototype.alternatives).map(_.parameters.let(_.map(_.text)))
      . assert(_ == List(List("s32"), List("string")))

      test(m"the static members of an interface are those of its object"):
        val source = "interface Play { static Play revive(); attribute DOMString title; };"
        val types = WebIdl.Dialect.parse(source)
        (types.at("Play").let(_.at("revive")).absent, types.at("typeof Play").absent)
      . assert(_ == (true, false))

      test(m"an indexed getter is how a value of an interface is indexed"):
        val source = "interface Cast { getter Player? item(unsigned long index); };"
        WebIdl.Dialect.parse(source).at("Cast").let(_.at(Dialect.Index)).let(_.result.text)
      . assert(_ == "Player|null")

      test(m"a special operation with a name is an operation of that name"):
        val source =
          """
            interface Storage {
              getter DOMString? getItem(DOMString key);
              setter undefined setItem(DOMString key, DOMString value);
              deleter undefined removeItem(DOMString key);
              undefined clear();
            };
          """

        val storage = WebIdl.Dialect.parse(source).at("Storage")

        List("getItem", "setItem", "removeItem", "clear").map: name =>
          storage.let(_.at(name)).let(_.result.text).or("absent")
      . assert(_ == List("string|null", "undefined", "undefined", "undefined"))

      test(m"a getter by name is not how a value is indexed"):
        val source = "interface Storage { getter DOMString? getItem(DOMString key); };"
        WebIdl.Dialect.parse(source).at("Storage").let(_.at(Dialect.Index)).absent
      . assert(_ == true)

      test(m"a special operation without a name is no operation"):
        val source = "interface Cast { getter Player (DOMString name); undefined exit(); };"
        WebIdl.Dialect.parse(source).at("Cast").let(_.size)
      . assert(_ == 1)

      test(m"an interface is found in the scopes it is exposed in"):
        val source = "[Exposed=(Window,Worker)] interface Play {}; dictionary Scene {};"
        val scopes = WebIdl.Dialect.exposure(source)
        (scopes.at("Play"), scopes.at("Scene").absent)
      . assert(_ == (List("Window", "Worker"), true))

      test(m"a dictionary requires the members those it inherits from do"):
        val source =
          """
            dictionary Scene { required long act; long scene; };
            dictionary Speech : Scene { required DOMString line; DOMString aside; };
          """

        WebIdl.Dialect.records(source).at("Speech")
      . assert(_ == List("line", "act"))

      test(m"the length of a sequence is read as a number"):
        val length: Foreign of "u32" from WebIdl = shape.labels().length
        length.expr
      . assert:
          case Foreign.Expression.Select(_, member, owner) =>
            member == "length" && owner == "sequence"

          case _ =>
            false

      test(m"a sequence is indexed by a number which is not a constant"):
        val index: Int = "sea".length
        val label: Foreign of "string" from WebIdl = shape.labels()(index)
        label.expr
      . assert:
          case Foreign.Expression.Index(_, Foreign.Expression.Literal(index: Int)) => index == 3
          case _                                                                   => false

      test(m"a sequence is indexed by an ordinal"):
        val label: Foreign of "string" from WebIdl = shape.labels()(Ter)
        label.expr
      . assert:
          case Foreign.Expression.Index(_, Foreign.Expression.Literal(index: Int)) => index == 2
          case _                                                                   => false

      test(m"a sequence has no member but its length"):
        demilitarize(shape.labels().size).map(_.message)
      . assert:
          _ == List("a foreign sequence has a length, and is indexed, but has no member size")

      test(m"a call whose result has no type is a compile error"):
        demilitarize(shape.area.call()).map(_.message).map(_.cut(";").head)
      . assert(_ == List("the type of what call yields is not known here"))

      test(m"a call whose expected type is its only type is a compile error"):
        demilitarize:
          val area: Int = shape.area.call()

        . map(_.message).map(_.cut(";").head)
      . assert(_ == List("the type of what call yields is not known here"))

      test(m"passing a WebIDL argument of the wrong foreign type is a compile error"):
        demilitarize(shape.scale("large")).map(_.message)
      . assert(_ == List("scale expects an argument of foreign type f64"))

    suite(m"WebIDL (real DOM from webref)"):
      val node: Foreign of "Node" from WebIdlDom = Foreign["Node", WebIdlDom]
      val element: Foreign of "HTMLElement" from WebIdlDom = Foreign["HTMLElement", WebIdlDom]

      test(m"a DOM attribute is read as a field of its foreign type"):
        val nodeName: Foreign of "string" from WebIdlDom = node.nodeName
        nodeName.expr
      . assert(sketch(_) == "Node.nodeName:Node")

      test(m"`unsigned short` canonicalises to `u16`"):
        val nodeType: Foreign of "u16" from WebIdlDom = node.nodeType
        nodeType.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "nodeType"
          case _                                   => false

      test(m"an inherited attribute resolves up the chain (HTMLElement → Element)"):
        val tagName: Foreign of "string" from WebIdlDom = element.tagName
        tagName.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "tagName"
          case _                                   => false

      test(m"a member inherited from the root (HTMLElement → … → Node) resolves"):
        val nodeName: Foreign of "string" from WebIdlDom = element.nodeName
        nodeName.expr
      . assert:
          case Foreign.Expression.Select(_, m, _) => m == "nodeName"
          case _                                   => false

      test(m"an operation inherited from EventTarget resolves on HTMLElement"):
        val dispatched: Foreign of "boolean" from WebIdlDom =
          element.dispatchEvent(Foreign["Event", WebIdlDom])

        dispatched.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 =>
            m == "dispatchEvent"

          case _ =>
            false

      test(m"an inherited operation is typed by its result"):
        val appended: Foreign of "Node" from WebIdlDom = node.appendChild(Foreign["Node", WebIdlDom])
        appended.expr
      . assert:
          case Foreign.Expression.Apply(Foreign.Expression.Select(_, m, _), args__) if args__.length == 1 =>
            m == "appendChild"

          case _ =>
            false

      test(m"passing a DOM argument of the wrong foreign type is a compile error"):
        demilitarize(node.appendChild(Foreign["Event", WebIdlDom])).map(_.message)
      . assert(_ == List("appendChild expects an argument of foreign type Node"))

    // The end-to-end dynamic-completions route: Harlequin's typechecked pipeline finds the
    // `Foreign` companion through `Completable`, which enumerates the receiver's foreign type's
    // members from the definitions resource recorded in its `Locus` refinement. The highlighted
    // snippet compiles against this test module's own classes, so the fixture `Interface` givens
    // above are importable by name.
    suite(m"Dynamic completions"):
      given Scalac[3.8, Toolchain.Universe.Classfile] = Scalac[3.8](Nil)
      given LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      import highlighting.typecheckedScala

      def completionsAt(source: Text): List[prophesy.Completion] =
        Scala.highlight(source, caret = source.length.z).completions.lay(Nil)(_.items)

      val header = "import xenophile.*\nimport xenophile.tsInterface\n"

      test(m"a partial member on a Foreign receiver completes from the definitions"):
        completionsAt(t"${header}val play = Foreign[\"Play\", Typescript]\nval x = play.sc")
        . map(_.name)
      . assert(_ == List("scene", "script"))

      test(m"a method member completes as a method with its signature"):
        completionsAt(t"${header}val play = Foreign[\"Play\", Typescript]\nval x = play.gre")
      . assert: items =>
          items.map { item => (item.name, item.kind) } ==
            List(("greet", prophesy.Completion.Kind.Method))

      test(m"completion works on a navigated (non-root) receiver"):
        completionsAt(t"${header}val play = Foreign[\"Play\", Typescript]\nval x = play.scene.pl")
        . map(_.name)
      . assert(_ == List("play"))

    typescriptParserTests()

  def typescriptParserTests(): Unit =
    import strategies.throwUnsafely

    def declarations(source: Text): List[Typescript.Declaration] = Typescript.Parser.parse(source)

    def names(source: Text): List[Text] = declarations(source).map(_.key)

    def members(source: Text): List[Text] =
      declarations(source).bind(_.declaredMembers.to[List]).map(_.selector)

    // Every construct below was dropped whole, or silently misread, by the grammar this
    // replaced; each test names the shape rather than the mechanism.

    test(m"a generic interface is read, not dropped"):
      names("interface Box<T> { value: T; }")
    . assert(_ == List("Box"))

    test(m"an interface's extends clause is recorded"):
      declarations("interface A { x: number; }\ninterface B extends A { y: number; }")
      . sift[Typescript.Declaration.Interface]
      . bind(_.extending.map(_.text))
    . assert(_ == List("A"))

    test(m"a type alias is a declaration"):
      names("type Id = string | number;")
    . assert(_ == List("Id"))

    test(m"a class, an enum, a function and a const are declarations"):
      names("""|declare class C { m(): void; }
                |declare enum E { A, B }
                |declare function f(x: number): string;
                |declare const k: number;
                |""".stripMargin)
    . assert(_ == List("C", "E", "f", "k"))

    test(m"a namespace qualifies the declarations it encloses"):
      names("declare namespace a { namespace b { interface X { y: number; } } }")
    . assert(_ == List("a.b.X"))

    test(m"only exported declarations are exported in a module"):
      declarations("export interface A { x: number; }\ninterface B { y: number; }").stdlib
      . map { declaration => (declaration.key, declaration.exported) }
    . assert(_ == scala.List(("A", true), ("B", false)))

    test(m"every top-level declaration is exported in a global script"):
      declarations("interface A { x: number; }").map(_.exported)
    . assert(_ == List(true))

    test(m"a comment does not start a declaration"):
      names("// interface Ghost { x: number; }\ninterface Real { x: number; }")
    . assert(_ == List("Real"))

    test(m"a block comment is skipped entirely"):
      names("/* interface Ghost {\n x: number; } */\ninterface Real { x: number; }")
    . assert(_ == List("Real"))

    test(m"an index signature is a member of its own kind"):
      members("interface A { [key: string]: number; }")
    . assert(_ == List("[]"))

    test(m"a call signature and a construct signature are distinct members"):
      members("interface A { (x: number): string; new (y: string): A; }")
    . assert(_ == List("()", "new()"))

    test(m"a getter and a setter do not collide with a property"):
      members("interface A { get x(): number; set x(value: number); }")
    . assert(_ == List("get x", "set x"))

    test(m"overloads accumulate under one member rather than overwriting"):
      declarations("interface A { f(x: number): string; f(x: string): number; }").flatMap(_.declaredMembers.stdlib).map(_.signatures.size)
    . assert(_ == List(2))

    test(m"an inline object type does not terminate the enclosing interface"):
      members("interface A { config: { host: string; port: number }; after: number; }")
    . assert(_ == List("config", "after"))

    test(m"a function type is read as a function, not as a stray parenthesis"):
      declarations("interface A { handler: (event: string) => void; }").flatMap(_.declaredMembers.stdlib).flatMap(_.signatures.stdlib).map(_.text)
    . assert(_ == List("(event: string) => void"))

    test(m"an intersection is not truncated to its first member"):
      declarations("type T = A & B;").stdlib
      . collect { case alias: Typescript.Declaration.Alias => alias.target.text }
    . assert(_ == scala.List("A & B"))

    test(m"a tuple type is read"):
      declarations("type T = [string, number];").stdlib
      . collect { case alias: Typescript.Declaration.Alias => alias.target.text }
    . assert(_ == scala.List("[string, number]"))

    test(m"a string literal type keeps its value and is not confused with a name"):
      declarations("""type T = "a" | "b";""").stdlib
      . collect { case alias: Typescript.Declaration.Alias => alias.target.text }
    . assert(_ == scala.List("a | b"))

    test(m"a negative numeric literal type keeps its sign"):
      declarations("type T = -1;").stdlib
      . collect { case alias: Typescript.Declaration.Alias => alias.target.text }
    . assert(_ == scala.List("-1"))

    test(m"a nested array type is read to the right depth"):
      declarations("type T = string[][];").stdlib
      . collect { case alias: Typescript.Declaration.Alias => alias.target.text }
    . assert(_ == scala.List("string[][]"))

    test(m"a type predicate is read"):
      declarations("declare function isPlay(x: unknown): x is Play;").stdlib
      . collect { case function: Typescript.Declaration.Function => function }
      . flatMap(_.signatures.stdlib).map(_.text)
    . assert(_ == scala.List("(x: unknown) => x is Play"))

    test(m"a rest parameter is marked as such"):
      declarations("declare function f(...args: string[]): void;").stdlib
      . collect { case function: Typescript.Declaration.Function => function }
      . flatMap(_.signatures.stdlib)
      . collect { case Typescript.Type.Function(parameters, _, _, _) => parameters.map(_.rest) }
    . assert(_ == scala.List(List(true)))

    // Constructs outside the grammar are refused, never approximated. This is the property the
    // discipline depends on: a declaration file read as a smaller contract than it declares
    // would make every claim computed from it unsound.

    def refuses(source: Text): Optional[Typescript.Error.Reason] =
      import errorDiagnostics.stackTracesDiagnostics
      capture[Typescript.Error](Typescript.Parser.parse(source)).reason

    test(m"a conditional type is refused"):
      refuses("type T<A> = A extends string ? number : boolean;")
    . assert(_ == Typescript.Error.Reason.Unsupported("a conditional type"))

    test(m"a template literal type is refused"):
      refuses(t"type T = `a${'$'}{B}c`;")
    . assert(_ == Typescript.Error.Reason.Unsupported("a template literal type"))

    test(m"an infer binder is refused"):
      refuses("type T<A> = Array<infer B>;")
    . assert(_ == Typescript.Error.Reason.Unsupported("an `infer` binder"))

    test(m"a mapped type is refused under its own name"):
      refuses("interface A { [K in B]: number; }")
    . assert(_ == Typescript.Error.Reason.Unsupported("a mapped type"))

    test(m"an unterminated string literal is a syntax error"):
      refuses("""type T = "unterminated;""").let:
        case Typescript.Error.Reason.Syntax(_, _) => true
        case _                                   => false
    . assert(_ == true)

    test(m"a duplicated class declaration is refused"):
      refuses("declare class A {}\ndeclare class A {}")
    . assert(_ == Typescript.Error.Reason.Duplicate("A"))

    test(m"interfaces merge, so a repeated interface name is accepted"):
      names("interface A { x: number; }\ninterface A { y: number; }")
    . assert(_ == List("A", "A"))

    // The dialect projection, which the foreign-function macro reads.

    test(m"the dialect resolves a member inherited through extends"):
      Typescript.Dialect.parse("interface A { x: number; }\ninterface B extends A { y: number; }")
      . at("B").lay(scala.Nil) { members => members.stdlib.keys.toList }
      . sorted
    . assert(_ == scala.List("x", "y"))

    test(m"the dialect reads a generic interface the old grammar dropped"):
      Typescript.Dialect.parse("interface Box<T> { value: T; }")
      . at("Box").lay(scala.Nil) { members => members.stdlib.keys.toList }
    . assert(_ == scala.List("value"))
