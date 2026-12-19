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
package hellenism

import soundness.*

import classloaders.threadContextClassloader
import proscenium.dysasymptotics.linearSize
import soundness.classpathSubstantiable
import logging.silentLogging

trait TestService:
  def name: Text

class TestServiceA extends TestService:
  def name: Text = t"A"

class TestServiceB extends TestService:
  def name: Text = t"B"

object Outer:
  class Nested

class Enclosing:
  class Inner

object Tests extends Suite("classpath", m"Hellenism Tests"):
  def run(): Unit =
    test(m"check that a classpath file is accessible"):
      cp"/scala/Option.class"
    . assert()

    test(m"Decode a classpath"):
      unsafely:
        t"/scala/Option.class".as[Path on Classpath]
    . assert(_ == Classpath / "scala" / "Option.class")

    test(m"a classpath resource is named by its last path segment"):
      Resource.nominable[Resource].name(cp"/scala/Option.class")
    . assert(_ == t"Option.class")

    test(m"check that a classpath file is streamable"):
      unsafely(cp"/scala/Option.class".read[Data])
    . assert(_.length > 0)

    test(m"a classpath file on the classpath exists"):
      val path: Path on Classpath = Classpath / "scala" / "Option.class"
      path.existent()
    . assert(identity(_))

    test(m"a classpath file absent from the classpath does not exist"):
      val path: Path on Classpath = Classpath / "scala" / "Missing.class"
      path.existent()
    . assert(!_)

    test(m"check that a nonexistent classpath file is an error"):
      demilitarize(cp"/missing.txt").map(_.message)
    . assert(_ == List(t"the path /missing.txt is not on the classpath"))

    test(m"check that an invalid classpath path is an error"):
      demilitarize(cp"elsinore").map(_.message)
    . assert(_ == List(t"the path elsinore is not a valid classpath path"))

    test(m"load services from META-INF/services"):
      import systems.javaBaseSystem
      val classpath = LocalClasspath.of(Classloader[Tests.type])
      classpath.services[TestService].map(_.name).to[Set]
    . assert(_ == Set(t"A", t"B"))

    suite(m"Resource reads"):
      // The result of `Classloader#apply` retains nothing, so the read may sit inside a
      // `safely` block, as a host such as fume reads a suite index (#2071).
      test(m"read a resource's bytes inside safely"):
        safely(threadContextClassloader(t"scala/Option.class")).let(_.length)
      . assert(_.let(_ > 0) == true)

      test(m"a missing resource reads as Unset"):
        threadContextClassloader(t"missing/resource.txt")
      . assert(_ == Unset)

    suite(m"Building classloaders"):
      import systems.javaBaseSystem
      val own = Classloader[Tests.type]
      val classpath = LocalClasspath.of(own)
      val name = t"hellenism.TestServiceA"
      // The bytes of a class this suite defines, as a compiler would hand them over, and a
      // resource of five bytes.
      val classfile: Data = 
        own.resource(t"hellenism/TestServiceA.class").or(panic(m"the suite's own class is read"))
      val letter: Data =
        import codepages.utf8Codepage
        t"Romeo".in[Data]

      test(m"a preferential loader defines the class afresh"):
        val loader = classpath.classloader(Classloader.Delegation.Preferential, parent = own)
        loader.on(name).let: cls =>
          Universal.eq(cls.getClassLoader, loader.java) && cls != classOf[TestServiceA]
      . assert(_ == true)

      test(m"a deferential loader defers to its parent's class"):
        val loader = classpath.classloader(Classloader.Delegation.Deferential, parent = own)
        loader.on(name).let(_ == classOf[TestServiceA])
      . assert(_ == true)

      test(m"a preferential loader over classes in memory defines the class afresh"):
        val classes = Map(Classpath / "hellenism" / "TestServiceA.class" -> classfile)
        val loader = classes.classloader(Classloader.Delegation.Preferential, own)
        loader.on(name).let: cls =>
          Universal.eq(cls.getClassLoader, loader.java) && cls != classOf[TestServiceA]
      . assert(_ == true)

      test(m"a deferential loader over classes in memory defers to its parent's class"):
        val classes = Map(Classpath / "hellenism" / "TestServiceA.class" -> classfile)
        val loader = classes.classloader(Classloader.Delegation.Deferential, own)
        loader.on(name).let(_ == classOf[TestServiceA])
      . assert(_ == true)

      test(m"a transplanted package's class is defined afresh"):
        val loader = own.transplant(List(t"hellenism"), parent = own)
        loader.on(name).let(_ != classOf[TestServiceA])
      . assert(_ == true)

      test(m"a transplanted class is defined once"):
        val loader = own.transplant(List(t"hellenism"), parent = own)
        loader.on(name) == loader.on(name)
      . assert(_ == true)

      test(m"a class outside a transplanted package is its parent's"):
        val loader = own.transplant(List(t"hellenism"), parent = own)
        loader.on(t"scala.Option").let(_ == classOf[scala.Option[?]])
      . assert(_ == true)

      test(m"a package is transplanted by its whole name"):
        val loader = own.transplant(List(t"hellen"), parent = own)
        loader.on(name).let(_ == classOf[TestServiceA])
      . assert(_ == true)

      test(m"several packages are transplanted together"):
        val loader = own.transplant(List(t"verona", t"hellenism"), parent = own)
        loader.on(name).let(_ != classOf[TestServiceA])
      . assert(_ == true)

      test(m"a transplanted package's resource comes with it"):
        val loader = own.transplant(List(t"hellenism"), classloaders.platformClassloader)
        loader.resource(t"hellenism/TestServiceA.class").let(_.length > 0)
      . assert(_ == true)

      test(m"a resource outside the transplanted packages is not visible"):
        val loader = own.transplant(List(t"hellenism"), classloaders.platformClassloader)
        loader.resource(t"scala/Option.class")
      . assert(_ == Unset)

      test(m"a named resource is visible beside the transplanted packages"):
        val resources = List(t"scala/Option.class")
        val loader = own.transplant(List(t"hellenism"), classloaders.platformClassloader, resources)
        loader.resource(t"scala/Option.class").let(_.length > 0)
      . assert(_ == true)

      test(m"a transplanted class sees only what its new parent has"):
        val loader = own.transplant(List(t"hellenism"), parent = classloaders.platformClassloader)
        val cls = loader.java.loadClass(name.s).nn
        // The Scala library is on the suite's classpath, and the platform does not have it.
        try cls.getClassLoader.nn.loadClass("scala.Option") yet false
        catch case error: ClassNotFoundException => true
      . assert(_ == true)

      test(m"a class defined from memory is defined once"):
        val classes = Map(Classpath / "hellenism" / "TestServiceA.class" -> classfile)
        val loader = classes.classloader(Classloader.Delegation.Preferential, own)
        loader.on(name) == loader.on(name)
      . assert(_ == true)

      test(m"a loader over memory reads an entry as a resource"):
        val entries = Map(Classpath / "verona" / "juliet.txt" -> letter)
        val loader = entries.classloader(Classloader.Delegation.Deferential, own)
        loader.resource(t"verona/juliet.txt").let(_.length)
      . assert(_ == 5)

      test(m"a resource in memory is read through its URL"):
        val entries = Map(Classpath / "verona" / "juliet.txt" -> letter)
        val loader = entries.classloader(Classloader.Delegation.Deferential, own)

        Optional(loader.java.getResource("verona/juliet.txt")).let: url =>
          val stream = url.openStream().nn
          try stream.readAllBytes().nn.length finally stream.close()
      . assert(_ == 5)

      test(m"a preferential loader over memory prefers its own resource"):
        val entries = Map(Classpath / "hellenism" / "TestServiceA.class" -> letter)
        val loader = entries.classloader(Classloader.Delegation.Preferential, own)
        loader.resource(t"hellenism/TestServiceA.class").let(_.length)
      . assert(_ == 5)

      test(m"a deferential loader over memory prefers its parent's resource"):
        val entries = Map(Classpath / "hellenism" / "TestServiceA.class" -> letter)
        val loader = entries.classloader(Classloader.Delegation.Deferential, own)
        loader.resource(t"hellenism/TestServiceA.class").let(_.length) == classfile.length
      . assert(_ == true)

      test(m"a built loader's parent is the chosen one"):
        classpath.classloader(Classloader.Delegation.Deferential, parent = own).parent.let(_.java)
      . assert(_.lay(false)(Universal.eq(_, own.java)))

      test(m"the platform loader is the default parent"):
        classpath.classloader(Classloader.Delegation.Preferential).parent.let(_.java)
      . assert(_.lay(false)(Universal.eq(_, ClassLoader.getPlatformClassLoader.nn)))

    suite(m"Class references"):
      test(m"a top-level class is referenced by its own class"):
        ClassRef[TestServiceA] == classOf[TestServiceA]
      . assert(_ == true)

      test(m"an object is referenced by its module class"):
        ClassRef[Outer.type].getName.nn.tt
      . assert(_ == t"hellenism.Outer$$")

      test(m"a class nested in an object is referenced by its binary name"):
        ClassRef[Outer.Nested].getName.nn.tt
      . assert(_ == t"hellenism.Outer$$Nested")

      test(m"a class nested in a class is referenced by its binary name"):
        ClassRef[Enclosing#Inner].getName.nn.tt
      . assert(_ == t"hellenism.Enclosing$$Inner")

      test(m"a type constructor is referenced by its binary name"):
        ClassRef[scala.Option].getName.nn.tt
      . assert(_ == t"scala.Option")

      test(m"a nested type's classloader is the one that loaded it"):
        Classloader[Outer.Nested].java
      . assert(Universal.eq(_, classOf[Outer.Nested].getClassLoader))

    suite(m"Entries classified by content"):
      import systems.javaBaseSystem
      import filesystemBackends.javaBaseFilesystem
      import filesystemOptions.dereferenceSymlinks
      import strategies.throwUnsafely
      import temporaryDirectories.systemTemporaryDirectory
      import codepages.utf8Codepage

      val own: LocalClasspath = LocalClasspath.of(Classloader[Tests.type])
      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val directory: Path on Local = handle.stem
        (directory / "notes.txt").write(t"not an archive")

        test(m"A directory is a Directory entry"):
          unsafely(Classpath.Entry.classify(directory))
        . check(_ == Classpath.Entry.Directory(directory.encode))

        test(m"A path that does not exist is a Directory entry which may yet be made"):
          unsafely(Classpath.Entry.classify(directory / "later"))
        . check(_ == Classpath.Entry.Directory((directory / "later").encode))

        test(m"A jar is a Jar entry, by its content"):
          val jar: Optional[Text] =
            own.entries.seek(_.path.let(_.ends(t".jar")).or(false)).let(_.path)

          jar.let: path =>
            unsafely(Classpath.Entry.classify(path.as[Path on Local])) == Classpath.Entry.Jar(path)
        . check(_ == true)

        test(m"A file that is not an archive is an error"):
          import errorDiagnostics.emptyDiagnostics
          unsafely(capture[Io.Error](Classpath.Entry.classify(directory / "notes.txt")).reason)
        . check(_ == Io.Error.Reason.InvalidData)

      test(m"An entry's path is its directory's or its jar's"):
        (Classpath.Entry.Jar(t"/x.jar").path, Classpath.Entry.Directory(t"/a/").path,
            Classpath.Entry.JavaRuntime.path)
      . assert(_ == (t"/x.jar", t"/a/", Unset))

      suite(m"The Java runtime's modules"):
        test(m"The runtime's modules include the base module"):
          Classpath.Entry.JavaRuntime.modules.has(t"java.base")
        . assert(_ == true)

        test(m"The runtime's modules are in alphabetical order"):
          import sortingAlgorithms.timsort
          val modules = Classpath.Entry.JavaRuntime.modules.map(_.s)
          modules == modules.sort
        . assert(_ == true)

        test(m"The base module exports java.lang"):
          Classpath.Entry.JavaRuntime.exports(t"java.base").has(t"java.lang")
        . assert(_ == true)

        test(m"A package exported only to named modules is not listed"):
          Classpath.Entry.JavaRuntime.exports(t"java.base").has(t"jdk.internal.misc")
        . assert(_ == false)

        test(m"A module which does not exist exports nothing"):
          Classpath.Entry.JavaRuntime.exports(t"illyria.base")
        . assert(_ == Nil)

        test(m"The classes of a package are named in full"):
          Classpath.Entry.JavaRuntime.classes(t"java.base", t"java.lang").has(t"java.lang.String")
        . assert(_ == true)

        test(m"A nested class is named as the runtime names it"):
          Classpath.Entry.JavaRuntime.classes(t"java.base", t"java.util").has(t"java.util.Map$$Entry")
        . assert(_ == true)

        test(m"A package's descriptor is not one of its classes"):
          Classpath.Entry.JavaRuntime.classes(t"java.base", t"java.lang").has(t"java.lang.package-info")
        . assert(_ == false)

        test(m"A package the module does not have has no classes"):
          Classpath.Entry.JavaRuntime.classes(t"java.base", t"illyria.court")
        . assert(_ == Nil)

        test(m"Every listed class is in the package asked for"):
          Classpath.Entry.JavaRuntime.classes(t"java.base", t"java.lang").all(_.starts(t"java.lang."))
        . assert(_ == true)

      test(m"The running classpath names the entries this suite was loaded from"):
        val running: LocalClasspath = unsafely(LocalClasspath.running(Classloader[Tests.type]))
        own.entries.all(running.entrySet.has(_))
      . assert(_ == true)

    suite(m"Native-rendering coverage"):
      val classpath = LocalClasspath(Classpath.Entry.Jar(t"/x.jar"),
                                     Classpath.Entry.Directory(t"/a/b/"))

      test(m"hellenism's types inspect natively"):
        Inspectable.fallbacks(classpath.inspect, ClassRef(classOf[String]).inspect)
      . assert(_ == Nil)

      test(m"A classpath shows its entries, separated by colons"):
        classpath.inspect
      . assert(_ == t"classpath⟨/x.jar:/a/b/⟩")

      test(m"A class reference shows the source which produces it"):
        ClassRef(classOf[String]).inspect
      . assert(_ == t"classOf[java.lang.String]")
