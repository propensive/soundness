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

import java.io as ji
import java.net as jn
import java.util as ju

import scala.caps

import anticipation.*
import gossamer.*
import prepositional.*
import rudiments.*
import serpentine.*
import vacuous.*

// The JVM half of the classpath model: everything that needs `java.net.URL`, `URLClassLoader` or
// `ServiceLoader`, which Scala Native's javalib does not have (and `nscplugin` rejects
// `ServiceLoader.load` with a runtime `Class`). On Scala Native a program's classpath is linked
// into its binary, so there is nothing to load; `Classloader#resource` and the `cp"…"` resources
// work there through the javalib's embedded resources.

extension (classloader: Classloader)
  // Building a `Classpath` from a `URLClassLoader` produces a galilei-backed `LocalClasspath`, so
  // `classpath` lives in `hellenism.jvm` (as an extension); `urlClassloader` is exposed to it.
  private[hellenism] def urlClassloader: Optional[jn.URLClassLoader] = classloader.java match
    case java: jn.URLClassLoader => java
    case _                       => classloader.parent.let(_.urlClassloader)

extension (entry: Classpath.Entry)
  def javaUrl: jn.URL = entry match
    case Classpath.Entry.Directory(path) => ji.File(path.s).toURI.nn.toURL.nn
    case Classpath.Entry.Jar(path)       => ji.File(path.s).toURI.nn.toURL.nn
    case Classpath.Entry.Url(url)        => jn.URI(url.s).toURL().nn
    case Classpath.Entry.JavaRuntime     => jn.URI("jrt:/").toURL().nn

extension (classRef: hellenism.internal.ClassRef)
  def classpathEntry: Optional[Classpath.Entry] =
    Loaders.entry(classRef.getProtectionDomain.nn.getCodeSource.nn.getLocation.nn)

extension (classloader: Classloader)
  // A classloader which defines the classes of some packages afresh, from the bytes this
  // classloader serves as resources, and takes every other class from `parent`. It is how code
  // which must be linked against what `parent` holds, rather than against what this classloader
  // holds under the same names, is moved there: a compiler's driver into the classloader of the
  // compiler it drives, say; or how a part of a program is given a copy of its own, apart from
  // the rest, when the whole program is one JAR. The packages' classes are preferred to any
  // `parent` has under the same names, and are read as they are first needed, so the classes
  // the compiler made of a package's lambdas and anonymous classes need not be listed. A
  // resource in one of the packages comes with it, and so do those named in `resources`; no
  // other resource of this classloader is visible.
  def transplant(packages: List[Text], parent: Classloader, resources: List[Text] = Nil)
  :   Classloader =

    val prefixes: ju.ArrayList[String] = ju.ArrayList()
    packages.each { name => prefixes.add(name.s+".") }
    val named: ju.ArrayList[String] = ju.ArrayList()
    resources.each { name => named.add(name.s) }

    new Classloader
      ( Loaders.transplantClassloader(classloader.java, prefixes, named, parent.java) )

extension (classpath: Classpath)
  def classloader
    ( delegation: Classloader.Delegation,
      parent: Classloader = classloaders.platformClassloader )
  :   Classloader =

    new Classloader
      ( Loaders.delegatingClassloader(Loaders.array(classpath), parent.java, delegation) )

  inline def services[service]: Set[service] =
    Loaders.servicesFor[service](classpath, reflectClass[service])

// Classes and resources held in memory, by their paths on a classpath: `Classpath / "verona" /
// "Juliet.class"` for the class `verona.Juliet`, and any other path for a resource. It is what a
// compiler which writes no files produces, and a classloader is built over it as one is built
// over a classpath, with the same choice of delegation, so running freshly compiled code needs
// no subclass of `java.lang.ClassLoader`. The parent is always named: code which was compiled a
// moment ago was compiled against something, and the platform's own classes are rarely all of it.
// The map is of any type of path on the classpath, since a `Map` is invariant in its keys, and
// the paths of a map written out as literals have their names in their types.
extension [path <: Path on Classpath](entries: Map[path, Data])
  def classloader(delegation: Classloader.Delegation, parent: Classloader): Classloader =

    val bytes: ju.HashMap[String, Data] = ju.HashMap()
    entries.each: (path, data) => bytes.put(path.encode.s, data)

    new Classloader(Loaders.memoryClassloader(bytes, parent.java, delegation))

private[hellenism] object Loaders:
  // The entry a `URLClassLoader` URL denotes, or `Unset` for a protocol the model has no case for.
  def entry(url: jn.URL): Optional[Classpath.Entry] = url.getProtocol.nn.tt match
    case t"jrt"             => Classpath.Entry.JavaRuntime
    case t"http" | t"https" => Classpath.Entry.Url(url.toExternalForm.nn.tt)

    case t"file" =>
      val path: Text = url.getPath.nn.tt
      if path.ends(t"/") then Classpath.Entry.Directory(path) else Classpath.Entry.Jar(path)

    case _ =>
      Unset

  // The Java runtime is omitted: a `jrt:/` URL means nothing to a `URLClassLoader`, and the
  // platform loader, at the root of every parent chain, supplies the JDK's classes anyway.
  def array(classpath: Classpath): scala.Array[jn.URL | Null] =
    val urls: List[jn.URL] = classpath.entries.flatMap:
      case Classpath.Entry.JavaRuntime => Nil
      case other                       => List(other.javaUrl)

    // `scala.Array.from` demands an `IterableOnce`, which the opaque `List` is not.
    scala.Array.from(urls.stdlib)

  def servicesFor[service](classpath: Classpath, cls: Class[service]): Set[service] =
    val parent = Optional(cls.getClassLoader).or(ClassLoader.getSystemClassLoader.nn)

    val entryUrls: List[jn.URL] = classpath.entries.flatMap:
      case Classpath.Entry.JavaRuntime => Nil
      case other                       => List(other.javaUrl)

    // `scala.Array.from` demands an `IterableOnce`, which the opaque `List` is not.
    val urls: scala.Array[jn.URL | Null] = scala.Array.from(entryUrls.stdlib)

    val loader = jn.URLClassLoader(urls, parent)
    val seen = scala.collection.mutable.Set.empty[Class[?]]
    val result = scala.collection.mutable.Set.empty[service]

    ju.ServiceLoader.load(cls, loader).nn.stream.nn.forEach: provider =>
      val provider0 = provider.nn
      if seen.add(provider0.`type`.nn) then result += provider0.get.nn

    // A provider is one object, and one is loaded for each class.
    given providers: (service is Discernible) =
      scala.Universal.cast[service is Discernible](proscenium.equalities.identityEquality[AnyRef])

    result.to(Set)

  // Defined here, rather than inline in `classloader`, so the anonymous
  // `URLClassLoader` subclass carries no outer reference to a `Classpath` instance and so
  // does not spuriously capture it under capture checking.
  private[hellenism] def delegatingClassloader
    ( urls: scala.Array[jn.URL | Null], parent: ClassLoader, delegation: Classloader.Delegation )
  :   jn.URLClassLoader =

    // The loader's only capture is the read view of the freshly-built URL array, laundered
    // here.
    // [java-boundary] uRL array passed to Java URLClassLoader
    scala.caps.unsafe.unsafeAssumePure:
      delegation match
        case Classloader.Delegation.Deferential => new jn.URLClassLoader(urls, parent)

        // Child-first delegation must still honour the `ClassLoader` contract: consult
        // `findLoadedClass` under the per-name loading lock before defining. Without the
        // check, a second request for an already-loaded class — or two threads racing on the
        // same name, as concurrent test workers routinely do — reaches `defineClass` twice and
        // dies with a `LinkageError: attempted duplicate class definition`.
        case Classloader.Delegation.Preferential =>
          new jn.URLClassLoader(urls, parent):
            override def loadClass(name: String | Null, resolve: Boolean): Class[?] | Null =
              Universal.synchronized(getClassLoadingLock(name).nn):
                val loaded = findLoadedClass(name)

                if loaded != null then
                  if resolve then resolveClass(loaded)
                  loaded
                else
                  try findClass(name) catch case error: ClassNotFoundException =>
                    super.loadClass(name, resolve)

  // Defined here for the reason `delegatingClassloader` is. Each prefix ends in a dot. A name
  // under one is never asked of the parent; it is defined under the per-name lock, once, as the
  // `ClassLoader` contract requires of a loader which does not delegate first.
  private[hellenism] def transplantClassloader
    ( source:    ClassLoader,
      prefixes:  ju.ArrayList[String],
      named:     ju.ArrayList[String],
      parent:    ClassLoader )
  :   ClassLoader =

    new ClassLoader(parent):
      private def transplanted(name: String): Boolean =
        prefixes.stream.nn.anyMatch(name.startsWith(_))

      // A resource is one of the packages' if its path, read as a name, is.
      private def served(name: String): Boolean =
        named.contains(name) || transplanted(name.replace('/', '.').nn)

      override def loadClass(name: String | Null, resolve: Boolean): Class[?] | Null =
        if !transplanted(name.nn) then super.loadClass(name, resolve)
        else Universal.synchronized(getClassLoadingLock(name).nn):
          val loaded = findLoadedClass(name)
          val found = if loaded != null then loaded else findClass(name)
          if resolve then resolveClass(found)
          found

      // `ClassNotFoundException` is the contract of `findClass`, which `loadClass` relies on.
      override protected def findClass(name: String | Null): Class[?] | Null =
        import scala.unsafeExceptions.canThrowAny

        val stream =
          if !transplanted(name.nn) then null
          else source.getResourceAsStream(name.nn.replace('.', '/').nn+".class")

        if stream == null then throw ClassNotFoundException(name) else
          // Copied through a buffer, so that the `try` yields a count and no array.
          val buffer = ji.ByteArrayOutputStream()
          try stream.transferTo(buffer) finally stream.close()
          defineClass(name, buffer.toByteArray, 0, buffer.size)

      override protected def findResource(name: String | Null): jn.URL | Null =
        if served(name.nn) then source.getResource(name) else null

      override protected def findResources(name: String | Null)
      :   ju.Enumeration[jn.URL] | Null =

        val url = findResource(name)

        if url == null then ju.Collections.emptyEnumeration[jn.URL]()
        else ju.Collections.enumeration(ju.List.of(url))

  // A URL which reads bytes held in memory. The protocol has no registered handler, so the URL
  // carries its own, and it can be opened only through that: by `getResourceAsStream`, by a
  // `ServiceLoader` reading `META-INF/services`, or by anything else which is handed the URL.
  // The constructor which takes a handler is deprecated since Java 20 in favour of `URL.of`,
  // which older JVMs do not have.
  @scala.annotation.nowarn("cat=deprecation")
  private def memoryUrl(name: String, content: Data): jn.URL =
    val handler: jn.URLStreamHandler = new jn.URLStreamHandler:
      protected def openConnection(url: jn.URL | Null): jn.URLConnection =
        new jn.URLConnection(url):
          def connect(): Unit = ()
          // [java-boundary] frozen bytes read, never written, by a ByteArrayInputStream
          override def getInputStream(): ji.InputStream =
            ji.ByteArrayInputStream(Array.unsafeJvm(content))

          override def getContentLengthLong(): Long = content.length.toLong

    new jn.URL("memory", null, -1, "/"+name, handler)

  // Defined here for the reason `delegatingClassloader` is: so that the anonymous subclass has
  // no outer reference. A class is defined from the entry at its binary name's path, and every
  // entry is a resource at its own path.
  private[hellenism] def memoryClassloader
    ( entries:    ju.HashMap[String, Data],
      parent:     ClassLoader,
      delegation: Classloader.Delegation )
  :   ClassLoader =

    new ClassLoader(parent):
      private val preferential: Boolean = delegation == Classloader.Delegation.Preferential

      // `ClassNotFoundException` is the contract of `findClass`, which `loadClass` relies on.
      override protected def findClass(name: String | Null): Class[?] | Null =
        import scala.unsafeExceptions.canThrowAny
        val content = entries.get(name.nn.replace('.', '/').nn+".class")

        // [java-boundary] frozen bytes read, never written, by defineClass
        if content == null then throw ClassNotFoundException(name)
        else defineClass(name, Array.unsafeJvm(content), 0, content.length)

      override protected def findResource(name: String | Null): jn.URL | Null =
        val content = entries.get(name)
        if content == null then null else memoryUrl(name.nn, content)

      override protected def findResources(name: String | Null)
      :   ju.Enumeration[jn.URL] | Null =

        val url = findResource(name)

        if url == null then ju.Collections.emptyEnumeration[jn.URL]()
        else ju.Collections.enumeration(ju.List.of(url))

      // As for a preferential classloader over a classpath: its own entries first, under the
      // per-name loading lock and after `findLoadedClass`, so that a class is defined once.
      override def loadClass(name: String | Null, resolve: Boolean): Class[?] | Null =
        if !preferential then super.loadClass(name, resolve) else
          Universal.synchronized(getClassLoadingLock(name).nn):
            val loaded = findLoadedClass(name)

            if loaded != null then
              if resolve then resolveClass(loaded)
              loaded
            else
              try findClass(name) catch case error: ClassNotFoundException =>
                super.loadClass(name, resolve)

      override def getResource(name: String | Null): jn.URL | Null =
        if !preferential then super.getResource(name) else
          val own = findResource(name)
          if own != null then own else super.getResource(name)
