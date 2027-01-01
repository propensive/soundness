package platformtests

import scala.collection.immutable as sci
import scala.quoted.*

import probably.*

// The suites which are linked into a program: those of the modules its own module includes.
// Each of those modules has an index of its suites, which probably's plugin wrote as it was
// compiled (`META-INF/services/probably.Suite`), and which fume reads to find the suites of a
// JVM classpath. This reads the same indexes as the program is compiled, from the classpath it
// is compiled against, so that no list of suites is kept by hand: the last one that was had
// drifted from the suites there were.
object Roster:
  inline def suites: sci.List[Suite[?]] = ${indexed}

  private val index: String = "META-INF/services/probably.Suite"

  def indexed(using Quotes): Expr[sci.List[Suite[?]]] =
    import quotes.reflect.*

    var names: sci.TreeSet[String] = sci.TreeSet()
    val resources = scala.Universal.getClass(this).getClassLoader.nn.getResources(index).nn

    while resources.hasMoreElements do
      val stream = resources.nextElement().nn.openStream().nn

      try
        Primitive.split(String(stream.readAllBytes(), "UTF-8"), "\n").foreach: line =>
          val name: String = Primitive.trim(line.nn)
          if !name.isEmpty && !Primitive.startsWith(name, "#") then names += name
      finally stream.close()

    val suites: sci.List[Expr[Suite[?]]] =
      names.toList.map: name =>
        Ref(Symbol.requiredModule(name)).asExprOf[Suite[?]]

    '{sci.List[Suite[?]](${Varargs(suites)}*)}
