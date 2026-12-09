package scratch

import Tables.*

def writeThroughReader(fluid: Table[String, Int]): Unit = fluid.put("x", 1)          // E1: not exclusive

def useAfterFreeze(): Int =
  val fluid: Table[String, Int]^ = Table.allocate[String, Int]
  val frozen = Table.freeze(fluid)
  fluid.put("late", 3)                                                               // E2: consumed
  frozen.size

def writeWhileIterating(fluid: Table[String, Int]^): Unit =
  fluid.each { (key, value) => fluid.put(key, value + 1) }                           // E3: aliased writer

def twoWriters(fluid: Table[String, Int]^): Unit =
  def both(a: Table[String, Int]^, b: Table[String, Int]^): Unit = ()
  both(fluid, fluid)                                                              // E4: aliased

def escape(fluid: Table[String, Int]^): () -> Unit = () => fluid.put("x", 1)         // E5: captured by pure

case class Bad(table: Table[String, Int]^)                                        // E6?: mutable in a record


def compare(a: Table[String, Int]^, b: Table[String, Int]^): Boolean = a == b     // E8: no equality
