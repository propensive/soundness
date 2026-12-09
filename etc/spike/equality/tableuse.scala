package scratch

import Tables.*
import scala.caps

// --- should compile ---
case class Holder(name: String, entries: Frozen[String, Int])          // immutable in a record
def covariant(map: Frozen[String, Int]): Frozen[String, Any] = map
def pureUse(map: Frozen[String, Int]): () -> Int = () => map.size      // captured by a pure function
val shared: Frozen[String, Int] | Null = null                           // in a union, in a global

def build(): Frozen[String, Int] =
  val fluid: Table[String, Int]^ = Table.allocate[String, Int]
  fluid.put("one", 1)
  fluid.put("two", 2)
  Table.freeze(fluid)

final class Registry extends caps.Mutable:                               // a long-lived mutable table in a field
  private val table: Table[String, Int]^ = Table.allocate[String, Int]
  update def register(name: String, value: Int): Unit = table.put(name, value)
  def lookup(name: String): Int | Null = table.get(name)

def reader(fluid: Table[String, Int]): Int = fluid.size                 // a read-only view reads
