package scratch

import Tables.*
import scala.collection.immutable as sci

object TableBench:
  def time(name: String, iterations: Int)(body: => Int): Unit =
    var sink = 0
    var round = 0
    while round < 6 do                       // warm up
      var i = 0
      while i < iterations do { sink += body; i += 1 }
      round += 1
    val start = System.nanoTime
    var i = 0
    while i < iterations do { sink += body; i += 1 }
    val nanos = (System.nanoTime - start).toDouble/iterations
    scala.Predef.println(f"$name%-34s $nanos%10.1f ns/op   ($sink)")

  def main(args: scala.Array[String]): Unit =
    for size <- scala.List(8, 64, 1024) do
      val names = scala.Array.tabulate(size)(i => "key-"+i)
      val probes = scala.Array.tabulate(size)(i => new String("key-"+i))   // unequal identity
      val iterations = 4000000/size

      def table(): Frozen[String, Integer] =
        val fluid: Table[String, Integer]^ = Table.allocate[String, Integer]
        var i = 0
        while i < size do { fluid.put(names(i), Integer.valueOf(i).nn); i += 1 }
        Table.freeze(fluid)

      def champ(): sci.HashMap[String, Integer] =
        var map = sci.HashMap.empty[String, Integer]
        var i = 0
        while i < size do { map = map.updated(names(i), Integer.valueOf(i).nn); i += 1 }
        map

      def builder(): sci.Map[String, Integer] =
        val builder = sci.HashMap.newBuilder[String, Integer]
        var i = 0
        while i < size do { builder.addOne((names(i), Integer.valueOf(i).nn)); i += 1 }
        builder.result()

      val frozen = table()
      val hashMap = champ()
      scala.Predef.println(s"--- $size entries")
      time(s"build   table", iterations)(table().size)
      time(s"build   HashMap (updated)", iterations)(champ().size)
      time(s"build   HashMap (builder)", iterations)(builder().size)
      time(s"read    table (all keys)", iterations):
        var sum = 0; var i = 0
        while i < size do { sum += frozen(probes(i)).nn.intValue; i += 1 }
        sum
      time(s"read    HashMap (all keys)", iterations):
        var sum = 0; var i = 0
        while i < size do { sum += hashMap(probes(i)).intValue; i += 1 }
        sum
      time(s"edit    table (copy-on-write)", iterations*size/4)(frozen.updated("extra", Integer.valueOf(1).nn).size)
      time(s"edit    HashMap (updated)", iterations*size/4)(hashMap.updated("extra", Integer.valueOf(1).nn).size)
