# A filter of case classes

An element enters a Bloom filter through its `Discernible`, and a case class derives one from
its fields. A filter of a new type therefore needs one word written for that type.

```scala fuel
compile
frame
  label A filter of text
  code
      val seen = BloomFilter[Text](100, 0.001) + t"Exit, pursued by a bear"
frame
  label A filter of a type of its own
  highlight derives Discernible  hashed and compared through its three fields
  code
      case class Exit(act: Int, scene: Int, role: Text) derives Discernible

      val seen = BloomFilter[Exit](100, 0.001) + Exit(3, 3, t"Antigonus")
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(seen.hits(Exit(3, 3, t"Antigonus")).inspect)
Out.println(seen.hits(Exit(3, 3, t"Bear")).inspect)
```

[Keys told apart another way](../../soundness/modules/collections.md#keys-told-apart-another-way)
explains what a `Discernible` is, and why its hash cannot disagree with its equality.
