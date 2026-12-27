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
package anticipation

import java.nio.charset.StandardCharsets

import scala.caps
import scala.compiletime.*
import scala.reflect.*
import scala.util.*

import prepositional.*
import symbolism.*

object internal:
  into opaque type Text <: Matchable & caps.Pure = String & caps.Pure

  // A value which is either a text or a string: the two are the same at runtime, and are
  // compared as the string either is. It is inherited by `Text`'s companion, so that the
  // instance for a text alone is preferred to it wherever both would serve.
  trait TextOrString:
    given stringOrText: ((String | Text) is Discernible) =
      scala.Universal.cast[(String | Text) is Discernible](Discernible.string)

    // A character or a text, each by its own equality, and never one equal to the other.
    given charOrText: ((Char | Text) is Discernible) =
      scala.Universal.cast[(Char | Text) is Discernible](proscenium.Equatable.Universal)

  object Text extends TextOrString:
    given switchable: (Text is Switchable) = anticipation.TextSwitchable

    // The tag of a text, which is the prelude's tag of a string: a text is a string at
    // runtime. Without it the compiler writes a lookup, `ClassTag.apply(classOf[String])`,
    // wherever an array or a scroll of texts is made: a read of a weakly-held cache for every
    // one, which takes a lock for each on JDK 25.0.0 and 25.0.1, so that several threads
    // making arrays of texts wait on one another (#2919).
    given classTag: ClassTag[Text] = Universal.cast[ClassTag[Text]](proscenium.stringClassTag)

    // `caps.Pure` is an erased marker, so `Text` still erases to `String`; this cast is a
    // runtime no-op that lets the capture checker treat `Text` as a pure type.
    private inline def make(string: String): Text = Universal.cast[Text](string)

    def apply(string: String): Text = make(string)
    def apply(chars: Array[Char]^{}): Text = make(String(Universal.cast[scala.Array[Char]](chars)))

    def apply(bytes: Array[Byte]^{}): Text =
      make(String(Universal.cast[scala.Array[Byte]](bytes), StandardCharsets.US_ASCII))

    // The text of a primitive value, as the JVM writes it. For a `Double` or a `Float` that is the
    // shortest decimal which reads back as exactly the value: what a machine-readable format
    // writes. Text which a person is to read comes from a `Decimalizer` instead. Scala.js and
    // Scala Native would write some of those otherwise, so `Numeral` is each platform's way
    // to the one text. Android's is its own, by the rule Java had before Java 19.
    def apply(boolean: Boolean): Text = make(String.valueOf(boolean).nn)
    def apply(byte: Byte): Text = make(String.valueOf(byte.toInt).nn)
    def apply(short: Short): Text = make(String.valueOf(short.toInt).nn)
    def apply(int: Int): Text = make(String.valueOf(int).nn)
    def apply(long: Long): Text = make(String.valueOf(long).nn)
    def apply(float: Float): Text = make(Numeral.float(float))
    def apply(double: Double): Text = make(Numeral.double(double))
    def apply(char: Char): Text = make(String.valueOf(char).nn)

    extension (text: Text) inline def s: String = Universal.cast[String](text)

    // A text is a string, and is told apart as one: by the hash code the string keeps and its
    // own `equals`, with a seeded hash that reads every character.
    given discernible: [text <: Text] => (text is Discernible) =
      scala.Universal.cast[text is Discernible](Discernible.string)

    given zeroic: Text is Zeroic:
      inline def zero: Text = "".tt

    given concatenable: [text <: Text] => text is Concatenable:
      type Self = text
      type Operand = Text
      type Result = Text

      def concat(left: text, right: Text): Text = make(left.s+right.s)

    given addableString: [text <: Text] => text is Addable:
      type Self = text
      type Operand = String
      type Result = Text

      def add(left: text, right: String): Text = (left.s+right).tt

    private def recur(text: Text, n: Int, acc: Text): Text =
      if n == 0 then acc else recur(text, n - 1, make(acc.s + text.s))

    given multiplicable: [text <: Text] => text is Multiplicable:
      type Self = Text
      type Operand = Int
      type Result = Text

      def multiply(text: Text, n: Int): Text = recur(text, n.max(0), "".tt)

    given fromString: CommandLineParser.FromString[Text] = make(_)

    // The collection-typeclass instances. These lived in murmuration until it shed its
    // dependency on this module (making the collection vocabulary available to the
    // libraries between `proscenium` and here); implicit scope finds them equally well
    // from the subject's companion. `Self` is subtype-parametric throughout, so
    // intersections like `Text & Populated` (from `occupied`) also match.
    given traversable: [text <: Text] => text is murmuration.Traversable by Char =
      text => murmuration.Iterator.from(text.s.iterator)

    given reshapable: [text <: Text]
    =>  text is murmuration.Reshapable.Stable by Char to Text =
      chars =>
        val builder = java.lang.StringBuilder()
        chars.each(builder.append(_))
        make(String(builder))

    given inclusive: Text is murmuration.Inclusive by Char =
      (text, char) => text.s.indexOf(char.toInt) >= 0

    given convertible: [self] => (traversable: self is murmuration.Traversable by Char)
    =>  self is murmuration.Convertible in Text to Text =
      self =>
        val builder = java.lang.StringBuilder()
        traversable.traverse(self).each(builder.append(_))
        make(String(builder))

    // `StringBuilder#reverse` is surrogate-pair-aware.
    given reversible: [text <: Text] => (text is murmuration.Reversible { type Result = Text }) =
      new murmuration.Reversible:
        type Self = text
        type Result = Text
        def reverse(value: text): Text = make(StringBuilder(value.s).reverse.result())

    // Whether a text begins or ends with another, by the string's own test.
    given affixable: [text <: Text] => (text is murmuration.Affixable by Text) =
      new murmuration.Affixable:
        type Self = text
        type Operand = Text
        def starts(value: text, prefix: Text): Boolean = value.s.startsWith(prefix.s)
        def ends(value: text, suffix: Text): Boolean = value.s.endsWith(suffix.s)

    given conversion: Conversion[String, Text] = make(_)

    given typeable: Typeable[Text]:
      def unapply(value: Any): Option[value.type & Text] = value.asMatchable match
        case string: String => Some(Universal.cast[value.type & Text](make(string)))
        case _              => None
