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
package revolution

import java.io as ji
import java.util.jar as juj

import anticipation.*
import contingency.*
import denominative.*
import digression.*
import distillate.*
import gossamer.*
import murmuration.to
import prepositional.*
import rudiments.*
import symbolism.*
import turbulence.*
import vacuous.*
import zephyrine.Credit

object Manifest:
  object Decodable:
    // As for `Encodable`: how a value is read depends on its type, whatever the attribute.
    given text: [label <: Label] => label is Decodable of Text = identity(_)

    given fqcn: [label <: Label] => (tactic: Tactic[Fqcn.Error])
    =>  ( (label is Decodable of Fqcn)^{tactic} ) =
      Fqcn(_)

    given semver: [label <: Label] => (tactic: Tactic[Semver.Error])
    =>  ( (label is Decodable of Semver)^{tactic} ) =
      _.as[Semver]

    given boolean: [label <: Label] => label is Decodable of Boolean = _.lower == t"true"

    given texts: [label <: Label] => label is Decodable of List[Text] =
      _.cut(t" ").filter(_ != t"")

  trait Decodable extends Typeclass, Topical:
    type Self <: Label

    def decoded(text: Text): Topic

  object Encodable:
    // The format has one version, so the attribute has nothing to be told.
    given manifestVersion: ("Manifest-Version" is Encodable of Unit) = _ => "1.0".tt

    // An attribute says what its value is in its own type, `Manifest.Attribute[label, topic]`, so
    // how a value is written depends on that type alone, whatever the attribute.
    given text: [label <: Label] => label is Encodable of Text = identity(_)
    given fqcn: [label <: Label] => label is Encodable of Fqcn = _.text
    given texts: [label <: Label] => label is Encodable of List[Text] = _.join(t" ")

    given semver: [label <: Label] => label is Encodable of Semver =
      Semver.encodable.encoded(_)

    given boolean: [label <: Label] => label is Encodable of Boolean =
      if _ then t"true" else t"false"

  trait Encodable extends Topical:
    type Self <: Label

    def encode(value: Topic): Text

  protected def parse[streamable: Streamable by Data over Credit](source: streamable): Manifest =
    val java = juj.Manifest(source.source[Data].inputStream)

    Manifest:
      (java.getMainAttributes.nn: _root_.java.util.Map[Object, Object]).to[List]
      . map: (key, value) => (Universal.toString(key).tt, Universal.toString(value).tt)
      . to[Map]

  given streamable: Manifest is Streamable by Data over Credit = manifest =>
    zephyrine.Stream(manifest.serialize)

  given aggregable: Manifest is Aggregable by Data = parse(_)

  def apply(entries: Manifest.Entry*): Manifest = Manifest:
    entries.map { entry => (entry.key, entry.value) }.to[Map]

  // A manifest has a few dozen entries at most, so the copy that changing one makes is accepted.
  given addable: Manifest is Addable by Manifest.Entry to Manifest = Addable: (manifest, entry) =>
    import proscenium.dysasymptotics.linearEdit
    Manifest(manifest.entries.define(entry.key, entry.value))

  given subtractable: [key <: Label, attribute <: Manifest.Attribute[key, ?]]
  =>  Manifest is Subtractable by attribute to Manifest =

    Subtractable: (manifest, attribute) =>
      // as for `addable`
      import proscenium.dysasymptotics.linearEdit
      Manifest(manifest.entries.omit(attribute.key))

  // ManifestAttribute → Manifest.Attribute
  // An attribute names the type of its value, so that a value of another type is refused as
  // that type, and what is read from a manifest has it.
  abstract class Attribute[label <: Label: ValueOf, topic]():
    type Topic = topic
    val key: Text = valueOf[label].tt

    def parse(value: Text)(using decoder: (label is Decodable of topic)^): topic =
      decoder.decoded(value)

    def apply(value: topic)(using encoder: label is Encodable of topic): Manifest.Entry =
      Manifest.Entry(key, encoder.encode(value))

    // An attribute which has only one value, as `Manifest-Version` has, is written without one.
    def apply()(using encoder: label is Encodable of Unit): Manifest.Entry =
      Manifest.Entry(key, encoder.encode(()))

  // ManifestEntry → Manifest.Entry
  case class Entry(key: Text, value: Text)

case class Manifest(entries: Map[Text, Text]):
  def apply[key <: Label](attribute: Manifest.Attribute[key, ?])
    ( using decoder: (key is Manifest.Decodable of attribute.Topic)^ )
  :   Optional[attribute.Topic] =

    entries(attribute.key).let(decoder.decoded(_))


  def serialize: Data =
    val manifest = juj.Manifest()

    entries.each: (key, value) => manifest.getMainAttributes.nn.putValue(key.s, value.s)

    // A genuine `OutputStream` sink, not a buffer: `java.util.jar.Manifest.write` writes INTO
    // the stream it is given, so `Scribe` cannot stand in for it. One of the two places where
    // `ByteArrayOutputStream` was doing what its name says.
    val out = ji.ByteArrayOutputStream()
    manifest.write(out)
    Array.unsafeFrozen(out.toByteArray().nn)
