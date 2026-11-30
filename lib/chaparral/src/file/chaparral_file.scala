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
package chaparral

import java.io as ji
import java.nio.charset as jnc
import java.nio.file as jnf
import java.nio.file.attribute as jnfa

import anticipation.*
import contingency.*
import enigmatic.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*

// A `Store` in a directory: what `maintain` needs to carry on after a restart, as files. An
// account is its URL and its key, named for its authority; a certificate is its chain and its
// key, named for the names it is for. Every file is PEM or plain text, so `openssl` reads them
// and another server can be given them. Each is written beside its place and moved into it,
// so that a reader never finds half of one, and is readable by its owner alone where the
// filesystem has such permissions, the keys being what they are. The directory is made if it
// is not there.
//
// A file which is missing or cannot be read is a store which does not hold the thing, and
// `maintain` obtains it again; a file which cannot be written is an `Acme.Error`, which fails
// the attempt that made it.
extension (store: Acme.Store.type)
  def directory[path: Abstractable across Paths to Text](root: path)(using Diagnostics)
  :   Acme.Store =

    val base: jnf.Path = jnf.Path.of(root.generic.s).nn

    // A name for a file from a URL or a list of names: what is not a letter, a digit, a period
    // or a hyphen becomes an underscore.
    def slug(text: Text): Text =
      val builder = java.lang.StringBuilder()

      text.s.codePoints.nn.forEach: point =>
        val plain = Character.isLetterOrDigit(point) || point == '.' || point == '-'
        builder.appendCodePoint(if plain then point else '_')

      builder.toString.tt

    def recall(name: Text): Optional[Text] =
      try String(jnf.Files.readAllBytes(base.resolve(name.s)), jnc.StandardCharsets.UTF_8).tt
      catch case _: ji.IOException => Unset

    def keep(name: Text, content: Text)(using Tactic[Acme.Error]): Unit =
      try
        jnf.Files.createDirectories(base)
        val target = base.resolve(name.s).nn
        val partial = base.resolve(s"${name.s}.partial").nn
        jnf.Files.deleteIfExists(partial)

        // Made with its permissions, and not given them after, so that it is never readable
        // by anybody else. A filesystem without such permissions makes it as it makes any file.
        try
          val owner = jnfa.PosixFilePermissions.fromString("rw-------").nn
          jnf.Files.createFile(partial, jnfa.PosixFilePermissions.asFileAttribute(owner))
        catch case _: UnsupportedOperationException => jnf.Files.createFile(partial)

        jnf.Files.write(partial, content.s.getBytes(jnc.StandardCharsets.UTF_8))
        jnf.Files.move(partial, target, jnf.StandardCopyOption.REPLACE_EXISTING)
        ()
      catch case error: ji.IOException =>
        val detail = t"$name could not be written to ${base.toString.tt}"
        abort(Acme.Error(Acme.Error.Reason.Storage(detail)))

    new Acme.Store:
      def enrolment(authority: Text): Optional[Acme.Store.Enrolment] =
        recall(t"account.${slug(authority)}.url").let: url =>
          recall(t"account.${slug(authority)}.key").let: key =>
            safely(key.read[Pem]).let(Acme.Store.Enrolment(url.trim, _))

      def enrol(authority: Text, enrolment: Acme.Store.Enrolment)(using Tactic[Acme.Error])
      :   Unit =

        keep(t"account.${slug(authority)}.key", enrolment.key.serialize)
        keep(t"account.${slug(authority)}.url", enrolment.url)

      def holding(names: List[Text]): Optional[Acme.Store.Holding] =
        recall(t"${slug(names.join(t"+"))}.chain").let: chain =>
          recall(t"${slug(names.join(t"+"))}.key").let: key =>
            safely(key.read[Pem]).let: key =>
              safely(Acme.chain(chain)).let(Acme.Store.Holding(key, _))

      def hold(names: List[Text], holding: Acme.Store.Holding)(using Tactic[Acme.Error]): Unit =
        keep(t"${slug(names.join(t"+"))}.key", holding.key.serialize)
        keep(t"${slug(names.join(t"+"))}.chain", holding.chain.map(_.pem.serialize).join(t"\n"))
