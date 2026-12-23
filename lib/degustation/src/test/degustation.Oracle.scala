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
package degustation

import java.util.concurrent.atomic as juca

import anticipation.*
import gossamer.*
import murmuration.*


// The `tasty/1` reference implementation, kept as the test suite's oracle: drives the compiler's
// own TASTy unpickler over a set of `.tasty` files against a dependency classpath, and atomizes
// the compiler's reflection of what it finds (`Atomizer`). `Inspection` in `degustation.core`
// produces the same atoms without the compiler; the suite checks that it does.
//
// The compiler is driven as the tasty-inspector drives it, with one difference: capture checking
// is on from the start. Without it the compiler drops capture annotations from every type it
// maps (`RetainingAnnotation.mapWith`) and expands the aliases those annotations were under, but
// only until it has read the first file which was itself compiled with capture checking
// (`ReadTasty`), so the types it presents would depend on the order the files were read in. With
// it on throughout, every type is as it was pickled, and `Atomizer` leaves the capture
// annotations out of what it encodes.
object Oracle:

  def atomize(tastyFiles: List[Text], classpath: List[Text]): List[ScalaAtom] =
    val atoms: juca.AtomicReference[scala.List[ScalaAtom]] = juca.AtomicReference(scala.Nil)
    val failure: juca.AtomicReference[scala.Option[Text]] = juca.AtomicReference(scala.None)

    val driver = OracleDriver: (units, context) =>
      val cached = dotty.tools.dotc.quoted.QuotesCache.init(context.nn.fresh)
      val quotes = scala.quoted.runtime.impl.QuotesImpl()(using cached)

      try
        atoms.set:
          Atomizer.atomize(using quotes):
            units.nn.map: unit => Universal.cast[quotes.reflect.Tree](unit.nn.tpdTree)

      catch case error: Exception =>
        failure.set(scala.Some(Universal.toString(error.getMessage).tt))

    val options =
      scala.List
        ( "-from-tasty",
          "-Yretain-trees",
          "-language:experimental.captureChecking",
          "-classpath",
          classpath.map(_.s).stdlib.mkString(java.io.File.pathSeparator.nn) )

    val arguments = (options ++ tastyFiles.map(_.s).stdlib).toArray

    val ok =
      try !driver.process(arguments).hasErrors
      catch case error: Exception => throw Oracle.Error(Universal.toString(error.getMessage).tt)

    failure.get.nn.foreach: detail => throw Oracle.Error(detail)
    if !ok then throw Oracle.Error(t"the compiler reported errors")

    List.from(atoms.get.nn)

  class Error(val detail: Text) extends RuntimeException(detail.s)
