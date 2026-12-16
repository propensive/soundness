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
package fulminate

import scala.quoted.*

import anticipation.*

export fulminate.internal.Diagnostics

package errorDiagnostics:
  given emptyDiagnostics: Diagnostics = Diagnostics.omit
  given stackTracesDiagnostics: Diagnostics = Diagnostics.capture

def panic(message: Message): Nothing = throw Panic(message)

private def errorPrefix(module: Int, number: Int, variant: Int, useColor: Boolean): String =
  boltPrefix(Bolt(Bolt.Soundness, module, number, variant), useColor)

private def boltPrefix(bolt: Bolt, useColor: Boolean): String =
  if !bolt.coded then "" else (if useColor then bolt.colorLabel.s else bolt.label.s)+" "

private def detectColor(using quotes: Quotes): Boolean =
  import dotty.tools.dotc.config.Settings.Setting.value

  quotes match
    case quotes: runtime.impl.QuotesImpl =>
      value(quotes.ctx.settings.color)(using quotes.ctx) != "never"

    case _ =>
      false

def halt(message: Message)(using quotes: Quotes): Nothing =
  import quotes.reflect.*
  report.errorAndAbort(if detectColor then message.colorText.s else message.text.s)

// The same, at a position as Gigantism has it: the compiler's own, which is what
// `quotes.reflect.Position` is.
def halt(message: Message, position: gigantism.Position)(using quotes: Quotes): Nothing =
  import quotes.reflect.*
  val text = if detectColor then message.colorText.s else message.text.s
  report.errorAndAbort(text, Universal.cast[Position](position))

// An error is reported as a macro expands through these, which alone write its bolt code: once,
// before the message, in colour when the compiler prints in colour. The message is the error's
// own, or another which says the same of a literal whose fault the compiler marks.
def halt(error: Error)(using Quotes): Nothing = halt(error, error.message)

def halt(error: Error, position: gigantism.Position)(using Quotes): Nothing =
  halt(error, error.message, position)

def halt(error: Error, message: Message)(using quotes: Quotes): Nothing =
  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.errorAndAbort(boltPrefix(error.bolt, detectColor)+body)

def halt(error: Error, message: Message, position: gigantism.Position)(using quotes: Quotes)
:   Nothing =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.errorAndAbort(boltPrefix(error.bolt, detectColor)+body, Universal.cast[Position](position))

def halt(module: Int, number: Int, message: Message)(using quotes: Quotes): Nothing =
  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.errorAndAbort(errorPrefix(module, number, 0, detectColor)+body)

def halt(module: Int, number: Int, message: Message, position: Matchable)(using quotes: Quotes)
:   Nothing =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  val text = errorPrefix(module, number, 0, detectColor)+body

  position match
    case null                     => report.errorAndAbort(text)
    case pos: Position @unchecked => report.errorAndAbort(text, pos)
    case _                        => report.errorAndAbort(text)

def halt(module: Int, number: Int, reason: Clarification, message: Message)(using quotes: Quotes)
:   Nothing =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.errorAndAbort(errorPrefix(module, number, reason.number, detectColor)+body)


def halt(module: Int, number: Int, reason: Clarification, message: Message, position: Matchable)
  ( using quotes: Quotes )
:   Nothing =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  val text = errorPrefix(module, number, reason.number, detectColor)+body

  position match
    case null                     => report.errorAndAbort(text)
    case pos: Position @unchecked => report.errorAndAbort(text, pos)
    case _                        => report.errorAndAbort(text)


def warn(message: Message)(using quotes: Quotes): Unit =
  import quotes.reflect.*
  report.warning(if detectColor then message.colorText.s else message.text.s)

def warn(message: Message, position: gigantism.Position)(using quotes: Quotes): Unit =
  import quotes.reflect.*
  val text = if detectColor then message.colorText.s else message.text.s
  report.warning(text, Universal.cast[Position](position))


def warn(module: Int, number: Int, message: Message)(using quotes: Quotes): Unit =
  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.warning(errorPrefix(module, number, 0, detectColor)+body)

def warn(module: Int, number: Int, message: Message, position: Matchable)(using quotes: Quotes)
:   Unit =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  val text = errorPrefix(module, number, 0, detectColor)+body

  position match
    case null                     => report.warning(text)
    case pos: Position @unchecked => report.warning(text, pos)
    case _                        => report.warning(text)

def warn(module: Int, number: Int, reason: Clarification, message: Message)(using quotes: Quotes)
:   Unit =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  report.warning(errorPrefix(module, number, reason.number, detectColor)+body)


def warn(module: Int, number: Int, reason: Clarification, message: Message, position: Matchable)
  ( using quotes: Quotes )
:   Unit =

  import quotes.reflect.*
  val body = if detectColor then message.colorText.s else message.text.s
  val text = errorPrefix(module, number, reason.number, detectColor)+body

  position match
    case null                     => report.warning(text)
    case pos: Position @unchecked => report.warning(text, pos)
    case _                        => report.warning(text)


extension (inline context: StringContext)
  transparent inline def m[param](inline subs: param = Zero): Message =
    ${fulminate.internal.mMacro[param]('context, 'subs)}

extension [communicable: Communicable](value: communicable)
  def communicate: Message = communicable.message(value)

extension (throwable: Throwable)
  // What went wrong, as the throwable itself puts it: its message, or the name of its class if it
  // has none.
  def gist: Text = throwable.getMessage match
    case null            => runtimeClass(throwable).getName.nn.tt
    case message: String => message.tt
