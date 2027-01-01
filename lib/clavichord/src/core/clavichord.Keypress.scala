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
package clavichord

import anticipation.*
import gossamer.*
import spectacular.*

// A key, as pressed: an ordinary character, a named editing or function key, or one of those
// wrapped in the modifiers held down with it. Terminals and browsers agree on what a keypress
// *is* and disagree only on how it is encoded, so the model lives here, apart from either —
// profanity decodes terminal escape sequences into it, and tarantula renders it as the WebDriver
// actions the protocol defines.
object Keypress:
  // A nominal marker rather than a union of the cases' singleton types: reached through an
  // `export` forwarder, as `soundness.Keypress.Enter`, a case's singleton type names a different
  // path, which a union of `clavichord.Keypress` singletons would not admit.
  sealed trait Editing
  type EditKey = Keypress & Editing

  // Renders a keypress with a Unicode symbol in square brackets for each special
  // key (and modifier), joining a modifier to the key it modifies with `+`; an
  // ordinary character is bracketed too. E.g. `[⇧]+[↵]`, `[⌃]+[C]`, `[⌥]+[→]`.
  private def render(keypress: Keypress): Text =
    def key(symbol: Text): Text = t"[$symbol]"

    keypress match
      // Typed patterns with field access rather than extractors: under capture checking, an
      // enum-case unapply of a union-typed field fails to unify with the synthesized
      // capture-variable-decorated scrutinee.
      case shift: Shift => t"${key("⇧")}+${render(shift.keypress)}"
      case alt: Alt     => t"${key("⌥")}+${render(alt.keypress)}"
      case meta: Meta   => t"${key("⌘")}+${render(meta.keypress)}"

      case ctrl: Ctrl =>
        // Widened to a clean binary union first: a type test against the raw field type's
        // GADT-narrowed intersections fails to unify with its capture-variable-decorated
        // form under capture checking.
        val inner: Keypress | Char = ctrl.keypress

        inner match
          case char: Char      => t"${key("⌃")}+${key(char.show)}"
          case other: Keypress => t"${key("⌃")}+${render(other)}"

      case CharKey(' ')      => key("␣")
      case CharKey(char)     => key(char.show)
      case FunctionKey(n)    => key(t"F$n")
      case EscapeSeq(id, _*) => key(t"⎋$id")

      case Tab       => key("⇥")
      case Enter     => key("↵")
      case Backspace => key("⌫")
      case Delete    => key("⌦")
      case Escape    => key("⎋")
      case Up        => key("↑")
      case Down      => key("↓")
      case Left      => key("←")
      case Right     => key("→")
      case Home      => key("↖")
      case End       => key("↘")
      case PageUp    => key("⇞")
      case PageDown  => key("⇟")
      case Insert    => key("⎀")

  given showable: Keypress is Showable = render(_)

enum Keypress:
  case Tab extends Keypress, Keypress.Editing
  case Home extends Keypress, Keypress.Editing
  case End extends Keypress, Keypress.Editing
  case PageUp extends Keypress, Keypress.Editing
  case PageDown extends Keypress, Keypress.Editing
  case Insert extends Keypress, Keypress.Editing
  case Delete extends Keypress, Keypress.Editing
  case Enter extends Keypress, Keypress.Editing
  case Backspace extends Keypress, Keypress.Editing
  case Escape extends Keypress, Keypress.Editing
  case Left extends Keypress, Keypress.Editing
  case Right extends Keypress, Keypress.Editing
  case Up extends Keypress, Keypress.Editing
  case Down extends Keypress, Keypress.Editing

  case CharKey(char: Char)
  case FunctionKey(number: Int)
  case EscapeSeq(id: Char, content: Char*)
  case Shift(keypress: Keypress.EditKey | FunctionKey)
  case Alt(keypress: Shift | Keypress.EditKey | FunctionKey)

  case
    Ctrl
      ( keypress: Alt | Shift | Keypress.EditKey | FunctionKey | 'A' | 'B' | 'C' | 'D' | 'E' | 'F' |
        'G' | 'H' | 'I' | 'J' | 'K' | 'L' | 'M' | 'N' | 'O' | 'P' | 'Q' | 'R' | 'S' | 'T' | 'U' |
        'V' | 'W' | 'X' | 'Y' | 'Z' | '[' | '\\' | ']' | '^' | '_' | '@' )

  case Meta(keypress: Ctrl | Alt | Shift | Keypress.EditKey | FunctionKey)
