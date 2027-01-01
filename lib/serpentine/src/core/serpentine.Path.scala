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
package serpentine

import scala.caps
import scala.compiletime.*

import anticipation.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object Path:
  // A root and what descends from it, as the case class compares them: a `Root` is the path
  // with nothing descending from it, whichever class it is.
  //
  // For a path of any refinement or subclass, such as a `Path on Linux` or a URL, so that the
  // instance is found for the exact type which a collection of paths asks for.
  private val structural: Path is Discernible = Discernible.by[Path](_.root, _.descent.to(List))

  given discernible: [path <: Path] => (path is Discernible) =
    scala.Universal.cast[path is Discernible](structural)

  // Platform `Representative` instances (`Path on Linux`, …) live with the OS platform types in
  // galilei; the generic `Path` algebra stays here.

  @targetName("Root")
  object % extends Path("/"):
    type Topic = EmptyTuple
    type Limit = %.type

  // The decoders retain the `Eradicable` they read the root with, and the `Admissible` they
  // check each name with, and with them whatever tactics those instances retain: a root which
  // cannot be malformed, on a plane which admits every name, gives a pure decoder. A name the
  // plane forbids — `..`, or an empty name where two separators meet — is refused here exactly
  // as `/` refuses it, so that a decoded path is as valid as one written as a literal.
  given decodable: [filesystem: Filesystem, root]
  =>  ( radical:    root is Radical on filesystem,
        eradicable: (root is Eradicable on filesystem)^,
        admissible: (Text is Admissible on filesystem)^ )
  =>  ( ((Path on filesystem) is Decodable in Text)^{eradicable, admissible} ) =

    text => parse[filesystem, root, Tuple](text, admissible)

  given decodable2: [filesystem: Filesystem, root]
  =>  ( radical:    root is Radical on filesystem,
        eradicable: (root is Eradicable on filesystem)^,
        admissible: (Text is Admissible on filesystem)^ )
  =>  ( ((Path on filesystem under root) is Decodable in Text)^{eradicable, admissible} ) =

    text => parse[filesystem, root, Tuple](text, admissible)

  // Reads a path's root and its names from text, checking each name with `admissible`. One
  // trailing separator is allowed, as a directory is often written.
  private def parse[filesystem: Filesystem, root, topic <: Tuple]
    ( text: Text, admissible: (Text is Admissible on filesystem)^ )
    ( using radical:    root is Radical on filesystem,
            eradicable: (root is Eradicable on filesystem)^ )
  :   Path on filesystem of topic under root =

    val root = radical.encode(eradicable.decode(text))
    val parts = text.skip(eradicable.length(text)).cut(filesystem.separator).stdlib
    val parts2 = if parts.last == "" then parts.init else parts
    val names = parts2.map(filesystem.unescape(_))
    names.foreach(admissible.check(_))

    Path(root, names.reverse.to(List))

  given nominable: [filesystem] => (Path on filesystem) is Nominable = path =>
    path.descent.to(List).head.or(path.root)

  given trustedInstantiable: [filesystem: Filesystem, root]
  =>  ( radical: root is Radical on filesystem,
        eradicable: (tactic: Tactic[Path.Error]) ?=> (root is Eradicable on filesystem)^{tactic} )
  =>  ( ((Path on filesystem) is Instantiable across Paths from Paths.Trusted)^{eradicable} ) =

    // The input is already-trusted path data, so decoding it cannot fail; the tactic is
    // minted per call by `unsafely`, so the instance captures only the `eradicable` context.
    trusted => unsafely:
      given reading: ((root is Eradicable on filesystem)^{eradicable, caps.any}) = eradicable
      parse[filesystem, root, Tuple](trusted.text, Admissible.unchecked[Text, filesystem])

  given instantiable: [filesystem: Filesystem, root]
  =>  ( radical:    root is Radical on filesystem,
        eradicable: (root is Eradicable on filesystem)^,
        admissible: (Text is Admissible on filesystem)^ )
  =>  ( ((Path on filesystem) is Instantiable across Paths from Text)^{eradicable, admissible} ) =

    text => parse[filesystem, root, Tuple](text, admissible)

  def unplatformed[root, topic <: Tuple](root: Text, descent: Text*): Path of topic under root =
    new Path(root, descent*):
      type Topic = topic
      type Limit = root


  @targetName("apply2")
  def apply[filesystem, root, topic <: Tuple](root: Text, descent: List[Text])
  :   Path on filesystem of topic under root =

    new Path(root, descent*):
      type Plane = filesystem
      type Limit = root
      type Topic = topic


  given encodable: [filesystem: Filesystem] => Path on filesystem is Encodable in Text =
    path =>
      path.descent.map(filesystem.escape(_)).reverse.join(path.root, filesystem.separator, "")

  given showable: [filesystem: Filesystem] => Path on filesystem is Showable = _.encode

  // As for `Relative`: the `Showable` and `Encodable` above need a `Filesystem` for the
  // separator and the escaping rules, and an unqualified `Path` has none, while a debug
  // rendering must always be available. The root is shown as it is stored — it already carries
  // the filesystem's own notation, `/` or `C:\` — and the descent is joined with `/`, without
  // escaping, so that the segments are shown exactly as they are held.
  given inspectable: [path <: Path] => path is Inspectable = path =>
    path.descent.reverse.join(path.root, "/", "")

  given communicable: [filesystem: Filesystem] => Path on filesystem is Communicable =
    path => Message(path.encode)

  given generic: [filesystem: Filesystem, path <: Path on filesystem]
  =>  path is Abstractable across Paths to Text =

    _.encode

  private def conversion[from, to](lambda: from -> to): Conversion[from, to] = lambda(_)

  inline given convert: [topic, root, filesystem, path <: Path of topic under root]
  =>  Conversion[path, Path of topic on filesystem under root] =

    conversion(_.on[filesystem])

  transparent inline given quotient: [filesystem, root, path <: Path on filesystem under root]
  =>  ( eradicable: (root is Eradicable on filesystem)^ )
  =>  path is Quotient =

    ( path =>
        if path.nil then None
        else
          val root = eradicable.decode(path.root)

          if path.descent.length == 1 then Some((root, path.descent.head))
          else Some((root, Relative(0, path.descent*))) )
    :   path is Quotient of root over (Relative on filesystem) | Text

  // A path whose type does not say what its root is, such as a `Path on Linux`, is taken apart
  // in the same way, with the root read as whichever type roots a path on that plane. The root
  // of a path which exists was read once already, so reading it again cannot fail, and needs
  // no tactic where the pattern is written.
  transparent inline given quotient2: [filesystem, root, path <: Path on filesystem]
  =>  ( radical:    root is Radical on filesystem,
        eradicable: (tactic: Tactic[Path.Error]) ?=> (root is Eradicable on filesystem)^{tactic} )
  =>  path is Quotient =

    ( path =>
        if path.nil then None
        else
          val root = unsafely(eradicable.decode(path.root))

          if path.descent.length == 1 then Some((root, path.descent.head))
          else Some((root, Relative(0, path.descent*))) )
    :   path is Quotient of root over (Relative on filesystem) | Text

  // These carried a `Precise` bound which, resolved through the prelude's export, silently did
  // nothing (#1811) — so this is what they have always meant. It cannot simply be corrected to
  // `scala.Precise`: with the bound actually in force, the parameter's singleton type acquires a
  // reach capture its argument's type lacks, and callers stop compiling (`exoskeleton.Pathname`
  // is the one in this repository). That is the capture-checking half of the same issue, so the
  // bound can only be restored once the compiler is fixed.
  extension [path <: Path](left: path)
    transparent inline def conjunction[right <: Path](right: right): Optional[Path] =
      ${serpentine.internal.conjunction[path, right]('left, 'right)}

    transparent inline def toward[target <: Path](target: target): Optional[Relative] =
      ${serpentine.internal.toward[path, target]('left, 'target)}

  // PathError → Path.Error
  object Error:
    def apply(reason: Path.Error.Reason.type => Path.Error.Reason, path: Optional[Text] = Unset)
      ( using Diagnostics )
    :   Path.Error =

      new Path.Error(reason(Path.Error.Reason), path)


    object Reason:
      given Reason is Communicable =
        case Reason.RootParent     => m"the root has no parent"
        case Reason.InvalidRoot    => m"the root is not valid"
        case Reason.DifferentRoots => m"it does not have the same root as the source"
        case Reason.InvalidName    => m"the name is not valid"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case RootParent     extends Reason(1)
      case InvalidRoot    extends Reason(2)
      case DifferentRoots extends Reason(3)
      case InvalidName    extends Reason(4)

  case class Error(reason: Path.Error.Reason, path: Optional[Text])(using Diagnostics)
  extends fulminate.Error(70, 1, reason.number)
    ( path.lay(m"the path was invalid because $reason"): path =>
        m"the path $path was invalid because $reason" )

case class Path(root: Text, descent: Text*) extends Limited, Topical, Planar:
  type Topic <: Tuple

  def name: Text = descent.to(List).head.or(root)
  def nil: Boolean = descent.isEmpty

  inline def knownElementTypes: Boolean = inline scala.compiletime.erasedValue[Topic] match
    case _: Zero           => true
    case _: (head *: tail) => true
    case _                 => false

  transparent inline def knownElements: Boolean = known[Topic]

  protected inline def known[topic <: Tuple]: Boolean =
    inline scala.compiletime.erasedValue[topic] match
      case _: Zero => true

      case _: (head *: tail) =>
        inline constValueOpt[head] match
          case None               => false
          case Some(value)        => known[tail]

      case _ =>
        false


  def resolve(text: Text)
    ( using pathDecodable:     ((Path on Plane) is Decodable in Text)^,
            relativeDecodable: ((Relative on Plane) is Decodable in Text)^ )
  :   (Tactic[Path.Error]^) ?->{this, pathDecodable, relativeDecodable} (Path on Plane) =

    safely(text.as[Path on Plane]).or(safely(this + text.as[Relative on Plane])).or:
      abort(Path.Error(_.InvalidRoot))


  def precedes(path: Path on Plane): Boolean =
    path.root == root && path.descent.drop(path.descent.length - descent.length) == descent

  transparent inline def depth: Int = inline scala.compiletime.erasedValue[Topic] match
    case _: Zero           => 0
    case _: (head *: tail) => valueOf[Tuple.Size[Topic]]
    case _                 => descent.length

  private inline def check[topic, filesystem](path: List[Text]): Unit =
    inline scala.compiletime.erasedValue[topic] match
      case _: Zero => ()

      case _: (head *: tail) =>
        path match
          case first :: rest =>
            Admissible.admit[head, filesystem](first)
            check[tail, filesystem](rest)

          case _ =>
            ()

      case _ =>
        path.each: element => infer[Text is Admissible on filesystem].check(element)

  inline def on[filesystem]: Path of Topic under Limit on filesystem = summonFrom:
    case given (`filesystem` =:= Plane) =>
      Universal.cast[Path of Topic under Limit on filesystem](this)

    case _ =>
      check[Topic, filesystem](descent.to(List))

      summonFrom:
        // A root which is a value, such as `%`, is written as the new plane writes it: `/` on
        // Linux, and nothing at all in a ZIP archive, whose entries are named from its root. A
        // path made with `%` is then equal to the same path decoded from text.
        case radical: (Limit is Radical on `filesystem`) =>
          summonFrom:
            case limit: ValueOf[Limit] =>
              Path[filesystem, Limit, Topic](radical.encode(limit.value), descent.to(List))

            case _ =>
              // `root` already belongs to a valid `Path`, so re-validating it cannot fail in
              // practice; the check is scoped `unsafely` (a genuine mismatch throws), which
              // also supplies the tactic a fallible root's `Eradicable` retains, so `on` stays
              // total and usable from `Conversion`.
              unsafely:
                summonInline[(Limit is Eradicable on filesystem)^].decode(root)

              Universal.cast[Path of Topic under Limit on filesystem](this)

        case limit: (Limit is Submissible on `filesystem`) =>
          limit.check(root)
          Universal.cast[Path of Topic under Limit on filesystem](this)

        case filesystem: (`filesystem` is (Filesystem { type UniqueRoot = true })) =>
          infer[Plane is (Filesystem { type UniqueRoot = true })]
          Universal.cast[Path of Topic under Limit on filesystem](this)

  def graft[radical: Radical on Plane](root: radical): Path of Topic under root.type =
    Path(radical.encode(root), descent.to(List))

  def shift(n: Int): Path on Plane under Limit =
    Path(root, descent.take(depth - n).to(List))

  transparent inline def sameRoot(right: Path): Boolean = summonFrom:
    case plane: (Plane is Filesystem) =>
      inline if scala.compiletime.erasedValue[plane.UniqueRoot] then true else root == right.root

    case _ =>
      root == right.root

  transparent inline def rename(lambda: (Text aka "prior") ?=> Text): Optional[Path] =
    parent.let: parent =>
      descent.to(List).head.let: prior => parent / lambda(using prior.aka["prior"])

  def relative: Relative of Topic on Plane under 0 =
    Relative[Plane, Topic, 0](0, descent*)

  private[serpentine] def calculate(right: Path): Path =
    val difference = depth - right.depth
    val left0 = descent.drop(difference).to(List)
    val right0 = right.descent.drop(-difference).to(List)


    def recur(left: List[Text], right: List[Text], size: Int, count: Int)
    :   Path on Plane =

      (left, right) match
        case (leftHead :: leftTail, rightHead :: rightTail) =>
          if leftHead == rightHead then recur(leftTail, rightTail, size + 1, count + 1)
          else recur(leftTail, rightTail, size + 1, 0)

        case _ =>
          Path(root, left0.skip(size - count))


    recur(left0, right0, 0, 0)

  transparent inline def parent: Optional[Path on Plane under Limit] =
    inline scala.compiletime.erasedValue[Topic] match
      case _: (head *: tail) => Path[Plane, Limit, tail](root, descent.tail.to(List))
      case _: EmptyTuple     => Unset

      case _ =>
        if descent.isEmpty then Unset else Path[Plane, Limit, Tuple](root, descent.tail.to(List))

  def ancestors: List[Path on Plane under Limit] =
    safely(parent).let: parent => (parent :: parent.ancestors): List[Path on Plane under Limit]
    . or(Nil)

  def unsafeChild(value: Text)(using erased unsafe: Unsafe): Path on Plane under Limit =
    Path[Plane, Limit, Text *: Topic](root, (value +: descent).to(List))

  @targetName("slash")
  transparent inline infix def / (child: Any): Path of (child.type *: Topic) under Limit =
    summonFrom:
      // The child's own type is tried first, since a literal is only verified as the code compiles
      // while its type is still its value: sought by a wider type, it is no more than a `Text`.
      case given (child.type is Admissible on Plane) =>
        Path[Plane, Limit, child.type *: Topic]
          ( root, (infer[child.type is Navigable on Plane].follow(child) +: descent).to(List) )

      case given ((? >: child.type) is Admissible on Plane) =>
        Path[Plane, Limit, child.type *: Topic]
          ( root, (infer[child.type is Navigable on Plane].follow(child) +: descent).to(List) )

      case _ =>
        Path.unplatformed[Limit, child.type *: Topic]
          ( root, infer[child.type is Navigable on Plane].follow(child) +: descent* )


  transparent inline def peer(child: Any)(using child.type is Admissible on Plane)
  :   Path on Plane under Limit =

    // A peer replaces the leaf, so the current leaf is dropped from the descent — mirroring
    // `child.type *: tail` at the type level.
    inline scala.compiletime.erasedValue[Topic] match
      case _: (head *: tail) =>
        Path[Plane, Limit, child.type *: tail]
          ( root,
            (infer[child.type is Navigable on Plane].follow(child) +: descent.drop(1)).to(List) )

      case _ =>
        Path[Plane, Limit, Tuple]
          ( root,
            (infer[child.type is Navigable on Plane].follow(child) +: descent.drop(1)).to(List) )


  // A relative path which climbs further than this path is deep has nowhere to go. Where the
  // depth of the one and the ascent of the other are both in their types, as they are for
  // paths written as literals, that is decided as the code compiles: it is an error, or it
  // needs no check at all. Where they are not, it is checked when the paths are added, and
  // raised as a `Path.Error`, so only then is a tactic needed.
  transparent inline def + (relative: Relative): Path =
    inline constValueOpt[ops.int.>[relative.Limit, Tuple.Size[Topic]]] match
      case Some(true) =>
        error("the relative path ascends beyond the root of the path it is added to")

      case Some(false) =>
        ()

      case _ =>
        if relative.ascent > descent.length
        then abort(Path.Error(_.RootParent, root))(using summonInline[Tactic[Path.Error]])

    type Base = Tuple.Reverse[Tuple.Take[Tuple.Reverse[Topic], relative.Limit]]
    type Topic2 = Tuple.Concat[relative.Topic, Base]

    Path[Plane, Limit, Topic2]
      ( root, relative.descent + descent.drop(relative.ascent).to(List) )
