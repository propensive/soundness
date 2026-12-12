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
package honeycomb

import scala.caps
import scala.language.dynamics

import anticipation.*
import gossamer.*
import panopticon.*
import prepositional.*
import rudiments.*
import typonym.*
import vacuous.*
import murmuration.to

object Tag:
  // Polymorphic in the tag type, not `Tag is Focusable`: every tag in a vocabulary has a singleton
  // type of its own (`H1` is a `Tag.Container of "h1" over Phrasing in Whatwg`), and a typeclass's
  // `Self` member is invariant, so an instance fixed at `Tag` matches no actual tag.
  given focusable: [tag <: Tag] => tag is Focusable = Focusable(t"tag name", _.label)

  given optical: [html <: Html] => Tag is Optical from html onto Html.Node = tag =>
    Optic: (origin, lambda) =>
      origin match
        case Html.Element(label, attributes, children, boundary) =>
          val children2 = children.remap:
            case element@Html.Element(tag.label, _, _, _) => lambda(element)
            case other                                    => other

          Universal.cast[html]:
            new Html.Element(label, attributes, children2, boundary)

        case other =>
          other

  def root(children: Set[Text]): Tag =
    new Tag("#root", false, Html.Mode.Normal, Map(), children, false, false, false):
      type Result = this.type

      def node(attributes: Attributes): Result = this


  def void[label <: Label: ValueOf, dom <: Dom]
    ( presets: Map[Text, Optional[Text]] = Map(), boundary: Boolean = false )
  :   Tag.Void of label in dom =

    new Void(valueOf[label].tt, presets, boundary).of[label].in[dom]


  def foreign[dom <: Dom](label: Text, attributes0: Attributes)
  :   Tag of "#foreign" over "#foreign" in dom =

    new Tag.Container(label, false, Html.Mode.Normal, attributes0.toMap, Set(), false, true)
    . of["#foreign"]
    . over["#foreign"]
    . in[dom]


  // The labels of the elements which a union of labels admits as children.
  def admissible[children <: Label: Reifiable to List[String]]: Set[Text] =
    children.reify.pipe: x => x.map(_.tt).to[Set]


  def container[label <: Label: ValueOf, children <: Label: Reifiable to List[String], dom <: Dom]
    ( autoclose:  Boolean                   = false,
      mode:       Html.Mode                 = Html.Mode.Normal,
      presets:    Map[Text, Optional[Text]] = Map(),
      insertable: Boolean                   = false,
      boundary:   Boolean                   = false )
  :   Container of label over children in dom =

    Container
      ( valueOf[label].tt, autoclose, mode, presets, admissible[children], insertable, false,
        boundary )

    . of[label]
    . over[children]
    . in[dom]


  def transparent[label <: Label: ValueOf, children <: Label: Reifiable to List[String], dom <: Dom]
    ( presets: Map[Text, Optional[Text]] = Map(), boundary: Boolean = false )
  :   Transparent of label over children in dom =

    val admissible: Set[Text] = children.reify.pipe: x => x.map(_.tt).to[Set]

    transparent(valueOf[label].tt, admissible, presets, boundary = boundary)
    . of[label]
    . over[children]


  def transparent[dom <: Dom]
    ( label:    Text,
      children: Set[Text],
      presets:  Map[Text, Optional[Text]],
      boundary: Boolean )
  :   Transparent in dom =

    Transparent(label, children, presets, boundary = boundary).in[dom]


  def foreign[label <: Label: ValueOf, dom <: Dom](): Container of label over "#foreign" =
    Container(valueOf[label], foreign = true).of[label].over["#foreign"].in[dom]

  class Container
    ( label:      Text,
      autoclose:  Boolean                   = false,
      mode:       Html.Mode                 = Html.Mode.Normal,
      presets:    Map[Text, Optional[Text]] = Map(),
      admissible: Set[Text]                 = Set(),
      insertable: Boolean                   = false,
      foreign:    Boolean                   = false,
      boundary:   Boolean                   = false )
  extends Tag
    ( label, autoclose, mode, presets, admissible, insertable, foreign, false, false, boundary ):
    type Result = Html.Element & Html.Vacuiscible of Topic over Transport in Form

    def applyDynamic[className <: Label: ValueOf](method: className)
      ( children: Optional[Html of (? <: Transport)]* )
      ( using attribution: Attribution of (? >: className) )
    :   Html.Element of Topic over Transport in Form =

      val nodes = children.compact.nodes

      val presets2 =
        if attribution.attribute == t"" then presets
        else
          val name: Text = valueOf[className]

          val value =
            if attribution.attribute == t"class"
            then presets(t"class").lay(name): preset => t"$preset $name"
            else name

          // one attribute is set among a tag's few presets
          import denominative.dysasymptotics.linearEdit
          presets.define(attribution.attribute, value)

      Html.Element(label, Attributes.from(presets2), nodes, foreign)
      . of[Topic].over[Transport].in[Form]

    def node(attributes: Attributes): Result =
      new Html.Element(label, Attributes.from(presets) ++ attributes, Array(), foreign)
      with Html.Vacuiscible()
      . of[Topic]
      . over[Transport]
      . in[Form]

  class Transparent
    ( label:      Text,
      admissible: Set[Text],
      presets:    Map[Text, Optional[Text]] = Map(),
      foreign:    Boolean                   = false,
      boundary:   Boolean                   = false )
  extends Tag
    ( label       = label,
      autoclose   = false,
      mode        = Html.Mode.Normal,
      presets     = presets,
      admissible  = admissible,
      insertable  = false,
      foreign     = foreign,
      transparent = true,
      boundary    = boundary ):

    type Result = Html.Element & Html.Transparent of Topic over Transport in Form


    // As `Html.Transparent#apply` has it for a tag which has been given attributes: the children
    // may be whatever the context admits, as well as the tag's own, and the element is typed by
    // their labels, so that it is admissible only where each of them is.
    def applyDynamic[className <: Label: ValueOf, labels <: Label](method: className)
      ( children: Optional[Html of (? <: (labels | Transport))]* )
      ( using attribution: Attribution of (? >: className) )
    :   Html.Element of labels in Form =

      val presets2 =
        if attribution.attribute == t"" then presets
        else
          val name: Text = valueOf[className]

          val value =
            if attribution.attribute == t"class"
            then presets(t"class").lay(name): preset => t"$preset $name"
            else name

          // one attribute is set among a tag's few presets
          import denominative.dysasymptotics.linearEdit
          presets.define(attribution.attribute, value)

      val nodes: Array[Html.Node]^{} = children.compact.nodes
      Html.Element(label, Attributes.from(presets2), nodes, foreign).of[labels].in[Form]


    def node(attributes: Attributes): Result =
      new Html.Element(label, Attributes.from(presets) ++ attributes, Array(), foreign)
      with Html.Transparent()
      . of[Topic]
      . over[Transport]
      . in[Form]

  class Void(label: Text, presets: Map[Text, Optional[Text]], boundary: Boolean)
  extends Tag(label, presets = presets, void = true, boundary = boundary):
    type Result = Html.Element of Topic in Form

    def node(attributes: Attributes): Result =
      new Html.Element
        ( label, Attributes.from(presets) ++ attributes,
          Array(), this.foreign )

      . of[Topic]
      . in[Form]

abstract class Tag
  (     label:       Text,
    val autoclose:   Boolean                   = false,
    val mode:        Html.Mode                 = Html.Mode.Normal,
    val presets:     Map[Text, Optional[Text]] = Map(),
    val admissible:  Set[Text]                 = Set(),
    val insertable:  Boolean                   = false,
        foreign:     Boolean                   = false,
    val void:        Boolean                   = false,
    val transparent: Boolean                   = false,
    val boundary:    Boolean                   = false )
// The empty-children `Array()` is sealed: a fresh frozen array in the parent
// constructor call would otherwise decorate `Tag`'s self type, which must stay
extends Html.Element(label, Attributes.from(presets), Array(), foreign),
  Formal, Dynamic, caps.Pure:
  type Result <: Html.Element

  // Pre-computed "is this a table-context tag" flag, evaluated once per Tag
  // instance at construction time. Replaces a five-way `Text` equality check
  // that previously fired per child element during HTML parsing. The leading
  // `t` short-circuit avoids paying the comparison chain for the overwhelming
  // majority of (non-table) tags.
  val tableLike: Boolean =
    label.s.charAt(0) == 't' &&
      (label == t"tr" || label == t"table" || label == t"tbody" ||
        label == t"thead" || label == t"tfoot")

  // True iff the tag's label is exactly `"table"`. Used by the parser's
  // foster-parenting logic to detect "are we entering a table?" without
  // re-running `label == t"table"` on every descend.
  val isTable: Boolean = label == t"table"


  inline def applyDynamicNamed[label <: Label: scala.Precise: ValueOf](inline method: label)
    ( inline attributes: (String, Any)* )
  :   Result =

    inline if method == "apply" then element(Map(), attributes*) else
      val attribution = infer[Attribution of (? >: label)]
      element(Map(attribution.attribute -> valueOf[label]), attributes*)


  inline def element(presets: Map[Text, Text], inline attributes: (String, Any)*): Result =
    ${honeycomb.internal.attributes[Result, this.type]('this, 'presets, 'attributes)}

  def node(attributes: Attributes): Result
