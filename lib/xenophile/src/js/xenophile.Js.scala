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
package xenophile

import scala.quoted.Quotes

import anticipation.*
import denominative.*
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hypotenuse.*
import murmuration.to
import prepositional.*
import rudiments.*
import vacuous.*

// The uniform form of a value marshalled across a JavaScript call boundary — the JS analogue of the
// `Wasm` form. A single form lets a codec be summoned for any Scala type without knowing its JS
// carrier in advance; the carrier (a type Scala.js accepts as a `js.Any`) is recovered from the
// codec's `Carrier` member. `Encodable in Js` / `Decodable in Js` are summoned per argument/result
// by `Js.Invoke`; a value lacking a codec cannot cross a JS boundary, reported at compile time.
object Js:
  // The terminal materializer for JavaScript ecosystems (WebIDL, TypeScript): turns a `Foreign`
  // navigation into the Scala.js dynamic interop nodes which perform it, and decodes what it
  // yields through the result's `Decodable in Js` codec. It is the JS analogue of `Wasm.Invoke`.
  // The interop methods are looked up in the *downstream* classpath by name, so this module needs
  // no dependency on `scalajs-library` and still compiles for the JVM (the macro runs there); the
  // calls are lowered by Scala.js at link time.
  //
  // A navigation is a tree of `Foreign.Expression` constructions, which the macros that built it
  // left in the code, and every step of it is emitted:
  //
  // - a `Reference` is a global of the script, `js.Dynamic.global.<name>`;
  // - a `Select` reads a property, or calls a method which takes no arguments, according to
  //   what the ecosystem's definitions say the member is;
  // - an `Apply` calls a method, each operand crossing by its `Encodable in Js` codec, or being
  //   a navigation of its own;
  // - an `Index` reads an element;
  // - a `Construct` makes a new value, with `new`, of the global of its name;
  // - a `Record` is an object with a property for each of its values;
  // - a member of `Optional` is a test of whether a value is `null` or `undefined`, and what is
  //   done when it is, or is not;
  // - and a `Foreign` which is not a navigation written here — a value bound earlier, or a
  //   parameter — holds a live JavaScript value, which is used as it is.
  object Invoke extends Materializer:
    def materialize[result: Lucid](navigated: Term of Foreign): Macro[result] =
      decoded[result](emit(navigated, Unset))

    // A value which has crossed the boundary, read by the `Decodable in Js` codec of the type it
    // is wanted as: the codec reads the value at its `Carrier` type (via `Js.as`) and lifts it
    // to the Scala type.
    private def decoded[result: Lucid](value: Term): Macro[result] =
      val decodable = Term.summon[result is Decodable in Js].or:
        halt(m"no way to read a ${Type[result].show} from a JavaScript boundary")

      // The instance found has a type of its own, whose `Self` is not seen to be `result`.
      ' {
          val decoder: result is Decodable in Js = $decodable
          decoder.decoded(Js($value))
        }

    private def absent(name: Text)(using Quotes): Nothing = halt(m"$name is not on the classpath")

    // A member of the `scala.scalajs.js` package object, which has `async` and `await`.
    private def packaged(name: Text)(using Quotes): Term =
      val scope = Symbol.Module.named("scala.scalajs.js.package".tt).or:
        absent("scala.scalajs.js".tt)

      scope.methods(name) match
        case method :: _ => scope.ref.select(method)
        case _           => absent(name)

    // A promise is waited for with `js.await`, which Scala.js makes an `await` of.
    override def await[result: Lucid](self: Term of Foreign): Macro[result] =
      val jsAny =
        Symbol.Class.named("scala.scalajs.js.Any".tt).or(absent("scala.scalajs.js.Any".tt)).tpe

      val promise = Symbol.Class.named("scala.scalajs.js.Promise".tt).or:
        absent("scala.scalajs.js.Promise".tt)

      val value: Term =
        Term.TypeApply(emit(self, Unset).select(t"asInstanceOf"), Type.Applied(promise.tpe, jsAny))

      decoded[result](Term.Apply(Term.TypeApply(packaged("await".tt), jsAny), value))

    // A block is made a promise by `js.async`, which Scala.js makes an `async` function of, and
    // calls. Its value crosses as the result of a function passed to JavaScript does.
    override def async[result: Lucid](body: Term of result): Macro[Any] =
      val value: Term =
        if Type[result] <:< Type[Foreign] then emit(body.narrow[Foreign], Unset)
        else
          Term.summon[result is Encodable in Js].lay('{$body; ()}.term): encodable =>
            ' {
                val encoder: result is Encodable in Js = $encodable
                encoder.encoded($body).value
              }

            . term

      Term.Apply(Term.TypeApply(packaged("async".tt), Type[Any]), value).narrow[Any]

    // An assignment to a property: `receiver.updateDynamic(name)(value)`.
    override def assign
      ( self: Term of Foreign, member: Text, value: Term of Foreign.Expression )
    :   Macro[Unit] =

      emit(self, (member, value)).narrow[Unit]

    // The steps of one navigation, as the Scala.js interop nodes which make them: the value the
    // navigation reaches, or, when a member and a value are given, the assignment of the value
    // to that member of it.
    //
    // The steps are local methods, and not those of a class, because the compiler generates an
    // extractor pattern in a nested class without the reference to the class which it reads.
    private def emit(navigated: Term of Foreign, assigned: Optional[(Text, Term)])(using Quotes)
    :   Term =

      def absent(name: Text): Nothing = halt(m"$name is not on the classpath")

      // The method a name stands for where it is not overloaded: the first of those so named.
      def first(name: Text, methods: List[Symbol.Method]): Symbol.Method =
        List.iterator(methods).nextOption().getOrElse(absent(name))

      // The `js.Dynamic` interop entry points, resolved from the downstream Scala.js library.
      // `js.Dynamic.global` is an object, which is not itself a `js.Dynamic`: the property read
      // from it is selected with its own `selectDynamic`, and is one.
      val global = Symbol.Module.named("scala.scalajs.js.Dynamic.global".tt).or:
        absent("scala.scalajs.js.Dynamic.global".tt)

      val dynamic = Symbol.Class.named("scala.scalajs.js.Dynamic".tt).or:
        absent("scala.scalajs.js.Dynamic".tt)

      val globalSelect = first("selectDynamic".tt, global.methods("selectDynamic".tt))
      val selectDynamic = first("selectDynamic".tt, dynamic.methods("selectDynamic".tt))
      val applyDynamic = first("applyDynamic".tt, dynamic.methods("applyDynamic".tt))
      val updateDynamic = first("updateDynamic".tt, dynamic.methods("updateDynamic".tt))

      // `js.Dynamic`'s companion, whose `newInstance` is JavaScript's `new`.
      val maker = Symbol.Module.named("scala.scalajs.js.Dynamic".tt).or:
        absent("scala.scalajs.js.Dynamic".tt)

      val newInstance = first("newInstance".tt, maker.methods("newInstance".tt))

      // `js.Any`'s companion, whose `fromFunction` methods make a JavaScript function of a Scala
      // one.
      val conversions = Symbol.Module.named("scala.scalajs.js.Any".tt).or:
        absent("scala.scalajs.js.Any".tt)

      val jsAny =
        Symbol.Class.named("scala.scalajs.js.Any".tt).or(absent("scala.scalajs.js.Any".tt)).tpe

      // The repeated parameter type of `applyDynamic`, `js.Any*`: not `Seq[js.Any]`, which reads
      // as a single sequence value.
      val varargType =
        val clauses = List.iterator(applyDynamic.parameters).toList
        List.iterator(clauses.last).next().info

      val (_, origin) = Xenophile.receiver(navigated)

      def cast(term: Term, tpe: Type): Term = Term.TypeApply(term.select(t"asInstanceOf"), tpe)

      // Whether a statement binds a receiver or an argument of an inline call to a name. Inlining
      // puts these before what a call expands to, and a name among them is read as what it
      // stands for, so they are passed over.
      def bound(statement: Statement): Boolean = statement match
        case definition: Definition.Val =>
          definition.name.ends(t"_this") || definition.name.contains(t"$$proxy")

        case _ =>
          false

      // Each name which inlining bound within the navigation, with what it was bound to. The
      // compiler keeps the definition of such a name with the name, which is where `referent`
      // finds it; but a navigation which was written in a block that was itself inlined, as
      // the block of a `promise` is, is a copy, whose names are new ones with no definition
      // kept. Those are found here, in the navigation itself.
      val proxies: List[(Symbol, Term)] =
        navigated.fold[List[(Symbol, Term)]](Nil): (found, next) =>
          next match
            case definition: Definition.Val if bound(definition) =>
              definition.body.lay(found)((definition.symbol: Symbol, _) :: found)

            case _ =>
              found

      def resolved(term: Term): Term = term.referent match
        case name @ Term.Ident(_) =>
          def among(todo: List[(Symbol, Term)], symbol: Symbol): Optional[Term] = todo match
            case (key, value) :: rest => if key == symbol then value else among(rest, symbol)
            case _                    => Unset

          name.symbol.let(among(proxies, _)).lay(name)(resolved(_))

        case other =>
          other

      // A term without the wrappers inlining leaves around it, and, where it is a name which
      // inlining bound an argument or a receiver to, as what that name stands for. Each step of a
      // navigation is an inline call whose receiver is bound in that way.
      def strip(term: Term): Term = resolved(term) match
        case Term.Inlined(_, body)                                  => strip(body)
        case Term.Typed(body, _)                                    => strip(body)
        case Term.Block(statements, body) if statements.all(bound)  => strip(body)

        case Term.TypeApply(Term.Select(body, name), _*) if name.contains(t"asInstanceOf") =>
          strip(body)

        case other                                                  => other

      // `.tt` desugars to `tt("…")`; recover the string from the operand, or from a bare literal.
      def text(term: Term): Text = strip(term) match
        case Term.Apply(Term.Ident(t"tt"), argument) =>
          text(argument)

        case Term.Literal(string: String) =>
          string.tt

        case _ =>
          halt(m"the navigation names a member which is not a literal")

      // Whether a member of a foreign type is a method, which is called, and not a property,
      // which is read.
      def method(owner: Text, member: Text): Boolean =
        // An array is defined nowhere, and what is read of it, its length, is a property.
        if Xenophile.arrayConstructors.has(owner) then false else
          val (members, _) = Xenophile.prototypes(navigated, origin, owner)
          members(member).lay(false)(!_.parameters.absent)

      def literal(name: Text): Term = Term[String, String](name.s)(using Quotable.string)

      def property(receiver: Term, name: Term): Term =
        Term.Apply(receiver.select(selectDynamic), name)

      def invocation(receiver: Term, name: Text, operands: List[Term]): Term =
        Term.Apply
          ( Term.Apply(receiver.select(applyDynamic), literal(name)),
            Term.Typed(Term.Repeated(jsAny, operands*), varargType) )

      def assignment(receiver: Term, name: Text, value: Term): Term =
        Term.Apply
          ( Term.Apply(cast(receiver, dynamic.tpe).select(updateDynamic), literal(name)),
            cast(value, jsAny) )

      def construction(name: Text, operands: List[Term]): Term =
        val made: Term = Term.Apply(global.ref.select(globalSelect), literal(name))

        Term.Apply
          ( Term.Apply(maker.ref.select(newInstance), cast(made, dynamic.tpe)),
            Term.Typed(Term.Repeated(jsAny, operands*), varargType) )

      // An object, which is made empty, and then given each of its properties.
      def record(names: List[Text], values: List[Term]): Term =
        val made: Term of Any = construction("Object".tt, Nil).narrow[Any]

        ' {
            val record: Any = $made

            $ {
                val assignments = names.zip(values).map: (name, value) =>
                  assignment('{record}.term, name, value)

                Term.Block(assignments, '{()}.term).narrow[Unit]
              }

            record
          }

        . term

      // What is done with a value which may be absent: the value is made once, and tested.
      def chosen(name: Text, value: Term, operands: List[Term]): Term =
        val made: Term of Any = value.narrow[Any]

        def called(function: Term, held: Term of Any): Term of Any =
          invocation
            ( cast(function, dynamic.tpe),
              "call".tt,
              List(cast('{null}.term, jsAny), cast(held.term, jsAny)) )

          . narrow[Any]

        operands match
          case only :: Nil =>
            val other: Term of Any = only.narrow[Any]

            if name == t"or" then
              ' {
                  val held: Any = $made
                  if Js.missing(held) then $other else held
                }

              . term
            else
              ' {
                  val held: Any = $made
                  if Js.missing(held) then null else ${called(only, '{held})}
                }

              . term

          case default :: function :: Nil =>
            val other: Term of Any = default.narrow[Any]

            ' {
                val held: Any = $made
                if Js.missing(held) then $other else ${called(function, '{held})}
              }

            . term

          case _ =>
            if name == t"absent" then '{Js.missing($made)}.term else '{!Js.missing($made)}.term

      // The terms of a list which is written out.
      def listed(term: Term): List[Term] = strip(term) match
        case Term.Apply(_, varargs) => strip(varargs) match
          case Term.Repeated(elements*) => elements
          case _                        => Nil

        case _ =>
          Nil

      // A Scala function, as a JavaScript function, if a term is one. What JavaScript calls it
      // with is read by the codec of each parameter's type, and what it yields is written by the
      // codec of its result's; a result with no codec is one the caller wants nothing of, and
      // nothing is yielded.
      def function(term: Term): Optional[Term] =
        def wrap(arity: Int, lambda: Term): Term =
          val name = s"fromFunction$arity".tt
          val method = first(name, conversions.methods(name))
          val types: List[Type] = List.fill(arity + 1)(Type[Any])
          Term.Apply(Term.TypeApply(conversions.ref.select(method), types*), lambda)

        def decoder[value: Lucid]: Term { type Topic <: value is Decodable in Js } =
          Term.summon[value is Decodable in Js].or:
            halt(m"no way to read a ${Type[value].show} from a JavaScript boundary")

        // What the function yields, as the value JavaScript is given. The call is reduced to
        // the function's body, where the function is written out, and the body's type is what
        // is read: the function's own type may say less, having been settled, in a quote,
        // before the navigations in its body had their foreign types. A navigation is made. Any
        // other value crosses by its codec, and one with no codec is one the caller wants
        // nothing of.
        def yielded[result: Lucid](application: Term of result): Term of Any =
          val reduced: Term = application.betaReduce

          def declared: Optional[Term of Any] =
            Term.summon[result is Encodable in Js].let: encodable =>
              ' {
                  val encoder: result is Encodable in Js = $encodable
                  encoder.encoded($application).value
                }

          if reduced.tpe.widen <:< Type[Foreign] then foreign(reduced).narrow[Any]
          else declared.or:
            reduced.tpe.widen.absolve match
              case '[type actual; actual] =>
                val value: Term of actual = reduced.narrow[actual]

                Term.summon[actual is Encodable in Js].lay('{$value; ()}.term): encodable =>
                  ' {
                      val encoder: actual is Encodable in Js = $encodable
                      encoder.encoded($value).value
                    }

                  . term

                . narrow[Any]

        term.tpe.widen.dealias.absolve match
          case '[() => result] =>
            val lambda: Term of (() => result) = term.narrow[() => result]
            wrap(0, '{() => ${yielded[result]('{$lambda()})}}.term)

          case '[first => result] =>
            val lambda: Term of (first => result) = term.narrow[first => result]
            val decodable = decoder[first]

            wrap
              ( 1,
                ' {
                    val decoder: first is Decodable in Js = $decodable
                    (one: Any) => ${yielded[result]('{$lambda(decoder.decoded(Js(one)))})}
                  }

                . term )

          case '[(first, second) => result] =>
            val lambda: Term of ((first, second) => result) = term.narrow[(first, second) => result]
            val decodable = decoder[first]
            val decodable2 = decoder[second]

            wrap
              ( 2,
                ' {
                    val decoder: first is Decodable in Js = $decodable
                    val decoder2: second is Decodable in Js = $decodable2

                    (one: Any, two: Any) =>
                      $ {
                          yielded[result]:
                            '{$lambda(decoder.decoded(Js(one)), decoder2.decoded(Js(two)))}
                        }
                  }

                . term )

          case _ =>
            Unset

      // A Scala value, as the JavaScript value its codec makes of it.
      //
      // A list is a JavaScript array of what the codec of its elements makes of each.
      def encoded(value: Term): Term =
        def plain(tpe: Type): Type = tpe match
          case Type.Intersection(left, right) if right.show.ends(t"Populated") => plain(left)
          case Type.Refinement(parent, t"Occupied", _)                         => plain(parent)
          case other                                                           => other

        val whole: Type = plain(value.tpe.widen)

        // The type of a list is read as it is written: it is an opaque type, which a quoted
        // pattern does not match.
        val member: Optional[Type] = whole match
          case Type.Applied(constructor, element) =>
            if constructor.show.ends(t"List") then element else Unset

          case _ =>
            Unset

        def single: Term = whole.absolve match
          case '[type value; value] =>
            val encodable = Term.summon[value is Encodable in Js].or:
              halt(m"no way to pass a ${whole.show} across a JavaScript boundary")

            val typed: Term of value = value.narrow[value]
            '{$encodable.encoded($typed).value}.term

        def several(member: Type): Term = member.absolve match
          case '[element] =>
            val encodable = Term.summon[element is Encodable in Js].or:
              halt(m"no way to pass a ${member.show} across a JavaScript boundary")

            val list: Term of List[element] = '{Universal.cast[List[element]](${value.narrow[Any]})}
            val made: Term of Any = construction("Array".tt, Nil).narrow[Any]

            ' {
                val array: Any = $made

                $list.each: element =>
                  $ {
                      val item: Term = '{$encodable.encoded(element).value}.term

                      invocation
                        ( cast('{array}.term, dynamic.tpe), "push".tt, List(cast(item, jsAny)) )

                      . narrow[Any]
                    }

                array
              }

            . term

        member.lay(single)(several(_))

      // The JavaScript value of a term which is a `Foreign`.
      //
      // A navigation which is written here is emitted step by step, and a name which inlining
      // bound one to is read as that navigation. Anything else holds a value already: a value
      // bound earlier, or code which an earlier step was turned into, such as a promise which
      // was waited for. That is used as it is, and never emitted again, so that it is
      // evaluated once.
      //
      // Such a value may lie within the navigation a name is bound to, where it cannot be
      // referred to from here. It is then reached through the name when the script runs: the
      // navigation the name holds is the tree which was read here, and the value is the
      // literal at the same place in it. `via` is that name, and the place.
      def foreign(term: Term, via: Optional[(Term of Foreign, List[Int])] = Unset): Term =
        // A name which was written, and not one which inlining bound, can be referred to
        // wherever the navigation it is in is read from.
        val written: Boolean = peel(term) match
          case Term.Ident(name) => !(name.ends(t"_this") || name.contains(t"$$proxy"))
          case _                => false

        def held: Term = via.lay(unbound(peel(term))): (root, place) => reached(root, place)

        if !navigation(term) then
          if written then unbound(peel(term)) else held
        else if via.present then
          navigated0(term, via)
        else
          peel(term) match
            case Term.Block(statements, body) =>
              Term.Block(statements, foreign(body, Unset))

            case Term.Apply(_, _*) =>
              navigated0(term, Unset)

            case Term.Ident(_) =>
              navigated0(term, (peel(term).narrow[Foreign], Nil))

            case other =>
              // The navigation is within a term which binds names of its own. It is bound to a
              // name here, so that a value which is held within it is evaluated once, however
              // many times it is reached.
              val bound: Term of Foreign = other.narrow[Foreign]

              ' {
                  val root: Foreign = $bound
                  ${navigated0(term, ('{root}, Nil)).narrow[Any]}
                }

              . term

      // A value which is held, and can be referred to here: within a block, the block is kept.
      def unbound(term: Term): Term = term match
        case Term.Block(statements, body) =>
          Term.Block(statements, foreign(body))

        case other =>
          // A cast was peeled from the term, which may have been all that made it a foreign
          // value to the compiler: what `Optional#or` expands to is a match, of no type but
          // that which it is cast to.
          val held: Term of Foreign =
            if other.tpe <:< Type[Foreign] then other.narrow[Foreign]
            else '{Universal.cast[Foreign](${other.narrow[Any]})}

          cast('{Js.held($held)}.term, dynamic.tpe)

      def reached(root: Term of Foreign, place: List[Int]): Term =
        // The place is kept with its last step first.
        val steps = Term.variadic[Int](place.reverse.map(Term(_)))
        cast('{Js.reach($root, $steps*)}.term, dynamic.tpe)

      // A term without the wrappers around it, but with its names left as they are.
      //
      // An inlined call which binds names is left whole: what it expands to refers to them.
      def peel(term: Term): Term = term match
        case inlined @ Term.Inlined(_, body) if inlined.bindings.nil => peel(body)
        case Term.Typed(body, _)                                     => peel(body)

        case Term.TypeApply(Term.Select(body, name), _*) if name.contains(t"asInstanceOf") =>
          peel(body)

        case other                                                   => other

      // Whether a term constructs a navigation where it is written.
      def navigation(term: Term): Boolean = strip(term) match
        case Term.Apply(Term.Select(_, t"make"), _) =>
          true

        case Term.Apply(Term.Select(qualifier, t"apply"), _) =>
          qualifier.tpe <:< Type[Conversion[Nothing, Foreign]]

        case _ =>
          false

      def navigated0(term: Term, via: Optional[(Term of Foreign, List[Int])]): Term =
        strip(term) match
          case Term.Apply(Term.Select(_, t"make"), construction) =>
            expression(strip(construction), via)

          case Term.Apply(Term.Select(qualifier, t"apply"), value)
          if qualifier.tpe <:< Type[Conversion[Nothing, Foreign]] =>
            cast(encoded(value), jsAny)

          case _ =>
            halt(m"the navigation is not one which was written here")

      // The JavaScript value of a term which is a `Foreign.Expression`: the `expr` of a `Foreign`,
      // or one constructed where it is written. A part of it is at a further place in the tree.
      def expression(term: Term, via: Optional[(Term of Foreign, List[Int])] = Unset): Term =
        def at(step: Int): Optional[(Term of Foreign, List[Int])] =
          via.let: (root, place) => (root, step :: place)

        def within(step: Int): Optional[(Term of Foreign, List[Int])] =
          via.let: (root, place) => (root, 0 :: step :: place)

        def operands(elements: List[Term], number: Int): List[Term] = elements match
          case element :: rest =>
            cast(expression(element, at(number)), jsAny) :: operands(rest, number + 1)

          case _ =>
            Nil

        strip(term) match
          case Term.Select(inner, t"expr") =>
            foreign(inner, via)

          case Term.Apply(Term.Select(companion, t"apply"), only) =>
            if companion.show.ends(t"Reference")
            then Term.Apply(global.ref.select(globalSelect), literal(text(only)))
            else function(only).or:
              // A literal which is not a constant is code which has run where the navigation
              // was bound: it is read from there, and not run again.
              val constant: Boolean = strip(only) match
                case Term.Literal(_) => true
                case _               => false

              def read: Term = via.lay(only): (root, place) => reached(root, place)
              if constant then only else read

          case Term.Apply(Term.Select(companion, t"apply"), target, second) =>
            if companion.show.ends(t"Index") then
              // An index which is not a constant is read from where the navigation was bound,
              // as any other value held in it is, and is then typed only as a value. It is the
              // number it was written as, and the property it names is that number's text.
              val index: Term of Any = expression(second, at(1)).narrow[Any]

              property
                ( cast(expression(target, at(0)), dynamic.tpe),
                  '{Js.position($index)}.term )
            else if companion.show.ends(t"Construct") then
              construction(text(target), operands(listed(second), 1))
            else if companion.show.ends(t"Record") then
              record(listed(target).map(text), operands(listed(second), 1))
            else
              strip(target) match
                case Term.Apply(Term.Select(_, t"apply"), receiver, member, owner) =>
                  if text(owner) == t"Optional" then
                    chosen
                      ( text(member),
                        expression(receiver, within(0)),
                        operands(listed(second), 1) )
                  else
                    invocation
                      ( cast(expression(receiver, within(0)), dynamic.tpe),
                        text(member),
                        operands(listed(second), 1) )

                case _ =>
                  halt(m"only a member of a foreign value can be called")

          case Term.Apply(Term.Select(_, t"apply"), target, member, owner) =>
            val receiver = cast(expression(target, at(0)), dynamic.tpe)
            val name = text(member)

            if text(owner) == t"Optional" then chosen(name, receiver, Nil)
            else if method(text(owner), name) then invocation(receiver, name, Nil)
            else property(receiver, literal(name))

          case _ =>
            halt(m"the navigation is not one which was written here")

      assigned.lay(foreign(navigated)): (member, value) =>
        assignment(foreign(navigated), member, expression(value))

  def apply(value: Any): Js = new Js(value)
  extension (js: Js) def as[carrier]: carrier = Universal.cast[carrier](js.value)

  // The live JavaScript value which a `Foreign` holds, when it is one which a call yielded and
  // not a navigation.
  def held(foreign: Foreign): Any = foreign.expr match
    case Foreign.Expression.Literal(value) =>
      value

    case _ =>
      panic(m"the foreign value is a navigation which was never made")

  // Whether a JavaScript value is one which stands for no value: `null`, or `undefined`,
  // which Scala.js has as the unit value.
  def missing(value: Any): Boolean = value match
    case null    => true
    case _: Unit => true
    case _       => false

  // The name of the property an element of an array is, for the number it is indexed by.
  def position(index: Any): String = index match
    case index: Int => Integer.toString(index).nn
    case other      => panic(m"an array was indexed by a value which is not a number")

  // The live JavaScript value at a place within the navigation a `Foreign` holds: each step
  // of the place is the target of the node it is at, for zero, or the argument of that
  // number, counted from one; an index is argument one, and the values of a record are
  // numbered as arguments are.
  def reach(foreign: Foreign, place: Int*): Any =
    def recur(expression: Foreign.Expression, steps: List[Int]): Any = steps match
      case step :: rest =>
        expression match
          case Foreign.Expression.Select(target, _, _) =>
            recur(target, rest)

          case Foreign.Expression.Apply(target, arguments) =>
            recur(if step == 0 then target else arguments(step - 1), rest)

          case Foreign.Expression.Index(target, index) =>
            recur(if step == 0 then target else index, rest)

          case Foreign.Expression.Construct(_, arguments) =>
            recur(arguments(step - 1), rest)

          case Foreign.Expression.Record(_, values) =>
            recur(values(step - 1), rest)

          case _ =>
            panic(m"the foreign value is not the navigation it was read as")

      case _ =>
        expression match
          case Foreign.Expression.Literal(value) =>
            value

          case _ =>
            panic(m"the foreign value is a navigation which was never made")

    recur(foreign.expr, place)

  // Builds an `Encodable in Js` that also exposes the `Carrier` type the value is passed as.
  private def enc[self, carrier0](lambda: self => carrier0)
  :   (self is Encodable in Js) { type Carrier = carrier0 } =

    new Encodable:
      type Self = self
      type Form = Js
      type Carrier = carrier0
      def encoded(value: self): Js = Js(lambda(value))

  private def dec[self, carrier0](lambda: carrier0 => self)
  :   (self is Decodable in Js) { type Carrier = carrier0 } =

    new Decodable:
      type Self = self
      type Form = Js
      type Carrier = carrier0
      type Locus = Text
      def decoded(value: Js): self = lambda(value.as[carrier0])

  // JavaScript's sole number type is an IEEE-754 double, which Scala.js represents faithfully for
  // integral carriers up to 32 bits; the fixed-width Hypotenuse types canonicalise onto `Byte`/
  // `Short`/`Int` (all Scala.js `number`s), exactly as the `Wasm` form does. (`S64`/`U64` are
  // omitted: JS has no native 64-bit integer, so they cannot cross faithfully without `BigInt` — a
  // follow-up, mirroring the `Wasm` form's `list<T>`/float TODO.)
  given s8Encodable: ((S8 is Encodable in Js) { type Carrier = Byte }) = enc(_.byte)
  given s8Decodable: ((S8 is Decodable in Js) { type Carrier = Byte }) = dec(_.bits.s8)
  given s16Encodable: ((S16 is Encodable in Js) { type Carrier = Short }) = enc(_.short)
  given s16Decodable: ((S16 is Decodable in Js) { type Carrier = Short }) = dec(_.bits.s16)
  given s32Encodable: ((S32 is Encodable in Js) { type Carrier = Int }) = enc(_.int)
  given s32Decodable: ((S32 is Decodable in Js) { type Carrier = Int }) = dec(_.bits.s32)
  given u8Encodable: ((U8 is Encodable in Js) { type Carrier = Byte }) = enc(_.byte)
  given u8Decodable: ((U8 is Decodable in Js) { type Carrier = Byte }) = dec(_.bits.u8)
  given u16Encodable: ((U16 is Encodable in Js) { type Carrier = Short }) = enc(_.bits.s16.short)
  given u16Decodable: ((U16 is Decodable in Js) { type Carrier = Short }) = dec(_.bits.u16)
  given u32Encodable: ((U32 is Encodable in Js) { type Carrier = Int }) = enc(_.bits.s32.int)
  given u32Decodable: ((U32 is Decodable in Js) { type Carrier = Int }) = dec(_.bits.u32)
  // A call made for its effect yields nothing which is read.
  given unitDecodable: ((Unit is Decodable in Js) { type Carrier = Any }) = dec(_ => ())

  // A JavaScript value which no Scala type stands for crosses as it is, held by a `Foreign` of
  // the foreign type the ecosystem's definitions give it.
  given foreignEncodable: [foreign <: Foreign] => (foreign is Encodable in Js) =
    enc[foreign, Any](held(_))

  given foreignDecodable: [foreign <: Foreign] => (foreign is Decodable in Js) =
    dec[foreign, Any]: value =>
      Universal.cast[foreign](Foreign.make(Foreign.Expression.Literal(value)))

  // A value which may be absent is JavaScript's `null` when it is: `undefined`, which
  // Scala.js has as the unit value, is read as absent too.
  given optionalEncodable: [value]
  =>  ( encodable: value is Encodable in Js )
  =>  ( Optional[value] is Encodable in Js ) =
    enc[Optional[value], Any](_.lay(null)(encodable.encoded(_).value))

  given optionalDecodable: [value]
  =>  ( decodable: value is Decodable in Js )
  =>  ( Optional[value] is Decodable in Js ) =
    dec[Optional[value], Any]:
      case null    => Unset
      case _: Unit => Unset
      case value   => decodable.decoded(Js(value))

  // A JavaScript array is read as a list of what its elements are read as, in order. Anything
  // which has a `length` and is indexed is read so, as a `sequence` and a `FrozenArray` are.
  given listDecodable: [element]
  =>  ( decodable: element is Decodable in Js )
  =>  ( List[element] is Decodable in Js ) =
    dec[List[element], Any]: value =>
      JsArray.elements(value).map: element => decodable.decoded(Js(element))

  given sequenceDecodable: [element]
  =>  ( decodable: element is Decodable in Js )
  =>  ( Sequence[element] is Decodable in Js ) =
    dec[Sequence[element], Any]: value =>
      JsArray.elements(value).map { element => decodable.decoded(Js(element)) }.to[Sequence]

  given intEncodable: ((Int is Encodable in Js) { type Carrier = Int }) = enc(identity)
  given intDecodable: ((Int is Decodable in Js) { type Carrier = Int }) = dec(identity)
  given doubleEncodable: ((Double is Encodable in Js) { type Carrier = Double }) = enc(identity)
  given doubleDecodable: ((Double is Decodable in Js) { type Carrier = Double }) = dec(identity)
  given boolEncodable: ((Boolean is Encodable in Js) { type Carrier = Boolean }) = enc(identity)
  given boolDecodable: ((Boolean is Decodable in Js) { type Carrier = Boolean }) = dec(identity)
  given textEncodable: ((Text is Encodable in Js) { type Carrier = String }) = enc(_.s)
  given textDecodable: ((Text is Decodable in Js) { type Carrier = String }) = dec(_.tt)

  // An address crosses as its text. It is read from the text JavaScript makes of a value,
  // which for a `URL` is the address it is of.
  given urlEncodable: [url: Abstractable across Urls to Text]
  =>  ( (url is Encodable in Js) { type Carrier = String } ) =
    enc(_.generic.s)

  given urlDecodable: [url] => (instantiable: url is Instantiable across Urls from Text)
  =>  ( url is Decodable in Js ) =
    dec[url, Any]: value => instantiable(Universal.toString(value).tt)

// A value marshalled to the carrier type it crosses a JavaScript call boundary as.
final class Js(val value: Any)
