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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

// An instance which gives way to those in `Discernible` itself: where a string is compared, this
// one would do for it too.
transparent trait Discernible2:
  // A character or a string, each by its own equality, and never one equal to the other.
  given charOrString: ((Char | String) is Discernible) =
    scala.Universal.cast[(Char | String) is Discernible](proscenium.Equatable.Universal)

import scala.quoted.*

// When two values are the same, and a hash of each which agrees: equality and hashing as one
// thing, so that they cannot disagree. An instance stands for a single *canonical form*, a
// sequence of 64-bit words read from a value. Two values are equal when their words are the
// same; the hash is a fold of `step` over the words, finished by `finish`. Equal values
// therefore have equal hashes because both are read from the same words, and not because
// anybody took care that they should.
//
// That is why there is no way to write an instance by hand: `Discernible` is sealed, and the
// one class which extends it cannot be constructed outside this package. Instances are those
// given here for the primitive types, those `derived` for a product or a sum from the
// instances of its parts, and those made `by` projections of a value onto parts which have
// them. A macro writes each as straight-line code over the fields: a comparison which stops
// at the first difference, and a fold.
//
// `residual` is equality for two values whose hashes are already known to be the same, which
// a hash table knows whenever it has matched a stored hash. `step` is a bijection in each of
// its arguments, and `finish` is a bijection, so if two folds end the same and every word
// but one was the same, that one was too: `residual` leaves one part uncompared. For an
// `Exact` instance, whose canonical form is a single word, nothing at all remains to compare.
//
// A product is exact when it has one part which is, and also when its parts are primitives
// which fit in sixty-four bits together — two `Int`s, or an `Int`, a `Short` and a `Boolean` —
// since those are packed side by side into one word.
object Discernible extends Aggregate, Discernible2:
  // A type which has one value, and what that value is: an instance for a union of such types
  // with one other type — `Unset | Text` — is made from that other type's instance, and
  // knows the one value for itself and nothing else.
  object Sole:
    def apply[self](single: self): self is Sole = new Sole:
      type Self = self
      def value: self = single

  trait Sole extends scala.caps.Pure:
    type Self
    def value: Self

  // One word folded into the state. For a fixed word it is a bijection of the state, and for
  // a fixed state a bijection of the word: `residual` depends on both.
  inline def step(state: Long, word: Long): Long =
    java.lang.Long.rotateLeft((state + word)*0x9E3779B97F4A7C15L, 29)

  // The last mixing of a fold, a bijection (MurmurHash3's 64-bit finaliser).
  inline def finish(state: Long): Long =
    val first = (state ^ (state >>> 33))*0xFF51AFD7ED558CCDL
    val second = (first ^ (first >>> 33))*0xC4CEB9FE1A85EC53L
    second ^ (second >>> 33)

  // The word each primitive is: its value, or for a floating-point number its bits, with every
  // NaN the same. The macro reads a primitive field with these directly, and the instances
  // below are written with them, so the two cannot differ.
  inline def word(value: Int): Long = value.toLong
  inline def word(value: Long): Long = value
  inline def word(value: Short): Long = value.toLong
  inline def word(value: Byte): Long = value.toLong
  inline def word(value: Char): Long = value.toLong
  inline def word(value: Boolean): Long = if value then 1L else 0L
  inline def word(value: Double): Long = java.lang.Double.doubleToLongBits(value)
  inline def word(value: Float): Long = java.lang.Float.floatToIntBits(value).toLong

  // The one class of instances. Its constructor is this package's alone: the instances here,
  // and the code this file's macros generate, are all there are.
  abstract class Derived[self] @scala.annotation.publicInBinary private[proscenium] ()
  extends Discernible:

    type Self = self

  // An instance whose canonical form is one word which no two unequal values share: its
  // values are equal exactly when their words are, and so exactly when their hashes are.
  abstract class Exact[self] @scala.annotation.publicInBinary private[proscenium] ()
  extends Derived[self]:

    def word(value: self): Long
    def digest(value: self): Long = step(0L, word(value))
    def hash(value: self): Long = finish(step(0L, word(value)))
    def hash(value: self, seed: Long): Long = finish(step(seed, word(value)))
    def equal(left: self, right: self): Boolean = word(left) == word(right)
    def residual(left: self, right: self): Boolean = true

  object Ints extends Exact[Int]:
    def word(value: Int): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  object Longs extends Exact[Long]:
    def word(value: Long): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  object Shorts extends Exact[Short]:
    def word(value: Short): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  object Bytes extends Exact[Byte]:
    def word(value: Byte): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  object Chars extends Exact[Char]:
    def word(value: Char): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  object Booleans extends Exact[Boolean]:
    def word(value: Boolean): Long = Discernible.word(value)
    private[proscenium] override def native: Boolean = true

  // By their bits: a NaN is the same as a NaN, and zero is not negative zero, which is where
  // these part from `==`.
  object Doubles extends Exact[Double]:
    def word(value: Double): Long = Discernible.word(value)

  object Floats extends Exact[Float]:
    def word(value: Float): Long = Discernible.word(value)

  // A string keeps its hash code once it has it, and compares itself with an intrinsic, so
  // the unseeded hash is a mixing of the one and equality is the other: nothing here is
  // slower than `hashCode` and `equals`. The seeded hash reads every character, for a caller
  // (a Bloom filter) who needs more than the hash code's thirty-two bits.
  object Strings extends Derived[String]:
    def digest(value: String): Long = scala.Universal.hashCode(value).toLong
    def hash(value: String): Long = finish(scala.Universal.hashCode(value).toLong)

    def hash(value: String, seed: Long): Long =
      @scala.annotation.tailrec
      def recur(index: Int, state: Long): Long =
        if index == scala.Primitive.length(value) then finish(state)
        else recur(index + 1, step(state, scala.Primitive.charAt(value, index).toLong))

      recur(0, step(seed, scala.Primitive.length(value).toLong))

    def equal(left: String, right: String): Boolean = scala.Universal.equals(left, right)
    def residual(left: String, right: String): Boolean = scala.Universal.equals(left, right)
    private[proscenium] override def native: Boolean = true

  given int: Ints.type = Ints
  given long: Longs.type = Longs
  given short: Shorts.type = Shorts
  given byte: Bytes.type = Bytes
  given char: Chars.type = Chars
  given boolean: Booleans.type = Booleans
  given unit: Aggregate.Units.type = Aggregate.Units
  given double: Doubles.type = Doubles
  given float: Floats.type = Floats

  // A subtype of a string, such as an opaque type bounded by it, is told apart as a string is.
  // There is no other instance for `String` itself: one would be chosen first for a collection
  // of the subtype, whose element type would then be inferred as `String`.
  given string: [string <: String] => (string is Discernible) =
    scala.Universal.cast[string is Discernible](Strings)

  // The instance for a product, from those of its fields, or for a sum, from those of its
  // variants: what `derives Discernible` calls.
  inline def derived[self]: self is Discernible = ${derivation[self]}

  // An instance which tells values apart by the parts of them the projections give, and by
  // nothing else —
  //     Discernible.by[Role](_.name, _.act)
  // Each part must have an instance of its own, except that a text may be projected onto a text,
  // as `Discernible.by[Text](_.lower)` does, to be compared as texts ordinarily are. Two values
  // which agree in every part are the same value, however else they differ.
  inline def by[self](inline projections: (self -> Any)*): self is Discernible =
    ${projection[self]('projections)}

  // What is read from a value: a primitive, which is its own word; a part with an `Exact`
  // instance, whose word is read; or a part with any other, whose hash stands for it.
  private enum Part:
    case Primitive
    case Precise
    case Lossy

  // What is found for a type which has no instance given for it. A union of types which have
  // one value each (`null`, an object, a `Sole` type) with one other type has an instance
  // made from that type's; so has one such type alone, such as `Unset`, compared by identity;
  // anything else has none, and asking for one is an error which names the type.
  def fallback[self: Type](using Quotes): Expr[self is Discernible] =
    import quotes.reflect.*

    def members(tpe: TypeRepr): scala.List[TypeRepr] = tpe.dealias match
      case OrType(left, right)      => members(left) ++ members(right)
      case AnnotatedType(parent, _) => members(parent)
      case other                    => scala.List(other)

    def plain(tpe: TypeRepr): TypeRepr = tpe match
      case AnnotatedType(parent, _) => plain(parent)
      case other                    => other

    def singleton(tpe: TypeRepr): Option[Expr[AnyRef]] = tpe match
      case reference: TermRef
      if reference.termSymbol.flags.is(Flags.Module) || reference.termSymbol.flags.is(Flags.Enum) =>
        Some('{scala.Universal.cast[AnyRef](${Ref.term(reference).asExpr})})

      case tpe if tpe.typeSymbol.flags.is(Flags.Module) =>
        Some('{scala.Universal.cast[AnyRef](${Ref(tpe.typeSymbol.companionModule).asExpr})})

      case _ =>
        None

    def sole(tpe: TypeRepr): Option[Expr[Sole]] = tpe.asType match
      case '[single] => Expr.summon[single is Sole]
      case _         => None

    // In a union, an enum whose every case is a singleton stands for those singletons, so that
    // a union of such enums, which no instance serves, is compared as a union of objects.
    def cases(tpe: TypeRepr): scala.List[TypeRepr] =
      val symbol = tpe.typeSymbol
      val children = symbol.children

      if symbol.isClassDef && symbol.flags.is(Flags.Enum) && children.nonEmpty &&
        children.forall(_.isTerm)
      then children.map(_.termRef)
      else scala.List(tpe)

    // An enum which is a member of objects only, and whose every case is a singleton, is so
    // expanded on its own, too: its values are its cases, compared by identity, as a union of
    // objects is. One declared in a method or a class is not, since its cases cannot be named
    // from wherever the instance is made.
    def static(symbol: Symbol): Boolean =
      symbol.exists &&
        (symbol.isPackageDef || symbol.flags.is(Flags.Module) && static(symbol.owner))

    val parts = members(TypeRepr.of[self])

    val all =
      if parts.length > 1 then parts.flatMap(cases(_))
      else parts.flatMap: part =>
        val symbol = part.typeSymbol
        if symbol.exists && static(symbol.maybeOwner) then cases(part) else scala.List(part)

    val nulls = all.filter(_ =:= TypeRepr.of[Null])
    val objects = all.flatMap(singleton(_))

    val soles =
      all.filter { tpe => !nulls.contains(tpe) && singleton(tpe).isEmpty }.flatMap(sole(_))

    val others = all.filter: tpe =>
      !nulls.contains(tpe) && singleton(tpe).isEmpty && sole(tpe).isEmpty

    // A type with no instance has no equality, and the error names the type. A union with
    // types of one value each is still served, by its other member's.
    def absent: Expr[self is Discernible] =
      report.errorAndAbort
        ( s"${plain(TypeRepr.of[self]).show} has no Discernible instance: it has no `==`, and " +
          "cannot be a key, until its type `derives Discernible` or is given an instance" )

    // An intersection, such as `Tragedy & Product`, which a bound on a type parameter makes, is
    // compared by the instance of the first of its parts which has one: its values are all
    // values of that part.
    lazy val conjunct: Option[Expr[self is Discernible]] =
      def parts(tpe: TypeRepr): scala.List[TypeRepr] = tpe.dealias match
        case AndType(left, right)     => parts(left) ++ parts(right)
        case AnnotatedType(parent, _) => parts(parent)
        case other                    => scala.List(other)

      plain(TypeRepr.of[self].dealias) match
        case AndType(_, _) =>
          parts(TypeRepr.of[self]).iterator.map: part =>
            part.asType match
              case '[part] => Expr.summon[part is Discernible]
              case _       => None

          . collectFirst:
              case Some(instance) => '{scala.Universal.cast[self is Discernible]($instance)}

        case _ =>
          None

    // A union of literals of one primitive type, such as `32 | 64`, is compared as that type.
    def literal: Option[Expr[self is Discernible]] =
      val widened = all.collect { case constant: ConstantType => constant.widen }

      if widened.length != all.length || widened.isEmpty then None
      else if !widened.forall(_ =:= widened.head) then None
      else widened.head.asType match
        case '[primitive] => Expr.summon[primitive is Discernible].map: instance =>
          '{scala.Universal.cast[self is Discernible]($instance)}

        case _ =>
          None

    // The class a member's values have at runtime, boxed for a primitive and seen through an
    // opaque alias, so that a value can be told to be of it.
    def runtime(tpe: TypeRepr): Option[Symbol] =
      val dealiased = tpe.dealias
      val tops = scala.List(defn.AnyClass, defn.AnyRefClass, defn.ObjectClass, defn.MatchableClass)

      def boxed(symbol: Symbol): Symbol =
        val boxes =
          scala.List
            ( defn.IntClass     -> TypeRepr.of[java.lang.Integer],
              defn.LongClass    -> TypeRepr.of[java.lang.Long],
              defn.ShortClass   -> TypeRepr.of[java.lang.Short],
              defn.ByteClass    -> TypeRepr.of[java.lang.Byte],
              defn.CharClass    -> TypeRepr.of[java.lang.Character],
              defn.BooleanClass -> TypeRepr.of[java.lang.Boolean],
              defn.DoubleClass  -> TypeRepr.of[java.lang.Double],
              defn.FloatClass   -> TypeRepr.of[java.lang.Float] )

        val box = boxes.find: (primitive, _) => scala.Universal.equal(symbol, primitive)
        box.fold(symbol)(_(1).typeSymbol)

      dealiased match
        case _: ConstantType | _: TermRef => None

        // An intersection such as `String & Pure` is of the class among its parts; a trait
        // which is only declared, as `Pure` is, may not be among a value's runtime types.
        case AndType(left, right) =>
          val classes = scala.List(left, right).flatMap(runtime(_))
          val concrete = classes.filter(!_.flags.is(Flags.Trait))
          if concrete.length == 1 then concrete.headOption else None

        case _ =>
          val symbol = dealiased.typeSymbol

          if symbol.flags.is(Flags.Opaque) then dealiased match
            case reference: TypeRef => runtime(reference.translucentSuperType)

            case AppliedType(constructor: TypeRef, arguments) =>
              runtime(constructor.translucentSuperType.appliedTo(arguments))

            case _ => None
          else if !symbol.isClassDef || tops.exists(scala.Universal.equal(symbol, _)) then None
          else Some(boxed(symbol))

    // A case of a sealed type, or an enum's case, which has no instance of its own is compared
    // by the instance of the sealed type, the same notion of equality its values have there.
    def inherited(members: scala.List[TypeRepr]): Option[Expr[Discernible]] = members match
      // Each sealed parent is asked for by its own type, and not as any supertype of the case,
      // which `Equatable.unions` would answer by asking again for the case itself.
      // Not within the parent or its companion, where the parent's instance may be the one
      // being made, and asking for it would make it of itself.
      case scala.List(member) =>
        def owners(symbol: Symbol): scala.List[Symbol] =
          if symbol.isNoSymbol || symbol.isPackageDef then scala.Nil
          else symbol :: owners(symbol.owner)

        val enclosing = owners(Symbol.spliceOwner)

        def within(parent: Symbol): Boolean =
          enclosing.exists: owner =>
            scala.Universal.equal(owner, parent) ||
              scala.Universal.equal(owner, parent.companionClass) ||
              scala.Universal.equal(owner, parent.companionModule.moduleClass)

        val parents =
          member.baseClasses.drop(1).filter(_.flags.is(Flags.Sealed)).filter(!within(_))

        parents.iterator.map(member.baseType(_)).map: parent =>
          parent.asType match
            case '[parent] => Expr.summon[parent is Discernible]

        . collectFirst { case Some(instance) => instance }

      case _ =>
        None

    // A union of members which each have an instance, and whose runtime classes are distinct
    // with none a subclass of another, is compared member by member.
    def union(members: scala.List[TypeRepr]): Option[Expr[Discernible]] =
      if members.length < 2 then None else
        val classes = members.map(runtime(_))

        if classes.exists(_.isEmpty) then None else
          val symbols = classes.map(_.get)

          val overlapping = symbols.indices.exists: left =>
            symbols.indices.exists: right =>
              left != right && symbols(left).typeRef.derivesFrom(symbols(right))

          if overlapping then None else
            val instances = members.map: member =>
              member.asType match
                case '[part] => Expr.summon[Discernible { type Self >: part }]

            if instances.exists(_.isEmpty) then None else
              val classList = symbols.map: symbol =>
                Literal(ClassOfConstant(symbol.typeRef)).asExprOf[Class[?]]

              Some:
                val classVector =
                  '{proscenium.List[Class[?]](${Varargs(classList)}*)}

                val found = Varargs(instances.map(_.get))
                val instanceVector = '{proscenium.List[Discernible]($found*)}

                if CompilationInfo.XmacroSettings.contains("proscenium.unionCensus")
                then report.warning(s"${TypeRepr.of[self].show} is compared member by member")

                '{new Aggregate.Union[self]($classVector, $instanceVector)}

    if conjunct.isDefined then conjunct.get
    else if literal.isDefined then literal.get
    else if all.isEmpty || nulls.isEmpty && objects.isEmpty && soles.isEmpty then
      val cast = union(others).orElse(inherited(others)).map: instance =>
        '{scala.Universal.cast[self is Discernible]($instance)}

      cast.getOrElse(absent)
    else
      val objectList = '{proscenium.List[AnyRef](${Varargs(objects)}*)}
      val soleList = '{proscenium.List[Sole](${Varargs(soles)}*)}
      val nullable = Expr(nulls.nonEmpty)

      if others.isEmpty
      then '{new Aggregate.Alternative[self](null, $objectList, $soleList, $nullable)}
      else others.reduce(OrType(_, _)).asType match
        case '[rest] =>
          Expr.summon[Discernible { type Self >: rest }].orElse(union(others)) match
            case Some(instance) =>
              '{new Aggregate.Alternative[self]($instance, $objectList, $soleList, $nullable)}

            case None =>
              absent

  def derivation[self: Type](using Quotes): Expr[self is Discernible] =
    import quotes.reflect.*

    val root = TypeRepr.of[self].dealias
    new Deriver[quotes.type](using quotes)(root.typeSymbol).instance[self](root)

  def projection[self: Type](projections: Expr[scala.Seq[self -> Any]])(using Quotes)
  :   Expr[self is Discernible] =

    import quotes.reflect.*

    val deriver = new Deriver[quotes.type](using quotes)(Symbol.noSymbol)

    projections match
      case Varargs(lambdas) =>
        val readers = lambdas.map { lambda => deriver.reader(lambda.asTerm) }.toList

        // The instance for such a part would be sought where this one is being given, and
        // could be this one: an instance which asks itself, without end. A string projected from
        // a string is the exception, since it is compared by `Strings` without any search.
        val string = TypeRepr.of[self] =:= TypeRepr.of[String]

        if !string && readers.exists(_.tpe =:= TypeRepr.of[self]) then
          val advice = "project it onto a type which has an instance already"
          report.errorAndAbort(s"a projection cannot give the type it is a projection of; $advice")

        deriver.product[self](readers)

      case _ =>
        report.errorAndAbort("the projections must be written out where the instance is made")

  private class Deriver[context <: Quotes & scala.Singleton](using val quotes: context)
    ( rootSymbol: quotes.reflect.Symbol ):

    import quotes.reflect.*

    // A way to read one part of a value, of type `tpe`: a field of it; a projection of it, as
    // the parameter and the body of the lambda that was written; or, with neither, the value
    // itself, seen as one variant of a sum.
    final class Reader
      ( val tpe: TypeRepr, val field: Option[Symbol], val lambda: Option[(Symbol, Term)] )

    // A part ready to be folded and compared. `instance` is absent for a primitive, and is
    // otherwise a reference to the part's instance, bound once; or, for a part which contains
    // the type being derived, the search for it, made anew wherever it is used, so that the
    // instance being built is not needed in order to build it.
    final class Member(val reader: Reader, val part: Part, val instance: Option[Term])

    private def primitive(tpe: TypeRepr): Boolean =
      tpe =:= TypeRepr.of[Int] || tpe =:= TypeRepr.of[Long] || tpe =:= TypeRepr.of[Short] ||
        tpe =:= TypeRepr.of[Byte] || tpe =:= TypeRepr.of[Char] || tpe =:= TypeRepr.of[Boolean] ||
        tpe =:= TypeRepr.of[Double] || tpe =:= TypeRepr.of[Float]

    // How many bits of its word a primitive needs: its word, cut to that many, is still its
    // own for each value.
    private def width(tpe: TypeRepr): Int =
      if tpe =:= TypeRepr.of[Boolean] then 1
      else if tpe =:= TypeRepr.of[Byte] then 8
      else if tpe =:= TypeRepr.of[Short] || tpe =:= TypeRepr.of[Char] then 16
      else if tpe =:= TypeRepr.of[Int] || tpe =:= TypeRepr.of[Float] then 32
      else 64

    // Several primitives which fit in sixty-four bits together are one word: each cut to its
    // width, side by side. No two different sets of values make the same word.
    private def packable(members: scala.List[Member]): Boolean =
      members.length > 1 &&
        members.forall { member => scala.Universal.equal(member.part, Part.Primitive) } &&
        members.map { member => width(member.reader.tpe) }.sum <= 64

    private def packed(members: scala.List[Member], value: Term): Expr[Long] =
      members.foldLeft('{0L}: Expr[Long]): (state, member) =>
        val bits = width(member.reader.tpe)
        val mask = (1L << bits) - 1L
        '{($state << ${Expr(bits)}) | (${wordOf(member, value, None)} & ${Expr(mask)})}

    // Whether a part's type leads back to the type being derived: it is that type, or has it
    // among its type arguments, or is a case class or a sealed type whose own fields or
    // variants lead back to it. Two records which each hold the other are each a part of
    // themselves, and neither instance can be built by first building the other.
    private def recursive(tpe: TypeRepr): Boolean =
      !scala.Universal.equal(rootSymbol, Symbol.noSymbol) && reaches(tpe, scala.Nil)

    private def reaches(tpe: TypeRepr, seen: scala.List[Symbol]): Boolean = tpe.dealias match
      case OrType(left, right)  => reaches(left, seen) || reaches(right, seen)
      case AndType(left, right) => reaches(left, seen) || reaches(right, seen)

      case plain =>
        val symbol = plain.typeSymbol

        def within: Boolean =
          if !symbol.isClassDef || seen.exists(scala.Universal.equal(_, symbol)) then false
          else if symbol.flags.is(Flags.Case) then
            symbol.caseFields.exists: field => reaches(plain.memberType(field), symbol :: seen)
          else if symbol.flags.is(Flags.Sealed) then
            symbol.children.exists: child =>
              child.isClassDef && reaches(child.typeRef, symbol :: seen)
          else
            false

        scala.Universal.equal(symbol, rootSymbol) || plain.typeArgs.exists(reaches(_, seen)) ||
          within

    private def precision(instance: Term): Part =
      if instance.tpe.widen <:< TypeRepr.of[Exact[?]] then Part.Precise else Part.Lossy

    def reader(lambda: Term): Reader = lambda match
      case Inlined(_, _, body)    => reader(body)
      case Typed(body, _)         => reader(body)
      case Block(scala.Nil, body) => reader(body)

      case Block(scala.List(definition: DefDef), _: Closure) =>
        val parameter = definition.termParamss.head.params.head.symbol
        val body = definition.rhs.get
        new Reader(body.tpe.widen, None, Some((parameter, body)))

      case other =>
        report.errorAndAbort("a projection must be written as a lambda", other.pos)

    private def read(reader: Reader, value: Term): Term = reader.lambda match
      case Some((parameter, body)) =>
        val map = new TreeMap:
          override def transformTerm(tree: Term)(owner: Symbol): Term = tree match
            case ident: Ident if scala.Universal.equal(ident.symbol, parameter) => value
            case other                                     => super.transformTerm(other)(owner)

        map.transformTerm(body)(Symbol.spliceOwner).changeOwner(Symbol.spliceOwner)

      case None => reader.field match
        case Some(field) =>
          Select(value, field)

        case None => reader.tpe.asType match
          case '[variant] => '{Universal.cast[variant](${value.asExpr})}.asTerm
          case _          => report.errorAndAbort(s"${reader.tpe.show} is not a type of values")

    // The word of a primitive part.
    private def primitiveWord(term: Term): Expr[Long] = term.tpe.widen.asType match
      case '[Int]     => '{Discernible.word(${term.asExprOf[Int]})}
      case '[Long]    => '{Discernible.word(${term.asExprOf[Long]})}
      case '[Short]   => '{Discernible.word(${term.asExprOf[Short]})}
      case '[Byte]    => '{Discernible.word(${term.asExprOf[Byte]})}
      case '[Char]    => '{Discernible.word(${term.asExprOf[Char]})}
      case '[Boolean] => '{Discernible.word(${term.asExprOf[Boolean]})}
      case '[Double]  => '{Discernible.word(${term.asExprOf[Double]})}
      case '[Float]   => '{Discernible.word(${term.asExprOf[Float]})}
      case _          => report.errorAndAbort(s"${term.tpe.widen.show} is not a primitive")

    private def call(instance: Term, name: String, arguments: scala.List[Term]): Term =
      Select.overloaded(instance, name, scala.Nil, arguments)

    // Each term bound to a value, once, around what `body` makes of the references to them.
    private def binding[result: Type](terms: scala.List[Term])
      ( body: scala.List[Term] => Expr[result] )
    :   Expr[result] =

      terms match
        case scala.Nil =>
          body(scala.Nil)

        case scala.::(head, tail) => head.tpe.widen.asType match
          case '[bound] =>
            ' {
                val instance: bound = ${head.asExprOf[bound]}
                ${binding[result](tail) { references => body('instance.asTerm :: references) }}
              }

          case _ =>
            report.errorAndAbort(s"${head.tpe.widen.show} is not a type of values")

    // Whether an instance which was found is made by `Equatable.unions`, or is the universal one.
    private def fallen(tree: Term): Boolean =
      val fallback = Symbol.requiredModule("proscenium.Equatable").methodMember("unions")
      val instance = TypeRepr.of[Equatable.Universal.type].termSymbol

      val accumulator = new TreeAccumulator[Boolean]:
        def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean =
          found || fallback.contains(tree.symbol) || scala.Universal.equal(tree.symbol, instance) ||
            foldOverTree(found, tree)(owner)

      accumulator.foldTree(false, tree)(Symbol.spliceOwner)

    private def search(tpe: TypeRepr): Term = tpe.asType match
      case '[part] =>
        Expr.summon[part is Discernible] match
          case Some(instance) => instance.asTerm
          case None           => report.errorAndAbort(s"${tpe.show} has no Discernible instance")

      case _ =>
        report.errorAndAbort(s"${tpe.show} is not a type of values")

    // The members for the readers and the instances found for them, taking a reference from
    // `references` for each instance which was bound.
    private def allotted
      ( sought: scala.List[(Reader, Option[Term])], references: scala.List[Term] )
    :   scala.List[Member] =

      sought match
        case scala.Nil =>
          scala.Nil

        case scala.::((reader, None), tail) =>
          new Member(reader, Part.Primitive, None) :: allotted(tail, references)

        case scala.::((reader, Some(found)), tail) =>
          if recursive(reader.tpe)
          then new Member(reader, precision(found), Some(found)) :: allotted(tail, references)
          else
            val member = new Member(reader, precision(found), Some(references.head))
            member :: allotted(tail, references.tail)

    private def wordOf(member: Member, value: Term, seed: Option[Expr[Long]]): Expr[Long] =
      val part = read(member.reader, value)

      member.part match
        case Part.Primitive => primitiveWord(part)
        case Part.Precise   => call(member.instance.get, "word", scala.List(part)).asExprOf[Long]

        case Part.Lossy =>
          val word = seed match
            case Some(seed) => call(member.instance.get, "hash", scala.List(part, seed.asTerm))
            case None       => call(member.instance.get, "digest", scala.List(part))

          word.asExprOf[Long]

    private def same(member: Member, left: Term, right: Term, residual: Boolean): Expr[Boolean] =
      member.part match
        case Part.Primitive | Part.Precise =>
          '{${wordOf(member, left, None)} == ${wordOf(member, right, None)}}

        case Part.Lossy =>
          val name = if residual then "residual" else "equal"
          val parts = scala.List(read(member.reader, left), read(member.reader, right))
          call(member.instance.get, name, parts).asExprOf[Boolean]

    private def fold(members: scala.List[Member], value: Term, seed: Option[Expr[Long]])
    :   Expr[Long] =

      val start: Expr[Long] = seed.getOrElse('{0L})

      members.foldLeft(start): (state, member) =>
        '{Discernible.step($state, ${wordOf(member, value, seed)})}

    // The parts compared in turn, those which are single words first. With `residual`, one
    // part goes uncompared — an exact one, which the matching hashes prove the same — or,
    // if none is exact, the last is compared by its own `residual`.
    private def conjunction
      ( members: scala.List[Member], left: Term, right: Term, residual: Boolean )
    :   Expr[Boolean] =

      val (words, others) =
        members.partition: member => !scala.Universal.equal(member.part, Part.Lossy)

      val tests: scala.List[Expr[Boolean]] =
        if !residual then (words ++ others).map(same(_, left, right, false))
        else if words.nonEmpty then (words.tail ++ others).map(same(_, left, right, false))
        else if others.isEmpty then scala.Nil
        else others.init.map(same(_, left, right, false)) :+ same(others.last, left, right, true)

      tests.reduceOption { (first, second) => '{$first && $second} }.getOrElse('{true})

    def product[self: Type](readers: scala.List[Reader]): Expr[self is Discernible] =
      val string = TypeRepr.of[String]
      val own = TypeRepr.of[self] =:= string

      val sought: scala.List[(Reader, Option[Term])] = readers.map: reader =>
        if primitive(reader.tpe) then (reader, None)
        else if own && reader.tpe =:= string then (reader, Some('{Discernible.Strings}.asTerm))
        else (reader, Some(search(reader.tpe)))

      val bound: scala.List[Term] = sought.flatMap: (reader, found) =>
        if recursive(reader.tpe) then scala.Nil else found.toList

      binding[self is Discernible](bound): references =>
        allotted(sought, references) match
          case scala.List(member) if !scala.Universal.equal(member.part, Part.Lossy) =>
            // `hash` and `equal` are written out again, though `Exact` has them: there they
            // call `word` on whichever instance it is, and here the word is in place.
            ' {
                new Exact[self]:
                  def word(value: self): Long = ${wordOf(member, 'value.asTerm, None)}

                  override def hash(value: self): Long =
                    Discernible.finish(Discernible.step(0L, ${wordOf(member, 'value.asTerm, None)}))

                  override def equal(left: self, right: self): Boolean =
                    ${same(member, 'left.asTerm, 'right.asTerm, false)}
              }

          case members if packable(members) =>
            ' {
                new Exact[self]:
                  def word(value: self): Long = ${packed(members, 'value.asTerm)}

                  override def hash(value: self): Long =
                    Discernible.finish(Discernible.step(0L, ${packed(members, 'value.asTerm)}))

                  override def equal(left: self, right: self): Boolean =
                    ${conjunction(members, 'left.asTerm, 'right.asTerm, false)}
              }

          case members =>
            ' {
                new Derived[self]:
                  def digest(value: self): Long = ${fold(members, 'value.asTerm, None)}

                  def hash(value: self): Long =
                    Discernible.finish(${fold(members, 'value.asTerm, None)})

                  def hash(value: self, seed: Long): Long =
                    Discernible.finish(${fold(members, 'value.asTerm, Some('seed))})

                  def equal(left: self, right: self): Boolean =
                    ${conjunction(members, 'left.asTerm, 'right.asTerm, false)}

                  def residual(left: self, right: self): Boolean =
                    ${conjunction(members, 'left.asTerm, 'right.asTerm, true)}
              }

    // A value which can change is not the same value from one moment to the next: it has no
    // equality, and a hash of it would be stale as soon as it was kept.
    private def fields(tpe: TypeRepr): scala.List[Reader] =
      tpe.typeSymbol.caseFields.map: field =>
        if field.flags.is(Flags.Mutable) then
          val advice = "a type whose values can change cannot derive Discernible"
          report.errorAndAbort(s"the field ${field.name} of ${tpe.show} is a `var`; $advice")

        new Reader(tpe.memberType(field).widen, Some(field), None)

    // The member for each variant which has contents, in the order of the variants.
    private def variants
      ( found: scala.List[Option[(Reader, Term)]], references: scala.List[Term] )
    :   scala.List[Option[Member]] =

      found match
        case scala.Nil =>
          scala.Nil

        case scala.::(None, tail) =>
          None :: variants(tail, references)

        case scala.::(Some((reader, instance)), tail) =>
          val member = new Member(reader, precision(instance), Some(references.head))
          Some(member) :: variants(tail, references.tail)

    private def switch[result: Type](members: scala.List[Option[Member]], ordinal: Expr[Int])
      ( branch: Option[Member] => Expr[result] )
    :   Expr[result] =

      val cases = members.zipWithIndex.map: (member, index) =>
        CaseDef(Literal(IntConstant(index)), None, branch(member).asTerm)

      val absent = '{throw new java.lang.IllegalStateException("an unknown variant")}.asTerm
      Match(ordinal.asTerm, cases :+ CaseDef(Wildcard(), None, absent)).asExprOf[result]

    private def variantWord
      ( members: scala.List[Option[Member]],
        ordinal: Expr[Int],
        value:   Term,
        seed:    Option[Expr[Long]] )
    :   Expr[Long] =

      switch[Long](members, ordinal):
        case Some(member) => wordOf(member, value, seed)
        case None         => '{0L}

    private def variantSame
      ( members:  scala.List[Option[Member]],
        ordinal:  Expr[Int],
        left:     Term,
        right:    Term,
        residual: Boolean )
    :   Expr[Boolean] =

      switch[Boolean](members, ordinal):
        case Some(member) =>
          if residual && scala.Universal.equal(member.part, Part.Precise) then '{true}
          else same(member, left, right, residual)

        case None =>
          '{true}

    // A sum's canonical form is the ordinal of a value's variant, then the word or the hash of
    // the value as that variant. A sum of nothing but singletons is its ordinal, exactly.
    private def sum[self: Type](tpe: TypeRepr): Expr[self is Discernible] =
      val children = tpe.typeSymbol.children

      val mirror = Expr.summon[scala.deriving.Mirror.SumOf[self]].getOrElse:
        report.errorAndAbort(s"the variants of ${tpe.show} could not be enumerated")

      if children.forall(_.isTerm) then
        ' {
            val ordinals = $mirror

            new Exact[self]:
              def word(value: self): Long = ordinals.ordinal(value).toLong
          }
      else
        val found: scala.List[Option[(Reader, Term)]] = children.map: child =>
          if child.isTerm then None else
            if child.declaredTypes.exists(_.isTypeParam) then
              report.errorAndAbort(s"the variant ${child.name} of ${tpe.show} has type parameters")

            val variant = child.typeRef

            val instance = variant.asType match
              case '[variant] =>
                // A variant with no instance of its own is derived here, as the sum is: what
                // `Equatable.unions` would make for it is not its own.
                val existing =
                  Expr.summon[variant is Discernible].filter: found => !fallen(found.asTerm)

                existing.getOrElse(this.instance[variant](variant)).asTerm

              case _ =>
                report.errorAndAbort(s"${variant.show} is not a type of values")

            Some((new Reader(variant, None, None), instance))

        binding[self is Discernible](found.flatten.map(_(1))): references =>
          val members = variants(found, references)

          ' {
              val ordinals = $mirror

              new Derived[self]:
                def digest(value: self): Long =
                  val ordinal = ordinals.ordinal(value)
                  val word = ${variantWord(members, 'ordinal, 'value.asTerm, None)}
                  Discernible.step(Discernible.step(0L, ordinal.toLong), word)

                def hash(value: self): Long = Discernible.finish(digest(value))

                def hash(value: self, seed: Long): Long =
                  val ordinal = ordinals.ordinal(value)
                  val word = ${variantWord(members, 'ordinal, 'value.asTerm, Some('seed))}
                  Discernible.finish(Discernible.step(Discernible.step(seed, ordinal.toLong), word))

                def equal(left: self, right: self): Boolean =
                  val ordinal = ordinals.ordinal(left)

                  ordinal == ordinals.ordinal(right) &&
                    ${variantSame(members, 'ordinal, 'left.asTerm, 'right.asTerm, false)}

                def residual(left: self, right: self): Boolean =
                  val ordinal = ordinals.ordinal(left)

                  ordinal == ordinals.ordinal(right) &&
                    ${variantSame(members, 'ordinal, 'left.asTerm, 'right.asTerm, true)}
            }

    def instance[self: Type](tpe: TypeRepr): Expr[self is Discernible] =
      val symbol = tpe.typeSymbol

      if tpe.baseClasses.contains(Symbol.requiredClass("scala.caps.Mutable")) then
        val advice = "a type whose values can change cannot derive Discernible"
        report.errorAndAbort(s"${tpe.show} is mutable; $advice")

      if symbol.flags.is(Flags.Case) && !symbol.flags.is(Flags.Abstract)
      then product[self](fields(tpe))
      else if symbol.flags.is(Flags.Sealed) || symbol.flags.is(Flags.Enum) then sum[self](tpe)
      else
        val advice = "only a case class, an enum or a sealed trait can derive it"
        report.errorAndAbort(s"${tpe.show} cannot derive Discernible: $advice")

// See the companion. `equal` is `Equatable`'s; the two hashes and `residual` are added to it.
sealed trait Discernible extends Equatable:
  // A hash of the value: the same for two values which are equal, on every platform and in
  // every run.
  def hash(value: Self): Long

  // The state of the fold over the value before it is finished: `hash` is `finish` of this.
  // An instance made from others folds this for each part, so that a part is mixed once, by
  // the whole it is part of, and not finished twice.
  def digest(value: Self): Long

  // A hash from the fold begun at `seed`, which reads the whole of the value: different seeds
  // give hashes as good as independent of each other.
  def hash(value: Self, seed: Long): Long

  // Whether two values are equal, given that `hash` is the same for both.
  def residual(left: Self, right: Self): Boolean

  // Whether this instance agrees with `==` and `##`, so that a table written for those can
  // hold its keys.
  private[proscenium] def native: Boolean = false
