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
package larceny

import scala.collection.mutable as scm
import scala.language.adhocExtensions
import scala.util.chaining.*
import scala.util.control.NonFatal

import dotty.tools.*, dotc.*, util.*, reporting.*, core.*, config.Settings, Contexts.*

import proscenium.{==, !=}

object Subcompiler:
  // One diagnostic the compiler reported: what `demilitarize` returns. It records a diagnostic,
  // which may be a warning, and is not itself raised, so it is not an `Error`.
  object Diagnostic:
    // An ordinal from a newer compiler than this enum knows about must not raise (a
    // raising `apply` would make `doReport` silently drop the diagnostic, and every
    // `demilitarize` test expecting it would quietly stop testing anything); map
    // unknown ordinals to `NoExplanation` so the message still comes through.
    def apply
      ( ordinal: Int,
        message: String,
        focus:   String,
        start:   Int,
        offset:  Int,
        // No default: the case class's own synthesized `apply` already carries one for
        // `importance`, and Scala permits default arguments on only one overload of `apply`.
        level:   Int )
    :   Diagnostic =

      val reason =
        if ordinal < Diagnostic.Reason.values.length then Diagnostic.Reason.fromOrdinal(ordinal)
        else Diagnostic.Reason.NoExplanation

      new Diagnostic(reason, message, focus, start, offset, Importance(level))

    // Severity, named as `anthology.Compiler.Importance` and `harlequin`'s are. Larceny's plugin
    // component has no Soundness dependencies at all (`object plugin extends Component()`), so the
    // enum is restated here rather than imported; the case names are kept identical deliberately.
    object Importance:
      // dotc's diagnostic levels are `interfaces.Diagnostic`'s INFO(0), WARNING(1), ERROR(2). A
      // level outside that range would come from a compiler newer than this enum, and must not
      // raise for the same reason an unknown `Reason` ordinal must not: it would make `doReport`
      // drop the diagnostic silently. Treat anything unrecognised as an error, the safe default.
      def apply(level: Int): Importance =
        if level >= 0 && level < values.length then fromOrdinal(level) else Error

    // Compared, and used as keys, by the tests which read the errors a compilation reports. The
    // component is compiled without Proscenium as a root import, so the typeclass is named.
    enum Importance derives proscenium.Discernible:
      case Info, Warning, Error

    enum Reason derives proscenium.Discernible:
      case NoExplanation
      case EmptyCatchOrFinallyBlock                                                          // old
      case EmptyCatchBlock
      case EmptyCatchAndFinallyBlock
      case DeprecatedWithOperator
      case CaseClassMissingParamList
      case DuplicateBind
      case MissingIdent
      case TypeMismatch
      case NotAMember
      case EarlyDefinitionsNotSupported
      case TopLevelImplicitClass                                                             // old
      case ImplicitCaseClass
      case ImplicitClassPrimaryConstructorArity
      case ObjectMayNotHaveSelfType
      case TupleTooLong                                                                      // old
      case RepeatedModifier
      case InterpolatedStringError
      case UnboundPlaceholderParameter
      case IllegalStartSimpleExpr
      case MissingReturnType
      case YieldOrDoExpectedInForComprehension
      case ProperDefinitionNotFound
      case ByNameParameterNotSupported
      case WrongNumberOfTypeArgs
      case IllegalVariableInPatternAlternative
      case IdentifierExpected
      case AuxConstructorNeedsNonImplicitParameter
      case VarArgsParamMustComeLast
      case IllegalLiteral
      case PatternMatchExhaustivity
      case MatchCaseUnreachable
      case SeqWildcardPatternPos
      case IllegalStartOfSimplePattern
      case PkgDuplicateSymbol
      case ExistentialTypesNoLongerSupported
      case UnboundWildcardType
      case DanglingThisInPath                                                                // old
      case OverridesNothing
      case OverridesNothingButNameExists
      case ForwardReferenceExtendsOverDefinition
      case ExpectedTokenButFound
      case MixedLeftAndRightAssociativeOps
      case CantInstantiateAbstractClassOrTrait
      case UnreducibleApplication
      case OverloadedOrRecursiveMethodNeedsResultType
      case RecursiveValueNeedsResultType
      case CyclicReferenceInvolving
      case CyclicReferenceInvolvingImplicit
      case SuperQualMustBeParent
      case AmbiguousReference
      case MethodDoesNotTakeParameters
      case AmbiguousOverload
      case ReassignmentToVal
      case TypeDoesNotTakeParameters
      case ParameterizedTypeLacksArguments                                                   // old
      case VarValParametersMayNotBeCallByName
      case MissingTypeParameterFor
      case DoesNotConformToBound
      case DoesNotConformToSelfType
      case DoesNotConformToSelfTypeCantBeInstantiated
      case AbstractMemberMayNotHaveModifier
      case TopLevelCantBeImplicit                                                            // old
      case TypesAndTraitsCantBeImplicit
      case OnlyClassesCanBeAbstract
      case AbstractOverrideOnlyInTraits
      case TraitsMayNotBeFinal
      case NativeMembersMayNotHaveImplementation
      case OnlyClassesCanHaveDeclaredButUndefinedMembers
      case CannotExtendAnyVal
      case CannotHaveSameNameAs
      case ValueClassesMayNotDefineInner
      case ValueClassesMayNotDefineNonParameterField
      case ValueClassesMayNotDefineASecondaryConstructor
      case ValueClassesMayNotContainInitalization
      case ValueClassesMayNotBeAbstract
      case ValueClassesMayNotBeContainted
      case ValueClassesMayNotWrapAnotherValueClass
      case ValueClassParameterMayNotBeAVar
      case ValueClassNeedsExactlyOneValParam
      case OnlyCaseClassOrCaseObjectAllowed                                                  // old
      case ExpectedTopLevelDef                                                               // old
      case AnonymousFunctionMissingParamType
      case SuperCallsNotAllowedInlineable
      case NotAPath
      case WildcardOnTypeArgumentNotAllowedOnNew
      case FunctionTypeNeedsNonEmptyParameterList
      case WrongNumberOfParameters
      case DuplicatePrivateProtectedQualifier
      case ExpectedStartOfTopLevelDefinition
      case MissingReturnTypeWithReturnStatement
      case NoReturnFromInlineable
      case ReturnOutsideMethodDefinition
      case UncheckedTypePattern
      case ExtendFinalClass
      case EnumCaseDefinitionInNonEnumOwner
      case ExpectedTypeBoundOrEquals
      case ClassAndCompanionNameClash
      case TailrecNotApplicable
      case FailureToEliminateExistential
      case OnlyFunctionsCanBeFollowedByUnderscore
      case MissingEmptyArgumentList
      case DuplicateNamedTypeParameter
      case UndefinedNamedTypeParameter
      case IllegalStartOfStatement
      case TraitIsExpected
      case TraitRedefinedFinalMethodFromAnyRef
      case PackageNameAlreadyDefined
      case UnapplyInvalidNumberOfArguments
      case UnapplyInvalidReturnType
      case StaticFieldsOnlyAllowedInObjects
      case CyclicInheritance
      case BadSymbolicReference
      case UnableToExtendSealedClass
      case SymbolHasUnparsableVersionNumber
      case SymbolChangedSemanticsInVersion
      case UnableToEmitSwitch
      case MissingCompanionForStatic
      case PolymorphicMethodMissingTypeInParent
      case ParamsNoInline
      case JavaSymbolIsNotAValue
      case DoubleDefinition
      case MatchCaseOnlyNullWarning
      case ImportedTwice
      case TypeTestAlwaysDiverges
      case TermMemberNeedsNeedsResultTypeForImplicitSearch
      case ClassCannotExtendEnum
      case ValueClassParameterMayNotBeCallByName
      case NotAnExtractor
      case MemberWithSameNameAsStatic
      case PureExpressionInStatementPosition
      case TraitCompanionWithMutableStatic
      case LazyStaticField
      case StaticOverridingNonStaticMembers
      case OverloadInRefinement
      case NoMatchingOverload
      case StableIdentPattern
      case StaticFieldsShouldPrecedeNonStatic
      case IllegalSuperAccessor
      case TraitParameterUsedAsParentPrefix
      case UnknownNamedEnclosingClassOrObject
      case IllegalCyclicTypeReference
      case MissingTypeParameterInTypeApp
      case SkolemInInferred
      case ErasedTypesCanOnlyBeFunctionTypes
      case CaseClassMissingNonImplicitParamList
      case EnumerationsShouldNotBeEmpty
      case IllegalParameterInit
      case RedundantModifier
      case TypedCaseDoesNotExplicitlyExtendTypedEnum
      case IllegalRedefinitionOfStandardKind
      case NoExtensionMethodAllowed
      case ExtensionMethodCannotHaveTypeParams
      case ExtensionCanOnlyHaveDefs
      case UnexpectedPatternForSummonFrom
      case AnonymousInstanceCannotBeEmpty
      case TypeSpliceInValPattern                                                            // old
      case ModifierNotAllowedForDefinition
      case CannotExtendJavaEnum
      case InvalidReferenceInImplicitNotFoundAnnotation
      case TraitMayNotDefineNativeMethod
      case JavaEnumParentArgs
      case AlreadyDefined
      case CaseClassInInlinedCode
      case OverrideTypeMismatchError                                                         // old
      case OverrideError
      case MatchableWarning
      case CannotExtendFunction
      case LossyWideningConstantConversion
      case ImplicitSearchTooLarge
      case TargetNameOnTopLevelClass
      case NotClassType
      case MissingArgument
      case MissingImplicitArgument
      case CannotBeAccessed
      case InlineGivenShouldNotBeFunction
      case ValueDiscarding
      case UnusedNonUnitValue
      case ConstrProxyShadows
      case MissingArgumentList
      case MatchTypeScrutineeCannotBeHigherKinded
      case AmbiguousExtensionMethod
      case UnqualifiedCallToAnyRefMethod
      case NotConstant
      case ClosureCannotHaveInternalParameterDependencies
      case MatchTypeNoCases
      case UnimportedAndImported
      case ImplausiblePatternWarning
      case SynchronizedCallOnBoxedClass
      case VarArgsParamCannotBeGiven
      case ExtractorNotFound
      case PureUnitExpression
      case MatchTypeLegacyPattern
      case UnstableInlineAccessor
      case VolatileOnVal
      case ExtensionNullifiedByMember
      case ConstructorProxyNotValue
      case ContextBoundCompanionNotValue
      case InlinedAnonClassWarning
      case UnusedSymbol
      case TailrecNestedCal
      case FinalLocalDef
      case NonNamedArgumentInJavaAnnotation
      case QuotedTypeMissing
      case DeprecatedAssignmentSyntax
      case DeprecatedInfixNamedArgumentSyntax
      case GivenSearchPriority
      case EnumMayNotBeValueClasses
      case IllegalUnrollPlacement
      case ExtensionHasDefault
      case FormatInterpolationError
      case ValueClassCannotExtendAliasOfAnyVal
      case MatchIsNotPartialFunction
      case OnlyFullyDependentAppliedConstructorType
      case PointlessAppliedConstructorType
      case IllegalContextBounds
      case NamedPatternNotApplicable
      case UnnecessaryNn
      case ErasedNotPure
      case IllegalErasedDef
      case CannotInstantiateQuotedTypeVar
      case DefaultShadowsGiven
      case RecurseWithDefault
      case EncodedPackageName
      case CannotBeIncluded
      case OverrideClass
      case InferUnionWarning
      case TypeParameterShadowsType
      case PrivateShadowsType
      case AmbiguousTemplateName
      case IndentationWarning
      case IllegalIdentifier
      case ConcreteClassHasUnimplementedMethods

    // CompileErrorId → CompileError.Id → Subcompiler.Diagnostic.Id
    object Id:
      def unapply(diagnostic: Diagnostic): Some[Diagnostic.Reason] = Some(diagnostic.reason)

  case class Diagnostic
    ( reason:     Diagnostic.Reason,
      message:    String,
      focus:      String,
      start:      Int,
      offset:     Int,
      importance: Diagnostic.Importance = Diagnostic.Importance.Error )
  derives proscenium.Discernible:

    def point: Int = start + offset

    def warning: Boolean = importance == Diagnostic.Importance.Warning
    def error: Boolean = importance == Diagnostic.Importance.Error

  class CustomReporter() extends Reporter, HideNonSensicalMessages:
    val errors: scm.ListBuffer[Diagnostic] = scm.ListBuffer()

    def doReport(diagnostic: reporting.Diagnostic)(using context: Context): Unit =
      val ordinal = diagnostic.msg.errorId.ordinal

      // An error is always recorded: if refining its position fails, it is reported at the
      // unrefined position, with no focus, rather than dropped, which would leave a check that
      // expects it seeing no error at all.
      val (focus, start, offset) =
        try located(diagnostic) catch case NonFatal(_) =>
          val position = diagnostic.pos
          if position.exists then ("", position.start, position.point - position.start)
          else ("", 0, 0)

      val message = diagnostic.msg.message
      errors += Diagnostic(ordinal, message, focus, start, offset, diagnostic.level)

    private def located(diagnostic: reporting.Diagnostic)(using context: Context)
    :   (String, Int, Int) =

      // Find the position to report. Inline / macro position chains have a
      // delicate structure:
      //   - the innermost link is in the macro's *definition* source; the
      //     outermost is the user's call site. We want a position in the
      //     user's source.
      //   - macros that synthesise a Position(sourceFile, start, end)
      //     (e.g. hypotenuse's bin/hex macros) emit numbers computed in
      //     their *own* source's coordinate space; dotty may relabel that
      //     position's source as the compilation unit's, which makes the
      //     numbers look user-source-shaped while pointing at unrelated
      //     content.
      //
      // Strategy: first walk to the outermost cuSource position — that's
      // the user's call-site span and therefore a trustworthy outer bound.
      // Then walk the chain again from the innermost end, preferring the
      // narrowest cuSource position that fits *inside* that bound. That
      // gives us the precise span when one exists (e.g. the splice in
      // x"<a>$bad</a>") while rejecting bogus inner positions whose
      // numbers don't fall inside the call site's span.
      val cuSource = context.compilationUnit.source

      var outermostInCu: SourcePosition | Null = null
      var cur = diagnostic.pos

      while cur.exists do
        if scala.Universal.equal(cur.source, cuSource) then outermostInCu = cur
        val outer = cur.outer
        cur =
          if scala.Universal.equal(outer, null) || scala.Universal.equal(outer, NoSourcePosition)
          then NoSourcePosition
          else outer

      var position = diagnostic.pos

      outermostInCu match
        case bound: SourcePosition =>
          var found: SourcePosition = bound
          var c = diagnostic.pos

          while c.exists do
            if
              scala.Universal.equal(c.source, cuSource) &&
                c.start >= bound.start &&
                c.end <= bound.end &&
                (c.end - c.start) < (found.end - found.start)
            then found = c

            val outer = c.outer
            c =
              if scala.Universal.equal(outer, null)
                 || scala.Universal.equal(outer, NoSourcePosition)
              then NoSourcePosition
              else outer

          position = found

        case null =>
          var outer = position.outer

          while
            !scala.Universal.equal(outer, null)
            && !scala.Universal.equal(outer, NoSourcePosition)
          do
            position = outer
            outer = position.outer

      val content = context.compilationUnit.source.textContent
      val focus = content.slice(position.start, position.end)

      (focus, position.start, position.point - position.start)


  def compile
    ( language: List[Settings.Setting.ChoiceWithHelp[String]], classpath: String, source: String )
  :   List[Diagnostic] =

    compile(language, classpath, source, Set((0, source.length)), Nil)


  def compile
    ( language:  List[Settings.Setting.ChoiceWithHelp[String]],
      classpath: String,
      source:    String,
      regions:   Set[(Int, Int)] )
  :   List[Diagnostic] =

    compile(language, classpath, source, regions, Nil)


  // `plugins` is a list of `-Xplugin:` paths (jar files or directories) that
  // should be loaded into the sub-compilation. The outer LarcenyTransformer
  // computes this from the parent compilation's `-Xplugin` settings minus
  // larceny itself, so the inner compile sees the same plugin pipeline that
  // production code would see — except for larceny, whose recursion would
  // re-fire on any `demilitarize(...)` calls in the sub-source. `ccNew`
  // propagates the parent's `-Ycc-new`, which selects the capture-checking
  // scheme but is not part of the `-language` settings. `zflags` carries the parent's
  // enabled `-Z<name>` behaviours, which are likewise outside `-language`.
  def compile
    ( language:  List[Settings.Setting.ChoiceWithHelp[String]],
      classpath: String,
      source:    String,
      regions:   Set[(Int, Int)],
      plugins:   List[String],
      ccNew:     Boolean = false,
      yimports:  List[String] = Nil,
      noPredef:  Boolean = false,
      warnings:  List[String] = Nil,
      zflags:    List[String] = Nil )
  :   List[Diagnostic] =

    object driver extends Driver:
      val currentContext: Context =
        val context = initCtx.fresh
        val context2 = context.setSetting(context.settings.classpath, classpath)
        val ccOptions = if ccNew then List("-Ycc-new") else Nil

        val importOptions =
          (if yimports.isEmpty then Nil else List(s"-Yimports:${yimports.mkString(",")}")) ++
            (if noPredef then List("-Yno-predef") else Nil)

        val pluginOptions = plugins.map: plugin => s"-Xplugin:$plugin"

        val args =
          scala.Array[String]("") ++ ccOptions ++ importOptions ++ zflags ++ warnings ++
            pluginOptions

        setup(args, context2).map(_(1)).get


      def run(source: String, regions: Set[(Int, Int)], errors: List[Diagnostic])
      :   List[Diagnostic] =

        if regions.isEmpty then errors else
          val reporter: CustomReporter = CustomReporter()
          val sourceFile: SourceFile = SourceFile.virtual("<subcompilation>", source)
          val context = currentContext.fresh

          // A FRESH `Compiler` per run (not merely per `compile` call). The
          // `recompile` loop below re-runs the sub-compilation once per blanked
          // error region; reusing one compiler across those runs lets the
          // `cc`/CheckCaptures phase carry a symbol from an earlier run into a
          // later one, crashing with `StaleSymbolException` under capture
          // checking. A new compiler each run gives independent phase instances.
          val scala3: Compiler = new Compiler()

          // A virtual output directory, private to this run: without one, `outputDir` is the
          // default `.`, the working directory shared by every compiler in the JVM, and plugins
          // which write indexes beside the classes (beneficence) race there with any other
          // sub-compilation, since every one has the same source name (#2244).
          given context0: Context =
            context
            . setReporter(reporter)
            . setSetting(context.settings.outputDir, io.virtualDirectory("<subcompilation>"))
            . setSetting(context.settings.language, language)
            . setSetting(context.settings.classpath, classpath)
            . setSetting(context.settings.YstopBefore, List("genSJSIR"))
            . setSetting(context.settings.color, "never")

          scala3.newRun.tap: run =>
            run.compileSources(List(sourceFile))
            if !reporter.hasErrors then finish(scala3, run)

          val newErrors = reporter.errors.to(List)

          def recompile(todo: List[Diagnostic], done: Set[(Int, Int)], source: String)
          :   List[Diagnostic] =

            todo match
              case Nil =>
                if done.isEmpty then errors ::: newErrors
                else run(source, regions -- done, errors ::: newErrors)

              case error :: tail =>
                regions.find: (start, end) => error.point >= start && error.point <= end
                . match
                  case None =>
                    recompile(tail, done, source)

                  case Some(region@(from, to)) =>
                    if done.contains(region) then recompile(tail, done, source) else

                      val newSource =
                        source.take(from)+"{}"+(" "*(to - from - 2))+source.drop(to)

                      recompile(tail, done + region, newSource)

          // Only *errors* get their region blanked. Blanking exists so that an error in one
          // `demilitarize` block cannot stop the remaining blocks' diagnostics from being found:
          // the region is replaced with `{}` and the file recompiled. A warning does not stop
          // compilation, so blanking its region buys nothing and actively loses whatever else
          // that region would have reported on the next pass.
          recompile(newErrors.filter(_.error), Set(), source)


    driver.run(source, regions, Nil)
