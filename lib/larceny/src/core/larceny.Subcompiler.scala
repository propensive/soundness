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

import proscenium.==

// What a compilation reported, as the values a suite reads: they are made where the suite is
// compiled, by larceny's plugin, and read wherever the suite runs, so they are apart from the
// plugin, which runs in the compiler alone.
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
