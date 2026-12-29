//! Type checking problem/error types and storage
//!
//! This module provides all the problem data structures used during type checking.
//! Problems are collected by the Store and later rendered to user-friendly messages
//! by the ReportBuilder.

pub const types = @import("./problem/types.zig");
pub const store = @import("./problem/store.zig");
pub const context = @import("./problem/context.zig");

// Re-export context types for error reporting
pub const Context = context.Context;
pub const Category = context.Category;

// Re-export commonly used types at the top level for convenience
pub const Problem = types.Problem;
pub const Store = store.Store;

// Re-export all problem data types
pub const ExtraStringIdx = types.ExtraStringIdx;
pub const MissingPatternsRange = types.MissingPatternsRange;
pub const UnlistedMissingPatterns = types.UnlistedMissingPatterns;
pub const RelationOwner = types.RelationOwner;

// Type mismatch types
pub const TypeMismatch = types.TypeMismatch;
pub const TypeMismatchEvidence = types.TypeMismatchEvidence;
pub const TypePair = types.TypePair;
pub const InterpolationTie = types.InterpolationTie;
pub const MethodConflict = types.MethodConflict;
pub const StrConversion = types.StrConversion;
pub const StrMethod = types.StrMethod;
pub const PendingStrMethods = types.PendingStrMethods;
pub const IncompatiblePlatformRequirement = types.IncompatiblePlatformRequirement;
pub const CrossModuleImport = types.CrossModuleImport;

// Static dispatch errors
pub const StaticDispatch = types.StaticDispatch;
pub const DispatcherNotNominal = types.DispatcherNotNominal;
pub const DispatcherDoesNotImplMethod = types.DispatcherDoesNotImplMethod;
pub const CopiedRequirement = types.CopiedRequirement;
pub const SharedMethodUses = types.SharedMethodUses;
pub const TypeDoesNotSupportEquality = types.TypeDoesNotSupportEquality;
pub const FunctionOperand = types.FunctionOperand;
pub const DeriveBlocker = types.DeriveBlocker;
pub const TypeDoesNotSupportMap = types.TypeDoesNotSupportMap;
pub const UndeterminedCodecType = types.UndeterminedCodecType;
pub const UndeterminedType = types.UndeterminedType;
pub const UnresolvedDispatcher = types.UnresolvedDispatcher;
pub const RecursiveDispatch = types.RecursiveDispatch;
pub const LocalValueMethod = types.LocalValueMethod;

// Number errors
pub const NumberDoesNotFit = types.NumberDoesNotFit;
pub const NegativeUnsignedInt = types.NegativeUnsignedInt;
pub const InvalidNumericLiteral = types.InvalidNumericLiteral;
pub const TupleAccessNeedsAnnotation = types.TupleAccessNeedsAnnotation;
pub const OptionalAccessOfRequiredField = types.OptionalAccessOfRequiredField;
pub const DerivedParserErrorRow = types.DerivedParserErrorRow;
pub const DerivedCodecOpenRecord = types.DerivedCodecOpenRecord;
pub const UnsetOfRequiredField = types.UnsetOfRequiredField;
pub const UnsetOfDefaultedField = types.UnsetOfDefaultedField;
pub const EffectfulDefaultValue = types.EffectfulDefaultValue;
pub const DefaultConstrainsTypeParameter = types.DefaultConstrainsTypeParameter;
pub const RecursiveDefaultValue = types.RecursiveDefaultValue;
pub const CircularValueDefinition = types.CircularValueDefinition;
pub const InvalidRecursion = types.InvalidRecursion;
pub const RecursiveValue = types.RecursiveValue;
pub const InvalidTupleAccess = types.InvalidTupleAccess;
pub const LiteralDefaulted = types.LiteralDefaulted;
pub const UnusedValue = types.UnusedValue;

// Match/exhaustiveness errors
pub const NonExhaustiveMatch = types.NonExhaustiveMatch;
pub const NonExhaustiveDestructure = types.NonExhaustiveDestructure;
pub const RedundantPattern = types.RedundantPattern;
pub const UnmatchablePattern = types.UnmatchablePattern;
pub const MatchBranchPart = types.MatchBranchPart;
pub const MatchAltBinderMissing = types.MatchAltBinderMissing;
pub const DiscardedVarUpdate = types.DiscardedVarUpdate;
pub const ComptimeCondition = types.ComptimeCondition;
pub const GeneralizationNestingTooDeep = types.GeneralizationNestingTooDeep;

// Type declaration errors
pub const TypeApplyArityMismatch = types.TypeApplyArityMismatch;
pub const RecursiveAlias = types.RecursiveAlias;
pub const NotAWhereAlias = types.NotAWhereAlias;
pub const WhereAliasInTypePosition = types.WhereAliasInTypePosition;
pub const RecursiveWhereAlias = types.RecursiveWhereAlias;
pub const WhereClauseReceiverNotIntroduced = types.WhereClauseReceiverNotIntroduced;
pub const WhereRequirementNotFunction = types.WhereRequirementNotFunction;
pub const RedundantOpenTagUnion = types.RedundantOpenTagUnion;

// Nominal type errors
pub const CannotAccessOpaqueNominal = types.CannotAccessOpaqueNominal;
pub const NominalTypeResolutionFailed = types.NominalTypeResolutionFailed;
pub const AliasNamesNoNominalType = types.AliasNamesNoNominalType;
pub const InvalidNominalDeclRecursion = types.InvalidNominalDeclRecursion;

// Platform errors
pub const PlatformDefNotFound = types.PlatformDefNotFound;
pub const PlatformHostedSection = types.PlatformHostedSection;
pub const HostedUnboxedFunction = types.HostedUnboxedFunction;
pub const PolymorphicRecursion = types.PolymorphicRecursion;
pub const HostedFunctionNotEffectful = types.HostedFunctionNotEffectful;
pub const HostedTypeVariableNotBoxed = types.HostedTypeVariableNotBoxed;
pub const HostedTypeVariableWithoutSource = types.HostedTypeVariableWithoutSource;
pub const HostBoundaryOpenRow = types.HostBoundaryOpenRow;
pub const HostBoundaryOptionalField = types.HostBoundaryOptionalField;
pub const PolymorphicProvidedFunction = types.PolymorphicProvidedFunction;
pub const AnnotationOnlyValue = types.AnnotationOnlyValue;
/// Public `AnnotationOnlyValueUse` re-export.
pub const AnnotationOnlyValueUse = types.AnnotationOnlyValueUse;
pub const HostedWhereRequirement = types.HostedWhereRequirement;
pub const DerivedMethodValueUse = types.DerivedMethodValueUse;
pub const CapturingMethod = types.CapturingMethod;
pub const UnsupportedGeneratedMethod = types.UnsupportedGeneratedMethod;
pub const AssociatedItemNotFound = types.AssociatedItemNotFound;
pub const PolymorphicVarAnnotation = types.PolymorphicVarAnnotation;
pub const PolymorphicValueAnnotation = types.PolymorphicValueAnnotation;
pub const EffectfulTopLevel = types.EffectfulTopLevel;
pub const EffectfulComptimeExpression = types.EffectfulComptimeExpression;
pub const EffectfulExpect = types.EffectfulExpect;
pub const EffectfulFunctionName = types.EffectfulFunctionName;
pub const EffectCause = types.EffectCause;
pub const FunctionEffectCause = types.FunctionEffectCause;
pub const EffectfulBody = types.EffectfulBody;

// Comptime errors
pub const ComptimeOrigin = types.ComptimeOrigin;
pub const ComptimeCrash = types.ComptimeCrash;
pub const ComptimeInvalidNumeral = types.ComptimeInvalidNumeral;
pub const ComptimeInvalidQuote = types.ComptimeInvalidQuote;
pub const ComptimeInvalidInterpolation = types.ComptimeInvalidInterpolation;
pub const ComptimeExpectFailed = types.ComptimeExpectFailed;
pub const ComptimeEvalError = types.ComptimeEvalError;

// Generic errors
pub const VarWithSnapshot = types.VarWithSnapshot;
pub const LocalTypeEscape = types.LocalTypeEscape;
pub const LocalTypeEscapeCause = types.LocalTypeEscapeCause;
pub const RecordTailRefusal = types.RecordTailRefusal;
pub const RowKind = types.RowKind;
pub const RowKindRefusal = types.RowKindRefusal;
pub const RowKindTypeArgument = types.RowKindTypeArgument;
pub const RowKindConflict = types.RowKindConflict;
pub const TagTailClosing = types.TagTailClosing;
