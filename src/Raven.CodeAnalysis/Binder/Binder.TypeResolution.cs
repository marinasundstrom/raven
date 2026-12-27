using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface RecursiveTypeServices
{
    Binder.ResolveTypeResult Resolve(TypeSyntax syntax);
    TypeSymbol ErrorTypeSymbol { get; }
}

internal abstract partial class Binder
{
    public enum TypeResolutionFailureKind
    {
        None = 0,

        UnsupportedTypeSyntax,
        IntersectionTypeNotSupported,
        AssociatedTypeNotSupported,
        TypeNotFound,
        GenericTypeNotFound,
        QualifiedTypeNotFound,
        QualifiedGenericTypeNotFound,
        UnknownPredefinedKeyword,
        FrameworkTypeNotFound,

        ArityMismatch,

        TypeArgumentAmbiguous,
        TypeArgumentFailed,

        TupleElementFailed,
        FunctionParameterFailed,
        FunctionReturnFailed,
        UnionElementFailed,

        ArrayElementFailed,
        ByRefElementFailed,
        PointerElementFailed,
        NullableUnderlyingFailed,
        NullableValueTypesNotAllowed,
        PointerTypeRequiresUnsafe,

        Ambiguous
    }

    public enum SubstitutionPrecedence
    {
        BinderWins = 0,
        OptionsWin = 1
    }

    public sealed class TypeResolutionOptions
    {
        /// <summary>
        /// Optional substitutions used when binding identifier type syntax (e.g. "T").
        /// If a name exists here, it wins over normal name lookup (subject to precedence).
        /// </summary>
        public IReadOnlyDictionary<string, TypeSymbol>? TypeParameterSubstitutions { get; init; }

        /// <summary>
        /// If provided, these scopes are used for name lookup instead of the binder’s usual imports.
        /// </summary>
        public IReadOnlyList<NamespaceOrTypeSymbol>? ImportedScopesOverride { get; init; }

        public SubstitutionPrecedence SubstitutionPrecedence { get; init; } = SubstitutionPrecedence.OptionsWin;
    }

    public sealed record ResolveTypeResult
    {
        public required TypeSymbol ResolvedType { get; init; }
        public NamedTypeSymbol? ResolvedNamedDefinition { get; init; }
        public ImmutableArray<TypeSymbol> ResolvedTypeArguments { get; init; } = ImmutableArray<TypeSymbol>.Empty;

        internal AssociatedTypeProjectionInfo? Projection { get; init; }

        public bool IsAmbiguous { get; init; }
        public ImmutableArray<NamedTypeSymbol> AmbiguousCandidates { get; init; } = ImmutableArray<NamedTypeSymbol>.Empty;

        public bool Failed { get; init; }
        public ImmutableArray<TypeResolutionFailureKind> FailureKinds { get; init; } = ImmutableArray<TypeResolutionFailureKind>.Empty;

        public sealed record ResolutionIssue(
            TypeSyntax Syntax,
            TypeResolutionFailureKind Kind,
            ImmutableArray<NamedTypeSymbol> Candidates)
        {
            public int? ExpectedArity { get; init; }

            public static ResolutionIssue Failure(TypeSyntax syntax, TypeResolutionFailureKind kind, int? expectedArity = null) =>
                new(syntax, kind, ImmutableArray<NamedTypeSymbol>.Empty) { ExpectedArity = expectedArity };

            public static ResolutionIssue Ambiguous(TypeSyntax syntax, ImmutableArray<NamedTypeSymbol> candidates) =>
                new(syntax, TypeResolutionFailureKind.Ambiguous, candidates);
        }

        public ImmutableArray<ResolutionIssue> Issues { get; init; } = ImmutableArray<ResolutionIssue>.Empty;

        public bool Success =>
            ResolvedType is not null &&
            ResolvedType.TypeKind != TypeKind.Error &&
            !IsAmbiguous &&
            !Failed;
    }

    internal readonly record struct TypeArgumentResolution(
        ImmutableArray<TypeSymbol> Arguments, ResolveTypeResult? Failure);

    // One builder per argument list. Only allocate diagnostic storage after a failure.
    internal struct TypeArgumentBuilder(int count)
    {
        private readonly ImmutableArray<TypeSymbol>.Builder _arguments = ImmutableArray.CreateBuilder<TypeSymbol>(count);
        private ResolutionFailures _failures;

        internal void Add(TypeSyntax syntax, ResolveTypeResult result)
        {
            if (result.Success)
            {
                _arguments.Add(result.ResolvedType);
                return;
            }

            _failures.AddArgument(syntax, result);
        }

        internal TypeArgumentResolution Finish<T>(T services) where T : RecursiveTypeServices
            => _failures.Any
                ? new([], _failures.Finish(services.ErrorTypeSymbol))
                : new(_arguments.DrainToImmutable(), null);
    }

    private static ResolveTypeResult Fail(TypeSymbol error, TypeSyntax syntax, TypeResolutionFailureKind kind, NamedTypeSymbol? definition = null) => new()
    {
        ResolvedType = error,
        ResolvedNamedDefinition = definition,
        Failed = true,
        FailureKinds = ImmutableArray.Create(kind),
        Issues = ImmutableArray.Create(ResolveTypeResult.ResolutionIssue.Failure(syntax, kind, definition?.Arity))
    };

    private struct ResolutionFailures
    {
        private ImmutableArray<TypeResolutionFailureKind>.Builder? _kinds;
        private ImmutableArray<ResolveTypeResult.ResolutionIssue>.Builder? _issues;

        internal bool Any => _kinds is not null;

        internal void AddArgument(TypeSyntax syntax, ResolveTypeResult result)
        {
            var kind = result.IsAmbiguous
                ? TypeResolutionFailureKind.TypeArgumentAmbiguous
                : TypeResolutionFailureKind.TypeArgumentFailed;
            Add(syntax, kind, result);
        }

        internal void Add(TypeSyntax syntax, TypeResolutionFailureKind kind, ResolveTypeResult result)
        {
            var kinds = _kinds ??= ImmutableArray.CreateBuilder<TypeResolutionFailureKind>();
            var issues = _issues ??= ImmutableArray.CreateBuilder<ResolveTypeResult.ResolutionIssue>();
            kinds.Add(kind);
            if (kind == TypeResolutionFailureKind.TypeArgumentAmbiguous)
            {
                issues.Add(ResolveTypeResult.ResolutionIssue.Ambiguous(syntax, result.AmbiguousCandidates));
                return;
            }

            if (!result.FailureKinds.IsDefaultOrEmpty)
                kinds.AddRange(result.FailureKinds);
            issues.Add(ResolveTypeResult.ResolutionIssue.Failure(syntax, kind));
            if (!result.Issues.IsDefaultOrEmpty)
                issues.AddRange(result.Issues);
        }

        internal ResolveTypeResult Finish(TypeSymbol error) => new()
        {
            ResolvedType = error,
            Failed = true,
            FailureKinds = _kinds?.DrainToImmutable() ?? ImmutableArray<TypeResolutionFailureKind>.Empty,
            Issues = _issues?.DrainToImmutable() ?? ImmutableArray<ResolveTypeResult.ResolutionIssue>.Empty
        };
    }
}
