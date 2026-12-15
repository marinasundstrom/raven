using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    public enum TypeResolutionFailureKind
    {
        None = 0,

        UnsupportedTypeSyntax,
        IntersectionTypeNotSupported,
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

        public bool IsAmbiguous { get; init; }
        public ImmutableArray<NamedTypeSymbol> AmbiguousCandidates { get; init; } = ImmutableArray<NamedTypeSymbol>.Empty;

        public bool Failed { get; init; }
        public ImmutableArray<TypeResolutionFailureKind> FailureKinds { get; init; } = ImmutableArray<TypeResolutionFailureKind>.Empty;

        public sealed record ResolutionIssue(
            TypeSyntax Syntax,
            TypeResolutionFailureKind Kind,
            ImmutableArray<NamedTypeSymbol> Candidates)
        {
            public static ResolutionIssue Failure(TypeSyntax syntax, TypeResolutionFailureKind kind) =>
                new(syntax, kind, ImmutableArray<NamedTypeSymbol>.Empty);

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
        private ImmutableArray<TypeResolutionFailureKind>.Builder? _failures;
        private ImmutableArray<ResolveTypeResult.ResolutionIssue>.Builder? _issues;

        internal void Add(TypeSyntax syntax, ResolveTypeResult result)
        {
            if (result.Success)
            {
                _arguments.Add(result.ResolvedType);
                return;
            }

            var failures = _failures ??= ImmutableArray.CreateBuilder<TypeResolutionFailureKind>();
            var issues = _issues ??= ImmutableArray.CreateBuilder<ResolveTypeResult.ResolutionIssue>();
            if (result.IsAmbiguous)
            {
                failures.Add(TypeResolutionFailureKind.TypeArgumentAmbiguous);
                issues.Add(ResolveTypeResult.ResolutionIssue.Ambiguous(syntax, result.AmbiguousCandidates));
                return;
            }

            failures.Add(TypeResolutionFailureKind.TypeArgumentFailed);
            issues.Add(ResolveTypeResult.ResolutionIssue.Failure(syntax, TypeResolutionFailureKind.TypeArgumentFailed));
            if (!result.Issues.IsDefaultOrEmpty)
                issues.AddRange(result.Issues);
            if (!result.FailureKinds.IsDefaultOrEmpty)
                failures.AddRange(result.FailureKinds);
        }

        internal TypeArgumentResolution Finish(TypeConstructionServices services)
        {
            if (_failures is { } failures && _issues is { } issues)
            {
                return new([], new ResolveTypeResult
                {
                    ResolvedType = services.ErrorTypeSymbol,
                    Failed = true,
                    FailureKinds = failures.DrainToImmutable(),
                    Issues = issues.DrainToImmutable()
                });
            }

            return new(_arguments.DrainToImmutable(), null);
        }
    }
}
