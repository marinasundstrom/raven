using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    internal static Diagnostic CreateTypeResolutionFailureDiagnostic(ResolveTypeResult result, TypeSyntax? rootSyntax = null)
    {
        var issue = SelectPrimaryResolutionIssue(result.Issues);
        var syntax = issue?.Syntax ?? rootSyntax;
        var location = syntax?.GetLocation() ?? Location.None;

        if (syntax is AssociatedTypeSyntax projection)
        {
            if (issue?.Kind == TypeResolutionFailureKind.AssociatedTypeNotSupported)
                return Diagnostic.Create(CompilerDiagnostics.AssociatedTypeNotSupported, location, projection.ToString());
            if (result.IsAmbiguous)
            {
                var owners = result.AmbiguousCandidates.Select(owner => owner.OriginalDefinition.ToFullyQualifiedMetadataName().Split('`')[0]);
                return Diagnostic.Create(CompilerDiagnostics.AmbiguousAssociatedType, location, projection.ToString(), string.Join(", ", owners));
            }
            return Diagnostic.Create(CompilerDiagnostics.UnboundAssociatedType, location, projection.ToString());
        }

        if (result.IsAmbiguous || issue?.Kind == TypeResolutionFailureKind.Ambiguous)
        {
            var candidates = result.IsAmbiguous ? result.AmbiguousCandidates : issue?.Candidates ?? ImmutableArray<NamedTypeSymbol>.Empty;
            var first = candidates.IsDefaultOrEmpty
                ? syntax?.ToString() ?? "type"
                : candidates[0].ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var second = !candidates.IsDefaultOrEmpty && candidates.Length > 1
                ? candidates[1].ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)
                : first;
            return Diagnostic.Create(CompilerDiagnostics.CallIsAmbiguous, location, first, second);
        }

        return issue?.Kind switch
        {
            TypeResolutionFailureKind.IntersectionTypeNotSupported =>
                Diagnostic.Create(CompilerDiagnostics.IntersectionTypeNotSupported, location),
            TypeResolutionFailureKind.ArityMismatch when (issue.ExpectedArity ?? result.ResolvedNamedDefinition?.Arity) is int arity =>
                Diagnostic.Create(CompilerDiagnostics.TypeRequiresTypeArguments, location, syntax?.ToString() ?? "type", arity),
            TypeResolutionFailureKind.NullableValueTypesNotAllowed =>
                Diagnostic.Create(CompilerDiagnostics.NullableValueTypesNotAllowed, location),
            TypeResolutionFailureKind.PointerTypeRequiresUnsafe =>
                Diagnostic.Create(CompilerDiagnostics.PointerTypeRequiresUnsafe, location),
            _ => Diagnostic.Create(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, location, syntax?.ToString() ?? "type")
        };
    }

    private static ResolveTypeResult.ResolutionIssue? SelectPrimaryResolutionIssue(ImmutableArray<ResolveTypeResult.ResolutionIssue> issues)
    {
        if (issues.IsDefaultOrEmpty)
            return null;

        foreach (var issue in issues)
        {
            if (issue.Kind is not (TypeResolutionFailureKind.TypeArgumentFailed
                or TypeResolutionFailureKind.TupleElementFailed
                or TypeResolutionFailureKind.FunctionParameterFailed
                or TypeResolutionFailureKind.FunctionReturnFailed
                or TypeResolutionFailureKind.UnionElementFailed
                or TypeResolutionFailureKind.ArrayElementFailed
                or TypeResolutionFailureKind.ByRefElementFailed
                or TypeResolutionFailureKind.PointerElementFailed
                or TypeResolutionFailureKind.NullableUnderlyingFailed))
                return issue;
        }

        return issues[0];
    }
}
