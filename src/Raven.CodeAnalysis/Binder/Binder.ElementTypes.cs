using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ElementTypeServices
{
    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank, int? fixedLength);
    TypeSymbol CreatePointerTypeForTarget(TypeSymbol elementType);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindArray(ElementTypeServices services, ArrayTypeSyntax syntax, ResolveTypeResult element)
        => element.Success
            ? new ResolveTypeResult { ResolvedType = ApplyArrayRanks(services, syntax, element.ResolvedType) }
            : ElementFailure(element, syntax.ElementType, TypeResolutionFailureKind.ArrayElementFailed);

    internal static TypeSymbol ApplyArrayRanks(ElementTypeServices services, ArrayTypeSyntax syntax, TypeSymbol element)
    {
        var ranks = syntax.RankSpecifiers;
        for (var i = 0; i < ranks.Count; i++)
        {
            var specifier = ranks[i];
            var rank = specifier.CommaTokens.Count + 1;
            var size = rank == 1 ? FixedArraySize(specifier.SizeToken) : null;
            element = services.CreateArrayTypeSymbol(element, rank, size);
        }

        return element;
    }

    private static int? FixedArraySize(SyntaxToken token)
    {
        if (token.Kind != SyntaxKind.NumericLiteralToken)
            return null;

        if (token.Value is int size)
            return size;

        return int.TryParse(token.ValueText, out var parsed) ? parsed : null;
    }

    internal static ResolveTypeResult BindByRef(ByRefTypeSyntax syntax, ResolveTypeResult element)
        => element.Success
            ? new ResolveTypeResult { ResolvedType = new RefTypeSymbol(element.ResolvedType) }
            : ElementFailure(element, syntax.ElementType, TypeResolutionFailureKind.ByRefElementFailed);

    internal static ResolveTypeResult BindPointer(ElementTypeServices services, PointerTypeSyntax syntax, ResolveTypeResult element)
        => element.Success
            ? new ResolveTypeResult { ResolvedType = services.CreatePointerTypeForTarget(element.ResolvedType) }
            : ElementFailure(element, syntax.ElementType, TypeResolutionFailureKind.PointerElementFailed);

    internal static ResolveTypeResult BindNullable(NullableTypeSyntax syntax, ResolveTypeResult element)
        => element.Success
            ? new ResolveTypeResult { ResolvedType = element.ResolvedType.GetNullableType() }
            : ElementFailure(element, syntax.ElementType, TypeResolutionFailureKind.NullableUnderlyingFailed);

    private static ResolveTypeResult ElementFailure(ResolveTypeResult element, TypeSyntax syntax, TypeResolutionFailureKind kind)
        => element with
        {
            Failed = true,
            FailureKinds = element.FailureKinds.Add(kind),
            Issues = element.Issues.Add(ResolveTypeResult.ResolutionIssue.Failure(syntax, kind))
        };
}
