using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CompositionTypeServices
{
    Binder.ResolveTypeResult Resolve(TypeSyntax syntax);
    TypeSymbol ErrorTypeSymbol { get; }
    bool SupportsIntersectionTypes { get; }
    bool UsesStructuralCompositions { get; }
    TypeSymbol CreateIntersection(TypeSymbol[] types);
    TypeSymbol CreateStructuralUnion(TypeSymbol[] types);
    TypeSymbol? CreateCarrierUnion(TypeSymbol[] types);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindIntersectionConstraint<T>(IntersectionTypeSyntax intersection, T context)
        where T : CompositionTypeServices
    {
        var syntax = intersection.Types;
        var count = syntax.Count;
        if (count == 0 || (!context.SupportsIntersectionTypes && !IsConstraintConjunction(intersection)))
            return Fail(context.ErrorTypeSymbol, intersection, TypeResolutionFailureKind.IntersectionTypeNotSupported);

        var types = new TypeSymbol[count];
        for (var i = 0; i < count; i++)
        {
            var result = context.Resolve(syntax[i]);
            if (!result.Success)
                return result;

            var type = result.ResolvedType;
            if (type is not (IntersectionTypeSymbol or NamedTypeSymbol { TypeKind: TypeKind.Interface }
                or NamedTypeSymbol { TypeKind: TypeKind.Class, IsReferenceType: true, IsClosed: false }))
                return Fail(context.ErrorTypeSymbol, intersection, TypeResolutionFailureKind.IntersectionTypeNotSupported);
            types[i] = type;
        }

        return new ResolveTypeResult { ResolvedType = context.CreateIntersection(types) };
    }

    private static bool IsConstraintConjunction(IntersectionTypeSyntax intersection)
    {
        var parent = intersection.Parent;
        while (parent is ParenthesizedTypeSyntax or IntersectionTypeSyntax)
            parent = parent.Parent;
        return parent is TypeConstraintSyntax;
    }

    internal static ResolveTypeResult BindUnion<T>(UnionTypeSyntax union, T context) where T : CompositionTypeServices
    {
        var syntax = union.Types;
        var types = new TypeSymbol[syntax.Count];
        var failures = new ResolutionFailures();
        for (var i = 0; i < types.Length; i++)
        {
            var element = syntax[i];
            var result = context.Resolve(element);
            if (result.Success)
                types[i] = result.ResolvedType;
            else
                failures.Add(element, TypeResolutionFailureKind.UnionElementFailed, result);
        }

        if (failures.Any)
            return failures.Finish(context.ErrorTypeSymbol);

        if (context.UsesStructuralCompositions)
        {
            foreach (var type in types)
            {
                if (!CompositionTypeBounds.IsUnionAlternative(type))
                    return Fail(context.ErrorTypeSymbol, union, TypeResolutionFailureKind.UnionElementFailed);
            }

            return new ResolveTypeResult { ResolvedType = context.CreateStructuralUnion(types) };
        }

        return context.CreateCarrierUnion(types) is { } carrier
            ? new ResolveTypeResult { ResolvedType = carrier }
            : Fail(context.ErrorTypeSymbol, union, TypeResolutionFailureKind.FrameworkTypeNotFound);
    }
}
