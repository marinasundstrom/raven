using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NominalPatternServices : DeconstructPatternServices, DeconstructLookupServices
{
    Symbol ErrorSymbol { get; }
    bool CanMatch(TypeSymbol input, TypeSymbol target);
}

internal static class NominalPatternBinding
{
    internal static BoundPattern Bind(NominalPatternServices services, DiagnosticBag diagnostics,
        NominalDeconstructionPatternSyntax syntax, TypeSymbol input, TypeSymbol member)
    {
        var location = syntax.Type.GetLocation();
        var target = services.AccessibleType(member, location);
        var arguments = syntax.ArgumentList.Arguments;
        if (target.TypeKind == TypeKind.Error || target is not NamedTypeSymbol)
        {
            if (target.TypeKind != TypeKind.Error)
                diagnostics.ReportNominalDeconstructionPatternRequiresDeconstructableType(Display(target), location);
            return Recover(services, syntax, input, target, services.ErrorType, input, BoundExpressionReason.TypeMismatch);
        }

        if (input.TypeKind != TypeKind.Error && !services.CanMatch(input, target))
            diagnostics.ReportNominalDeconstructionPatternTypeMismatch(Display(input), Display(target), location);

        var lookup = DeconstructLookup.Find(services, target, arguments.Count);
        if (lookup.Method is { } method)
            return DeconstructPatternBinding.Bind(services, diagnostics, arguments, method, input, target, syntax.Designation, null);

        if (lookup.Arity is int arity)
        {
            diagnostics.ReportNominalDeconstructionPatternArgumentCountMismatch(
                Display(target), arity, arguments.Count, syntax.ArgumentList.GetLocation());
            return Recover(services, syntax, input, target, target, target, BoundExpressionReason.NotFound);
        }

        diagnostics.ReportNominalDeconstructionPatternRequiresDeconstructableType(Display(target), location);
        return Recover(services, syntax, input, target, services.ErrorType, target, BoundExpressionReason.TypeMismatch);
    }

    private static BoundPropertyPattern Recover(NominalPatternServices services, NominalDeconstructionPatternSyntax syntax,
        TypeSymbol input, TypeSymbol target, TypeSymbol receiver, TypeSymbol designationType, BoundExpressionReason reason)
    {
        var count = syntax.ArgumentList.Arguments.Count;
        var properties = ImmutableArray.CreateBuilder<BoundPropertySubpattern>(count);
        var errorType = services.ErrorType;
        var errorSymbol = services.ErrorSymbol;
        for (var i = 0; i < count; i++)
        {
            var discard = new BoundDiscardPattern(errorType, BoundExpressionReason.TypeMismatch);
            properties.Add(new BoundPropertySubpattern(errorSymbol, errorType, discard));
        }

        var designator = services.BindDesignation(syntax.Designation, designationType);
        return new BoundPropertyPattern(input, receiver, target, designator, properties.MoveToImmutable(), reason);
    }

    private static string Display(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
