using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DeclarationPatternServices
{
    TypeSymbol DeclarationPatternServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    TypeSymbol DeclarationPatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    IEnumerable<NamedTypeSymbol> DeclarationPatternServices.Candidates(string name)
        => LookupNamedTypeCandidates(name);

    BoundExpression DeclarationPatternServices.BindType(TypeSyntax syntax)
        => BindTypeSyntaxAsExpression(syntax);

    TypeSymbol DeclarationPatternServices.AccessibleType(TypeSymbol type, Location location)
        => EnsureTypeAccessible(type, location);

    BoundDesignator DeclarationPatternServices.Capture(SyntaxNode syntax, string name, bool mutable, TypeSymbol type)
    {
        var local = GetOrCreatePatternLocal(syntax, name, mutable, type);
        var designator = new BoundSingleVariableDesignator(local);
        if (syntax is SingleVariableDesignationSyntax single)
            CacheBoundNode(single, designator);
        return designator;
    }
}
