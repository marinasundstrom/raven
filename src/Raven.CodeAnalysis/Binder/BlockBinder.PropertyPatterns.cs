using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PropertyPatternServices
{
    TypeSymbol PropertyPatternServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    TypeSymbol PropertyPatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    Symbol PropertyPatternServices.ErrorSymbol => Compilation.ErrorSymbol;

    bool PropertyPatternServices.CanMatch(TypeSymbol input, TypeSymbol target)
        => CanPatternMatchInputType(input, target);

    IEnumerable<Symbol> PropertyPatternServices.Members(TypeSymbol receiver, string name)
    {
        receiver = EnsureSourceMemberSignatureDeclaredForExactLookup(receiver, name);
        return new SymbolQuery(name, receiver, IsStatic: false).Lookup(this);
    }

    bool PropertyPatternServices.CanRead(Symbol member, Location location)
        => member switch
        {
            PropertySymbol { GetMethod: { } getter } property =>
                EnsureMemberAccessible(property, location, "property") && EnsureMemberAccessible(getter, location, "getter"),
            FieldSymbol field => EnsureMemberAccessible(field, location, "field"),
            _ => false
        };

    TypeSymbol PropertyPatternServices.AccessibleType(TypeSymbol type, Location location)
        => EnsureTypeAccessible(type, location);

    BoundPattern PropertyPatternServices.BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        => BindPattern(syntax, expected);

    BoundDesignator? PropertyPatternServices.BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        => BindWholePatternDesignation(syntax, type);
}
