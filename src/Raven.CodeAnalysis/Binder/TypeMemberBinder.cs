using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder : Binder
{
    private readonly NamedTypeSymbol _containingType;
    private readonly TypeSyntax? _extensionReceiverTypeSyntax;

    public TypeMemberBinder(Binder parent, NamedTypeSymbol containingType, TypeSyntax? extensionReceiverTypeSyntax = null)
        : base(parent, parent.Diagnostics)
    {
        _containingType = containingType;
        _extensionReceiverTypeSyntax = extensionReceiverTypeSyntax;
    }

    public override Symbol ContainingSymbol => _containingType;
    internal NamedTypeSymbol ContainingTypeSymbol => _containingType;

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
        => TypeScopeLookup.Members(this, _containingType, name, includeParent: true);

    public override TypeSymbol? LookupType(string name)
        => TypeScopeLookup.LocalType(_containingType, name)
            ?? base.LookupType(name);

    private bool IsSameEffectiveDeclaration(Symbol symbol, SyntaxNode currentDeclaration)
    {
        if (SymbolDeclarationUtilities.HasDeclaringSyntax(symbol, currentDeclaration))
            return true;

        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            var declaringSyntax = reference.GetSyntax();
            if (SemanticModel.TryGetMacroReplacementSyntax(declaringSyntax, out var replacement) &&
                ReferenceEquals(replacement, currentDeclaration))
            {
                return true;
            }
        }

        return false;
    }

    private SourcePropertySymbol? TryGetExistingEffectivePropertySymbol(
        string propertyName,
        bool isStatic,
        PropertyDeclarationSyntax propertyDeclaration)
        => _containingType.GetMembers(propertyName)
            .OfType<SourcePropertySymbol>()
            .FirstOrDefault(property =>
                property.IsStatic == isStatic &&
                !property.IsIndexer &&
                IsSameEffectiveDeclaration(property, propertyDeclaration));
}
