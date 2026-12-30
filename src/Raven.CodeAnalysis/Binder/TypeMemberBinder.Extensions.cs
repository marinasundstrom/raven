using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private TypeSymbol? _extensionReceiverType;
    private bool _extensionReceiverTypeComputed;

    private TypeSymbol GetExtensionReceiverType()
    {
        if (!_extensionReceiverTypeComputed)
        {
            _extensionReceiverType = _extensionReceiverTypeSyntax is null
                ? null
                : ResolveTypeSyntaxForSignature(this, _extensionReceiverTypeSyntax, RefKind.None);
            _extensionReceiverTypeComputed = true;
        }

        return _extensionReceiverType ?? Compilation.ErrorTypeSymbol;
    }

    private TypeSymbol ResolveExtensionReceiverTypeForMember(
        Binder binder,
        ImmutableArray<TypeParameterSymbol> memberTypeParameters,
        Binder.TypeResolutionOptions? options = null)
    {
        if (_containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true, ExtensionReceiverType: { } containerReceiver })
            return ProjectContainerTypeParametersToMember(containerReceiver, memberTypeParameters);

        if (_extensionReceiverTypeSyntax is null)
            return Compilation.ErrorTypeSymbol;

        return ResolveTypeSyntaxForSignature(binder, _extensionReceiverTypeSyntax, RefKind.None, options);
    }

    private TypeSymbol ProjectContainerTypeParametersToMember(
        TypeSymbol type,
        ImmutableArray<TypeParameterSymbol> memberTypeParameters)
    {
        var containerTypeParameters = _containingType.TypeParameters;
        if (containerTypeParameters.IsDefaultOrEmpty || memberTypeParameters.IsDefaultOrEmpty)
            return type;

        var count = Math.Min(containerTypeParameters.Length, memberTypeParameters.Length);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(count, SymbolEqualityComparer.Default);
        for (int i = 0; i < count; i++)
            map[containerTypeParameters[i]] = memberTypeParameters[i];

        return SymbolExtensions.SubstituteTypeParameters(type, map);
    }
}
