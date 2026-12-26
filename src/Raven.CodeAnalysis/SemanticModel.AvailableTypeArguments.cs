using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private ImmutableArray<TypeSymbol> ResolveAvailableTypeArguments(TypeArgumentListSyntax typeArgumentList)
    {
        var builder = ImmutableArray.CreateBuilder<TypeSymbol>(typeArgumentList.Arguments.Count);
        foreach (var argument in typeArgumentList.Arguments)
        {
            if (!TryResolveAvailableTypeSyntax(argument.Type, out var type))
                return default;

            builder.Add(type);
        }

        return builder.MoveToImmutable();
    }

    private bool TryResolveAvailableTypeSyntax(TypeSyntax typeSyntax, out TypeSymbol type)
    {
        if (TryGetAvailableTypeInfo(typeSyntax, out var typeInfo) &&
            (typeInfo.Type ?? typeInfo.ConvertedType) is { TypeKind: not TypeKind.Error } availableType)
        {
            type = availableType;
            return true;
        }

        if (TryGetSpecialType(typeSyntax.ToString(), out type))
            return true;

        if (typeSyntax is IdentifierNameSyntax identifier &&
            TryLookupAvailableNamedType(identifier.Identifier.ValueText, 0, out var namedType) && namedType is not null)
        {
            type = namedType;
            return true;
        }

        type = Compilation.ErrorTypeSymbol;
        return false;
    }

    private bool TryGetSpecialType(string typeName, out TypeSymbol type)
    {
        type = typeName switch
        {
            "bool" => Compilation.GetSpecialType(SpecialType.System_Boolean),
            "double" => Compilation.GetSpecialType(SpecialType.System_Double),
            "float" => Compilation.GetSpecialType(SpecialType.System_Single),
            "int" => Compilation.GetSpecialType(SpecialType.System_Int32),
            "nint" => Compilation.GetSpecialType(SpecialType.System_IntPtr),
            "nuint" => Compilation.GetSpecialType(SpecialType.System_UIntPtr),
            "string" => Compilation.GetSpecialType(SpecialType.System_String),
            "uint" => Compilation.GetSpecialType(SpecialType.System_UInt32),
            "unit" => Compilation.GetSpecialType(SpecialType.System_Unit),
            _ => Compilation.ErrorTypeSymbol
        };

        return type.TypeKind != TypeKind.Error;
    }
}
