using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryGetAvailableTypeInfo(TypeSyntax typeSyntax, out TypeInfo typeInfo)
    {
        if (TryGetCachedTypeInfo(typeSyntax, out typeInfo) &&
            HasNonErrorTypeInfo(typeInfo))
        {
            return true;
        }

        if (GetAvailablePredefinedTypeInfo(typeSyntax) is { } predefined)
        {
            typeInfo = predefined;
            StoreTypeMapping(typeSyntax, typeInfo);
            return true;
        }

        if (typeSyntax is ExpressionSyntax expressionSyntax &&
            !IsExplicitTypeSyntaxContext(typeSyntax))
        {
            return TryGetAvailableTypeInfo(expressionSyntax, out typeInfo);
        }

        if (typeSyntax is SimpleNameSyntax typeName &&
            TryLookupAvailableTypeFromBinder(typeName, out var binderType) &&
            binderType is not null &&
            binderType.TypeKind != TypeKind.Error)
        {
            if (typeName is GenericNameSyntax genericName &&
                binderType is NamedTypeSymbol namedType)
            {
                var typeArguments = ResolveAvailableTypeArguments(genericName.TypeArgumentList);
                if (!typeArguments.IsDefaultOrEmpty &&
                    typeArguments.Length == genericName.TypeArgumentList.Arguments.Count)
                {
                    binderType = namedType.Construct(typeArguments.ToArray());
                }
                else
                {
                    binderType = null;
                }
            }

            if (binderType is not null)
            {
                typeInfo = new TypeInfo(binderType, binderType, ComputeConversion(binderType, binderType));
                StoreTypeMapping(typeSyntax, typeInfo);
                return true;
            }
        }

        if (TryGetAvailableSymbolInfo(typeSyntax, out var symbolInfo))
        {
            var type = symbolInfo.Symbol switch
            {
                TypeSymbol typeSymbol => typeSymbol,
                AliasSymbol { UnderlyingSymbol: TypeSymbol aliasedType } => aliasedType,
                _ => null
            };

            if (type is not null && type.TypeKind != TypeKind.Error)
            {
                typeInfo = new TypeInfo(type, type, ComputeConversion(type, type));
                StoreTypeMapping(typeSyntax, typeInfo);
                return true;
            }
        }

        if (TryBindAvailableTypeSyntax(typeSyntax, out var boundType) &&
            boundType is not null &&
            boundType.TypeKind != TypeKind.Error)
        {
            typeInfo = new TypeInfo(boundType, boundType, ComputeConversion(boundType, boundType));
            StoreTypeMapping(typeSyntax, typeInfo);
            return true;
        }

        typeInfo = new TypeInfo(null, null);
        return false;
    }

    private bool TryBindAvailableTypeSyntax(TypeSyntax typeSyntax, [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        try
        {
            var binder = GetBinder(typeSyntax);
            using var nonReportingScope = binder.Diagnostics.CreateNonReportingScope();
            type = binder.BindTypeSyntax(typeSyntax).ResolvedType;
            return type is not null;
        }
        catch
        {
            type = null;
            return false;
        }
    }

    private TypeInfo? GetAvailablePredefinedTypeInfo(TypeSyntax typeSyntax)
    {
        var specialType = typeSyntax switch
        {
            PredefinedTypeSyntax predefined => predefined.Keyword.Kind switch
            {
                SyntaxKind.BoolKeyword => SpecialType.System_Boolean,
                SyntaxKind.DoubleKeyword => SpecialType.System_Double,
                SyntaxKind.FloatKeyword => SpecialType.System_Single,
                SyntaxKind.IntKeyword => SpecialType.System_Int32,
                SyntaxKind.NIntKeyword => SpecialType.System_IntPtr,
                SyntaxKind.NUIntKeyword => SpecialType.System_UIntPtr,
                SyntaxKind.StringKeyword => SpecialType.System_String,
                SyntaxKind.UIntKeyword => SpecialType.System_UInt32,
                SyntaxKind.ExclamationToken => SpecialType.Never,
                SyntaxKind.UnitKeyword => SpecialType.System_Unit,
                _ => SpecialType.None
            },
            UnitTypeSyntax => SpecialType.System_Unit,
            _ => SpecialType.None
        };

        if (specialType == SpecialType.None)
            return null;

        var type = Compilation.GetSpecialType(specialType);
        if (type.TypeKind == TypeKind.Error)
            return null;

        return new TypeInfo(type, type, ComputeConversion(type, type));
    }

    private static bool IsExplicitTypeSyntaxContext(TypeSyntax typeSyntax)
    {
        return typeSyntax.Parent switch
        {
            null => false,
            TypeAnnotationClauseSyntax => true,
            TypeConstraintSyntax => true,
            ArrowTypeClauseSyntax => true,
            TypeArgumentSyntax => true,
            TypeSyntax => true,
            TypeOfExpressionSyntax => true,
            SizeOfExpressionSyntax => true,
            DefaultExpressionSyntax => true,
            CastExpressionSyntax cast when ReferenceEquals(cast.Type, typeSyntax) => true,
            _ => false
        };
    }

    private Conversion ComputeConversion(TypeSymbol? naturalType, TypeSymbol? convertedType)
    {
        if (naturalType is null || convertedType is null)
            return Conversion.None;

        var conversion = Compilation.ClassifyConversion(naturalType, convertedType, includeUserDefined: true);
        if (conversion.Exists)
            return conversion;

        // Synthesize identity when classifier cannot represent the mapping but
        // symbols are identical (e.g. some pseudo-types in semantic model).
        if (SymbolEqualityComparer.Default.Equals(naturalType, convertedType))
            return new Conversion(isImplicit: true, isIdentity: true);

        return Conversion.None;
    }
}
