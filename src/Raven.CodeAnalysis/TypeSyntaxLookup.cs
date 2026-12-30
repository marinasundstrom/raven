using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface TypeSyntaxLookupServices
{
    bool SupportsCharKeyword { get; }
    TypeSymbol ErrorTypeSymbol { get; }
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);
}

internal static class TypeSyntaxLookup
{
    internal static SpecialType GetPredefinedSpecialType(TypeSyntaxLookupServices services, SyntaxKind keyword)
        => keyword switch
        {
            SyntaxKind.IntKeyword => SpecialType.System_Int32,
            SyntaxKind.UIntKeyword => SpecialType.System_UInt32,
            SyntaxKind.LongKeyword => SpecialType.System_Int64,
            SyntaxKind.ULongKeyword => SpecialType.System_UInt64,
            SyntaxKind.ShortKeyword => SpecialType.System_Int16,
            SyntaxKind.UShortKeyword => SpecialType.System_UInt16,
            SyntaxKind.SByteKeyword => SpecialType.System_SByte,
            SyntaxKind.BoolKeyword => SpecialType.System_Boolean,
            SyntaxKind.StringKeyword => SpecialType.System_String,
            SyntaxKind.CharKeyword when services.SupportsCharKeyword => SpecialType.System_Char,
            SyntaxKind.FloatKeyword => SpecialType.System_Single,
            SyntaxKind.DoubleKeyword => SpecialType.System_Double,
            SyntaxKind.DecimalKeyword => SpecialType.System_Decimal,
            SyntaxKind.ByteKeyword => SpecialType.System_Byte,
            SyntaxKind.ObjectKeyword => SpecialType.System_Object,
            SyntaxKind.NIntKeyword => SpecialType.System_IntPtr,
            SyntaxKind.NUIntKeyword => SpecialType.System_UIntPtr,
            SyntaxKind.ExclamationToken => SpecialType.Never,
            SyntaxKind.UnitKeyword => SpecialType.System_Unit,
            _ => SpecialType.None
        };

    internal static TypeSymbol ResolvePredefinedType(TypeSyntaxLookupServices services, PredefinedTypeSyntax syntax)
    {
        var special = GetPredefinedSpecialType(services, syntax.Keyword.Kind);
        return special == SpecialType.None ? services.ErrorTypeSymbol : services.GetSpecialType(special);
    }

    // Only used when overload resolution received no bound type arguments.
    internal static ImmutableArray<TypeSymbol> GetExplicitTypeArguments(TypeSyntaxLookupServices services, SyntaxNode? callSyntax)
    {
        if (callSyntax is not InvocationExpressionSyntax invocation)
            return [];

        var name = invocation.Expression switch
        {
            GenericNameSyntax generic => generic,
            MemberAccessExpressionSyntax { Name: GenericNameSyntax generic } => generic,
            _ => null
        };
        if (name is null)
            return [];

        var arguments = name.TypeArgumentList.Arguments;
        if (arguments.Count == 0)
            return [];

        var builder = ImmutableArray.CreateBuilder<TypeSymbol>(arguments.Count);
        foreach (var argument in arguments)
            builder.Add(ResolveTypeArgument(services, argument.Type));
        return builder.MoveToImmutable();
    }

    internal static TypeSymbol ResolveTypeArgument(TypeSyntaxLookupServices services, TypeSyntax syntax)
        => syntax switch
        {
            PredefinedTypeSyntax predefined => ResolvePredefinedType(services, predefined),
            UnitTypeSyntax => services.GetSpecialType(SpecialType.System_Unit),
            IdentifierNameSyntax id => services.GetTypeByMetadataName(id.Identifier.ValueText) ?? services.ErrorTypeSymbol,
            QualifiedNameSyntax qualified => services.GetTypeByMetadataName(qualified.ToValueString()) ?? services.ErrorTypeSymbol,
            _ => services.ErrorTypeSymbol
        };
}
