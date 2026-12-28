using System.Globalization;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface OptionalArgumentServices
{
    NamedTypeSymbol GetSpecialType(SpecialType type);
    BoundExpression NullLiteral(TypeSymbol type);
    BoundExpression? BindNone(TypeSymbol type, Location location);
    BoundExpression? ConvertLiteral(BoundLiteralExpression literal, TypeSymbol type);
    void ReportInvalidDefault(ParameterSymbol parameter, TypeSymbol parameterType);
}

internal static class OptionalArgumentBinding
{
    internal static BoundExpression Create(OptionalArgumentServices host, ParameterSymbol parameter)
    {
        var type = parameter.Type;
        if (!parameter.HasExplicitDefaultValue || type.TypeKind == TypeKind.Error)
            return Error(type);

        var value = parameter.ExplicitDefaultValue;
        if (value is OptionNoneParameterDefaultValue)
            return host.BindNone(type, parameter.Locations.FirstOrDefault() ?? Location.None) ?? Error(type);

        // A CLI null constant on a value parameter means default(T).
        if (value is null)
            return type.IsValueType ? new BoundDefaultValueExpression(type) : host.NullLiteral(type);

        var typeDefault = parameter is IParameterDefaultValueInfo { ExplicitDefaultValueIsTypeDefault: true };
        if (typeDefault && type.IsValueType && type.SpecialType == SpecialType.None && type.TypeKind != TypeKind.Enum)
            return new BoundDefaultValueExpression(type);

        var literal = Literal(host, type, value);
        if (literal is null)
        {
            if (typeDefault)
                return new BoundDefaultValueExpression(type);
        }
        else
        {
            if (SymbolEqualityComparer.Default.Equals(literal.Type, type))
                return literal;
            if (host.ConvertLiteral(literal, type) is { } converted)
                return converted;
        }

        host.ReportInvalidDefault(parameter, type);
        return Error(type);
    }

    private static BoundErrorExpression Error(TypeSymbol type) =>
        new(type, null, BoundExpressionReason.ArgumentBindingFailed);

    private static BoundLiteralExpression? Literal(OptionalArgumentServices host, TypeSymbol type, object value)
    {
        if (IsEnumLikeType(type))
        {
            // A provider can return a boxed enum or the integral metadata constant.
            if (value is Enum member)
                value = Convert.ChangeType(member, Enum.GetUnderlyingType(member.GetType()), CultureInfo.InvariantCulture);
            if (value is byte or sbyte or short or ushort or int or uint or long or ulong)
                return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type);
        }

        if (!ConstantValueEvaluator.TryConvert(type, value, out var converted) || converted is null)
            return null;

        return new BoundLiteralExpression(GetOptionalLiteralKind(converted), converted, LiteralType(host, type, converted));
    }

    private static TypeSymbol LiteralType(OptionalArgumentServices host, TypeSymbol parameterType, object value)
    {
        return value switch
        {
            bool => host.GetSpecialType(SpecialType.System_Boolean),
            string => host.GetSpecialType(SpecialType.System_String),
            char => host.GetSpecialType(SpecialType.System_Char),
            sbyte => host.GetSpecialType(SpecialType.System_SByte),
            byte => host.GetSpecialType(SpecialType.System_Byte),
            short => host.GetSpecialType(SpecialType.System_Int16),
            ushort => host.GetSpecialType(SpecialType.System_UInt16),
            int => host.GetSpecialType(SpecialType.System_Int32),
            uint => host.GetSpecialType(SpecialType.System_UInt32),
            long => host.GetSpecialType(SpecialType.System_Int64),
            ulong => host.GetSpecialType(SpecialType.System_UInt64),
            float => host.GetSpecialType(SpecialType.System_Single),
            double => host.GetSpecialType(SpecialType.System_Double),
            decimal => host.GetSpecialType(SpecialType.System_Decimal),
            DateTime => host.GetSpecialType(SpecialType.System_DateTime),
            _ => parameterType
        };
    }

    private static bool IsEnumLikeType(TypeSymbol type)
    {
        if (type.TypeKind == TypeKind.Enum)
            return true;

        return type is NamedTypeSymbol named &&
               (named.EnumUnderlyingType is not null ||
                named.BaseType?.SpecialType == SpecialType.System_Enum);
    }

    private static BoundLiteralExpressionKind GetOptionalLiteralKind(object value)
    {
        return value switch
        {
            bool b => b ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral,
            string => BoundLiteralExpressionKind.StringLiteral,
            char => BoundLiteralExpressionKind.CharLiteral,
            _ => BoundLiteralExpressionKind.NumericLiteral
        };
    }
}
