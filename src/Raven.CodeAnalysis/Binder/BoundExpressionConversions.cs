using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class BoundExpressionConversions
{
    internal static Conversion Classify(
        Compilation compilation,
        BoundExpression expression,
        TypeSymbol destination,
        Binder? binder = null,
        bool includeUserDefined = true)
    {
        if (expression.Type is not { } source)
            return Conversion.None;

        var conversion = compilation.ClassifyConversion(source, destination, includeUserDefined);
        var sourceKind = source.UnwrapLiteralType().SpecialType;
        var enumDestination = Compilation.NormalizeExplicitNullableGeneric(destination);
        if (enumDestination is NullableTypeSymbol nullable)
            enumDestination = nullable.UnderlyingType;
        var isEnumConstantCandidate = enumDestination.TypeKind == TypeKind.Enum &&
            sourceKind is SpecialType.System_SByte or SpecialType.System_Byte or
                SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Int32 or
                SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
                SpecialType.System_IntPtr or SpecialType.System_UIntPtr;
        if (conversion.IsImplicit || sourceKind != SpecialType.System_Int32 && !isEnumConstantCandidate)
            return conversion;

        // Constant conversions depend on the expression's value, not just its type.
        // Keep the public semantic type of an ordinary integer literal as int.
        var status = BoundNumericConstantEvaluator.Evaluate(expression,
            node => BlockBinder.IsCheckedContext(binder?.SemanticModel.GetSyntax(node), defaultValue: true),
            out var value);
        if (status != BoundNumericConstantEvaluator.Status.Constant)
            return conversion;

        var constantConversion = compilation.ClassifyConversion(
            new LiteralTypeSymbol(source.UnwrapLiteralType(), value, compilation.Assembly), destination, includeUserDefined: false);
        return constantConversion.IsImplicit ? constantConversion : conversion;
    }
}
