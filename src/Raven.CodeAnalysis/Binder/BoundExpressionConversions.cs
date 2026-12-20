using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class BoundExpressionConversions
{
    internal static Conversion Classify<TServices>(
        TServices services,
        BoundExpression expression,
        TypeSymbol destination,
        bool includeUserDefined = true) where TServices : ExpressionConversionServices
    {
        if (expression.Type is not { } source)
            return Conversion.None;

        var conversion = services.ClassifyConversion(source, destination, includeUserDefined);
        if (conversion.IsImplicit)
            return conversion;

        var underlyingSource = source.UnwrapLiteralType()!;
        var sourceKind = underlyingSource.SpecialType;
        // Only non-int integer constants need an enum destination to qualify.
        if (sourceKind != SpecialType.System_Int32)
        {
            if (sourceKind is not (SpecialType.System_SByte or SpecialType.System_Byte or
                SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_UInt32 or
                SpecialType.System_Int64 or SpecialType.System_UInt64 or
                SpecialType.System_IntPtr or SpecialType.System_UIntPtr))
                return conversion;

            var enumDestination = services.NormalizeDestination(destination);
            if (enumDestination is NullableTypeSymbol nullable)
                enumDestination = nullable.UnderlyingType;
            if (enumDestination.TypeKind != TypeKind.Enum)
                return conversion;
        }

        // Constant conversions depend on the expression's value, not just its type.
        // Keep the public semantic type of an ordinary integer literal as int.
        var status = BoundNumericConstantEvaluator.Evaluate(expression,
            services.IsChecked,
            out var value);
        if (status != BoundNumericConstantEvaluator.Status.Constant)
            return conversion;

        var constantConversion = services.ClassifyConstantConversion(underlyingSource, value, destination);
        return constantConversion.IsImplicit ? constantConversion : conversion;
    }
}
