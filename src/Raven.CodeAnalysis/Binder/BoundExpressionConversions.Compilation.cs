using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class BoundExpressionConversions
{
    internal static Conversion Classify(Compilation compilation, BoundExpression expression,
        TypeSymbol destination, Binder? binder = null, bool includeUserDefined = true)
        => Classify(new CompilationServices(compilation, binder), expression, destination, includeUserDefined);

    private readonly struct CompilationServices(Compilation compilation, Binder? binder) : ExpressionConversionServices
    {
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => compilation.ClassifyConversion(source, destination, includeUserDefined);

        public TypeSymbol NormalizeDestination(TypeSymbol destination)
            => NullableConversion.NormalizeExplicitGeneric(destination);

        public bool IsChecked(BoundExpression expression)
            => CheckedBinding.IsCheckedContext(binder?.SemanticModel?.GetSyntax(expression), defaultValue: true);

        public Conversion ClassifyConstantConversion(TypeSymbol source, object? value, TypeSymbol destination)
            => compilation.ClassifyConversion(new LiteralTypeSymbol(source, value, compilation.Assembly),
                destination, includeUserDefined: false);
    }
}
