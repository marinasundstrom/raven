namespace Raven.CodeAnalysis;

public partial class Compilation : ParamsInferenceServices
{
    Conversion ParamsInferenceServices.ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination)
        => BoundExpressionConversions.Classify(this, expression, destination);
}
