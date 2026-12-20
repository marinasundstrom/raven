namespace Raven.CodeAnalysis;

internal interface LoweringContext : UseLoweringServices
{
    BinaryOperatorServices Operators { get; }
    bool HasIterationContract { get; }
    bool HasPropagationContract { get; }
    ILoweringTraceSink? LoweringTrace { get; }
    Targets.LockMethods? GetLockMethods();
    NamedTypeSymbol? ExpressionFactoryType { get; }
    NamedTypeSymbol? ExpressionParameterType { get; }
    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank, int? fixedLength);
}

public partial class Compilation : LoweringContext
{
    BinaryOperatorServices LoweringContext.Operators => this;
    bool LoweringContext.HasIterationContract => Options.RuntimeIterationContract is not null;
    bool LoweringContext.HasPropagationContract => Options.RuntimePropagationContract is not null;
    Targets.LockMethods? LoweringContext.GetLockMethods() => GetLockMethods();
    NamedTypeSymbol? LoweringContext.ExpressionFactoryType => GetTypeByMetadataName("System.Linq.Expressions.Expression");
    NamedTypeSymbol? LoweringContext.ExpressionParameterType => GetTypeByMetadataName("System.Linq.Expressions.ParameterExpression");
}
