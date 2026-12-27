namespace Raven.CodeAnalysis;

internal interface LoweringContext : UseLoweringServices
{
    BinaryOperatorServices Operators { get; }
    bool HasIterationContract { get; }
    bool HasPropagationContract { get; }
    bool SupportsMixedResultAccess { get; }
    ILoweringTraceSink? LoweringTrace { get; }
    Targets.LockMethods? GetLockMethods();
    NamedTypeSymbol? MatchFailureType { get; }
    NamedTypeSymbol? ExpressionFactoryType { get; }
    NamedTypeSymbol? ExpressionParameterType { get; }
    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank, int? fixedLength);
}

public partial class Compilation : LoweringContext
{
    BinaryOperatorServices LoweringContext.Operators => this;
    bool LoweringContext.HasIterationContract => Options.RuntimeIterationContract is not null;
    bool LoweringContext.HasPropagationContract => Options.RuntimePropagationContract is not null;
    bool LoweringContext.SupportsMixedResultAccess => Options.MetadataImportOptions?.UseNativeMetadata == true;
    Targets.LockMethods? LoweringContext.GetLockMethods() => GetLockMethods();
    NamedTypeSymbol? LoweringContext.MatchFailureType => GetTypeByMetadataName("System.InvalidOperationException");
    NamedTypeSymbol? LoweringContext.ExpressionFactoryType => GetTypeByMetadataName("System.Linq.Expressions.Expression");
    NamedTypeSymbol? LoweringContext.ExpressionParameterType => GetTypeByMetadataName("System.Linq.Expressions.ParameterExpression");
}
