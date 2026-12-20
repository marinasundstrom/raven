namespace Raven.CodeAnalysis;

internal interface LoweringContext : UseLoweringServices
{
    BinaryOperatorServices Operators { get; }
    bool HasIterationContract { get; }
    bool HasPropagationContract { get; }
    ILoweringTraceSink? LoweringTrace { get; }
    Targets.LockMethods? GetLockMethods();
}

public partial class Compilation : LoweringContext
{
    BinaryOperatorServices LoweringContext.Operators => this;
    bool LoweringContext.HasIterationContract => Options.RuntimeIterationContract is not null;
    bool LoweringContext.HasPropagationContract => Options.RuntimePropagationContract is not null;
    Targets.LockMethods? LoweringContext.GetLockMethods() => GetLockMethods();
}
