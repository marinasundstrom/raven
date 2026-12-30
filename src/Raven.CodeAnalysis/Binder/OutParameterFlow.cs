namespace Raven.CodeAnalysis;

internal interface OutParameterFlow
{
    bool IsExhaustive(BoundMatchStatement statement);
    bool CanCompleteNormally(BoundStatement statement);
}
