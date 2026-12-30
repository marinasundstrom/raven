using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface OperatorCandidateServices
{
    IEnumerable<MethodSymbol> Constrained(string name, TypeParameterSymbol operand);
    IEnumerable<MethodSymbol> Extensions(string name, TypeSymbol operand);
    ImmutableArray<MethodSymbol> Accessible(ImmutableArray<MethodSymbol> methods, Location? location);
}

internal interface UserDefinedOperatorServices : OperatorCandidateServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol UnitType { get; }
    OverloadResolutionResult Resolve(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode? syntax);
    BoundExpression Ambiguous(SyntaxKind kind, ImmutableArray<MethodSymbol> candidates, Location? location);
    BoundExpression[] Convert(MethodSymbol method, BoundArgument[] arguments, SyntaxNode? syntax, Location? location);
    LocalSymbol Temporary(string name, TypeSymbol type, SyntaxNode? syntax);
    BoundExpression HasValue(BoundExpression value);
    BoundLiteralExpression Boolean(bool value);
}

internal interface TruthOperatorServices : UserDefinedOperatorServices
{
    TypeSymbol BooleanType { get; }
    Conversion Classify(TypeSymbol source, TypeSymbol target);
    BoundExpression Apply(BoundExpression value, TypeSymbol target, Conversion conversion, SyntaxNode syntax);
    BoundExpression InvalidCondition(TypeSymbol source, TypeSymbol target, Location location);
    BoundExpression InvalidLogical(SyntaxKind kind, BoundExpression left, BoundExpression right, Location? location);
}
