using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class LambdaOperationImplementation(
    SemanticModel semanticModel,
    BoundFunctionExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Lambda, syntax, bound.Type, isImplicit), LambdaOperation
{
    private ImmutableArray<ParameterSymbol>? _parameters;

    public ImmutableArray<ParameterSymbol> Parameters => _parameters ??= ImmutableArray.CreateRange(bound.Parameters);

    private ImmutableArray<Symbol>? _capturedVariables;

    public ImmutableArray<Symbol> CapturedVariables => _capturedVariables ??= ImmutableArray.CreateRange(bound.CapturedVariables);

    public TypeSymbol ReturnType => bound.ReturnType;

    public ImmutableArray<NamedTypeSymbol> CandidateDelegates => bound.CandidateDelegates;

    public Operation? Body => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not FunctionExpressionSyntax lambda)
            return [];

        return lambda.Body is { } block
            ? OperationUtilities.OneOrNone(SemanticModel.GetOperation(block))
            : OperationUtilities.ExpressionChild(SemanticModel, lambda.ExpressionBody?.Expression);
    }
}

internal sealed class UnionCaseOperationImplementation(
    SemanticModel semanticModel,
    BoundUnionCaseExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.UnionCase, syntax, bound.Type, isImplicit), UnionCaseOperation
{
    public NamedTypeSymbol UnionType => bound.UnionType;

    public NamedTypeSymbol CaseType => bound.CaseType;

    public MethodSymbol? Constructor => bound.CaseConstructor;

    public ImmutableArray<Operation> Arguments => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<Operation>(bound.Arguments.Length);
        foreach (var argument in bound.Arguments)
            builder.AddIfNotNull(OperationUtilities.CreateOperationFromBound(SemanticModel, argument, Syntax));

        return builder.DrainToImmutable();
    }
}

internal sealed class MatchOperationImplementation(
    SemanticModel semanticModel,
    ImmutableArray<BoundMatchArm> boundArms,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Switch, syntax, type, isImplicit), SwitchOperation
{
    private Operation? _value;

    public Operation? Value
    {
        get
        {
            _ = ChildOperations;
            return _value;
        }
    }

    private ImmutableArray<Operation> _patterns = [];

    public ImmutableArray<Operation> Patterns
    {
        get
        {
            _ = ChildOperations;
            return _patterns;
        }
    }

    private ImmutableArray<Operation> _guards = [];

    public ImmutableArray<Operation> Guards
    {
        get
        {
            _ = ChildOperations;
            return _guards;
        }
    }

    private ImmutableArray<Operation> _armValues = [];

    public ImmutableArray<Operation> ArmValues
    {
        get
        {
            _ = ChildOperations;
            return _armValues;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax switch
        {
            MatchExpressionSyntax prefix => BindMatch(prefix.Expression, prefix.Arms),
            PostfixMatchExpressionSyntax postfix => BindMatch(postfix.Expression, postfix.Arms),
            MatchStatementSyntax statement => BindMatch(statement.Expression, statement.Arms),
            _ => []
        };

    private ImmutableArray<Operation> BindMatch(ExpressionSyntax input, SyntaxList<MatchArmSyntax> arms)
    {
        _value = SemanticModel.GetOperation(input);
        var patterns = ImmutableArray.CreateBuilder<Operation>(arms.Count);
        var guards = ImmutableArray.CreateBuilder<Operation>(0);
        var values = ImmutableArray.CreateBuilder<Operation>(arms.Count);
        var aligned = boundArms.Length == arms.Count;
        for (var i = 0; i < arms.Count; i++)
        {
            var arm = arms[i];
            patterns.AddIfNotNull(SemanticModel.GetOperation(arm.Pattern));
            if (arm.WhenClause is { } clause)
                guards.AddIfNotNull(SemanticModel.GetOperation(clause.Guard));

            var result = aligned
                ? OperationUtilities.CreateOperationFromBound(SemanticModel, boundArms[i].Expression, arm.Expression)
                : SemanticModel.GetOperation(arm.Expression);
            values.AddIfNotNull(result);
        }

        _patterns = patterns.DrainToImmutable();
        _guards = guards.DrainToImmutable();
        _armValues = values.DrainToImmutable();
        var children = ImmutableArray.CreateBuilder<Operation>(1 + _patterns.Length + _guards.Length + _armValues.Length);
        children.AddIfNotNull(_value);
        children.AddRange(_patterns);
        children.AddRange(_guards);
        children.AddRange(_armValues);
        return children.DrainToImmutable();
    }
}

internal sealed class IsPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundIsPatternExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.IsPattern, syntax, bound.Type, isImplicit), IsPatternOperation
{
    private Operation? _value;

    public Operation? Value
    {
        get
        {
            _ = ChildOperations;
            return _value;
        }
    }

    private Operation? _pattern;

    public Operation? Pattern
    {
        get
        {
            _ = ChildOperations;
            return _pattern;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        return Syntax switch
        {
            IsPatternExpressionSyntax test => BindPattern(test.Expression, test.Pattern),
            IfPatternStatementSyntax statement => BindPattern(statement.Expression, statement.Pattern),
            IfPatternExpressionSyntax expression => BindPattern(expression.Value, expression.Pattern),
            WhilePatternStatementSyntax loopStatement => BindPattern(loopStatement.Expression, loopStatement.Pattern),
            _ => BindPattern(Syntax, Syntax)
        };
    }

    private ImmutableArray<Operation> BindPattern(SyntaxNode valueSyntax, SyntaxNode patternSyntax)
    {
        _value = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Expression, valueSyntax);
        _pattern = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Pattern, patternSyntax);
        return ImmutableArray.CreateBuilder<Operation>(2)
            .AddIfNotNull(_value)
            .AddIfNotNull(_pattern)
            .DrainToImmutable();
    }
}

internal sealed class ConstantPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundConstantPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.ConstantPattern, syntax, bound.Type, isImplicit), ConstantPatternOperation
{
    public object? ConstantValue => bound.ConstantValue;

    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (bound.Expression is { } expression && SemanticModel.GetSyntax(expression) is { } mapped)
            return OperationUtilities.OneOrNone(SemanticModel.GetOperation(mapped));

        var source = Syntax switch
        {
            ConstantPatternSyntax constant => constant.Expression,
            ComparisonPatternSyntax comparison => comparison.Expression,
            _ => null
        };
        return OperationUtilities.ExpressionChild(SemanticModel, source);
    }
}

internal sealed class ComparisonPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundComparisonPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.ComparisonPattern, syntax, bound.Type, isImplicit), ComparisonPatternOperation
{
    public SyntaxKind OperatorKind => Syntax is ComparisonPatternSyntax comparison
        ? comparison.OperatorToken.Kind
        : bound.Operator switch
        {
            BoundComparisonPatternOperator.Equals => SyntaxKind.EqualsEqualsToken,
            BoundComparisonPatternOperator.NotEquals => SyntaxKind.NotEqualsToken,
            BoundComparisonPatternOperator.LessThan => SyntaxKind.LessThanToken,
            BoundComparisonPatternOperator.LessThanOrEqual => SyntaxKind.LessThanOrEqualsToken,
            BoundComparisonPatternOperator.GreaterThan => SyntaxKind.GreaterThanToken,
            BoundComparisonPatternOperator.GreaterThanOrEqual => SyntaxKind.GreaterThanOrEqualsToken,
            _ => SyntaxKind.None
        };

    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var fallback = (Syntax as ComparisonPatternSyntax)?.Expression ?? Syntax;
        return OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Value, fallback));
    }
}

internal sealed class NotPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundNotPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.NotPattern, syntax, bound.Type, isImplicit), NotPatternOperation
{
    public Operation? Pattern => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is UnaryPatternSyntax unary ? OperationUtilities.OneOrNone(SemanticModel.GetOperation(unary.Pattern)) : [];
}

internal sealed class AndPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundAndPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.AndPattern, syntax, bound.Type, isImplicit), AndPatternOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is BinaryPatternSyntax binary ? BindOperands(binary.Left, binary.Right) : [];
}

internal sealed class OrPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundOrPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.OrPattern, syntax, bound.Type, isImplicit), OrPatternOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is BinaryPatternSyntax binary ? BindOperands(binary.Left, binary.Right) : [];
}
