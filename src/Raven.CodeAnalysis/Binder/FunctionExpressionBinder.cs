using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class FunctionExpressionBinder(SourceLambdaSymbol containingSymbol, Binder parent, FunctionExpressionSyntax syntax) : BlockBinder(containingSymbol, parent)
{
    private readonly Dictionary<string, ParameterSymbol> _parameters = new();
    private readonly string? _recursiveName = syntax is ParenthesizedFunctionExpressionSyntax
    { Identifier: { Kind: not SyntaxKind.None } identifier } ? identifier.ValueText : null;
    private readonly List<LocalSymbol> _declaredLocals = [];

    public void DeclareParameter(ParameterSymbol param)
    {
        if (param.Name == "_" && !param.DeclaringSyntaxReferences.Any(reference =>
            reference.GetSyntax() is ParameterSyntax { Identifier.Text: not "_" }))
            return;

        _parameters[param.Name] = param;
    }

    public IEnumerable<ParameterSymbol> GetParameters() => _parameters.Values;

    internal MethodSymbol? LookupRecursiveFunction(string name) =>
        name == _recursiveName ? (MethodSymbol)ContainingSymbol : null;

    protected override void OnLocalDeclared(LocalSymbol local, SyntaxNode declaringSyntax)
    {
        base.OnLocalDeclared(local, declaringSyntax);
        _declaredLocals.Add(local);
    }

    public override Symbol? LookupSymbol(string name) => LookupSymbolAt(name, null);

    internal Symbol? LookupSymbolAt(string name, IdentifierNameSyntax? usage)
    {
        if (_parameters.TryGetValue(name, out var param))
            return LookupShadowableParameter(param, usage);

        if (LookupRecursiveFunction(name) is { } function)
            return function;

        return base.LookupSymbol(name);
    }

    public override TypeSymbol? LookupType(string name)
    {
        if (ContainingSymbol is MethodSymbol method)
        {
            foreach (var parameter in method.TypeParameters)
            {
                if (parameter.Name == name)
                    return parameter;
            }
        }

        return base.LookupType(name);
    }

    public override BoundExpression BindExpression(ExpressionSyntax expression)
    {
        // Lambda bodies are rebound during target-typed replay; evict any cached nodes
        // (including descendants) so bindings reflect the current lambda parameter scope.
        ClearCachedBoundNodes(expression);

        // Only the lambda body is a statement context. Nested block expressions
        // must preserve their final value, including assignment and mutation values.
        if (expression is BlockSyntax block &&
            block.Parent is FunctionExpressionSyntax or ArrowExpressionClauseSyntax { Parent: FunctionExpressionSyntax })
            return BindBlock(block, allowReturn: true, isExpressionContext: false);

        return base.BindExpression(expression);
    }

    public override BoundStatement BindStatement(StatementSyntax statement)
    {
        // Avoid reusing cached statements (and descendants) bound under a different scope.
        ClearCachedBoundNodes(statement);
        return base.BindStatement(statement);
    }

    private void ClearCachedBoundNodes(SyntaxNode node)
    {
        RemoveCachedBoundNode(node);
        foreach (var child in node.DescendantNodes())
        {
            RemoveCachedBoundNode(child);
        }
    }

    public void CacheLambdaBodyBinders(SyntaxNode node)
    {
        if (node.SyntaxTree is null)
            return;

        CacheBinder(node);
        foreach (var child in node.DescendantNodes())
            CacheBinder(child);
    }

    public HashSet<Symbol> AnalyzeCapturedVariables(BoundExpression body)
        => FunctionExpressionCapturedVariableWalker.Analyze(body, this);

    public bool IsDeclaredInLambda(Symbol symbol)
    {
        if (symbol is ParameterSymbol parameter)
        {
            foreach (var declared in _parameters.Values)
            {
                if (SymbolEqualityComparer.Default.Equals(declared, parameter) || HaveSameDeclaration(declared, parameter))
                    return true;
            }
        }

        foreach (var local in _locals.Values)
        {
            if (SymbolEqualityComparer.Default.Equals(local.Symbol, symbol) ||
                HaveSameDeclaration(local.Symbol, symbol))
            {
                return true;
            }
        }

        foreach (var local in _declaredLocals)
        {
            if (SymbolEqualityComparer.Default.Equals(local, symbol) ||
                HaveSameDeclaration(local, symbol))
            {
                return true;
            }
        }

        if (symbol is LocalSymbol or ParameterSymbol)
        {
            if (IsDeclaredInsideCurrentLambda(symbol))
                return true;

            if (symbol.ContainingSymbol is { } containing &&
                SymbolEqualityComparer.Default.Equals(containing, ContainingSymbol))
            {
                return true;
            }
        }

        return false;
    }

    private bool IsDeclaredInsideCurrentLambda(Symbol symbol)
    {
        var lambdaReferences = ContainingSymbol.DeclaringSyntaxReferences;
        foreach (var symbolReference in symbol.DeclaringSyntaxReferences)
        {
            foreach (var lambdaReference in lambdaReferences)
            {
                if (symbolReference.SyntaxTree == lambdaReference.SyntaxTree &&
                    lambdaReference.Span.Contains(symbolReference.Span))
                {
                    return true;
                }
            }
        }

        return false;
    }

    private static bool HaveSameDeclaration(Symbol left, Symbol right)
    {
        var rightReferences = right.DeclaringSyntaxReferences;
        foreach (var leftReference in left.DeclaringSyntaxReferences)
        {
            foreach (var rightReference in rightReferences)
            {
                if (leftReference.SyntaxTree == rightReference.SyntaxTree &&
                    leftReference.Span == rightReference.Span)
                {
                    return true;
                }
            }
        }

        return false;
    }
}

internal sealed class FunctionExpressionCapturedVariableWalker : BoundTreeWalker
{
    private readonly HashSet<Symbol> _accessedSymbols = new(SymbolEqualityComparer.Default);

    public static HashSet<Symbol> Analyze(BoundExpression body, FunctionExpressionBinder binder)
    {
        var walker = new FunctionExpressionCapturedVariableWalker();
        walker.VisitExpression(body);
        walker._accessedSymbols.RemoveWhere(binder.IsDeclaredInLambda);
        return walker._accessedSymbols;
    }

    public override void VisitLocalAccess(BoundLocalAccess node)
    {
        AddSymbol(node.Symbol);
        base.VisitLocalAccess(node);
    }

    public override void VisitParameterAccess(BoundParameterAccess node)
    {
        AddSymbol(node.Symbol);
        base.VisitParameterAccess(node);
    }

    public override void VisitVariableExpression(BoundVariableExpression node)
    {
        AddSymbol(node.Symbol);
        base.VisitVariableExpression(node);
    }

    public override void VisitSelfExpression(BoundSelfExpression node)
    {
        AddSymbol(node.Symbol);
        base.VisitSelfExpression(node);
    }

    private void AddSymbol(Symbol? symbol)
    {
        if (symbol is not null)
            _accessedSymbols.Add(symbol);
    }
}

sealed class FunctionExpressionSelfCaptureCollector : BoundTreeWalker
{
    private readonly Symbol _containingSymbol;
    private readonly HashSet<Symbol> _captures = new(SymbolEqualityComparer.Default);
    private HashSet<SourceMethodSymbol>? _dependencies;

    private FunctionExpressionSelfCaptureCollector(Symbol containingSymbol)
    {
        _containingSymbol = containingSymbol;
    }

    public static IEnumerable<Symbol> Collect(BoundExpression body, Symbol containingSymbol)
    {
        if (body is null)
            return Array.Empty<Symbol>();

        var collector = new FunctionExpressionSelfCaptureCollector(containingSymbol);
        collector.VisitExpression(body);
        if (containingSymbol is SourceLambdaSymbol lambda)
        {
            var dependencies = collector._dependencies?.ToImmutableArray() ?? [];
            lambda.SetLocalFunctionDependencies(dependencies);
            // Include already bound callees in capture diagnostics as well.
            if (!dependencies.IsEmpty)
                return SourceMethodSymbol.ExpandCaptures(lambda, [.. collector._captures], dependencies);
        }
        return collector._captures;
    }

    public override void VisitInvocationExpression(BoundInvocationExpression node)
    {
        AddDependency(node.Method);
        base.VisitInvocationExpression(node);
    }

    public override void VisitMethodGroupExpression(BoundMethodGroupExpression node)
    {
        AddDependency(node.SelectedMethod);
        base.VisitMethodGroupExpression(node);
    }

    private void AddDependency(MethodSymbol? method)
    {
        if (method?.OriginalDefinition is SourceMethodSymbol source &&
            source.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax() is FunctionStatementSyntax)
            (_dependencies ??= new(ReferenceEqualityComparer.Instance)).Add(source);
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node)
    {
        foreach (var captured in node.CapturedVariables)
        {
            if (captured is not null &&
                ShouldPropagateCapture(captured) &&
                !IsDeclaredInsideLambda(captured, node))
            {
                _captures.Add(captured);
            }
        }

        if (node.Unbound is { LambdaSymbol: Symbols.SourceLambdaSymbol sourceLambda } && sourceLambda.HasCaptures)
        {
            foreach (var captured in sourceLambda.CapturedVariables)
            {
                if (captured is not null &&
                    ShouldPropagateCapture(captured) &&
                    !IsDeclaredInsideLambda(captured, node))
                {
                    _captures.Add(captured);
                }
            }
        }

        base.VisitFunctionExpression(node);
    }

    private bool ShouldPropagateCapture(Symbol captured)
    {
        if (SymbolEqualityComparer.Default.Equals(captured.ContainingSymbol, _containingSymbol))
            return true;

        if (captured is LocalSymbol or ParameterSymbol)
            return true;

        if (captured is TypeSymbol typeSymbol && _containingSymbol.ContainingType is { } containingType)
            return SymbolEqualityComparer.Default.Equals(typeSymbol, containingType);

        return false;
    }

    private static bool IsDeclaredInsideLambda(Symbol captured, BoundFunctionExpression lambda)
    {
        foreach (var capturedReference in captured.DeclaringSyntaxReferences)
        {
            foreach (var lambdaReference in lambda.Symbol?.DeclaringSyntaxReferences ?? [])
            {
                if (capturedReference.SyntaxTree == lambdaReference.SyntaxTree &&
                    lambdaReference.Span.Contains(capturedReference.Span))
                {
                    return true;
                }
            }
        }

        return false;
    }
}
