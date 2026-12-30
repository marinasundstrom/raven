using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    public ImmutableArray<Symbol> GetCapturedVariables(Symbol symbol)
    {
        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        if (symbol is null)
            return ImmutableArray<Symbol>.Empty;

        return symbol switch
        {
            MethodSymbol method => GetCapturedVariablesFromMethodSymbol(method),
            LocalSymbol local => GetCapturedVariablesFromLocalSymbol(local),
            _ => ImmutableArray<Symbol>.Empty
        };
    }

    private ImmutableArray<Symbol> GetCapturedVariablesFromMethodSymbol(MethodSymbol method)
    {
        if (method is SourceLambdaSymbol sourceLambda)
        {
            var captures = sourceLambda.CapturedVariables;
            if (captures.IsDefaultOrEmpty &&
                GetDeclaringFunctionExpression(sourceLambda) is { } functionExpression)
            {
                return GetCapturedVariables(functionExpression);
            }

            return captures;
        }

        if (GetDeclaringFunctionExpression(method) is { } declaringFunctionExpression)
            return GetCapturedVariables(declaringFunctionExpression);

        if (method is SourceMethodSymbol sourceMethod)
            return GetOrComputeFunctionCapturedVariables(sourceMethod);

        if (method.OriginalDefinition is { } originalDefinition &&
            !SymbolEqualityComparer.Default.Equals(originalDefinition, method))
        {
            return GetCapturedVariablesFromMethodSymbol(originalDefinition);
        }

        if (method.ConstructedFrom is { } constructedFrom &&
            !SymbolEqualityComparer.Default.Equals(constructedFrom, method))
        {
            return GetCapturedVariablesFromMethodSymbol(constructedFrom);
        }

        return ImmutableArray<Symbol>.Empty;
    }

    private static FunctionExpressionSyntax? GetDeclaringFunctionExpression(MethodSymbol method)
    {
        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            for (var node = reference.GetSyntax(); node is not null; node = node.Parent)
            {
                if (node is FunctionStatementSyntax)
                    break;

                if (node is FunctionExpressionSyntax lambda)
                    return lambda;
            }
        }

        return null;
    }

    private ImmutableArray<Symbol> GetCapturedVariablesFromLocalSymbol(LocalSymbol local)
    {
        if (local is SourceFunctionValueSymbol functionValue)
            return GetCapturedVariables(functionValue.TargetMethod);

        if (local.DeclaringSyntaxReferences.IsDefaultOrEmpty)
            return ImmutableArray<Symbol>.Empty;

        foreach (var syntaxRef in local.DeclaringSyntaxReferences)
        {
            if (syntaxRef.GetSyntax() is VariableDeclaratorSyntax { Initializer.Value: FunctionExpressionSyntax functionExpression })
                return GetCapturedVariables(functionExpression);
        }

        return ImmutableArray<Symbol>.Empty;
    }

    public ImmutableArray<Symbol> GetCapturedVariables(SyntaxNode node)
    {
        ValidateSyntaxNode(node, nameof(node));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        if (node is FunctionStatementSyntax functionStatement &&
            !MayFunctionStatementCapture(functionStatement))
        {
            return ImmutableArray<Symbol>.Empty;
        }

        if (node is FunctionStatementSyntax function &&
            GetDeclaredSymbol(function) is Symbol functionSymbol)
        {
            return GetCapturedVariables(functionSymbol);
        }

        if (node is FunctionExpressionSyntax lambdaSyntax &&
            GetBoundFunctionExpressionForCapture(lambdaSyntax) is { } boundLambda)
        {
            return boundLambda.CapturedVariables
                .Where(static symbol => symbol is not null)
                .Distinct(SymbolEqualityComparer.Default)
                .ToImmutableArray();
        }

        var symbol = node switch
        {
            VariableDeclaratorSyntax variableDeclarator => GetDeclaredSymbol(variableDeclarator),
            ParameterSyntax parameter => GetDeclaredSymbol(parameter),
            _ => GetSymbolInfo(node).Symbol
        };

        return symbol is null
            ? ImmutableArray<Symbol>.Empty
            : IsCapturedVariable(symbol) ? ImmutableArray.Create(symbol) : ImmutableArray<Symbol>.Empty;
    }

    private BoundFunctionExpression? GetBoundFunctionExpressionForCapture(FunctionExpressionSyntax functionExpression)
    {
        // An empty capture set on a contextually bound lambda is a valid result.
        if (TryGetContextualBoundFunctionExpression(functionExpression, out var boundFunction))
            return boundFunction;

        var owner = GetInterestBindingRoot(functionExpression, includeExtendedExecutableRoots: true);
        if (owner is not null && !ReferenceEquals(owner, functionExpression) &&
            FindFunctionInRoot(owner, functionExpression) is { } fromOwner)
        {
            return fromOwner;
        }

        var root = GetFunctionExpressionRebindRoot(functionExpression);
        if (!ReferenceEquals(root, owner) && !ReferenceEquals(root, functionExpression) &&
            FindFunctionInRoot(root, functionExpression) is { } rebound)
        {
            return rebound;
        }

        return GetBoundNode(functionExpression) as BoundFunctionExpression;
    }

    private BoundFunctionExpression? FindFunctionInRoot(SyntaxNode root, FunctionExpressionSyntax expression)
    {
        var boundRoot = BindContextualRootForSemanticQuery(root);
        if (!TryFindBoundNodeBySyntax(boundRoot, expression, out var node) ||
            node is not BoundFunctionExpression function)
        {
            return null;
        }

        CacheBoundNode(expression, function, GetBinderForIncrementalSemanticQuery(expression));
        return function;
    }

    public bool IsCapturedVariable(Symbol symbol)
    {
        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        if (symbol is not LocalSymbol and not ParameterSymbol and not TypeSymbol)
            return false;

        var root = SyntaxTree.GetRoot();
        foreach (var function in root.DescendantNodes().OfType<FunctionStatementSyntax>())
        {
            if (GetDeclaredSymbol(function) is not Symbol functionSymbol)
                continue;

            var captures = GetCapturedVariables(functionSymbol);
            if (!captures.IsDefaultOrEmpty &&
                ContainsCapturedSymbol(captures, symbol))
            {
                return true;
            }
        }

        foreach (var lambda in root.DescendantNodes().OfType<FunctionExpressionSyntax>())
        {
            var captures = GetCapturedVariables(lambda);
            if (!captures.IsDefaultOrEmpty &&
                ContainsCapturedSymbol(captures, symbol))
            {
                return true;
            }
        }

        return false;
    }

    private static bool ContainsCapturedSymbol(ImmutableArray<Symbol> captures, Symbol symbol)
    {
        if (captures.Contains(symbol, SymbolEqualityComparer.Default))
            return true;

        var references = symbol.DeclaringSyntaxReferences;
        foreach (var captured in captures)
        {
            if (captured is null)
                continue;

            foreach (var candidate in captured.DeclaringSyntaxReferences)
            {
                foreach (var reference in references)
                {
                    if (candidate.SyntaxTree == reference.SyntaxTree && candidate.Span == reference.Span)
                        return true;
                }
            }
        }

        return false;
    }

    private ImmutableArray<Symbol> GetOrComputeFunctionCapturedVariables(SourceMethodSymbol method)
    {
        if (!method.CapturedVariables.IsDefaultOrEmpty)
            return method.CapturedVariables;

        if (method.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax() is not FunctionStatementSyntax function ||
            !MayFunctionStatementCapture(function))
        {
            return ImmutableArray<Symbol>.Empty;
        }

        if (function.Parent is GlobalStatementSyntax globalStatement &&
            SyntaxTree.GetRoot() is CompilationUnitSyntax root)
        {
            EnsureTopLevelCompilationUnitBound(root);
            BindPrecedingGlobalStatementsForScope(
                root,
                globalStatement,
                GetBinderForIncrementalSemanticQuery(globalStatement),
                requireCompleteDeclarations: false);
        }
        else
        {
            BindPrecedingStatementsForScope(function);
        }

        var body = (SyntaxNode?)function.Body ?? function.ExpressionBody;
        if (body is null)
            return ImmutableArray<Symbol>.Empty;

        var functionBody = GetBoundNode(body, BoundTreeView.Original) as BoundBlockStatement
            ?? GetBoundNode(body, BoundTreeView.Lowered) as BoundBlockStatement;
        if (functionBody is null)
            return ImmutableArray<Symbol>.Empty;

        LocalFunctionCaptureAnalysis.Update(method, functionBody);
        return method.CapturedVariables;
    }

    private void BindPrecedingStatementsForScope(StatementSyntax owner)
    {
        if (owner.Parent is null)
            return;

        foreach (var sibling in owner.Parent.ChildNodes().OfType<StatementSyntax>())
        {
            if (sibling.Span.Start >= owner.Span.Start)
                break;

            GetBinderForIncrementalSemanticQuery(sibling).EnsureStatementDeclarations(sibling);
        }
    }

    private bool MayFunctionStatementCapture(FunctionStatementSyntax function)
    {
        for (SyntaxNode? current = function.Parent; current is not null; current = current.Parent)
        {
            if (current is BlockStatementSyntax)
                return true;

            if (current is GlobalStatementSyntax globalStatement &&
                Compilation.IsTopLevelFunctionMember(globalStatement))
            {
                return Compilation.IsInRunnableFileScope(globalStatement);
            }

            if (current is CompilationUnitSyntax or BaseNamespaceDeclarationSyntax)
                return false;
        }

        return false;
    }
}
