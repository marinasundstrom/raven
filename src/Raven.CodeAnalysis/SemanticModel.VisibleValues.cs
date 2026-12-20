using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal Symbol? TryLookupVisibleValueSymbol(ExpressionSyntax expression)
        => expression is IdentifierNameSyntax identifier
            ? TryLookupVisibleValueSymbol(expression, identifier.Identifier.ValueText)
            : null;

    internal ImmutableArray<Symbol> GetVisibleValueSymbols(
        SyntaxNode contextNode,
        bool allowBindingFallback = false)
    {
        var position = contextNode.Span.Start;
        var builder = ImmutableArray.CreateBuilder<Symbol>();
        var seenDeclarations = new HashSet<SyntaxNode>();

        foreach (var scopeNode in EnumerateVisibleValueScopes(contextNode))
        {
            var symbols = GetVisibleValueDeclarations(scopeNode);

            for (var i = 0; i < symbols.Length; i++)
            {
                var candidate = symbols[i];
                if (candidate.Start > position || !seenDeclarations.Add(candidate.DeclarationNode))
                    continue;

                if (TryResolveVisibleValueSymbol(candidate, allowBindingFallback) is { } symbol)
                    builder.Add(symbol);
            }
        }

        return builder.ToImmutable();
    }

    internal Symbol? TryLookupVisibleValueSymbol(
        SyntaxNode contextNode,
        string name,
        bool allowBindingFallback = false)
    {
        if (string.IsNullOrEmpty(name))
            return null;

        if (contextNode is IdentifierNameSyntax expression &&
            string.Equals(expression.Identifier.ValueText, name, StringComparison.Ordinal) &&
            TryResolveInterestLocalSymbol(expression) is { } interestSymbol &&
            string.Equals(interestSymbol.Name, name, StringComparison.Ordinal))
        {
            return interestSymbol;
        }

        if (ResolveEnclosingFunctionParameter(contextNode, name) is { } functionParameterSymbol)
            return functionParameterSymbol;

        var position = contextNode.Span.Start;

        foreach (var scopeNode in EnumerateVisibleValueScopes(contextNode))
        {
            var symbols = GetVisibleValueDeclarations(scopeNode);

            for (var i = 0; i < symbols.Length; i++)
            {
                var candidate = symbols[i];
                if (candidate.Start > position ||
                    !string.Equals(candidate.Name, name, StringComparison.Ordinal))
                {
                    continue;
                }

                if (TryResolveVisibleValueSymbol(candidate, allowBindingFallback) is { } symbol)
                    return symbol;
            }
        }

        return null;
    }

    private ImmutableArray<Compilation.VisibleValueDeclaration> GetVisibleValueDeclarations(SyntaxNode scopeNode)
    {
        if (_visibleValueScopeCache.TryGetValue(scopeNode, out var symbols))
            return symbols;

        symbols = GetOrCollectVisibleValueDeclarations(scopeNode);
        _visibleValueScopeCache[scopeNode] = symbols;
        return symbols;
    }

    private ParameterSymbol? ResolveEnclosingFunctionParameter(SyntaxNode contextNode, string name)
    {
        foreach (var ancestor in contextNode.Ancestors())
        {
            if (ancestor is SimpleFunctionExpressionSyntax { Parameter: { } single } &&
                string.Equals(single.Identifier.ValueText, name, StringComparison.Ordinal))
            {
                return TryResolveFunctionExpressionParameterSymbolFast(single, out var symbol) ? symbol : null;
            }

            if (ancestor is not ParenthesizedFunctionExpressionSyntax { ParameterList: { } list })
                continue;

            foreach (var parameter in list.Parameters)
            {
                if (string.Equals(parameter.Identifier.ValueText, name, StringComparison.Ordinal))
                    return TryResolveFunctionExpressionParameterSymbolFast(parameter, out var symbol) ? symbol : null;
            }
        }

        return null;
    }

    private Symbol? TryResolveVisibleValueSymbol(Compilation.VisibleValueDeclaration declaration, bool allowBindingFallback)
    {
        switch (declaration.DeclarationNode)
        {
            case ParameterSyntax parameter:
                if (TryResolveFunctionExpressionParameterSymbolFast(parameter, out var fast))
                    return fast;
                if (parameter.Ancestors().OfType<FunctionExpressionSyntax>().Any())
                    return null;
                if (TryResolveParameterSymbolFast(parameter, out var symbol))
                    return symbol;
                return TryResolveAvailableParameterSymbol(parameter, out var available) ? available : null;

            case VariableDeclaratorSyntax variable:
                return TryGetAvailableLocalDeclarationSymbol(variable, out var local,
                    allowErrorType: true, allowInitializerBinding: true, allowBindingFallback) ? local : null;

            default:
                return null;
        }
    }

    private IEnumerable<SyntaxNode> EnumerateVisibleValueScopes(SyntaxNode contextNode)
    {
        for (SyntaxNode? current = contextNode; current is not null; current = current.Parent)
        {
            if (current is CompilationUnitSyntax || IsNestedExecutableScope(current))
                yield return current;
        }
    }

    private ImmutableArray<Compilation.VisibleValueDeclaration> GetOrCollectVisibleValueDeclarations(SyntaxNode scopeNode)
    {
        if (!IsCollectingDiagnostics &&
            Compilation.TryGetVisibleValueScopeDeclarations(scopeNode, out var descriptors))
        {
            return ResolveVisibleValueDeclarations(scopeNode, descriptors);
        }

        var declarations = CollectVisibleValueDeclarations(scopeNode);
        if (scopeNode.SyntaxTree is not null)
        {
            var start = scopeNode.Span.Start;
            var builder = ImmutableArray.CreateBuilder<Compilation.VisibleValueDeclarationDescriptor>(declarations.Length);
            foreach (var declaration in declarations)
            {
                var node = declaration.DeclarationNode;
                var span = node.Span;
                builder.Add(new(declaration.Name, span.Start - start, span.Length, node.Kind));
            }
            Compilation.StoreVisibleValueScopeDeclarations(scopeNode, builder.MoveToImmutable());
        }

        return declarations;
    }

    private static ImmutableArray<Compilation.VisibleValueDeclaration> CollectVisibleValueDeclarations(SyntaxNode scopeNode)
    {
        var builder = ImmutableArray.CreateBuilder<Compilation.VisibleValueDeclaration>();

        void AddSymbol(string? symbolName, SyntaxNode declarationNode)
        {
            if (!string.IsNullOrWhiteSpace(symbolName))
                builder.Add(new(symbolName, declarationNode is ParameterSyntax ? int.MinValue : declarationNode.Span.Start, declarationNode));
        }

        void AddParameters(IEnumerable<ParameterSyntax> parameters)
        {
            foreach (var parameter in parameters)
                AddSymbol(parameter.Identifier.ValueText, parameter);
        }

        switch (scopeNode)
        {
            case FunctionStatementSyntax function when function.ParameterList is { } parameterList:
                AddParameters(parameterList.Parameters);
                break;
            case MacroDeclarationSyntax macro:
                AddParameters(macro.ParameterList.Parameters);
                break;
            case MethodDeclarationSyntax method when method.ParameterList is { } parameterList:
                AddParameters(parameterList.Parameters);
                break;
            case ConstructorDeclarationSyntax constructor when constructor.ParameterList is { } ctorParameterList:
                AddParameters(ctorParameterList.Parameters);
                break;
            case OperatorDeclarationSyntax @operator when @operator.ParameterList is { } opParameterList:
                AddParameters(opParameterList.Parameters);
                break;
            case ConversionOperatorDeclarationSyntax conversion when conversion.ParameterList is { } conversionParameterList:
                AddParameters(conversionParameterList.Parameters);
                break;
            case SimpleFunctionExpressionSyntax simpleFunction when simpleFunction.Parameter is { } simpleParameter:
                AddSymbol(simpleParameter.Identifier.ValueText, simpleParameter);
                break;
            case ParenthesizedFunctionExpressionSyntax parenthesizedFunction when parenthesizedFunction.ParameterList is { } functionParameterList:
                AddParameters(functionParameterList.Parameters);
                break;
        }

        if (scopeNode is BlockStatementSyntax or CompilationUnitSyntax or ArrowExpressionClauseSyntax or FunctionExpressionSyntax)
        {
            foreach (var node in DescendantNodesExcludingNestedScopes(scopeNode))
            {
                switch (node)
                {
                    case VariableDeclaratorSyntax declarator:
                        AddSymbol(declarator.Identifier.ValueText, declarator);
                        break;
                    case SingleVariableDesignationSyntax designation:
                        AddSymbol(designation.Identifier.ValueText, designation);
                        break;
                }
            }
        }

        if (scopeNode is BlockStatementSyntax or BlockSyntax)
        {
            SyntaxNode? patternOwner = scopeNode.Parent switch
            {
                ForStatementSyntax forStatement => forStatement,
                IfPatternStatementSyntax ifPatternStatement => ifPatternStatement,
                IfPatternExpressionSyntax ifPatternExpression => ifPatternExpression,
                WhilePatternStatementSyntax whilePatternStatement => whilePatternStatement,
                _ => null
            };

            if (patternOwner is not null)
            {
                foreach (var designation in DescendantNodesExcludingNestedScopes(patternOwner).OfType<SingleVariableDesignationSyntax>())
                {
                    AddSymbol(designation.Identifier.ValueText, designation);
                }
            }
        }

        return builder
            .OrderByDescending(static symbol => symbol.Start)
            .ToImmutableArray();
    }

    private static ImmutableArray<Compilation.VisibleValueDeclaration> ResolveVisibleValueDeclarations(
        SyntaxNode scopeNode,
        ImmutableArray<Compilation.VisibleValueDeclarationDescriptor> descriptors)
    {
        if (descriptors.IsDefaultOrEmpty)
            return ImmutableArray<Compilation.VisibleValueDeclaration>.Empty;

        var root = scopeNode.SyntaxTree?.GetRoot() ?? scopeNode.AncestorsAndSelf().Last();
        var start = scopeNode.Span.Start;
        var builder = ImmutableArray.CreateBuilder<Compilation.VisibleValueDeclaration>(descriptors.Length);
        foreach (var descriptor in descriptors)
        {
            var span = new TextSpan(start + descriptor.RelativeStart, descriptor.Length);
            var candidate = root.FindNode(span, getInnermostNodeForTie: true);
            for (var node = candidate; node is not null; node = node.Parent)
            {
                if (node.Kind != descriptor.Kind || node.Span != span)
                    continue;

                builder.Add(new(descriptor.Name, node is ParameterSyntax ? int.MinValue : span.Start, node));
                break;
            }
        }

        return builder.DrainToImmutable();
    }

    internal ImmutableArray<Compilation.VisibleValueDeclaration> GetVisibleValueDeclarationsForTesting(SyntaxNode scopeNode)
        => GetOrCollectVisibleValueDeclarations(scopeNode);

    private static bool IsNestedExecutableScope(SyntaxNode node)
        => node is FunctionStatementSyntax
            or MacroDeclarationSyntax
            or MethodDeclarationSyntax
            or ConstructorDeclarationSyntax
            or OperatorDeclarationSyntax
            or ConversionOperatorDeclarationSyntax
            or FunctionExpressionSyntax
            or AccessorDeclarationSyntax
            or BlockStatementSyntax
            or ArrowExpressionClauseSyntax;

    private static IEnumerable<SyntaxNode> DescendantNodesExcludingNestedScopes(SyntaxNode scopeNode)
    {
        foreach (var child in scopeNode.ChildNodes())
        {
            var isCurrentBlockBody = scopeNode is BlockStatementSyntax && child is BlockSyntax;
            var isCurrentFunctionExpressionBody = scopeNode is FunctionExpressionSyntax && child is BlockStatementSyntax;
            if (!isCurrentBlockBody && !isCurrentFunctionExpressionBody && IsNestedExecutableScope(child))
                continue;

            yield return child;

            foreach (var descendant in DescendantNodesExcludingNestedScopes(child))
                yield return descendant;
        }
    }
}
