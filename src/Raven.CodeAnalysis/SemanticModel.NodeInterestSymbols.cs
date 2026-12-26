using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetCachedNodeInterestSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        if (Compilation.TryGetNodeInterestSymbolDescriptor(node, out var cachedDescriptor) &&
            ResolveNodeInterestSymbolDescriptor(cachedDescriptor) is { } cachedSymbol)
        {
            info = new SymbolInfo(cachedSymbol);
            return true;
        }

        info = default;
        return false;
    }

    private bool TryGetDeclarationSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        var declarationNode = node switch
        {
            ParameterSyntax => node,
            VariableDeclaratorSyntax => node,
            SingleVariableDesignationSyntax => node,
            FunctionExpressionSyntax => node,
            IdentifierNameSyntax identifier => TryGetIdentifierDeclarationParent(identifier),
            _ => null
        };

        var symbol = declarationNode switch
        {
            null => null,
            FunctionExpressionSyntax functionExpression when TryGetFunctionExpressionSymbol(functionExpression, out var functionSymbol) => functionSymbol,
            ParameterSyntax parameter when TryResolveFunctionExpressionParameterSymbolFast(parameter, out var fastFunctionParameter) => fastFunctionParameter,
            ParameterSyntax parameter when parameter.FirstAncestorOrSelf<FunctionExpressionSyntax>() is not null => null,
            ParameterSyntax parameter => TryResolveParameterSymbolFast(parameter, out var parameterSymbol) ? parameterSymbol : GetDeclaredSymbol(parameter),
            VariableDeclaratorSyntax variableDeclarator when TryGetAvailableLocalDeclarationSymbol(variableDeclarator, out var localSymbol, allowErrorType: true) => localSymbol,
            SingleVariableDesignationSyntax designation when TryResolveAvailablePatternDesignationSymbol(designation, out var designationSymbol, allowErrorType: true) => designationSymbol,
            _ => GetDeclaredSymbol(declarationNode)
        };

        info = default;
        return symbol is not null && CacheAvailableSymbol(node, symbol, out info);
    }

    private static SyntaxNode? TryGetIdentifierDeclarationParent(IdentifierNameSyntax identifier)
    {
        var span = identifier.Identifier.Span;
        return identifier.Parent switch
        {
            TypeDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            UnionDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            CaseDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            DelegateDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            MethodDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            ConstructorDeclarationSyntax declaration when declaration.InitKeyword.Span == span => declaration,
            ParameterlessConstructorDeclarationSyntax declaration when declaration.InitKeyword.Span == span => declaration,
            FunctionStatementSyntax declaration when declaration.Identifier.Span == span => declaration,
            PropertyDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            EventDeclarationSyntax declaration when declaration.Identifier.Span == span => declaration,
            AccessorDeclarationSyntax declaration when declaration.Keyword.Span == span => declaration,
            ParameterSyntax declaration when declaration.Identifier.Span == span => declaration,
            VariableDeclaratorSyntax declaration when declaration.Identifier.Span == span => declaration,
            _ => null
        };
    }

    internal bool TryGetNodeInterestSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        if (TryGetCachedNodeInterestSymbolInfo(node, out info))
            return true;

        Symbol? symbol = node switch
        {
            IdentifierNameSyntax identifier when TryGetPropertySubpatternMemberSymbol(identifier, out var property) => property,
            MemberPatternPathSyntax path when TryGetCasePatternPathSymbol(path, out var pathCase) => pathCase,
            SimpleNameSyntax name when name is IdentifierNameSyntax or GenericNameSyntax && TryGetCasePatternHeadSymbol(name, out var head) => head,
            TypeSyntax type when TryGetProjectedPatternTypeSymbol(type, out var projected) => projected,
            IdentifierNameSyntax identifier when IsValueIdentifierLookupContext(identifier) => TryLookupVisibleValueSymbol(identifier),
            ParameterSyntax parameter when TryResolveFunctionExpressionParameterSymbolFast(parameter, out var fast) => fast,
            ParameterSyntax parameter when parameter.FirstAncestorOrSelf<FunctionExpressionSyntax>() is null => GetDeclaredSymbol(parameter),
            VariableDeclaratorSyntax variable => GetDeclaredSymbol(variable),
            SingleVariableDesignationSyntax designation when TryResolveAvailablePatternDesignationSymbol(designation, out var local, allowErrorType: true) => local,
            SingleVariableDesignationSyntax designation => GetDeclaredSymbol(designation),
            FunctionExpressionSyntax function when TryGetFunctionExpressionSymbol(function, out var method) => method,
            _ => null
        };

        if (symbol is null)
            return false;

        info = new SymbolInfo(symbol);
        StoreNodeInterestSymbolDescriptor(node, symbol);
        return true;
    }

    private Symbol? ResolveNodeInterestSymbolDescriptor(NodeInterestSymbolDescriptor descriptor)
    {
        if (descriptor.FindDeclaration(SyntaxTree) is not { } current)
            return null;

        return current switch
        {
            ParameterSyntax parameter when parameter.FirstAncestorOrSelf<FunctionExpressionSyntax>() is not null
                => null,
            ParameterSyntax parameter when TryResolveParameterSymbolFast(parameter, out var parameterSymbol)
                => parameterSymbol,
            VariableDeclaratorSyntax variableDeclarator when variableDeclarator.Initializer?.Value.DescendantNodesAndSelf().OfType<FunctionExpressionSyntax>().Any() == true
                => null,
            VariableDeclaratorSyntax variableDeclarator when TryGetAvailableLocalDeclarationSymbol(variableDeclarator, out var localSymbol, allowErrorType: true)
                => localSymbol,
            SingleVariableDesignationSyntax designation when TryResolveAvailablePatternDesignationSymbol(designation, out var designationSymbol, allowErrorType: true)
                => designationSymbol,
            FunctionExpressionSyntax functionExpression when TryGetFunctionExpressionSymbol(functionExpression, out var functionSymbol)
                => functionSymbol,
            SyntaxNode declaredNode when TryResolveAvailableDeclaredSymbol(declaredNode, out var declaredSymbol)
                => declaredSymbol,
            _ => GetDeclaredSymbol(current)
        };
    }
}
