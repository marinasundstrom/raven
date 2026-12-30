using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetWithAssignmentMemberSymbolInfo(WithAssignmentSyntax assignment, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        var withExpression = assignment.Parent as WithExpressionSyntax
            ?? assignment.Ancestors().OfType<WithExpressionSyntax>().FirstOrDefault();
        if (withExpression is null)
            return false;

        if (!TryGetWithReceiverType(withExpression.Expression, out var receiverType) ||
            receiverType is null ||
            receiverType.TypeKind == TypeKind.Error)
        {
            return false;
        }

        var memberName = assignment.Name.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return false;

        var members = receiverType
            .GetMembers(memberName)
            .Where(static member => !member.IsStatic && member is PropertySymbol or FieldSymbol)
            .ToImmutableArray<Symbol>();
        if (members.IsDefaultOrEmpty)
            return false;

        var preferred = members.FirstOrDefault(static member => member is PropertySymbol) ?? members[0];

        info = members.Length == 1
            ? new SymbolInfo(preferred)
            : new SymbolInfo(preferred, members, CandidateReason.MemberGroup);
        return true;
    }

    private bool TryGetContextualConvertedType(
        ExpressionSyntax expression,
        TypeSymbol? naturalType,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? convertedType)
    {
        convertedType = null;

        if (naturalType is null || naturalType.TypeKind == TypeKind.Error)
            return false;

        if (!TryGetTargetTypeForExpression(expression, out var targetType) ||
            targetType is not { TypeKind: not TypeKind.Error })
        {
            return false;
        }

        convertedType = ProjectContextualConvertedType(targetType, naturalType);
        return true;
    }

    private bool TryGetArgumentParameterSymbolInfo(ArgumentSyntax argument, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (argument.Parent is not ArgumentListSyntax argumentList ||
            argumentList.Parent is not InvocationExpressionSyntax invocation ||
            !TryGetInvocationMethodSymbol(invocation, out var method) ||
            method is null)
        {
            return false;
        }

        var parameter = GetParameterForArgument(method, argumentList.Arguments, argument);
        if (parameter is null)
            return false;

        info = new SymbolInfo(parameter);
        return true;
    }

    private static MethodSymbol? GetInvocationMethodCandidate(SymbolInfo info)
    {
        if (info.Symbol is MethodSymbol method)
            return method;

        if (!info.CandidateSymbols.IsDefaultOrEmpty)
        {
            foreach (var candidate in info.CandidateSymbols)
            {
                if (candidate is MethodSymbol alternative)
                    return alternative;
            }
        }

        return null;
    }

    private bool TryGetInvocationMethodSymbol(
        InvocationExpressionSyntax invocation,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out MethodSymbol? method)
    {
        if (TryGetCachedSymbolInfo(invocation, out var cachedInvocationInfo))
        {
            method = GetInvocationMethodCandidate(cachedInvocationInfo);
            if (method is not null)
                return true;
        }

        if (_availableInvocationSymbolInfoInProgress.ContainsKey(invocation))
        {
            method = null;
            return false;
        }

        method = GetInvocationMethodCandidate(GetSymbolInfo(invocation));
        if (method is not null)
            return true;

        var boundInvocation = GetBoundNode(invocation);
        method = boundInvocation switch
        {
            BoundInvocationExpression invocationExpression => invocationExpression.Method,
            BoundObjectCreationExpression objectCreation => objectCreation.Constructor,
            _ => null
        };
        if (method is not null)
            return true;

        if (invocation.Expression is TypeSyntax typeSyntax &&
            GetTypeInfo(typeSyntax).Type is NamedTypeSymbol namedType)
        {
            method = namedType.Constructors.FirstOrDefault();
        }
        if (method is not null)
            return true;

        if (GetSymbolInfo(invocation.Expression).Symbol is NamedTypeSymbol expressionType)
            method = expressionType.Constructors.FirstOrDefault();

        return method is not null;
    }

    private static TypeSymbol ProjectContextualConvertedType(TypeSymbol parameterType, TypeSymbol naturalType)
    {
        if (parameterType is not NamedTypeSymbol parameterNamed ||
            naturalType is not NamedTypeSymbol naturalNamed ||
            naturalNamed.TryGetUnionCase() is not { } naturalCase ||
            UnionCarrierInference.Project(naturalNamed, naturalCase) is not { } projectedUnion)
        {
            return parameterType;
        }

        var parameterDefinition = parameterNamed.OriginalDefinition as NamedTypeSymbol ?? parameterNamed;
        var projectedDefinition = projectedUnion.OriginalDefinition as NamedTypeSymbol ?? projectedUnion;
        if (SymbolEqualityComparer.Default.Equals(parameterDefinition, projectedDefinition))
            return projectedUnion;

        var parameterUnionDefinition = parameterNamed.TryGetUnion()?.OriginalDefinition as NamedTypeSymbol;
        if (parameterUnionDefinition is not null &&
            SymbolEqualityComparer.Default.Equals(parameterUnionDefinition, projectedDefinition))
        {
            return projectedUnion;
        }

        return parameterType;
    }

    private SourceMethodSymbol? TryGetEnclosingSourceMethod(SyntaxNode syntaxNode)
    {
        for (var current = syntaxNode; current is not null; current = current.Parent)
        {
            switch (current)
            {
                case FunctionStatementSyntax functionStatement:
                    return TryResolveAvailableFunctionStatementSymbol(functionStatement, out var function) &&
                        function is SourceMethodSymbol sourceFunction
                            ? sourceFunction
                            : null;
                case BaseMethodDeclarationSyntax methodDeclaration:
                    return ResolveCanonicalSourceMethod(methodDeclaration);
            }
        }

        return null;
    }
}
