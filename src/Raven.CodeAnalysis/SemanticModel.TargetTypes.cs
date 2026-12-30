using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetMemberBindingTargetMemberSymbolInfo(MemberBindingExpressionSyntax memberBinding, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        var memberName = memberBinding.Name.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return false;

        if (!TryGetTargetTypeForExpression(memberBinding, out var targetType) ||
            targetType is null ||
            targetType.TypeKind == TypeKind.Error)
        {
            return false;
        }

        if (TryGetTargetTypedUnionCaseSymbolInfo(targetType, memberName, memberBinding, out var unionCaseInfo))
        {
            info = unionCaseInfo;
            return true;
        }

        var members = targetType
            .GetMembers(memberName)
            .Where(static member => member is PropertySymbol or FieldSymbol or MethodSymbol)
            .ToImmutableArray<Symbol>();

        if (members.IsDefaultOrEmpty)
            return false;

        var preferred = members.OfType<PropertySymbol>().FirstOrDefault()
            ?? members.OfType<FieldSymbol>().FirstOrDefault() as Symbol
            ?? members.OfType<MethodSymbol>().FirstOrDefault()
            ?? members[0];

        info = members.Length == 1
            ? new SymbolInfo(preferred)
            : new SymbolInfo(preferred, members, CandidateReason.MemberGroup);
        return true;
    }

    private static bool TryGetTargetTypedUnionCaseSymbolInfo(
        TypeSymbol targetType,
        string memberName,
        MemberBindingExpressionSyntax memberBinding,
        out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (!TryGetTargetTypedUnionCaseType(targetType, memberName, out var caseType))
            return false;

        var constructor = memberBinding.Parent is InvocationExpressionSyntax invocation &&
                          IsSameSyntaxNode(invocation.Expression, memberBinding)
            ? ChooseUnionCaseConstructor(caseType, invocation.ArgumentList.Arguments.Count)
            : null;

        info = constructor is not null
            ? new SymbolInfo(constructor)
            : new SymbolInfo(caseType);
        return true;
    }

    private static bool TryGetTargetTypedUnionCaseType(
        TypeSymbol targetType,
        string memberName,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamedTypeSymbol? caseType)
    {
        caseType = null;

        var normalizedTargetType = targetType.UnwrapLiteralType() ?? targetType;
        normalizedTargetType = normalizedTargetType.GetNonNullableType();

        return normalizedTargetType is NamedTypeSymbol targetNamedType &&
               targetNamedType.TryFindUnionCaseType(memberName, out caseType);
    }

    private static MethodSymbol? ChooseUnionCaseConstructor(
        NamedTypeSymbol caseType,
        int argumentCount)
    {
        var constructors = caseType.Constructors;
        foreach (var constructor in constructors)
        {
            if (SupportsInvocationArgumentCount(constructor.Parameters, argumentCount))
                return constructor;
        }

        return constructors.FirstOrDefault();
    }

    private static bool SupportsInvocationArgumentCount(
        ImmutableArray<ParameterSymbol> parameters,
        int argumentCount)
    {
        var hasParamsParameter = parameters.Length > 0 && parameters[^1].IsVarParams;
        if (!hasParamsParameter && argumentCount > parameters.Length)
            return false;

        var required = parameters.Length;
        while (required > 0 &&
               (parameters[required - 1].HasExplicitDefaultValue || parameters[required - 1].IsVarParams))
        {
            required--;
        }

        return argumentCount >= required;
    }

    private bool TryGetTargetTypeForExpression(ExpressionSyntax expression, out TypeSymbol? targetType)
    {
        targetType = null;

        if (TryGetArgumentTargetTypeForExpression(expression, out targetType))
            return true;

        if (expression.Parent is ReturnStatementSyntax &&
            TryGetEnclosingSourceMethod(expression) is { } method)
        {
            targetType = method.ReturnType;
            if (method.IsAsync &&
                AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, targetType) is { } asyncResultType)
            {
                targetType = asyncResultType;
            }

            return targetType.TypeKind != TypeKind.Error;
        }

        if (expression.Parent is EqualsValueClauseSyntax initializer && GetInitializerTypeAnnotation(initializer) is { } annotationType)
        {
            targetType = GetTypeInfo(annotationType).Type;
            return targetType is not null && targetType.TypeKind != TypeKind.Error;
        }

        if (expression.Parent is WithAssignmentSyntax withAssignment &&
            TryGetWithAssignmentMemberSymbolInfo(withAssignment, out var withAssignmentInfo))
        {
            targetType = withAssignmentInfo.Symbol switch
            {
                PropertySymbol property => property.Type,
                FieldSymbol field => field.Type,
                _ => null
            };

            return targetType is not null && targetType.TypeKind != TypeKind.Error;
        }

        return false;
    }

    private static TypeSyntax? GetInitializerTypeAnnotation(EqualsValueClauseSyntax initializer) =>
        initializer.Parent switch
        {
            VariableDeclaratorSyntax variable => variable.TypeAnnotation?.Type,
            PropertyDeclarationSyntax property => property.Type?.Type,
            _ => null
        };

    internal bool TryGetContextualTargetTypeForExpression(ExpressionSyntax expression, out TypeSymbol? targetType)
        => TryGetTargetTypeForExpression(expression, out targetType);

    private bool TryGetArgumentTargetTypeForExpression(ExpressionSyntax expression, out TypeSymbol? targetType)
    {
        targetType = null;

        var contextualExpression = expression;
        if (expression.Parent is InvocationExpressionSyntax invocation &&
            IsSameSyntaxNode(invocation.Expression, expression))
        {
            contextualExpression = invocation;
        }

        if (contextualExpression.Parent is not ArgumentSyntax argument ||
            !IsSameSyntaxNode(argument.Expression, contextualExpression) ||
            argument.Parent is not ArgumentListSyntax argumentList ||
            argumentList.Parent is not InvocationExpressionSyntax containingInvocation)
        {
            return false;
        }

        var parameterType = TryGetCommonConstructorArgumentType(containingInvocation, argumentList.Arguments, argument, allowSymbolLookup: true)
            ?? TryGetInvocationArgumentParameterType(containingInvocation, argumentList.Arguments, argument);
        if (parameterType is null || parameterType.TypeKind == TypeKind.Error)
            return false;

        targetType = parameterType;
        return true;
    }

    private TypeSymbol? TryGetCommonConstructorArgumentType(
        InvocationExpressionSyntax invocation,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        ArgumentSyntax argument,
        bool allowSymbolLookup)
    {
        var expression = invocation.Expression;
        NamedTypeSymbol? typeSymbol = null;
        if (expression is TypeSyntax typeSyntax &&
            GetTypeInfo(typeSyntax).Type is NamedTypeSymbol directType)
        {
            typeSymbol = directType;
        }
        else if (expression is IdentifierNameSyntax identifier &&
                 TryLookupAvailableNamedType(identifier.Identifier.ValueText, 0, out var availableType) &&
                 availableType is not null)
        {
            typeSymbol = availableType;
        }
        else if (expression is GenericNameSyntax genericName)
        {
            var typeArguments = ResolveAvailableTypeArguments(genericName.TypeArgumentList);
            if (!typeArguments.IsDefault &&
                TryLookupAvailableNamedType(genericName.Identifier.ValueText, typeArguments.Length, out var availableGenericType) &&
                availableGenericType is not null)
            {
                typeSymbol = availableGenericType.TypeParameters.Length == typeArguments.Length
                    ? availableGenericType.Construct(typeArguments.ToArray()) as NamedTypeSymbol
                    : availableGenericType;
            }
        }
        else if (allowSymbolLookup && GetSymbolInfo(expression).Symbol is NamedTypeSymbol expressionType)
        {
            typeSymbol = expressionType;
        }

        if (typeSymbol is null)
            return null;

        return TryGetCommonConstructorArgumentType(typeSymbol, arguments, argument);
    }

    private static TypeSymbol? TryGetCommonConstructorArgumentType(
        NamedTypeSymbol typeSymbol,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        ArgumentSyntax argument)
    {
        TypeSymbol? commonType = null;
        var hasCommonType = false;

        foreach (var constructor in typeSymbol.Constructors)
        {
            var parameter = GetParameterForArgument(constructor, arguments, argument);
            if (parameter is null)
                continue;

            if (!hasCommonType)
            {
                commonType = parameter.Type;
                hasCommonType = true;
                continue;
            }

            if (!SymbolEqualityComparer.Default.Equals(commonType, parameter.Type))
                return null;
        }

        return hasCommonType ? commonType : null;
    }

    private TypeSymbol? TryGetInvocationArgumentParameterType(
        InvocationExpressionSyntax invocation,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        ArgumentSyntax argument)
    {
        if (!TryGetInvocationMethodSymbol(invocation, out var method) || method is null)
            return null;

        return GetParameterForArgument(method, arguments, argument)?.Type;
    }

    private bool TryGetAvailableTargetTypeForUnionCaseInvocation(
        InvocationExpressionSyntax invocation,
        out TypeSymbol? targetType)
    {
        targetType = null;

        if (invocation.Parent is ArgumentSyntax argument &&
            IsSameSyntaxNode(argument.Expression, invocation) &&
            argument.Parent is ArgumentListSyntax argumentList &&
            argumentList.Parent is InvocationExpressionSyntax containingInvocation)
        {
            targetType = TryGetCommonConstructorArgumentType(
                containingInvocation,
                argumentList.Arguments,
                argument, allowSymbolLookup: false);
            return targetType is not null && targetType.TypeKind != TypeKind.Error;
        }

        if (invocation.Parent is EqualsValueClauseSyntax initializer && GetInitializerTypeAnnotation(initializer) is { } annotationType)
        {
            targetType = GetTypeInfo(annotationType).Type;
            return targetType is not null && targetType.TypeKind != TypeKind.Error;
        }

        return false;
    }

    private static ParameterSymbol? GetParameterForArgument(
        MethodSymbol method,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        ArgumentSyntax argument)
    {
        var parameters = method.Parameters;
        if (argument.NameColon?.Name.Identifier.ValueText is { Length: > 0 } argumentName)
        {
            foreach (var parameter in parameters)
            {
                if (string.Equals(parameter.Name, argumentName, StringComparison.OrdinalIgnoreCase))
                    return parameter;
            }

            return null;
        }

        var argumentIndex = -1;
        for (var i = 0; i < arguments.Count; i++)
        {
            if (arguments[i] == argument)
            {
                argumentIndex = i;
                break;
            }
        }

        if (argumentIndex < 0)
            return null;

        if (argumentIndex < parameters.Length)
            return parameters[argumentIndex];

        var lastParameter = parameters.LastOrDefault();
        return lastParameter?.IsVarParams == true ? lastParameter : null;
    }
}
