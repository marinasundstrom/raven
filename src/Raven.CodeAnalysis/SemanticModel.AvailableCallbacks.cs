using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static IEnumerable<ParameterSyntax> GetFunctionExpressionParameters(FunctionExpressionSyntax functionExpression)
    {
        return functionExpression switch
        {
            SimpleFunctionExpressionSyntax { Parameter: { } parameter } => [parameter],
            ParenthesizedFunctionExpressionSyntax { ParameterList: { } parameterList } => parameterList.Parameters,
            _ => []
        };
    }

    private bool TryGetAvailableMethodGroupReturnType(
        ExpressionSyntax expression,
        MethodSymbol delegateInvokeMethod,
        [NotNullWhen(true)] out TypeSymbol? returnType)
    {
        returnType = null;

        ImmutableArray<MethodSymbol> methods;
        if (expression is IdentifierNameSyntax identifier &&
            TryLookupAvailableFunctionDeclarations(
                identifier,
                identifier.Identifier.ValueText,
                allowSourceDeclarationBinding: false,
                out var availableMethods))
        {
            methods = availableMethods;
        }
        else if (expression is IdentifierNameSyntax sourceIdentifier &&
                 TryLookupAvailableFunctionDeclarations(
                     sourceIdentifier,
                     sourceIdentifier.Identifier.ValueText,
                     allowSourceDeclarationBinding: true,
                     out var declaredSourceMethods))
        {
            methods = declaredSourceMethods;
        }
        else if (TryResolveAvailableCallableExpression(expression, out var callableSymbol) &&
                 callableSymbol is MethodSymbol method)
        {
            methods = ImmutableArray.Create(method);
        }
        else
        {
            return false;
        }

        returnType = GetAvailableCallbackResult(ImmutableArray<Symbol>.CastUp(methods), delegateInvokeMethod.Parameters, null);
        return returnType is not null;
    }

    private bool TryGetAvailableFunctionExpressionReturnType(
        FunctionExpressionSyntax functionExpression,
        MethodSymbol delegateInvokeMethod,
        [NotNullWhen(true)] out TypeSymbol? returnType)
    {
        returnType = null;
        if (functionExpression.ExpressionBody?.Expression is not { } body)
            return false;

        var inputs = delegateInvokeMethod.Parameters;
        var index = 0;
        Dictionary<string, TypeSymbol>? parameterTypes = null;
        foreach (var parameter in GetFunctionExpressionParameters(functionExpression))
        {
            if (index >= inputs.Length)
                return false;

            var input = inputs[index++];
            var name = parameter.Identifier.ValueText;
            if (string.IsNullOrEmpty(name) || parameter.Identifier.Text == "_")
                continue;

            if (input.Type is not { TypeKind: not TypeKind.Error } type)
                return false;

            parameterTypes ??= new(StringComparer.Ordinal);
            parameterTypes[name] = type;
        }

        return index == inputs.Length &&
            TryGetAvailableExpressionType(body, parameterTypes, out returnType);
    }

    private bool TryGetAvailableExpressionType(
        ExpressionSyntax expression,
        IReadOnlyDictionary<string, TypeSymbol>? parameterTypes,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        if (expression is IdentifierNameSyntax identifier &&
            parameterTypes is not null && parameterTypes.TryGetValue(identifier.Identifier.ValueText, out var parameterType))
        {
            type = parameterType;
            return true;
        }

        if (expression is MemberAccessExpressionSyntax memberAccess &&
            TryGetAvailableExpressionType(memberAccess.Expression, parameterTypes, out var receiverType))
        {
            var memberName = memberAccess.Name.Identifier.ValueText;
            if (TryGetAvailableMemberValueType(receiverType, memberName, out type))
                return true;
        }

        if (expression is InvocationExpressionSyntax invocation &&
            TryGetAvailableInvocationExpressionType(invocation, parameterTypes, out type))
        {
            return true;
        }

        if (expression is InfixOperatorExpressionSyntax infixExpression &&
            TryGetAvailableExpressionType(infixExpression.Left, parameterTypes, out var leftType) &&
            TryGetAvailableExpressionType(infixExpression.Right, parameterTypes, out var rightType) &&
            BoundBinaryOperator.TryLookup(Compilation, infixExpression.OperatorToken.Kind, leftType, rightType, out var op) &&
            op.ResultType.TypeKind != TypeKind.Error)
        {
            type = op.ResultType;
            return true;
        }

        if (TryGetAvailableLiteralType(expression, out var literalType) &&
            literalType is not null &&
            literalType.TypeKind != TypeKind.Error)
        {
            type = literalType;
            return true;
        }

        if (expression is IdentifierNameSyntax enclosingParameterIdentifier &&
            TryGetEnclosingParameterTypeFromSyntax(enclosingParameterIdentifier, out var enclosingParameterType, allowCandidateLookup: false))
        {
            type = enclosingParameterType;
            return true;
        }

        if (expression is IdentifierNameSyntax localIdentifier &&
            TryResolveAvailableLocalReferenceFromSyntax(localIdentifier, out var localSymbol) &&
            localSymbol.Type is { TypeKind: not TypeKind.Error } localType)
        {
            type = localType;
            return true;
        }

        return false;
    }

    private bool TryGetAvailableMemberValueType(
        TypeSymbol receiverType,
        string memberName,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;
        if (receiverType.GetNonNullableType() is not NamedTypeSymbol namedReceiver)
            return false;

        var member = LookupAvailableMember(namedReceiver, memberName);
        type = GetTypeFromSymbol(member);
        if ((type is null || type.TypeKind == TypeKind.Error) &&
            TryEnsureSourceTypeValueMemberSignatureDeclared(namedReceiver, memberName, out _, out var valueMembers))
        {
            member = valueMembers.FirstOrDefault();
            type = GetTypeFromSymbol(member);
        }

        return type is not null && type.TypeKind != TypeKind.Error;
    }

    private bool TryGetAvailableInvocationExpressionType(
        InvocationExpressionSyntax invocation,
        IReadOnlyDictionary<string, TypeSymbol>? parameterTypes,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        if (invocation.Expression is not MemberAccessExpressionSyntax memberAccess ||
            !TryGetAvailableExpressionType(memberAccess.Expression, parameterTypes, out var receiverType))
        {
            return false;
        }

        var members = receiverType.GetNonNullableType().GetMembers(memberAccess.Name.Identifier.ValueText);
        if (members.IsDefaultOrEmpty)
            return false;

        var arguments = invocation.ArgumentList.Arguments;
        var inputs = arguments.Count == 0 ? Array.Empty<TypeSymbol>() : new TypeSymbol[arguments.Count];
        for (var i = 0; i < arguments.Count; i++)
        {
            if (!TryGetAvailableExpressionType(arguments[i].Expression, parameterTypes, out var input))
                return false;

            inputs[i] = input;
        }

        type = GetAvailableCallbackResult(members, default, inputs);
        return type is not null;
    }

    private TypeSymbol? GetAvailableCallbackResult(
        ImmutableArray<Symbol> candidates,
        ImmutableArray<ParameterSymbol> delegateInputs,
        TypeSymbol[]? arguments)
    {
        var count = arguments?.Length ?? delegateInputs.Length;
        var bestScore = -1;
        TypeSymbol? best = null;
        var ambiguous = false;
        foreach (var candidate in candidates)
        {
            if (candidate is not MethodSymbol method)
                continue;

            var parameters = method.Parameters;
            if (parameters.Length != count)
                continue;

            var score = 0;
            for (var i = 0; i < count; i++)
            {
                var input = arguments is null ? delegateInputs[i].Type : arguments[i];
                if (!TryScoreAvailableArgumentConversion(input, parameters[i].Type, ref score))
                {
                    score = -1;
                    break;
                }
            }

            if (score < 0 || score < bestScore ||
                method.ReturnType is not { TypeKind: not TypeKind.Error } result)
                continue;

            if (score > bestScore)
            {
                best = result;
                bestScore = score;
                ambiguous = false;
            }
            else if (!HaveEquivalentAvailableTypeShape(best, result))
            {
                ambiguous = true;
            }
        }

        return ambiguous ? null : best;
    }

    private static Symbol? LookupAvailableMember(TypeSymbol receiverType, string memberName)
    {
        if (string.IsNullOrEmpty(memberName))
            return null;

        for (var current = receiverType as NamedTypeSymbol; current is not null; current = current.BaseType)
        {
            var member = current
                .GetMembers(memberName)
                .FirstOrDefault(IsAvailableLookupMember);
            if (member is not null)
                return member;
        }

        return null;
    }

    private static ImmutableArray<Symbol> LookupAvailableMembers(TypeSymbol receiverType, string memberName)
    {
        if (string.IsNullOrEmpty(memberName))
            return ImmutableArray<Symbol>.Empty;

        for (var current = receiverType as NamedTypeSymbol; current is not null; current = current.BaseType)
        {
            var members = current
                .GetMembers(memberName)
                .Where(IsAvailableLookupMember)
                .ToImmutableArray();
            if (!members.IsDefaultOrEmpty)
                return members;
        }

        return ImmutableArray<Symbol>.Empty;
    }

    private static bool IsAvailableLookupMember(Symbol candidate)
        => candidate switch
        {
            FieldSymbol => true,
            PropertySymbol property => !property.IsIndexer && property.ExplicitInterfaceImplementations.IsDefaultOrEmpty,
            EventSymbol @event => @event.ExplicitInterfaceImplementations.IsDefaultOrEmpty,
            MethodSymbol
            {
                MethodKind: MethodKind.Ordinary or MethodKind.Function or MethodKind.ReducedExtension,
                ExplicitInterfaceImplementations.IsDefaultOrEmpty: true
            } => true,
            _ => false
        };
}
