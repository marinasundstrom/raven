using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static TypeSymbol[] CopyMutableTypeArguments(ImmutableArray<TypeSymbol> arguments)
    {
        // CastUp can retain a TypeParameterSymbol[] that cannot store a concrete type.
        var buffer = new TypeSymbol[arguments.Length];
        arguments.CopyTo(buffer);
        return buffer;
    }

    private MethodSymbol ConstructAvailableGenericInvocationCandidate(
        MethodSymbol method,
        InvocationExpressionSyntax invocation)
    {
        if (method.TypeParameters.IsDefaultOrEmpty)
            return method;

        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        var parameterOffset = IsAvailableExtensionReceiverInvocation(method, invocation) ? 1 : 0;
        TryInferAvailableInvocationArgumentSubstitutions(method, invocation, parameterOffset, substitutions);
        TryInferFunctionArgumentSubstitutions(method, invocation, parameterOffset, substitutions);

        var constructed = ApplyAvailableTypeArguments(method, substitutions);
        if (ReferenceEquals(constructed, method))
            return method;

        var arguments = invocation.ArgumentList.Arguments;
        var parameters = constructed.Parameters;
        for (var argumentIndex = 0; argumentIndex < arguments.Count; argumentIndex++)
        {
            var argument = arguments[argumentIndex];
            if (argument.Expression is FunctionExpressionSyntax)
                continue;
            var parameterIndex = argumentIndex + parameterOffset;
            var argumentType = TryGetNonContextualAvailableArgumentType(argument.Expression);
            if (argument.NameColon is not null || parameterIndex >= parameters.Length ||
                argumentType is null || argumentType.TypeKind == TypeKind.Error ||
                !Compilation.ClassifyConversion(argumentType, parameters[parameterIndex].Type).IsImplicit)
            {
                // Partial available-state inference must not become an authoritative
                // answer. Leave this candidate unresolved so the owning binder can
                // collect all bounds and perform ordinary overload resolution.
                return method;
            }
        }

        return constructed;
    }

    private void TryInferAvailableInvocationArgumentSubstitutions(
        MethodSymbol method,
        InvocationExpressionSyntax invocation,
        int parameterOffset,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        var arguments = invocation.ArgumentList.Arguments;
        if (arguments.Any(static argument => argument.NameColon is not null))
        {
            return;
        }

        var parameters = method.Parameters;
        for (var argumentIndex = 0; argumentIndex < arguments.Count; argumentIndex++)
        {
            var parameterIndex = argumentIndex + parameterOffset;
            if (parameterIndex >= parameters.Length)
                continue;

            var argumentExpression = arguments[argumentIndex].Expression;
            if (argumentExpression is FunctionExpressionSyntax)
                continue;

            var argumentType = TryGetNonContextualAvailableArgumentType(argumentExpression);
            if (argumentType is null || argumentType.TypeKind == TypeKind.Error)
                continue;

            var parameterType = SubstituteTypeParameters(parameters[parameterIndex].Type, substitutions);
            _ = TryUnifyExtensionReceiver(parameterType, argumentType, substitutions);
        }
    }

    private bool IsAvailableExtensionReceiverCandidate(MethodSymbol method, TypeSymbol receiverType)
    {
        if (receiverType.TypeKind == TypeKind.Error)
            return false;

        if (!TryGetFastParameterType(method, 0, out var parameterType) ||
            parameterType is null ||
            parameterType.TypeKind == TypeKind.Error)
        {
            return false;
        }

        return SymbolEqualityComparer.Default.Equals(parameterType, receiverType) ||
               Compilation.ClassifyConversion(receiverType, parameterType, includeUserDefined: false).Exists;
    }

    private MethodSymbol ConstructAvailableExtensionCandidate(
        MethodSymbol method,
        TypeSymbol receiverType,
        InvocationExpressionSyntax? invocation = null)
    {
        if (receiverType.TypeKind == TypeKind.Error ||
            !TryGetFastParameterCount(method, out var parameterCount) ||
            parameterCount == 0 ||
            method.TypeParameters.IsDefaultOrEmpty)
        {
            return method;
        }

        if (!TryGetFastParameterType(method, 0, out var receiverParameterType))
            return method;

        if (receiverParameterType is null ||
            receiverParameterType.TypeKind == TypeKind.Error ||
            !TryInferExtensionReceiverSubstitutions(receiverParameterType, receiverType, out var substitutions))
        {
            return method;
        }

        if (invocation is not null)
        {
            TryInferAvailableInvocationArgumentSubstitutions(method, invocation, 1, substitutions);
            TryInferFunctionArgumentSubstitutions(method, invocation, 1, substitutions);
        }

        return ApplyAvailableTypeArguments(method, substitutions);
    }

    private static MethodSymbol ApplyAvailableTypeArguments(
        MethodSymbol method,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (substitutions.Count == 0)
            return method;

        var parameters = method.TypeParameters;
        var existing = method.TypeArguments;
        if (existing.Length != parameters.Length)
            existing = ImmutableArray<TypeSymbol>.CastUp(parameters);

        TypeSymbol[]? updated = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (!TryGetInferredTypeArgument(parameters[i], substitutions, out var inferred) ||
                inferred.TypeKind == TypeKind.Error ||
                SymbolEqualityComparer.Default.Equals(existing[i], inferred))
                continue;

            updated ??= CopyMutableTypeArguments(existing);
            updated[i] = inferred;
        }

        return updated is null ? method : method.Construct(updated);
    }

    private static bool TryGetInferredTypeArgument(
        TypeParameterSymbol typeParameter,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? inferred)
    {
        if (substitutions.TryGetValue(typeParameter, out inferred))
            return true;

        return TypeSubstitution.TryGetEquivalentTypeParameterSubstitution(typeParameter, substitutions, out inferred);
    }

    private void TryInferFunctionArgumentSubstitutions(
        MethodSymbol method,
        InvocationExpressionSyntax invocation,
        int parameterOffset,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (!TryGetFastParameterCount(method, out var parameterCount))
            return;

        var arguments = invocation.ArgumentList.Arguments;
        for (var argumentIndex = 0; argumentIndex < arguments.Count; argumentIndex++)
        {
            var parameterIndex = argumentIndex + parameterOffset;
            if (parameterIndex < 0 ||
                parameterIndex >= parameterCount ||
                !TryGetFastParameterType(method, parameterIndex, out var rawParameterType) ||
                rawParameterType is null)
            {
                continue;
            }

            var argument = arguments[argumentIndex];
            var parameterType = SubstituteTypeParameters(rawParameterType, substitutions);
            if (!TryUnwrapCallableDelegateType(parameterType, out var delegateType) ||
                delegateType.GetDelegateInvokeMethod() is not { } invokeMethod)
            {
                continue;
            }

            if (argument.Expression is not FunctionExpressionSyntax functionExpression)
            {
                if (TryGetAvailableMethodGroupReturnType(argument.Expression, invokeMethod, out var methodGroupReturnType) &&
                    methodGroupReturnType is not null &&
                    methodGroupReturnType.TypeKind != TypeKind.Error)
                {
                    _ = TryUnifyExtensionReceiver(invokeMethod.ReturnType, methodGroupReturnType, substitutions);
                }

                continue;
            }

            if (!TryGetAvailableFunctionExpressionReturnType(
                    functionExpression,
                    invokeMethod,
                    out var returnType) ||
                returnType is null ||
                returnType.TypeKind == TypeKind.Error)
            {
                continue;
            }

            _ = TryUnifyExtensionReceiver(invokeMethod.ReturnType, returnType, substitutions);
        }
    }

    private static bool TryInferExtensionReceiverSubstitutions(
        TypeSymbol parameterType,
        TypeSymbol receiverType,
        out Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        return TryUnifyExtensionReceiver(parameterType, receiverType, substitutions);
    }

    private static bool TryUnifyExtensionReceiver(
        TypeSymbol parameterType,
        TypeSymbol receiverType,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (parameterType is TypeParameterSymbol parameter)
        {
            substitutions[parameter] = receiverType;
            return true;
        }

        if (parameterType is ArrayTypeSymbol parameterArray &&
            receiverType is ArrayTypeSymbol receiverArray)
        {
            return TryUnifyExtensionReceiver(parameterArray.ElementType, receiverArray.ElementType, substitutions);
        }

        if (OverloadInferenceTypes.TryGetTupleInferenceElementTypes(parameterType, out var parameterElements) &&
            OverloadInferenceTypes.TryGetTupleInferenceElementTypes(receiverType, out var receiverElements))
        {
            if (parameterElements.Length != receiverElements.Length)
                return false;

            for (var i = 0; i < parameterElements.Length; i++)
            {
                if (!TryUnifyExtensionReceiver(parameterElements[i], receiverElements[i], substitutions))
                    return false;
            }

            return true;
        }

        if (parameterType is not NamedTypeSymbol parameterNamed ||
            receiverType is not NamedTypeSymbol receiverNamed)
        {
            return SymbolEqualityComparer.Default.Equals(parameterType, receiverType);
        }

        if (TryUnifyNamedTypes(parameterNamed, receiverNamed, substitutions))
            return true;

        foreach (var receiverInterface in receiverNamed.AllInterfaces)
        {
            if (TryUnifyNamedTypes(parameterNamed, receiverInterface, substitutions))
                return true;
        }

        for (var baseType = receiverNamed.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            if (TryUnifyNamedTypes(parameterNamed, baseType, substitutions))
                return true;
        }

        return false;
    }

    private static bool TryUnifyNamedTypes(
        NamedTypeSymbol parameterType,
        NamedTypeSymbol receiverType,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        var parameterDefinition = TypeSubstitution.GetDefinitionForSubstitution(parameterType);
        var receiverDefinition = TypeSubstitution.GetDefinitionForSubstitution(receiverType);

        if (!SymbolEqualityComparer.Default.Equals(parameterDefinition, receiverDefinition))
            return false;

        var parameterArguments = TypeSubstitution.GetShallowTypeArguments(parameterType);
        var receiverArguments = TypeSubstitution.GetShallowTypeArguments(receiverType);

        if (parameterArguments.IsDefault)
            parameterArguments = ImmutableArray<TypeSymbol>.Empty;

        if (receiverArguments.IsDefault)
            receiverArguments = ImmutableArray<TypeSymbol>.Empty;

        if (parameterArguments.Length != receiverArguments.Length)
            return false;

        for (var i = 0; i < parameterArguments.Length; i++)
        {
            if (!TryUnifyExtensionReceiver(parameterArguments[i], receiverArguments[i], substitutions))
                return false;
        }

        return true;
    }
}
