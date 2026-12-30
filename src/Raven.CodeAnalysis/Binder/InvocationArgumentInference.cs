using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class InvocationArgumentInference
{
    // Infer inputs before target-typing callbacks. Each overload owns its own type parameters.
    internal static Dictionary<TypeParameterSymbol, TypeSymbol> Infer(
        Binder binder,
        ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        BoundExpression? receiver,
        TypeSymbol? pipeReceiverType,
        ImmutableArray<TypeSymbol> explicitTypeArguments)
    {
        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);

        if (methods.IsDefaultOrEmpty)
            return substitutions;

        if (!explicitTypeArguments.IsDefaultOrEmpty)
        {
            foreach (var candidateMethod in methods)
            {
                if (candidateMethod.TypeParameters.IsDefaultOrEmpty)
                    continue;

                var arity = candidateMethod.TypeParameters.Length;
                if (explicitTypeArguments.Length > arity)
                    continue;

                var offset = AssociatedTypeBinding.ExplicitArgumentOffset(candidateMethod, explicitTypeArguments.Length);
                for (int i = 0; i < explicitTypeArguments.Length; i++)
                {
                    var explicitType = explicitTypeArguments[i];
                    if (explicitType.TypeKind != TypeKind.Error)
                        substitutions[candidateMethod.TypeParameters[offset + i]] = explicitType;
                }
            }
        }

        if (methods.Length > 1 && !arguments.Any(argument => argument?.Expression is FunctionExpressionSyntax))
        {
            return substitutions;
        }

        Dictionary<int, BoundExpression>? cache = null;
        foreach (var method in methods)
        {
            if (method.TypeParameters.IsDefaultOrEmpty)
                continue;

            // Seed from the implicit first argument (pipe source or extension receiver).
            if (pipeReceiverType is not null && !method.Parameters.IsDefaultOrEmpty)
            {
                ExtensionReceiverInference.Exact.TryUnify(method.Parameters[0].Type, pipeReceiverType, substitutions);
            }
            else if (method.IsExtensionMethod && receiver is not null && !method.Parameters.IsDefaultOrEmpty)
            {
                var extensionReceiverType = method.GetExtensionReceiverType() ?? method.Parameters[0].Type;
                if (extensionReceiverType is not null &&
                    extensionReceiverType.TypeKind != TypeKind.Error &&
                    receiver.Type is not null &&
                    receiver.Type.TypeKind != TypeKind.Error)
                {
                    ExtensionReceiverInference.Exact.TryUnify(extensionReceiverType, receiver.Type, substitutions);
                }
            }

            var offset = (method.IsExtensionMethod && receiver is not null) || pipeReceiverType is not null ? 1 : 0;
            for (int i = 0; i < arguments.Count; i++)
            {
                var arg = arguments[i];
                // Parser recovery can leave a missing argument. The ordinary
                // argument binder reports it; pre-inference has no type to use.
                if (arg is null || arg.Expression is null)
                    continue;

                // Lambdas consume inferred types; output declarations and discards
                // have no input type and must not be bound as reads here.
                if (arg.Expression is FunctionExpressionSyntax ||
                    (arg.RefKindKeyword.Kind == SyntaxKind.OutKeyword &&
                     (arg.Expression is DiscardExpressionSyntax || arg.BindingKeyword.Kind != SyntaxKind.None)))
                    continue;

                var parameter = Parameter(method.Parameters, arg, i + offset);
                if (parameter is null || !ContainsAnyTypeParameter(parameter.Type, method.TypeParameters))
                    continue;

                if (cache is null || !cache.TryGetValue(i, out var naturalBound))
                {
                    naturalBound = binder.BindExpression(arg.Expression);
                    if (methods.Length > 1)
                        (cache ??= new()).Add(i, naturalBound);
                }
                if (naturalBound.Type is not { } argumentType || argumentType.TypeKind == TypeKind.Error)
                    continue;

                var parameterType = parameter.RefKind.IsByRef ? parameter.GetByRefElementType() : parameter.Type;
                if (parameter.IsVarParams && naturalBound is BoundCollectionExpression &&
                    ParamsArgumentBinding.ElementType(parameterType) is { } parameterElementType &&
                    ParamsArgumentBinding.ElementType(argumentType) is { } argumentElementType)
                {
                    // A collection expression's natural collection is provisional.
                    // Infer its elements so the actual argument can bind against
                    // the closed collector type (for example int[] instead of T[]).
                    ExtensionReceiverInference.Exact.TryUnify(parameterElementType, argumentElementType, substitutions);
                }
                else
                {
                    ExtensionReceiverInference.Exact.TryUnify(parameterType, argumentType, substitutions);
                }
            }
        }

        return substitutions;
    }

    private static ParameterSymbol? Parameter(ImmutableArray<ParameterSymbol> parameters, ArgumentSyntax argument, int index)
    {
        if (argument.NameColon is not { } named)
            return index < parameters.Length ? parameters[index] : null;

        var name = named.Name.Identifier.ValueText;
        foreach (var parameter in parameters)
        {
            if (string.Equals(parameter.Name, name, StringComparison.OrdinalIgnoreCase))
                return parameter;
        }
        return null;
    }

    internal static bool ContainsAnyTypeParameter(TypeSymbol type, ImmutableArray<TypeParameterSymbol> typeParameters)
    {
        if (typeParameters.IsDefaultOrEmpty)
            return false;

        switch (type)
        {
            case TypeParameterSymbol parameter:
                return typeParameters.Contains(parameter, SymbolEqualityComparer.Default);
            case NamedTypeSymbol named:
                foreach (var argument in named.TypeArguments)
                {
                    if (ContainsAnyTypeParameter(argument, typeParameters))
                        return true;
                }
                return false;
            case ArrayTypeSymbol array:
                return ContainsAnyTypeParameter(array.ElementType, typeParameters);
            case RefTypeSymbol reference:
                return ContainsAnyTypeParameter(reference.ElementType, typeParameters);
            case AddressTypeSymbol address:
                return ContainsAnyTypeParameter(address.ReferencedType, typeParameters);
            case NullableTypeSymbol nullable:
                return ContainsAnyTypeParameter(nullable.UnderlyingType, typeParameters);
            default:
                return false;
        }
    }
}
