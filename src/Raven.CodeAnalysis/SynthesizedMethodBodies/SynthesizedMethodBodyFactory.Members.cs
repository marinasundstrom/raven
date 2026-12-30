using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static MethodSymbol ResolveInstanceMethod(NamedTypeSymbol type, string name, IReadOnlyList<TypeSymbol> parameterTypes)
        => ResolveMethod(type, name, parameterTypes, isStatic: false);

    private static MethodSymbol ResolveMethod(NamedTypeSymbol type, string name, IReadOnlyList<TypeSymbol> parameterTypes, bool isStatic)
    {
        var members = type.GetMembers(name);
        foreach (var member in members)
        {
            if (member is not MethodSymbol method || method.IsStatic != isStatic || method.IsGenericMethod)
                continue;

            var parameters = method.Parameters;
            if (parameters.Length != parameterTypes.Count)
                continue;

            var index = 0;
            while (index < parameters.Length && parameters[index].RefKind == RefKind.None &&
                   ParameterTypesMatch(parameters[index].Type, parameterTypes[index]))
                index++;

            if (index == parameters.Length)
                return method;
        }

        var expectedParameters = string.Join(", ", parameterTypes.Select(static parameter => parameter.ToDisplayString(SymbolDisplayFormat.RavenSymbolKeyFormat)));
        var candidates = string.Join(", ", members.OfType<MethodSymbol>().Select(static method => method.ToDisplayString(SymbolDisplayFormat.RavenSymbolKeyFormat)));
        throw new InvalidOperationException(
            $"Failed to resolve method '{type.ToDisplayString(SymbolDisplayFormat.RavenSymbolKeyFormat)}.{name}({expectedParameters})'. Candidates: {candidates}");
    }

    private static bool ParameterTypesMatch(TypeSymbol left, TypeSymbol right)
    {
        if (ReferenceEquals(left, right))
            return true;

        if (left.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            left = left.GetNonNullableType();
        if (right.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            right = right.GetNonNullableType();

        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left.SpecialType != SpecialType.None && left.SpecialType == right.SpecialType)
            return true;

        if (left is ArrayTypeSymbol leftArray && right is ArrayTypeSymbol rightArray)
            return leftArray.Rank == rightArray.Rank && ParameterTypesMatch(leftArray.ElementType, rightArray.ElementType);

        return string.Equals(
            left.ToDisplayString(SymbolDisplayFormat.RavenSymbolKeyFormat),
            right.ToDisplayString(SymbolDisplayFormat.RavenSymbolKeyFormat),
            StringComparison.Ordinal);
    }

    internal static MethodSymbol ResolvePropertyGetter(NamedTypeSymbol type, string propertyName, bool isStatic = false)
        => TryResolvePropertyGetter(type, propertyName, isStatic)
            ?? throw new InvalidOperationException($"Failed to resolve property getter '{type.ToDisplayString()}.{propertyName}'.");

    internal static MethodSymbol? TryResolvePropertyGetter(NamedTypeSymbol type, string propertyName, bool isStatic = false)
    {
        for (NamedTypeSymbol? current = type; current is not null; current = current.BaseType)
        {
            foreach (var member in current.GetMembers(propertyName))
            {
                if (member is PropertySymbol { GetMethod: { } getter } &&
                    getter.IsStatic == isStatic && getter.Parameters.IsEmpty)
                    return getter;
            }
        }

        return null;
    }

    private static BoundExpression CreateSelfPropertyGetterAccess(MethodSymbol method, PropertySymbol property)
        => CreatePropertyGetterAccess(new BoundSelfExpression(method.ContainingType!), property);

    internal static BoundExpression CreatePropertyGetterAccess(BoundExpression receiver, PropertySymbol property)
    {
        var source = property as SourcePropertySymbol ?? property.UnderlyingSymbol as SourcePropertySymbol;
        if (source is { EmitAsFieldOnly: true, BackingField: { } field })
            return new BoundFieldAccess(receiver, field);

        var getter = property.GetMethod
            ?? throw new InvalidOperationException($"Property '{property.Name}' does not have a getter.");

        return new BoundInvocationExpression(getter, Array.Empty<BoundExpression>(), receiver,
            requiresReceiverAddress: property.ContainingType?.IsValueType == true);
    }
}
