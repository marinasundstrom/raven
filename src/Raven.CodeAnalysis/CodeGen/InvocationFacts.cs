using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class InvocationFacts
{
    internal static MethodSymbol Target(BoundInvocationExpression invocation)
    {
        var original = invocation.Method;
        if (original.ContainingType is not NamedTypeSymbol owner ||
            SpecializedReceiver(invocation, owner) is not { } receiver ||
            SymbolEqualityComparer.Default.Equals(receiver, owner))
            return original;

        var definition = original.OriginalDefinition ?? original;
        foreach (var member in receiver.GetMembers(original.Name))
        {
            if (member is not MethodSymbol candidate ||
                !SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition ?? candidate, definition) ||
                candidate.IsExtensionMethod != original.IsExtensionMethod ||
                candidate.Parameters.Length != original.Parameters.Length)
                continue;

            var aligned = Align(candidate, original);
            return SymbolEqualityComparer.Default.Equals(aligned, original) ? original : aligned;
        }

        return original;
    }

    private static NamedTypeSymbol? SpecializedReceiver(BoundInvocationExpression invocation, NamedTypeSymbol owner)
    {
        if (invocation.Method.IsStatic)
        {
            if (invocation.Receiver is not BoundTypeExpression { Type: NamedTypeSymbol qualifier })
                return null;

            return SymbolEqualityComparer.Default.Equals(qualifier.OriginalDefinition as NamedTypeSymbol ?? qualifier,
                owner.OriginalDefinition as NamedTypeSymbol ?? owner) ? qualifier : null;
        }

        if (!IsAsyncTaskBuilderType(owner))
            return null;

        var receiver = invocation.Receiver;
        var type = receiver?.Type as NamedTypeSymbol;
        if (type is null && receiver is BoundMemberAccessExpression { Member: FieldSymbol field })
            type = field.Type as NamedTypeSymbol;

        return type is not null && IsAsyncTaskBuilderType(type) ? type : null;
    }

    private static MethodSymbol Align(MethodSymbol candidate, MethodSymbol original)
    {
        if (!original.IsGenericMethod || !candidate.IsGenericMethod)
            return candidate;

        var arguments = original.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return candidate;

        var current = candidate.TypeArguments;
        if (current.Length == arguments.Length)
        {
            for (var i = 0; i < arguments.Length; i++)
            {
                if (!SymbolEqualityComparer.Default.Equals(current[i], arguments[i]))
                    return candidate.Construct(arguments.ToArray());
            }

            return candidate;
        }

        return candidate.Construct(arguments.ToArray());
    }

    private static bool IsAsyncTaskBuilderType(NamedTypeSymbol type)
    {
        var definition = type.ConstructedFrom as NamedTypeSymbol ?? type;

        if (definition.SpecialType is SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder
            or SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T)
        {
            return true;
        }

        return definition.MetadataName is "AsyncValueTaskMethodBuilder" or "AsyncValueTaskMethodBuilder`1" &&
            definition.ContainingNamespace?.ToDisplayString() == "System.Runtime.CompilerServices";
    }

    internal static IReadOnlyList<BoundExpression> Arguments(BoundInvocationExpression invocation)
    {
        var arguments = invocation.Arguments;
        return arguments as IReadOnlyList<BoundExpression> ?? arguments.ToArray();
    }

    internal static bool RequiresConstrainedCall(MethodSymbol target, TypeSymbol? receiver)
        => !target.IsStatic &&
           (receiver is TypeParameterSymbol parameter &&
                (parameter.ConstraintKind & TypeParameterConstraintKind.ReferenceType) == 0 ||
            receiver?.IsValueType == true && target.ContainingType?.TypeKind == TypeKind.Interface);

    internal static bool CanUseReceiverAddress(TypeSymbol receiver, TypeSymbol? declaringType)
    {
        if (declaringType is null or { SpecialType: SpecialType.System_Object } or { TypeKind: TypeKind.Interface })
            return false;

        if (SymbolEqualityComparer.Default.Equals(receiver, declaringType))
            return true;

        if (receiver is NullableTypeSymbol { AbiProjection: NullableAbiProjection.NullableValueType } nullable &&
            declaringType is NamedTypeSymbol { SpecialType: SpecialType.System_Nullable_T, TypeArguments.Length: 1 } runtime)
            return SymbolEqualityComparer.Default.Equals(nullable.UnderlyingType, runtime.TypeArguments[0]);

        return receiver is NamedTypeSymbol source && declaringType is NamedTypeSymbol destination &&
            SymbolEqualityComparer.Default.Equals(source.OriginalDefinition, destination.OriginalDefinition);
    }

    internal static TypeSymbol? ParamsElement(TypeSymbol paramsType)
    {
        var type = paramsType.GetNonNullableType();
        if (type is ArrayTypeSymbol { IsSZArray: true } array)
            return array.ElementType;

        if (type is not NamedTypeSymbol named)
            return null;

        if (EnumerableElement(named) is { } element)
            return element;

        foreach (var iface in named.AllInterfaces)
        {
            if (EnumerableElement(iface) is { } item)
                return item;
        }

        return null;
    }

    private static TypeSymbol? EnumerableElement(NamedTypeSymbol type)
        => type.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T && type.TypeArguments.Length == 1
            ? type.TypeArguments[0] : null;

    // A unit getter returns the property value. A generic return remains a value-bearing CLI signature when instantiated
    // with unit. Imported signatures can expose the configured representation
    // rather than the source Unit symbol (including an inhabited System.Void).
    // Only an actual no-result call needs a synthesized unit value.
    internal static bool ReturnsStoredUnit(Compilation compilation, BoundInvocationExpression invocation)
        => UnitReturn.IsGetter(invocation.Method) || (invocation.Type.SpecialType == SpecialType.System_Unit
                || compilation.Options.RuntimeUnitContract is not null
                    && SymbolEqualityComparer.Default.Equals(invocation.Type, compilation.UnitTypeSymbol))
            && (invocation.Method.OriginalDefinition ?? invocation.Method).ReturnType is TypeParameterSymbol;
}
