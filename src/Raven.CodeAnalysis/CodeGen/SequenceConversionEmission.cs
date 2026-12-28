using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class SequenceConversionEmission
{
    internal static TypeSymbol InputType(BoundPattern pattern, TypeSymbol fallback)
    {
        if (pattern is BoundDeclarationPattern { Designator: BoundSingleVariableDesignator single } &&
            PatternAssignmentEmission.ValueTypeOf(single.Local.Type) is { TypeKind: not TypeKind.Error } local)
            return local;

        return PatternAssignmentEmission.ValueTypeOf(pattern.Type) is { TypeKind: not TypeKind.Error } type
            ? type : fallback;
    }

    internal static IILocal Materialize(ExpressionGenerator host, IILocal array, TypeSymbol arrayType, TypeSymbol targetType)
    {
        var source = PatternAssignmentEmission.ValueTypeOf(arrayType) ?? arrayType;
        var target = PatternAssignmentEmission.ValueTypeOf(targetType) ?? targetType;
        if (SymbolEqualityComparer.Default.Equals(source, target))
            return array;

        host.ILGenerator.Emit(OpCodes.Ldloc, array);
        if (!TryConvert(host, source, target))
        {
            host.ILGenerator.Emit(OpCodes.Pop);
            return array;
        }

        var result = host.ILGenerator.DeclareLocal(host.ResolveClrType(targetType));
        host.ILGenerator.Emit(OpCodes.Stloc, result);
        return result;
    }

    internal static TypeSymbol? Load(ExpressionGenerator host, IILocal value, TypeSymbol? sourceType, TypeSymbol? targetType)
    {
        host.ILGenerator.Emit(OpCodes.Ldloc, value);
        var source = PatternAssignmentEmission.ValueTypeOf(sourceType);
        var target = PatternAssignmentEmission.ValueTypeOf(targetType);
        if (source is not null && target is not null &&
            !SymbolEqualityComparer.Default.Equals(source, target) && TryConvert(host, source, target))
            return target;

        return source ?? target;
    }

    private static bool TryConvert(ExpressionGenerator host, TypeSymbol source, TypeSymbol target)
    {
        if (source is ArrayTypeSymbol array && target is NamedTypeSymbol named &&
            named.TypeArguments.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(array.ElementType, named.TypeArguments[0]) &&
            TryMaterialize(host, named, named.TypeArguments[0]))
            return true;

        var conversion = host.Compilation.ClassifyConversion(source, target);
        if (!conversion.Exists)
            return false;

        host.EmitConversion(source, target, conversion);
        return true;
    }

    private static bool TryMaterialize(ExpressionGenerator host, NamedTypeSymbol target, TypeSymbol element)
    {
        var name = target.OriginalDefinition.ToFullyQualifiedMetadataName();
        if (name == "System.Collections.Generic.List`1")
        {
            foreach (var constructor in target.Constructors)
            {
                if (!constructor.IsStatic && TakesEnumerable(constructor, element))
                {
                    host.ILGenerator.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
                    return true;
                }
            }

            return false;
        }

        var helper = name switch
        {
            "System.Collections.Immutable.ImmutableList`1" => "System.Collections.Immutable.ImmutableList",
            "System.Collections.Immutable.ImmutableArray`1" => "System.Collections.Immutable.ImmutableArray",
            _ => null
        };
        if (helper is null || FindCreateRange(host.Compilation, helper) is not { } factory)
            return false;

        host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(factory.Construct(element)));
        return true;
    }

    internal static MethodSymbol? FindCreateRange(Compilation compilation, string helper)
    {
        if (compilation.GetTypeByMetadataName(helper) is not NamedTypeSymbol type)
            return null;

        foreach (var member in type.GetMembers("CreateRange"))
        {
            if (member is MethodSymbol { IsStatic: true, TypeParameters.Length: 1 } method &&
                TakesEnumerable(method, method.TypeParameters[0]))
                return method;
        }

        return null;
    }

    private static bool TakesEnumerable(MethodSymbol method, TypeSymbol element)
        => method.Parameters.Length == 1 &&
            method.Parameters[0].Type is NamedTypeSymbol parameter &&
            parameter.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T &&
            parameter.TypeArguments.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(parameter.TypeArguments[0], element);
}
