using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly record struct InterfaceForwarder(MethodSymbol Contract, MethodSymbol Target);

internal static class OverrideEmission
{
    internal static void Complete(TypeGenerator host, TypeBuilder builder, NamedTypeSymbol type,
        InterfaceDispatchPlan? dispatch, List<InterfaceForwarder>? forwarders)
    {
        if (dispatch is not null)
        {
            foreach (var slot in dispatch.Slots)
            {
                if (slot.Implementation is { } implementation &&
                    host.GetMethodGenerator(implementation)?.MethodBase is MethodBuilder method &&
                    InterfaceMethod(host, slot.Contract) is { } declaration)
                    builder.DefineMethodOverride(method, declaration);
            }
        }

        if (forwarders is not null)
        {
            for (var i = 0; i < forwarders.Count; i++)
            {
                var (contract, target) = forwarders[i];
                if (InterfaceMethod(host, contract) is not { } declaration)
                    continue;

                var bridge = DefineBridge(host, $"<>__interfaceForward{i}",
                    MethodAttributes.Virtual | MethodAttributes.Final | MethodAttributes.NewSlot,
                    contract, host.CodeGen.GetMethodInfoOrMetadataProxy(target));
                builder.DefineMethodOverride(bridge, declaration);
            }
        }

        if (type is SourceUnionSymbol union)
            ImplementUnion(host, builder, union);

        ImplementVirtual(host, builder, type);
    }

    private static void ImplementUnion(TypeGenerator host, TypeBuilder builder, SourceUnionSymbol union)
    {
        foreach (var member in union.GetMembers("Value"))
        {
            if (member is not PropertySymbol { GetMethod: { } getter })
                continue;

            if (host.GetMethodGenerator(getter)?.MethodBase is MethodBuilder method &&
                host.CodeGen.GetUnionInterfaceType().GetMethod("get_Value", Type.EmptyTypes) is { } declaration)
                builder.DefineMethodOverride(method, declaration);
            return;
        }
    }

    private static void ImplementVirtual(TypeGenerator host, TypeBuilder builder, NamedTypeSymbol type)
    {
        CustomAttributeBuilder? preserve = null;
        foreach (var member in type.GetMembers())
        {
            if (member is not SourceMethodSymbol { OverriddenMethod: { } overridden } source ||
                host.GetMethodGenerator(source)?.MethodBase is not MethodBuilder method)
                continue;

            var covariant = host.Compilation.IsCovariantMethodReturn(overridden.ReturnType, source.ReturnType);
            if (!covariant && overridden.ContainingType?.TypeKind != TypeKind.Interface)
                continue;

            if (BaseMethod(host.CodeGen, overridden) is not { } declaration)
                continue;

            builder.DefineMethodOverride(method, declaration);
            if (covariant)
            {
                preserve ??= PreserveOverrides(host);
                method.SetCustomAttribute(preserve);
            }
        }
    }

    private static CustomAttributeBuilder PreserveOverrides(TypeGenerator host)
    {
        var attribute = host.Compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.PreserveBaseOverridesAttribute");
        var constructor = attribute!.Constructors.Single(method => !method.IsStatic && method.Parameters.IsEmpty);
        return new CustomAttributeBuilder(host.CodeGen.RuntimeSymbolResolver.GetConstructorInfo(constructor), []);
    }

    private static MethodInfo? BaseMethod(CodeGenerator codeGen, MethodSymbol method) => method switch
    {
        SourceMethodSymbol source => codeGen.GetMemberBuilder(source) as MethodInfo,
        PEMethodSymbol imported => codeGen.RuntimeSymbolResolver.GetMethodInfo(imported),
        SubstitutedMethodSymbol substituted => SubstitutedMemberCodeGenResolver.GetMethodInfo(substituted, codeGen),
        _ => null
    };

    private static MethodInfo? InterfaceMethod(TypeGenerator host, MethodSymbol method)
    {
        var codeGen = host.CodeGen;
        if (codeGen.UsesTargetMetadata && method.OriginalDefinition is PEMethodSymbol)
            return codeGen.GetMethodInfoOrMetadataProxy(method);

        var definition = method is SubstitutedMethodSymbol substituted ? substituted.OriginalDefinition ?? method : method;
        MethodInfo? declaration;
        if ((definition as SourceSymbol ?? definition.UnderlyingSymbol as SourceSymbol) is { } source)
        {
            if (!codeGen.TryGetMemberBuilder(source, out var existing) && definition.ContainingType is { } owner)
            {
                var generator = codeGen.GetOrCreateTypeGenerator(owner);
                if (generator.TypeBuilder is null)
                    generator.DefineTypeBuilder();
                generator.DefineMemberBuilders();
                codeGen.TryGetMemberBuilder(source, out existing);
            }
            declaration = existing as MethodInfo;
        }
        else
        {
            declaration = codeGen.RuntimeSymbolResolver.GetMethodInfo(definition);
        }

        // Preserve the selected overload. Name and parameter types alone omit generic arity.
        if (declaration is null || ReferenceEquals(definition, method) || method.ContainingType is not { } containing)
            return declaration;

        return RuntimeMemberMapping.TryMapMethod(host.ResolveClrType(containing), declaration);
    }

    internal static MethodBuilder DefineBridge(TypeGenerator host, string name, MethodAttributes attributes,
        MethodSymbol method, MethodInfo target)
    {
        var bridge = host.TypeBuilder!.DefineMethod(name,
            MethodAttributes.Private | MethodAttributes.HideBySig | attributes, CallingConventions.Standard);
        var typeParameters = method.TypeParameters;
        if (!typeParameters.IsDefaultOrEmpty)
        {
            // The outer bridge cannot use the nested state machine's generic parameters.
            var names = new string[typeParameters.Length];
            for (var i = 0; i < names.Length; i++)
                names[i] = typeParameters[i].Name;
            var builders = bridge.DefineGenericParameters(names);
            target = target.MakeGenericMethod(builders);
            host.CodeGen.RegisterGenericParameters(typeParameters, builders);
        }

        var parameters = method.Parameters;
        try
        {
            bridge.SetReturnType(host.GetMethodReturnClrType(method.ReturnType));
            var types = new Type[parameters.Length];
            for (var i = 0; i < types.Length; i++)
                types[i] = host.GetParameterClrType(parameters[i]);
            bridge.SetParameters(types);
        }
        finally
        {
            if (!typeParameters.IsDefaultOrEmpty)
                host.CodeGen.UnregisterGenericParameters(typeParameters);
        }

        if (host.CodeGen.CreateCompilerGeneratedAttributeBuilder() is { } generated)
            bridge.SetCustomAttribute(generated);

        var il = bridge.GetILGenerator();
        il.Emit(OpCodes.Ldarg_0);
        for (var i = 0; i < parameters.Length; i++)
            il.Emit(OpCodes.Ldarg, i + 1);
        il.Emit(OpCodes.Call, target);
        il.Emit(OpCodes.Ret);
        return bridge;
    }
}
