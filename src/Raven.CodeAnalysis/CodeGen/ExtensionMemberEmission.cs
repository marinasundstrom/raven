using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class ExtensionMemberEmission(TypeGenerator host, TypeBuilder group,
    GenericTypeParameterBuilder[]? groupBuilders, CustomAttributeBuilder marker)
{
    private static readonly ConstructorInfo NotImplemented = typeof(NotImplementedException).GetConstructor(Type.EmptyTypes)!;

    internal void Define()
    {
        var parameters = host.GetExtensionTypeParameters();
        var register = !parameters.IsDefaultOrEmpty && groupBuilders is not null;
        if (register)
            host.CodeGen.RegisterGenericParameters(parameters, groupBuilders!);

        try
        {
            var emitted = new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);
            foreach (var member in host.TypeSymbol.GetMembers())
            {
                if (member.ContainingType is { } owner && !SymbolEqualityComparer.Default.Equals(owner, host.TypeSymbol))
                    continue;

                switch (member)
                {
                    case MethodSymbol { IsExtensionMethod: true } method when method.MethodKind is not
                        (MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly or MethodKind.EventAdd or MethodKind.EventRemove):
                        DefineOnce(method, emitted);
                        break;
                    case PropertySymbol { IsExtensionProperty: true } property:
                        DefineOnce(property.GetMethod, emitted);
                        DefineOnce(property.SetMethod, emitted);
                        break;
                }
            }
        }
        finally
        {
            if (register)
                host.CodeGen.UnregisterGenericParameters(parameters);
        }
    }

    private void DefineOnce(MethodSymbol? method, HashSet<MethodSymbol> emitted)
    {
        if (method is null || method.MethodKind is MethodKind.Constructor or MethodKind.LambdaMethod || !emitted.Add(method))
            return;

        var name = MethodName(method);
        if (string.IsNullOrWhiteSpace(name))
            return;

        var attributes = MethodAttributes.Public | MethodAttributes.HideBySig;
        if (method.IsStatic && !method.IsExtensionMethod)
            attributes |= MethodAttributes.Static;
        if (method.MethodKind is MethodKind.Conversion or MethodKind.UserDefinedOperator or MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly)
            attributes |= MethodAttributes.SpecialName;

        var builder = group.DefineMethod(name, attributes, CallingConventions.Standard);
        var all = method.TypeParameters;
        var count = groupBuilders?.Length ?? 0;
        var lifted = count > 0 && all.Length >= count ? all.Slice(0, count) : ImmutableArray<TypeParameterSymbol>.Empty;
        var own = all.Length > count ? all.Slice(count, all.Length - count) : ImmutableArray<TypeParameterSymbol>.Empty;
        if (!lifted.IsEmpty)
            host.CodeGen.RegisterGenericParameters(lifted, groupBuilders!);

        try
        {
            if (own.IsEmpty)
            {
                DefineSignature(method, builder);
                return;
            }

            var names = new string[own.Length];
            for (var i = 0; i < names.Length; i++)
                names[i] = own[i].Name;

            host.CodeGen.RegisterGenericParameters(own, builder.DefineGenericParameters(names));
            try
            {
                DefineSignature(method, builder);
            }
            finally
            {
                host.CodeGen.UnregisterGenericParameters(own);
            }
        }
        finally
        {
            if (!lifted.IsEmpty)
                host.CodeGen.UnregisterGenericParameters(lifted);
        }
    }

    private void DefineSignature(MethodSymbol method, MethodBuilder builder)
    {
        // The grouping type supplies the receiver. Only the implementation takes it as an argument.
        var parameters = method.Parameters;
        var offset = method.IsExtensionMethod && parameters.Length > 0 ? 1 : 0;
        var types = new Type[parameters.Length - offset];
        for (var i = 0; i < types.Length; i++)
            types[i] = host.GetParameterClrType(parameters[i + offset]);

        builder.SetSignature(host.GetMethodReturnClrType(method.ReturnType), null, null, types, null, null);
        ParameterMetadataEmission.DefineReturn(host.CodeGen, builder, method);
        for (var i = 0; i < types.Length; i++)
            ParameterMetadataEmission.Define(host.CodeGen, builder, i + 1, parameters[i + offset]);

        builder.SetCustomAttribute(marker);
        var il = builder.GetILGenerator();
        il.Emit(OpCodes.Newobj, NotImplemented);
        il.Emit(OpCodes.Throw);
    }

    private static string MethodName(MethodSymbol method)
    {
        if (!string.IsNullOrWhiteSpace(method.Name))
            return method.Name;

        var references = method.DeclaringSyntaxReferences;
        var declaration = references.IsDefaultOrEmpty ? null : references[0].GetSyntax();
        if (method.MethodKind == MethodKind.Conversion && declaration is ConversionOperatorDeclarationSyntax conversion &&
            OperatorFacts.TryGetConversionOperatorMetadataName(conversion, out var name))
            return name;

        if (method.MethodKind == MethodKind.UserDefinedOperator && declaration is OperatorDeclarationSyntax op &&
            OperatorFacts.TryGetUserDefinedOperatorInfo(op, out var info))
            return info.MetadataName;

        return method.MetadataName;
    }
}
