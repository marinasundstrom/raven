using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class ExtensionGroupEmission(TypeBuilder group, TypeBuilder marker,
    GenericTypeParameterBuilder[]? groupParameters, CustomAttributeBuilder? attribute)
{
    internal CustomAttributeBuilder? Marker => attribute;

    internal static TypeBuilder DefineContainer(TypeGenerator host, SourceNamedTypeSymbol source)
    {
        var attributes = TypeMetadataEmission.Visibility(source);
        if (source.IsAbstract)
            attributes |= TypeAttributes.Abstract;
        if (source.IsClosed)
            attributes |= TypeAttributes.Sealed;

        TypeBuilder? owner = null;
        if (source.ContainingType is { } containing)
        {
            var generator = host.CodeGen.GetOrCreateTypeGenerator(containing);
            if (generator.TypeBuilder is null)
                generator.DefineTypeBuilder();

            owner = generator.TypeBuilder;
        }

        var parent = source.BaseType is { } baseType ? host.ResolveClrType(baseType) : null;
        if (owner is not null)
            return owner.DefineNestedType(source.Name, attributes, parent);

        var name = source.ContainingNamespace.QualifyName(source.Name);
        return host.CodeGen.ModuleBuilder.DefineType(name, attributes, parent);
    }

    internal static ExtensionGroupEmission? Define(TypeGenerator host, TypeBuilder container, SourceNamedTypeSymbol source)
    {
        if (source.ExtensionReceiverType is not { TypeKind: not TypeKind.Error } receiver)
            return null;

        var suffix = ExtensionReceiverName.Create(receiver);
        var attributes = TypeAttributes.NestedPublic | TypeAttributes.Class | TypeAttributes.Sealed | TypeAttributes.SpecialName;
        var grouping = container.DefineNestedType("<>__RavenExtensionGrouping_For_" + suffix, attributes);
        if (host.CodeGen.CreateExtensionAttributeBuilder() is { } extension)
            grouping.SetCustomAttribute(extension);

        var name = $"<>__RavenExtensionMarker_{source.Name}_for_{suffix}";
        var nested = grouping.DefineNestedType(name, attributes | TypeAttributes.Abstract);
        var parameters = source.TypeParameters;
        GenericTypeParameterBuilder[]? builders = null;
        if (!parameters.IsDefaultOrEmpty)
        {
            var names = new string[parameters.Length];
            for (var i = 0; i < names.Length; i++)
                names[i] = parameters[i].Name;

            // Nested CLR types declare their own copies of enclosing generic parameters.
            builders = grouping.DefineGenericParameters(names);
            host.CodeGen.RegisterGenericParameters(parameters, nested.DefineGenericParameters(names));
        }

        try
        {
            var signature = nested.DefineMethod("<Extension>$",
                MethodAttributes.Public | MethodAttributes.Static | MethodAttributes.HideBySig | MethodAttributes.SpecialName,
                typeof(void), [host.ResolveClrType(receiver)]);
            signature.DefineParameter(1, ParameterAttributes.None, "self");
            signature.GetILGenerator().Emit(OpCodes.Ret);
        }
        finally
        {
            if (builders is not null)
                host.CodeGen.UnregisterGenericParameters(parameters);
        }

        return new ExtensionGroupEmission(grouping, nested, builders, host.CodeGen.CreateExtensionMarkerNameAttribute(name));
    }

    internal void DefineMembers(TypeGenerator host)
    {
        if (attribute is not null)
            new ExtensionMemberEmission(host, group, groupParameters, attribute).Define();
    }

    internal void CreateTypes()
    {
        marker.CreateType();
        group.CreateType();
    }
}
