using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeDefinitionEmission
{
    internal static TypeBuilder Define(TypeGenerator host, NamedTypeSymbol type, bool declared)
    {
        var codeGen = host.CodeGen;
        var special = type.TypeKind is TypeKind.Enum or TypeKind.Delegate;
        var hoisted = declared && !special && TypeMetadataEmission.ShouldHoist(type);
        var attributes = Attributes(type, hoisted);
        var owner = declared && !special ? TypeMetadataEmission.Owner(type) : type.ContainingType;
        TypeBuilder? enclosing = null;
        string? nestedName = null;
        if (!hoisted && owner is not null)
        {
            var parent = codeGen.GetOrCreateTypeGenerator(owner);
            if (parent.TypeBuilder is null)
                parent.DefineTypeBuilder();

            enclosing = parent.TypeBuilder;
            var name = TypeMetadataEmission.NestedName(type);
            // Lambda ordinals restart in each overload. Keep the generic arity suffix last.
            const string prefix = "<>c__DisplayClass_";
            nestedName = name.StartsWith(prefix, StringComparison.Ordinal)
                ? name.Insert(prefix.Length - 1, parent.NextClosureOrdinal().ToString())
                : name;
        }

        if (declared && !special && enclosing is null && !hoisted && type.TypeKind != TypeKind.Interface &&
            SourceTypePlan.TryCreate(type, out var plan, ReflectionEmitCapabilities.Shared))
            return plan!.Define(new ReflectionEmitTypeDefinitionBuilder(codeGen.ModuleBuilder, attributes));

        // Class bases may reference this type's parameters. Resolve them after registration.
        var baseType = special || type.TypeKind == TypeKind.Struct ? type.BaseType : null;
        var parentType = baseType is null ? null : host.ResolveClrType(baseType);
        var builder = enclosing is not null
            ? enclosing.DefineNestedType(nestedName!, attributes, parentType)
            : codeGen.ModuleBuilder.DefineType(ModuleName(type, declared || special, hoisted), attributes, parentType);

        if (type.TypeKind == TypeKind.Enum)
        {
            var underlying = type.EnumUnderlyingType ?? host.Compilation.GetSpecialType(SpecialType.System_Int32);
            builder.DefineField("value__", host.ResolveClrType(underlying),
                FieldAttributes.Public | FieldAttributes.SpecialName | FieldAttributes.RTSpecialName);
        }

        return builder;
    }

    private static string ModuleName(NamedTypeSymbol type, bool qualified, bool hoisted)
    {
        if (hoisted)
            return TypeMetadataEmission.HoistedName(type);

        return qualified || type is SynthesizedUnionCompanionTypeSymbol
            ? type.ToFullyQualifiedMetadataName()
            : type.MetadataName;
    }

    private static TypeAttributes Attributes(NamedTypeSymbol type, bool hoisted)
    {
        var attributes = hoisted ? TypeMetadataEmission.TopLevelVisibility(type) : TypeMetadataEmission.Visibility(type);
        switch (type.TypeKind)
        {
            case TypeKind.Interface:
                return attributes | TypeAttributes.Interface | TypeAttributes.Abstract;
            case TypeKind.Delegate:
                return attributes | TypeAttributes.Sealed | TypeAttributes.AutoClass;
            case TypeKind.Enum:
                return attributes | TypeAttributes.Sealed | TypeAttributes.Serializable;
            case TypeKind.Struct:
                if (type is SynthesizedAsyncStateMachineTypeSymbol)
                    return attributes | TypeAttributes.Sealed | TypeAttributes.BeforeFieldInit;
                var layout = type is SourceUnionSymbol carrier && UnionLayout.UseExplicit(carrier)
                    ? TypeAttributes.ExplicitLayout
                    : TypeAttributes.SequentialLayout;
                return attributes | TypeAttributes.Sealed | layout;
            default:
                if (type.IsAbstract)
                    attributes |= TypeAttributes.Abstract;
                // Permitted subclasses still need to inherit the CLI base.
                if (type.IsClosed && type is not SourceNamedTypeSymbol { IsSealedHierarchy: true })
                    attributes |= TypeAttributes.Sealed;
                return attributes;
        }
    }
}
