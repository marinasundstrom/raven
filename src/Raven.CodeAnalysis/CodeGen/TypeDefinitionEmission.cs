using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeDefinitionEmission
{
    internal static TypeAttributes Attributes(NamedTypeSymbol type)
    {
        var attributes = TypeMetadataEmission.Visibility(type);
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

    internal static TypeBuilder DefineEnumOrDelegate(TypeGenerator host, NamedTypeSymbol type, TypeAttributes attributes)
    {
        var codeGen = host.CodeGen;
        TypeBuilder builder;
        if (type.ContainingType is NamedTypeSymbol owner)
        {
            var parent = codeGen.GetOrCreateTypeGenerator(owner);
            if (parent.TypeBuilder is null)
                parent.DefineTypeBuilder();

            builder = parent.TypeBuilder!.DefineNestedType(TypeMetadataEmission.NestedName(type), attributes,
                host.ResolveClrType(type.BaseType!));
        }
        else
        {
            builder = codeGen.ModuleBuilder.DefineType(type.ToFullyQualifiedMetadataName(), attributes,
                host.ResolveClrType(type.BaseType!));
        }

        if (type.TypeKind == TypeKind.Enum)
        {
            var underlying = type.EnumUnderlyingType ?? host.Compilation.GetSpecialType(SpecialType.System_Int32);
            builder.DefineField("value__", host.ResolveClrType(underlying),
                FieldAttributes.Public | FieldAttributes.SpecialName | FieldAttributes.RTSpecialName);
        }

        return builder;
    }
}
