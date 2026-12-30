using System;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeAttributeEmission
{
    private const string DefaultMember = "System.Reflection.DefaultMemberAttribute";
    private const string Extension = "System.Runtime.CompilerServices.ExtensionAttribute";
    private static readonly ConstructorInfo? LayoutConstructor = typeof(StructLayoutAttribute).GetConstructor([typeof(LayoutKind)]);

    internal static void ApplyCommon(TypeGenerator host, TypeBuilder builder)
    {
        var type = host.TypeSymbol;
        var codeGen = host.CodeGen;
        var attributes = type.GetAttributes();
        codeGen.ApplyCustomAttributes(attributes, builder.SetCustomAttribute);
        codeGen.ApplyNullableContextAttribute(builder.SetCustomAttribute);
        if (type.BaseType is { IsGenericType: true } baseType)
            codeGen.ApplyNullableAttribute(baseType, builder.SetCustomAttribute);

        var hasDefault = false;
        var hasExtension = false;
        foreach (var attribute in attributes)
        {
            switch (attribute.AttributeClass?.ToFullyQualifiedMetadataName())
            {
                case DefaultMember:
                    hasDefault = true;
                    break;
                case Extension:
                    hasExtension = true;
                    break;
            }
        }

        var needsExtension = !hasExtension && type is SourceNamedTypeSymbol { IsExtensionDeclaration: true };
        var needsIndexer = !hasDefault;
        if (needsIndexer || (!hasExtension && !needsExtension))
        {
            foreach (var member in type.GetMembers())
            {
                if (needsIndexer && member is PropertySymbol { IsIndexer: true, IsStatic: false, IsExtensionProperty: false } property &&
                    property.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                {
                    ApplyDefaultMember(host, builder, property.MetadataName);
                    needsIndexer = false;
                }

                if (!hasExtension && member is MethodSymbol { IsExtensionMethod: true })
                    needsExtension = true;

                if (!needsIndexer && (hasExtension || needsExtension))
                    break;
            }
        }

        if (needsExtension && codeGen.CreateExtensionAttributeBuilder() is { } marker)
            builder.SetCustomAttribute(marker);
    }

    private static void ApplyDefaultMember(TypeGenerator host, TypeBuilder builder, string name)
    {
        if (host.Compilation.GetTypeByMetadataName(DefaultMember) is not { } type)
            return;

        foreach (var method in type.Constructors)
        {
            if (method.IsStatic || method.DeclaredAccessibility != Accessibility.Public ||
                method.Parameters.Length != 1 || method.Parameters[0].Type.SpecialType != SpecialType.System_String)
                continue;

            var constructor = host.CodeGen.ResolveAttributeConstructor(type, method)
                ?? throw new MissingSynthesizedRuntimeMemberException(DefaultMember, 1);
            builder.SetCustomAttribute(new CustomAttributeBuilder(constructor, [name]));
            return;
        }
    }

    internal static void ApplyOrdinary(TypeGenerator host, TypeBuilder builder)
    {
        ApplyCommon(host, builder);
        var type = host.TypeSymbol;
        var codeGen = host.CodeGen;
        if (type is NamedTypeSymbol { IsRefLikeType: true } && codeGen.CreateIsByRefLikeAttributeBuilder() is { } refLike)
            builder.SetCustomAttribute(refLike);
        if (type is SourceNamedTypeSymbol { IsReadOnly: true } && codeGen.CreateIsReadOnlyAttributeBuilder() is { } readOnly)
            builder.SetCustomAttribute(readOnly);
        if (type is SynthesizedNamespaceMembersClassSymbol && codeGen.CreateTopLevelAttributeBuilder() is { } topLevel)
            builder.SetCustomAttribute(topLevel);

        ApplyClosure(host, builder);
        if (type is SourceUnionSymbol union)
        {
            builder.AddInterfaceImplementation(codeGen.GetUnionInterfaceType());
            if (union.TypeKind == TypeKind.Struct)
                ApplyLayout(builder, union);
            codeGen.ApplyDiscriminatedUnionAttribute(builder.SetCustomAttribute);
        }

        ApplyClosedHierarchy(host, builder);
        if (type is SynthesizedUnionCompanionTypeSymbol companion)
            codeGen.ApplyRavenUnionCompanionAttribute(companion.Union.ToFullyQualifiedMetadataName(), builder.SetCustomAttribute);
    }

    internal static void ApplyClosure(TypeGenerator host, TypeBuilder builder)
    {
        var type = host.TypeSymbol;
        if ((type.Name.StartsWith("<>c__DisplayClass", StringComparison.Ordinal) ||
            type.MetadataName.StartsWith("<>c__DisplayClass", StringComparison.Ordinal)) &&
            host.CodeGen.CreateCompilerGeneratedAttributeBuilder() is { } generated)
            builder.SetCustomAttribute(generated);
    }

    internal static void ApplyClosedHierarchy(TypeGenerator host, TypeBuilder builder)
    {
        if (host.TypeSymbol is SourceNamedTypeSymbol { IsSealedHierarchy: true } source)
            host.CodeGen.ApplyClosedHierarchyAttribute(source.TypeKind, source.PermittedDirectSubtypes, builder.SetCustomAttribute);
    }

    private static void ApplyLayout(TypeBuilder builder, SourceUnionSymbol union)
    {
        if (LayoutConstructor is null)
            return;

        var layout = builder.IsExplicitLayout ? LayoutKind.Explicit : LayoutKind.Sequential;
        if (union.IsGenericType && layout == LayoutKind.Explicit)
            throw new InvalidOperationException("Generic discriminated unions cannot use explicit layout on .NET.");

        builder.SetCustomAttribute(new CustomAttributeBuilder(LayoutConstructor, [layout]));
    }

    internal static bool ApplyUnionCases(CodeGenerator codeGen, TypeBuilder builder, SourceUnionSymbol union)
    {
        var cases = union.DeclaredCaseTypes;
        if (cases.IsDefaultOrEmpty)
            return false;

        // Preserve ordinal order without sorting the usual declaration-ordered array.
        for (var i = 1; i < cases.Length; i++)
        {
            if (cases[i - 1].Ordinal > cases[i].Ordinal)
            {
                cases = [.. cases.OrderBy(static item => item.Ordinal)];
                break;
            }
        }

        Action<ConstructorInfo, byte[]> apply = builder.SetCustomAttribute;
        foreach (var item in cases)
            codeGen.ApplyRavenUnionCaseAttribute(item.ToFullyQualifiedMetadataName(), item.Name, item.Ordinal, apply);
        return true;
    }
}
