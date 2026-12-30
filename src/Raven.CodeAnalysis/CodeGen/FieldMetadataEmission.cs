using System;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class FieldMetadataEmission
{
    internal static FieldBuilder Define(TypeGenerator host, TypeBuilder owner, FieldSymbol symbol)
    {
        var attributes = symbol.DeclaredAccessibility switch
        {
            Accessibility.Public => FieldAttributes.Public,
            Accessibility.Internal => FieldAttributes.Assembly,
            Accessibility.ProtectedAndProtected => FieldAttributes.Family,
            Accessibility.ProtectedOrInternal => FieldAttributes.FamORAssem,
            Accessibility.ProtectedAndInternal => FieldAttributes.FamANDAssem,
            _ => FieldAttributes.Private
        };

        var constant = symbol.IsConst ? symbol.GetConstantValue() : null;
        if (constant is decimal)
            attributes |= FieldAttributes.Static | FieldAttributes.InitOnly;
        else if (symbol.IsConst)
            attributes |= FieldAttributes.Static | FieldAttributes.Literal | FieldAttributes.HasDefault;
        else
        {
            if (symbol.IsReadOnly)
                attributes |= FieldAttributes.InitOnly;
            if (symbol.IsStatic)
                attributes |= FieldAttributes.Static;
        }

        var type = symbol.Type;
        var builder = owner.DefineField(symbol.Name, ResolveType(host, owner, type), attributes);
        if (owner.IsExplicitLayout && host.TypeSymbol is SourceUnionSymbol)
        {
            if (UnionFieldUtilities.IsTagFieldName(symbol.Name))
                builder.SetOffset(UnionFieldUtilities.TagFieldOffset);
            else if (UnionFieldUtilities.IsPayloadFieldName(symbol.Name))
                builder.SetOffset(UnionFieldUtilities.PayloadFieldOffset);
        }

        if (constant is decimal number)
            builder.SetCustomAttribute(DecimalConstantMetadata.Attribute(number));
        else if (symbol.IsConst)
            builder.SetConstant(constant);

        var codeGen = host.CodeGen;
        ApplyTypeAttributes(codeGen, builder, type);
        codeGen.ApplyCustomAttributes(symbol.GetAttributes(), builder.SetCustomAttribute);
        return builder;
    }

    internal static void ApplyTypeAttributes(CodeGenerator codeGen, FieldBuilder builder, TypeSymbol type)
    {
        codeGen.ApplyNullableAttribute(type, builder.SetCustomAttribute);
        if (codeGen.CreateTupleElementNamesAttribute(type) is { } tupleNames)
            builder.SetCustomAttribute(tupleNames);
        if (codeGen.CreateFixedLengthArrayAttribute(type) is { } fixedLength)
            builder.SetCustomAttribute(fixedLength);
    }

    private static Type ResolveType(TypeGenerator host, TypeBuilder owner, TypeSymbol type)
    {
        if (type.Equals(host.TypeSymbol, SymbolEqualityComparer.Default))
            return owner;

        var resolved = host.ResolveClrType(type);
        if (resolved is TypeBuilder || type is not NamedTypeSymbol { IsGenericType: true } named)
            return resolved;

        var arguments = named.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return resolved;

        if (named.ConstructedFrom is not { } definition)
            return resolved;

        try
        {
            var types = new Type[arguments.Length];
            for (var i = 0; i < arguments.Length; i++)
                types[i] = host.ResolveClrType(arguments[i]);

            var runtimeDefinition = host.Compilation.Options.TargetCoreAssemblyName is null &&
                definition.SpecialType == SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T
                ? typeof(AsyncTaskMethodBuilder<>)
                : host.ResolveClrType(definition);
            if (runtimeDefinition.IsGenericTypeDefinition || runtimeDefinition.ContainsGenericParameters)
                return runtimeDefinition.MakeGenericType(types);

            if (resolved.IsGenericType && resolved.ContainsGenericParameters)
                return resolved.GetGenericTypeDefinition().MakeGenericType(types);
        }
        catch
        {
            // Some runtime type parameters cannot be materialized during type definition.
        }

        return resolved;
    }
}
