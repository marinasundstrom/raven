using System;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PropertyMetadataEmission
{
    internal static void Define(TypeGenerator host, PropertySymbol symbol)
    {
        var source = symbol as SourcePropertySymbol ?? symbol.UnderlyingSymbol as SourcePropertySymbol;
        if (source is { EmitAsFieldOnly: true })
            return;

        if (CodeGenFlags.PrintDebug)
            DebugUtils.PrintDebug($"Defining propertySymbol: {symbol.Name} from {host.TypeBuilder!.Name}");

        var isExtension = symbol.IsExtensionProperty;
        var getter = AccessorMetadataEmission.Define(host, symbol.GetMethod, isExtension);
        var setter = AccessorMetadataEmission.Define(host, symbol.SetMethod, isExtension);

        // Extension containers expose accessor methods without a CLR property.
        if (isExtension)
            return;

        var propertyType = host.ResolveClrType(symbol.Type);
        var builder = host.TypeBuilder!.DefineProperty(symbol.MetadataName, PropertyAttributes.None,
            propertyType, IndexParameterTypes(host, symbol));
        if (getter is not null)
            builder.SetGetMethod(getter);
        if (setter is not null)
            builder.SetSetMethod(setter);

        var codeGen = host.CodeGen;
        codeGen.ApplyNullableAttribute(symbol.Type, builder.SetCustomAttribute);
        if (codeGen.CreateTupleElementNamesAttribute(symbol.Type) is { } tupleNames)
            builder.SetCustomAttribute(tupleNames);
        if (codeGen.CreateFixedLengthArrayAttribute(symbol.Type) is { } fixedLength)
            builder.SetCustomAttribute(fixedLength);

        codeGen.ApplyCustomAttributes(symbol.GetAttributes(), builder.SetCustomAttribute);
        host.ApplyExtensionMarkerNameAttribute(symbol, builder.SetCustomAttribute);
        codeGen.AddMemberBuilder((SourceSymbol)symbol, builder);
    }

    private static Type[]? IndexParameterTypes(TypeGenerator host, PropertySymbol symbol)
    {
        if (!symbol.IsIndexer)
            return null;

        var parameters = symbol.Parameters;
        if (parameters.IsDefaultOrEmpty)
            return null;

        var types = new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            types[i] = host.ResolveClrType(parameters[i].Type);

        return types;
    }
}
