using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class EventMetadataEmission
{
    internal static void Define(TypeGenerator host, EventSymbol symbol)
    {
        var add = AccessorMetadataEmission.Define(host, symbol.AddMethod, false);
        var remove = AccessorMetadataEmission.Define(host, symbol.RemoveMethod, false);
        var builder = host.TypeBuilder!.DefineEvent(symbol.MetadataName, EventAttributes.None, host.ResolveClrType(symbol.Type));
        if (add is not null)
            builder.SetAddOnMethod(add);
        if (remove is not null)
            builder.SetRemoveOnMethod(remove);

        var codeGen = host.CodeGen;
        codeGen.ApplyNullableAttribute(symbol.Type, builder.SetCustomAttribute);
        if (codeGen.CreateTupleElementNamesAttribute(symbol.Type) is { } tupleNames)
            builder.SetCustomAttribute(tupleNames);

        codeGen.ApplyCustomAttributes(symbol.GetAttributes(), builder.SetCustomAttribute);
    }
}
