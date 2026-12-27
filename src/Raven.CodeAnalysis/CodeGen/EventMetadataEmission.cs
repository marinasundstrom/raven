using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class EventMetadataEmission
{
    internal static void Define(TypeGenerator host, EventSymbol symbol)
    {
        var add = DefineAccessor(host, symbol.AddMethod);
        var remove = DefineAccessor(host, symbol.RemoveMethod);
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

    private static MethodBuilder? DefineAccessor(TypeGenerator host, MethodSymbol? accessor)
    {
        if (accessor is null)
            return null;

        var generator = new MethodGenerator(host, accessor, host.CodeGen.ILBuilderFactory);
        host.Add(accessor, generator);
        generator.DefineMethodBuilder();
        var method = (MethodBuilder)generator.MethodBase;
        host.CodeGen.AddMemberBuilder((SourceSymbol)accessor, method);
        return method;
    }
}
