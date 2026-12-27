using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AccessorMetadataEmission
{
    internal static MethodBuilder? Define(TypeGenerator host, MethodSymbol? accessor, bool isExtension)
    {
        if (accessor is null)
            return null;

        if (host.GetMethodGenerator(accessor) is { } existing)
            return (MethodBuilder)existing.MethodBase;

        var generator = new MethodGenerator(host, accessor, host.CodeGen.ILBuilderFactory);
        host.Add(accessor, generator);
        generator.DefineMethodBuilder();
        var method = (MethodBuilder)generator.MethodBase;
        if (isExtension)
            host.ApplyExtensionMarkerNameAttribute(accessor, method.SetCustomAttribute);

        host.CodeGen.AddMemberBuilder((SourceSymbol)accessor, method);
        return method;
    }
}
