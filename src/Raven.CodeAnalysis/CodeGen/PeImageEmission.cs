using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;
using System.Reflection.PortableExecutable;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PeImageEmission
{
    internal static MethodBase? ResolveEntryPoint(MethodSymbol? symbol, IEnumerable<TypeGenerator> types)
    {
        if (symbol is null)
            return null;

        foreach (var type in types)
            if (type.GetMethodGenerator(symbol) is { } generator)
                return generator.MethodBase;

        throw new InvalidOperationException("Failed to locate entry point method.");
    }

    internal static void Write(CodeGenerator generator, EmitOptions? options, MetadataProxyEmission proxies,
        MethodBase? entryPoint, Stream output, Stream? pdbOutput)
    {
        var compilation = generator.Compilation;
        var metadata = generator.AssemblyBuilder.GenerateMetadata(out var il, out _, out var symbols);
        // Resource and PE serialization failures do not belong to the last emitted method.
        generator.CurrentEmittingMethod = null;
        var resources = ManagedResourceEmission.Create(metadata, options);
        DebugUtils.PrintDebug("Generated assembly metadata.");
        var handle = entryPoint is null ? default : MetadataTokens.MethodDefinitionHandle(entryPoint.MetadataToken);
        using var provisional = pdbOutput is null ? null : new MemoryStream();
        var fileName = pdbOutput is FileStream file && !string.IsNullOrWhiteSpace(file.Name)
            ? Path.GetFileName(file.Name)
            : $"{compilation.AssemblyName}.pdb";
        var rows = metadata.GetRowCounts();
        var directory = PortablePdbEmission.Serialize(symbols, rows, handle, provisional, fileName, out var id);

        var characteristics = compilation.Options.OutputKind == OutputKind.ConsoleApplication
            ? Characteristics.ExecutableImage : Characteristics.Dll;
        var header = new PEHeaderBuilder(imageCharacteristics: characteristics, subsystem: Subsystem.WindowsCui);
        var builder = new ManagedPEBuilder(header, new MetadataRootBuilder(metadata), il,
            managedResources: resources, debugDirectoryBuilder: directory, entryPoint: handle);
        var blob = new BlobBuilder();
        builder.Serialize(blob);

        using var raw = new MemoryStream(blob.Count);
        blob.WriteContentTo(raw);
        raw.Position = 0;
        if (provisional is null)
        {
            FinalPeEmission.Write(compilation, options, proxies.Methods, proxies.Fields,
                generator.HasNonVectorArrayAccessors, raw, output, null, null);
            return;
        }

        using var reader = new PEReader(raw, PEStreamOptions.LeaveOpen);
        using var aligned = PortablePdbEmission.Align(reader.GetMetadataReader(), provisional, rows, handle, id);
        raw.Position = 0;
        FinalPeEmission.Write(compilation, options, proxies.Methods, proxies.Fields,
            generator.HasNonVectorArrayAccessors, raw, output, aligned ?? provisional, pdbOutput);
    }
}
