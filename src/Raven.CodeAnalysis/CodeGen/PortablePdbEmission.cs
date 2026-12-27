using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;
using System.Reflection.PortableExecutable;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PortablePdbEmission
{
    internal static DebugDirectoryBuilder Serialize(
        MetadataBuilder metadata,
        ImmutableArray<int> rowCounts,
        MethodDefinitionHandle entryPoint,
        Stream? output,
        string fileName,
        out BlobContentId contentId)
    {
        var blob = new BlobBuilder();
        var builder = new PortablePdbBuilder(metadata, rowCounts, entryPoint);
        contentId = builder.Serialize(blob);
        if (output is not null)
            blob.WriteContentTo(output);

        var directory = new DebugDirectoryBuilder();
        directory.AddCodeViewEntry(fileName, contentId, builder.FormatVersion);
        return directory;
    }

    // A null result keeps the original stream. Some Reflection.Emit versions
    // write debug rows only for methods with bodies, including none at all.
    internal static MemoryStream? Align(
        MetadataReader metadata,
        Stream pdbStream,
        ImmutableArray<int> rowCounts,
        MethodDefinitionHandle entryPoint,
        BlobContentId contentId)
    {
        pdbStream.Position = 0;
        using var provider = MetadataReaderProvider.FromPortablePdbStream(pdbStream, MetadataStreamOptions.LeaveOpen);
        var reader = provider.GetMetadataReader();
        var methodCount = metadata.MethodDefinitions.Count;
        var debugCount = reader.MethodDebugInformation.Count;
        if (debugCount == methodCount)
        {
            pdbStream.Position = 0;
            return null;
        }

        var rows = new int[methodCount + 1];
        var row = 0;
        var body = 0;
        foreach (var handle in metadata.MethodDefinitions)
        {
            row++;
            if (metadata.GetMethodDefinition(handle).RelativeVirtualAddress != 0)
                rows[row] = ++body;
        }

        if (body != debugCount)
            throw new InvalidOperationException($"Portable PDB contains {debugCount} method debug rows for {body} emitted method bodies and {methodCount} method definitions.");

        var output = new MemoryStream();
        Rewrite(reader, rowCounts, entryPoint, contentId, output, rows, null);
        output.Position = 0;
        return output;
    }

    // Debug rows are indexed by source method. Method ownership changes only
    // when an explicit target-to-source permutation is supplied.
    internal static void Rewrite(
        MetadataReader reader,
        ImmutableArray<int> rowCounts,
        MethodDefinitionHandle entryPoint,
        BlobContentId contentId,
        Stream output,
        int[]? debugRows,
        IReadOnlyDictionary<int, int>? sourceMethods)
    {
        var builder = new MetadataBuilder();

        foreach (var handle in reader.Documents)
        {
            var document = reader.GetDocument(handle);
            builder.AddDocument(
                builder.GetOrAddDocumentName(reader.GetString(document.Name)),
                CopyGuid(reader, builder, document.HashAlgorithm),
                CopyBlob(reader, builder, document.Hash),
                CopyGuid(reader, builder, document.Language));
        }

        var methodCount = rowCounts[(int)TableIndex.MethodDef];
        var debugCount = reader.MethodDebugInformation.Count;
        Dictionary<int, int>? targets = null;
        if (sourceMethods is not null)
        {
            targets = new Dictionary<int, int>(sourceMethods.Count);
            foreach (var pair in sourceMethods)
                targets.Add(pair.Value, pair.Key);
        }

        for (var row = 1; row <= methodCount; row++)
        {
            var source = sourceMethods?[row] ?? row;
            var debug = debugRows?[source] ?? source;
            if (debug == 0 || debug > debugCount)
            {
                builder.AddMethodDebugInformation(default, default);
                continue;
            }

            var info = reader.GetMethodDebugInformation(MetadataTokens.MethodDebugInformationHandle(debug));
            builder.AddMethodDebugInformation(info.Document, CopyBlob(reader, builder, info.SequencePointsBlob));
            var kickoff = info.GetStateMachineKickoffMethod();
            if (!kickoff.IsNil)
                builder.AddStateMachineMethod(MetadataTokens.MethodDefinitionHandle(row), RemapMethod(kickoff, targets));
        }

        foreach (var handle in reader.ImportScopes)
        {
            var importScope = reader.GetImportScope(handle);
            builder.AddImportScope(
                importScope.Parent,
                CopyBlob(reader, builder, importScope.ImportsBlob));
        }

        if (sourceMethods is null)
        {
            foreach (var handle in reader.LocalScopes)
            {
                var scope = reader.GetLocalScope(handle);
                CopyScope(reader, builder, scope, scope.Method);
            }
        }
        else
        {
            // Visit methods in target order and preserve scope nesting within each method.
            for (var row = 1; row <= methodCount; row++)
            {
                var source = MetadataTokens.MethodDefinitionHandle(sourceMethods[row]);
                foreach (var handle in reader.GetLocalScopes(source))
                    CopyScope(reader, builder, reader.GetLocalScope(handle), MetadataTokens.MethodDefinitionHandle(row));
            }
        }

        foreach (var handle in reader.CustomDebugInformation)
        {
            var customInfo = reader.GetCustomDebugInformation(handle);
            builder.AddCustomDebugInformation(
                RemapDebugParent(customInfo.Parent, targets),
                CopyGuid(reader, builder, customInfo.Kind),
                CopyBlob(reader, builder, customInfo.Value));
        }

        var correctedBlob = new BlobBuilder();
        var portablePdbBuilder = new PortablePdbBuilder(
            builder,
            rowCounts,
            entryPoint,
            _ => contentId);
        portablePdbBuilder.Serialize(correctedBlob);
        correctedBlob.WriteContentTo(output);
    }

    private static void CopyScope(MetadataReader reader, MetadataBuilder builder, LocalScope localScope, MethodDefinitionHandle method)
    {
        var variableList = MetadataTokens.LocalVariableHandle(
            builder.GetRowCount(TableIndex.LocalVariable) + 1);
        foreach (var handle in localScope.GetLocalVariables())
        {
            var local = reader.GetLocalVariable(handle);
            builder.AddLocalVariable(
                local.Attributes,
                local.Index,
                CopyString(reader, builder, local.Name));
        }

        var constantList = MetadataTokens.LocalConstantHandle(
            builder.GetRowCount(TableIndex.LocalConstant) + 1);
        foreach (var handle in localScope.GetLocalConstants())
        {
            var constant = reader.GetLocalConstant(handle);
            builder.AddLocalConstant(
                CopyString(reader, builder, constant.Name),
                CopyBlob(reader, builder, constant.Signature));
        }

        builder.AddLocalScope(
            method,
            localScope.ImportScope,
            variableList,
            constantList,
            localScope.StartOffset,
            localScope.Length);
    }

    private static EntityHandle RemapDebugParent(
        EntityHandle parent,
        IReadOnlyDictionary<int, int>? ownerToTarget)
    {
        if (parent.Kind != HandleKind.MethodDefinition)
            return parent;

        return RemapMethod((MethodDefinitionHandle)parent, ownerToTarget);
    }

    private static MethodDefinitionHandle RemapMethod(
        MethodDefinitionHandle method,
        IReadOnlyDictionary<int, int>? ownerToTarget)
    {
        return ownerToTarget is not null && ownerToTarget.TryGetValue(MetadataTokens.GetRowNumber(method), out var correctedMethodRow)
            ? MetadataTokens.MethodDefinitionHandle(correctedMethodRow)
            : method;
    }

    private static BlobHandle CopyBlob(
        MetadataReader reader,
        MetadataBuilder builder,
        BlobHandle handle)
        => handle.IsNil ? default : builder.GetOrAddBlob(reader.GetBlobBytes(handle));

    private static GuidHandle CopyGuid(
        MetadataReader reader,
        MetadataBuilder builder,
        GuidHandle handle)
        => handle.IsNil ? default : builder.GetOrAddGuid(reader.GetGuid(handle));

    private static StringHandle CopyString(
        MetadataReader reader,
        MetadataBuilder builder,
        StringHandle handle)
        => handle.IsNil ? default : builder.GetOrAddString(reader.GetString(handle));
}
