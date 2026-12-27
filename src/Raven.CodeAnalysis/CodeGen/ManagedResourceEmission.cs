using System;
using System.Buffers;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ManagedResourceEmission
{
    internal static BlobBuilder? Create(MetadataBuilder metadata, EmitOptions? options)
    {
        if (options is null || options.ManifestResources.IsDefaultOrEmpty)
            return null;

        var resources = new BlobBuilder();
        var buffer = ArrayPool<byte>.Shared.Rent(8192);
        try
        {
            foreach (var resource in options.ManifestResources)
            {
                using var input = resource.OpenStream();
                if (input is null || !input.CanRead)
                    throw new InvalidOperationException($"Resource '{resource.ResourceName}' must supply a readable stream.");

                // Backpatch the length so non-seekable streams need no full-size copy.
                resources.Align(8);
                var offset = resources.Count;
                var length = new BlobWriter(resources.ReserveBytes(sizeof(int)));
                var start = resources.Count;
                int count;
                while ((count = input.Read(buffer, 0, buffer.Length)) != 0)
                    resources.WriteBytes(buffer, 0, count);

                length.WriteInt32(checked(resources.Count - start));
                metadata.AddManifestResource(resource.IsPublic ? ManifestResourceAttributes.Public : ManifestResourceAttributes.Private,
                    metadata.GetOrAddString(resource.ResourceName), default, checked((uint)offset));
            }
        }
        finally
        {
            ArrayPool<byte>.Shared.Return(buffer, clearArray: true);
        }

        return resources;
    }
}
