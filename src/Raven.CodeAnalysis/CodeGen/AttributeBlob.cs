using System.Collections.Immutable;
using System.Reflection.Metadata;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AttributeBlob
{
    internal static byte[] Parameterless() => [1, 0, 0, 0];

    internal static byte[] StringArgument(string value)
    {
        var blob = new BlobBuilder();
        blob.WriteUInt16(1);
        blob.WriteSerializedString(value);
        blob.WriteUInt16(0);
        return blob.ToArray();
    }

    internal static byte[] UnionCase(string metadataName, string name, int ordinal)
    {
        var blob = new BlobBuilder();
        blob.WriteUInt16(1);
        blob.WriteSerializedString(metadataName);
        blob.WriteSerializedString(name);
        blob.WriteInt32(ordinal);
        blob.WriteUInt16(0);
        return blob.ToArray();
    }

    internal static byte[] ClosedHierarchy(ImmutableArray<NamedTypeSymbol> permittedTypes, string assemblyName, bool framework)
    {
        var blob = new BlobBuilder();
        blob.WriteUInt16(1);
        if (framework)
        {
            // IsClosedTypeAttribute takes a named Type[] property instead of a constructor argument.
            blob.WriteUInt16(1);
            blob.WriteByte(0x54);
            blob.WriteByte(0x1D);
            blob.WriteByte(0x50);
            blob.WriteSerializedString("DerivedTypes");
        }

        blob.WriteInt32(permittedTypes.Length);
        foreach (var type in permittedTypes)
            blob.WriteSerializedString($"{TypeGenerator.GetEmittedTypeMetadataName(type)}, {assemblyName}");

        if (!framework)
            blob.WriteUInt16(0);
        return blob.ToArray();
    }
}
