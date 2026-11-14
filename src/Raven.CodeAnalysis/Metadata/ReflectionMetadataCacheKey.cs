using System;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal static class ReflectionMetadataCacheKey
{
    internal static string Create(Assembly assembly, string metadataName)
        => $"{assembly.FullName ?? assembly.GetName().FullName}:{metadataName}";

    internal static bool TryCreate(Type type, out string? key)
    {
        key = null;
        if (type.IsGenericParameter || type.ContainsGenericParameters || type.FullName is not { } metadataName)
            return false;

        // FullName retains closed generic arguments, including those on enclosing types.
        key = Create(type.Assembly, metadataName);
        return true;
    }
}
