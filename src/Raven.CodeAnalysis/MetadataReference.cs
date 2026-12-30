using System.IO;

namespace Raven.CodeAnalysis;

public abstract class MetadataReference : IEquatable<MetadataReference>
{
    public static PortableExecutableReference CreateFromFile(string filePath)
    {
        return new PortableExecutableReference(filePath);
    }

    public static PortableExecutableReference CreateFromImage(byte[] peBytes, string? filePath = null)
    {
        var path = filePath;

        if (string.IsNullOrEmpty(path))
        {
            path = Path.GetTempFileName();
        }

        File.WriteAllBytes(path!, peBytes);
        return CreateFromFile(path!);
    }

    public abstract override bool Equals(object? obj);
    public abstract bool Equals(MetadataReference? other);
    public abstract override int GetHashCode();

    public static bool operator ==(MetadataReference? left, MetadataReference? right)
    {
        if (ReferenceEquals(left, right))
            return true;
        if (left is null || right is null)
            return false;
        return left.Equals(right);
    }

    public static bool operator !=(MetadataReference? left, MetadataReference? right)
    {
        return !(left == right);
    }
}

public sealed class PortableExecutableReference : MetadataReference
{
    public string FilePath { get; }

    internal bool IsRuntimeDiscovery { get; }

    internal PortableExecutableReference(string filePath) : this(filePath, false) { }

    internal PortableExecutableReference(string filePath, bool isRuntimeDiscovery)
    {
        FilePath = filePath;
        IsRuntimeDiscovery = isRuntimeDiscovery;
    }

    public override bool Equals(object? obj)
    {
        return Equals(obj as MetadataReference);
    }

    public override bool Equals(MetadataReference? other)
    {
        return other is PortableExecutableReference per &&
               string.Equals(FilePath, per.FilePath, StringComparison.OrdinalIgnoreCase);
    }

    public override int GetHashCode()
    {
        return StringComparer.OrdinalIgnoreCase.GetHashCode(FilePath);
    }
}
