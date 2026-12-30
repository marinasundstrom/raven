namespace Raven.CodeAnalysis;

/// <summary>An evaluated raw embedded resource. Contents are read only during emission.</summary>
public sealed record ProjectResourceInfo(string FilePath, string ResourceName, bool IsPublic = true)
{
    /// <summary>Creates a resource provider that opens a fresh file stream per emission.</summary>
    public ResourceDescription ToResourceDescription() =>
        new(ResourceName, () => File.OpenRead(FilePath), IsPublic);
}
