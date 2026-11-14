namespace Raven.CodeAnalysis;

/// <summary>Describes a managed resource embedded in an emitted .NET assembly.</summary>
/// <remarks>The provider is invoked for each emission and must return a fresh readable stream.
/// The compiler disposes that stream. Descriptor identity does not imply equal resource contents.</remarks>
public sealed class ResourceDescription
{
    private readonly Func<Stream> _dataProvider;

    /// <summary>Creates a lazy resource description without reading its contents.</summary>
    public ResourceDescription(string resourceName, Func<Stream> dataProvider, bool isPublic)
    {
        ArgumentException.ThrowIfNullOrEmpty(resourceName);
        ArgumentNullException.ThrowIfNull(dataProvider);
        ResourceName = resourceName;
        _dataProvider = dataProvider;
        IsPublic = isPublic;
    }

    /// <summary>Gets the exact manifest name used by reflection resource lookup.</summary>
    public string ResourceName { get; }

    /// <summary>Gets whether the manifest resource has public visibility.</summary>
    public bool IsPublic { get; }

    internal Stream OpenStream() => _dataProvider();
}
