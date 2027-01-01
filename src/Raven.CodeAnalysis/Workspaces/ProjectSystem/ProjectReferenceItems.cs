namespace Raven.CodeAnalysis;

public sealed record PackageReferenceInfo(string Id, string Version);

internal sealed record FrameworkReferenceInfo(string Name);
