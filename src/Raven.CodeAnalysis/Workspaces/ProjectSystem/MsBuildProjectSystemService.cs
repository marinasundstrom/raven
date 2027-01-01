using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis;

public enum ProjectReferenceLoadMode
{
    Source,
    Metadata
}

/// <summary>Compatibility entry point for hosts using the MSBuild project system.</summary>
public sealed class MsBuildProjectSystemService : RavenProjectSystemService
{
    public MsBuildProjectSystemService() { }

    public MsBuildProjectSystemService(RavenProjectConventions conventions) : base(conventions) { }

    public MsBuildProjectSystemService(RavenProjectConventions conventions, bool resolvePackageReferences)
        : base(conventions, resolvePackageReferences) { }

    public MsBuildProjectSystemService(RavenProjectConventions conventions, bool resolvePackageReferences,
        ProjectSystemPerformanceInstrumentation performanceInstrumentation)
        : base(conventions, resolvePackageReferences, performanceInstrumentation) { }

    public MsBuildProjectSystemService(RavenProjectConventions conventions, bool resolvePackageReferences,
        string? requestedConfiguration, string? requestedTargetFramework, bool? useHostFrameworkReferences = null,
        IEnumerable<string>? compilerSupportReferencePaths = null, bool allowPackageRestore = true,
        ProjectReferenceLoadMode projectReferenceLoadMode = ProjectReferenceLoadMode.Source,
        IProjectMetadataProvider? metadataProvider = null)
        : base(conventions, resolvePackageReferences, requestedConfiguration, requestedTargetFramework,
            useHostFrameworkReferences, compilerSupportReferencePaths, allowPackageRestore, projectReferenceLoadMode, metadataProvider)
    { }
}
