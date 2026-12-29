namespace Raven.CodeAnalysis;

public sealed record ProjectReference
{
    public ProjectId ProjectId { get; }

    public ProjectReference(ProjectId projectId)
    {
        ProjectId = projectId;
    }
}
