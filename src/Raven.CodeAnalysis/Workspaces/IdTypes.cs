namespace Raven.CodeAnalysis;

public readonly record struct SolutionId
{
    private readonly Guid _id;

    private SolutionId(Guid id) => _id = id;

    public static SolutionId CreateNew() => new(Guid.NewGuid());

    public override string ToString() => _id.ToString();
}

public readonly record struct ProjectId
{
    private readonly Guid _id;

    private ProjectId(SolutionId solutionId, Guid id)
    {
        SolutionId = solutionId;
        _id = id;
    }

    public SolutionId SolutionId { get; }

    public static ProjectId CreateNew(SolutionId solutionId) => new(solutionId, Guid.NewGuid());

    public override string ToString() => $"{SolutionId}/{_id}";
}

public readonly record struct DocumentId
{
    private readonly Guid _id;

    private DocumentId(ProjectId projectId, Guid id)
    {
        ProjectId = projectId;
        _id = id;
    }

    public ProjectId ProjectId { get; }

    public static DocumentId CreateNew(ProjectId projectId) => new(projectId, Guid.NewGuid());

    public override string ToString() => $"{ProjectId}/{_id}";
}
