namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class WorkspaceIdentityContractTests
{
    [Fact]
    public void SolutionIdsAreOpaqueValues()
    {
        var id = SolutionId.CreateNew();
        CheckValue(id, SolutionId.CreateNew(), (a, b) => a == b, (a, b) => a != b);
        Assert.NotEqual(Guid.Empty, Guid.ParseExact(id.ToString(), "D"));
    }

    [Fact]
    public void ProjectIdsRetainTheirSolution()
    {
        var solution = SolutionId.CreateNew();
        var id = ProjectId.CreateNew(solution);
        Assert.Equal(solution, id.SolutionId);
        CheckValue(id, ProjectId.CreateNew(solution), (a, b) => a == b, (a, b) => a != b);
        CheckPath(solution.ToString(), id.ToString());
    }

    [Fact]
    public void DocumentIdsRetainTheirProjectAndSolution()
    {
        var project = ProjectId.CreateNew(SolutionId.CreateNew());
        var id = DocumentId.CreateNew(project);
        Assert.Equal(project, id.ProjectId);
        Assert.Equal(project.SolutionId, id.ProjectId.SolutionId);
        CheckValue(id, DocumentId.CreateNew(project), (a, b) => a == b, (a, b) => a != b);
        CheckPath(project.ToString(), id.ToString());
    }

    [Fact]
    public void DefaultIdsPreserveEmptyHierarchy()
    {
        var empty = Guid.Empty.ToString();
        Assert.Equal(empty, default(SolutionId).ToString());
        Assert.Equal($"{empty}/{empty}", default(ProjectId).ToString());
        Assert.Equal($"{empty}/{empty}/{empty}", default(DocumentId).ToString());
    }

    [Fact]
    public void LanguageNameIsStable() => Assert.Equal("Raven", LanguageNames.Raven);

    private static void CheckValue<T>(T id, T other, Func<T, T, bool> equal, Func<T, T, bool> different)
        where T : struct, IEquatable<T>
    {
        Assert.Empty(typeof(T).GetConstructors().Where(c => c.GetParameters().Length != 0));
        Assert.DoesNotContain(typeof(T).GetProperties(), p => p.CanWrite);
        object boxed = id;
        var copy = (T)boxed;
        Assert.True(id.Equals(copy));
        Assert.True(id.Equals(boxed));
        Assert.False(id.Equals(null));
        Assert.False(id.Equals(other));
        Assert.True(equal(id, copy));
        Assert.False(different(id, copy));
        Assert.False(equal(id, other));
        Assert.True(different(id, other));
        Assert.Equal(id.GetHashCode(), copy.GetHashCode());
        Assert.Equal(3, new HashSet<T> { id, copy, other, default }.Count);
    }

    private static void CheckPath(string parent, string path)
    {
        Assert.StartsWith(parent + "/", path);
        Assert.NotEqual(Guid.Empty, Guid.ParseExact(path[(parent.Length + 1)..], "D"));
    }
}
