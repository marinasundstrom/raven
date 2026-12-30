namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ProjectResourceInfoContractTests
{
    [Fact]
    public void ResourceInfoHasValueSemanticsAndReadsFileLazily()
    {
        var path = Path.Combine(Path.GetTempPath(), "raven-resource-" + Guid.NewGuid().ToString("N"));
        try
        {
            var info = new ProjectResourceInfo(path, "Exact.Name", false);
            Assert.Equal(info, new ProjectResourceInfo(path, "Exact.Name", false));
            Assert.NotEqual(info, info with { ResourceName = "Other.Name" });
            Assert.NotEqual(info, info with { IsPublic = true });
            var description = info.ToResourceDescription();
            Assert.False(description.IsPublic);
            Assert.Equal("Exact.Name", description.ResourceName);
            Assert.False(File.Exists(path));
            foreach (var content in new[] { "first", "second" })
            {
                File.WriteAllText(path, content);
                using var stream = description.OpenStream();
                using var reader = new StreamReader(stream);
                Assert.Equal(content, reader.ReadToEnd());
            }
        }
        finally { File.Delete(path); }
    }
}
