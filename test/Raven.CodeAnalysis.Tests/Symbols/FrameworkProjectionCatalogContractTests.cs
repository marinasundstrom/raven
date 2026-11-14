using System.Text;
using System.Text.Json;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class FrameworkProjectionCatalogContractTests
{
    [Theory]
    [InlineData("null")]
    [InlineData("{}")]
    [InlineData("{\"projections\":null}")]
    [InlineData("{\"projections\":[]}")]
    public void MissingProjectionsProduceEmptyCatalog(string json)
    {
        using var stream = Input(json);
        Assert.Empty(FrameworkProjectionCatalogReader.Read(stream));
        Assert.True(stream.CanRead);
    }

    [Fact]
    public void ReaderPreservesDescriptorAndExceptionData()
    {
        using var stream = Input("""
            {"VERSION":1,"PROJECTIONS":[{
              "id":"parse.v1","receiverType":"System.Int32",
              "source":"System.Int32 System.Int32.Parse(System.String)",
              "projectedContainer":"System.Int32Extensions",
              "projectedSignature":"System.Result<System.Int32, Error> Parse(System.String)",
              "lowering":"catch-to-result",
              "exceptions":[{"type":"System.FormatException","case":"InvalidFormat"},
                            {"type":"System.ArgumentNullException","behavior":"propagates-as-fault"}]
            }]}
            """);
        var item = Assert.Single(FrameworkProjectionCatalogReader.Read(stream));
        Assert.Equal("parse.v1", item.Id);
        Assert.Equal("System.Int32", item.ReceiverType);
        Assert.Equal("Parse", item.MemberName);
        Assert.Equal("System.Int32 System.Int32.Parse(System.String)", item.SourceSignature);
        Assert.Equal("System.Int32Extensions", item.ProjectedContainer);
        Assert.Equal("System.Result<System.Int32, Error> Parse(System.String)", item.ProjectedSignature);
        Assert.Equal("catch-to-result", item.Lowering);
        Assert.Equal(new FrameworkProjectionException("System.FormatException", "InvalidFormat", null), item.Exceptions[0]);
        Assert.Equal(new FrameworkProjectionException("System.ArgumentNullException", null, "propagates-as-fault"), item.Exceptions[1]);
        Assert.True(stream.CanRead);
    }

    [Fact]
    public void DuplicateIdsAreExcludedOrdinallyWithoutDroppingDistinctEntries()
    {
        using var stream = Input("""
            {"projections":[{"id":"same"},{"id":"same"},{"id":"SAME"},{"id":" "},{"id":""},{"id":"last"}]}
            """);
        var descriptors = FrameworkProjectionCatalogReader.Read(stream);
        Assert.Equal(new[] { "SAME", "last" }, descriptors.Select(item => item.Id));
        Assert.All(descriptors, item =>
        {
            Assert.Empty(item.Exceptions);
            Assert.Equal(string.Empty, item.MemberName);
            Assert.Equal(string.Empty, item.SourceSignature);
        });
    }

    [Theory]
    [InlineData("System.Int32 Example.Owner.Parse(System.String)", "Parse")]
    [InlineData("System.Void Example.Owner.Create()", "Create")]
    [InlineData("Example.Owner.NoArguments", "")]
    [InlineData("NoOwner()", "")]
    [InlineData("System.Void Example.Owner.(System.String)", "")]
    [InlineData("", "")]
    public void MemberNameIsExtractedFromSourceSignature(string source, string expected)
    {
        var json = JsonSerializer.Serialize(new { projections = new[] { new { id = "one", source } } });
        using var stream = Input(json);
        Assert.Equal(expected, Assert.Single(FrameworkProjectionCatalogReader.Read(stream)).MemberName);
    }

    [Fact]
    public void MalformedJsonRetainsSerializerFailureAndStreamOwnership()
    {
        using var stream = Input("{");
        Assert.Throws<JsonException>(() => FrameworkProjectionCatalogReader.Read(stream));
        Assert.True(stream.CanRead);
    }

    [Fact]
    public void ProjectionDataRecordsPreserveValueEqualityAndCopySemantics()
    {
        var exception = new FrameworkProjectionException("Error", null, "fault");
        Assert.Equal(exception, new FrameworkProjectionException("Error", null, "fault"));
        Assert.Equal(exception.GetHashCode(), new FrameworkProjectionException("Error", null, "fault").GetHashCode());
        var changed = exception with { Case = "Invalid" };
        Assert.NotEqual(exception, changed);
        Assert.Null(exception.Case);
        Assert.Equal("Invalid", changed.Case);
        var failure = new FrameworkProjectionFailure("id", "reason");
        Assert.Equal(failure, new FrameworkProjectionFailure("id", "reason"));
        Assert.True(failure == new FrameworkProjectionFailure("id", "reason"));
        Assert.Empty(FrameworkProjectionResolution.Empty.Methods);
        Assert.Empty(FrameworkProjectionResolution.Empty.Failures);
    }

    private static MemoryStream Input(string json) => new(Encoding.UTF8.GetBytes(json));
}
