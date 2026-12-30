namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class MetadataReferenceContractTests
{
    [Fact]
    public void FileReferencesPreservePathAndCaseInsensitiveValueEquality()
    {
        MetadataReference first = MetadataReference.CreateFromFile("Folder/Library.dll");
        MetadataReference equivalent = MetadataReference.CreateFromFile("folder/library.DLL");
        var other = MetadataReference.CreateFromFile("Folder/Other.dll");
        Assert.Equal("Folder/Library.dll", ((PortableExecutableReference)first).FilePath);
        Assert.Equal(first, equivalent);
        Assert.Equal(first.GetHashCode(), equivalent.GetHashCode());
        Assert.True(first == equivalent);
        Assert.False(first != equivalent);
        Assert.False(first == other);
        Assert.True(first != other);
        Assert.False(first.Equals(new object()));
    }

    [Fact]
    public void ReferenceOperatorsHandleNull()
    {
        MetadataReference? empty = null;
        MetadataReference? anotherEmpty = null;
        var reference = MetadataReference.CreateFromFile("Library.dll");
        Assert.True(empty == anotherEmpty);
        Assert.False(empty != anotherEmpty);
        Assert.False(reference == empty);
        Assert.False(empty == reference);
        Assert.True(reference != empty);
        Assert.True(empty != reference);
    }

    [Theory]
    [InlineData(null)]
    [InlineData("")]
    public void ImageWithoutPathCreatesCallerOwnedTemporaryFile(string? path)
    {
        var bytes = new byte[] { 1, 2, 3 };
        var reference = MetadataReference.CreateFromImage(bytes, path);
        try
        {
            Assert.True(File.Exists(reference.FilePath));
            Assert.Equal(bytes, File.ReadAllBytes(reference.FilePath));
        }
        finally
        {
            File.Delete(reference.FilePath);
        }
    }

    [Fact]
    public void ImageWithPathWritesExactlyThatFile()
    {
        var path = Path.GetTempFileName();
        try
        {
            var bytes = new byte[] { 4, 5, 6 };
            var reference = MetadataReference.CreateFromImage(bytes, path);
            Assert.Equal(path, reference.FilePath);
            Assert.Equal(bytes, File.ReadAllBytes(path));
        }
        finally
        {
            File.Delete(path);
        }
    }
}
