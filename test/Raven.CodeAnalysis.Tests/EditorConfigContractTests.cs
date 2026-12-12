namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class EditorConfigContractTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory("raven-config-");

    public void Dispose() => _root.Delete(recursive: true);

    private string Write(string text, string folder = "")
    {
        var path = Directory.CreateDirectory(Path.Combine(_root.FullName, folder)).FullName;
        File.WriteAllText(Path.Combine(path, ".editorconfig"), text);
        return path;
    }

    [Theory]
    [InlineData("none", ReportDiagnostic.Suppress)]
    [InlineData("suppress", ReportDiagnostic.Suppress)]
    [InlineData("silent", ReportDiagnostic.Hidden)]
    [InlineData("hidden", ReportDiagnostic.Hidden)]
    [InlineData("suggestion", ReportDiagnostic.Info)]
    [InlineData("info", ReportDiagnostic.Info)]
    [InlineData("warning", ReportDiagnostic.Warn)]
    [InlineData("warn", ReportDiagnostic.Warn)]
    [InlineData("ERROR", ReportDiagnostic.Error)]
    [InlineData("default", ReportDiagnostic.Default)]
    public void EmptySourceListUsesProjectDirectoryForSeverityOnly(string severity, ReportDiagnostic expected)
    {
        var directory = Write($"""
            root = true
            [*.rvn]
            dotnet_diagnostic.AB12.severity : {severity}
            dotnet_analyzer_diagnostic.severity = warning
            dotnet_diagnostic.invalid.severity = unknown
            dotnet_diagnostic..severity = error
            generated_code = true
            """);
        var project = Path.Combine(directory, "Example.rvnproj");
        var options = EditorConfigDiagnosticOptions.ApplyOptions(
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), project, [null, " "]);
        Assert.Equal(expected, options.SpecificDiagnosticOptions["AB12"]);
        Assert.Equal(ReportDiagnostic.Warn, options.SpecificDiagnosticOptions["*"]);
        Assert.False(options.SpecificDiagnosticOptions.ContainsKey("invalid"));
        Assert.False(options.SpecificDiagnosticOptions.ContainsKey(""));
        Assert.Empty(options.GeneratedCodeOptions);
    }

    [Theory]
    [InlineData("*.rvn", "src/File.RVN", true)]
    [InlineData("/file.rvn", "src/file.rvn", false)]
    [InlineData("src/**/file?.{rav,rvn}", "src/File1.rav", true)]
    [InlineData("src/**/file?.{rav,rvn}", "src/nested/File1.rvn", true)]
    [InlineData("src/*/file?.rvn", "src/a/b/file1.rvn", false)]
    [InlineData("{lib,{src,tests}}/A+B.rvn", "src/A+B.rvn", true)]
    [InlineData("file{.rvn", "file{.rvn", true)]
    [InlineData("*.rvn", "fileXrvn", false)]
    public void MatchesSectionGlobs(string pattern, string source, bool expected)
    {
        var directory = Write($"root=true\n[{pattern}]\ngenerated_code=true");
        var path = Path.GetFullPath(source, directory);
        var generated = EditorConfigDiagnosticOptions.LoadGeneratedCodeOptions(null, [path]);
        Assert.Equal(expected, generated.ContainsKey(path));
    }

    [Fact]
    public void NearestFileAndLaterSectionWinWithoutLeakingAcrossCalls()
    {
        Write("root = true\n[*.rvn]\ndotnet_diagnostic.Outer.severity=error");
        var directory = Write("""
            root=true
            [*.rvn]
            generated_code=true
            dotnet_diagnostic.Check.severity=warning
            """, "src");
        var nested = Write("""
            [*.rvn]
            generated_code=false
            [Input.rvn]
            generated_code=true
            dotnet_diagnostic.Check.severity=error
            """, "src/nested");
        var first = Path.Combine(nested, "Other.rvn");
        var second = Path.Combine(nested, "Input.rvn");
        var original = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithSpecificDiagnosticOption("Existing", ReportDiagnostic.Hidden);
        var options = EditorConfigDiagnosticOptions.ApplyOptions(original, directory, [first, second, first]);
        Assert.False(options.GeneratedCodeOptions[first]);
        Assert.True(options.GeneratedCodeOptions[second]);
        Assert.Equal(ReportDiagnostic.Error, options.SpecificDiagnosticOptions["Check"]);
        Assert.Equal(ReportDiagnostic.Hidden, options.SpecificDiagnosticOptions["Existing"]);
        Assert.False(options.SpecificDiagnosticOptions.ContainsKey("Outer"));
        Assert.Empty(original.GeneratedCodeOptions);

        Write("[*.rvn]\ngenerated_code=false", "src/nested");
        var updated = EditorConfigDiagnosticOptions.ApplyOptions(options, directory, [second]);
        Assert.False(updated.GeneratedCodeOptions[second]);
        Assert.Single(updated.GeneratedCodeOptions);
        Assert.Equal(ReportDiagnostic.Warn, updated.SpecificDiagnosticOptions["Check"]);
    }

    [Fact]
    public void SeverityOnlyLoadPreservesGeneratedFileOverrides()
    {
        var directory = Write("root=true\n[*.rvn]\ngenerated_code=true\ndotnet_diagnostic.Check.severity=warning");
        var path = Path.Combine(directory, "Source.rvn");
        var original = EditorConfigDiagnosticOptions.ApplyOptions(
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), directory, [path]);
        Write("root=true\n[*.rvn]\ngenerated_code=false\ndotnet_diagnostic.Check.severity=error");
        var diagnostics = EditorConfigDiagnosticOptions.LoadDiagnosticSeverityOptions(directory, [path]);
        Assert.Equal(ReportDiagnostic.Error, diagnostics["check"]);
        var updated = EditorConfigDiagnosticOptions.ApplyDiagnosticSeverityOptions(original, directory, [path]);
        Assert.True(updated.GeneratedCodeOptions[path]);
        Assert.Equal(ReportDiagnostic.Error, updated.SpecificDiagnosticOptions["Check"]);
        Assert.False(EditorConfigDiagnosticOptions.LoadGeneratedCodeOptions(directory, [path])[path]);
    }

    [Fact]
    public void NoApplicableSettingsPreserveOptionsAndEnumerateInputOnce()
    {
        var directory = Write("root=true\n[*.cs]\ngenerated_code=true");
        var original = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var enumerations = 0;
        IEnumerable<string?> Sources()
        {
            Assert.Equal(1, ++enumerations);
            yield return Path.Combine(directory, "Source.rvn");
        }

        Assert.Same(original, EditorConfigDiagnosticOptions.ApplyOptions(original, null, Sources()));
        Assert.Equal(1, enumerations);
    }
}
