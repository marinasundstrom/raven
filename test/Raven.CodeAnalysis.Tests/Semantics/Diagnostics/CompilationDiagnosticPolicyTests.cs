using System.Collections.Immutable;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompilationDiagnosticPolicyTests
{
    [Theory]
    [InlineData(ReportDiagnostic.Default, DiagnosticSeverity.Warning)]
    [InlineData(ReportDiagnostic.Hidden, DiagnosticSeverity.Hidden)]
    [InlineData(ReportDiagnostic.Info, DiagnosticSeverity.Info)]
    [InlineData(ReportDiagnostic.Warn, DiagnosticSeverity.Warning)]
    [InlineData(ReportDiagnostic.Error, DiagnosticSeverity.Error)]
    public void ExactOptionsOverrideWildcard(ReportDiagnostic report, DiagnosticSeverity expected)
    {
        var options = CompilationOptions.DotNet.WithExactSpecificDiagnosticOptions(
            ImmutableDictionary<string, ReportDiagnostic>.Empty.Add("*", ReportDiagnostic.Suppress).Add("TEST", report));
        var compilation = Compilation.Create("policy", [], options);
        var diagnostic = Create();
        var mapped = compilation.ApplyCompilationOptions(diagnostic);
        Assert.NotNull(mapped);
        Assert.Equal(expected, mapped.Severity);
        Assert.False(mapped.IsSuppressed);
        Assert.Equal(DiagnosticSeverity.Warning, diagnostic.Severity);
        if (expected == diagnostic.Severity)
            Assert.Same(diagnostic, mapped);
    }

    [Theory]
    [InlineData(true, ReportDiagnostic.Suppress, true)]
    [InlineData(false, ReportDiagnostic.Default, true)]
    [InlineData(false, ReportDiagnostic.Warn, false)]
    public void WildcardControlsDisabledDiagnostics(bool enabled, ReportDiagnostic report, bool suppressed)
    {
        var options = CompilationOptions.DotNet.WithSpecificDiagnosticOption("*", report);
        var compilation = Compilation.Create("policy", [], options);
        var diagnostic = Create(enabled: enabled);
        Assert.Equal(suppressed, compilation.ApplyCompilationOptions(diagnostic) is null);
        var mapped = compilation.ApplyCompilationOptions(diagnostic, reportSuppressedDiagnostics: true);
        Assert.NotNull(mapped);
        Assert.Equal(suppressed, mapped.IsSuppressed);
        Assert.False(diagnostic.IsSuppressed);
    }

    [Theory]
    [InlineData(ReportDiagnostic.Error, DiagnosticSeverity.Error, false)]
    [InlineData(ReportDiagnostic.Info, DiagnosticSeverity.Info, true)]
    public void SourceSuppressionUsesRemappedSeverity(ReportDiagnostic report, DiagnosticSeverity expected, bool suppressed)
    {
        const string text = "#pragma warning disable TEST\nlet value = 1";
        var tree = SyntaxTree.ParseText(text);
        var compilation = Compilation.Create("policy", [tree], CompilationOptions.DotNet.WithSpecificDiagnosticOption("TEST", report));
        var diagnostic = Create(location: Location.Create(tree, new TextSpan(text.IndexOf("value", StringComparison.Ordinal), 5)));
        Assert.Equal(suppressed, compilation.ApplyCompilationOptions(diagnostic) is null);
        var mapped = compilation.ApplyCompilationOptions(diagnostic, reportSuppressedDiagnostics: true);
        Assert.NotNull(mapped);
        Assert.Equal(expected, mapped.Severity);
        Assert.Equal(suppressed, mapped.IsSuppressed);
    }

    [Fact]
    public void RewriteSuggestionsRespectBothPropertiesAndTheCompilationOption()
    {
        var properties = SuggestionsDiagnosticProperties.CreateRewriteSuggestion("before", "after");
        var suggestion = Create(properties: properties);
        Assert.True(SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(suggestion, out var before, out var after));
        Assert.Equal("before", before);
        Assert.Equal("after", after);
        var disabled = Compilation.Create("policy", [], CompilationOptions.DotNet.WithEnableSuggestions(false));
        Assert.Null(disabled.ApplyCompilationOptions(suggestion, reportSuppressedDiagnostics: true));
        var incomplete = Create(properties: properties.Remove(SuggestionsDiagnosticProperties.RewrittenCodeKey));
        Assert.False(SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(incomplete, out before, out after));
        Assert.Empty(before);
        Assert.Empty(after);
        Assert.Same(incomplete, disabled.ApplyCompilationOptions(incomplete));
        var enabled = Compilation.Create("policy", [], CompilationOptions.DotNet.WithEnableSuggestions(true));
        Assert.Same(suggestion, enabled.ApplyCompilationOptions(suggestion));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SuggestionModeUsesCompilationOptions(bool enabled)
    {
        var compilation = Compilation.Create("suggestions", [], CompilationOptions.DotNet.WithEnableSuggestions(enabled));
        Assert.Equal(enabled, SuggestionsDiagnosticProperties.IsSuggestionModeEnabled(compilation));
        Assert.Throws<ArgumentNullException>("compilation", () => SuggestionsDiagnosticProperties.IsSuggestionModeEnabled(null!));
    }

    [Theory]
    [InlineData(null, "after")]
    [InlineData("before", null)]
    [InlineData(" ", "after")]
    [InlineData("before", "")]
    public void IncompleteRewriteLeavesBothOutputsEmpty(string? original, string? rewritten)
    {
        var properties = ImmutableDictionary<string, string?>.Empty
            .Add(SuggestionsDiagnosticProperties.OriginalCodeKey, original)
            .Add(SuggestionsDiagnosticProperties.RewrittenCodeKey, rewritten);
        Assert.False(SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(Create(properties: properties), out var before, out var after));
        Assert.Empty(before);
        Assert.Empty(after);
    }

    [Fact]
    public void SyntaxDiagnosticsRespectSuppressionWithoutBinding()
    {
        var tree = SyntaxTree.ParseText("class Example { public func M() -> {} }");
        var options = CompilationOptions.DotNet.WithSpecificDiagnosticOption("*", ReportDiagnostic.Suppress);
        var compilation = Compilation.Create("policy", [tree], options);
        Assert.Empty(compilation.GetSyntaxDiagnostics(tree));
        var diagnostics = compilation.GetSyntaxDiagnostics(tree, new CompilationWithAnalyzersOptions(reportSuppressedDiagnostics: true));
        Assert.NotEmpty(diagnostics);
        Assert.Equal(tree.GetDiagnostics().OrderBy(d => d, DiagnosticComparer.Instance).Select(d => d.Id), diagnostics.Select(d => d.Id));
        Assert.All(diagnostics, d => Assert.True(d.IsSuppressed));
        Assert.False(compilation.SourceDeclarationsDeclared);
    }

    [Fact]
    public void SyntaxDiagnosticsValidateTreeAndCancellationBeforeEnumeration()
    {
        var tree = SyntaxTree.ParseText("class C {}");
        var compilation = Compilation.Create("policy", [tree]);
        Assert.Empty(compilation.GetSyntaxDiagnostics(tree));
        Assert.Throws<ArgumentNullException>("syntaxTree", () => compilation.GetSyntaxDiagnostics(null!));
        Assert.Throws<ArgumentException>("syntaxTree", () => compilation.GetSyntaxDiagnostics(SyntaxTree.ParseText("class C {}")));
        Assert.Throws<OperationCanceledException>(() => compilation.GetSyntaxDiagnostics(tree, cancellationToken: new CancellationToken(true)));
    }

    private static Diagnostic Create(bool enabled = true, Location? location = null, ImmutableDictionary<string, string?>? properties = null) =>
        new(DiagnosticDescriptor.Create("TEST", "title", null, "", "message", "test", DiagnosticSeverity.Warning, enabled),
            location ?? Location.None, null, properties: properties);
}
