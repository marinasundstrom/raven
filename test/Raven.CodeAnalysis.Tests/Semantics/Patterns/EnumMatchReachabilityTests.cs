using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class EnumMatchReachabilityTests
{
    [Theory]
    [InlineData("Color", "color", ".Red => 1\n.Blue => 2")]
    [InlineData("Color?", "color", ".Red => 1\n.Blue => 2\nnull => 3")]
    [InlineData("(bool, Color)", "color", "(true, .Red) => 1\n(true, .Blue) => 2\n(false, _) => 3")]
    public void NamedEnumCoverageDoesNotMakeFallbackUnreachable(string parameterType, string scrutinee, string arms)
    {
        var compilation = Create($$"""
            enum Color { Red, Blue }
            func Describe(color: {{parameterType}}) -> int {
                return match {{scrutinee}} {
                    {{arms}}
                    _ => -1
                }
            }
            """);
        AssertNoRedundantFallback(compilation);
    }

    [Fact]
    public void ActiveUnionWithEnumPayloadRetainsFallbackForUnnamedValues()
    {
        var compilation = Create("""
            enum Color { Red, Blue }
            union Value { case ColorValue(color: Color) }
            func Describe(color: Color) -> int {
                let value: Value = .ColorValue(color)
                return match value {
                    .ColorValue(.Red) => 1
                    .ColorValue(.Blue) => 2
                    _ => -1
                }
            }
            """);
        AssertNoRedundantFallback(compilation);
    }

    [Theory]
    [InlineData(".Red => 1\nnot .Red => 2", true)]
    [InlineData(".Red when enabled => 1\nnot .Red => 2", false)]
    public void EnumComplementCoverageRespectsGuards(string arms, bool redundant)
    {
        var compilation = Create($$"""
            enum Color { Red, Blue }
            func Describe(color: Color, enabled: bool) -> int {
                return match color {
                    {{arms}}
                    _ => -1
                }
            }
            """);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(redundant, diagnostics.Any(diagnostic => diagnostic.Id == "RAV2103"));
    }

    [Fact]
    public void LaterArmsCannotMakeAnEarlierFallbackUnreachable()
    {
        var compilation = Create("""
            func Describe(value: bool) -> int {
                return match value {
                    _ => -1
                    true => 1
                    false => 2
                }
            }
            """);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == "RAV2103");
        Assert.Equal(2, diagnostics.Count(diagnostic => diagnostic.Id == "RAV2101"));
        Assert.All(diagnostics, diagnostic => Assert.Equal("RAV2101", diagnostic.Id));
    }

    [Fact]
    public void MatchStatementRetainsEnumFallback()
    {
        var compilation = Create("""
            enum Color { Red, Blue }
            func Describe(color: Color) {
                match color {
                    .Red => { }
                    .Blue => { }
                    _ => { }
                }
            }
            """);
        AssertNoRedundantFallback(compilation);
    }

    private static Compilation Create(string source)
        => Compilation.Create("EnumReachability", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    private static void AssertNoRedundantFallback(Compilation compilation)
    {
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id == "RAV2103");
    }
}

[Trait("Target", "NeoCLR")]
public sealed class NeoClrEnumMatchReachabilityTests
{
    [Theory]
    [InlineData(".Blue", false)]
    [InlineData("not .Red", true)]
    public void NeoClr_WithHostReferences_UsesRuntimeEnumDomainForReachability(string secondPattern, bool redundant)
    {
        var tree = SyntaxTree.ParseText($$"""
            enum Color { Red, Blue }
            func Describe(color: Color) -> int {
                return match color {
                    .Red => 1
                    {{secondPattern}} => 2
                    _ => -1
                }
            }
            """);
        var compilation = Compilation.Create("NeoClrEnumReachability", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        // Host references exercise shared binding only, not native metadata or execution.
        var diagnostics = compilation.GetSemanticModel(tree).GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(redundant, diagnostics.Any(diagnostic => diagnostic.Id == "RAV2103"));
    }
}
