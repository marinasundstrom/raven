using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class MemberInitializationContractTests
{
    public static TheoryData<string, bool> ConstructorPaths => new()
    {
        { "init() { Name = \"ok\" }\ninit(value: int) { Name = \"other\" }", false },
        { "init() { Name = \"ok\" }\ninit(value: int) { }", true },
        { "init(value: bool) { if value { Name = \"ok\" } }", true },
        { "init(value: bool) { if value { Name = \"ok\" } else { Name = \"other\" } }", false },
        { "init(value: bool) { if value { return }\nName = \"ok\" }", true },
        { "init(value: bool) { if value { throw System.Exception() }\nName = \"ok\" }", false },
        { "init() { let action = () => { Name = \"ok\" } }", true },
        { "init(other: C) { other.Name = \"ok\" }", true },
        { "init(value: bool) { while value { Name = \"ok\" } }", true },
        { "init() { try { return } finally { Name = \"ok\" } }", false },
        { "init { Name = \"ok\" }\ninit(value: int) { }", false },
        { "static init { }\ninit() { }", true },
        { "init(value: bool) { loop { if value { Name = \"ok\"; break } else { throw System.Exception() } } }", false },
        { "init(value: bool) { loop { if value { break }\nName = \"ok\" } }", true },
        { "init(value: bool) { match value { true => { Name = \"yes\" }, false => { Name = \"no\" } } }", false },
        { "init() { try { Name = \"ok\" } catch { } }", true },
        { "init() { try { Name = \"ok\" } catch { Name = \"fallback\" } }", false },
        { "init { if System.Environment.TickCount > 0 { Name = \"ok\" } }\ninit(value: int) { Name = \"ok\" }", true },
    };

    [Theory]
    [MemberData(nameof(ConstructorPaths))]
    public void PropertyRequiresEveryNormalExit(string constructors, bool reportsDiagnostic) =>
        Check(new UninitializedPropertyAnalyzer(), "RAV9006", reportsDiagnostic,
            "class C {\n    var Name: string { get; set; }\n" + constructors + "\n}");

    [Theory]
    [MemberData(nameof(ConstructorPaths))]
    public void FieldRequiresEveryNormalExit(string constructors, bool reportsDiagnostic) =>
        Check(new UninitializedFieldAnalyzer(), "RAV9032", reportsDiagnostic,
            "class C {\n    private field Name: string\n" + constructors + "\n}");

    [Theory]
    [InlineData("Name = 1", false)]
    [InlineData("", true)]
    public void PartialConstructorsAcrossTrees(string body, bool reportsDiagnostic) =>
        Check(new UninitializedPropertyAnalyzer(), "RAV9006", reportsDiagnostic,
            "partial class C {\n    var Name: int { get; set; }\n    init() { Name = 2 }\n}",
            "partial class C { init(x: int) { " + body + " } }");

    [Theory]
    [InlineData("class C(x: int) {\n { Name = x }\n var Name: int { get; set; }\n}", false)]
    [InlineData("class C<T> {\n private val Name: T\n init(x: T) { self.Name = x }\n}", false)]
    [InlineData("class C<T> {\n var Name: T { get; set; }\n init(other: C<T>, x: T) { other.Name = x }\n}", true)]
    [InlineData("class C { var Name: int { get => 1 } }", false)]
    [InlineData("class C { required var Name: int { get; set; } }", false)]
    [InlineData("class C { var Name: int = 1 }", false)]
    [InlineData("abstract class C { abstract val Name: int { get; } }", false)]
    [InlineData("class C { val Name: int }", true)]
    public void StoredProperties(string source, bool reportsDiagnostic) =>
        Check(new UninitializedPropertyAnalyzer(), "RAV9006", reportsDiagnostic, source);

    [Theory]
    [InlineData("private field Name: int", true)]
    [InlineData("private field Name: int = 1", false)]
    [InlineData("private static field Name: int", false)]
    [InlineData("public field Name: int", false)]
    public void ExplicitFields(string declaration, bool reportsDiagnostic) =>
        Check(new UninitializedFieldAnalyzer(), "RAV9032", reportsDiagnostic, "class C { " + declaration + " }");

    private static void Check(DiagnosticAnalyzer analyzer, string id, bool reportsDiagnostic, params string[] sources)
    {
        var trees = sources.Select((source, i) => SyntaxTree.ParseText(source, path: $"Part{i}.rvn")).ToArray();
        var compilation = Compilation.Create("Initialization", trees,
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = analyzer.AnalyzeWithResult(compilation, null, default);
        Assert.True(result.Succeeded);
        Assert.True(analyzer.ConcurrentExecutionEnabled);
        if (!reportsDiagnostic)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal("Name", Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Same(trees[0], diagnostic.Location.SourceTree);
        Assert.Equal(sources[0].IndexOf("Name", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(4, diagnostic.Location.SourceSpan.Length);
    }
}
