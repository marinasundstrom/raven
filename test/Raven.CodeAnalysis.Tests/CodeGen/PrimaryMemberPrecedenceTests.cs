using System.Reflection;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class PrimaryMemberPrecedenceTests
{
    private static MetadataReference[] References() => TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(p => MetadataReference.CreateFromFile(p)).ToArray();

    [Fact]
    public void MacroGeneratedFieldHidesPrimaryParameterInMemberBody()
    {
        var tree = SyntaxTree.ParseText("class Probe(value: int) {\nMakeStorage! {}\nfunc Get() -> string => value\n}");
        var compilation = Compilation.Create("PrimaryMacro" + Guid.NewGuid().ToString("N"), [tree], References(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMacroReferences(new MacroReference(new StorageMacro()));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        var type = Assembly.Load(image.ToArray()).GetType("Probe")!;
        Assert.Equal("41", type.GetMethod("Get")!.Invoke(Activator.CreateInstance(type, 41), null));
        Assert.Single(type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public));
    }

    private sealed class StorageMacro : IMacroDefinition
    {
        public string Namespace => "";

        public string Name => "MakeStorage";

        public FreestandingMacroExpansionResult Expand(TokenTreeMacroContext context)
            => FreestandingMacroExpansionResult.FromMembers(SyntaxTree.ParseText("class Generated {\nprivate readonly field value: string = value.ToString()\n}").GetRoot()
                .DescendantNodes().OfType<ClassDeclarationSyntax>().Single().Members.ToImmutableArray());
    }

    [Fact]
    public void ConstantMemberHidesPrimaryParameterInMemberBody()
    {
        var tree = SyntaxTree.ParseText("class Probe(value: string) {\nconst value: int = 7\nfunc Get() -> int => value\n}");
        var compilation = Compilation.Create("PrimaryConstant" + Guid.NewGuid().ToString("N"), [tree], References(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        var type = Assembly.Load(image.ToArray()).GetType("Probe")!;
        Assert.Equal(7, type.GetMethod("Get")!.Invoke(Activator.CreateInstance(type, "unused"), null));
        Assert.Empty(type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public));
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(false, true, false)]
    [InlineData(true, false, false)]
    [InlineData(true, true, false)]
    [InlineData(false, false, true)]
    [InlineData(false, true, true)]
    [InlineData(true, false, true)]
    [InlineData(true, true, true)]
    public void ExplicitMemberWinsInMemberBodyAndParameterWinsInInitializer(bool diagnosticsFirst, bool partial, bool property)
    {
        var storage = property
            ? "private val value: string { get; } = value.ToString()"
            : "private readonly field value: string = value.ToString()";
        var members = storage + "\n\nfunc Get() -> string => value\n";
        var trees = partial
            ? new[] { SyntaxTree.ParseText("partial class Probe(value: int) {}"), SyntaxTree.ParseText("partial class Probe {\n" + members + "\n}") }
            : new[] { SyntaxTree.ParseText("class Probe(value: int) {\n" + members + "\n}") };
        var tree = trees.Last();
        var compilation = Compilation.Create("PrimaryPrecedence", trees, References(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var identifiers = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Where(n => n.Identifier.ValueText == "value").ToArray();
        var initializer = identifiers.Single(n => n.Parent is MemberAccessExpressionSyntax);
        var memberBody = identifiers.Single(n => n.Parent is ArrowExpressionClauseSyntax);
        Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(initializer).Symbol);
        var member = model.GetSymbolInfo(memberBody).Symbol;
        var memberType = property
            ? Assert.IsAssignableFrom<PropertySymbol>(member).Type
            : Assert.IsAssignableFrom<FieldSymbol>(member).Type;
        Assert.Equal(SpecialType.System_String, memberType.SpecialType);
        Assert.Equal(SpecialType.System_String, model.GetTypeInfo(memberBody).Type!.SpecialType);
        Assert.Single(compilation.GetTypeByMetadataName("Probe")!.GetMembers("value"));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void ExplicitFieldAndPropertyHaveNoCompetingCaptureStorage(bool property, bool partial)
    {
        var storage = property ? "private val value: string { get; } = value.ToString()" : "private readonly field value: string = value.ToString()";
        var members = storage + "\n\nfunc Get() -> string => value\n";
        var trees = partial
            ? new[] { SyntaxTree.ParseText("partial class Probe {\n" + members + "\n}"), SyntaxTree.ParseText("partial class Probe(value: int) {}") }
            : new[] { SyntaxTree.ParseText("class Probe(value: int) {\n" + members + "\n}") };
        var compilation = Compilation.Create("PrimaryRuntime" + Guid.NewGuid().ToString("N"), trees, References(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        var type = Assembly.Load(image.ToArray()).GetType("Probe")!;
        Assert.Equal("41", type.GetMethod("Get")!.Invoke(Activator.CreateInstance(type, 41), null));
        var fields = type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public);
        Assert.Single(fields);
        Assert.Equal(typeof(string), fields.Single().FieldType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExplicitStorageInitializedFromAParameterStillReportsItsOwnSymbol(bool property)
    {
        var storage = property ? "private val stored: int { get; } = value" : "private readonly field stored: int = value";
        var tree = SyntaxTree.ParseText("class Probe(value: int) {\n" + storage + "\n\nfunc Get() -> int => stored\n}");
        var compilation = Compilation.Create("ExplicitStorage", [tree], References(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var node = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Single(n => n.Identifier.ValueText == "stored");
        var symbol = compilation.GetSemanticModel(tree).GetSymbolInfo(node).Symbol;
        if (property)
            Assert.IsAssignableFrom<PropertySymbol>(symbol);
        else
            Assert.IsAssignableFrom<FieldSymbol>(symbol);
    }
}
