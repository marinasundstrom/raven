using System;
using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class NeverTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_NeverTypeQueriesResolveCoreMarker(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Gate {
                static func Stop() -> ! { throw System.InvalidOperationException() }
                static func Markers() -> System.Collections.Generic.List<!> => []
            }
            """);
        var compilation = Compilation.Create("never-queries", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var markers = tree.GetRoot().DescendantNodes().OfType<PredefinedTypeSyntax>()
            .Where(s => s.Keyword.Kind == SyntaxKind.ExclamationToken).ToArray();
        Assert.Equal(2, markers.Length);
        foreach (var syntax in markers)
        {
            var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(syntax).Type);
            Assert.Equal("Raven.Core", type.ContainingAssembly!.Name);
            Assert.Equal("Never", type.Name);
            Assert.True(SymbolEqualityComparer.Default.Equals(type, model.GetSymbolInfo(syntax).Symbol));
            Assert.True(SymbolEqualityComparer.Default.Equals(type, compilation.GetSpecialType(SpecialType.Never)));
        }

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void DirectReturnIsAnnotatedVoidAndNestedReturnRetainsMarker()
    {
        const string code = """
            import System.*
            import System.Result.*
            class Gate {
                public static func Known() -> int {
                    let result: Result<int, !> = Ok(42)
                    return match result { Ok(let value) => value }
                }
                public static func Stop() -> ! { throw InvalidOperationException("closed") }
                public static func Marker() -> System.Collections.Generic.List<!> => []
                public static func Read(ready: bool) -> int {
                    if ready { return 42 }
                    return Stop()
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("never-api", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        var gate = loaded.Assembly.GetType("Gate")!;
        Assert.Equal(42, gate.GetMethod("Known")!.Invoke(null, null));
        var stop = gate.GetMethod("Stop")!;
        Assert.Equal(typeof(void), stop.ReturnType);
        Assert.Contains(stop.CustomAttributes, a => a.AttributeType.FullName == "System.Diagnostics.CodeAnalysis.DoesNotReturnAttribute");
        var marker = Assert.Single(gate.GetMethod("Marker")!.ReturnType.GetGenericArguments());
        Assert.Equal("Raven.Never", marker.FullName);
        Assert.Equal("Raven.Core", marker.Assembly.GetName().Name);
        var read = gate.GetMethod("Read")!;
        Assert.Equal(42, read.Invoke(null, [true]));
        Assert.IsType<InvalidOperationException>(Assert.Throws<TargetInvocationException>(() => read.Invoke(null, [false])).InnerException);
    }

    [Fact]
    public void ImportedDoesNotReturnVoidIsUsableInAValuePosition()
    {
        const string source = """
            import System.*
            class Gate {
                static func Read() -> int => Environment.FailFast("closed")
            }
            """;
        var compilation = Compilation.Create("never-import", [SyntaxTree.ParseText(source)], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
    }

    [Theory]
    [InlineData("Stop()", false)]
    [InlineData("Environment.FailFast(\"imported\")", false)]
    [InlineData("Identity(Stop())", false)]
    [InlineData("if flag { Stop() } else { false }", true)]
    [InlineData("if flag { Stop() } else { Stop() }", false)]
    [InlineData("flag && Identity(Stop())", true)]
    [InlineData("flag || Identity(Stop())", true)]
    [InlineData("Identity(Stop()) && flag", false)]
    [InlineData("Identity(Stop()) || flag", false)]
    [InlineData("match flag { true => Stop(); false => false }", true)]
    [InlineData("match flag { true => Stop(); false => Stop() }", false)]
    public void ReachabilityDependsOnWhichOperandsMustRun(string expression, bool reachable)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            class Gate {
                static func Stop() -> ! { throw InvalidOperationException("closed") }
                static func Identity(value: bool) -> bool => value
                static func Read(flag: bool) -> bool {
                    let result: bool = ({{expression}})
                    return result
                }
            }
            """);
        var compilation = Compilation.Create("never-flow", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));
        var declaration = tree.GetRoot().DescendantNodes().OfType<LocalDeclarationStatementSyntax>().Single();
        var flow = compilation.GetSemanticModel(tree).AnalyzeControlFlow(declaration);
        Assert.True(flow.Succeeded);
        Assert.Equal(reachable, flow.EndPointIsReachable);
    }

    [Theory]
    [InlineData("int", "!", "Ok(let n) => n", false)]
    [InlineData("!", "int", "Failure(let n) => n", false)]
    [InlineData("int", "int", "Ok(let n) => n", true)]
    [InlineData("int", "System.Optional<!>", "Ok(let n) => n", true)]
    public void MatchCoverageUsesConstructedCasePayloads(string output, string error, string arms, bool missing)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Result.*
            class Reader {
                static func Read(value: Result<{{output}}, {{error}}>) -> int {
                    return match value { {{arms}} }
                }
            }
            """);
        var compilation = Compilation.Create("never-match", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (missing)
            Assert.True(errors.Length == 1 && errors[0].Id == "RAV2100", string.Join(Environment.NewLine, errors.Select(d => d.ToString())));
        else
            Assert.Empty(errors);
    }

    [Theory]
    [InlineData("{ }")]
    [InlineData("{ return }")]
    [InlineData("=> 1")]
    [InlineData("=> null")]
    [InlineData("=> default")]
    public void ReturningNormallyIsRejected(string body)
    {
        var tree = SyntaxTree.ParseText("class Gate { static func Stop() -> ! " + body + " }");
        var compilation = Compilation.Create("never-invalid", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id is "RAV1503" or "RAV0175");
    }
}

[Trait("Target", "Shared")]
public sealed class NeverTypeFactsTests
{
    [Theory]
    [InlineData("System.Runtime", "System", true)]
    [InlineData("Raven.Core", "Raven", true)]
    [InlineData("System.Runtime", "Raven", false)]
    [InlineData("Raven.Core", "System", false)]
    [InlineData("Other", "Raven", false)]
    public void OnlyCanonicalMarkersAreBottomTypes(string assembly, string ns, bool expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            namespace {{ns}}
            public class Never { }
            public class Never<T> { }
            public class Outer {
                public class Never { }
            }
            """);
        var compilation = Compilation.Create(assembly, [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var types = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Select(declaration => Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration))).ToArray();
        Assert.Equal(4, types.Length);
        Assert.Equal(expected, types[0].IsNever());
        Assert.All(types.Skip(1), type => Assert.False(type.IsNever()));
        Assert.False(NeverTypeFacts.IsNever(null));
    }
}
