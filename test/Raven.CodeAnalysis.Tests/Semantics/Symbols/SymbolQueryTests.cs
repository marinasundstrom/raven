using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class SymbolQueryTests : DiagnosticTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ValueAndByRefOverloadsRemainDistinct(bool isStatic, bool byRefFirst)
    {
        var modifier = isStatic ? "static " : "";
        var value = modifier + "func Read(value: int) -> int => value";
        var byRef = modifier + "func Read(ref value: int) -> int => value";
        var tree = SyntaxTree.ParseText($$"""
            class Reader {
                {{(byRefFirst ? byRef : value)}}
                {{(byRefFirst ? value : byRef)}}
            }
            """);
        var compilation = Compilation.Create("Lookup", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var reader = compilation.GetTypeByMetadataName("Reader")!;
        var query = new SymbolQuery("Read", reader, Arity: 1, IsStatic: isStatic);
        var methods = query.LookupMethods(new GlobalBinder(compilation)).ToArray();

        Assert.Equal(2, methods.Length);
        Assert.Contains(methods, m => m.Parameters[0].RefKind == RefKind.None);
        Assert.Contains(methods, m => m.Parameters[0].RefKind == RefKind.Ref);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetValueAndByRefCallsDispatchToDifferentOverloads()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Read(value: int) -> int => value + 1

                static func Read(ref value: int) -> int {
                    value = value + 2
                    return value
                }

                static func Run() -> int {
                    var value = 1
                    let first = Probe.Read(value)
                    let second = Probe.Read(ref value)
                    return first * 100 + second * 10 + value
                }
            }
            """);
        var compilation = Compilation.Create("RefOverload", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal(233, assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact, Trait("Target", "Shared")]
    public void InheritedGenericSignaturesIgnoreTypeParameterSpelling()
    {
        var tree = SyntaxTree.ParseText("""
            interface Left {
                func Map<T>(value: T) -> T
            }
            interface Right {
                func Map<U>(value: U) -> U
            }
            interface Both : Left, Right {}
            """);
        var compilation = Compilation.Create("Inherited", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var both = compilation.GetTypeByMetadataName("Both")!;
        var query = new SymbolQuery("Map", both, Arity: 1, IsStatic: false);
        Assert.Single(query.LookupMethods(new GlobalBinder(compilation)));
    }

    [Fact]
    public void CallingInstanceMethodAsStatic_ProducesDiagnostic()
    {
        string testCode =
            """
            class Foo {
                func M() {}
            }

            Foo.M();
            """;

        var verifier = CreateVerifier(testCode,
            [new DiagnosticResult(CompilerDiagnostics.MemberDoesNotContainDefinition.Id).WithSpan(5, 5, 5, 6).WithArguments("Foo", "M")]);

        verifier.Verify();
    }

    [Fact]
    public void NestedType_IsAvailableThroughConstructedTypeExpression()
    {
        string testCode =
            """
            class Foo<T>
            {
                public class Bar
                {
                    val value: T
                }
            }

            let bar = Foo<int>.Bar();
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }
}
