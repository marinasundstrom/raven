using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class MultiFileCompilationTests : CompilationTestBase
{
    [Fact]
    [Trait("Target", "Shared")]
    public void RepeatedNestedNamespacesHaveOneSourceMemberPerLevel()
    {
        var first = SyntaxTree.ParseText("namespace Outer.Inner { class A {} }", path: "a.rvn");
        var second = SyntaxTree.ParseText("namespace Outer.Inner\nclass B {}", path: "b.rvn");
        var compilation = CreateCompilation(new[] { first, second });
        compilation.EnsureSetup();
        var inner = compilation.GetOrCreateNamespaceSymbol("Outer.Inner");
        var outer = Assert.IsAssignableFrom<NamespaceSymbol>(Assert.Single(compilation.GetSourceGlobalNamespace().GetMembers("Outer")));
        Assert.Same(inner, Assert.Single(outer.GetMembers("Inner")));
        Assert.Same(inner, compilation.GetOrCreateNamespaceSymbol("Outer.Inner"));
        Assert.Equal(new[] { first, second }, inner!.DeclaringSyntaxReferences.Select(reference => reference.SyntaxTree));
    }

    [Fact]
    public void CrossFileTypeReferences_ShouldBindWithoutErrors()
    {
        var a = SyntaxTree.ParseText("""
        namespace Sample {
            public class A {
                val b: B = B()
                val nested: B.Nested = B.Nested()
            }
        }
        """, path: "a.rav");

        var b = SyntaxTree.ParseText("""
        namespace Sample {
            public class B {
                public class Nested {
                }

                val a: A = A()
            }
        }
        """, path: "b.rav");

        var c = SyntaxTree.ParseText("""
        namespace Sample {
            public class C {
                val nested: B.Nested = B.Nested()
            }
        }
        """, path: "c.rav");

        var compilation = CreateCompilation([a, b, c], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }
}
