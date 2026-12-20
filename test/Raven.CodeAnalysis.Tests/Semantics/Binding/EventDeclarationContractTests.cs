using System;
using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class EventDeclarationContractTests
{
    private static Compilation CreatePartialEvent(bool implementationFirst)
    {
        var definition = SyntaxTree.ParseText("""
            partial class Publisher {
                partial event Changed: System.Action;
            }
            """);
        var implementation = SyntaxTree.ParseText("""
            partial class Publisher {
                partial event Changed: System.Action {
                    add { value() }
                    remove { value() }
                }
            }
            """);
        SyntaxTree[] trees = implementationFirst ? [implementation, definition] : [definition, implementation];
        return Compilation.Create("PartialEvents", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void PartialEventUsesOneCustomAccessorPair(bool implementationFirst)
    {
        var compilation = CreatePartialEvent(implementationFirst);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        SourceEventSymbol? first = null;
        foreach (var tree in compilation.SyntaxTrees)
        {
            var model = compilation.GetSemanticModel(tree);
            var syntax = tree.GetRoot().DescendantNodes().OfType<EventDeclarationSyntax>().Single();
            var symbol = Assert.IsType<SourceEventSymbol>(model.GetDeclaredSymbol(syntax));
            first ??= symbol;
            Assert.Same(first, symbol);
            Assert.Null(symbol.BackingField);
            Assert.Empty(symbol.ContainingType!.GetMembers("<Changed>k__BackingField"));
            Assert.Equal(2, symbol.DeclaringSyntaxReferences.Length);
            if (syntax.AccessorList is not { } list)
                continue;

            foreach (var accessor in list.Accessors)
            {
                var method = accessor.Kind == SyntaxKind.AddAccessorDeclaration ? symbol.AddMethod : symbol.RemoveMethod;
                Assert.NotNull(method);
                Assert.Same(method, model.GetDeclaredSymbol(accessor));
                Assert.Same(symbol, method!.ContainingSymbol);
                Assert.Same(method, Assert.Single(method.Parameters).ContainingSymbol);
                Assert.Same(tree, method.DeclaringSyntaxReferences[0].SyntaxTree);
            }
        }
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void PartialEventDispatchesCustomAccessorsWithoutSynthesizedStorage(bool implementationFirst)
    {
        var compilation = CreatePartialEvent(implementationFirst);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var type = loaded.Assembly.GetType("Publisher", throwOnError: true)!;
        var publisher = Activator.CreateInstance(type)!;
        var changed = type.GetEvent("Changed")!;
        var count = 0;
        Action handler = () => count++;
        changed.AddEventHandler(publisher, handler);
        Assert.Equal(1, count);
        changed.RemoveEventHandler(publisher, handler);
        Assert.Equal(2, count);
        Assert.Empty(type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("private", "", false, false)]
    [InlineData("public", "", true, false)]
    [InlineData("public", "override", false, true)]
    [InlineData("virtual", "override", false, false)]
    public void EventHidingAndOverrideDiagnosticsAreDistinct(string inherited, string declared, bool hides, bool invalidOverride)
    {
        var tree = SyntaxTree.ParseText($$"""
            open class Parent { {{inherited}} event Changed: System.Action; }
            class Child : Parent { {{declared}} event Changed: System.Action; }
            """);
        var compilation = Compilation.Create("EventInheritance", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Equal(hides ? 1 : 0, diagnostics.Count(d => d.Descriptor.Id == "RAV0331"));
        Assert.Equal(invalidOverride ? 1 : 0, diagnostics.Count(d => d.Descriptor.Id == "RAV0307"));
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error && d.Descriptor.Id != "RAV0307");
    }
}
