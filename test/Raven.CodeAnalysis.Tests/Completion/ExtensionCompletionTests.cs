using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class ExtensionCompletionTests
{
    [Theory]
    [InlineData("Inc", ExtensionMemberKinds.InstanceMethods, "Increment()")]
    [InlineData("Tot", ExtensionMemberKinds.InstanceProperties, "Total")]
    [InlineData("Tot", ExtensionMemberKinds.InstanceMethods, null)]
    [InlineData("Hidden", ExtensionMemberKinds.All, null, false)]
    [InlineData("Hidden", ExtensionMemberKinds.All, "Hidden()", true)]
    [InlineData("", ExtensionMemberKinds.None, null)]
    public void LookupAndInsertionRespectScopeAndKind(string prefix, ExtensionMemberKinds kinds, string? expected, bool sameFile = false)
    {
        var tree = SyntaxTree.ParseText("""
            class Counter { }
            extension CounterExtensions for Counter {
                func Increment() -> int { return 1 }
                val Total: int { get { return 42; } }
            }
            """, path: "counter.rvn");
        var local = SyntaxTree.ParseText("""
            fileprivate extension LocalExtensions for Counter {
                func Hidden() -> int { return 2 }
            }
            """, path: "local.rvn");
        var compilation = Compilation.Create("test", [tree, local],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var context = sameFile ? local : tree;
        var model = compilation.GetSemanticModel(context);
        var root = context.GetRoot();
        var receiver = compilation.GetTypeByMetadataName("Counter")!;
        var binder = model.GetBinder(root);
        var members = ExtensionCompletion.Lookup(model, root, receiver, prefix, kinds);
        var span = new TextSpan(5, prefix.Length);
        var site = new ValueCompletion(prefix, span, false, false);
        var seen = new HashSet<string>();
        var items = new List<CompletionItem>();
        ExtensionCompletion.AddItems(members, binder, site, seen, items);
        ExtensionCompletion.AddItems(members, binder, site, seen, items);

        if (expected is null)
        {
            Assert.Empty(items);
            return;
        }

        var item = Assert.Single(items);
        Assert.Equal(expected, item.InsertionText);
        Assert.Equal(span, item.ReplacementSpan);
    }
}
