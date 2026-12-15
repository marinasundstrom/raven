using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class IncrementalInitializationContractTests
{
    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("Panic", true)]
    [InlineData("Abort", false)]
    [InlineData(null, false)]
    public void NeoClrFailureContractControlsDiagnosticReuse(string? function, bool expected)
    {
        var options = CompilationOptions.NeoCLR;
        var previous = options.WithRuntimeFailureContract(new RuntimeFailureContract("Core"));
        var current = options.WithRuntimeFailureContract(function is null ? null : new RuntimeFailureContract("Core", "System", function));
        AssertReuse(previous, current, expected);
    }

    [Fact, Trait("Target", "Shared")]
    public void BindingOptionChangesPreventReuse()
    {
        var before = new CompilationOptions(OutputKind.ConsoleApplication);
        AssertReuse(before, before.WithAllowArrayCovariance(!before.AllowArrayCovariance), false);
        AssertReuse(before, before.WithEnableIsNotNullNarrowing(!before.EnableIsNotNullNarrowing), false);
        AssertReuse(before, before.WithAllowNullableValueTypes(!before.AllowNullableValueTypes), false);
        AssertReuse(before, before.WithTargetCoreAssemblyName("Other.Core"), false);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void SwitchingFromDotNetToNeoClrCannotTransferDiagnostics()
    {
        var before = CompilationOptions.DotNet;
        AssertReuse(before, before.WithTargetPlatform(TargetPlatform.NeoCLR), false);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void RecoveryAndDeclarationChangesHaveDistinctReuseBoundaries(bool fullRebind, bool block)
    {
        var stable = SyntaxTree.ParseText("class C { func Run() {} }");
        var old = SyntaxTree.ParseText("class D { func Work() {} }");
        var updated = SyntaxTree.ParseText("class D { func Work() { let x = 1 } }");
        var stableMethod = stable.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var changedMethod = updated.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var owner = new Compilation.ExecutableOwnerDescriptor(changedMethod.Span, changedMethod.Kind);
        var previous = Compilation.Create("Previous", [stable, old]);
        var current = Compilation.Create("Current", [stable, updated]);
        previous.StoreSemanticDiagnosticDescriptors(stableMethod, []);
        previous.StoreExecutableOwnerDescriptor(stableMethod, new(stableMethod.Span, stableMethod.Kind));
        var changes = ImmutableDictionary<Compilation.ExecutableOwnerDescriptor, Compilation.OwnerRelativeTextChange>.Empty;
        var changed = new Compilation.IncrementalChangedSyntaxTree(updated, old, [owner], [], changes, block, fullRebind);
        var reuse = current.TransferIncrementalStateFrom(previous, new([stable], [changed]));

        Assert.Equal(fullRebind ? Compilation.IncrementalReuse.MetadataOnly : Compilation.IncrementalReuse.Incremental, reuse);
        Assert.Equal(!fullRebind, current.IsChangedExecutableOwner(changedMethod));
        Assert.Equal(!fullRebind, current.TryGetExecutableOwnerDescriptor(stableMethod, out _));
        Assert.Equal(!fullRebind && !block, current.HasTransferredSemanticDiagnosticsForTesting(stableMethod));
        Assert.Equal(block, current.IsSemanticDiagnosticTransferBlocked(stable));
        Assert.Equal(block, current.IsSemanticDiagnosticTransferBlocked(updated));
    }

    private static void AssertReuse(CompilationOptions before, CompilationOptions after, bool expected)
    {
        var tree = SyntaxTree.ParseText("class C { func Run() {} }");
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var previous = Compilation.Create("Previous", [tree], before);
        previous.StoreSemanticDiagnosticDescriptors(method, []);
        var current = Compilation.Create("Current", [tree], after);
        var reuse = current.TransferIncrementalStateFrom(previous, new([tree], []));
        Assert.Equal(expected ? Compilation.IncrementalReuse.Incremental : Compilation.IncrementalReuse.None, reuse);
        Assert.Equal(expected, current.HasTransferredSemanticDiagnosticsForTesting(method));
    }
}
