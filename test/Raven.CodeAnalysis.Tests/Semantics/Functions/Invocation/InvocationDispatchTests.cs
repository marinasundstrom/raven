using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class InvocationDispatchTests : CompilationTestBase
{
    [Theory]
    [InlineData(false, "42", "Numbers")]
    [InlineData(true, "42", "Numbers")]
    [InlineData(false, "\"hello\"", "Strings")]
    [InlineData(true, "\"hello\"", "Strings")]
    public void NamespaceOverloads_ReceiverBelongsToSelectedMethod(bool reverse, string argument, string expected)
    {
        var (binder, syntax, receiver) = NamespaceCall(argument, reverse);
        var bound = Assert.IsType<BoundInvocationExpression>(InvocationDispatch.Bind(binder, receiver, "Read", syntax));
        var owner = Assert.IsType<BoundTypeExpression>(bound.Receiver);
        Assert.Equal(expected, owner.TypeSymbol.Name);
        Assert.Same(bound.Method.ContainingType, owner.TypeSymbol);
    }

    [Fact]
    public void NamespaceOverloads_FailedArgumentKeepsBothProviderCandidates()
    {
        var (binder, syntax, receiver) = NamespaceCall("missing", false);
        var error = Assert.IsType<BoundErrorExpression>(InvocationDispatch.Bind(binder, receiver, "Read", syntax));
        Assert.Equal(BoundExpressionReason.ArgumentBindingFailed, error.Reason);
        Assert.Equal(new[] { "Numbers", "Strings" }, error.Candidates.Select(candidate => candidate.ContainingType!.Name));
    }

    private (ProviderProbe, InvocationExpressionSyntax, BoundNamespaceExpression) NamespaceCall(string argument, bool reverse)
    {
        var (compilation, tree) = CreateCompilation($$"""
            class Numbers { static func Read(value: int) -> int => value }
            class Strings { static func Read(value: string) -> string => value }
            class Test { static func Run() { Read({{argument}}) } }
            """);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var parent = compilation.GetSemanticModel(tree).GetBinder(syntax);
        var owner = compilation.GetTypeByMetadataName("Test")!;
        MethodSymbol Method(string name) => compilation.GetTypeByMetadataName(name)!.GetMembers("Read").OfType<MethodSymbol>().Single();
        var numbers = Method("Numbers");
        var strings = Method("Strings");
        var binder = new ProviderProbe(owner, parent, reverse ? [strings, numbers] : [numbers, strings]);
        return (binder, syntax, new BoundNamespaceExpression(owner.ContainingNamespace!));
    }

    // Model a namespace with two distinct providers while using real source methods and overload resolution.
    private sealed class ProviderProbe(Symbol owner, Binder parent, ImmutableArray<MethodSymbol> methods)
        : BlockBinder(owner, parent), InvocationDispatchServices
    {
        ImmutableArray<MethodSymbol> InvocationDispatchServices.NamespaceMethods(NamespaceSymbol scope, string name) => methods;
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MemberCall_UsesTheSuppliedReceiverAndMatchingOverload(bool isStatic)
    {
        var argument = isStatic ? "42" : "\"hello\"";
        var (compilation, tree) = CreateCompilation($$"""
            class Sample {
                static func Read(input: int) -> int => input
                func Read(input: string) -> string => input
                static func Run(value: Sample) { Read({{argument}}) }
            }
            """);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var owner = compilation.GetTypeByMetadataName("Sample")!;
        var method = owner.GetMembers("Run").OfType<MethodSymbol>().Single();
        BoundExpression receiver = isStatic ? new BoundTypeExpression(owner) : new BoundParameterAccess(method.Parameters[0]);
        var binder = new ProviderProbe(method, compilation.GetSemanticModel(tree).GetBinder(syntax), []);
        var result = Assert.IsType<BoundInvocationExpression>(InvocationDispatch.Bind(binder, receiver, "Read", syntax));
        Assert.Same(receiver, result.Receiver);
        Assert.Equal(isStatic, result.Method.IsStatic);
        Assert.Equal(isStatic ? SpecialType.System_Int32 : SpecialType.System_String, result.Type!.SpecialType);
    }

    [Fact]
    public void StaticCall_NestedConstructorBindsTargetTypedArgument()
    {
        var (compilation, tree) = CreateCompilation("""
            enum State { Ready }
            class Outer {
                class Item(val State: State) {}
                static func Run() { Outer.Item(.Ready) }
            }
            """);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var owner = compilation.GetTypeByMetadataName("Outer")!;
        var binder = new ProviderProbe(owner, compilation.GetSemanticModel(tree).GetBinder(syntax), []);
        var creation = Assert.IsType<BoundObjectCreationExpression>(
            InvocationDispatch.Bind(binder, new BoundTypeExpression(owner), "Item", syntax));
        Assert.Equal("Item", creation.Constructor.ContainingType!.Name);
        Assert.Equal("State", Assert.Single(creation.Arguments).Type!.Name);
    }

    [Theory]
    [InlineData("42", nameof(BoundExpressionReason.None))]
    [InlineData("missing", nameof(BoundExpressionReason.ArgumentBindingFailed))]
    [InlineData("42, 43", nameof(BoundExpressionReason.OverloadResolutionFailed))]
    public void DelegateInvocation_PreservesReceiverAndFailureKind(string argument, string expected)
    {
        var (compilation, tree) = CreateCompilation($$"""
            delegate Callback(value: int) -> string
            class Test { static func Run(callback: Callback) { callback({{argument}}) } }
            """);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = compilation.GetTypeByMetadataName("Test")!.GetMembers("Run").OfType<MethodSymbol>().Single();
        var receiver = new BoundParameterAccess(method.Parameters[0]);
        var binder = new ProviderProbe(method, compilation.GetSemanticModel(tree).GetBinder(syntax), []);
        var result = InvocationDispatch.Bind(binder, receiver, "Invoke", syntax);
        Assert.Equal(expected, result.Reason.ToString());
        if (result.Reason == BoundExpressionReason.None)
        {
            var call = Assert.IsType<BoundInvocationExpression>(result);
            Assert.Same(receiver, call.Receiver);
            Assert.Equal(SpecialType.System_String, call.Type!.SpecialType);
        }
        else if (result.Reason == BoundExpressionReason.ArgumentBindingFailed)
        {
            var error = Assert.IsType<BoundErrorExpression>(result);
            Assert.Equal("Invoke", Assert.Single(error.Candidates).Name);
            Assert.Equal(SpecialType.System_String, error.Type!.SpecialType);
        }
    }
}
