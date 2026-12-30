using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class InvocationTypeInferenceTests : CompilationTestBase
{
    private sealed class Services : LambdaCandidateServices
    {
        public NamedTypeSymbol? NominalTarget(NamedTypeSymbol type) => null;
    }

    [Fact, Trait("Target", "Shared")]
    public void PipeCallbackRequiresAConsistentReceiverMatch()
    {
        var (compilation, _) = CreateCompilation("""
            import System.*
            interface Pair<A, B> {}
            class Projector {
                static func Pick<T>(source: Pair<T, T>, callback: Func<T, int>) -> int => 0
            }
            """);
        Assert.Empty(compilation.GetDiagnostics());
        var pair = compilation.GetTypeByMetadataName("Pair`2")!;
        var owner = compilation.GetTypeByMetadataName("Projector")!;
        var method = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(owner.GetMembers("Pick")));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);

        TypeSymbol CallbackInput(TypeSymbol source) =>
            Assert.Single(LambdaCandidates.Collect(new Services(), [method], 1, false, source, true, null, [])).TypeArguments[0];

        Assert.Same(method.TypeParameters[0], CallbackInput(pair.Construct(text, number)));
        Assert.Same(number, CallbackInput(pair.Construct(number, number)));
    }

    [Fact, Trait("Target", "Shared")]
    public void PipeHintsKeepUnmatchedInputsOpenAndCloseMatchingInputs()
    {
        var (compilation, _) = CreateCompilation("""
            interface Pair<A, B> {}
            class Projector {
                static func Pick<T>(source: Pair<T, T>, value: T) -> T => value
            }
            """);
        Assert.Empty(compilation.GetDiagnostics());
        var pair = compilation.GetTypeByMetadataName("Pair`2")!;
        var owner = compilation.GetTypeByMetadataName("Projector")!;
        var method = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(owner.GetMembers("Pick")));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);

        Assert.Same(method.Parameters[1].Type, InvocationTypeInference.ParameterType(method, 1, null, pair.Construct(text, number)));
        Assert.Same(number, InvocationTypeInference.ParameterType(method, 1, null, pair.Construct(number, number)));
    }

    [Fact, Trait("Target", "Shared")]
    public void FailedMatchLeavesEarlierArgumentsIntactAndAllowsAnotherCandidate()
    {
        var (compilation, _) = CreateCompilation("interface Pair<A, B> {}");
        Assert.Empty(compilation.GetDiagnostics());
        var pair = compilation.GetTypeByMetadataName("Pair`2")!;
        var parameter = pair.TypeParameters[0];
        var other = pair.TypeParameters[1];
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);
        var pattern = pair.Construct(parameter, parameter);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default) { [other] = text };

        Assert.False(ExtensionReceiverInference.Exact.TryUnify(pattern, pair.Construct(text, number), map));
        Assert.Single(map);
        Assert.Same(text, map[other]);
        Assert.True(ExtensionReceiverInference.Exact.TryUnify(pattern, pair.Construct(number, number), map));
        Assert.Same(number, map[parameter]);
    }

    [Fact, Trait("Target", "Shared")]
    public void DifferentArrayRanksDoNotSupplyATypeArgument()
    {
        var (compilation, _) = CreateCompilation("class Box<T> {}");
        Assert.Empty(compilation.GetDiagnostics());
        var parameter = Assert.Single(compilation.GetTypeByMetadataName("Box`1")!.TypeParameters);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);
        var pattern = compilation.CreateArrayTypeSymbol(parameter, rank: 2);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);

        Assert.False(ExtensionReceiverInference.Exact.TryUnify(pattern, compilation.CreateArrayTypeSymbol(number), map));
        Assert.Empty(map);
        Assert.True(ExtensionReceiverInference.Exact.TryUnify(pattern, compilation.CreateArrayTypeSymbol(number, rank: 2), map));
        Assert.Same(number, map[parameter]);
    }
}
