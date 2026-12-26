using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class CallbackOverloadInferenceTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("1", "NumberBox")]
    [InlineData("\"text\"", "TextBox")]
    public void AvailableReceiver_CachesSelectedOverloadAndAllCandidates(string argument, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            class NumberBox { func Read() -> int => 1 }
            class TextBox { func Read() -> string => "text" }
            static class Runner {
                static func Pick(x: int) -> NumberBox => NumberBox()
                static func Pick(x: string) -> TextBox => TextBox()
            }
            func Main() -> unit { let result = Runner.Pick({{argument}}).Read() }
            """);
        var compilation = Compilation.Create("ReceiverOverloads", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString().EndsWith(".Read", StringComparison.Ordinal));
        var receiver = Assert.IsType<InvocationExpressionSyntax>(((MemberAccessExpressionSyntax)call.Expression).Expression);
        // Extension lookup needs the receiver type even when Read is an instance method.
        Assert.False(model.TryGetAvailableExtensionInvocationCandidates(call, out _));
        Assert.True(model.TryGetCachedSymbolInfo(receiver, out var info));
        Assert.Equal(expected, Assert.IsAssignableFrom<MethodSymbol>(info.Symbol).ReturnType.Name);
        Assert.Equal(2, info.CandidateSymbols.Length);
        Assert.Contains(info.Symbol, info.CandidateSymbols);
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        Assert.Equal(expected, Assert.Single(candidates).ContainingType?.Name);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void AvailableReturnType_PrefersExactMatchOverLowerScoringTie(bool exactFirst)
    {
        const string exact = "static func Pick(x: int) -> bool => true";
        var tree = SyntaxTree.ParseText($$"""
            static class Runner {
                {{(exactFirst ? exact : "")}}
                static func Pick(x: long) -> string => "long"
                static func Pick(x: double) -> int => 0
                {{(exactFirst ? "" : exact)}}
            }
            func Main() -> unit { let result = Runner.Pick(1) }
            """);
        var compilation = Compilation.Create("AvailableOverloads", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableTypeInfo(call, out var info));
        Assert.Equal(SpecialType.System_Boolean, info.Type?.SpecialType);
        Assert.Equal(SpecialType.System_Boolean, model.GetTypeInfo(call).Type?.SpecialType);
    }

    [Fact, Trait("Target", "Shared")]
    public void AvailableReturnType_DoesNotMergeUnrelatedTypesWithTheSameName()
    {
        var tree = SyntaxTree.ParseText("""
            namespace Left { class Item {} }
            namespace Right { class Item {} }
            static class Runner {
                static func Pick(x: int, y: long) -> Left.Item => Left.Item()
                static func Pick(x: long, y: int) -> Right.Item => Right.Item()
            }
            func Main() -> unit { let result = Runner.Pick(1, 1) }
            """);
        var compilation = Compilation.Create("DistinctOverloads", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Last();
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        Assert.Equal(2, candidates.Length);
        Assert.False(model.TryGetAvailableTypeInfo(call, out _));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void GenericCallbackResultIsPreservedAcrossQueryOrder(bool bindFirst, bool queryAvailableFirst)
    {
        const string source = """
            class Box<T> { }
            static class Runner {
                static func Run(callback: () -> unit) -> Box<unit> => Box<unit>()
                static func Run<T>(callback: () -> T) -> Box<T> => Box<T>()
                static func Run<T>(callback: () -> Box<T>) -> Box<T> => Box<T>()
            }
            func Main() -> unit {
                let operation = Runner.Run(() => 41)
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("CallbackInference", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initializer = declaration.Initializer!.Value;
        if (bindFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        if (queryAvailableFirst && model.TryGetAvailableTypeInfo(initializer, out var available))
            AssertIntResult(available.Type!);
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declaration));
        AssertIntResult(local.Type);
        AssertIntResult(model.GetTypeInfo(initializer).Type!);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static void AssertIntResult(TypeSymbol type)
    {
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(type);
        Assert.Equal("Box", named.Name);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(named.TypeArguments).SpecialType);
    }
}
