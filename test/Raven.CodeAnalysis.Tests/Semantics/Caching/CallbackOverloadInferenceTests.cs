using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class CallbackOverloadInferenceTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void InvocationSymbolInfo_PreservesApplicableOverloadAcrossConstraintOrder(bool validFirst)
    {
        const string valid = "static func Pick<T>(x: T) -> int where T: struct => 1";
        const string rejected = "static func Pick<T>(x: object) -> string where T: class => \"rejected\"";
        var tree = SyntaxTree.ParseText($$"""
            static class Runner {
                {{(validFirst ? valid : rejected)}}
                {{(validFirst ? rejected : valid)}}
            }
            func Main() -> unit { let result = Runner.Pick<int>(1) }
            """);
        var compilation = Compilation.Create("ConstraintOrder", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        Assert.Equal(2, candidates.Length);
        var info = model.GetSymbolInfo(call);
        var selected = Assert.IsAssignableFrom<MethodSymbol>(info.Symbol);
        Assert.Equal(SpecialType.System_Int32, selected.ReturnType.SpecialType);
        Assert.Same(selected, Assert.Single(info.CandidateSymbols));
        var name = Assert.IsType<MemberAccessExpressionSyntax>(call.Expression).Name;
        Assert.Same(selected, model.GetSymbolInfo(name).Symbol);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("1", 2)]
    [InlineData("1, 2", 1)]
    public void AvailableExtensionCandidates_FilterByArgumentCountAcrossRepeatedQueries(string arguments, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            extension IntExtras for int {
                func Pick(x: int) -> int => self + x
                func Pick(x: int, y: int) -> int => self + x + y
            }
            func Main() -> unit { let result = (5).Pick({{arguments}}) }
            """);
        var compilation = Compilation.Create("ExtensionCandidates", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();

        Assert.True(model.TryGetAvailableExtensionInvocationCandidates(call, out var first));
        Assert.Equal(expected, first.Length);
        Assert.All(first, method => Assert.Equal("Pick", method.Name));
        Assert.True(model.TryGetAvailableExtensionInvocationCandidates(call, out var repeated));
        Assert.Equal(first.ToArray(), repeated.ToArray());
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(false, true)]
    public void AvailableFunction_ConstructsExplicitGenericCalls(bool local, bool declareFirst)
    {
        const string generic = "func Pick<T>(x: T) -> T => x";
        var tree = SyntaxTree.ParseText($$"""
            {{(local ? "" : generic)}}
            func Pick(x: int) -> bool => true
            func Test() -> unit {
                {{(local ? generic : "")}}
                let result = Pick<int>(1)
            }
            """);
        var compilation = Compilation.Create("GenericFunctions", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        if (declareFirst)
            compilation.EnsureSourceDeclarationsDeclared();

        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        var method = Assert.Single(candidates);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(method.TypeArguments).SpecialType);
        Assert.Equal(SpecialType.System_Int32, method.ReturnType.SpecialType);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.True(model.TryGetAvailableTypeInfo(call, out var info));
        Assert.Equal(SpecialType.System_Int32, info.Type?.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(call).Type?.SpecialType);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void AvailableFunction_PreservesDistinctScopedDeclarations(bool declareFirst)
    {
        var tree = SyntaxTree.ParseText("""
            func Pick(x: int) -> bool => true
            func Test() -> unit {
                func Pick(x: int) -> string => "local"
                let result = Pick(1)
            }
            """);
        var compilation = Compilation.Create("ScopedFunctions", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        if (declareFirst)
            compilation.EnsureSourceDeclarationsDeclared();

        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        Assert.Equal(2, candidates.Length);
        Assert.Contains(candidates, method => method.ReturnType.SpecialType == SpecialType.System_String);
        Assert.Contains(candidates, method => method.ReturnType.SpecialType == SpecialType.System_Boolean);
        Assert.False(model.TryGetAvailableTypeInfo(call, out _));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == CompilerDiagnostics.CallIsAmbiguous.Id);
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var boundCandidates));
        Assert.Equal(2, boundCandidates.Length);
        Assert.False(model.TryGetAvailableTypeInfo(call, out _));
        Assert.Equal(TypeKind.Error, model.GetTypeInfo(call).Type?.TypeKind);
    }

    [Fact, Trait("Target", "Shared")]
    public void AvailableCallback_LeavesConflictingConversionResultsForFullBinding()
    {
        var tree = SyntaxTree.ParseText("""
            extension IntExtras for int {
                func Apply<T>(transform: (int) -> T) -> T => transform(self)
            }
            func Select(x: double) -> string => "hello"
            func Select(x: long) -> bool => true
            func Test() -> unit { let result = 5 |> Apply(Select) }
            """);
        var compilation = Compilation.Create("CallbackConversions", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var pipe = Assert.IsType<InfixOperatorExpressionSyntax>(declaration.Initializer!.Value);
        Assert.False(model.TryGetAvailableTypeInfo(pipe, out _));

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.True(model.GetTypeInfo(pipe).Type?.SpecialType is SpecialType.System_String or SpecialType.System_Boolean);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void AvailableCallback_PrefersExactInputAcrossDeclarationOrders(bool methodGroup, bool exactFirst)
    {
        const string exact = "func Select(x: int) -> string => \"hello\"";
        const string wider = "func Select(x: long) -> bool => true";
        var callback = methodGroup ? "Select" : "x => input.Select(x)";
        var tree = SyntaxTree.ParseText($$"""
            extension IntExtras for int {
                func Apply<T>(transform: (int) -> T) -> T => transform(self)
            }
            {{(methodGroup ? "" : "class Selector {")}}
            {{(exactFirst ? exact : wider)}}
            {{(exactFirst ? wider : exact)}}
            {{(methodGroup ? "" : "}")}}
            func Test({{(methodGroup ? "" : "input: Selector")}}) -> unit {
                let result = 5 |> Apply({{callback}})
            }
            """);
        var compilation = Compilation.Create("CallbackInputs", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var pipe = Assert.IsType<InfixOperatorExpressionSyntax>(declaration.Initializer!.Value);
        Assert.True(model.TryGetAvailableTypeInfo(pipe, out var info));
        Assert.Equal(SpecialType.System_String, info.Type?.SpecialType);
        Assert.Equal(SpecialType.System_String, Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declaration)).Type.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(SpecialType.System_String, model.GetTypeInfo(pipe).Type?.SpecialType);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("5 |> Echo(\"hello\")", SpecialType.System_String)]
    [InlineData("5 |> Echo(true)", SpecialType.System_Boolean)]
    [InlineData("input.Echo(\"hello\")", SpecialType.System_String)]
    public void AvailableExtension_InfersGenericResultFromWrittenArgument(string expression, SpecialType expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            extension IntExtras for int {
                func Echo<T>(value: T) -> T => value
            }
            func Test(input: int) -> unit { let result = {{expression}} }
            """);
        var compilation = Compilation.Create("GenericExtension", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var initializer = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().Initializer!.Value;
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.True(model.TryGetAvailableInvocationCandidates(call, out var candidates));
        var candidate = Assert.Single(candidates);
        Assert.Equal(expected, candidate.ReturnType.SpecialType);
        Assert.Equal(expected, candidate.Parameters[1].Type.SpecialType);
        Assert.True(model.TryGetAvailableTypeInfo(initializer, out var info));
        Assert.Equal(expected, info.Type?.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(expected, model.GetTypeInfo(initializer).Type?.SpecialType);
    }

    [Fact, Trait("Target", "Shared")]
    public void AvailablePipe_PrefersExactArityWithoutCompletingColdDeclarations()
    {
        var tree = SyntaxTree.ParseText("""
            extension IntExtras for int {
                func Pick(amount: int, suffix: string = "") -> string => suffix
                func Pick(amount: int) -> int => self + amount
            }
            func Main() -> unit { let result = 5 |> Pick(2) }
            """);
        var compilation = Compilation.Create("PipeArity", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        model.TryGetAvailablePipeInvocationCandidates(call, out _);
        Assert.False(compilation.SourceDeclarationsDeclared);

        compilation.EnsureSourceDeclarationsDeclared();
        Assert.True(model.TryGetAvailablePipeInvocationCandidates(call, out var candidates));
        Assert.Equal(2, candidates.Length);
        Assert.Equal(SpecialType.System_Int32, candidates[0].ReturnType.SpecialType);
        Assert.True(model.TryChooseAvailableInvocationMethodCandidate(candidates, call, out var selected));
        Assert.Equal(candidates[0], selected);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("", SpecialType.System_Int32)]
    [InlineData("2", SpecialType.System_Int32)]
    [InlineData("\"text\"", SpecialType.System_String)]
    public void AvailablePipe_ResolvesExtensionWithOptionalArgument(string argument, SpecialType expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            extension IntExtras for int {
                func Pick(amount: int = 1) -> int => self + amount
                func Pick(text: string) -> string => text
            }
            func Main() -> unit { let result = 5 |> Pick({{argument}}) }
            """);
        var compilation = Compilation.Create("PipeOverloads", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        // Available lookup must not trigger source declaration completion itself.
        compilation.EnsureSourceDeclarationsDeclared();
        var model = compilation.GetSemanticModel(tree);
        var pipe = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>()
            .Single(node => node.OperatorToken.Kind == SyntaxKind.PipeToken);
        var call = Assert.IsType<InvocationExpressionSyntax>(pipe.Right);
        Assert.True(model.TryGetAvailablePipeInvocationCandidates(call, out var candidates));
        Assert.True(model.TryChooseAvailableInvocationMethodCandidate(candidates, call, out var selected));
        Assert.Equal(expected, selected.ReturnType.SpecialType);
        Assert.True(model.TryGetAvailableTypeInfo(pipe, out var info));
        Assert.Equal(expected, info.Type?.SpecialType);
        Assert.Equal(expected, model.GetTypeInfo(pipe).Type?.SpecialType);
    }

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
