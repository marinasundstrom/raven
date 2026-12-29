using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IfExpressionBindingTests
{
    [Theory]
    [InlineData("if flag { \"a\" } else { return false }")]
    [InlineData("if flag { return false } else { \"a\" }")]
    [InlineData("if flag { \"a\" } else if other { \"b\" } else { return false }")]
    [InlineData("if flag { \"a\" } else { throw System.Exception() }")]
    [InlineData("if let text: string = value { text } else { return false }")]
    public void ExitingBranchDoesNotDetermineTheLocalType(string expression)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Example {
                func Test(value: object, flag: bool, other: bool) -> bool {
                    let input = {{expression}}
                    return input.Length > 0
                }
            }
            """);
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Empty(errors);
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));
        Assert.Equal(SpecialType.System_String, local.Type.SpecialType);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void EmptyBranchUsesSiblingTypeWithoutLeakingPattern(bool earlyElse, bool cached)
    {
        var services = new Services { Cached = cached };
        services.BranchLocals["item"] = (services.Outer, 2);

        var result = Bind(services, earlyElse);

        Assert.IsType<BoundIfExpression>(result);
        Assert.Equal(2, services.Branches.Count);
        var first = services.Branches[0];
        var second = services.Branches[1];
        Assert.Equal(earlyElse, first.IsElse);
        Assert.Equal(!earlyElse, second.IsElse);
        Assert.Null(first.Target);
        Assert.Same(services.Items, second.Target);
        Assert.Same(services.Inner, (earlyElse ? second : first).Local);
        Assert.Same(services.Outer, (earlyElse ? first : second).Local);
        Assert.Equal((services.Outer, 2), services.BranchLocals["item"]);
    }

    [Theory]
    [InlineData("condition", true)]
    [InlineData("condition", false)]
    [InlineData("else", true)]
    [InlineData("then", false)]
    public void CancellationRestoresLocals(string phase, bool earlyElse)
    {
        var services = new Services { CancelAt = phase };
        if (earlyElse)
            services.BranchLocals["item"] = (services.Outer, 2);

        Assert.Throws<OperationCanceledException>(() => Bind(services, earlyElse));

        if (earlyElse)
            Assert.Equal((services.Outer, 2), services.BranchLocals["item"]);
        else
            Assert.Empty(services.BranchLocals);
    }

    [Fact]
    public void ExplicitContextFlowsToBothBranchesInSourceOrder()
    {
        var services = new Services { Target = Named("A", "Example.Base") };
        var result = Bind(services, true);

        Assert.Same(services.Target, result.Type);
        Assert.Collection(services.Branches,
            branch => Assert.False(branch.IsElse),
            branch => Assert.True(branch.IsElse));
        Assert.All(services.Branches, branch => Assert.Same(services.Target, branch.Target));
        Assert.Empty(services.BranchLocals);
    }

    [Fact]
    public void ConcreteInferenceWinsOverTypeParameter()
    {
        var services = new Services();
        var parameter = Make<TypeParameterSymbol>(SymbolKind.TypeParameter, "T", TypeKind.TypeParameter);
        Assert.Same(services.Items, IfExpressionBinding.ResultType(services, services.Items, services.Items, parameter));
    }

    private static BoundExpression Bind(Services services, bool earlyElse)
    {
        var root = SyntaxTree.ParseText(earlyElse
            ? "let result = if let item: int = input { ([]) } else { fallback }"
            : "let result = if input is int item { fallback } else { [] }").GetRoot();
        var diagnostics = new DiagnosticBag();
        return earlyElse
            ? IfExpressionBinding.Bind(services, diagnostics, root.DescendantNodes().OfType<IfPatternExpressionSyntax>().Single())
            : IfExpressionBinding.Bind(services, diagnostics, root.DescendantNodes().OfType<IfExpressionSyntax>().Single());
    }

    private sealed class Services : IfExpressionServices
    {
        public Dictionary<string, (LocalSymbol Symbol, int Depth)> BranchLocals { get; } = new();
        public List<(bool IsElse, TypeSymbol? Target, LocalSymbol? Local)> Branches { get; } = [];
        public LocalSymbol Outer { get; } = Make<LocalSymbol>(SymbolKind.Local, "item");
        public LocalSymbol Inner { get; } = Make<LocalSymbol>(SymbolKind.Local, "item");
        public TypeSymbol Items { get; } = Named("A", "Example.Items");
        public TypeSymbol ErrorType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public TypeSymbol ObjectType => throw new InvalidOperationException();
        public TypeSymbol? Target { get; init; }
        public string? CancelAt { get; init; }
        public bool Cached { get; init; }

        public BoundExpression BindCondition(ExpressionSyntax syntax)
        {
            if (!Cached)
                BranchLocals["item"] = (Inner, 4);
            if (CancelAt == "condition")
                throw new OperationCanceledException();
            return new BoundIsPatternExpression(new BoundTypeExpression(Items), new BoundDiscardPattern(Items), Items);
        }

        public void RegisterCondition(BoundPattern pattern) => BranchLocals["item"] = (Inner, 4);
        public TypeSymbol? ConditionalTarget(ExpressionSyntax syntax) => Target;
        public TypeSymbol NumericType(SpecialType kind) => throw new InvalidOperationException();
        public bool CanAssign(TypeSymbol target, TypeSymbol source) => true;

        public BoundExpression BindBranch(SyntaxNode scope, ExpressionSyntax expression, TypeSymbol? target)
        {
            var isElse = scope is ElseExpressionClauseSyntax;
            Branches.Add((isElse, target, BranchLocals.GetValueOrDefault("item").Symbol));
            if (CancelAt == (isElse ? "else" : "then"))
                throw new OperationCanceledException();
            return new BoundTypeExpression(Items);
        }

        public BoundExpression ConvertBranch(TypeSymbol target, BoundExpression expression, ExpressionSyntax syntax)
            => new BoundTypeExpression(target);
    }
}
