using System.Collections.Concurrent;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Binding;

public sealed class TargetTypeScopeTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void ReturnContext_HoldsGateThroughVirtualDispatchAndUnwindsOnCancellation(bool allowReturn, bool blocksOnly)
    {
        var (binder, syntax) = CreateProbe();
        Assert.Throws<OperationCanceledException>(() =>
            binder.BindExpression(syntax, allowReturn, blocksOnly));

        Assert.False(binder.GateHeld);
        Assert.True(binder.HeldDuringDispatch);
    }

    [Fact, Trait("Target", "Shared")]
    public void TargetContext_RestoresOuterFrameAfterCancelledBinding()
    {
        var (binder, syntax) = CreateProbe();
        var outer = binder.Compilation.GetSpecialType(SpecialType.System_Int32);
        var inner = binder.Compilation.GetSpecialType(SpecialType.System_Int64);
        using (binder.PushTargetType(outer))
        {
            Assert.Throws<OperationCanceledException>(() =>
                binder.BindExpressionWithTargetTypeForSemanticQuery(syntax, inner));
            Assert.True(binder.GateHeld);
            Assert.Same(inner, binder.TargetDuringDispatch);
            Assert.Same(outer, binder.Target(syntax));
        }

        Assert.False(binder.GateHeld);
        Assert.Null(binder.Target(syntax));
    }

    [Fact, Trait("Target", "Shared")]
    public void ChildBinder_InheritsOnlyTheVisibleFrameIncludingNullMasks()
    {
        var (binder, syntax) = CreateProbe();
        var target = binder.Compilation.GetSpecialType(SpecialType.System_Int32);
        ScopeProbe masked;
        ScopeProbe rooted;
        using (binder.PushTargetType(target))
        {
            using (binder.PushTargetType(null))
                masked = new ScopeProbe(binder);
            using (binder.PushTargetType(target, syntax))
                rooted = new ScopeProbe(binder);
            Assert.Null(masked.Expected(syntax));
            Assert.Null(rooted.Expected(syntax.Left));
            Assert.Same(target, binder.Expected(syntax.Left));
        }

        Assert.Same(target, rooted.Target(syntax));
        Assert.Null(rooted.Target(syntax.Left));
        Assert.Null(binder.Target(syntax));
    }

    private static (ScopeProbe Binder, InfixOperatorExpressionSyntax Syntax) CreateProbe()
    {
        var tree = SyntaxTree.ParseText("func Main() { let value = 1 + 2 }");
        var compilation = Compilation.Create("binding-scope", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var syntax = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();
        return (new ScopeProbe(compilation.GetSemanticModel(tree).GetBinder(syntax)), syntax);
    }

    private sealed class ScopeProbe(Binder parent) : BlockBinder(parent.ContainingSymbol!, parent)
    {
        public bool GateHeld => Monitor.IsEntered(_executionGate);
        public bool HeldDuringDispatch { get; private set; }
        public TypeSymbol? TargetDuringDispatch { get; private set; }

        public TypeSymbol? Target(SyntaxNode syntax) => GetScopedTargetType(syntax);

        public TypeSymbol? Expected(SyntaxNode syntax) => GetTargetType(syntax);

        public override BoundExpression BindExpression(ExpressionSyntax expression)
        {
            HeldDuringDispatch = GateHeld;
            TargetDuringDispatch = Target(expression);
            throw new OperationCanceledException();
        }
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void CollectionTarget_DoesNotLeakAcrossNestedScopesOrIntoInference(bool inferFirst)
    {
        var tree = SyntaxTree.ParseText("func Main() { let values = [1, 2] }");
        var compilation = Compilation.Create("collection-scope", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var syntax = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        var binder = Assert.IsAssignableFrom<BlockBinder>(compilation.GetSemanticModel(tree).GetBinder(syntax));
        var int32 = compilation.GetSpecialType(SpecialType.System_Int32);
        var int64 = compilation.GetSpecialType(SpecialType.System_Int64);

        if (inferFirst)
            AssertInferredList();

        using (binder.PushTargetType(compilation.CreateArrayTypeSymbol(int32), syntax))
        {
            AssertElement(SpecialType.System_Int32);
            using (binder.PushTargetType(compilation.CreateArrayTypeSymbol(int64), syntax))
                AssertElement(SpecialType.System_Int64);
            AssertElement(SpecialType.System_Int32);
        }

        AssertInferredList();

        void AssertElement(SpecialType expected)
        {
            var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(binder.BindExpression(syntax).Type);
            Assert.Equal(expected, array.ElementType.SpecialType);
        }

        void AssertInferredList()
        {
            var list = Assert.IsAssignableFrom<NamedTypeSymbol>(binder.BindExpression(syntax).Type);
            Assert.Equal("List", list.Name);
            Assert.Equal(SpecialType.System_Int32, Assert.Single(list.TypeArguments).SpecialType);
        }
    }

    [Fact]
    public void TargetTypeScope_Dispose_IsIdempotentWhenStackAlreadyUnwound()
    {
        var syntaxTree = SyntaxTree.ParseText(
            """
func Main() {
    let x = 1
}
""");

        var compilation = Compilation.Create(
            "target-type-scope-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(syntaxTree);
        var function = syntaxTree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(function.Body));
        var int32 = compilation.GetSpecialType(SpecialType.System_Int32);

        var scope = binder.PushTargetType(int32);
        binder.PushTargetType(int32).Dispose();

        var ex = Record.Exception(() => scope.Dispose());
        Assert.Null(ex);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ParenthesizedExpressionCache_DistinguishesTargetTypes(bool bindStringFirst)
    {
        var syntaxTree = SyntaxTree.ParseText(
            """
func Main() {
    let value = (default)
}
""");

        var compilation = Compilation.Create(
            "target-type-cache-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(syntaxTree);
        var parenthesized = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedExpressionSyntax>()
            .Single();
        var binder = Assert.IsAssignableFrom<BlockBinder>(model.GetBinder(parenthesized));
        var int32 = compilation.GetSpecialType(SpecialType.System_Int32);
        var @string = compilation.GetSpecialType(SpecialType.System_String);

        var firstTarget = bindStringFirst ? @string : int32;
        var secondTarget = bindStringFirst ? int32 : @string;

        BoundExpression firstExpression;
        using (binder.PushTargetType(firstTarget))
            firstExpression = binder.BindExpression(parenthesized);

        BoundExpression secondExpression;
        using (binder.PushTargetType(secondTarget))
            secondExpression = binder.BindExpression(parenthesized);

        AssertTargetType(firstExpression, bindStringFirst);
        AssertTargetType(secondExpression, !bindStringFirst);
        Assert.NotSame(firstExpression, secondExpression);

        void AssertTargetType(BoundExpression expression, bool expectString)
        {
            if (expectString)
            {
                var nullableString = Assert.IsType<NullableTypeSymbol>(expression.Type);
                Assert.Equal(SpecialType.System_String, nullableString.UnderlyingType.SpecialType);
            }
            else
            {
                Assert.True(SymbolEqualityComparer.Default.Equals(int32, expression.Type));
            }
        }
    }

    [Fact]
    public void EnsureDeclarations_IsStableUnderConcurrentCalls()
    {
        var syntaxTree = SyntaxTree.ParseText(
            """
class User(
    var Id: int,
    var Name: string
)
""");

        var compilation = Compilation.Create(
            "target-type-scope-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(syntaxTree);

        Parallel.For(0, 8, _ => model.EnsureDeclarations());

        var diagnostics = model.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id is "RAV0600" or "RAV0111");
    }

    [Fact]
    public void SemanticQueries_AreStableUnderConcurrentBinderAccess()
    {
        var syntaxTree = SyntaxTree.ParseText(
            """
func Apply(value: int, mapper: func(int) -> int) -> int {
    mapper(value)
}

func Main() {
    let result = Apply(1, func item => item + 1)
}
""");

        var compilation = Compilation.Create(
            "target-type-scope-tests",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var model = compilation.GetSemanticModel(syntaxTree);
        var root = syntaxTree.GetRoot();
        var invocation = root.DescendantNodes().OfType<InvocationExpressionSyntax>().Last();
        var lambdaParameter = root.DescendantNodes().OfType<ParameterSyntax>().Last();
        var lambdaIdentifier = root.DescendantNodes().OfType<IdentifierNameSyntax>().Last(node => node.Identifier.ValueText == "item");
        var failures = new ConcurrentQueue<Exception>();

        Parallel.For(0, 16, _ =>
        {
            try
            {
                model.GetDiagnostics();
                model.GetOperation(invocation);
                model.GetSymbolInfo(lambdaIdentifier);
                model.GetTypeInfo(lambdaIdentifier);
                model.GetFunctionExpressionParameterSymbol(lambdaParameter);
            }
            catch (Exception ex)
            {
                failures.Enqueue(ex);
            }
        });

        failures.ShouldBeEmpty();
    }
}
