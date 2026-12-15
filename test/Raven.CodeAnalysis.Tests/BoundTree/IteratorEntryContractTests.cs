using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorEntryContractTests
{
    private sealed class Services : IteratorLoopLoweringContractTests.BodyServices, IteratorLoweringServices
    {
        private readonly Compilation _compilation = Compilation.Create("IteratorEntry");
        private readonly StateMachineServices _symbols = IteratorLoopLoweringContractTests.IteratorServices();
        public AsyncReturnTypeServices ReturnTypes { get; } = Make<AsyncReturnTypeServices>(SymbolKind.Namespace, "Returns");
        internal NamedTypeSymbol Result => _symbols.GetSpecialType(SpecialType.System_Collections_IEnumerator);
        internal int Creations { get; private set; }

        internal Services() : base(false)
        {
            Set(ReturnTypes, "get_ErrorTypeSymbol", _symbols.ErrorTypeSymbol);
            Set(ReturnTypes, "GetSpecialType", _symbols.GetSpecialType(SpecialType.System_Object));
        }

        public SynthesizedIteratorTypeSymbol CreateIterator(MethodSymbol method, IteratorSignature signature, TypeSymbol? selfType)
        {
            Creations++;
            return _compilation.CreateIteratorStateMachine(_symbols, method, signature.Kind, signature.ElementType, selfType);
        }
    }

    [Fact]
    public void ReboundIteratorFactoryReadsTheCurrentParameterAndReusesTheBody()
    {
        var services = new Services();
        var result = services.Result;
        var element = services.ReturnTypes.GetSpecialType(SpecialType.System_Object);
        var declaration = SyntaxTree.ParseText("func Values(value: object) {}").GetRoot().Members.Single().GetReference();
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        SourceMethodSymbol Bind(string name)
        {
            var method = new SourceMethodSymbol(name, result, [], root, null, null, [], [declaration], isStatic: true);
            method.SetParameters([new SourceParameterSymbol("value", element, method, null, null, [], [])]);
            return method;
        }

        BoundBlockStatement Rewrite(SourceMethodSymbol method)
        {
            var value = new BoundParameterAccess(method.Parameters[0]);
            var body = new BoundBlockStatement([new BoundYieldStatement(value, element, IteratorMethodKind.Enumerator)]);
            return IteratorLowerer.Rewrite(services, method, body);
        }

        var original = Bind("Values");
        Rewrite(original);
        var rebound = Bind("Rebound");
        var factory = Rewrite(rebound);
        var machine = original.IteratorStateMachine!;
        Assert.Same(machine, rebound.IteratorStateMachine);
        Assert.Equal(1, services.Preparations);
        var assignment = Assert.IsType<BoundAssignmentStatement>(factory.Statements.ElementAt(1));
        var store = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
        Assert.Same(Assert.Single(machine.ParameterFields), store.Field);
        Assert.Same(rebound.Parameters[0], Assert.IsType<BoundParameterAccess>(store.Right).Parameter);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RewritingReusesPreparedMachineAndClassifiesReturnType(bool useLambda)
    {
        var services = new Services();
        var result = services.Result;
        var method = new SourceMethodSymbol("Values", result, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true);
        var lambda = new SourceLambdaSymbol([], result, method);
        var element = services.ReturnTypes.GetSpecialType(SpecialType.System_Object);
        var body = new BoundBlockStatement([new BoundYieldStatement(new BoundDefaultValueExpression(element), element, IteratorMethodKind.Enumerator)]);
        Assert.True(useLambda ? IteratorLowerer.ShouldRewrite(lambda, body) : IteratorLowerer.ShouldRewrite(method, body));

        BoundBlockStatement Rewrite() => useLambda
            ? IteratorLowerer.Rewrite(services, lambda, body)
            : IteratorLowerer.Rewrite(services, method, body);
        var factory = Rewrite();
        var machine = useLambda ? lambda.IteratorStateMachine : method.IteratorStateMachine;
        Assert.NotNull(machine);
        Assert.Same(body, machine.OriginalBody);
        Assert.Equal(IteratorMethodKind.Enumerator, machine.IteratorKind);
        Assert.Same(element, machine.ElementType);
        Assert.False(IteratorAnalysis.ContainsYield(factory));
        Assert.IsType<BoundReturnStatement>(factory.Statements.Last());
        Rewrite();
        if (useLambda)
        {
            // The emitter can select a shared closure after the initial lowering.
            IteratorLowerer.Rewrite(services, lambda, body, Named("Core", "Closure"));
            IteratorLowerer.Rewrite(services, lambda, body, Named("Core", "SharedClosure"));
        }
        Assert.Same(machine, useLambda ? lambda.IteratorStateMachine : method.IteratorStateMachine);
        Assert.Equal(1, services.Creations);
        Assert.Equal(1, services.Preparations);
    }

    [Fact]
    public void NonIteratorReturnLeavesMethodAndLambdaUnchanged()
    {
        var services = new Services();
        var result = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        var method = new SourceMethodSymbol("Values", result, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true);
        var lambda = new SourceLambdaSymbol([], result, method);
        var body = new BoundBlockStatement([]);
        Assert.False(IteratorLowerer.ShouldRewrite(method, body));
        Assert.False(IteratorLowerer.ShouldRewrite(lambda, body));
        Assert.Same(body, IteratorLowerer.Rewrite(services, method, body));
        Assert.Same(body, IteratorLowerer.Rewrite(services, lambda, body));
        Assert.False(method.IsIterator);
        Assert.False(lambda.IsIterator);
        Assert.Equal(0, services.Creations);
    }
}
