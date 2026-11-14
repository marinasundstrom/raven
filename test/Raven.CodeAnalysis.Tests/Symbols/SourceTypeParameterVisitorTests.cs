using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SourceTypeParameterVisitorTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AcceptDispatchesToTypeParameterForEitherOwner(bool methodOwner)
    {
        var parameter = Create(methodOwner);
        var visitor = new SpecializedVisitor();
        parameter.Accept(visitor);
        Assert.Same(parameter, visitor.Seen);
        Assert.Equal(0, visitor.DefaultCount);
        Assert.Equal("parameter:T", parameter.Accept(new SpecializedResultVisitor()));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnspecializedVisitorsStillReachDefaultVisit(bool methodOwner)
    {
        var parameter = Create(methodOwner);
        var visitor = new DefaultVisitor();
        parameter.Accept(visitor);
        Assert.Same(parameter, visitor.Seen);
        Assert.Equal("default:T", parameter.Accept(new DefaultResultVisitor()));
    }

    private static SourceTypeParameterSymbol Create(bool methodOwner)
    {
        Symbol owner = methodOwner
            ? MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Method")
            : MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Owner", TypeKind.Class);
        return new("T", owner, null, null, [], [], 0, TypeParameterConstraintKind.None, [], VarianceKind.None);
    }

    private sealed class SpecializedVisitor : SymbolVisitor
    {
        public TypeParameterSymbol? Seen { get; private set; }
        public int DefaultCount { get; private set; }
        public override void VisitTypeParameter(TypeParameterSymbol symbol) => Seen = symbol;
        public override void DefaultVisit(Symbol symbol) => DefaultCount++;
    }

    private sealed class SpecializedResultVisitor : SymbolVisitor<string>
    {
        public override string VisitTypeParameter(TypeParameterSymbol symbol) => "parameter:" + symbol.Name;
        public override string DefaultVisit(Symbol symbol) => "default:" + symbol.Name;
    }

    private sealed class DefaultVisitor : SymbolVisitor
    {
        public Symbol? Seen { get; private set; }
        public override void DefaultVisit(Symbol symbol) => Seen = symbol;
    }

    private sealed class DefaultResultVisitor : SymbolVisitor<string>
    {
        public override string DefaultVisit(Symbol symbol) => "default:" + symbol.Name;
    }
}
