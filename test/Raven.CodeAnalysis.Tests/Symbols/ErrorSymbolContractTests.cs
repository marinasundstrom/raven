using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ErrorSymbolContractTests
{
    [Fact]
    public void RecoveryTypePreservesIdentityAndHasAnEmptyMemberSurface()
    {
        var owner = Make<NamespaceSymbol>(SymbolKind.Namespace, "Owner");
        var error = new ErrorTypeSymbolImplementation("Missing", owner, [], []);
        Assert.Equal("Missing", error.Name);
        Assert.Same(owner, error.ContainingSymbol);
        Assert.Equal(SymbolKind.ErrorType, error.Kind);
        Assert.Equal(TypeKind.Error, error.TypeKind);
        Assert.Equal("type", error.Accept(new RecoveryVisitor()));
        Assert.Same(error, error.Construct());
        Assert.Same(error, error.Construct(error));
        Assert.Same(error, error.OriginalDefinition);
        Assert.Same(error, error.ConstructedFrom);
        Assert.NotEqual(error, new ErrorTypeSymbolImplementation("Missing", owner, [], []));
        Assert.True(error.IsClosed);
        Assert.True(error.IsType);
        Assert.False(error.IsNamespace);
        Assert.False(error.IsGenericType);
        Assert.False(error.IsUnboundGenericType);
        Assert.False(error.IsAbstract);
        Assert.Equal(0, error.Arity);
        Assert.Equal(SpecialType.None, error.SpecialType);
        Assert.Null(error.BaseType);
        Assert.Null(error.UnderlyingTupleType);
        Assert.Null(error.StaticConstructor);
        Assert.Empty(error.Constructors);
        Assert.Empty(error.InstanceConstructors);
        Assert.Empty(error.TypeArguments);
        Assert.Empty(error.TypeParameters);
        Assert.Empty(error.Interfaces);
        Assert.Empty(error.AllInterfaces);
        Assert.Empty(error.TupleElements);
        Assert.Empty(error.GetMembers());
        Assert.Empty(error.GetMembers("Missing"));
        Assert.Null(error.LookupType("Missing"));
        Assert.False(error.IsMemberDefined("Missing", out var member));
        Assert.Null(member);
    }

    [Fact]
    public void ErrorSymbolRetainsSourceIdentity()
    {
        var owner = Make<NamespaceSymbol>(SymbolKind.Namespace, "Owner");
        var error = new ErrorSymbolImplementation("Missing", owner, [], []);
        Assert.IsAssignableFrom<ErrorSymbol>(error);
        Assert.Equal(SymbolKind.Error, error.Kind);
        Assert.Equal("symbol", error.Accept(new RecoveryVisitor()));
        Assert.Equal("Missing", error.Name);
        Assert.Same(owner, error.ContainingSymbol);
        Assert.Empty(error.Locations);
        Assert.Empty(error.DeclaringSyntaxReferences);
        Assert.NotEqual(error, new ErrorSymbolImplementation("Missing", owner, [], []));
    }

    private sealed class RecoveryVisitor : SymbolVisitor<string>
    {
        public override string VisitError(ErrorSymbol symbol) => "symbol";

        public override string VisitErrorType(ErrorTypeSymbol symbol) => "type";
    }

    [Fact]
    public void InvalidTupleMetadataRetainsItsRecoveryMarker()
    {
        var owner = Make<NamespaceSymbol>(SymbolKind.Namespace, "Owner");
        var error = new UnsupportedTupleSignatureType(owner);
        Assert.IsAssignableFrom<ErrorTypeSymbol>(error);
        Assert.Equal("invalid tuple name metadata", error.Name);
        Assert.Same(owner, error.ContainingSymbol);
        Assert.Same(error, error.Construct(error));
        Assert.Equal(TypeKind.Error, error.TypeKind);
        Assert.Equal("type", error.Accept(new RecoveryVisitor()));
    }
}
