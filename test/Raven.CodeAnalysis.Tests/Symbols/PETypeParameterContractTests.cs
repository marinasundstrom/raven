using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PETypeParameterContractTests
{
    [Theory]
    [InlineData(typeof(IEnumerable<>), VarianceKind.Out)]
    [InlineData(typeof(IComparer<>), VarianceKind.In)]
    [InlineData(typeof(List<>), VarianceKind.None)]
    public void TypeParameterRetainsIdentityVarianceAndVisitorDispatch(Type definition, VarianceKind variance)
    {
        var runtime = definition.GetGenericArguments()[0];
        var owner = MetadataSymbolFixture.Named("Contract", "Owner");
        var symbol = Create(runtime, owner, new Provider());
        Assert.Equal(runtime.Name, symbol.Name);
        Assert.Equal(0, symbol.Ordinal);
        Assert.Null(symbol.ContainingAssembly);
        Assert.Null(symbol.ContainingModule);
        Assert.Equal(variance, symbol.Variance);
        Assert.Equal(TypeParameterOwnerKind.Type, symbol.OwnerKind);
        Assert.Same(owner, symbol.DeclaringTypeParameterOwner);
        Assert.Null(symbol.DeclaringMethodParameterOwner);
        Assert.Same(runtime, symbol.GetTypeInfo());
        Assert.Same(symbol, symbol.OriginalDefinition);
        Assert.Equal(TypeKind.TypeParameter, symbol.TypeKind);
        Assert.Equal(symbol.Name, symbol.Accept(new NameVisitor()));
        var visitor = new CountingVisitor();
        symbol.Accept(visitor);
        Assert.Equal(1, visitor.Count);
        Assert.Empty(symbol.GetMembers());
        Assert.False(symbol.IsMemberDefined("Missing", out var missing));
        Assert.Null(missing);
    }

    [Theory]
    [InlineData(typeof(ReferenceConstraint<>), TypeParameterConstraintKind.ReferenceType | TypeParameterConstraintKind.Constructor)]
    [InlineData(typeof(ValueConstraint<>), TypeParameterConstraintKind.ValueType | TypeParameterConstraintKind.Constructor | TypeParameterConstraintKind.TypeConstraint)]
    [InlineData(typeof(NotNullConstraint<>), TypeParameterConstraintKind.NotNull)]
    public void ConstraintFlagsArePreserved(Type definition, TypeParameterConstraintKind expected)
    {
        var symbol = Create(definition.GetGenericArguments()[0], MetadataSymbolFixture.Named("Contract", "Owner"), new Provider());
        Assert.Equal(expected, symbol.ConstraintKind);
        Assert.Equal(expected, symbol.ConstraintKind);
        Assert.Equal((expected & TypeParameterConstraintKind.ValueType) != 0, symbol.IsValueType);
    }

    [Fact]
    public void MethodConstraintsUseReflectionContextAndCacheResolvedTypes()
    {
        var method = typeof(MethodOwner).GetMethod(nameof(MethodOwner.Select))!;
        var runtime = method.GetGenericArguments()[0];
        var owner = MetadataSymbolFixture.Make<ReflectedMethod>(SymbolKind.Method, "Select");
        MetadataSymbolFixture.Set(owner, "get_ReflectionMethodBase", method);
        var parent = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Parent", TypeKind.Interface);
        var child = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Child", TypeKind.Interface);
        MetadataSymbolFixture.Set(parent, "get_Arity", 0);
        MetadataSymbolFixture.Set(child, "get_Arity", 0);
        MetadataSymbolFixture.Set(parent, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(child, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(parent, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        MetadataSymbolFixture.Set(child, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        MetadataSymbolFixture.Set(parent, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        MetadataSymbolFixture.Set(child, "get_AllInterfaces", ImmutableArray.Create(parent));
        var provider = new Provider { ResolvedType = child };
        var symbol = Create(runtime, owner, provider);

        Assert.Equal(TypeParameterOwnerKind.Method, symbol.OwnerKind);
        Assert.Same(owner, symbol.DeclaringMethodParameterOwner);
        Assert.Null(symbol.DeclaringTypeParameterOwner);
        Assert.Equal(typeof(MethodOwner).FullName + "::Select", symbol.MetadataIdentity.OwnerIdentity);
        Assert.Equal<TypeSymbol>([child], symbol.ConstraintTypes);
        Assert.Equal<TypeSymbol>([child], symbol.ConstraintTypes);
        Assert.Equal(1, provider.ResolutionCount);
        Assert.Same(method, provider.Context);
        Assert.Equal<NamedTypeSymbol>([child], symbol.Interfaces);
        Assert.Equal<NamedTypeSymbol>([child, parent], symbol.AllInterfaces);
    }

    [Fact]
    public void MissingConstraintResolutionIsOmittedAndCached()
    {
        var runtime = typeof(MethodOwner).GetMethod(nameof(MethodOwner.Select))!.GetGenericArguments()[0];
        var provider = new Provider();
        var owner = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Select");
        var symbol = Create(runtime, owner, provider);
        Assert.Empty(symbol.ConstraintTypes);
        Assert.Empty(symbol.ConstraintTypes);
        Assert.Equal(1, provider.ResolutionCount);
        Assert.Empty(symbol.GetAttributes());
        Assert.Empty(symbol.GetAttributes());
    }

    [Fact]
    public void NonParameterInputIsRejected()
    {
        Assert.Throws<ArgumentException>(() => Create(typeof(int), MetadataSymbolFixture.Named("Contract", "Owner"), new Provider()));
    }

    private static PETypeParameterSymbol Create(Type runtime, Symbol owner, Provider provider)
        => new(runtime, owner, owner as NamedTypeSymbol, null, [], provider);

    internal interface ReflectedMethod : MethodSymbol, ReflectionMethodSymbol { }

    private sealed class NameVisitor : SymbolVisitor<string>
    {
        public override string VisitTypeParameter(TypeParameterSymbol symbol) => symbol.Name;
    }

    private sealed class CountingVisitor : SymbolVisitor
    {
        public int Count { get; private set; }
        public override void VisitTypeParameter(TypeParameterSymbol symbol) => Count++;
    }

    private sealed class Provider : ReflectionGenericParameterTypeProvider
    {
        public TypeSymbol? ResolvedType { get; init; }
        public int ResolutionCount { get; private set; }
        public MethodBase? Context { get; private set; }
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => null;
        public TypeSymbol? ResolveType(Type type) => null;
        public TypeSymbol? ResolveType(Type type, MethodBase? methodContext)
        {
            ResolutionCount++;
            Context = methodContext;
            return ResolvedType;
        }
    }

    private sealed class ReferenceConstraint<T> where T : class, new() { }
    private sealed class ValueConstraint<T> where T : struct { }
    private sealed class NotNullConstraint<T> where T : notnull { }
    private sealed class MethodOwner
    {
        public static void Select<T>() where T : IDisposable { }
    }
}
