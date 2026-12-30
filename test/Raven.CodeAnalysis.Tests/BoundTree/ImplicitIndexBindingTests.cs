using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ImplicitIndexBindingTests
{
    [Theory]
    [InlineData(1)]
    [InlineData(2)]
    public void AmbiguityStopsLookupAndRetainsAuthoredArgument(int request)
    {
        var host = new Services { AmbiguousRequest = request };
        var result = host.Resolve(host.Contract("Box", "Length"));
        Assert.True(result.Ambiguous);
        Assert.Null(result.Indexer);
        Assert.Same(host.Argument, Assert.Single(result.Arguments));
        Assert.Equal(request, host.Requests.Count);
        if (request == 1)
            Assert.Empty(host.Lookups);
    }

    [Fact]
    public void OrdinaryOverloadNeedsNoPatternMembers()
    {
        var host = new Services { Ordinary = true };
        var type = Named("Example", "Example.Box");
        var result = host.Resolve(type);
        Assert.Same(host.Indexer, result.Indexer);
        Assert.Null(result.GetOffset);
        Assert.Single(host.Requests);
        var access = ImplicitIndexBinding.Access(host, new BoundTypeExpression(type), type, result, host.Indexer, host.Syntax);
        Assert.Empty(access.Captures);
        Assert.Same(host.Argument, Assert.Single(access.Arguments));
    }

    [Fact]
    public void MutableLocalRetainsStorage()
    {
        var host = new Services();
        var type = host.Contract("Box", "Length");
        Set(type, "get_TypeKind", TypeKind.Struct);
        Set(type, "get_IsValueType", true);
        var local = Make<LocalSymbol>(SymbolKind.Local, "box");
        Set(local, "get_Type", type);
        var result = host.Resolve(type);
        var access = ImplicitIndexBinding.Access(host, new BoundLocalAccess(local), type, result, host.Indexer, host.Syntax);
        Assert.Same(type, access.Receiver.Type);
        Assert.Same(type, Assert.IsAssignableFrom<AddressTypeSymbol>(host.Temporaries[0]).ReferencedType);
    }

    [Fact]
    public void ConvertedReceiverUsesItsOwnLengthMember()
    {
        var host = new Services();
        var original = host.Contract("Original", "Length");
        var converted = host.Contract("Converted", "Count");
        var result = host.Resolve(original);
        ImplicitIndexBinding.Access(host, new BoundTypeExpression(converted), original, result, host.Indexer, host.Syntax);
        Assert.Equal(new[] { "Original.Length", "Index.GetOffset", "Converted.Length", "Converted.Count" }, host.Lookups);
        Assert.Same(converted, host.Temporaries[0]);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, false)]
    public void FallbackPreservesAuthoredArgumentAndReusesMembers(bool setter, bool getter)
    {
        var host = new Services();
        var type = host.Contract("Box", "Count");
        var result = host.Resolve(type, setter, getter);
        Assert.Same(host.Indexer, result.Indexer);
        Assert.Same(host.Argument, Assert.Single(result.Arguments));
        Assert.Equal(new[] { (setter, getter), (setter, getter) }, host.Requests);
        var access = ImplicitIndexBinding.Access(host, new BoundTypeExpression(type), type, result, host.Indexer, host.Syntax);
        Assert.Equal(new[] { "Box.Length", "Box.Count", "Index.GetOffset" }, host.Lookups);
        Assert.Equal(new[] { type, host.Argument.Type, host.IntegerType }, host.Temporaries);
        Assert.Same(host.IntegerType, Assert.Single(access.Arguments).Type);
    }

    [Theory]
    [InlineData(null, "Deep")]
    [InlineData("Deep", "Base")]
    public void AccessibleInheritedLengthPrecedesLocalCount(string? hidden, string expected)
    {
        var host = new Services { Hidden = hidden };
        var parent = host.Contract("Base", "Length");
        var deep = host.Contract("Deep", "Length", parent);
        var type = host.Contract("Box", "Count", parent, deep);
        Assert.Equal(expected, host.Resolve(type).LengthGetter?.Name);
    }

    [Fact]
    public void InaccessibleGetterPreventsIntegerFallback()
    {
        var host = new Services { Hidden = "Box" };
        Assert.Null(host.Resolve(host.Contract("Box", "Length")).Indexer);
        Assert.Single(host.Requests);
    }

    private sealed class Services : ImplicitIndexServices
    {
        public bool Ordinary { get; init; }
        public int AmbiguousRequest { get; init; }
        public string? Hidden { get; init; }
        public TypeSymbol IntegerType { get; } = Named("System", "System.Int32");
        public PropertySymbol Indexer { get; } = Make<PropertySymbol>(SymbolKind.Property, "Item");
        public BoundExpression Argument { get; }
        public List<(bool, bool)> Requests { get; } = [];
        public List<string> Lookups { get; } = [];
        public List<TypeSymbol> Temporaries { get; } = [];
        public ElementAccessExpressionSyntax Syntax { get; } = SyntaxTree.ParseText("let x = box[^1]")
            .GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();

        public Services()
        {
            Set(IntegerType, "get_SpecialType", SpecialType.System_Int32);
            Set(IntegerType, "get_IsValueType", true);
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "index");
            Set(parameter, "get_Type", IntegerType);
            Set(Indexer, "get_Parameters", ImmutableArray.Create(parameter));
            Set(Indexer, "get_Type", IntegerType);
            var offset = Make<MethodSymbol>(SymbolKind.Method, "GetOffset");
            Set(offset, "get_DeclaredAccessibility", Accessibility.Public);
            Set(offset, "get_IsStatic", false);
            Set(offset, "get_Parameters", ImmutableArray.Create(parameter));
            Set(offset, "get_ReturnType", IntegerType);
            var index = Named("System", "System.Index");
            Members(index, offset);
            Argument = new BoundTypeExpression(index);
        }

        public NamedTypeSymbol Contract(string name, string member, params NamedTypeSymbol[] parents)
        {
            var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Interface);
            Set(type, "get_AllInterfaces", parents.ToImmutableArray());
            Set(type, "get_IsValueType", false);
            var getter = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(getter, "get_ReturnType", IntegerType);
            var property = Make<PropertySymbol>(SymbolKind.Property, member);
            Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(property, "get_IsStatic", false);
            Set(property, "get_Type", IntegerType);
            Set(property, "get_GetMethod", getter);
            Members(type, property);
            return type;
        }

        private void Members(TypeSymbol type, Symbol member) =>
            Set(type, "GetMembers", (Func<object?[]?, object?>)(args =>
            {
                var name = (string)args![0]!;
                Lookups.Add($"{type.Name}.{name}");
                return member.Name == name ? ImmutableArray.Create(member) : ImmutableArray<Symbol>.Empty;
            }));

        public IndexerResolution Resolve(TypeSymbol type, bool setter = false, bool getter = false) =>
            ImplicitIndexBinding.Resolve(this, type, [Argument], Syntax.ArgumentList.Arguments, setter, getter);

        public IndexerResolution OrdinaryIndexer(TypeSymbol type, BoundExpression[] arguments,
            SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter)
        {
            Requests.Add((setter, getter));
            var ambiguous = Requests.Count == AmbiguousRequest;
            var match = Ordinary || ReferenceEquals(arguments[0].Type, IntegerType);
            return new IndexerResolution(!ambiguous && match ? Indexer : null, arguments, null, null, ambiguous);
        }

        public bool IsIndex(TypeSymbol type) => ReferenceEquals(type, Argument.Type);

        public bool Accessible(Symbol symbol) => symbol.Name != Hidden;

        public LocalSymbol IndexTemp(TypeSymbol type, SyntaxNode syntax)
        {
            Temporaries.Add(type);
            var local = Make<LocalSymbol>(SymbolKind.Local, "indexLocation");
            Set(local, "get_Type", type);
            return local;
        }
    }
}
