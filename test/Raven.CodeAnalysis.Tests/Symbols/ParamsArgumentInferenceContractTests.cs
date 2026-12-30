using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ParamsArgumentInferenceContractTests
{
    [Fact]
    public void EmptyArgumentsPreserveExistingEvidence()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(new Services(), t, value, TypeInferenceBounds.BoundKind.Exact);
        Assert.True(Infer(new Services(), Array(t), [], bounds));
        Assert.Same(value, bounds[t]);
    }

    [Fact]
    public void ExpandedArgumentsInferElementType()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(services, Array(t), [Argument(value), Argument(value)], bounds));
        Assert.Same(value, bounds[t]);
        Assert.Equal(0, services.ExpressionClassifications);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NormalFormCommitsOnlyWhenExpressionConversionSucceeds(bool acceptsCollection)
    {
        var t = Parameter("T", 0);
        var prior = Parameter("Prior", 1);
        var value = Type("Value");
        var argumentType = Array(value);
        var argument = Argument(argumentType);
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(new Services(), prior, value, TypeInferenceBounds.BoundKind.Exact);
        var services = new Services { AcceptExpression = acceptsCollection };
        Assert.True(Infer(services, Array(t), [argument], bounds));
        Assert.Same(acceptsCollection ? value : argumentType, bounds[t]);
        Assert.Same(value, bounds[prior]);
        Assert.Equal(1, services.ExpressionClassifications);
        Assert.Same(argument.Expression, services.Expression);
        Assert.Same(value, Assert.IsAssignableFrom<ArrayTypeSymbol>(services.Destination).ElementType);
    }

    [Fact]
    public void CollectionExpressionUsesElementEvidenceWithoutProvisionalObjectConversion()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var collection = new BoundCollectionExpression(Array(value), []);
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(services, Array(t), [new(collection, RefKind.None, null)], bounds));
        Assert.Same(value, bounds[t]);
        Assert.Equal(0, services.ExpressionClassifications);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SpreadsInferFromArrayOrImplementedEnumerable(bool named)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        TypeSymbol source = named ? Enumerable(value, inherited: true) : Array(value);
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(services, Array(t), [Argument(source, spread: true)], bounds));
        Assert.Same(value, bounds[t]);
        Assert.Equal(0, services.ExpressionClassifications);
    }

    [Fact]
    public void InvalidSpreadAndErrorArgumentsSupplyNoEvidence()
    {
        var t = Parameter("T", 0);
        var bounds = new TypeInferenceBounds();
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Assert.True(Infer(new Services(), Array(t), [Argument(Type("Scalar"), spread: true), Argument(error)], bounds));
        Assert.Empty(bounds);
    }

    [Fact]
    public void OrdinaryRecursiveArgumentRetainsIdentityEvidence()
    {
        var t = Parameter("T", 0);
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(new Services(), Array(t), [Argument(t), Argument(t)], bounds));
        Assert.Same(t, bounds[t]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EnumerableShapesExposeTheirElement(bool inherited)
    {
        var value = Type("Value");
        Assert.True(ParameterCollectionTypes.TryGetElementType(Enumerable(value, inherited), out var element));
        Assert.Same(value, element);
    }

    [Theory]
    [InlineData(1)]
    [InlineData(2)]
    public void ArrayRankControlsCollectionShape(int rank)
    {
        var value = Type("Value");
        Assert.Equal(rank == 1, ParameterCollectionTypes.TryGetElementType(Array(value, rank), out var element));
        if (rank == 1) Assert.Same(value, element);
        else Assert.Null(element);
    }

    [Fact]
    public void NullableCollectionAnnotationPreservesElement()
    {
        var value = Type("Value");
        var underlying = Enumerable(value, false);
        var annotated = Annotated(underlying);
        Set(annotated, "get_IsNullable", true);
        Set(annotated, "get_UnderlyingSymbol", underlying);
        Assert.True(ParameterCollectionTypes.TryGetElementType(annotated, out var element));
        Assert.Same(value, element);
    }

    [Fact]
    public void UnsupportedParameterShapeIsLeftForApplicabilityChecking()
    {
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(new Services(), Type("Scalar"), [Argument(Type("Value"), true)], bounds));
        Assert.Empty(bounds);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    [InlineData(true, false)]
    public void MetadataEnumerableRequiresItsNamespace(bool inherited, bool correctNamespace)
    {
        var value = Type("Value");
        var enumerable = Type("IEnumerable");
        Set(enumerable, "get_MetadataName", "IEnumerable`1");
        Set(enumerable, "get_ContainingNamespace", Namespace(correctNamespace ? "System.Collections.Generic" : "Other.Collections.Generic"));
        Set(enumerable, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(value));
        var collection = Type("Collection");
        Set(collection, "get_AllInterfaces", ImmutableArray.Create(enumerable));
        Assert.Equal(correctNamespace, ParameterCollectionTypes.TryGetElementType(inherited ? collection : enumerable, out var element));
        if (correctNamespace) Assert.Same(value, element);
        else Assert.Null(element);
    }

    [Fact]
    public void MalformedEnumerableArityDoesNotSupplyElement()
    {
        var enumerable = Enumerable(Type("Value"), false);
        Set(enumerable, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Assert.False(ParameterCollectionTypes.TryGetElementType(enumerable, out var element));
        Assert.Null(element);
    }

    private static bool Infer(Services services, TypeSymbol collection, BoundArgument[] arguments, TypeInferenceBounds bounds)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "values");
        Set(parameter, "get_Type", collection);
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        return ParamsArgumentInference.TryInfer(services, parameter, arguments, bounds, method);
    }

    private static BoundArgument Argument(TypeSymbol type, bool spread = false)
        => new(new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type), RefKind.None, null, IsSpread: spread);

    private static ArrayTypeSymbol Array(TypeSymbol element, int rank = 1)
        => new ArrayTypeSymbolImplementation(null, element, null, null, null, [], rank);

    private static NamedTypeSymbol Enumerable(TypeSymbol element, bool inherited)
    {
        var enumerable = Type("IEnumerable");
        Set(enumerable, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
        Set(enumerable, "get_TypeArguments", ImmutableArray.Create(element));
        if (!inherited) return enumerable;
        var collection = Type("Collection");
        Set(collection, "get_AllInterfaces", ImmutableArray.Create(enumerable));
        return collection;
    }

    private static TypeParameterSymbol Parameter(string name, int ordinal)
    {
        var parameter = MetadataSymbolFixture.Parameter(name, ordinal);
        Set(parameter, "get_IsValueType", false);
        Set(parameter, "get_IsReferenceType", true);
        Set(parameter, "get_IsNullable", false);
        return parameter;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_BaseType", null);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsValueType", false);
        return type;
    }

    private static NamespaceSymbol Namespace(string name)
    {
        NamespaceSymbol ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(ns, "get_IsGlobalNamespace", true);
        foreach (var part in name.Split('.'))
        {
            var child = Make<NamespaceSymbol>(SymbolKind.Namespace, part);
            Set(child, "get_ContainingNamespace", ns);
            Set(child, "get_IsGlobalNamespace", false);
            ns = child;
        }
        return ns;
    }

    private sealed class Services : ParamsInferenceServices
    {
        internal bool AcceptExpression { get; init; }
        internal int ExpressionClassifications { get; private set; }
        internal BoundExpression? Expression { get; private set; }
        internal TypeSymbol? Destination { get; private set; }

        public Conversion ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination)
        {
            ExpressionClassifications++;
            Expression = expression;
            Destination = destination;
            return AcceptExpression ? new Conversion(isImplicit: true) : Conversion.None;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new InvalidOperationException();

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) ? new Conversion(isIdentity: true, isImplicit: true) : Conversion.None;
    }
}
