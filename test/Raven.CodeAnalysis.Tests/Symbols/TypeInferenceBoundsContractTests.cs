using System.Collections;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class TypeInferenceBoundsContractTests
{
    [Fact]
    public void LaterLowerBoundCanSupplyAUniqueCommonCandidate()
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var first = Type("First");
        var second = Type("Second");
        var common = Type("Common");
        services.Implicit.Add((first, common));
        services.Implicit.Add((second, common));
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(services, parameter, first, TypeInferenceBounds.BoundKind.Lower);
        bounds.AddBound(services, parameter, second, TypeInferenceBounds.BoundKind.Lower);
        Assert.False(bounds.TryGetValue(parameter, out var unresolved));
        Assert.Null(unresolved);
        bounds.AddBound(services, parameter, common, TypeInferenceBounds.BoundKind.Lower);
        Assert.Same(common, bounds[parameter]);
        Assert.Single(bounds.Keys);
        Assert.Same(common, Assert.Single(bounds.Values));
        Assert.Equal(1, bounds.Count);
        Assert.True(bounds.ContainsKey(parameter));
        Assert.Equal(1, ((IEnumerable)bounds).Cast<object>().Count());
    }

    [Fact]
    public void ExactBoundRefinesUpperBoundAndConflictsRemoveTheSubstitution()
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        services.Implicit.Add((narrow, wide));
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(services, parameter, wide, TypeInferenceBounds.BoundKind.Upper);
        bounds.AddBound(services, parameter, narrow, TypeInferenceBounds.BoundKind.Exact);
        Assert.Same(narrow, bounds[parameter]);
        bounds.AddBound(services, parameter, wide, TypeInferenceBounds.BoundKind.Exact);
        Assert.Empty(bounds);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CopyAndReplaceKeepBoundListsIndependent(bool replace)
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var originalType = Type("Original");
        var otherType = Type("Other");
        var source = new TypeInferenceBounds();
        source.AddBound(services, parameter, originalType, TypeInferenceBounds.BoundKind.Exact);
        var copy = replace ? new TypeInferenceBounds() : new TypeInferenceBounds(source);
        if (replace) copy.ReplaceWith(source);
        copy.AddBound(services, parameter, otherType, TypeInferenceBounds.BoundKind.Exact);
        Assert.Empty(copy);
        source.AddBound(services, parameter, originalType, TypeInferenceBounds.BoundKind.Exact);
        Assert.Same(originalType, source[parameter]);
    }

    [Fact]
    public void PreserveExistingCopiesOnlyResolvedCandidates()
    {
        var services = new Services();
        var resolved = Parameter("T", 0);
        var unresolved = Parameter("U", 1);
        var first = Type("First");
        var second = Type("Second");
        var source = new TypeInferenceBounds();
        source.AddBound(services, resolved, first, TypeInferenceBounds.BoundKind.Exact);
        source.AddBound(services, unresolved, first, TypeInferenceBounds.BoundKind.Exact);
        source.AddBound(services, unresolved, second, TypeInferenceBounds.BoundKind.Exact);
        var destination = new TypeInferenceBounds();
        destination.PreserveExistingFrom(source);
        Assert.Same(first, destination[resolved]);
        destination.AddBound(services, unresolved, second, TypeInferenceBounds.BoundKind.Exact);
        Assert.Same(second, destination[unresolved]);
    }

    [Theory]
    [InlineData(0, 1)]
    [InlineData(1, 0)]
    [InlineData(2, 2)]
    public void ReversalPreservesExactBounds(int kind, int expected)
        => Assert.Equal((TypeInferenceBounds.BoundKind)expected, TypeInferenceBounds.Reverse((TypeInferenceBounds.BoundKind)kind));

    [Theory]
    [InlineData(0, true)]
    [InlineData(1, false)]
    [InlineData(2, true)]
    public void ReferenceAnnotationPolicyDistinguishesUpperFromLowerAndExact(int nullableKind, bool expectedNullable)
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var plain = Make<TypeSymbol>(SymbolKind.Type, "Reference", TypeKind.Class);
        Set(plain, "get_IsValueType", false);
        Set(plain, "get_IsReferenceType", true);
        Set(plain, "get_IsNullable", false);
        Set(plain, "get_BaseType", null);
        var nullable = Make<IAnnotatedType>(SymbolKind.Type, "Reference", TypeKind.Nullable);
        Set(nullable, "get_UnderlyingType", plain);
        Set(nullable, "get_UnderlyingSymbol", plain);
        Set(nullable, "get_IsValueType", false);
        Set(nullable, "get_IsNullable", true);
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(services, parameter, plain, TypeInferenceBounds.BoundKind.Lower);
        bounds.AddBound(services, parameter, nullable, (TypeInferenceBounds.BoundKind)nullableKind);
        Assert.Equal(expectedNullable, bounds[parameter].IsNullable);
    }

    private static TypeSymbol Type(string name)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, name, TypeKind.Struct);
        Set(type, "get_IsValueType", true);
        return type;
    }

    private sealed class Services : TypeInferenceServices
    {
        internal HashSet<(TypeSymbol Source, TypeSymbol Destination)> Implicit { get; } = new();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            return ReferenceEquals(source, destination) || Implicit.Contains((source, destination))
                ? new Conversion(isImplicit: true, isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
        }
    }
}
