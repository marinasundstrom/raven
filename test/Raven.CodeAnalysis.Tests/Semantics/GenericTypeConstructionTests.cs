using System.Collections.Immutable;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using ConstructionServices = Raven.CodeAnalysis.GenericTypeConstructionServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class GenericTypeConstructionTests
{
    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    public void SubstitutedOwnerRetainsTheProjectedMemberRegardlessOfLocalArity(int ownerArity)
    {
        var original = Named("Library", "Outer.Middle");
        var owner = Named("Library", "Outer.Middle");
        Set(owner, "get_Arity", ownerArity);
        Set(owner, "get_OriginalDefinition", original);
        var projected = Definition("Inner", 1);
        Set(projected, "get_ContainingType", owner);
        Set(projected, "get_ConstructedFrom", Definition("OpenInner", 1));
        ((IdentityProxy)projected).ReadOnce.Add("get_ContainingType");
        var argument = Named("Library", "Item");
        var constructed = Named("Library", "ClosedInner");
        Set(constructed, "get_ContainingType", owner);
        Set(projected, "Construct", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(argument, Assert.Single(Assert.IsType<TypeSymbol[]>(args![0])));
            return constructed;
        }));

        var result = ConstructGeneric(Services(), projected, [argument]);

        Assert.True(result.Success);
        Assert.Same(projected, result.ResolvedNamedDefinition);
        Assert.Same(constructed, result.ResolvedType);
        Assert.Same(owner, result.ResolvedType.ContainingType);
        Assert.Same(argument, Assert.Single(result.ResolvedTypeArguments));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnsubstitutedTypeUsesItsDefinitionWithoutReadingConstraints(bool nested)
    {
        var type = Definition("Closed", 1);
        var definition = Definition("Definition", 1);
        var constructed = Named("Library", "Constructed");
        if (nested)
            Set(type, "get_ContainingType", Named("Library", "Outer"));
        Set(type, "get_ConstructedFrom", definition);
        Set(definition, "Construct", constructed);
        var result = ConstructGeneric(Services(), type, [Named("Library", "Item")]);
        Assert.Same(definition, result.ResolvedNamedDefinition);
        Assert.Same(constructed, result.ResolvedType);
        Assert.True(result.Success);
    }

    [Fact]
    public void ArityMismatchPreservesInputsWithoutConstructingOrQueryingArrayPolicy()
    {
        var services = Make<ConstructionServices>(SymbolKind.Assembly, "Compilation");
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Set(services, "get_ErrorTypeSymbol", error);
        var definition = Definition("Pair", 2);
        ImmutableArray<TypeSymbol> arguments = [Named("Library", "Item")];
        var result = ConstructGeneric(services, definition, arguments);
        Assert.False(result.Success);
        Assert.True(result.Failed);
        Assert.Same(error, result.ResolvedType);
        Assert.Same(definition, result.ResolvedNamedDefinition);
        Assert.True(arguments == result.ResolvedTypeArguments);
        Assert.Equal(TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
    }

    [Fact]
    public void ConfiguredArrayShapeCreatesAVectorOfTheSuppliedElement()
    {
        var services = Services();
        var shape = Definition("Vector", 1);
        var element = Named("Library", "Element");
        var vector = Make<ArrayTypeSymbol>(SymbolKind.Type, "Vector", TypeKind.Array);
        Set(services, "IsRuntimeArrayShape", new Func<object?[]?, object?>(args => ReferenceEquals(shape, args![0])));
        Set(services, "CreateArrayTypeSymbol", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(element, args![0]);
            Assert.Equal(1, args[1]);
            Assert.Null(args[2]);
            return vector;
        }));

        var result = ConstructGeneric(services, shape, [element]);

        Assert.True(result.Success);
        Assert.Same(vector, result.ResolvedType);
        Assert.Same(shape, result.ResolvedNamedDefinition);
    }

    private static ConstructionServices Services()
    {
        var services = Make<ConstructionServices>(SymbolKind.Assembly, "Compilation");
        Set(services, "IsRuntimeArrayShape", false);
        return services;
    }

    private static NamedTypeSymbol Definition(string name, int arity)
    {
        var definition = Named("Library", name);
        Set(definition, "get_Arity", arity);
        Set(definition, "get_ConstructedFrom", null);
        return definition;
    }
}
