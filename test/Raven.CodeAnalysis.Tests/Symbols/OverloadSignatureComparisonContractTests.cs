using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadSignatureComparisonContractTests
{
    [Fact]
    public void ParameterEquivalenceChecksArityTypeAndRefKind()
    {
        var type = Named("A", "Example.Item");
        var other = Named("A", "Example.Other");
        Assert.True(OverloadSignatureComparison.HaveEquivalentParameterTypes([], []));
        Assert.True(OverloadSignatureComparison.HaveEquivalentParameterTypes([Argument(type)], [Argument(type)]));
        Assert.False(OverloadSignatureComparison.HaveEquivalentParameterTypes([Argument(type)], []));
        Assert.False(OverloadSignatureComparison.HaveEquivalentParameterTypes([Argument(type)], [Argument(other)]));
        Assert.False(OverloadSignatureComparison.HaveEquivalentParameterTypes([Argument(type)], [Argument(type, RefKind.Ref)]));
    }

    [Fact]
    public void ReferenceAnnotationsCanBeIgnoredForParameterEquivalenceAndSpecificity()
    {
        var type = Named("A", "Example.Item");
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        Set(type, "get_BaseType", null);
        var nullable = new NullableTypeSymbol(type, null, null, null, []);
        Assert.True(OverloadSignatureComparison.HaveEquivalentParameterTypes(
            [Argument(nullable)], [Argument(type)], SymbolEqualityComparer.IgnoringNullability));
        Assert.Equal(1, Compare([nullable], [Parameter("T", 0)]));
        Assert.Equal(-1, Compare([Parameter("T", 0)], [nullable]));
    }

    [Fact]
    public void ConcreteParametersBeatTypeParametersButConflictingEvidenceTies()
    {
        var type = Named("A", "Example.Item");
        var parameter = Parameter("T", 0);
        Assert.Equal(1, Compare([type], [parameter]));
        Assert.Equal(-1, Compare([parameter], [type]));
        Assert.Equal(0, Compare([parameter], [parameter]));
        Assert.Equal(0, Compare([type, parameter], [parameter, type]));
    }

    [Theory]
    [InlineData(1, 1, 1)]
    [InlineData(1, 2, 0)]
    public void ArraySpecificityRequiresMatchingRanks(int leftRank, int rightRank, int expected)
    {
        var type = Named("A", "Example.Item");
        Assert.Equal(expected, Compare([Array(type, leftRank)], [Array(Parameter("T", 0), rightRank)]));
    }

    [Theory]
    [InlineData(false, 1)]
    [InlineData(true, 0)]
    public void StructuralFunctionSpecificityRequiresMatchingRefKinds(bool differentRefKind, int expected)
    {
        var type = Named("A", "Example.Item");
        var parameter = Parameter("T", 0);
        var left = Function(type, type);
        var right = Function(parameter, parameter, differentRefKind ? RefKind.Ref : RefKind.None);
        Assert.Equal(expected, Compare([left], [right]));
    }

    [Fact]
    public void StructuralFunctionReturnEvidenceParticipatesInSpecificity()
    {
        var type = Named("A", "Example.Item");
        var parameter = Parameter("T", 0);
        Assert.Equal(1, Compare([Function(type, type)], [Function(type, parameter)]));
        Assert.Equal(0, Compare([Function(type, parameter)], [Function(parameter, type)]));
    }

    [Fact]
    public void ConstructedTypesCompareArgumentsOnlyForTheSameDefinition()
    {
        var type = Named("A", "Example.Item");
        var definition = Named("A", "Example.Box");
        var left = Constructed(definition, type);
        var right = Constructed(definition, Parameter("T", 0));
        Assert.Equal(1, Compare([left], [right]));
        Assert.Equal(0, Compare([left], [Constructed(Named("A", "Example.Other"), Parameter("T", 0))]));
    }

    [Fact]
    public void TaskDepthHandlesNullNonTasksAndNestedTasks()
    {
        var type = Named("A", "Example.Item");
        var task = Named("Core", "System.Threading.Tasks.Task");
        Set(task, "get_SpecialType", SpecialType.System_Threading_Tasks_Task);
        var generic = Named("Core", "System.Threading.Tasks.Task`1");
        Set(generic, "get_SpecialType", SpecialType.System_Threading_Tasks_Task_T);
        Assert.Equal(int.MaxValue, OverloadSignatureComparison.GetTaskDepth(null));
        Assert.Equal(0, OverloadSignatureComparison.GetTaskDepth(type));
        Assert.Equal(1, OverloadSignatureComparison.GetTaskDepth(task));
        Assert.Equal(1, OverloadSignatureComparison.GetTaskDepth(Constructed(generic, type)));
        Assert.Equal(3, OverloadSignatureComparison.GetTaskDepth(Constructed(generic, Constructed(generic, task))));
        Assert.Equal(1, OverloadSignatureComparison.GetTaskDepth(generic));
    }

    internal interface IFunction : TypeSymbol, IStructuralFunctionIdentity { }

    private static TypeSymbol Function(TypeSymbol parameter, TypeSymbol result, RefKind refKind = RefKind.None)
    {
        var function = Make<IFunction>(SymbolKind.Type, "Function", TypeKind.Delegate);
        Set(function, "get_ParameterTypes", ImmutableArray.Create(parameter));
        Set(function, "get_ParameterRefKinds", ImmutableArray.Create(refKind));
        Set(function, "get_ReturnType", result);
        return function;
    }

    private static int Compare(TypeSymbol[] left, TypeSymbol[] right) =>
        OverloadSignatureComparison.CompareGenericParameterSpecificity(Method(left), Method(right));

    private static MethodSymbol Method(TypeSymbol[] types)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_Parameters", types.Select(type => Argument(type)).ToImmutableArray());
        return method;
    }

    private static ParameterSymbol Argument(TypeSymbol type, RefKind refKind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", refKind);
        return parameter;
    }

    private static ArrayTypeSymbol Array(TypeSymbol element, int rank)
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", element);
        Set(array, "get_Rank", rank);
        return array;
    }

    private static NamedTypeSymbol Constructed(NamedTypeSymbol definition, TypeSymbol argument)
    {
        var type = Named("A", definition.Name);
        Set(type, "get_OriginalDefinition", definition);
        Set(type, "get_TypeArguments", ImmutableArray.Create(argument));
        return type;
    }
}
