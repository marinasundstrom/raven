using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadSpecificityContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DirectInterpolationPrefersCaptureOnlyWhenTheTargetSupportsIt(bool enabled)
    {
        var text = Type("String");
        Set(text, "get_SpecialType", SpecialType.System_String);
        var capture = Type("InterpolatedText");
        var services = new Services { CaptureType = enabled ? capture : null };
        services.StandardConversions.Add((text, text));
        var syntax = SyntaxTree.ParseText("Log(\"${value}\")").GetRoot().DescendantNodes().OfType<ArgumentSyntax>().Single();
        var argument = Arg(text) with { Syntax = syntax.Expression };
        var captureMethod = Method(P(capture));
        var textMethod = Method(P(text));

        Assert.Equal(enabled, Better(captureMethod, textMethod, [argument], services));
        Assert.Equal(!enabled, Better(textMethod, captureMethod, [argument], services));
    }

    [Fact]
    public void EquivalentSignaturesDoNotInventAWinner()
    {
        var type = Type("Value");
        Assert.False(Better(Method(P(type)), Method(P(type)), [Arg(type)]));
    }

    [Fact]
    public void BetterConversionTargetWinsInBothComparisonOrders()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var services = new Services();
        services.Conversions.Add((narrow, wide));
        Assert.True(Better(Method(P(narrow)), Method(P(wide)), [Arg(narrow)], services));
        Assert.False(Better(Method(P(wide)), Method(P(narrow)), [Arg(narrow)], services));
    }

    [Fact]
    public void NamedArgumentsAreComparedInSourceOrder()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var services = new Services();
        services.Conversions.Add((narrow, wide));
        var candidate = Method(P(narrow, "first"), P(wide, "second"));
        var current = Method(P(wide, "second"), P(wide, "first"));
        Assert.True(Better(candidate, current, [Arg(narrow, "second"), Arg(narrow, "first")], services));
    }

    [Fact]
    public void ReusedExpressionNodesStillCompareEveryArgumentOccurrence()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var services = new Services();
        services.Conversions.Add((narrow, wide));
        var argument = Arg(narrow);
        Assert.False(Better(Method(P(wide), P(narrow)), Method(P(narrow), P(wide)), [argument, argument], services));
    }

    [Fact]
    public void StandardExpressionConversionBeatsUserDefinedOnlyPath()
    {
        var source = Type("Source");
        var standard = Type("Standard");
        var user = Type("User");
        var services = new Services();
        services.StandardConversions.Add((source, standard));
        Assert.True(Better(Method(P(standard)), Method(P(user)), [Arg(source)], services));
        Assert.False(Better(Method(P(user)), Method(P(standard)), [Arg(source)], services));
    }

    [Fact]
    public void NullArgumentsUseParameterConversionDirection()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var nullType = Type("null", TypeKind.Null);
        var services = new Services();
        services.Conversions.Add((narrow, wide));
        Assert.True(Better(Method(P(narrow)), Method(P(wide)), [Arg(nullType)], services));
    }

    [Fact]
    public void InheritanceDistanceBreaksOtherwiseEqualConversions()
    {
        var parent = Type("Parent");
        var child = Type("Child");
        Set(child, "get_BaseType", parent);
        Assert.True(Better(Method(P(child)), Method(P(parent)), [Arg(child)]));
        Assert.False(Better(Method(P(parent)), Method(P(child)), [Arg(child)]));
    }

    [Fact]
    public void NongenericDeclarationWinsEquivalentConstructedSignature()
    {
        var type = Type("Value");
        var generic = Method(P(type));
        Set(generic, "get_IsGenericMethod", true);
        var plain = Method(P(type));
        Assert.True(Better(plain, generic, [Arg(type)]));
        Assert.False(Better(generic, plain, [Arg(type)]));
    }

    [Fact]
    public void DerivedOwnerHidesEquivalentInheritedSignature()
    {
        var parent = Type("Parent");
        var child = Type("Child");
        Set(child, "get_BaseType", parent);
        var derived = Method();
        var inherited = Method();
        Set(derived, "get_ContainingType", child);
        Set(inherited, "get_ContainingType", parent);
        Assert.True(Better(derived, inherited, []));
        Assert.False(Better(inherited, derived, []));
    }

    [Fact]
    public void NoDefaultsWinsButFewerDefaultsIsNotAGeneralRankingRule()
    {
        var type = Type("Value");
        var optional = P(type);
        Set(optional, "get_HasExplicitDefaultValue", true);
        Assert.True(Better(Method(), Method(optional), []));
        Assert.False(Better(Method(optional), Method(), []));
        Assert.False(Better(Method(optional), Method(optional, optional), []));
    }

    [Fact]
    public void InvalidArgumentMappingDoesNotEstablishSpecificity()
    {
        var type = Type("Value");
        Assert.False(Better(Method(), Method(P(type)), [Arg(type)]));
        Assert.False(Better(Method(P(type)), Method(), [Arg(type)]));
    }

    [Fact]
    public void CancellationRemainsObservableDuringArgumentComparison()
    {
        var type = Type("Value");
        Assert.Throws<OperationCanceledException>(() => Better(Method(P(type)), Method(P(type)), [Arg(type)], new Services { Cancel = true }));
    }

    [Fact]
    public void UntypedOutArgumentsProvideNoRankingEvidence()
    {
        var type = Type("Value");
        var outExpression = new BoundAddressOfExpression(new BoundDefaultValueExpression(type), isUntypedOutDeclaration: true);
        Assert.False(Better(Method(P(type)), Method(P(Type("Other"))), [new(outExpression, RefKind.Out, null)]));
    }

    [Fact]
    public void ExtensionReceiverUsesTheSameConversionRanking()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var candidate = Method(P(narrow));
        var current = Method(P(wide));
        var services = new Services();
        services.Extensions.UnionWith([candidate, current]);
        services.Conversions.Add((narrow, wide));
        Assert.True(OverloadSpecificity.IsMoreSpecific(candidate, current, [], new BoundDefaultValueExpression(narrow), services));
        Assert.False(OverloadSpecificity.IsMoreSpecific(current, candidate, [], new BoundDefaultValueExpression(narrow), services));
    }

    [Theory]
    [InlineData("Delegate", "System", true)]
    [InlineData("MulticastDelegate", "System", true)]
    [InlineData("Callback", "System", false)]
    [InlineData("Delegate", "Other.System", false)]
    public void CatchAllDelegateRecognitionUsesNamespaceIdentity(string name, string ns, bool expected)
    {
        var type = Type(name);
        Set(type, "get_ContainingNamespace", Namespace(ns));
        Assert.Equal(expected, OverloadSpecificity.IsSystemDelegateLike(type));
    }

    [Fact]
    public void ConcreteDelegateWinsOverSystemDelegate()
    {
        var callback = Delegate(Type("Result"));
        var catchAll = Type("Delegate");
        Set(catchAll, "get_ContainingNamespace", Namespace("System"));
        Assert.True(Better(Method(P(callback)), Method(P(catchAll)), [Arg(callback)]));
        Assert.False(Better(Method(P(catchAll)), Method(P(callback)), [Arg(callback)]));
    }

    [Fact]
    public void LambdaReturnConversionRanksTargetsRatherThanItsProvisionalType()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var candidate = Delegate(narrow);
        var current = Delegate(wide);
        var services = new Services();
        services.Conversions.Add((narrow, wide));
        Assert.True(Better(Method(P(candidate)), Method(P(current)), [Lambda(current, narrow)], services));
        Assert.False(Better(Method(P(current)), Method(P(candidate)), [Lambda(candidate, narrow)], services));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void UnitCallbackRankingUsesTheTargetResultPolicy(bool inhabited, bool missingOriginalDefinition)
    {
        var unit = Type("Unit");
        Set(unit, "get_SpecialType", SpecialType.System_Unit);
        var action = Delegate(unit);
        var function = Delegate(unit);
        if (missingOriginalDefinition) Set(Invoke(action), "get_OriginalDefinition", null);
        var original = Method();
        Set(original, "get_ReturnType", Parameter("T", 0));
        Set(Invoke(function), "get_OriginalDefinition", original);
        var services = new Services { UsesInhabitedDelegateResults = inhabited };
        Assert.Equal(inhabited, Better(Method(P(function)), Method(P(action)), [Lambda(action, unit)], services));
        Assert.Equal(!inhabited, Better(Method(P(action)), Method(P(function)), [Lambda(function, unit)], services));
    }

    [Fact]
    public void NestedDelegateNamesAreNotFrameworkCatchAllTypes()
    {
        var type = Type("Delegate");
        Set(type, "get_ContainingNamespace", Namespace("System"));
        Set(type, "get_ContainingType", Type("Owner"));
        Assert.False(OverloadSpecificity.IsSystemDelegateLike(type));
    }

    [Fact]
    public void NormalParamsArrayParticipatesInConversionComparison()
    {
        var array = new ArrayTypeSymbolImplementation(null, Type("Item"), null, null, null, []);
        var collector = P(array);
        Set(collector, "get_IsVarParams", true);
        Assert.True(Better(Method(collector), Method(P(Type("Object"))), [Arg(array)]));
    }

    [Fact]
    public void ReadOnlySpanWinsWhenBothSpanConversionsExist()
    {
        var element = Type("Item");
        var array = new ArrayTypeSymbolImplementation(null, element, null, null, null, []);
        var span = Span(element, false);
        var readOnly = Span(element, true);
        var services = new Services();
        services.Conversions.UnionWith([(array, span), (array, readOnly)]);
        Assert.True(Better(Method(P(readOnly)), Method(P(span)), [Arg(array)], services));
        Assert.False(Better(Method(P(span)), Method(P(readOnly)), [Arg(array)], services));
    }

    [Theory]
    [InlineData("System", true)]
    [InlineData("Other.System", false)]
    public void SpanConversionRequiresFrameworkNamespace(string ns, bool expected)
    {
        var element = Type("Item");
        var array = new ArrayTypeSymbolImplementation(null, element, null, null, null, []);
        var span = Span(element, true);
        Set(span, "get_ContainingNamespace", Namespace(ns));
        var services = new Services();
        services.Conversions.Add((array, span));
        Assert.Equal(expected, OverloadSpecificity.IsImplicitSpanConversion(services, array, span));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, true)]
    public void StringHasOnlyTheReadOnlySpanConversion(bool readOnly, bool expected)
    {
        var source = Type("String");
        Set(source, "get_SpecialType", SpecialType.System_String);
        var span = Span(Type("Char"), readOnly);
        var services = new Services();
        services.Conversions.Add((source, span));
        Assert.Equal(expected, OverloadSpecificity.IsImplicitSpanConversion(services, source, span));
    }

    [Fact]
    public void ValueReturningLambdaTargetWinsOverUnitReturningTarget()
    {
        var unit = Type("Unit");
        Set(unit, "get_SpecialType", SpecialType.System_Unit);
        var value = Type("Value");
        var action = Delegate(unit);
        var function = Delegate(value);
        Assert.True(Better(Method(P(function)), Method(P(action)), [Lambda(action, value)]));
        Assert.False(Better(Method(P(action)), Method(P(function)), [Lambda(function, value)]));
    }

    private static NamedTypeSymbol Span(TypeSymbol element, bool readOnly)
    {
        var type = Type(readOnly ? "ReadOnlySpan" : "Span", TypeKind.Struct);
        Set(type, "get_Arity", 1);
        Set(type, "get_MetadataName", readOnly ? "ReadOnlySpan`1" : "Span`1");
        Set(type, "get_ContainingNamespace", Namespace("System"));
        Set(type, "get_TypeArguments", ImmutableArray.Create(element));
        return type;
    }

    private static bool Better(MethodSymbol candidate, MethodSymbol current, BoundArgument[] args, Services? services = null)
        => OverloadSpecificity.IsMoreSpecific(candidate, current, args, null, services ?? new Services());

    private static BoundArgument Arg(TypeSymbol type, string? name = null) => new(new BoundDefaultValueExpression(type), RefKind.None, name);

    private static BoundArgument Lambda(TypeSymbol target, TypeSymbol result)
        => new(new BoundFunctionExpression([], result, new BoundDefaultValueExpression(result), Method(), target, [], []), RefKind.None, null);

    private static NamedTypeSymbol Delegate(TypeSymbol result)
    {
        var type = Type("Callback", TypeKind.Delegate);
        var invoke = Method();
        Set(invoke, "get_ReturnType", result);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        return type;
    }

    private static MethodSymbol Invoke(NamedTypeSymbol type) => (MethodSymbol)type.GetMembers("Invoke").Single();

    private static MethodSymbol Method(params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_Arity", 0);
        Set(method, "get_ReturnType", Type("Result"));
        return method;
    }

    private static ParameterSymbol P(TypeSymbol type, string name = "value")
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", RefKind.None);
        Set(parameter, "get_IsVarParams", false);
        Set(parameter, "get_HasExplicitDefaultValue", false);
        return parameter;
    }

    private static NamedTypeSymbol Type(string name, TypeKind kind = TypeKind.Class)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, kind);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private static NamespaceSymbol Namespace(string path)
    {
        var parent = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(parent, "get_IsGlobalNamespace", true);
        foreach (var name in path.Split('.'))
        {
            var next = Make<NamespaceSymbol>(SymbolKind.Namespace, name);
            Set(next, "get_IsGlobalNamespace", false);
            Set(next, "get_ContainingNamespace", parent);
            Set(next, "get_ContainingSymbol", parent);
            parent = next;
        }
        return parent;
    }

    private sealed class Services : OverloadSpecificityServices
    {
        internal TypeSymbol? CaptureType { get; init; }
        public bool PrefersInterpolationTarget(TypeSymbol left, TypeSymbol right) =>
            ReferenceEquals(left, CaptureType) && right.SpecialType == SpecialType.System_String;

        internal HashSet<MethodSymbol> Extensions { get; } = new();
        internal HashSet<(TypeSymbol, TypeSymbol)> Conversions { get; } = new();
        internal HashSet<(TypeSymbol, TypeSymbol)> StandardConversions { get; } = new();
        internal bool Cancel { get; init; }
        public bool UsesInhabitedDelegateResults { get; init; }
        public bool HasExtensionReceiver(MethodSymbol method) => Extensions.Contains(method);
        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) || Conversions.Contains((source, destination)) ? new Conversion(isImplicit: true, isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
        public Conversion ClassifyStandardExpressionConversion(BoundExpression expression, TypeSymbol destination)
            => expression.Type is { } source && (ReferenceEquals(source, destination) || StandardConversions.Contains((source, destination))) ? new Conversion(isImplicit: true) : Conversion.None;
    }
}
