using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PropagationBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyByValueFactoryMatchesEvenWithEarlierRefOverload(bool selected)
    {
        var carrier = Named("A", "Attempt");
        var protocol = Named("A", "IPropagatable`3");
        var global = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(global, "get_IsGlobalNamespace", true);
        var system = Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
        Set(system, "get_IsGlobalNamespace", false);
        Set(system, "get_ContainingNamespace", global);
        Set(protocol, "get_ContainingNamespace", system);
        Set(protocol, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "A"));
        var output = Named("A", "Output");
        var residual = Named("A", "Residual");
        var boolean = Named("A", "Boolean");
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(protocol, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(carrier, output, residual));
        Set(carrier, "get_AllInterfaces", ImmutableArray.Create(protocol));
        var contract = selected ? new RuntimePropagationContract("A", "System.IPropagatable`3") : null;

        var read = Method("TryGetOutput", output, RefKind.Out, boolean);
        var failure = Method("TryGetResidual", residual, RefKind.Out, boolean);
        var byRef = Method("FromResidual", residual, RefKind.Ref, carrier);
        var byValue = Method("FromResidual", residual, RefKind.None, carrier);
        var methods = new Dictionary<string, ImmutableArray<Symbol>>
        {
            ["TryGetOutput"] = [read],
            ["TryGetResidual"] = [failure],
            ["FromResidual"] = [byRef]
        };
        Func<object?[]?, object?> lookup = args => methods[(string)args![0]!];
        Set(protocol, "GetMembers", lookup);
        Set(carrier, "GetMembers", lookup);

        Assert.Null(PropagationBinding.Resolve(carrier, contract));
        methods["FromResidual"] = [byRef, byValue];
        var info = Assert.IsType<PropagationInfo>(PropagationBinding.Resolve(carrier, contract));
        Assert.True(info.UsesContract);
        Assert.Same(byValue, info.ResidualFactoryMethod);
        Assert.Same(read, info.TryGetOutputMethod);
        Assert.Same(failure, info.TryGetResidualMethod);
        Assert.Same(output, info.OkPayloadType);
        Assert.Same(residual, info.ErrorPayloadType);

        Set(carrier, "get_AllInterfaces", ImmutableArray.Create(protocol, protocol));
        Assert.Null(PropagationBinding.Resolve(carrier, new RuntimePropagationContract("A", "System.IPropagatable`3")));
        Assert.NotNull(PropagationBinding.Resolve(carrier, null));
    }

    [Theory]
    [InlineData("Result", "Ok", "Failure")]
    [InlineData("Result", "Ok", "Error")]
    [InlineData("Optional", "Some", "None")]
    public void OnlyDefaultDiscoveryUsesUnionConventions(string name, string success, string failure)
    {
        var carrier = Make<UnionSymbol>(SymbolKind.Type, name);
        Set(carrier, "get_IsUnion", true);
        Set(carrier, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var output = Named("A", "Output");
        var residual = name == "Result" ? Named("A", "Residual") : null;
        var ok = Case(success, output);
        var error = Case(failure, residual);
        Set(carrier, "get_DeclaredCaseTypes", ImmutableArray.Create(error, ok));

        Assert.Null(PropagationBinding.Resolve(carrier, new RuntimePropagationContract("A", "System.Carrier`3")));
        var info = Assert.IsType<PropagationInfo>(PropagationBinding.Resolve(carrier, null));
        Assert.False(info.UsesContract);
        Assert.Equal(name == "Result" ? PropagationKind.Result : PropagationKind.Optional, info.Kind);
        Assert.Same(ok, info.OkCase);
        Assert.Same(error, info.ErrorCase);
        Assert.Same(output, info.OkPayloadType);
        Assert.Same(residual, info.ErrorPayloadType);
        Assert.Equal(residual is not null, info.ErrorCaseHasPayload);

        Set(carrier, "get_DeclaredCaseTypes", ImmutableArray.Create(error, Case(success, null)));
        Assert.Null(PropagationBinding.Resolve(carrier, null));
    }

    private static UnionCaseTypeSymbol Case(string name, TypeSymbol? payload)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, name);
        Set(variant, "get_ConstructorParameters", payload is null
            ? ImmutableArray<ParameterSymbol>.Empty : ImmutableArray.Create(Parameter(payload, RefKind.None)));
        return variant;
    }

    private static ParameterSymbol Parameter(TypeSymbol type, RefKind kind)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        return parameter;
    }

    private static MethodSymbol Method(string name, TypeSymbol payload, RefKind kind, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_IsStatic", name == "FromResidual");
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", ImmutableArray.Create(Parameter(payload, kind)));
        return method;
    }
}
