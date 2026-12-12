using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MethodGroupInferenceContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void KnownInputPrefersIdentityOverConversionRegardlessOfOrder(bool conversionFirst)
    {
        var t = Parameter("T", 0);
        var r = Parameter("R", 1);
        var input = Type("Input");
        var result = Type("Result");
        var converted = Method(Type("OtherResult"), Type("OtherInput"));
        var exact = Method(result, input);
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(services, t, input, TypeInferenceBounds.BoundKind.Lower);
        Assert.True(Infer(services, Method(r, t), conversionFirst ? [converted, exact] : [exact, converted], bounds, out _));
        Assert.Same(result, bounds[r]);
    }

    [Fact]
    public void SignatureInfersInputsAndResult()
    {
        var t = Parameter("T", 0);
        var r = Parameter("R", 1);
        var input = Type("Input");
        var result = Type("Result");
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(new Services(), Method(r, t), [Method(result, input)], bounds, out var failure));
        Assert.Null(failure);
        Assert.Same(input, bounds[t]);
        Assert.Same(result, bounds[r]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RejectedCandidateDoesNotLeakInputBounds(bool returnFailure)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var wrong = Type("Wrong");
        var expected = Type("Expected");
        var rejected = Method(returnFailure ? Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error) : value, wrong, value);
        if (!returnFailure) Set(rejected.Parameters[1], "get_RefKind", RefKind.Ref);
        var accepted = Method(value, expected, value);
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(new Services(), Method(value, t, value), [rejected, accepted], bounds, out _));
        Assert.Same(expected, bounds[t]);
    }

    [Fact]
    public void MethodGroupDoesNotWidenExistingOrdinaryArgumentEvidence()
    {
        var t = Parameter("T", 0);
        var existing = Type("Existing");
        var other = Type("Other");
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        bounds.AddBound(services, t, existing, TypeInferenceBounds.BoundKind.Lower);
        Assert.True(Infer(services, Method(other, t), [Method(other, other)], bounds, out _));
        Assert.Same(existing, bounds[t]);
    }

    [Fact]
    public void UnusableCandidatesLeaveBoundsIntact()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var bounds = new TypeInferenceBounds();
        Assert.False(Infer(new Services(), Method(value, t), [null!, Method(value)], bounds, out var failure));
        Assert.Null(failure);
        Assert.Empty(bounds);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingCallableTargetDoesNotRequestCandidateInference(bool missingInvoke)
    {
        var type = Type("Target");
        if (missingInvoke) Set(type, "get_TypeKind", TypeKind.Delegate);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        var services = new Services();
        Assert.True(MethodGroupInference.TryInfer(services, type, Group([Method(type)]), new(), null, out var failure));
        Assert.Null(failure);
        Assert.Empty(services.Requests);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructuralFunctionConstraintUsesSelectedTargetCapability(bool enabled)
    {
        var t = Parameter("T", 0);
        Set(t, "get_ConstraintKind", TypeParameterConstraintKind.FunctionType);
        var value = Type("Value");
        var function = new StructuralFunctionTypeSymbol([value], [RefKind.None], value, Type("Object"));
        var group = new BoundMethodGroupExpression(null, [Method(value, value)], Type("Group"), () => function);
        var bounds = new TypeInferenceBounds();
        Assert.True(MethodGroupInference.TryInfer(new Services { UsesStructuralFunctions = enabled }, t, group, bounds, null, out var failure));
        Assert.Null(failure);
        Assert.Equal(enabled, bounds.ContainsKey(t));
        if (enabled) Assert.Same(function, bounds[t]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NongenericOrEmptyGenericCandidateBypassesConstruction(bool generic)
    {
        var value = Type("Value");
        var candidate = Method(value);
        Set(candidate, "get_IsGenericMethod", generic);
        var services = new Services();
        Assert.Same(candidate, MethodGroupInference.TryConstructCandidate(candidate, Method(value, value), services, null, out var failure));
        Assert.Null(failure);
        Assert.Empty(services.Requests);
    }

    [Fact]
    public void GenericArityMismatchDoesNotRequestInference()
    {
        var value = Type("Value");
        var services = new Services();
        Assert.Null(MethodGroupInference.TryConstructCandidate(Generic(value), Method(value, value), services, null, out var failure));
        Assert.Null(failure);
        Assert.Empty(services.Requests);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericConstructionUsesTargetArgumentsAndPreservesRefKinds(bool substitute)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var candidate = Generic(value, value);
        var invoke = Method(value, t);
        Set(invoke.Parameters[0], "get_RefKind", RefKind.Ref);
        var services = new Services();
        var known = substitute ? new Dictionary<TypeParameterSymbol, TypeSymbol> { [t] = value } : null;
        Assert.Same(candidate, MethodGroupInference.TryConstructCandidate(candidate, invoke, services, known, out var failure));
        Assert.Null(failure);
        var request = Assert.Single(services.Requests);
        Assert.Same(candidate, request.Candidate);
        var argument = Assert.Single(request.Arguments);
        Assert.IsType<BoundDefaultValueExpression>(argument.Expression);
        Assert.Same(substitute ? value : t, argument.Type);
        Assert.Equal(RefKind.Ref, argument.RefKind);
        Assert.Null(argument.Name);
        Assert.Null(argument.Syntax);
        Assert.False(argument.IsSpread);
    }

    [Fact]
    public void FailedGenericCandidatesPreserveFirstConstraintFailure()
    {
        var value = Type("Value");
        var first = Generic(value);
        var second = Generic(value);
        var services = new Services();
        var firstFailure = new TypeArgumentConstraintFailure("A", "class", "T", "First");
        services.Results[first] = (null, firstFailure);
        services.Results[second] = (null, new("B", "struct", "U", "Second"));
        Assert.False(Infer(services, Method(value), [first, second], new(), out var failure));
        Assert.Equal(firstFailure, failure);
        Assert.Equal(2, services.Requests.Count);
    }

    [Fact]
    public void ConstructedCandidateSignatureSuppliesEvidence()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var candidate = Generic(t);
        var constructed = Method(value);
        var services = new Services();
        services.Results[candidate] = (constructed, null);
        var bounds = new TypeInferenceBounds();
        Assert.True(Infer(services, Method(t), [candidate], bounds, out var failure));
        Assert.Null(failure);
        Assert.Same(value, bounds[t]);
    }

    private static bool Infer(Services services, MethodSymbol invoke, MethodSymbol[] candidates, TypeInferenceBounds bounds, out TypeArgumentConstraintFailure? failure)
    {
        var target = Type("Delegate");
        Set(target, "get_TypeKind", TypeKind.Delegate);
        Set(target, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        return MethodGroupInference.TryInfer(services, target, Group(candidates), bounds, null, out failure);
    }

    private static BoundMethodGroupExpression Group(MethodSymbol[] candidates)
        => new(null, candidates.ToImmutableArray(), Type("Group"));

    private static MethodSymbol Generic(TypeSymbol result, params TypeSymbol[] parameters)
    {
        var method = Method(result, parameters);
        Set(method, "get_IsGenericMethod", true);
        Set(method, "get_TypeParameters", ImmutableArray.Create(Parameter("G", 0)));
        return method;
    }

    private static MethodSymbol Method(TypeSymbol result, params TypeSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_ReturnType", result);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(method, "get_Parameters", parameters.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", type);
            Set(parameter, "get_RefKind", RefKind.None);
            return parameter;
        }).ToImmutableArray());
        return method;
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
        var type = Named("Core", name);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private sealed class Services : MethodGroupInferenceServices
    {
        public bool UsesStructuralFunctions { get; init; }
        internal List<(MethodSymbol Candidate, BoundArgument[] Arguments)> Requests { get; } = new();
        internal Dictionary<MethodSymbol, (MethodSymbol? Method, TypeArgumentConstraintFailure? Failure)> Results { get; } = new();

        public MethodSymbol? InferCandidate(MethodSymbol candidate, BoundArgument[] arguments, out TypeArgumentConstraintFailure? constraintFailure)
        {
            Requests.Add((candidate, arguments));
            constraintFailure = null;
            if (!Results.TryGetValue(candidate, out var result)) return candidate;
            constraintFailure = result.Failure;
            return result.Method;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new InvalidOperationException();

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) ? new Conversion(isIdentity: true, isImplicit: true) : Conversion.None;
    }
}
