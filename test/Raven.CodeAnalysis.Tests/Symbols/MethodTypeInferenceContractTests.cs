using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MethodTypeInferenceContractTests
{
    [Theory]
    [InlineData(false, false, true)]
    [InlineData(false, true, false)]
    [InlineData(true, true, true)]
    public void ExplicitArgumentsDoNotSelectNongenericMethodsExceptConstructors(bool constructor, bool explicitArgument, bool expected)
    {
        var method = Method([], []);
        Set(method, "get_IsConstructor", constructor);
        var result = Apply(method, [], explicitArgument ? [Type("Explicit")] : default);
        Assert.Equal(expected, result is not null);
        if (expected) Assert.Same(method, result);
    }

    [Fact]
    public void OrdinaryArgumentsInferMethodTypeParameters()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var services = new Services();
        var result = Apply(Method([t], [ParameterOf(t)]), [Argument(value)], services: services);
        Assert.NotNull(result);
        Assert.Same(value, Assert.Single(result!.TypeArguments));
        Assert.Same(value, Assert.Single(Assert.Single(services.CheckedArguments)));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PartialExplicitArgumentsAreRightAlignedAndWinOverEvidence(bool byRef)
    {
        var t = Parameter("T", 0);
        var u = Parameter("U", 1);
        var inferred = Type("Inferred");
        var supplied = Type("Supplied");
        var observed = Type("Observed");
        var p = ParameterOf(byRef ? new RefTypeSymbol(t) : t);
        if (byRef) Set(p, "get_RefKind", RefKind.Ref);
        var argument = byRef ? new BoundArgument(new BoundAddressOfExpression(new BoundDefaultValueExpression(inferred)), RefKind.Ref, null) : Argument(inferred);
        var result = Apply(Method([t, u], [p, ParameterOf(u)]), [argument, Argument(observed)], [supplied]);
        Assert.NotNull(result);
        Assert.Equal(new TypeSymbol[] { inferred, supplied }, result!.TypeArguments);
    }

    [Fact]
    public void FullyExplicitArgumentsSkipArgumentInferenceAndMapping()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var services = new Services();
        var result = Apply(Method([t], [ParameterOf(t)]), [], [value], services);
        Assert.NotNull(result);
        Assert.Same(value, Assert.Single(result!.TypeArguments));
        Assert.Equal(1, services.Checkpoints);
        Assert.Single(services.CheckedArguments);
    }

    [Fact]
    public void TooManyExplicitArgumentsRejectBeforeConstraintChecks()
    {
        var services = new Services();
        Assert.Null(Apply(Method([Parameter("T", 0)], []), [], [Type("A"), Type("B")], services));
        Assert.Empty(services.CheckedArguments);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingOrErrorEvidenceLeavesInferenceIncomplete(bool error)
    {
        var t = Parameter("T", 0);
        var p = ParameterOf(t);
        Set(p, "get_HasExplicitDefaultValue", true);
        var args = error ? new[] { Argument(Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error)) } : [];
        Assert.Null(Apply(Method([t], [p]), args));
    }

    [Fact]
    public void ConflictingArgumentsDoNotFixAnArbitraryType()
    {
        var t = Parameter("T", 0);
        Assert.Null(Apply(Method([t], [ParameterOf(t), ParameterOf(t)]), [Argument(Type("A")), Argument(Type("B"))]));
    }

    [Fact]
    public void ParamsExpansionUsesTheSharedCollectorInference()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var array = new ArrayTypeSymbolImplementation(null, t, null, null, null, []);
        var parameter = ParameterOf(array);
        Set(parameter, "get_IsVarParams", true);
        var result = Apply(Method([t], [parameter]), [Argument(value), Argument(value)]);
        Assert.NotNull(result);
        Assert.Same(value, Assert.Single(result!.TypeArguments));
    }

    [Fact]
    public void NamedArgumentsMapBeforeCollectingEvidence()
    {
        var t = Parameter("T", 0);
        var u = Parameter("U", 1);
        var first = Type("First");
        var second = Type("Second");
        var result = Apply(Method([t, u], [ParameterOf(t, "first"), ParameterOf(u, "second")]),
            [Argument(second, "second"), Argument(first, "first")]);
        Assert.NotNull(result);
        Assert.Equal(new TypeSymbol[] { first, second }, result!.TypeArguments);
    }

    [Theory]
    [InlineData(false, "inferred")]
    [InlineData(true, "inferred")]
    [InlineData(false, "full")]
    [InlineData(true, "full")]
    [InlineData(false, "partial")]
    [InlineData(true, "partial")]
    public void ConstraintFailureCanRetainTheConstructedCandidate(bool retain, string mode)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var services = new Services { ConstraintsSatisfied = false };
        var method = Method(mode == "partial" ? [t, Parameter("U", 1)] : [t], [ParameterOf(t)]);
        var result = MethodTypeInference.Apply(method, null, [Argument(value)], services,
            mode == "inferred" ? default : [value], out var failure, retain);
        Assert.Equal(retain, result is not null);
        Assert.Equal(services.Failure, failure);
        if (retain) Assert.All(result!.TypeArguments, type => Assert.Same(value, type));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CancellationPropagatesFromExplicitAndInferredPaths(bool explicitArguments)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var services = new Services { Cancel = true };
        Assert.Throws<OperationCanceledException>(() => Apply(Method([t], [ParameterOf(t)]), [Argument(value)], explicitArguments ? [value] : default, services));
        Assert.Empty(services.CheckedArguments);
    }

    [Fact]
    public void ConcreteConstructedTypeArgumentsBypassReinference()
    {
        var method = Method([Parameter("T", 0)], []);
        Set(method, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Type("AlreadyFixed")));
        Assert.Same(method, Apply(method, []));
    }

    [Fact]
    public void UntypedOutArgumentContributesNoEvidence()
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var argument = new BoundArgument(new BoundAddressOfExpression(null, value, isOutDiscard: true), RefKind.Out, null);
        Assert.Null(Apply(Method([t], [ParameterOf(t)]), [argument]));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CallbackInferenceReceivesTheCurrentMethodAndBounds(bool methodGroup)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var target = Type("Callback");
        var method = Method([t], [ParameterOf(target)]);
        BoundExpression expression = methodGroup
            ? new BoundMethodGroupExpression(null, [Method([], [])], Type("Group"))
            : new BoundFunctionExpression([], value, new BoundDefaultValueExpression(value), Method([], []), target, [], []);
        var services = new Services { CallbackParameter = t, CallbackResult = value };
        var result = Apply(method, [new(expression, RefKind.None, null)], services: services);
        Assert.NotNull(result);
        Assert.Same(value, Assert.Single(result!.TypeArguments));
        Assert.Same(method, services.CallbackMethod);
        Assert.Equal(methodGroup ? "group" : "lambda", services.CallbackKind);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExtensionReceiverInferenceStartsFromTheOriginalDefinition(bool adjusted)
    {
        var t = Parameter("T", 0);
        var value = Type("Receiver");
        var definition = Method([t], [ParameterOf(t)]);
        var method = adjusted ? Method([t], [ParameterOf(t)]) : definition;
        Set(method, "get_OriginalDefinition", definition);
        if (adjusted) Set(method, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Type("Stale")));
        var services = new Services();
        services.ExtensionMethods.Add(method);
        var result = MethodTypeInference.Apply(method, new BoundDefaultValueExpression(value), [], services, default, out var failure);
        Assert.NotNull(result);
        Assert.Null(failure);
        Assert.Same(value, Assert.Single(result!.TypeArguments));
    }

    [Fact]
    public void ConstructedMethodWithEnclosingParameterIsAlreadyFixed()
    {
        var definition = Method([Parameter("T", 0)], []);
        var constructed = new ConstructedMethodSymbol(definition, [Parameter("Outer", 1)]);
        Assert.Same(constructed, Apply(constructed, []));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void RejectedCallbacksStopInferenceAndPreserveMethodGroupFailure(bool methodGroup, bool partial)
    {
        var t = Parameter("T", 0);
        var value = Type("Value");
        var target = Type("Callback");
        var method = Method(partial ? [t, Parameter("U", 1)] : [t], [ParameterOf(target)]);
        BoundExpression expression = methodGroup
            ? new BoundMethodGroupExpression(null, [Method([], [])], Type("Group"))
            : new BoundFunctionExpression([], value, new BoundDefaultValueExpression(value), Method([], []), target, [], []);
        var services = new Services { CallbackAccepted = false };
        var result = MethodTypeInference.Apply(method, null, [new(expression, RefKind.None, null)], services,
            partial ? [value] : default, out var failure);
        Assert.Null(result);
        Assert.Equal(methodGroup ? services.Failure : null, failure);
        Assert.Empty(services.CheckedArguments);
    }

    private static MethodSymbol? Apply(MethodSymbol method, BoundArgument[] arguments, ImmutableArray<TypeSymbol> explicitArguments = default, Services? services = null)
        => MethodTypeInference.Apply(method, null, arguments, services ?? new Services(), explicitArguments, out _);

    private static BoundArgument Argument(TypeSymbol type, string? name = null)
        => new(new BoundDefaultValueExpression(type), RefKind.None, name);

    private static ParameterSymbol ParameterOf(TypeSymbol type, string name = "value")
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", RefKind.None);
        Set(parameter, "get_IsVarParams", false);
        Set(parameter, "get_HasExplicitDefaultValue", false);
        return parameter;
    }

    private static MethodSymbol Method(TypeParameterSymbol[] typeParameters, ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_IsGenericMethod", typeParameters.Length > 0);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_TypeParameters", typeParameters.ToImmutableArray());
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        Set(method, "Construct", new Func<object?[]?, object?>(args =>
        {
            var constructed = Make<MethodSymbol>(SymbolKind.Method, "Constructed");
            Set(constructed, "get_TypeArguments", ((TypeSymbol[])args![0]!).ToImmutableArray());
            return constructed;
        }));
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

    private sealed class Services : MethodTypeInferenceServices
    {
        internal HashSet<MethodSymbol> ExtensionMethods { get; } = new();
        public bool HasExtensionReceiver(MethodSymbol method) => ExtensionMethods.Contains(method);

        internal bool Cancel { get; init; }
        internal int Checkpoints { get; private set; }
        internal bool ConstraintsSatisfied { get; init; } = true;
        internal TypeArgumentConstraintFailure Failure { get; } = new("Value", "class", "T", "M");
        internal List<ImmutableArray<TypeSymbol>> CheckedArguments { get; } = new();
        internal bool CallbackAccepted { get; init; } = true;
        internal TypeParameterSymbol? CallbackParameter { get; init; }
        internal TypeSymbol? CallbackResult { get; init; }
        internal MethodSymbol? CallbackMethod { get; private set; }
        internal string? CallbackKind { get; private set; }

        public void ThrowIfCancellationRequested()
        {
            Checkpoints++;
            if (Cancel) throw new OperationCanceledException();
        }
        public bool SatisfiesMethodConstraints(MethodSymbol method, ImmutableArray<TypeSymbol> typeArguments, out TypeArgumentConstraintFailure? constraintFailure)
        {
            CheckedArguments.Add(typeArguments);
            constraintFailure = ConstraintsSatisfied ? null : Failure;
            return ConstraintsSatisfied;
        }
        public bool TryInferFromLambda(TypeSymbol parameterType, BoundFunctionExpression lambda, TypeInferenceBounds substitutions, MethodSymbol? inferenceMethod)
        {
            CallbackKind = "lambda";
            return InferCallback(substitutions, inferenceMethod);
        }
        public bool TryInferFromMethodGroup(TypeSymbol parameterType, BoundMethodGroupExpression methodGroup, TypeInferenceBounds substitutions, MethodSymbol? inferenceMethod, out TypeArgumentConstraintFailure? constraintFailure)
        {
            CallbackKind = "group";
            constraintFailure = CallbackAccepted ? null : Failure;
            return InferCallback(substitutions, inferenceMethod);
        }
        private bool InferCallback(TypeInferenceBounds bounds, MethodSymbol? method)
        {
            CallbackMethod = method;
            if (!CallbackAccepted) return false;
            Assert.NotNull(CallbackParameter);
            Assert.NotNull(CallbackResult);
            bounds.AddBound(this, CallbackParameter!, CallbackResult!, TypeInferenceBounds.BoundKind.Lower);
            return true;
        }
        public Conversion ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination) => Conversion.None;
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new InvalidOperationException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) ? new Conversion(isImplicit: true, isIdentity: true) : Conversion.None;
    }
}
