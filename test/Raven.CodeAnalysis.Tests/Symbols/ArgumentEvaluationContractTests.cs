using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ArgumentEvaluationContractTests
{
    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void OrdinaryValuesUseExpressionConversionAndAccumulateScore(int kind)
    {
        var conversion = kind switch { 0 => new Conversion(isIdentity: true, isImplicit: true), 1 => new Conversion(isNumeric: true, isImplicit: true), 2 => new Conversion(isReference: true, isImplicit: true), _ => new Conversion(isBoxing: true, isImplicit: true) };
        var services = new Services { ExpressionConversion = conversion };
        var score = 7;
        Assert.True(Evaluate(P(Type("Target")), Value(), services, ref score));
        Assert.Equal(7 + kind, score);
        Assert.Equal(1, services.ExpressionCalls);
    }

    [Fact]
    public void MissingConversionRejectsWithoutChangingScore()
    {
        var services = new Services();
        var score = 7;
        Assert.False(Evaluate(P(Type("Target")), Value(), services, ref score));
        Assert.Equal(7, score);
        Assert.Equal(OverloadArgumentComparisonResult.ConversionFailed, Assert.Single(services.Reports));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void VoidValueAvailabilityComesFromTargetPolicy(bool inhabited)
    {
        var type = Type("Void");
        var services = new Services { RejectedVoid = inhabited ? null : type, ExpressionConversion = new Conversion(isIdentity: true, isImplicit: true) };
        var score = 0;
        Assert.Equal(inhabited, Evaluate(P(type), new BoundDefaultValueExpression(type), services, ref score));
        Assert.Equal(inhabited ? 1 : 0, services.ExpressionCalls);
    }

    [Fact]
    public void MissingArgumentTypeRejectsBeforeConversion()
    {
        var services = new Services();
        var score = 0;
        Assert.False(Evaluate(P(Type("Target")), new BoundDefaultValueExpression(null!), services, ref score));
        Assert.Equal(OverloadArgumentComparisonResult.NullArgumentType, Assert.Single(services.Reports));
    }

    [Theory]
    [InlineData(RefKind.Ref, RefKind.Ref, true)]
    [InlineData(RefKind.Out, RefKind.Out, true)]
    [InlineData(RefKind.In, RefKind.In, true)]
    [InlineData(RefKind.In, RefKind.Ref, true)]
    [InlineData(RefKind.Ref, RefKind.In, false)]
    [InlineData(RefKind.None, RefKind.Ref, false)]
    public void AddressArgumentsPreserveBorrowDirection(RefKind parameterKind, RefKind argumentKind, bool expected)
    {
        var type = Type("Storage");
        var services = new Services();
        var score = 5;
        Assert.Equal(expected, Evaluate(P(type, parameterKind), new BoundAddressOfExpression(null, type), services, ref score, kind: argumentKind));
        Assert.Equal(5, score);
        Assert.Equal(0, services.ExpressionCalls);
    }

    [Fact]
    public void RefStorageRejectsWideningEvenWithImplicitConversion()
    {
        var services = new Services { TypeConversion = new Conversion(isImplicit: true) };
        var score = 0;
        Assert.False(Evaluate(P(Type("Target"), RefKind.Ref), new BoundAddressOfExpression(null, Type("Source")), services, ref score, kind: RefKind.Ref));
        Assert.Equal(OverloadArgumentComparisonResult.RefKindMismatch, Assert.Single(services.Reports));
    }

    [Fact]
    public void RefKindAloneDoesNotMakeAValueAnAddress()
    {
        var services = new Services();
        var score = 0;
        Assert.False(Evaluate(P(Type("Target"), RefKind.Ref), Value(), services, ref score, kind: RefKind.Ref));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void InferredOutStorageAcceptsSelectedParameterType(bool discard)
    {
        var services = new Services();
        var score = 0;
        var argument = new BoundAddressOfExpression(null, Type("Unknown"), isOutDiscard: discard, isUntypedOutDeclaration: !discard);
        Assert.True(Evaluate(P(Type("Target"), RefKind.Out), argument, services, ref score, kind: RefKind.Out));
        Assert.Equal(0, score);
    }

    [Fact]
    public void AddressValueUsesTypeConversionInsteadOfExpressionConversion()
    {
        var services = new Services { TypeConversion = new Conversion(isImplicit: true, isPointer: true) };
        var score = 0;
        Assert.True(Evaluate(P(Type("Target")), new BoundAddressOfExpression(null, Type("Storage")), services, ref score));
        Assert.Equal(1, score);
        Assert.Equal(0, services.ExpressionCalls);
    }

    [Fact]
    public void ParamsElementUsesElementTypeAndExpressionConversion()
    {
        var element = Type("Element");
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_Rank", 1);
        Set(array, "get_ElementType", element);
        Set(array, "get_IsNullable", false);
        var services = new Services { ExpressionConversion = new Conversion(isImplicit: true, isNumeric: true) };
        var score = 0;
        Assert.True(ArgumentEvaluation.TryEvaluateParamsElement(P(array), Value(), services, ref score));
        Assert.Same(element, services.LastDestination);
        Assert.Equal(1, score);
    }

    [Fact]
    public void NonCollectionParamsFallbackUsesOrdinaryEvaluation()
    {
        var services = new Services { ExpressionConversion = new Conversion(isImplicit: true, isIdentity: true) };
        var score = 0;
        Assert.True(ArgumentEvaluation.TryEvaluateParamsElement(P(Type("Target")), Value(), services, ref score));
        Assert.Equal(1, services.ExpressionCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BinderCallbackControlsConcreteLambdaCompatibility(bool accepted)
    {
        var result = Type("Result");
        var target = Delegate(Method(result));
        var lambda = new BoundFunctionExpression([], result, Value(), Method(result), target, [], []);
        var services = new Services();
        var calls = 0;
        var score = 7;
        Assert.Equal(accepted, Evaluate(P(target), lambda, services, ref score, (_, actual) => { calls++; Assert.Same(lambda, actual); return accepted; }));
        Assert.Equal(1, calls);
        Assert.Equal(7, score);
        Assert.Equal(0, services.ExpressionCalls);
    }

    [Fact]
    public void LambdaWithoutCallbackChecksParameterCount()
    {
        var result = Type("Result");
        var target = Delegate(Method(result, P(result)));
        var lambda = new BoundFunctionExpression([], result, Value(), Method(result), target, [], []);
        var score = 0;
        Assert.False(Evaluate(P(target), lambda, new Services(), ref score));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MethodGroupRequiresCompatibleConstructedSignature(bool compatible)
    {
        var result = Type("Result");
        var candidate = compatible ? Method(result) : Method(result, P(result));
        var target = Delegate(Method(result));
        var group = new BoundMethodGroupExpression(null, [candidate], Type("Placeholder"));
        var services = new Services { TypeConversion = new Conversion(isIdentity: true, isImplicit: true) };
        var score = 0;
        Assert.Equal(compatible, Evaluate(P(target), group, services, ref score));
        Assert.Equal(0, services.ExpressionCalls);
        Assert.Equal(0, score);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MethodGroupWithoutNaturalTypeDoesNotConvertToObjectOrArray(bool array)
    {
        var group = new BoundMethodGroupExpression(null, [Method(Type("Result"))], Type("Placeholder"));
        var services = new Services { ExpressionConversion = new Conversion(isImplicit: true), TypeConversion = new Conversion(isImplicit: true) };
        var score = 0;
        TypeSymbol target = array ? Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array) : Type("Object");
        Assert.False(Evaluate(P(target), group, services, ref score));
        Assert.Equal(0, services.ExpressionCalls);
    }

    [Fact]
    public void NaturalMethodGroupUsesItsFunctionTypeForOrdinaryConversion()
    {
        var natural = Type("Natural");
        var group = new BoundMethodGroupExpression(null, [Method(Type("Result"))], Type("Placeholder"), () => natural);
        var services = new Services { TypeConversion = new Conversion(isImplicit: true, isReference: true) };
        var score = 0;
        Assert.True(Evaluate(P(Type("Object")), group, services, ref score));
        Assert.Same(natural, services.LastSource);
        Assert.Equal(2, score);
        Assert.Equal(0, services.ExpressionCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ByRefStorageIgnoresReferenceAnnotationsButNotNullableValues(bool valueType)
    {
        var storage = Type("Storage");
        Set(storage, "get_IsValueType", valueType);
        Set(storage, "get_IsReferenceType", !valueType);
        var services = new Services();
        var score = 0;
        Assert.Equal(!valueType, Evaluate(P(new NullableTypeSymbol(storage, null, null, null, []), RefKind.Ref),
            new BoundAddressOfExpression(null, storage), services, ref score, kind: RefKind.Ref));
    }

    [Fact]
    public void LiftedValueConversionAddsNullablePenalty()
    {
        var value = Type("Value");
        Set(value, "get_IsValueType", true);
        Set(value, "get_IsReferenceType", false);
        var services = new Services
        {
            ExpressionConversion = new Conversion(isImplicit: true),
            TypeConversion = new Conversion(isImplicit: true, isNumeric: true)
        };
        var score = 0;
        Assert.True(Evaluate(P(new NullableTypeSymbol(value, null, null, null, [])), Value(), services, ref score));
        Assert.Equal(2, score);
    }

    [Fact]
    public void CancellationPrecedesEvaluation()
    {
        var score = 0;
        Assert.Throws<OperationCanceledException>(() => Evaluate(P(Type("Target")), Value(), new Services { Cancel = true }, ref score));
    }

    private static bool Evaluate(ParameterSymbol parameter, BoundExpression argument, Services services, ref int score,
        Func<ParameterSymbol, BoundFunctionExpression, bool>? bind = null, RefKind kind = RefKind.None)
        => ArgumentEvaluation.TryEvaluateArgument(parameter, argument, kind, services, bind, ref score);

    private static BoundExpression Value() => new BoundDefaultValueExpression(Type("Value"));
    private static ParameterSymbol P(TypeSymbol type, RefKind kind = RefKind.None)
    {
        var p = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(p, "get_Type", type);
        Set(p, "get_RefKind", kind);
        return p;
    }

    private static MethodSymbol Method(TypeSymbol result, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        return method;
    }

    private static NamedTypeSymbol Delegate(MethodSymbol method)
    {
        var type = Type("Callback");
        Set(type, "get_TypeKind", TypeKind.Delegate);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(method));
        return type;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsGenericType", false);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private sealed class Functions : FunctionExpressionServices
    {
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => throw new InvalidOperationException("Unexpected signature conversion");
        public TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank, int? fixedLength)
            => throw new InvalidOperationException("Unexpected array substitution");
    }

    private sealed class Services : ArgumentEvaluationServices
    {
        public CallbackInferenceServices AsyncCallbacks => throw new InvalidOperationException("Unexpected async dependency");
        public FunctionExpressionServices FunctionExpressions { get; } = new Functions();
        public TypeSymbol? RejectedVoid { get; init; }
        public bool Cancel { get; init; }
        public Conversion ExpressionConversion { get; init; }
        public Conversion TypeConversion { get; init; }
        public int ExpressionCalls { get; private set; }
        public TypeSymbol? LastDestination { get; private set; }
        public TypeSymbol? LastSource { get; private set; }
        public List<OverloadArgumentComparisonResult> Reports { get; } = [];
        public bool IsUninhabitedVoid(TypeSymbol type) => ReferenceEquals(type, RejectedVoid);
        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public MethodSymbol? ConstructCandidate(MethodSymbol candidate, MethodSymbol invoke) => candidate;
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            LastSource = source;
            return TypeConversion;
        }
        public Conversion ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination)
        {
            ExpressionCalls++;
            LastDestination = destination;
            return ExpressionConversion;
        }
        public void ReportComparison(ParameterSymbol parameter, TypeSymbol? argumentType, OverloadArgumentComparisonResult result, string? detail) => Reports.Add(result);
    }
}
