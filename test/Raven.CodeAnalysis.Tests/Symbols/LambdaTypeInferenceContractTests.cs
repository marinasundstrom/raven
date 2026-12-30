using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class LambdaTypeInferenceContractTests
{
    [Fact]
    public void ParameterCountMismatchRejectsTheCallbackWithoutEvidence()
    {
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.False(LambdaTypeInference.TryInfer(services, Invoke([TypeParameter("T", 0)], services.Unit),
            Lambda([], services.Unit, services.Unit), bounds, null));
        Assert.Empty(bounds);
    }

    [Fact]
    public void ConcreteParametersAndReturnValuesSupplySeparateBounds()
    {
        var services = new Services();
        var input = TypeParameter("TInput", 0);
        var output = TypeParameter("TOutput", 1);
        var inputType = Type("Input");
        var resultType = Type("Result");
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([input], output),
            Lambda([inputType], resultType, resultType), bounds, null));
        Assert.Same(inputType, bounds[input]);
        Assert.Same(resultType, bounds[output]);
    }

    [Fact]
    public void IncompatibleTupleParameterShapeRejectsTheCallback()
    {
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.False(LambdaTypeInference.TryInfer(services, Invoke([Tuple(TypeParameter("T", 0))], services.Unit),
            Lambda([Tuple(Type("First"), Type("Second"))], services.Unit, services.Unit), bounds, null));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ErrorAndGenericParameterHintsSupplyNoInputEvidence(bool error)
    {
        var services = new Services();
        var parameter = TypeParameter("T", 0);
        var bounds = new TypeInferenceBounds();
        var hint = error ? services.ErrorTypeSymbol : TypeParameter("Hint", 1);
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([parameter], services.Unit),
            Lambda([hint], services.Unit, services.Unit), bounds, null));
        Assert.Empty(bounds);
    }

    [Fact]
    public void CallbackParameterBoundsRemainExactEvenWhenConversionExists()
    {
        var services = new Services();
        var first = Type("First");
        var second = Type("Second");
        services.Implicit.Add((first, second));
        var parameter = TypeParameter("T", 0);
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([parameter, parameter], services.Unit),
            Lambda([first, second], services.Unit, services.Unit), bounds, null));
        Assert.False(bounds.ContainsKey(parameter));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BodyTypeReplacesErrorOrUnfixedReturnHint(bool error)
    {
        var services = new Services();
        var parameter = TypeParameter("T", 0);
        var value = Type("Value");
        var hint = error ? services.ErrorTypeSymbol : TypeParameter("Hint", 1);
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([], parameter),
            Lambda([], hint, value), bounds, null));
        Assert.Same(value, bounds[parameter]);
    }

    [Fact]
    public void ErrorReturnAndErrorBodyLeaveResultUnfixed()
    {
        var services = new Services();
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([], TypeParameter("T", 0)),
            Lambda([], services.ErrorTypeSymbol, services.ErrorTypeSymbol), bounds, null));
        Assert.Empty(bounds);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyAsyncCallbacksUnwrapTaskResultEvidence(bool async)
    {
        var services = new Services();
        var parameter = TypeParameter("T", 0);
        var value = Type("Value");
        var task = services.Wrap(value);
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([], parameter),
            Lambda([], task, value, async), bounds, null));
        Assert.Same(async ? value : task, bounds[parameter]);
    }

    [Theory]
    [InlineData("parameter")]
    [InlineData("array")]
    [InlineData("ref")]
    [InlineData("nullable")]
    [InlineData("projection")]
    [InlineData("structural")]
    [InlineData("tuple")]
    [InlineData("named")]
    public void AsyncBodyReplacesReturnShapesThatStillContainTypeParameters(string shape)
    {
        var services = new Services();
        var target = TypeParameter("T", 0);
        var hint = TypeParameter("Hint", 1);
        Set(hint, "get_IsValueType", false);
        Set(hint, "get_IsReferenceType", true);
        Set(hint, "get_IsNullable", false);
        TypeSymbol returnShape = shape switch
        {
            "array" => Array(hint),
            "ref" => new RefTypeSymbol(hint),
            "nullable" => new NullableTypeSymbol(hint, null, null, null, []),
            "projection" => Projection(hint),
            "structural" => new StructuralFunctionTypeSymbol([], [], hint, Type("Object")),
            "tuple" => Tuple(hint),
            "named" => services.Wrap(hint),
            _ => hint
        };
        var value = Type("Value");
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([], services.Wrap(target)),
            Lambda([], services.Wrap(returnShape), value, async: true), bounds, null));
        Assert.Same(value, bounds[target]);
    }

    [Fact]
    public void ConcreteAsyncReturnShapeIsNotReplacedByProvisionalBodyType()
    {
        var services = new Services();
        var target = TypeParameter("T", 0);
        var concrete = Type("Concrete");
        var bounds = new TypeInferenceBounds();
        Assert.True(LambdaTypeInference.TryInfer(services, Invoke([], services.Wrap(target)),
            Lambda([], services.Wrap(concrete), services.Unit, async: true), bounds, null));
        Assert.Same(concrete, bounds[target]);
    }

    private static MethodSymbol Invoke(TypeSymbol[] parameters, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(method, "get_Parameters", parameters.Select(ParameterOf).ToImmutableArray());
        Set(method, "get_ReturnType", result);
        return method;
    }

    private static TypeParameterSymbol TypeParameter(string name, int ordinal)
    {
        var parameter = MetadataSymbolFixture.Parameter(name, ordinal);
        Set(parameter, "get_IsNullable", false);
        Set(parameter, "get_IsValueType", false);
        Set(parameter, "get_IsReferenceType", true);
        Set(parameter, "get_ConstraintKind", TypeParameterConstraintKind.None);
        Set(parameter, "get_BaseType", null);
        return parameter;
    }

    private static ParameterSymbol ParameterOf(TypeSymbol type)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        return parameter;
    }

    private static BoundFunctionExpression Lambda(TypeSymbol[] parameters, TypeSymbol result, TypeSymbol bodyType, bool async = false)
    {
        var symbol = Make<LambdaSymbol>(SymbolKind.Method, "Lambda");
        Set(symbol, "get_IsAsync", async);
        return new BoundFunctionExpression(parameters.Select(ParameterOf), result,
            new BoundDefaultValueExpression(bodyType), symbol, Type("Delegate"), [], []);
    }

    private static ArrayTypeSymbol Array(TypeSymbol element)
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", element);
        return array;
    }

    private static FunctionReturnTypeSymbol Projection(TypeSymbol function)
    {
        var projection = Make<FunctionReturnTypeSymbol>(SymbolKind.Type, "Return", TypeKind.Class);
        Set(projection, "get_FunctionType", function);
        return projection;
    }

    private static TupleTypeSymbol Tuple(params TypeSymbol[] elements)
    {
        var tuple = Make<TupleTypeSymbol>(SymbolKind.Type, "Tuple", TypeKind.Struct);
        Set(tuple, "get_ConstructedFrom", null);
        Set(tuple, "get_TupleElements", elements.Select(element =>
        {
            var field = Make<FieldSymbol>(SymbolKind.Field, "Item");
            Set(field, "get_Type", element);
            return field;
        }).ToImmutableArray());
        return tuple;
    }

    private static NamedTypeSymbol Type(string name, SpecialType specialType = SpecialType.None)
    {
        var type = Named("Core", name);
        Set(type, "get_SpecialType", specialType);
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

    private sealed class Services : CallbackInferenceServices
    {
        public RuntimeIterationContract? RuntimeIterationContract => null;
        public TypeSymbol ErrorTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        internal NamedTypeSymbol Unit { get; } = Type("Unit", SpecialType.System_Unit);
        private NamedTypeSymbol Task { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task);
        private NamedTypeSymbol TaskGeneric { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task_T);
        internal HashSet<(TypeSymbol, TypeSymbol)> Implicit { get; } = new();

        internal Services()
        {
            Set(TaskGeneric, "Construct", new Func<object?[]?, object?>(arguments => Wrap(Assert.Single((TypeSymbol[])arguments![0]!))));
        }

        internal NamedTypeSymbol Wrap(TypeSymbol value)
        {
            var task = Type("Task");
            Set(task, "get_OriginalDefinition", TaskGeneric);
            Set(task, "get_ConstructedFrom", TaskGeneric);
            Set(task, "get_TypeArguments", ImmutableArray.Create(value));
            return task;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => specialType switch
        {
            SpecialType.System_Threading_Tasks_Task => Task,
            SpecialType.System_Threading_Tasks_Task_T => TaskGeneric,
            SpecialType.System_Unit => Unit,
            _ => throw new InvalidOperationException("Unexpected special type lookup.")
        };
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => throw new InvalidOperationException("Unexpected metadata lookup.");
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) || Implicit.Contains((source, destination))
                ? new Conversion(isImplicit: true, isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
    }
}
