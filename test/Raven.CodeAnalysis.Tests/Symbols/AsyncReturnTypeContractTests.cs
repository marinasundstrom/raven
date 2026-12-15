using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class AsyncReturnTypeContractTests
{
    [Fact]
    public void CompletionAndMissingBodyTypesUseTask()
    {
        var services = new Services();
        foreach (var type in new TypeSymbol?[] { null, services.ErrorTypeSymbol, services.Unit, Type("Void", SpecialType.System_Void) })
            Assert.Same(services.Task, AsyncReturnTypeUtilities.InferAsyncReturnType(services, type));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(null));
        Assert.True(AsyncReturnTypeUtilities.IsValidAsyncReturnType(services.ErrorTypeSymbol));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(services.ErrorTypeSymbol, allowErrorType: false));
    }

    [Fact]
    public void ValueResultConstructsTaskOnceAndExistingTaskShapeIsPreserved()
    {
        var services = new Services();
        var value = Type("Value");
        var result = AsyncReturnTypeUtilities.InferAsyncReturnType(services, value);
        Assert.Same(value, Assert.Single(((NamedTypeSymbol)result).TypeArguments));
        Assert.Same(services.TaskGeneric, result.OriginalDefinition);
        Assert.Same(result, AsyncReturnTypeUtilities.InferAsyncReturnType(services, result));
        Assert.Same(value, AsyncReturnTypeUtilities.ExtractAsyncResultType(services, result));
        Assert.True(AsyncReturnTypeUtilities.IsValidAsyncReturnType(result));
        Assert.Same(services.Unit, AsyncReturnTypeUtilities.ExtractAsyncResultType(services, services.Task));
        Assert.Null(AsyncReturnTypeUtilities.ExtractAsyncResultType(services, value));
        Assert.True(AsyncReturnTypeUtilities.IsNonGenericTaskLike(services.Task));
        Assert.False(AsyncReturnTypeUtilities.IsNonGenericTaskLike(result));
        Assert.Equal(1, services.Constructions);
    }

    [Fact]
    public void MissingGenericTaskDefinitionFallsBackToTask()
    {
        var services = new Services();
        Set(services.TaskGeneric, "get_TypeKind", TypeKind.Error);
        Assert.Same(services.Task, AsyncReturnTypeUtilities.InferAsyncReturnType(services, Type("Value")));
        Assert.Equal(0, services.Constructions);
    }

    [Fact]
    public void SuggestedAsyncReturnDisplayUsesTaskAndItsValueArgument()
    {
        var services = new Services();
        Assert.Contains("Task", AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(services, null));
        Assert.Contains("Value", AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(services, Type("Value")));
        Assert.Equal(1, services.Constructions);
    }

    [Fact]
    public void LiteralReturnsCollapseToTheirUnderlyingType()
    {
        var value = Type("Int32", SpecialType.System_Int32);
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        var block = new BoundBlockStatement([
            new BoundReturnStatement(Expression(new LiteralTypeSymbol(value, 1, assembly))),
            new BoundReturnStatement(Expression(new LiteralTypeSymbol(value, 2, assembly)))]);
        Assert.Same(value, ReturnTypeCollector.Infer(block));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ValueTaskMetadataNamesRequireTheFrameworkNamespace(bool generic)
    {
        var services = new Services();
        var name = generic ? "ValueTask`1" : "ValueTask";
        var definition = Type(name);
        Set(definition, "get_Arity", generic ? 1 : 0);
        Set(definition, "get_ContainingNamespace", Namespace("System.Threading.Tasks"));
        var value = Type("Value");
        var task = generic ? Constructed(definition, value) : definition;
        Assert.True(AsyncReturnTypeUtilities.IsValidAsyncReturnType(task));
        Assert.Same(task, AsyncReturnTypeUtilities.InferAsyncReturnType(services, task));
        Assert.Same(generic ? value : services.Unit, AsyncReturnTypeUtilities.ExtractAsyncResultType(services, task));
        Set(definition, "get_ContainingNamespace", Namespace("Other.Threading.Tasks"));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(task));
        Assert.Null(AsyncReturnTypeUtilities.ExtractAsyncResultType(services, task));
    }

    [Theory]
    [InlineData("IAsyncEnumerable`1", true)]
    [InlineData("IAsyncEnumerator`1", true)]
    [InlineData("Other`1", false)]
    public void AsyncIteratorReturnValidationChecksNominalIdentity(string name, bool expected)
    {
        var type = Type(name);
        Set(type, "get_ContainingNamespace", Namespace("System.Collections.Generic"));
        Assert.Equal(expected, AsyncReturnTypeUtilities.IsValidAsyncReturnType(type));
        Set(type, "get_ContainingNamespace", Namespace("Other.Collections.Generic"));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(type));
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(true, false, false)]
    [InlineData(true, false, true)]
    [InlineData(true, true, true)]
    public void RuntimeGeneratorRecognitionRequiresCapabilityAssemblyAndInterface(bool enabled, bool enumerator, bool correctAssembly)
    {
        var services = new Services();
        services.RuntimeIterationContract = new("Native", "Iterable", "Iterator",
            Async: new("AsyncIterable", "AsyncIterator", AllowGeneratorBodies: enabled));
        var definition = Type(enumerator ? "AsyncIterator" : "AsyncIterable");
        Set(definition, "get_TypeKind", TypeKind.Interface);
        Set(definition, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, correctAssembly ? "Native" : "Other"));
        services.Metadata[definition.Name] = definition;
        var value = Type("Value");
        var candidate = Constructed(definition, value);
        var expected = enabled && correctAssembly;
        Assert.Equal(expected, AsyncReturnTypeUtilities.TryGetRuntimeIterator(services, candidate, out var kind, out var element));
        Assert.Equal(expected ? enumerator ? IteratorMethodKind.AsyncEnumerator : IteratorMethodKind.AsyncEnumerable : IteratorMethodKind.None, kind);
        Assert.Same(expected ? value : services.ErrorTypeSymbol, element);
        Set(definition, "get_TypeKind", TypeKind.Class);
        Assert.False(AsyncReturnTypeUtilities.TryGetRuntimeIterator(services, candidate, out _, out _));
        services.RuntimeIterationContract = null;
        Assert.False(AsyncReturnTypeUtilities.TryGetRuntimeIterator(services, candidate, out _, out _));
    }

    [Fact]
    public void ReturnCollectorPreservesReturnValuesThroughUnitConversions()
    {
        var services = new Services();
        var value = Type("Value");
        var returned = new BoundConversionExpression(Expression(value), services.Unit, new Conversion(isImplicit: true));
        var block = new BoundBlockStatement([new BoundReturnStatement(returned)]);
        Assert.Same(value, ReturnTypeCollector.Infer(block));
        var asyncType = Assert.IsAssignableFrom<NamedTypeSymbol>(ReturnTypeCollector.InferAsync(services, block));
        Assert.Same(value, Assert.Single(asyncType.TypeArguments));
    }

    [Fact]
    public void ReturnCollectorUsesTailValuesAndCompleteConditionalBranches()
    {
        var value = Type("Value");
        var condition = Expression(Type("Boolean"));
        var tail = new BoundExpressionStatement(Expression(value));
        Assert.Same(value, ReturnTypeCollector.Infer(new BoundBlockStatement([tail])));
        Assert.Same(value, ReturnTypeCollector.Infer(new BoundBlockStatement([
            new BoundIfStatement(condition, new BoundBlockStatement([tail]), tail)])));
        Assert.Null(ReturnTypeCollector.Infer(new BoundBlockStatement([new BoundIfStatement(condition, tail)])));
        Assert.Null(ReturnTypeCollector.Infer(new BoundBlockStatement([new BoundReturnStatement(null)])));
    }

    [Fact]
    public void ReturnCollectorSkipsNestedLambdaBodiesAndNonTailExpressions()
    {
        var value = Type("Value");
        var body = new BoundBlockExpression([new BoundReturnStatement(Expression(value))], Type("Unit"));
        var lambda = new BoundFunctionExpression([], value, body, Make<Symbol>(SymbolKind.Method, "Lambda"),
            Type("Delegate"), [], []);
        Assert.Null(ReturnTypeCollector.Infer(new BoundExpressionStatement(lambda)));
        Assert.Same(lambda.Type, ReturnTypeCollector.Infer(new BoundReturnStatement(lambda)));
        Assert.Null(ReturnTypeCollector.Infer(new BoundBlockStatement([
            new BoundExpressionStatement(Expression(value)), new BoundReturnStatement(null)])));
        Assert.Same(value, ReturnTypeCollector.Infer(Expression(value)));
    }

    [Fact]
    public void AwaitlessRewritePreservesNestedFunctionsAndBlockScope()
    {
        var services = new Services();
        var completed = Make<PropertySymbol>(SymbolKind.Property, "CompletedTask");
        Set(completed, "get_Type", services.Task);
        Set(completed, "get_IsStatic", true);
        Set(services.Task, "GetMembers", ImmutableArray.Create<Symbol>(completed));
        var value = Type("Value");
        var nestedBody = new BoundBlockExpression([new BoundReturnStatement(Expression(value))], services.Unit);
        var lambda = new BoundFunctionExpression([], value, nestedBody, Make<Symbol>(SymbolKind.Method, "Lambda"),
            Type("Delegate"), [], []);
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var body = new BoundBlockStatement([new BoundExpressionStatement(lambda), new BoundReturnStatement(null)],
            [local], introduceILScope: false);
        var result = AwaitlessAsyncRewriter.RewriteBlock(services, services.Task, body);
        Assert.False(result.IntroduceILScope);
        Assert.Same(local, Assert.Single(result.LocalsToDispose));
        Assert.Same(lambda, Assert.IsType<BoundExpressionStatement>(result.Statements.First()).Expression);
        var returned = Assert.IsType<BoundReturnStatement>(result.Statements.Last());
        Assert.Same(completed, Assert.IsType<BoundMemberAccessExpression>(returned.Expression).Member);
    }

    [Fact]
    public void AwaitlessGenericReturnsShareOneConstructedFactory()
    {
        var services = new Services();
        var value = Type("Value");
        var task = Constructed(services.TaskGeneric, value);
        var factory = Make<MethodSymbol>(SymbolKind.Method, "FromResult");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "result");
        Set(parameter, "get_Type", value);
        Set(factory, "get_Parameters", ImmutableArray.Create(parameter));
        Set(factory, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Set(factory, "get_IsStatic", true);
        Set(factory, "get_ReturnType", task);
        Set(factory, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var constructions = 0;
        Set(factory, "Construct", new Func<object?[]?, object?>(_ =>
        {
            constructions++;
            return factory;
        }));
        Set(services.Task, "GetMembers", ImmutableArray.Create<Symbol>(factory));
        var block = new BoundBlockExpression([new BoundReturnStatement(Expression(value)),
            new BoundReturnStatement(Expression(value))], services.Unit, introduceILScope: false);
        var result = Assert.IsType<BoundBlockExpression>(AwaitlessAsyncRewriter.RewriteLambdaBody(services, task, block));
        Assert.False(result.IntroduceILScope);
        Assert.Equal(1, constructions);
        Assert.All(result.Statements.Cast<BoundReturnStatement>(), statement =>
            Assert.Same(factory, Assert.IsType<BoundInvocationExpression>(statement.Expression).Method));
    }

    [Fact]
    public void AwaitlessValueTaskCompletesAfterTheExpressionAndPreservesExistingTaskValues()
    {
        var services = new Services();
        var task = Type("ValueTask");
        Set(task, "get_ContainingNamespace", Namespace("System.Threading.Tasks"));
        var effect = Expression(services.Unit);
        var result = Assert.IsType<BoundBlockExpression>(AwaitlessAsyncRewriter.RewriteLambdaBody(services, task, effect));
        Assert.Same(effect, Assert.IsType<BoundExpressionStatement>(result.Statements.First()).Expression);
        Assert.Same(task, Assert.IsType<BoundExpressionStatement>(result.Statements.Last()).Expression.Type);
        var existing = Expression(task);
        Assert.Same(existing, AwaitlessAsyncRewriter.RewriteLambdaBody(services, task, existing));
    }

    [Fact]
    public void UnsupportedAsyncReturnLeavesTheOriginalBlockAlone()
    {
        var body = new BoundBlockStatement([new BoundReturnStatement(null)]);
        Assert.Same(body, AwaitlessAsyncRewriter.RewriteBlock(new Services(), Type("Other"), body));
    }

    private static BoundExpression Expression(TypeSymbol type) => new BoundDefaultValueExpression(type);

    private static NamedTypeSymbol Constructed(NamedTypeSymbol definition, TypeSymbol value)
    {
        var result = Type(definition.Name);
        Set(result, "get_OriginalDefinition", definition);
        Set(result, "get_ConstructedFrom", definition);
        Set(result, "get_TypeArguments", ImmutableArray.Create(value));
        Set(result, "get_Arity", definition.Arity);
        Set(result, "get_TypeParameters", definition.TypeParameters);
        Set(result, "get_IsGenericType", definition.Arity > 0);
        return result;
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

    private static NamedTypeSymbol Type(string name, SpecialType specialType = SpecialType.None)
    {
        var type = Named("Core", name);
        Set(type, "get_SpecialType", specialType);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_UnderlyingTupleType", null);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private sealed class Services : AwaitlessAsyncServices
    {
        public RuntimeIterationContract? RuntimeIterationContract { get; set; }
        public TypeSymbol ErrorTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        internal NamedTypeSymbol Task { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task);
        internal NamedTypeSymbol TaskGeneric { get; } = Type("Task`1", SpecialType.System_Threading_Tasks_Task_T);
        internal NamedTypeSymbol Unit { get; } = Type("Unit", SpecialType.System_Unit);
        internal Dictionary<string, NamedTypeSymbol> Metadata { get; } = new();
        internal int Constructions { get; private set; }

        internal Services()
        {
            Set(TaskGeneric, "get_Arity", 1);
            Set(TaskGeneric, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
            Set(TaskGeneric, "get_IsGenericType", true);
            Set(TaskGeneric, "Construct", new Func<object?[]?, object?>(arguments =>
            {
                Constructions++;
                return Constructed(TaskGeneric, Assert.Single((TypeSymbol[])arguments![0]!));
            }));
        }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => specialType switch
        {
            SpecialType.System_Threading_Tasks_Task => Task,
            SpecialType.System_Threading_Tasks_Task_T => TaskGeneric,
            SpecialType.System_Unit => Unit,
            _ => throw new InvalidOperationException("Unexpected special type.")
        };
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
            ReferenceEquals(source, destination) ? new Conversion(isImplicit: true, isIdentity: true) : default;

        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => Metadata.GetValueOrDefault(metadataName);
    }
}
