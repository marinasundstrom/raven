using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class IteratorHelperLoweringContractTests
{
    private sealed class Services : TypeInferenceMatchingServices
    {
        public NamedTypeSymbol Unit { get; } = Named("Core", "Unit");
        public Conversion Result { get; init; }
        public int Requests { get; private set; }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) =>
            specialType == SpecialType.System_Unit ? Unit : throw new InvalidOperationException();

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            Requests++;
            return Result;
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetCurrentPreservesElementAndAdaptsToObject(bool valueType)
    {
        var services = new Services();
        var element = Named("Core", "Element");
        Set(element, "get_IsValueType", valueType);
        var target = Named("Core", "Object");
        Set(target, "get_IsReferenceType", true);
        var current = Field(element);
        var direct = Returned(IteratorHelperLowering.Current(services, current, element));
        Assert.Same(current, Assert.IsType<BoundFieldAccess>(direct).Field);
        Assert.Equal(0, services.Requests);

        var adapted = Returned(IteratorHelperLowering.Current(services, current, target));
        var conversion = Assert.IsType<BoundConversionExpression>(adapted);
        Assert.True(conversion.Conversion.IsImplicit);
        Assert.Equal(valueType, conversion.Conversion.IsBoxing);
        Assert.Equal(!valueType, conversion.Conversion.IsReference);
        Assert.Equal(1, services.Requests);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetEnumeratorReturnsSameMachineWithOptionalCancellationSetup(bool withCancellation)
    {
        var services = new Services { Result = new Conversion(isImplicit: true, isReference: true) };
        var machine = Named("Core", "Machine");
        var target = Named("Core", "Enumerator");
        var setup = new BoundExpressionStatement(new BoundUnitExpression(services.Unit));
        var state = Field(Named("Core", "Int32"));
        var body = IteratorHelperLowering.GetEnumerator(services, machine, state, target,
            withCancellation ? [setup] : null);
        var statements = body.Statements.ToArray();
        Assert.Equal(withCancellation ? 3 : 2, statements.Length);
        AssertState(statements[0], state, 0);
        if (withCancellation)
            Assert.Same(setup, statements[1]);
        var result = Assert.IsType<BoundReturnStatement>(statements[^1]);
        var converted = Assert.IsType<BoundConversionExpression>(result.Expression);
        Assert.Same(target, converted.Type);
        Assert.Same(machine, Assert.IsType<BoundSelfExpression>(converted.Expression).Type);
        Assert.True(converted.Conversion.IsReference);
        Assert.Equal(1, services.Requests);
    }

    [Fact]
    public void DotNetDisposeMarksMachineFinished()
    {
        var state = Field(Named("Core", "Int32"));
        var body = IteratorHelperLowering.Dispose(state, Named("Core", "Unit"));
        Assert.Collection(body.Statements, first => AssertState(first, state, -1),
            last => Assert.Null(Assert.IsType<BoundReturnStatement>(last).Expression));
    }

    [Fact]
    public void DotNetResetUsesOnlyParameterlessInstanceConstructorWhenAvailable()
    {
        var type = Named("Core", "NotSupportedException");
        var initializer = Constructor(type);
        Set(initializer, "get_IsStatic", true);
        var other = Constructor(type, type);
        Set(type, "get_Constructors", ImmutableArray.Create(initializer, other));
        Assert.Null(Returned(IteratorHelperLowering.Reset(null)));
        Assert.Null(Returned(IteratorHelperLowering.Reset(type)));
        var empty = Constructor(type);
        Set(type, "get_Constructors", ImmutableArray.Create(initializer, other, empty));
        var statement = Assert.IsType<BoundThrowStatement>(Assert.Single(IteratorHelperLowering.Reset(type).Statements));
        Assert.Same(empty, Assert.IsType<BoundObjectCreationExpression>(statement.Expression).Constructor);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetAsyncMoveNextUsesBooleanConstructorOrClassifiedConversion(bool hasConstructor)
    {
        var services = new Services { Result = new Conversion(isImplicit: true, isUserDefined: true) };
        var machine = Named("Core", "Machine");
        var boolean = Named("Core", "Boolean");
        Set(boolean, "get_IsValueType", true);
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var method = Make<MethodSymbol>(SymbolKind.Method, "MoveNext");
        Set(method, "get_ReturnType", boolean);
        var task = Named("Core", "ValueTask");
        var ctor = Constructor(task, boolean);
        var constructors = ImmutableArray.Create(Constructor(task), Constructor(task, machine));
        Set(task, "get_Constructors", hasConstructor ? constructors.Add(ctor) : constructors);
        var result = Returned(IteratorHelperLowering.MoveNextAsync(services, machine, method, task));
        BoundExpression value;
        if (hasConstructor)
        {
            var creation = Assert.IsType<BoundObjectCreationExpression>(result);
            Assert.Same(ctor, creation.Constructor);
            value = Assert.Single(creation.Arguments);
        }
        else
        {
            var converted = Assert.IsType<BoundConversionExpression>(result);
            Assert.True(converted.Conversion.IsUserDefined);
            value = converted.Expression;
        }
        var call = Assert.IsType<BoundInvocationExpression>(value);
        Assert.Same(method, call.Method);
        Assert.Same(machine, Assert.IsType<BoundSelfExpression>(call.Receiver).Type);
        Assert.Equal(hasConstructor ? 0 : 1, services.Requests);
    }

    private static BoundExpression? Returned(BoundBlockStatement body) =>
        Assert.IsType<BoundReturnStatement>(Assert.Single(body.Statements)).Expression;

    private static void AssertState(BoundStatement statement, FieldSymbol state, int expected)
    {
        var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
        Assert.Same(state, assignment.Field);
        Assert.Equal(expected, Assert.IsType<BoundLiteralExpression>(assignment.Right).Value);
    }

    private static FieldSymbol Field(TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "field");
        Set(field, "get_Type", type);
        return field;
    }

    private static MethodSymbol Constructor(NamedTypeSymbol owner, params TypeSymbol[] types)
    {
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(ctor, "get_ContainingType", owner);
        Set(ctor, "get_IsStatic", false);
        Set(ctor, "get_Parameters", types.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", type);
            return parameter;
        }).ToImmutableArray());
        return ctor;
    }
}
