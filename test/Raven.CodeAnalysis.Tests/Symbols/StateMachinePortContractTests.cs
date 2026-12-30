using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class StateMachinePortContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CapturedParameterStorageIsDistinctFromMachineFields(bool asyncMethod)
    {
        var services = Services(false);
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var method = new SourceMethodSymbol("Run", type, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isAsync: asyncMethod);
        var parameter = new SourceParameterSymbol("state", type, method, null, null, [], []);
        method.SetParameters([parameter]);
        if (asyncMethod)
        {
            var machine = new SynthesizedAsyncStateMachineTypeSymbol(services, method, "Async");
            Assert.NotEqual(machine.StateField.Name, machine.ParameterFieldMap[parameter].Name);
        }
        else
        {
            var machine = new SynthesizedIteratorTypeSymbol(services, method, "Iterator", IteratorMethodKind.AsyncEnumerator, type);
            Assert.NotEqual(machine.StateField.Name, machine.ParameterFieldMap[parameter].Name);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RebindingSharesOnlyTheSameDeclarationAndEmitsOnce(bool asyncMethod)
    {
        var compilation = Compilation.Create("Machines");
        var services = Services(false);
        var result = services.GetSpecialType(SpecialType.System_Int32);
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        static SyntaxReference Declaration() => SyntaxTree.ParseText("func Run() {}").GetRoot().Members.Single().GetReference();
        SourceMethodSymbol MethodFor(string name, SyntaxReference reference)
            => new(name, result, [], root, null, null, [], [reference], isAsync: asyncMethod);

        NamedTypeSymbol Create(MethodSymbol method) => asyncMethod
            ? compilation.CreateAsyncStateMachine(services, method)
            : compilation.CreateIteratorStateMachine(services, method, IteratorMethodKind.AsyncEnumerator, result);
        IEnumerable<NamedTypeSymbol> Machines() => asyncMethod
            ? compilation.GetSynthesizedAsyncStateMachineTypes()
            : compilation.GetSynthesizedIteratorTypes();

        Assert.Empty(Machines());
        var declaration = Declaration();
        var original = MethodFor("Run", declaration);
        var rebound = MethodFor("Rebound", declaration);
        var first = Create(original);
        Assert.Same(first, Create(original));
        Assert.Same(first, Create(rebound));
        Assert.Same(first, Create(rebound));
        Assert.Same(first, Assert.Single(Machines()));
        var second = Create(MethodFor("Run", Declaration()));
        Assert.NotSame(first, second);
        Assert.NotEqual(first.Name, second.Name);
        Assert.Collection(Machines(), item => Assert.Same(first, item), item => Assert.Same(second, item));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnrelatedMethodsWithoutDeclarationsHaveIndependentMachines(bool asyncMethod)
    {
        var compilation = Compilation.Create("Independent");
        var services = Services(false);
        var type = services.GetSpecialType(SpecialType.System_Int32);
        NamedTypeSymbol Create(MethodSymbol method) => asyncMethod
            ? compilation.CreateAsyncStateMachine(services, method)
            : compilation.CreateIteratorStateMachine(services, method, IteratorMethodKind.AsyncEnumerator, type);

        var method = Method();
        var original = Create(method);
        Assert.Same(original, Create(method));
        Assert.NotSame(original, Create(Method()));
    }

    [Fact]
    public void ReboundAsyncMembersUseTheCurrentParameterKeys()
    {
        var compilation = Compilation.Create("AsyncRebind");
        var services = Services(false);
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        var declaration = SyntaxTree.ParseText("func Run(value: int) {}").GetRoot().Members.Single().GetReference();
        SourceMethodSymbol Bind(string name)
        {
            var method = new SourceMethodSymbol(name, type, [], root, null, null, [], [declaration], isAsync: true);
            method.SetParameters([new SourceParameterSymbol("value", type, method, null, null, [], [])]);
            return method;
        }

        var original = Bind("Run");
        var rebound = Bind("Rebound");
        var machine = compilation.CreateAsyncStateMachine(services, original);
        Assert.Same(machine, compilation.CreateAsyncStateMachine(services, rebound));
        var members = machine.GetConstructedMembers(rebound);
        Assert.Same(rebound.Parameters[0], Assert.Single(members.ParameterFields).Key);
        Assert.Same(machine.ParameterFields[0], members.ParameterFields[rebound.Parameters[0]]);
        Assert.Same(original.Parameters[0], Assert.Single(machine.GetConstructedMembers(original).ParameterFields).Key);
    }

    [Fact]
    public void IteratorRetainsEachCapturedReceiverAcrossAlternatingRequests()
    {
        var compilation = Compilation.Create("Machines");
        var services = Services(false);
        var element = services.GetSpecialType(SpecialType.System_Int32);
        var other = services.GetSpecialType(SpecialType.System_String);
        var method = new SourceMethodSymbol("Run", element, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: false);
        SynthesizedIteratorTypeSymbol Iterator(TypeSymbol receiver)
            => compilation.CreateIteratorStateMachine(services, method, IteratorMethodKind.AsyncEnumerator, element, receiver);

        var first = Iterator(element);
        var second = Iterator(other);
        Assert.Same(element, first.ThisField!.Type);
        Assert.Same(other, second.ThisField!.Type);
        Assert.Same(first, Iterator(element));
        Assert.Same(second, Iterator(other));
        Assert.Collection(compilation.GetSynthesizedIteratorTypes(),
            item => Assert.Same(first, item), item => Assert.Same(second, item));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AsyncConstructionRetainsPolicyOwnerAndHoistedFields(bool heap)
    {
        var services = Services(heap);
        var method = Method();
        var state = new SynthesizedAsyncStateMachineTypeSymbol(services, method, "State");
        Assert.Equal(heap ? TypeKind.Class : TypeKind.Struct, state.TypeKind);
        Assert.Same(services, state.Services);
        Assert.Same(method, state.AsyncMethod);
        Assert.Same(state, state.Constructor.ContainingType);
        Assert.Same(state, state.GetConstructedStateMachine(method));
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var field = state.AddHoistedLocal("temp", type, requiresDispose: true);
        Assert.Same(type, field.Type);
        Assert.Same(state, field.ContainingType);
        Assert.Same(field, Assert.Single(state.HoistedLocals));
        Assert.Same(field, Assert.Single(state.HoistedLocalsToDispose));
        Assert.Equal(state.GetBuilderMembers(method), state.GetBuilderMembers(method));
        Assert.Throws<ArgumentException>(() => state.GetConstructedStateMachine(Method()));
    }

    [Fact]
    public void AsyncIteratorRetainsElementTypeAndMissingRuntimeFallbacks()
    {
        var services = Services(false);
        var method = Method();
        var element = services.GetSpecialType(SpecialType.System_Int32);
        var state = new SynthesizedIteratorTypeSymbol(services, method, "Iterator", IteratorMethodKind.AsyncEnumerator, element);
        Assert.Same(services, state.Services);
        Assert.Same(method, state.IteratorMethod);
        Assert.Same(element, state.ElementType);
        Assert.Same(element, state.CurrentField.Type);
        Assert.Same(state, state.GetConstructedStateMachine(method));
        Assert.NotNull(state.AsyncMoveNextMethod);
        Assert.NotNull(state.AsyncDisposeMethod);
        Assert.Null(state.DisposeMethod);
        Assert.Null(state.NonGenericCurrentProperty);
        Assert.Empty(state.Interfaces);
        var field = state.AddHoistedLocal("temp", element);
        Assert.Same(field, Assert.Single(state.HoistedLocals));
    }

    [Fact]
    public void AsyncGenericParametersMapInBothDirectionsAndCacheConstructedMembers()
    {
        var services = Services(false);
        var method = Method();
        var parameter = new SourceTypeParameterSymbol("T", method, null, null, [], [], 0,
            TypeParameterConstraintKind.None, [], VarianceKind.None);
        method.SetTypeParameters([parameter]);
        var state = new SynthesizedAsyncStateMachineTypeSymbol(services, method, "GenericState");
        var mapped = Assert.Single(state.TypeParameters);
        Assert.Same(state, mapped.ContainingSymbol);
        Assert.True(state.TryMapToStateMachineTypeParameter(parameter, out var stateParameter));
        Assert.Same(mapped, stateParameter);
        Assert.True(state.TryMapToAsyncMethodTypeParameter(mapped, out var sourceParameter));
        Assert.Same(parameter, sourceParameter);
        Assert.Same(mapped, state.SubstituteAsyncMethodTypeParameters(parameter));
        Assert.Same(parameter, state.SubstituteStateMachineTypeParameters(mapped));
        var returningParameter = new SourceMethodSymbol("Return", parameter, [], method, null, null, [], []);
        var mappedMethod = state.SubstituteAsyncMethodTypeParameters(returningParameter);
        Assert.NotSame(returningParameter, mappedMethod);
        Assert.Same(mapped, mappedMethod.ReturnType);
        Assert.Same(mappedMethod, state.SubstituteAsyncMethodTypeParameters(mappedMethod));
        Assert.Same(parameter, state.SubstituteStateMachineTypeParameters(mappedMethod).ReturnType);
        var first = state.GetConstructedMembers(method);
        var second = state.GetConstructedMembers(method);
        Assert.Same(first.StateMachineType, second.StateMachineType);
        Assert.Same(first.Constructor, second.Constructor);
        Assert.Same(first.BuilderField, second.BuilderField);
    }

    [Fact]
    public void StateMachineDataRecordsPreserveValueEqualityAndValidation()
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "builder");
        var builder = new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(field, null, null, null, null, null, null, null);
        var equalBuilder = new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(field, null, null, null, null, null, null, null);
        Assert.True(builder == equalBuilder);
        var otherField = Make<FieldSymbol>(SymbolKind.Field, "other");
        Assert.True(builder != new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(otherField, null, null, null, null, null, null, null));
        Assert.Equal(builder.GetHashCode(), equalBuilder.GetHashCode());
        var method = Method();
        var type = Named("Test", "State");
        var fields = ImmutableDictionary<ParameterSymbol, FieldSymbol>.Empty;
        var members = new SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers(type, method, method, field, field, null, fields, builder, builder);
        var equalMembers = new SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers(type, method, method, field, field, null, fields, equalBuilder, equalBuilder);
        Assert.True(members == equalMembers);
        Assert.True(members != new SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers(type, method, method, otherField, field, null, fields, builder, builder));
        Assert.Equal(members.GetHashCode(), equalMembers.GetHashCode());
        var source = MetadataSymbolFixture.Parameter("T", 0);
        var target = MetadataSymbolFixture.Parameter("TState", 0);
        var mapping = new SynthesizedAsyncStateMachineTypeSymbol.TypeParameterMapping(source, target);
        Assert.True(mapping == new SynthesizedAsyncStateMachineTypeSymbol.TypeParameterMapping(source, target));
        Assert.True(mapping != new SynthesizedAsyncStateMachineTypeSymbol.TypeParameterMapping(target, source));
        Assert.Throws<ArgumentNullException>(() => new SynthesizedAsyncStateMachineTypeSymbol.TypeParameterMapping(null!, target));
        Assert.Throws<ArgumentNullException>(() => new SynthesizedAsyncStateMachineTypeSymbol.TypeParameterMapping(source, null!));
    }

    private sealed class InitializerVisitor : BoundTreeRewriter
    {
        public override BoundNode VisitDefaultValueExpression(BoundDefaultValueExpression node)
            => new BoundDefaultValueExpression(node.Type!);
    }

    private static BoundExpressionStatement Suspend(TypeSymbol type) =>
        new(new BoundAwaitExpression(new BoundDefaultValueExpression(type), type, type,
            Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"), Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted")));

    [Fact]
    public void AsyncStorageMapsGenericFieldsAndFiltersOnlyCapturedLocals()
    {
        var method = Method();
        var parameter = new SourceTypeParameterSymbol("T", method, null, null, [], [], 0,
            TypeParameterConstraintKind.None, [], VarianceKind.None);
        method.SetTypeParameters([parameter]);
        var machine = new SynthesizedAsyncStateMachineTypeSymbol(Services(false), method, "State");
        machine.AddHoistedLocal("<>local8", parameter);
        machine.AddHoistedLocal("<>awaiter20", parameter);
        machine.AddHoistedLocal("<>localTemp", parameter);
        var storage = new AsyncLocalStorage(machine);
        var first = new SourceLocalSymbol("value", parameter, true, method, machine, null, [], []);
        var second = new SourceLocalSymbol("second", parameter, true, method, machine, null, [], []);
        var other = new SourceLocalSymbol("value", parameter, true, method, machine, null, [], []);
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(first, null), new BoundVariableDeclarator(second, null)]);
        storage.Capture(new BoundBlockStatement([declaration, Suspend(parameter)], [second]));
        var field = storage.Find(first)!;
        Assert.Equal("<>local9", field.Name);
        Assert.Same(Assert.Single(machine.TypeParameters), field.Type);
        Assert.Equal("<>local10", storage.Find(second)!.Name);
        Assert.Same(storage.Find(second), Assert.Single(machine.HoistedLocalsToDispose));
        Assert.Null(storage.Find(other));
        ImmutableArray<LocalSymbol> unchanged = [other];
        Assert.True(unchanged == storage.FilterLocalsToDispose(unchanged));
        Assert.Same(other, Assert.Single(storage.FilterLocalsToDispose([first, other, second])));
        Assert.Same(other, Assert.Single(storage.FilterLocalsToDispose([other, first, second])));
        Assert.Empty(storage.FilterLocalsToDispose([first, second]));
        Assert.Empty(Assert.IsType<BoundBlockStatement>(storage.RewriteDeclaration(new InitializerVisitor(), declaration)).Statements);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AsyncStoragePreservesMixedDeclarationOrderAndFixedStorage(bool heap)
    {
        var method = Method();
        var machine = new SynthesizedAsyncStateMachineTypeSymbol(Services(heap), method, "State");
        var type = machine.Services.GetSpecialType(SpecialType.System_Int32);
        var storage = new AsyncLocalStorage(machine);
        var before = new SourceLocalSymbol("before", type, true, method, machine, null, [], []);
        var captured = new SourceLocalSymbol("captured", type, true, method, machine, null, [], []);
        var after = new SourceLocalSymbol("after", type, true, method, machine, null, [], []);
        var middle = new BoundVariableDeclarator(captured, new BoundDefaultValueExpression(type));
        storage.Capture(new BoundBlockStatement([new BoundLocalDeclarationStatement([middle]), Suspend(type)]));
        var address = new BoundAddressOfExpression(before, type);
        var first = new BoundVariableDeclarator(before, new BoundDefaultValueExpression(type), address, before);
        var last = new BoundVariableDeclarator(after, null);
        var visitor = new InitializerVisitor();
        var unchanged = new BoundLocalDeclarationStatement([last]);
        Assert.Same(unchanged, storage.RewriteDeclaration(visitor, unchanged));
        var declaration = new BoundLocalDeclarationStatement([first, middle, last], isUsing: true);
        var block = Assert.IsType<BoundBlockStatement>(storage.RewriteDeclaration(visitor, declaration));
        var items = block.Statements.ToArray();
        Assert.Equal(3, items.Length);
        var leading = Assert.IsType<BoundLocalDeclarationStatement>(items[0]);
        Assert.True(leading.IsUsing);
        var updated = Assert.Single(leading.Declarators);
        Assert.Same(before, updated.Local);
        Assert.NotSame(first.Initializer, updated.Initializer);
        Assert.Same(address, updated.FixedAddressInitializer);
        Assert.Same(before, updated.FixedPinnedLocal);
        var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(items[1]).Expression);
        Assert.Same(storage.Find(captured), assignment.Field);
        Assert.Equal(machine.IsValueType, assignment.RequiresReceiverAddress);
        var trailing = Assert.IsType<BoundLocalDeclarationStatement>(items[2]);
        Assert.True(trailing.IsUsing);
        Assert.Same(last, Assert.Single(trailing.Declarators));
    }

    private static SourceMethodSymbol Method()
    {
        var result = Named("Test", "Result");
        Set(result, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(result, "get_Arity", 0);
        return new("Run", result, [], Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], isAsync: true);
    }

    internal static StateMachineServices Services(bool heap)
    {
        var services = Make<StateMachineServices>(SymbolKind.Namespace, "Services");
        var types = new Dictionary<SpecialType, NamedTypeSymbol>();
        NamedTypeSymbol Type(SpecialType special)
        {
            if (types.TryGetValue(special, out var existing))
                return existing;
            var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString(), TypeKind.Class);
            Set(type, "get_SpecialType", special);
            Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
            Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(type, "get_Arity", 0);
            Set(type, "get_ConstructedFrom", type);
            Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
            Set(type, "get_IsReferenceType", true);
            types.Add(special, type);
            return type;
        }
        Set(services, "get_UseHeapAsyncStateMachines", heap);
        Set(services, "get_CaptureAsyncExceptions", true);
        Set(services, "GetSpecialType", (Func<object?[]?, object?>)(args => Type((SpecialType)args![0]!)));
        Set(services, "GetTypeByMetadataName", null);
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Set(services, "get_ErrorTypeSymbol", error);
        return services;
    }
}
