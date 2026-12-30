using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorLocalStorageContractTests
{
    private readonly SynthesizedIteratorTypeSymbol _machine;
    private readonly IteratorLocalStorage _storage;
    private readonly TypeSymbol _type;
    private readonly TypeSymbol _unit;

    public IteratorLocalStorageContractTests()
    {
        var services = StateMachinePortContractTests.Services(false);
        _type = services.GetSpecialType(SpecialType.System_Int32);
        _unit = services.GetSpecialType(SpecialType.System_Unit);
        var method = new SourceMethodSymbol("Values", _type, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true, isAsync: true);
        _machine = new SynthesizedIteratorTypeSymbol(services, method, "Iterator", IteratorMethodKind.AsyncEnumerator, _type);
        _storage = new IteratorLocalStorage(_machine, _machine.AsyncMoveNextMethod!, _unit);
    }

    private SourceLocalSymbol Local(string name) =>
        new(name, _type, true, _machine.IteratorMethod, null, null, [], []);

    [Fact]
    public void DiscoveryReusesFieldsAndSkipsNestedCallables()
    {
        var local = Local("value");
        var nested = Local("nested");
        var loop = Local("item");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var lambda = new BoundFunctionExpression([], _type, new BoundLocalAccess(nested), method, _type, [], []);
        var assignment = new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), new BoundVariableExpression(local), _unit);
        var body = new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)]),
            new BoundFunctionStatement(method),
            new BoundExpressionStatement(lambda),
            new BoundForStatement(loop, ForIterationInfo.ForNonGeneric(_type), new BoundLocalAccess(local),
                new BoundAssignmentStatement(assignment))
        ]);
        _storage.VisitBlockStatement(body);
        _storage.VisitBlockStatement(body);

        Assert.Equal(2, _machine.HoistedLocalCount);
        Assert.False(_machine.TryGetHoistedLocalField(nested, out _));
        Assert.True(_machine.TryGetHoistedLocalField(local, out var field));
        Assert.True(_machine.TryGetHoistedLocalField(loop, out var loopField));
        Assert.NotSame(field, loopField);
        Assert.Same(field, _storage.Access(local).Field);
        var write = Assert.IsType<BoundFieldAssignmentExpression>(_storage.Assign(local, new BoundDefaultValueExpression(_type)).Expression);
        Assert.Same(field, write.Field);
        Assert.Same(_machine, write.Receiver!.Type);
    }

    [Fact]
    public void RewritingAnExistingMachineUsesItsRegisteredStorage()
    {
        var local = Local("value");
        var existing = _machine.AddHoistedLocal("_local0", _type, local);
        _storage.VisitLocalAccess(new BoundLocalAccess(local));
        Assert.Same(existing, _storage.Access(local).Field);
        var next = _storage.CreateTemp("index", _type);
        Assert.NotEqual(existing.Name, _storage.Access(next).Field.Name);
        Assert.Equal(2, _machine.HoistedLocalCount);
    }

    [Fact]
    public void TemporaryFieldsPreserveEarlierSnapshotsAndSourceIdentity()
    {
        var original = _storage.Access(Local("index")).Field;
        var snapshot = _machine.HoistedLocals;
        var first = _storage.CreateTemp("index", _type);
        var second = _storage.CreateTemp("index", _type);
        Assert.Same(_machine.AsyncMoveNextMethod, first.ContainingSymbol);
        Assert.Same(original, Assert.Single(snapshot));
        Assert.NotEqual(first.Name, second.Name);
        var fields = _machine.HoistedLocals;
        Assert.Equal(3, fields.Length);
        Assert.Equal(3, fields.Select(field => field.Name).Distinct().Count());
        Assert.Same(fields[1], _storage.Access(first).Field);
        Assert.Same(fields[2], _storage.Access(second).Field);
    }
}
