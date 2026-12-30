using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncLambdaClosureTests
{
    private readonly NamedTypeSymbol _frame = Named("Core", "Example.<>c__DisplayClass_Run");
    private readonly NamedTypeSymbol _owner;
    private readonly SynthesizedAsyncStateMachineTypeSymbol _machine;
    private readonly SourceLocalSymbol _local;
    private readonly AsyncLambdaClosureRewriter _rewriter;

    public AsyncLambdaClosureTests()
    {
        var services = StateMachinePortContractTests.Services(false);
        _owner = services.GetSpecialType(SpecialType.System_Object);
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var lambda = new SourceLambdaSymbol([], type, _owner, isAsync: true);
        _local = new SourceLocalSymbol("value", type, true, lambda, _owner, null, [], []);
        lambda.SetCapturedVariables([_local]);
        _machine = new SynthesizedAsyncStateMachineTypeSymbol(services, lambda, "Machine", _frame);
        _rewriter = new AsyncLambdaClosureRewriter(_machine, _machine.ThisField!);
    }

    private FieldSymbol Field(string name, NamedTypeSymbol owner, bool isStatic = false)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", _local.Type);
        Set(field, "get_ContainingType", owner);
        Set(field, "get_IsStatic", isStatic);
        return field;
    }

    private BoundExpression Rewrite(BoundExpression expression)
    {
        var body = _rewriter.Rewrite(new BoundBlockStatement([new BoundExpressionStatement(expression)]));
        return Assert.IsType<BoundExpressionStatement>(Assert.Single(body.Statements)).Expression;
    }

    [Fact]
    public void ClosureSelfAndCapturedFieldUseTheMachineCapture()
    {
        var field = Field("<value>__0", _frame);
        var original = new BoundFieldAccess(field, BoundExpressionReason.TypeMismatch);
        var read = Assert.IsType<BoundMemberAccessExpression>(Rewrite(original));
        Assert.Same(field, read.Member);
        Assert.Equal(original.Reason, read.Reason);
        var capture = Assert.IsType<BoundMemberAccessExpression>(read.Receiver);
        Assert.Same(_machine.ThisField, capture.Member);
        Assert.Same(_machine, Assert.IsType<BoundSelfExpression>(capture.Receiver).Type);
        Assert.Same(_machine.ThisField, Assert.IsType<BoundMemberAccessExpression>(Rewrite(new BoundSelfExpression(_frame))).Member);
        Assert.Empty(_machine.HoistedLocals);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExplicitFrameReceiverIsPreserved(bool memberAccess)
    {
        var other = new BoundLocalAccess(new SourceLocalSymbol("other", _frame, false, _owner, _owner, null, [], []));
        var field = Field("<value>__0", _frame);
        BoundExpression original = memberAccess ? new BoundMemberAccessExpression(other, field) : new BoundFieldAccess(other, field);
        Assert.Same(original, Rewrite(original));
        Assert.Empty(_machine.HoistedLocals);
    }

    [Fact]
    public void StaticFieldOnClosureTypeDoesNotAcquireAReceiver()
    {
        var read = new BoundFieldAccess(Field("Shared", _frame, isStatic: true));
        Assert.Same(read, Rewrite(read));
    }

    [Theory]
    [InlineData("<Value>k__BackingField")]
    [InlineData("<value>")]
    [InlineData("<value>__notAnOrdinal")]
    public void UnrelatedFieldNamesDoNotAllocateHoists(string name)
    {
        var read = new BoundFieldAccess(Field(name, _owner));
        Assert.Same(read, Rewrite(read));
        Assert.Empty(_machine.HoistedLocals);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CapturedLocalReusesItsStorageAcrossBothPasses(bool existing)
    {
        var previous = existing ? _machine.AddHoistedLocal("prior", _local.Type, local: _local) : null;
        var field = Field("<value>__12", _owner);
        var first = Assert.IsType<BoundMemberAccessExpression>(Rewrite(new BoundFieldAccess(field)));
        var second = Assert.IsType<BoundMemberAccessExpression>(Rewrite(new BoundMemberAccessExpression(null, field)));
        Assert.Same(first.Member, second.Member);
        Assert.Same(first.Member, Assert.Single(_machine.HoistedLocals));
        Assert.True(_machine.TryGetHoistedLocalField(_local, out var stored));
        Assert.Same(stored, first.Member);
        if (existing)
            Assert.Same(previous, stored);
    }
}
