using System.Collections.Immutable;

using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncLoopLoweringContractTests
{
    private sealed class Host : AsyncLoopLoweringServices
    {
        internal PortableLoopLoweringContractTests.Services Operators { get; } = new();
        internal UseDisposalContractTests.Services Disposal { get; } = new();
        internal List<LabelSymbol> Labels { get; } = [];
        internal List<BoundExpression> Values { get; } = [];
        internal AsyncLoopLowering Pass(bool exceptions = true) => new(this, Operators, Disposal, exceptions);

        public LocalSymbol Temporary(string name, TypeSymbol type) => Operators.Temporary(name, type, true);

        public LabelSymbol Label(string name)
        {
            var label = Operators.Label(name);
            Set(label, "get_Locations", ImmutableArray<Location>.Empty);
            Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
            Labels.Add(label);
            return label;
        }

        public BoundExpression Convert(BoundExpression value, TypeSymbol type)
        {
            Values.Add(value);
            return ReferenceEquals(value.Type, type) ? value : new BoundConversionExpression(value, type, new Conversion(isNumeric: true));
        }
    }

    [Fact]
    public void AsyncForUsesProvidedServicesAndScopesGeneratedSymbolsToOwner()
    {
        var host = new Host();
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var type = host.Operators.GetSpecialType(SpecialType.System_Int32);
        BoundExpression Number(int n) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, n, type);
        var start = Number(0);
        var iteration = ForIterationInfo.ForRange(type, start, Number(3), Number(1), rangeUpperExclusive: true);
        var loop = new BoundForStatement(host.Temporary("item", type), iteration, start, new BoundContinueStatement());
        var result = AsyncForLowerer.Rewrite(owner, new BoundBlockStatement([loop]), host.Operators, host.Disposal, useExceptionHandling: true);

        var block = Assert.IsType<BoundBlockStatement>(Assert.Single(result.Statements));
        var locals = block.Statements.OfType<BoundLocalDeclarationStatement>().SelectMany(s => s.Declarators).Select(d => d.Local);
        var labels = block.Statements.OfType<BoundLabeledStatement>().Select(s => s.Label);
        Assert.NotEmpty(locals);
        Assert.NotEmpty(labels);
        Assert.All(locals, local => Assert.Same(owner, local.ContainingSymbol));
        Assert.All(labels, label => Assert.Same(owner, label.ContainingSymbol));
    }

    [Fact]
    public void LabeledTransfersCrossAnInnerLoopWhileUnlabeledTransfersStayInside()
    {
        var host = new Host();
        var label = host.Label("outer");
        var type = host.Disposal.Unit;
        var body = new BoundBlockStatement([
            new BoundContinueStatement(),
            new BoundBreakStatement(label),
            new BoundExpressionStatement(new BoundContinueExpression(label, type)),
            new BoundExpressionStatement(new BoundBreakExpression(null, type))
        ]);
        var loop = new BoundLabeledStatement(label, new BoundLoopStatement(new BoundWhileStatement(new BoundUnitExpression(type), body)));
        var result = Assert.IsType<BoundLabeledStatement>(host.Pass().VisitStatement(loop));
        var outer = Assert.IsType<BoundBlockStatement>(result.Statement).Statements.ToArray();
        var inner = Assert.IsType<BoundBlockStatement>(outer[1]).Statements.ToArray();
        var transfers = Assert.IsType<BoundBlockStatement>(inner[1]).Statements.ToArray();
        Assert.Same(Destination(inner[0]), Assert.IsType<BoundGotoStatement>(transfers[0]).Target);
        Assert.Same(Destination(outer[^1]), Assert.IsType<BoundGotoStatement>(transfers[1]).Target);
        Assert.Same(Destination(outer[0]), ExpressionTarget(transfers[2]));
        Assert.Same(Destination(inner[^1]), ExpressionTarget(transfers[3]));

        static LabelSymbol Destination(BoundStatement statement) => Assert.IsType<BoundLabeledStatement>(statement).Label;
        static LabelSymbol ExpressionTarget(BoundStatement statement)
        {
            var block = Assert.IsType<BoundBlockExpression>(Assert.IsType<BoundExpressionStatement>(statement).Expression);
            return Assert.IsType<BoundGotoStatement>(Assert.Single(block.Statements)).Target;
        }
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void RangeCapturesBoundsOnceAndTestsOverflowBeforeAdvancing(bool wide, bool exclusive)
    {
        var host = new Host();
        var type = host.Operators.GetSpecialType(wide ? SpecialType.System_Int64 : SpecialType.System_Int32);
        BoundExpression Number(int n) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, wide ? (object)(long)n : n, type);
        var start = Number(10);
        var end = Number(-1);
        var step = Number(-2);
        var iteration = ForIterationInfo.ForRange(type, start, end, step, rangeUpperExclusive: exclusive);
        var node = new BoundForStatement(host.Temporary("item", type), iteration, start, new BoundContinueStatement());
        var statements = Assert.IsType<BoundBlockStatement>(host.Pass().VisitStatement(node)).Statements.ToArray();
        Assert.Same(start, Initializer(statements[0]));
        Assert.Same(end, Initializer(statements[1]));
        Assert.Same(step, Initializer(statements[2]));
        var next = Assert.IsType<BoundLabeledStatement>(statements[6]);
        var body = Assert.IsType<BoundBlockStatement>(statements[5]);
        Assert.Same(next.Label, Assert.IsType<BoundGotoStatement>(body.Statements.Last()).Target);
        var check = Assert.IsType<BoundConditionalGotoStatement>(statements[7]);
        Assert.True(check.JumpIfTrue);
        Assert.Same(Assert.IsType<BoundLabeledStatement>(statements[^1]).Label, check.Target);
        Assert.IsType<BoundAssignmentStatement>(statements[8]);
    }

    [Fact]
    public void ArrayInputIsCapturedOnceAndIndexedFromTheTemporary()
    {
        var host = new Host();
        var type = host.Operators.GetSpecialType(SpecialType.System_Int32);
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "items", TypeKind.Array);
        Set(array, "get_ElementType", type);
        var length = Make<PropertySymbol>(SymbolKind.Property, "Length");
        Set(length, "get_Type", type);
        Set(array, "GetMembers", ImmutableArray.Create<Symbol>(length));
        var collection = new BoundUnitExpression(array);
        var node = new BoundForStatement(host.Temporary("item", type), ForIterationInfo.ForArray(array), collection, new BoundBreakStatement());
        var result = Assert.IsType<BoundBlockStatement>(host.Pass().VisitStatement(node));
        var declaration = Assert.IsType<BoundLocalDeclarationStatement>(result.Statements.First());
        var temporary = Assert.Single(declaration.Declarators);
        Assert.Same(collection, temporary.Initializer);
        var read = Assert.IsType<BoundArrayAccessExpression>(Assert.Single(host.Values));
        Assert.Same(temporary.Local, Assert.IsType<BoundLocalAccess>(read.Receiver).Local);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(true, false)]
    public void AcquisitionPrecedesCleanupAndUsesTheSelectedProtocol(bool extension, bool exceptions)
    {
        var host = new Host();
        var (cursor, dispose) = UseDisposalContractTests.Protocol("IDisposable");
        Set(cursor, "get_IsReferenceType", true);
        Set(cursor, "get_IsValueType", false);
        host.Disposal.Types[("System.IDisposable", null)] = cursor;
        var source = Named("Core", "Items");
        var item = host.Operators.GetSpecialType(SpecialType.System_Int32);
        var get = PortableLoopLoweringContractTests.Method("GetEnumerator", source, cursor);
        Set(get, "get_IsExtensionMethod", extension);
        Set(get, "get_IsStatic", extension);
        if (extension)
            Set(get, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "items")));
        var move = PortableLoopLoweringContractTests.Method("MoveNext", cursor, host.Operators.GetSpecialType(SpecialType.System_Boolean));
        var current = PortableLoopLoweringContractTests.Method("Current", cursor, item);
        var collection = new BoundUnitExpression(source);
        var node = new BoundForStatement(host.Temporary("item", item), ForIterationInfo.ForNonGeneric(item, get, move, current),
            collection, new BoundBreakStatement());
        var result = Assert.IsType<BoundBlockStatement>(host.Pass(exceptions).VisitStatement(node));
        var declaration = Assert.IsType<BoundLocalDeclarationStatement>(result.Statements.First());
        var acquire = Assert.IsType<BoundInvocationExpression>(Initializer(declaration));
        Assert.Same(collection, extension ? acquire.ExtensionReceiver : acquire.Receiver);
        Assert.Equal(extension ? 1 : 0, acquire.Arguments.Count());
        Assert.Equal(!exceptions, declaration.IsUsing);
        if (exceptions)
        {
            Assert.Empty(result.LocalsToDispose);
            var lifetime = Assert.IsType<BoundTryStatement>(result.Statements.Last());
            var guard = Assert.IsType<BoundIfStatement>(Assert.Single(lifetime.FinallyBlock!.Statements));
            var call = Assert.Single(Assert.IsType<BoundBlockStatement>(guard.ThenNode).Statements);
            Assert.Same(dispose, Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(call).Expression).Method);
        }
        else
        {
            Assert.Same(Assert.Single(declaration.Declarators).Local, Assert.Single(result.LocalsToDispose));
        }
    }

    [Theory]
    [InlineData((int)ForIterationKind.NonGeneric)]
    [InlineData((int)ForIterationKind.Array)]
    [InlineData((int)ForIterationKind.Range)]
    [InlineData((int)ForIterationKind.Async)]
    public void IncompleteOrAsynchronousIterationRetainsItsOwnTransfers(int kind)
    {
        var host = new Host();
        var type = host.Disposal.Unit;
        var body = new BoundContinueStatement();
        var node = new BoundForStatement(null, new ForIterationInfo((ForIterationKind)kind, type), new BoundUnitExpression(type), body);
        var result = Assert.IsType<BoundForStatement>(host.Pass().VisitStatement(node));
        Assert.Same(body, result.Body);
        Assert.Empty(host.Labels);
    }

    private static BoundExpression Initializer(BoundStatement statement) =>
        Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statement).Declarators).Initializer!;
}
