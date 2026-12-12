using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PropagationLoweringContractTests
{
    [Fact]
    public void UnchangedStatementsVisitEachInitializerOnceAndReuseTheOriginalNodes()
    {
        var type = Named("Lib", "Value");
        var value = new BoundDefaultValueExpression(type);
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(Local("x", type).Local, value)]);
        var expression = new BoundExpressionStatement(value);
        var host = new Host();
        var pass = new PropagationStatements(host, host);
        var statements = new List<BoundStatement>();
        pass.AppendDeclaration(declaration, statements);
        pass.AppendExpression(expression, statements, false);
        Assert.Equal<BoundStatement>([declaration, expression], statements);
        Assert.Equal<BoundExpression>([value, value], host.Visits);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PropagatedDeclarationKeepsFixedStorageAndStartsCleanupBeforeTheNextInitializer(bool use)
    {
        var type = Named("Lib", "Value");
        var value = new BoundDefaultValueExpression(type);
        var pinned = Local("pinned", type);
        var address = new BoundAddressOfExpression(pinned);
        var first = new BoundVariableDeclarator(Local("a", type).Local, value);
        var second = new BoundVariableDeclarator(Local("b", type).Local, Propagate(value, type), address, pinned.Local);
        var third = new BoundVariableDeclarator(Local("c", type).Local, value);
        var declaration = new BoundLocalDeclarationStatement([first, second, third], use);
        var host = new Host();
        var statements = new List<BoundStatement>();
        new PropagationStatements(host, host).AppendDeclaration(declaration, statements);

        Assert.Equal(1, host.Propagations);
        Assert.Equal<BoundExpression>([value, value], host.Visits);
        var declarations = statements.OfType<BoundLocalDeclarationStatement>().ToArray();
        Assert.All(declarations, item => Assert.Equal(use, item.IsUsing));
        Assert.Same(first, Assert.Single(declarations[0].Declarators));
        var rewritten = Assert.Single(declarations[1].Declarators);
        Assert.Same(second.Local, rewritten.Local);
        Assert.Same(value, rewritten.Initializer);
        Assert.Same(address, rewritten.FixedAddressInitializer);
        Assert.Same(pinned.Local, rewritten.FixedPinnedLocal);
        Assert.Same(third, Assert.Single(declarations[2].Declarators));
        Assert.True(statements.IndexOf(declarations[0]) < statements.IndexOf(Assert.Single(statements.OfType<BoundReturnStatement>())));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void ContractVoidOutputIsNotReadEvenWithParentheses(bool contract, bool grouped)
    {
        var type = Named("Lib", "Void");
        Set(type, "get_SpecialType", SpecialType.System_Void);
        var value = new BoundDefaultValueExpression(type);
        var item = Propagate(value, type);
        var expression = new BoundExpressionStatement(grouped ? new BoundParenthesizedExpression(item) : item);
        var host = new Host();
        var statements = new List<BoundStatement>();
        new PropagationStatements(host, host).AppendExpression(expression, statements, contract);
        Assert.Equal(1, host.Propagations);
        Assert.Single(statements.OfType<BoundReturnStatement>());
        var observer = new EvaluationOrder();
        foreach (var statement in statements)
            observer.VisitStatement(statement);
        Assert.Equal(contract ? 0 : 1, observer.Values.Count);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void GroupedDiscardKeepsTheResidualWithoutLoadingTheSuccessValue(bool assignment)
    {
        var type = Named("Lib", "Value");
        var item = Propagate(new BoundDefaultValueExpression(type), type);
        var discard = new BoundPatternAssignmentExpression(type, new BoundDiscardPattern(type),
            new BoundParenthesizedExpression(item), type);
        BoundStatement statement = assignment ? new BoundAssignmentStatement(discard) : new BoundExpressionStatement(discard);
        var host = new Host();
        var statements = new List<BoundStatement>();
        Assert.True(new PropagationStatements(host, host).TryAppendDiscard(statement, statements));
        Assert.Equal(1, host.Propagations);
        Assert.IsType<BoundReturnStatement>(Assert.Single(statements));
    }

    [Theory]
    [InlineData(-1)]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    public void CallEvaluatesReceiverAndArgumentsOnceInOrder(int first)
    {
        var type = Named("Lib", "Value");
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        var method = Accessor("Use", type, false);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var host = new Host();
        var values = Enumerable.Range(0, 4).Select(_ => new BoundDefaultValueExpression(type)).ToArray();
        BoundExpression Input(int index) => index == first + 1 || index == 3
            ? Propagate(values[index], type)
            : values[index];
        var call = new BoundInvocationExpression(method, [Input(1), Input(2), Input(3)], Input(0));
        var result = new PropagationInitializers(host, host).Rewrite(call);

        Assert.NotNull(result);
        var observer = new EvaluationOrder();
        foreach (var statement in result.Statements)
            observer.VisitStatement(statement);
        observer.VisitExpression(result.SuccessExpression);
        Assert.Equal<BoundExpression>(values, observer.Values);
        Assert.Equal(first == 2 ? 1 : 2, host.Propagations);
        Assert.Equal(4, host.Temporaries);
    }

    private sealed class EvaluationOrder : BoundTreeWalker
    {
        public List<BoundExpression> Values { get; } = [];

        // Observe the success path, skipping the synthetic residual marker.
        public override void VisitReturnStatement(BoundReturnStatement node) { }

        public override void VisitDefaultValueExpression(BoundDefaultValueExpression node) => Values.Add(node);
    }

    [Fact]
    public void OrdinaryAndLocationSensitiveCallsDoNotAllocateSpillLocals()
    {
        var type = Named("Lib", "Value");
        Set(type, "get_IsValueType", true);
        var method = Accessor("Use", type, false);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var host = new Host();
        var pass = new PropagationInitializers(host, host);
        var value = new BoundDefaultValueExpression(type);
        var item = Propagate(value, type);
        Assert.Null(pass.Rewrite(new BoundInvocationExpression(method, [value])));
        Assert.Null(pass.Rewrite(new BoundInvocationExpression(method, [item], isConditionallyOmitted: true)));
        Assert.Null(pass.Rewrite(new BoundInvocationExpression(method, [item], value, requiresReceiverAddress: true)));
        Assert.Null(pass.Rewrite(new BoundInvocationExpression(method, [item], extensionReceiver: value)));
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "refValue");
        Set(parameter, "get_RefKind", RefKind.Ref);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        Assert.Null(pass.Rewrite(new BoundInvocationExpression(method, [item])));
        Assert.Equal(0, host.Temporaries);
        Assert.Equal(0, host.Propagations);
        Assert.Empty(host.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConditionalOnlyReturnsFromSelectedBranch(bool positive)
    {
        var type = Named("Lib", "Value");
        var value = new BoundDefaultValueExpression(type);
        var item = new BoundParenthesizedExpression(Propagate(value, type));
        var condition = new BoundDefaultValueExpression(type);
        var node = new BoundIfExpression(condition, positive ? item : value, positive ? value : item);
        var host = new Host();
        var result = new PropagationInitializers(host, host).Rewrite(node);
        Assert.NotNull(result);
        AssertBranch(result, positive, value);
        Assert.Equal(1, host.Propagations);
        Assert.Equal<BoundExpression>([condition, value], host.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ShortCircuitKeepsResidualInsideTheRightBranch(bool and)
    {
        var type = Named("Lib", "Boolean");
        Set(type, "get_SpecialType", SpecialType.System_Boolean);
        Set(type, "get_EnumUnderlyingType", null);
        var provider = Make<BinaryOperatorServices>(SymbolKind.Type, "Provider");
        Set(provider, "GetSpecialType", type);
        Set(provider, "get_HasRuntimeSelfContract", false);
        var syntax = and ? Raven.CodeAnalysis.Syntax.SyntaxKind.AmpersandAmpersandToken : Raven.CodeAnalysis.Syntax.SyntaxKind.BarBarToken;
        Assert.True(BoundBinaryOperator.TryLookup(provider, syntax, type, type, out var op));
        var left = new BoundDefaultValueExpression(type);
        var right = new BoundDefaultValueExpression(type);
        var host = new Host();
        var node = new BoundBinaryExpression(left, op, Propagate(right, type));
        var result = new PropagationInitializers(host, host).Rewrite(node);
        Assert.NotNull(result);
        AssertBranch(result, and, right);
        Assert.Same(left, Assert.Single(host.Visits));
    }

    private static void AssertBranch(PropagateLowering result, bool positive, BoundExpression value)
    {
        var branch = Assert.Single(result.Statements.OfType<BoundIfStatement>());
        var taken = new Observer(value);
        var skipped = new Observer(value);
        taken.VisitStatement(positive ? branch.ThenNode : branch.ElseNode!);
        skipped.VisitStatement(positive ? branch.ElseNode! : branch.ThenNode);
        Assert.Same(value, Assert.Single(taken.Returns));
        Assert.Empty(skipped.Returns);
    }

    [Fact]
    public void BlockTailCannotEscapeADisposalBoundary()
    {
        var type = Named("Lib", "Value");
        var value = new BoundDefaultValueExpression(type);
        var tail = new BoundExpressionStatement(Propagate(value, type));
        var resource = Local("resource", type).Local;
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(resource, value)], true);
        var host = new Host();
        var pass = new PropagationInitializers(host, host);
        Assert.Null(pass.Rewrite(new BoundBlockExpression([declaration, tail], type)));
        Assert.Null(pass.Rewrite(new BoundBlockExpression([tail], type, [resource])));
        Assert.Equal(0, host.Propagations);
        var prefix = new BoundDefaultValueExpression(type);
        var result = pass.Rewrite(new BoundBlockExpression([new BoundExpressionStatement(prefix), tail], type));
        Assert.NotNull(result);
        Assert.Same(value, result.SuccessExpression);
        Assert.Equal(1, host.Propagations);
        var observer = new EvaluationOrder();
        foreach (var statement in result.Statements)
            observer.VisitStatement(statement);
        Assert.Same(prefix, Assert.Single(observer.Values));
    }

    private static BoundPropagateExpression Propagate(BoundExpression input, NamedTypeSymbol type)
        => new(input, type, null, type, Accessor("None", type, false), "Some", "None", false);

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void ConversionOnlyChangesTheSuccessOperand(bool checkOverflow, bool suppressNull)
    {
        var source = Named("Lib", "Source");
        var target = Named("Lib", "Target");
        var conversion = new Conversion(isNumeric: true);
        var original = new BoundConversionExpression(new BoundDefaultValueExpression(source), target,
            conversion, suppressNull, checkOverflow);
        var success = Local("success", source);
        var lowering = new PropagateLowering([new BoundReturnStatement(null)], success);

        var result = lowering.WithConversion(original);

        Assert.Same(lowering.Statements, result.Statements);
        var converted = Assert.IsType<BoundConversionExpression>(result.SuccessExpression);
        Assert.Same(success, converted.Expression);
        Assert.Same(target, converted.Type);
        Assert.Equal(conversion, converted.Conversion);
        Assert.Equal(checkOverflow, converted.IsChecked);
        Assert.Equal(suppressNull, converted.IsNullableSuppression);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EmptyErrorNeedsNoExceptionStorageOrResidualExtraction(bool capture)
    {
        var carrier = Named("Lib", "Carrier");
        Set(carrier, "get_IsValueType", true);
        Set(carrier, "get_IsNullable", false);
        var value = Named("Lib", "Value");
        Set(value, "get_IsValueType", true);
        var output = Accessor("TryGetOutput", value, false);
        SetParameter(output, value);
        var empty = Accessor(".ctor", carrier, false);
        Set(empty, "get_MethodKind", MethodKind.Constructor);
        Set(empty, "get_ContainingType", carrier);
        Set(empty, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var input = new BoundDefaultValueExpression(carrier);
        var node = new BoundPropagateExpression(input, value, null, carrier, empty, "Some", "None", false,
            null, null, null, null, default, tryGetOutputMethod: output);
        var host = new Host();
        var result = new PropagationRewriter(host, host, value, value, capture).Rewrite(node);
        Assert.NotNull(result);
        var observer = new Observer(input);
        foreach (var statement in result.Statements)
            observer.VisitStatement(statement);

        Assert.Equal(2, host.Temporaries);
        Assert.Equal(0, host.Classifications);
        Assert.Equal(capture, observer.HandlerAtEvaluation is not null);
        Assert.Null(observer.HandlerAtEvaluation?.Local);
        Assert.Same(output, Assert.Single(observer.Calls).Method);
        Assert.Equal(capture ? 2 : 1, observer.Returns.Count);
        Assert.All(observer.Returns, expression =>
        {
            var creation = Assert.IsType<BoundObjectCreationExpression>(expression);
            Assert.Same(empty, creation.Constructor);
            Assert.Empty(creation.Arguments);
        });
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void RewriterPreservesPayloadConversionAndSelectedErrorConstruction(bool factory, bool capture)
    {
        var carrier = Named("Lib", "Carrier");
        Set(carrier, "get_IsValueType", true);
        Set(carrier, "get_IsNullable", false);
        var value = Named("Lib", "Value");
        Set(value, "get_IsValueType", true);
        var variant = Named("Lib", "Error");
        var output = Accessor("TryGetOutput", value, false);
        var residual = Accessor("TryGetResidual", value, false);
        var create = Accessor(factory ? "FromResidual" : ".ctor", carrier, false);
        Set(create, "get_MethodKind", factory ? MethodKind.Ordinary : MethodKind.Constructor);
        Set(create, "get_ContainingType", variant);
        SetParameter(output, value);
        SetParameter(residual, value);
        SetParameter(create, carrier);
        var wrap = Accessor(".ctor", carrier, false);
        Set(wrap, "get_IsStatic", false);
        Set(wrap, "get_ContainingType", carrier);
        SetParameter(wrap, variant);
        Set(carrier, "get_Constructors", ImmutableArray.Create(wrap));

        var input = new BoundDefaultValueExpression(carrier);
        var conversion = new Conversion(isImplicit: true, isNumeric: true);
        var node = new BoundPropagateExpression(input, value, value, carrier, create, "Ok", "Error", true,
            null, null, null, null, conversion, tryGetOutputMethod: output, tryGetResidualMethod: residual);
        var host = new Host();
        var result = new PropagationRewriter(host, host, value, value, capture).Rewrite(node);
        Assert.NotNull(result);
        Assert.Same(value, result.SuccessExpression.Type);
        Assert.Equal(capture ? 1 : 0, host.Classifications);
        Assert.Equal(3, host.Temporaries);
        Assert.Same(input, host.Visits.First());
        var converted = Assert.IsType<BoundConversionExpression>(Assert.Single(host.Visits.Skip(1)));
        Assert.Equal(conversion, converted.Conversion);
        Assert.Same(carrier, converted.Type);

        var observer = new Observer(input);
        foreach (var statement in result.Statements)
            observer.VisitStatement(statement);
        var returned = Assert.Single(observer.Returns);
        if (factory)
        {
            var call = Assert.IsType<BoundInvocationExpression>(returned);
            Assert.Same(create, call.Method);
            Assert.Same(converted, Assert.Single(call.Arguments));
        }
        else
        {
            var outer = Assert.IsType<BoundObjectCreationExpression>(returned);
            Assert.Same(wrap, outer.Constructor);
            var inner = Assert.IsType<BoundObjectCreationExpression>(Assert.Single(outer.Arguments));
            Assert.Same(create, inner.Constructor);
            Assert.Same(converted, Assert.Single(inner.Arguments));
        }
    }

    private static void SetParameter(MethodSymbol method, TypeSymbol type)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
    }

    private sealed class Host : BoundTreeRewriter, PropagationInitializerServices
    {
        public TypeSymbol UnitType { get; } = Named("Core", "Unit");
        public int Propagations { get; private set; }

        public PropagateLowering RewritePropagation(BoundPropagateExpression node)
        {
            Propagations++;
            return new PropagateLowering([new BoundReturnStatement(node.Operand)], node.Operand);
        }

        public int Classifications { get; private set; }
        public int Temporaries { get; private set; }
        public List<BoundExpression> Visits { get; } = [];

        public LocalSymbol CreateLocal(string name, TypeSymbol type, bool isMutable)
        {
            Temporaries++;
            return Local(name, type).Local;
        }

        public Conversion Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined)
        {
            Classifications++;
            return Conversion.None;
        }

        public BoundExpression ConvertIfNeeded(BoundExpression expression, TypeSymbol target)
        {
            Assert.Same(target, expression.Type);
            return expression;
        }

        public override BoundNode? VisitDefaultValueExpression(BoundDefaultValueExpression node)
        {
            Visits.Add(node);
            return node;
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Visits.Add(node);
            return node;
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void OperandIsEvaluatedOnceAndBothAccessorsUseTheSameCarrier(bool capture, bool extension)
    {
        var carrier = Named("Lib", "Carrier");
        Set(carrier, "get_IsValueType", !extension);
        var value = Named("Lib", "Value");
        Set(value, "get_IsValueType", true);
        var operand = Local("operand", carrier);
        var output = Local("output", value);
        var residual = Local("residual", value);
        var initializer = new BoundDefaultValueExpression(carrier);
        var result = new BoundDefaultValueExpression(value);
        var success = Accessor("TryGetOutput", value, extension);
        var failure = Accessor("TryGetResidual", value, extension);
        var handler = capture ? new BoundCatchClause(value, null, null, null, new BoundBlockStatement([])) : null;
        var block = PropagationLowering.Failure(operand, residual, failure, result, value);
        var statements = PropagationLowering.Build(operand, initializer, output, success, block, value, handler);
        var walker = new Observer(initializer);
        foreach (var statement in statements)
            walker.VisitStatement(statement);

        Assert.Equal(1, walker.Evaluations);
        Assert.Same(handler, walker.HandlerAtEvaluation);
        Assert.Same(result, Assert.Single(walker.Returns));
        Assert.Equal("Invalid propagation carrier", Assert.Single(walker.Failures));
        Assert.Collection(walker.Calls, call => Check(call, success, output), call => Check(call, failure, residual));

        void Check(BoundInvocationExpression call, MethodSymbol method, BoundLocalAccess storage)
        {
            Assert.Same(method, call.Method);
            Assert.Same(extension ? null : operand, call.Receiver);
            Assert.Same(extension ? operand : null, call.ExtensionReceiver);
            Assert.Equal(!extension, call.RequiresReceiverAddress);
            Assert.Same(storage, Assert.IsType<BoundAddressOfExpression>(Assert.Single(call.Arguments)).Storage);
        }
    }

    private sealed class Observer(BoundExpression initializer) : BoundTreeWalker
    {
        private BoundCatchClause? _handler;
        public BoundCatchClause? HandlerAtEvaluation { get; private set; }
        public int Evaluations { get; private set; }
        public List<BoundInvocationExpression> Calls { get; } = [];
        public List<BoundExpression?> Returns { get; } = [];
        public List<string?> Failures { get; } = [];

        public override void VisitTryStatement(BoundTryStatement node)
        {
            _handler = Assert.Single(node.CatchClauses);
            base.VisitTryStatement(node);
            _handler = null;
        }

        public override void VisitDefaultValueExpression(BoundDefaultValueExpression node)
        {
            if (ReferenceEquals(initializer, node))
            {
                Evaluations++;
                HandlerAtEvaluation = _handler;
            }
        }

        public override void VisitInvocationExpression(BoundInvocationExpression node) => Calls.Add(node);

        public override void VisitReturnStatement(BoundReturnStatement node) => Returns.Add(node.Expression);

        public override void VisitThrowStatement(BoundThrowStatement node) => Failures.Add(node.CompilerFailure);
    }

    private static BoundLocalAccess Local(string name, TypeSymbol type)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", type);
        return new BoundLocalAccess(local);
    }

    private static MethodSymbol Accessor(string name, TypeSymbol type, bool extension)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ReturnType", type);
        Set(method, "get_IsExtensionMethod", extension);
        return method;
    }
}
