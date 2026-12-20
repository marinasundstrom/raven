using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncStorageAccessTests
{
    private readonly StateMachineServices _services = StateMachinePortContractTests.Services(false);
    private readonly SynthesizedAsyncStateMachineTypeSymbol _machine;
    private readonly SourceParameterSymbol _parameter;
    private readonly SourceLocalSymbol _local;
    private readonly AsyncExpressionRewriter _visitor;

    public AsyncStorageAccessTests()
    {
        var type = _services.GetSpecialType(SpecialType.System_Int32);
        var owner = _services.GetSpecialType(SpecialType.System_Object);
        var method = new SourceMethodSymbol("Run", type, [], owner, owner, null, [], [], isStatic: false, isAsync: true);
        _parameter = new SourceParameterSymbol("input", type, method, owner, null, [], []);
        method.SetParameters([_parameter]);
        _machine = new SynthesizedAsyncStateMachineTypeSymbol(_services, method, "State");
        _local = new SourceLocalSymbol("item", type, true, method, owner, null, [], []);
        _visitor = new AsyncExpressionRewriter(_machine);
        var suspend = new BoundAwaitExpression(new BoundDefaultValueExpression(type), type, type,
            Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"), Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));
        _visitor.Storage.Capture(new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(_local, null)]),
            new BoundExpressionStatement(suspend)
        ]));
    }

    [Fact]
    public void RewritingBlockPreservesScopeDisposalAndConversionFlags()
    {
        var conversion = new BoundConversionExpression(new BoundParameterAccess(_parameter), _local.Type, default,
            isNullableSuppression: true, isChecked: true);
        var block = new BoundBlockExpression([new BoundExpressionStatement(conversion)],
            _services.GetSpecialType(SpecialType.System_Unit), [_local], introduceILScope: false);
        var rewritten = Assert.IsType<BoundBlockExpression>(_visitor.VisitExpression(block));

        Assert.False(rewritten.IntroduceILScope);
        Assert.Equal(block.LocalsToDispose, rewritten.LocalsToDispose);
        var statement = Assert.IsType<BoundExpressionStatement>(Assert.Single(rewritten.Statements));
        var result = Assert.IsType<BoundConversionExpression>(statement.Expression);
        Assert.True(result.IsChecked);
        Assert.True(result.IsNullableSuppression);
        Assert.Same(_machine.ParameterFieldMap[_parameter], result.Expression.Symbol);
    }

    [Fact]
    public void ConstructionRewritesArgumentsAndBothKindsOfInitializer()
    {
        var input = new BoundParameterAccess(_parameter);
        var local = new BoundLocalAccess(_local);
        var initializer = new BoundObjectInitializer([
            new BoundObjectInitializerAssignmentEntry(_machine.StateField, local),
            new BoundObjectInitializerExpressionEntry(input)
        ]);
        var original = new BoundObjectCreationExpression(_machine.Constructor, [input], local, initializer);
        var result = Assert.IsType<BoundObjectCreationExpression>(_visitor.VisitExpression(original));
        Assert.Same(_visitor.Storage.Find(_local), result.Receiver!.Symbol);
        Assert.Same(_machine.ParameterFieldMap[_parameter], Assert.Single(result.Arguments).Symbol);
        Assert.Collection(result.Initializer!.Entries,
            entry => Assert.Same(result.Receiver.Symbol, Assert.IsType<BoundObjectInitializerAssignmentEntry>(entry).Value.Symbol),
            entry => Assert.Same(_machine.ParameterFieldMap[_parameter], Assert.IsType<BoundObjectInitializerExpressionEntry>(entry).Expression.Symbol));
    }

    [Fact]
    public void CollectionInputsAreVisitedEagerlyAndExactlyOnce()
    {
        var visits = 0;
        IEnumerable<BoundExpression> Inputs()
        {
            visits++;
            yield return new BoundParameterAccess(_parameter);
        }

        var original = new BoundCollectionExpression(_local.Type, Inputs(), _machine.StateField, BoundExpressionReason.TypeMismatch);
        var result = Assert.IsType<BoundCollectionExpression>(_visitor.VisitExpression(original));
        Assert.Equal(1, visits);
        Assert.Same(original.CollectionSymbol, result.CollectionSymbol);
        Assert.Equal(original.Reason, result.Reason);
        var element = Assert.Single(result.Elements);
        Assert.Same(_machine.ParameterFieldMap[_parameter], element.Symbol);
        Assert.Same(element, Assert.Single(result.Elements));
        Assert.Equal(1, visits);
    }

    [Fact]
    public void StableListsKeepIdentityAndChangedIndicesDoNotMutateTheInput()
    {
        var literal = new BoundDefaultValueExpression(_local.Type);
        var tuple = new BoundTupleExpression([literal], _local.Type);
        Assert.Same(tuple, _visitor.VisitExpression(tuple));

        BoundExpression[] indices = [literal, new BoundParameterAccess(_parameter)];
        var access = new BoundArrayAccessExpression(tuple, indices, _local.Type);
        var result = Assert.IsType<BoundArrayAccessExpression>(_visitor.VisitExpression(access));
        Assert.Same(tuple, result.Receiver);
        Assert.Same(_parameter, indices[1].Symbol);
        Assert.Collection(result.Indices,
            first => Assert.Same(literal, first),
            last => Assert.Same(_machine.ParameterFieldMap[_parameter], last.Symbol));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReadAndAddressUseTheSameField(bool parameter)
    {
        BoundExpression input = parameter
            ? new BoundParameterAccess(_parameter, BoundExpressionReason.TypeMismatch)
            : new BoundLocalAccess(_local, BoundExpressionReason.TypeMismatch);
        var expected = parameter ? _machine.ParameterFieldMap[_parameter] : _visitor.Storage.Find(_local)!;
        var read = _visitor.VisitExpression(input)!;
        Assert.Same(expected, read.Symbol);
        Assert.Equal(input.Reason, read.Reason);

        var address = new BoundAddressOfExpression(input, isUntypedOutDeclaration: !parameter);
        var result = Assert.IsType<BoundAddressOfExpression>(_visitor.VisitExpression(address));
        Assert.Same(expected, result.Symbol);
        Assert.Same(expected.Type, result.ValueType);
        Assert.Equal(address.IsUntypedOutDeclaration, result.IsUntypedOutDeclaration);
        Assert.Same(_machine, Assert.IsType<BoundSelfExpression>(result.Receiver).Type);
        var storage = Assert.IsType<BoundMemberAccessExpression>(result.Storage);
        Assert.Same(result.Receiver, storage.Receiver);
        Assert.Same(expected, storage.Member);
    }

    [Fact]
    public void AssignmentVisitsBothTheHoistedDestinationAndTheSource()
    {
        var write = new BoundLocalAssignmentExpression(_local, new BoundLocalAccess(_local),
            new BoundParameterAccess(_parameter), _services.GetSpecialType(SpecialType.System_Unit));
        var result = Assert.IsType<BoundFieldAssignmentExpression>(_visitor.VisitExpression(write));
        Assert.Same(_visitor.Storage.Find(_local), result.Field);
        Assert.Same(_machine.ParameterFieldMap[_parameter], Assert.IsType<BoundMemberAccessExpression>(result.Right).Member);
        Assert.Same(result.Field, Assert.IsType<BoundFieldAccess>(_visitor.VisitExpression(new BoundVariableExpression(_local))).Field);
    }

    [Fact]
    public void AddressAndMemberShareOneRewrittenReceiver()
    {
        var receiver = new BoundParameterAccess(_parameter);
        var member = new BoundMemberAccessExpression(receiver, _machine.StateField);
        var address = new BoundAddressOfExpression(member);
        var result = Assert.IsType<BoundAddressOfExpression>(_visitor.VisitExpression(address));
        Assert.Same(_machine.ParameterFieldMap[_parameter], Assert.IsType<BoundMemberAccessExpression>(result.Receiver).Member);
        Assert.Same(result.Receiver, Assert.IsType<BoundMemberAccessExpression>(result.Storage).Receiver);
    }

    [Fact]
    public void SourceSelfAndBaseUseTheOriginalReceiverButMachineSelfStaysUnchanged()
    {
        var machineSelf = new BoundSelfExpression(_machine);
        Assert.Same(machineSelf, _visitor.VisitExpression(machineSelf));
        var owner = _machine.ThisField!.Type;
        var source = new BoundSelfExpression(owner, BoundExpressionReason.TypeMismatch);
        var read = Assert.IsType<BoundMemberAccessExpression>(_visitor.VisitExpression(source));
        Assert.Same(_machine.ThisField, read.Member);
        Assert.Equal(source.Reason, read.Reason);
        var result = Assert.IsType<BoundBaseExpression>(_visitor.VisitExpression(new BoundBaseExpression(owner)));
        Assert.Same(_machine.ThisField, Assert.IsType<BoundMemberAccessExpression>(result.Receiver).Member);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MatchArmsRewritePatternGuardAndResultInPlace(bool expression)
    {
        var input = new BoundParameterAccess(_parameter);
        var pattern = new BoundComparisonPattern(input.Type!, BoundComparisonPatternOperator.GreaterThan, input,
            BoundExpressionReason.TypeMismatch);
        var guard = new BoundIsPatternExpression(input, pattern, _services.GetSpecialType(SpecialType.System_Boolean));
        var arm = new BoundMatchArm(pattern, guard, new BoundLocalAccess(_local));
        var literal = new BoundDefaultValueExpression(_local.Type);
        var unchanged = new BoundMatchArm(new BoundDiscardPattern(_local.Type), null, literal);
        var arms = expression
            ? Assert.IsType<BoundMatchExpression>(_visitor.VisitExpression(new BoundMatchExpression(input, [unchanged, arm], _local.Type))).Arms
            : Assert.IsType<BoundMatchStatement>(_visitor.VisitStatement(new BoundMatchStatement(input, [unchanged, arm]))).Arms;

        Assert.Same(unchanged, arms[0]);
        var comparison = Assert.IsType<BoundComparisonPattern>(arms[1].Pattern);
        Assert.Equal(pattern.Reason, comparison.Reason);
        Assert.Same(_machine.ParameterFieldMap[_parameter], comparison.Value.Symbol);
        var rewrittenGuard = Assert.IsType<BoundIsPatternExpression>(arms[1].Guard);
        Assert.Same(comparison.Value.Symbol, rewrittenGuard.Expression.Symbol);
        Assert.Same(comparison.Value.Symbol, Assert.IsType<BoundComparisonPattern>(rewrittenGuard.Pattern).Value.Symbol);
        Assert.Same(_visitor.Storage.Find(_local), arms[1].Expression.Symbol);
        Assert.Same(input, pattern.Value);
    }

    [Fact]
    public void MatchVisitsInputsOnceInSourceOrder()
    {
        var input = new BoundParameterAccess(_parameter);
        var endpoint = new BoundLocalAccess(_local);
        var guard = new BoundDefaultValueExpression(_services.GetSpecialType(SpecialType.System_Boolean));
        var result = new BoundDefaultValueExpression(_local.Type);
        var fallback = new BoundLocalAccess(_local);
        var first = new BoundMatchArm(new BoundRangePattern(_local.Type, endpoint, null), guard, result);
        var last = new BoundMatchArm(new BoundDiscardPattern(_local.Type), null, fallback);
        var visitor = new RecordingVisitor(_machine);
        visitor.VisitStatement(new BoundMatchStatement(input, [first, last]));

        Assert.Equal<BoundExpression>([input, endpoint, guard, result, fallback], visitor.Expressions);
    }

    private sealed class RecordingVisitor(SynthesizedAsyncStateMachineTypeSymbol machine) : AsyncExpressionRewriter(machine)
    {
        public List<BoundExpression> Expressions { get; } = [];

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Expressions.Add(node);

            return base.VisitExpression(node);
        }
    }

    [Fact]
    public void UnchangedMatchRetainsTheOriginalArms()
    {
        var literal = new BoundDefaultValueExpression(_local.Type);
        var arm = new BoundMatchArm(new BoundRangePattern(_local.Type, null, literal), null, literal);
        var original = new BoundMatchExpression(literal, [arm], _local.Type);
        Assert.Same(original, _visitor.VisitExpression(original));
    }

    [Fact]
    public void NestedPatternsPreserveShapeAndRewriteKeysAndEndpoints()
    {
        var input = new BoundParameterAccess(_parameter);
        var type = _local.Type;
        var range = new BoundRangePattern(type, input, null, isUpperExclusive: false);
        var constant = new BoundConstantPattern(new BoundLocalAccess(_local));
        var guard = new BoundGuardedPattern(new BoundNotPattern(range), constant, input);
        var sequence = new BoundPositionalPattern(type, [guard], restIndex: 0, elementWidths: [2],
            elementKinds: [BoundPositionalPattern.SequenceElementKind.FixedSegment], isSequence: true);
        var property = new BoundPropertyPattern(type, type, type, null, [new BoundPropertySubpattern(_machine.StateField, type, sequence)]);
        var dictionary = new BoundDictionaryPattern(type, type, type, type, null, [new BoundDictionarySubpattern(input, property)]);
        var result = Assert.IsType<BoundDictionaryPattern>(_visitor.VisitPattern(dictionary));
        var entry = Assert.Single(result.Entries);
        Assert.Same(_machine.ParameterFieldMap[_parameter], entry.Key.Symbol);
        var rewrittenProperty = Assert.IsType<BoundPropertyPattern>(entry.Pattern);
        var rewrittenSequence = Assert.IsType<BoundPositionalPattern>(Assert.Single(rewrittenProperty.Properties).Pattern);
        Assert.True(rewrittenSequence.IsSequence);
        Assert.Equal(sequence.RestIndex, rewrittenSequence.RestIndex);
        Assert.Equal(sequence.ElementWidths, rewrittenSequence.ElementWidths);
        Assert.Equal(sequence.ElementKinds, rewrittenSequence.ElementKinds);
        var rewrittenGuard = Assert.IsType<BoundGuardedPattern>(Assert.Single(rewrittenSequence.Elements));
        var rewrittenRange = Assert.IsType<BoundRangePattern>(Assert.IsType<BoundNotPattern>(rewrittenGuard.Pattern).Pattern);
        Assert.False(rewrittenRange.IsUpperExclusive);
        Assert.Null(rewrittenRange.UpperBound);
        Assert.Same(entry.Key.Symbol, rewrittenRange.LowerBound!.Symbol);
        Assert.Same(entry.Key.Symbol, rewrittenGuard.GuardExpression!.Symbol);
        Assert.Same(_visitor.Storage.Find(_local), Assert.IsType<BoundConstantPattern>(rewrittenGuard.GuardPattern).Expression!.Symbol);
    }
}
