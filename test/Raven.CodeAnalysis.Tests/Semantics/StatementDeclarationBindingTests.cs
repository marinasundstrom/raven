using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using DeclarationBinder = Raven.CodeAnalysis.BlockDeclarationBinder;
using Model = Raven.CodeAnalysis.SemanticModel;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class StatementDeclarationBindingTests
{
    [Fact]
    public void CompletionIncludesFunctionsWhenTheScopeHasNoOtherDeclarations()
    {
        var scope = new Scope();
        Assert.Empty(scope.CompletionDeclarations(scope));

        scope.AddOuterFunction("Read");
        scope.AddOuterFunction("Read");
        var functions = scope.CompletionDeclarations(scope).ToArray();
        Assert.Equal(2, functions.Length);
        Assert.All(functions, symbol => Assert.Equal("Read", Assert.IsAssignableFrom<MethodSymbol>(symbol).Name));
        Assert.NotSame(functions[0], functions[1]);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MatchCaseNeedsItsOwnCarrier(bool matchingCarrier)
    {
        var scope = new Scope();
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(carrier, "get_IsUnion", true);
        Set(carrier, "get_IsNullable", false);
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Found");
        Set(variant, "get_Union", carrier);
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGetFound");
        scope.Condition = new BoundTypeExpression(matchingCarrier ? carrier : scope.Item);
        scope.MatchPatterns.Enqueue(new BoundCasePattern(variant, method, []));
        var syntax = Parse("let result = match input { .Found => 1 }")
            .DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        scope.MatchValue(syntax);

        if (matchingCarrier)
        {
            Assert.Empty(scope.Diagnostics.AsEnumerable());
            return;
        }

        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal(CompilerDiagnostics.MatchExpressionArmPatternInvalid.Id, diagnostic.Id);
        Assert.Equal(new object?[] { "for case 'Found'", "Item" }, diagnostic.GetMessageArgs());
        Assert.Equal(syntax.Arms[0].Pattern.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void MatchDictionaryValidatesNestedValuesUsingTheValueType(bool referenceConversion, bool unknownValueType)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        var other = Named("Core", "Other");
        Set(other, "get_Arity", 0);
        Set(other, "get_IsUnion", false);
        Set(other, "get_IsUnionCase", false);
        Set(other, "get_IsNullable", false);
        scope.ConfigurePatternConversion(new Conversion(isReference: referenceConversion));
        var syntax = Parse("let result = match input { [1: Other] => 1\n _ => 0 }")
            .DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        var key = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, scope.Item);
        var child = new BoundDeclarationPattern(other, new BoundDiscardDesignator(other));
        scope.MatchPatterns.Enqueue(new BoundDictionaryPattern(scope.Item, scope.Item, other,
            unknownValueType ? scope.Error : scope.Item, null, [new(key, child)]));
        scope.MatchPatterns.Enqueue(new BoundDiscardPattern(scope.Item));
        scope.MatchValue(syntax);

        if (referenceConversion || unknownValueType)
        {
            Assert.Empty(scope.Diagnostics.AsEnumerable());
            return;
        }

        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal(CompilerDiagnostics.MatchExpressionArmPatternInvalid.Id, diagnostic.Id);
        Assert.Equal(new object?[] { "for type 'Other'", "Item" }, diagnostic.GetMessageArgs());
        var dictionary = Assert.IsType<DictionaryPatternSyntax>(syntax.Arms[0].Pattern);
        Assert.Equal(dictionary.Entries[0].Pattern.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData(true, 0)]
    [InlineData(false, 1)]
    public void MatchReachabilityOnlyCountsGuaranteedCatchAlls(bool guaranteed, int firstCatchAll)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        scope.MatchGuard = new BoundLiteralExpression(
            guaranteed ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, guaranteed, scope.Item);
        var syntax = Parse("let result = match input { _ when check => 1\n _ => 2\n _ => 3 }")
            .DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        scope.MatchPatterns = new([new BoundDiscardPattern(scope.Item), new BoundDiscardPattern(scope.Item), new BoundDiscardPattern(scope.Item)]);
        scope.MatchValue(syntax);

        Assert.Equal(firstCatchAll, scope.CatchAllIndex);
        Assert.Equal(syntax.Arms.Skip(firstCatchAll + 1).Select(a => a.Pattern.Span),
            scope.Diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).Select(d => d.Location.SourceSpan));
    }

    [Theory]
    [InlineData("constant")]
    [InlineData("comparison")]
    [InlineData("range")]
    [InlineData("nested")]
    [InlineData("dictionaryKey")]
    [InlineData("dictionaryValue")]
    public void MatchReachabilityComparesPatternValuesAndHonorsUnknownGuards(string kind)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        BoundExpression Number(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, scope.Item);
        BoundPattern Pattern(int value) => kind switch
        {
            "constant" => new BoundConstantPattern(Number(value)),
            "comparison" => new BoundComparisonPattern(scope.Item, BoundComparisonPatternOperator.LessThan, Number(value)),
            "range" => new BoundRangePattern(scope.Item, null, Number(value)),
            "dictionaryKey" => new BoundDictionaryPattern(scope.Item, scope.Item, scope.Item, scope.Item, null,
                [new(Number(value), new BoundDiscardPattern(scope.Item))]),
            "dictionaryValue" => new BoundDictionaryPattern(scope.Item, scope.Item, scope.Item, scope.Item, null,
                [new(Number(0), new BoundConstantPattern(Number(value)))]),
            "nested" => new BoundOrPattern(new BoundConstantPattern(Number(0)), new BoundConstantPattern(Number(value))),
            _ => throw new InvalidOperationException()
        };
        var syntax = Parse("let result = match input { 1 when check => 1\n 1 => 2\n 2 => 3\n 1 => 4 }")
            .DescendantNodes().OfType<MatchExpressionSyntax>().Single();
        scope.MatchPatterns = new([Pattern(1), Pattern(1), Pattern(2), Pattern(1)]);
        scope.MatchValue(syntax);

        Assert.Equal(-1, scope.CatchAllIndex);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal(CompilerDiagnostics.MatchExpressionArmUnreachable.Id, diagnostic.Id);
        Assert.Equal(syntax.Arms[3].Pattern.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData("pattern")]
    [InlineData("guard")]
    [InlineData("value")]
    public void MatchCancellationRestoresOuterLookupAndBindingKeyword(string stage)
    {
        var scope = new Scope { CancelPattern = stage == "pattern", CancelMatch = stage };
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.Condition = new BoundTypeExpression(scope.Item);
        var match = Parse("func Read() { match input { let item when check => item } }")
            .DescendantNodes().OfType<MatchStatementSyntax>().Single();
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(match));
        Assert.Same(outer, scope.Current);
        Assert.Equal(0, scope.Depth);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
        Assert.False(scope.ExecutionGateHeld);
        Assert.Equal(0, scope.MatchValidations);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MatchStatementSeparatesIgnoredValuesFromImplicitAndAbruptReturns(bool tail, bool abrupt)
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.Condition = new BoundTypeExpression(scope.Item);
        scope.Value = abrupt ? new BoundReturnExpression(null, scope.Item) : new BoundTypeExpression(scope.Item);
        var suffix = tail ? "" : "\nObserve()";
        var match = Parse("func Read() { match input { let item when check => item }" + suffix + " }")
            .DescendantNodes().OfType<MatchStatementSyntax>().Single();
        var result = scope.BindStatement(match);
        if (tail && !abrupt)
        {
            var value = Assert.IsType<BoundMatchExpression>(Assert.IsType<BoundExpressionStatement>(result).Expression);
            Assert.Same(scope.Item, value.Type);
        }
        else
            Assert.IsType<BoundMatchStatement>(result);
        Assert.Equal(!tail, scope.Diagnostics.AsEnumerable().Any(d => d.Id == "RAV2107"));
        Assert.Same(tail ? scope.Item : null, scope.MatchTarget);
        Assert.NotSame(outer, scope.GuardLocal);
        Assert.NotNull(scope.GuardLocal);
        Assert.Same(scope.GuardLocal, scope.ValueLocal);
        Assert.Same(outer, scope.Current);
        Assert.Equal(1, scope.MatchValidations);
    }

    [Theory]
    [InlineData("match input { let item => item }")]
    [InlineData("input match { let item => item }")]
    public void MatchExpressionRequiresArmValuesAndPreservesTarget(string expression)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Variable(Parse("let result = " + expression), "result").Initializer!.Value;
        var match = Assert.IsType<BoundMatchExpression>(scope.MatchValue(syntax));
        Assert.Same(scope.Item, match.Type);
        Assert.Same(scope.Item, scope.MatchTarget);
        Assert.IsType<BoundRequiredResultExpression>(Assert.Single(match.Arms).Expression);
        Assert.Equal(0, scope.Depth);
        Assert.Equal(1, scope.MatchValidations);
    }

    [Fact]
    public void EmptyAndIncompleteStatementsKeepDistinctRecoveryValues()
    {
        var scope = new Scope();
        var empty = Assert.IsType<BoundExpressionStatement>(scope.BindStatement(SyntaxFactory.EmptyStatement()));
        Assert.IsType<BoundUnitExpression>(empty.Expression);
        var syntax = SyntaxFactory.IncompleteStatement(SyntaxFactory.Token(SyntaxKind.None));
        var incomplete = Assert.IsType<BoundExpressionStatement>(scope.BindStatement(syntax));
        var error = Assert.IsType<BoundErrorExpression>(incomplete.Expression);
        Assert.Same(scope.Error, error.Type);
        Assert.Equal(BoundExpressionReason.OtherError, error.Reason);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void UnsafeStatementRestoresContextAndGateAfterCancellation()
    {
        var scope = new Scope { CancelOnExpression = true };
        var syntax = Parse("unsafe { Observe() }").DescendantNodes().OfType<UnsafeStatementSyntax>().Single();
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(syntax));
        Assert.True(scope.SawUnsafeOperand);
        Assert.False(scope.InUnsafeContext);
        Assert.False(scope.ExecutionGateHeld);
        scope.CancelOnExpression = false;
        Assert.IsType<BoundBlockStatement>(scope.BindStatement(syntax));
        Assert.True(scope.SawUnsafeOperand);
        Assert.False(scope.InUnsafeContext);
        Assert.False(scope.ExecutionGateHeld);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AssignmentDispatchPreservesBoundShape(bool valid)
    {
        var scope = new Scope();
        var syntax = Parse("item = 1").DescendantNodes().OfType<AssignmentStatementSyntax>().Single();
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", scope.Item);
        scope.Value = valid
            ? new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), new BoundTypeExpression(scope.Item), scope.Item)
            : new BoundErrorExpression(scope.Error);
        var result = scope.BindStatement(syntax);
        if (valid)
            Assert.Same(scope.Value, Assert.IsType<BoundAssignmentStatement>(result).Expression);
        else
            Assert.Same(scope.Value, Assert.IsType<BoundExpressionStatement>(result).Expression);
        Assert.False(scope.ExecutionGateHeld);
    }

    [Fact]
    public void BlockQueriesSeedOnlyEarlierDeclarationsAndReuseProgress()
    {
        var root = Parse("""
            func Read() {
                let first = 1
                let _ = Skip()
                use stream = Open()
                use scopedItem = Open() in { }
                let (x, y) = pair
                func Nested() {}
                class Local {}
                let stop = first
                let after = stop
            }
            """);
        var binder = new Scope();
        var stop = Variable(root, "stop");
        binder.Seed(stop);
        Assert.Equal(["seed first", "seed stream", "pattern", "function Nested", "type"], binder.Events);
        binder.Events.Clear();
        binder.Seed(stop);
        binder.Seed(Variable(root, "first"));
        Assert.Empty(binder.Events);
        binder.Seed(Variable(root, "after"));
        Assert.Equal(["seed stop"], binder.Events);
        Assert.Equal(1, binder.TrackedParents);
    }

    [Fact]
    public void GlobalQueriesSkipTypeMembersAndDoNotInferInitializers()
    {
        var root = Parse("""
            let first = 1
            class Other {}
            func Read() {}
            let stop = first
            let later = 3
            """);
        var binder = new Scope();
        binder.EnsurePrecedingStatementContextForSemanticQuery(Variable(root, "stop"));
        binder.EnsurePrecedingStatementContextForSemanticQuery(Variable(root, "stop"));
        Assert.Equal(["seed first", "function Read"], binder.Events);
    }

    [Fact]
    public void SemanticQueriesDeclareBeforeInferringAndSkipCompleteAndAnnotatedLocals()
    {
        var root = Parse("""
            func Read() {
                let ready = 1
                let annotated: int = 2
                let missing = ready
                let broken = Unknown()
                let stop = missing
            }
            """);
        var binder = new Scope();
        var stop = Variable(root, "stop");
        binder.Record(Variable(root, "ready"), CompleteType());
        binder.Record(Variable(root, "broken"), Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        binder.EnsurePrecedingStatementContextForSemanticQuery(stop);
        Assert.Equal(["seed ready", "seed annotated", "seed missing", "seed broken", "infer missing", "infer broken"], binder.Events);

        binder.Events.Clear();
        binder.Record(Variable(root, "missing"), CompleteType());
        binder.Record(Variable(root, "broken"), CompleteType());
        binder.EnsurePrecedingStatementContextForSemanticQuery(stop);
        Assert.Empty(binder.Events);
    }

    [Fact]
    public void StandaloneDeclarationKeepsPrecedingLookupEnabled()
    {
        var root = Parse("var a = 1, b = 2");
        var binder = new Scope();
        binder.EnsureStatementDeclarations(root.DescendantNodes().OfType<LocalDeclarationStatementSyntax>().Single());
        Assert.Equal(["standalone a", "standalone b"], binder.Events);
    }

    [Theory]
    [InlineData(true, 2, true)]
    [InlineData(false, 0, true)]
    [InlineData(false, 1, true)]
    [InlineData(false, 2, false)]
    public void OnlyCompleteTypesCanUpgradeAnIncompleteLocal(bool unbound, int argumentCount, bool incomplete)
    {
        var generic = Named("Core", "Pair");
        Set(generic, "get_Arity", 2);
        Set(generic, "get_IsUnboundGenericType", unbound);
        Set(generic, "get_TypeParameters", ImmutableArray.Create(Parameter("A", 0), Parameter("B", 1)));
        Set(generic, "get_TypeArguments", Enumerable.Repeat<TypeSymbol>(CompleteType(), argumentCount).ToImmutableArray());
        var error = Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Assert.Equal(incomplete, Scope.CanUpgrade(generic, CompleteType()));
        Assert.Equal(!incomplete, Scope.CanUpgrade(error, generic));
        Assert.False(Scope.CanUpgrade(CompleteType(), generic));
    }

    [Theory]
    [InlineData("let", false, ScopedKind.None)]
    [InlineData("var", true, ScopedKind.None)]
    [InlineData("val", false, ScopedKind.None)]
    [InlineData("scoped let", false, ScopedKind.ScopedValue)]
    public void ShallowAnnotatedLocalRetainsSourceAndBindingKind(string keyword, bool mutable, ScopedKind scoped)
    {
        var node = Variable(Parse($"{keyword} item: int = Read()"), "item");
        var binder = new Scope();
        var local = Assert.IsAssignableFrom<LocalSymbol>(binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(binder.Item, local.Type);
        Assert.Same(binder.ContainingSymbol, local.ContainingSymbol);
        Assert.Equal(mutable, local.IsMutable);
        Assert.False(local.IsConst);
        Assert.Equal(scoped, local.ScopedKind);
        Assert.Equal(node.Identifier.Span, Assert.Single(local.Locations).SourceSpan);
        Assert.Same(node, Assert.Single(local.DeclaringSyntaxReferences).GetSyntax());
        Assert.Same(local, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(local, binder.Current);
        Assert.Equal(1, binder.Version);
        Assert.Equal(["validate"], binder.Events);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ShallowLookupDefersNewConstantsToInitializerEvaluation(bool allowInitializer)
    {
        var node = Variable(Parse("const item: int = 40 + 2"), "item");
        var binder = new Scope();
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: allowInitializer));
        Assert.Equal(0, binder.Version);
        Assert.Empty(binder.Events);
    }

    [Theory]
    [InlineData("Read()")]
    [InlineData("1 + Read()")]
    [InlineData("func() => 1")]
    public void SeedingDefersCallsAndClosuresThenUpgradesFromAvailableType(string initializer)
    {
        var node = Variable(Parse($"let item = {initializer}"), "item");
        var binder = new Scope();
        binder.Available = new TypeInfo(null, binder.Item);
        var placeholder = binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false);
        Assert.Same(binder.Error, placeholder!.Type);
        Assert.Same(placeholder, binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false));
        Assert.Empty(binder.Events);

        var upgraded = binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false);
        Assert.NotSame(placeholder, upgraded);
        Assert.Same(binder.Item, upgraded!.Type);
        Assert.Same(upgraded, binder.Current);
        Assert.Same(upgraded, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Equal(2, binder.Version);
        Assert.Equal(["available", "validate"], binder.Events);
    }

    [Fact]
    public void SeedingMayUseAvailableSimpleInitializer()
    {
        var node = Variable(Parse("let item = 1"), "item");
        var binder = new Scope();
        binder.Available = new TypeInfo(binder.Item, null);
        Assert.Same(binder.Item, binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false)!.Type);
        Assert.Equal(["available", "validate"], binder.Events);
    }

    [Fact]
    public void BoundFallbackIsSpeculativeAndRequiresAnInvocation()
    {
        var binder = new Scope();
        var node = Variable(Parse("let item = Read()"), "item");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false));
        Assert.Null(binder.TryDeclareLocalSymbolShallow(Variable(Parse("let item = unknown"), "item")));
        Assert.Equal(["available", "available"], binder.Events);
        binder.Events.Clear();
        var local = binder.TryDeclareLocalSymbolShallow(node);
        Assert.Same(binder.Item, local!.Type);
        Assert.Equal(["available", "bind", "validate"], binder.Events);
        Assert.False(binder.Diagnostics.IsReportingDisabled);
    }

    [Fact]
    public void MethodWithGenericNameSuppressesConstructorShortcut()
    {
        var binder = new Scope { Method = Make<MethodSymbol>(SymbolKind.Method, "Box") };
        var node = Variable(Parse("let item = Box<int>()"), "item");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false));
        Assert.Equal(["lookup Box", "available"], binder.Events);
    }

    [Fact]
    public void ActiveLocalIsReusedOnlyForTheSameDeclarationAndTree()
    {
        var binder = new Scope();
        var node = Variable(Parse("let item = input"), "item");
        var active = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(active, "get_Type", binder.Item);
        Set(active, "get_DeclaringSyntaxReferences", ImmutableArray.Create(node.GetReference()));
        binder.Active = active;
        Assert.Null(binder.TryDeclareLocalSymbolShallow(Variable(Parse("let item = input"), "item")));
        Assert.Same(active, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(active, binder.Current);
        Assert.Equal(1, binder.Version);
    }

    [Fact]
    public void DiscardNeverEntersLookup()
    {
        var binder = new Scope();
        var node = Variable(Parse("let _ = Read()"), "_");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node));
        Assert.Empty(binder.Events);
        Assert.Equal(0, binder.Version);
    }

    [Theory]
    [InlineData(true, null)]
    [InlineData(false, null)]
    [InlineData(true, 3)]
    [InlineData(false, 3)]
    public void TypeMismatchPreservesArrayDimensions(bool assignment, int? length)
    {
        var scope = new Scope();
        ArrayTypeSymbol ArrayOf(int? size)
        {
            var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "array", TypeKind.Array);
            Set(array, "get_ElementType", scope.Item);
            Set(array, "get_Rank", 1);
            Set(array, "get_FixedLength", size);
            return array;
        }
        scope.Mismatch(ArrayOf(length), ArrayOf(5), assignment);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal(length.HasValue ? "RAV1511" : "RAV1510", diagnostic.Id);
        object?[] expected = length.HasValue ? ["Item[3]", "Item[5]", 3, 5] : ["Item[]", "Item[5]"];
        Assert.Equal(expected, diagnostic.GetMessageArgs());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TypeMismatchKeepsExplicitHintAndDisplayArguments(bool assignment)
    {
        var scope = new Scope();
        var source = Named("Core", "Input");
        Set(source, "get_Arity", 0);
        scope.Mismatch(source, scope.Item, assignment);
        var diagnostics = scope.Diagnostics.AsEnumerable().ToArray();
        Assert.Equal([assignment ? "RAV1504" : "RAV1503", "RAV1507"], diagnostics.Select(d => d.Id).Order());
        Assert.All(diagnostics, d => Assert.Equal(new object?[] { "Input", "Item" }, d.GetMessageArgs()));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ParenthesizedNullableDefaultUsesNullDiagnostic(bool assignment)
    {
        var scope = new Scope();
        var nullable = CompleteType();
        Set(nullable, "get_IsNullable", true);
        scope.ExpressionMismatch(new BoundParenthesizedExpression(new BoundDefaultValueExpression(nullable)), assignment);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAV1509", diagnostic.Id);
        Assert.Equal("Item", Assert.Single(diagnostic.GetMessageArgs()));
    }

    private static NamedTypeSymbol CompleteType()
    {
        var type = Named("Core", "Item");
        Set(type, "get_IsRefLikeType", false);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_ContainingType", null);
        Set(type, "get_Arity", 0);
        return type;
    }

    [Theory]
    [InlineData("var a = 1, b = 2", false, "a,b")]
    [InlineData("use stream = Open()", true, "stream")]
    public void DeclarationGroupsBindInSourceOrder(string source, bool isUse, string names)
    {
        var scope = new Scope();
        var group = Assert.IsType<BoundLocalDeclarationStatement>(scope.BindGroup(Parse(source)));
        Assert.Equal(isUse, group.IsUsing);
        Assert.Equal(names.Split(','), group.Declarators.Select(d => d.Local.Name));
        Assert.Equal(names.Split(',').SelectMany(name => new[] { "value", "validate" }), scope.Events);
    }

    [Theory]
    [InlineData("let _ = Read()", null)]
    [InlineData("val _ = Read()", null)]
    [InlineData("use _ = Open()", "RAV0134")]
    [InlineData("let _: int", "RAV0166")]
    public void DiscardBindsWithoutPublishingALocal(string source, string? expected)
    {
        var scope = new Scope();
        var statement = Assert.IsType<BoundExpressionStatement>(scope.BindGroup(Parse(source)));
        if (expected == "RAV0166")
            Assert.IsType<BoundUnitExpression>(statement.Expression);
        else
            Assert.Equal("value", Assert.Single(scope.Events));
        Assert.Equal(expected is null ? [] : new[] { expected }, scope.Diagnostics.AsEnumerable().Select(d => d.Id));
        Assert.Empty(scope.Disposals);
        Assert.Equal(0, scope.Version);
    }

    [Fact]
    public void MutableUnderscoreStillBindsAsALocal()
    {
        var scope = new Scope();
        var statement = Assert.IsType<BoundLocalDeclarationStatement>(scope.BindGroup(Parse("var _ = Read()")));
        Assert.Equal("_", Assert.Single(statement.Declarators).Local.Name);
        Assert.Equal(1, scope.Version);
    }

    [Theory]
    [InlineData("let _: int = 42", true)]
    [InlineData("val _: int = Read()", false)]
    public void AnnotatedDiscardUsesTargetTypingAndConstantFallback(string source, bool succeeds)
    {
        var scope = new Scope { Assignable = false };
        var statement = Assert.IsType<BoundExpressionStatement>(scope.BindGroup(Parse(source)));
        Assert.Same(scope.Item, scope.LastTarget);
        Assert.Equal(1, scope.Assignments);
        Assert.Equal(1, scope.Evaluations);
        Assert.Equal(!succeeds, statement.Expression is BoundErrorExpression);
        Assert.Equal(0, scope.Version);
    }

    [Fact]
    public void MixedGroupSeedsAndRestoresOnlyNamedLocals()
    {
        var group = Parse("let _ = First(), item = Read(), _ = Last()");
        var scope = new Scope();
        var bound = scope.BindGroup(group);
        var item = scope.Current;
        Assert.Equal(["value", "value", "validate", "value"], scope.Events);
        Assert.Equal(1, scope.Version);
        scope.Restore(bound);
        Assert.Same(item, scope.Current);
        Assert.Empty(scope.Diagnostics.AsEnumerable());

        var root = Parse("""
            func Read() {
                let _ = First(), item = Read(), _ = Last()
                let _ = Skip()
                let stop = item
            }
            """);
        var query = new Scope();
        query.Record(Variable(root, "item"), query.Item);
        query.EnsurePrecedingStatementContextForSemanticQuery(Variable(root, "stop"));
        Assert.Equal("seed item", Assert.Single(query.Events));
    }

    [Fact]
    public void SeedingAConstantRequestsInitializerEvaluation()
    {
        var scope = new Scope();
        scope.SeedVariable(Variable(Parse("const item: int = 42"), "item"));
        Assert.Equal(["value", "validate"], scope.Events);
        Assert.True(scope.Current.IsConst);
        Assert.Equal(42, scope.Current.ConstantValue);
    }

    [Fact]
    public void FullBindingUpgradesPlaceholderAndDeclarationQueriesKeepIdentity()
    {
        var scope = new Scope();
        var syntax = Variable(Parse("let item = Read()"), "item");
        var placeholder = scope.TryDeclareLocalSymbolShallow(syntax, allowInitializerBinding: false);
        var bound = scope.BindLocal(syntax);
        Assert.NotSame(placeholder, bound.Local);
        Assert.Same(scope.Item, bound.Type);
        Assert.Same(scope.Item, bound.Initializer!.Type);
        Assert.Same(bound.Local, scope.Current);
        Assert.Same(bound.Local, scope.BindLocal(syntax, declarationOnly: true).Local);
        Assert.Equal(["value", "validate"], scope.Events);
        Assert.Equal(2, scope.Version);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void GenericFunctionAliasRetainsItsTargetAndIdentifierReference()
    {
        var scope = new Scope { Method = Make<MethodSymbol>(SymbolKind.Method, "Identity") };
        Set(scope.Method!, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        var syntax = Variable(Parse("let item = func<T>(value: T) -> T { return value }"), "item");
        var alias = Assert.IsType<SourceFunctionValueSymbol>(scope.BindLocal(syntax).Local);
        Assert.Same(scope.Method, alias.TargetMethod);
        Assert.Equal(0, scope.Assignments);
        Assert.Equal(syntax.Identifier.Span, Assert.Single(alias.DeclaringSyntaxReferences).Span);
        Assert.Same(alias, scope.BindLocal(syntax, declarationOnly: true).Local);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DuplicateIsReportedEvenWhenTheFirstDeclarationIsOnlyRecorded(bool active)
    {
        var scope = new Scope();
        var nodes = Parse("let item = 1\nlet item = 2").DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        if (active)
            scope.BindLocal(nodes[0]);
        else
            scope.Record(nodes[0], scope.Item);

        scope.BindLocal(nodes[1]);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAV0167", diagnostic.Id);
        Assert.Equal(nodes[1].Identifier.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void OuterDeclarationProducesShadowingDiagnostic()
    {
        var outer = new Scope();
        var scope = new Scope { Active = outer.BindLocal(Variable(Parse("let item = 1"), "item")).Local };
        scope.BindLocal(Variable(Parse("let item = 2"), "item"));
        Assert.Equal("RAV0168", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void OnlyDisposableDeclarationsAreTracked()
    {
        var scope = new Scope();
        scope.BindLocal(Variable(Parse("let other = Read()"), "other"));
        var resource = scope.BindLocal(Variable(Parse("use item = Open()"), "item"));
        Assert.Same(resource.Local, Assert.Single(scope.Disposals));
    }

    [Theory]
    [InlineData("let item: int", "RAV0166")]
    [InlineData("const item: int = Read()", "RAV0169")]
    [InlineData("scoped let item = Read()", "RAV0354")]
    public void InitializerDiagnosticsAreReportedOnce(string source, string id)
    {
        var scope = new Scope();
        var bound = scope.BindLocal(Variable(Parse(source), "item"));
        Assert.Same(scope.Item, bound.Type);
        Assert.Equal(id, Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void ConstantFallbackConvertsTheLiteralOnlyOnce()
    {
        var scope = new Scope { Assignable = false };
        scope.Value = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42L, scope.Item);
        var bound = scope.BindLocal(Variable(Parse("const item: int = 42"), "item"));
        var literal = Assert.IsType<BoundLiteralExpression>(bound.Initializer);
        Assert.Same(scope.Item, literal.ConvertedType);
        Assert.Equal(42, literal.Value);
        Assert.Equal(42, bound.Local.ConstantValue);
        Assert.Equal(1, scope.Evaluations);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void FailedAssignmentDoesNotAlsoReportANonConstant()
    {
        var scope = new Scope { Assignable = false };
        var bound = scope.BindLocal(Variable(Parse("const item: int = Read()"), "item"));
        Assert.IsType<BoundErrorExpression>(bound.Initializer);
        Assert.Equal(["value", "invalid", "validate"], scope.Events);
        Assert.Equal(1, scope.Evaluations);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void ScopedRefLikeValueKeepsItsScope()
    {
        var scope = new Scope();
        Set(scope.Item, "get_IsRefLikeType", true);
        var bound = scope.BindLocal(Variable(Parse("scoped let item = Read()"), "item"));
        Assert.Equal(ScopedKind.ScopedValue, bound.Local.ScopedKind);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void MethodGroupUsesTheInferredDelegateType()
    {
        var scope = new Scope();
        var target = CompleteType();
        Set(target, "get_TypeKind", TypeKind.Delegate);
        Set(target, "GetMembers", ImmutableArray<Symbol>.Empty);
        scope.Value = new BoundMethodGroupExpression(null, [Make<MethodSymbol>(SymbolKind.Method, "Read")],
            scope.Item, () => target);
        var bound = scope.BindLocal(Variable(Parse("let item = Read"), "item"));
        Assert.Same(target, bound.Type);
        Assert.Same(target, bound.Initializer!.Type);
        Assert.Equal(1, scope.Assignments);
    }

    [Fact]
    public void MissingDelegateIsInferredOnce()
    {
        var scope = new Scope();
        var calls = 0;
        scope.Value = new BoundMethodGroupExpression(null, [Make<MethodSymbol>(SymbolKind.Method, "Read")],
            scope.Item, () => { calls++; return null; });
        var bound = scope.BindLocal(Variable(Parse("let item = Read"), "item"));
        Assert.Same(scope.Error, bound.Type);
        Assert.Equal(1, calls);
        Assert.Equal(0, scope.Assignments);
    }

    [Fact]
    public void InvalidUseTargetIsNotTrackedForDisposal()
    {
        var scope = new Scope();
        Set(scope.Item, "get_IsNullable", true);
        Set(scope.Item, "get_SpecialType", SpecialType.System_Int32);
        scope.BindLocal(Variable(Parse("use item = Read()"), "item"));
        Assert.Equal("RAV1503", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        Assert.Empty(scope.Disposals);
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(true, false, true)]
    [InlineData(true, true, false)]
    public void ExceptionFreeCleanupHonorsAsyncScopeCapability(bool asyncOwner, bool retained, bool unsupported)
    {
        var scope = new Scope();
        scope.ConfigureCleanup(asyncOwner, retained);
        scope.BindLocal(Variable(Parse("use item = Open()"), "item"));
        Assert.Equal(unsupported ? new[] { "RAVT006" } : [], scope.Diagnostics.AsEnumerable().Select(d => d.Id));
        Assert.Single(scope.Disposals);
        Assert.Equal(1, scope.DisposalLookups);
    }

    [Theory]
    [InlineData("yield 1", true)]
    [InlineData("func Nested() { yield 1 }", false)]
    public void EarlyIteratorQueriesIgnoreNestedFunctionYields(string body, bool unsupported)
    {
        var scope = new Scope();
        scope.ConfigureCleanup(asyncOwner: false, retained: true);
        var syntax = Parse("func Read() {\nuse item = Open()\n" + body + "\n}");
        scope.BindLocal(Variable(syntax, "item"));
        Assert.Equal(unsupported ? new[] { "RAVT006" } : [], scope.Diagnostics.AsEnumerable().Select(d => d.Id));
    }

    [Theory]
    [InlineData("use item = Open()", true)]
    [InlineData("let item = Open()", false)]
    public void CachedStatementRestoresDeclarationsWithoutRebinding(string source, bool disposable)
    {
        var tree = SyntaxTree.ParseText(source);
        var model = new Model(Compilation.Create("StatementCache", [tree]), tree);
        var syntax = (StatementSyntax)Variable(tree.GetRoot(), "item").Parent!.Parent!;
        var original = new CachedScope(model);
        var cached = Assert.IsType<BoundLocalDeclarationStatement>(original.BindStatement(syntax));
        var local = Assert.Single(cached.Declarators).Local;
        var replay = new CachedScope(model);
        Assert.Same(cached, replay.BindStatement(syntax));
        Assert.Same(cached, replay.BindStatement(syntax));
        Assert.Same(local, replay.Current);
        Assert.Equal(0, replay.Evaluations);
        Assert.Equal(disposable ? 1 : 0, replay.DisposalLookups);
        if (disposable)
            Assert.Same(local, Assert.Single(replay.Disposals));
        else
            Assert.Empty(replay.Disposals);
    }

    [Fact]
    public void CachedUseRestoresLookupAndRegistersOncePerScope()
    {
        var scope = new Scope();
        var group = Assert.IsType<BoundLocalDeclarationStatement>(scope.BindGroup(Parse("use item = Open()")));
        var local = Assert.Single(group.Declarators).Local;
        scope.Restore(group);
        Assert.Same(local, scope.Current);
        Assert.Same(local, Assert.Single(scope.Disposals));
        Assert.Equal(1, scope.DisposalLookups);
        scope.Restore(group, depth: 1);
        scope.Restore(group, depth: 1);
        Assert.Equal([local, local], scope.Disposals);
        Assert.Equal(2, scope.DisposalLookups);
    }

    [Fact]
    public void FixedAddressInsideConversionUsesPinnedStorageWithoutDisposal()
    {
        var scope = new Scope();
        var address = new BoundAddressOfExpression(null, scope.Item);
        scope.Value = new BoundConversionExpression(address, scope.Item, default);
        var bound = scope.BindLocal(Variable(Parse("use item = fixed &value"), "item"));
        Assert.Same(address, bound.FixedAddressInitializer);
        Assert.Equal("<item>pinned", bound.FixedPinnedLocal!.Name);
        Assert.Same(address.Type, bound.FixedPinnedLocal.Type);
        Assert.Empty(scope.Disposals);
    }

    [Fact]
    public void NestedResourcesBelongToTheirOwnBlockAndRestoreOuterLookup()
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        var body = Parse("""
            func Read() {
                use first = Open()
                use item = Open() in {
                    use second = Open()
                    let inner = Read()
                }
                use last = Open()
            }
            """).DescendantNodes().OfType<FunctionStatementSyntax>().Single().Body!;
        var block = scope.BindBlockStatement(body);
        var nested = Assert.IsType<BoundBlockStatement>(block.Statements.ElementAt(1));
        Assert.Equal(["first", "last"], block.LocalsToDispose.Select(local => local.Name));
        Assert.Equal(["item", "second"], nested.LocalsToDispose.Select(local => local.Name));
        Assert.Same(outer, scope.Current);
        Assert.Equal(1, scope.VisibleLocals);
        Assert.Empty(scope.Disposals);
        Assert.Equal(0, scope.Depth);
    }

    [Fact]
    public void UseResourceShadowsOuterNameButConflictsWithBodyDeclaration()
    {
        var scope = new Scope();
        var body = Parse("""
            func Read() {
                let item = Read()
                use item = Open() in {
                    let item = Read()
                }
            }
            """).DescendantNodes().OfType<FunctionStatementSyntax>().Single().Body!;
        scope.BindBlockStatement(body);
        var duplicate = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAV0167", duplicate.Id);
        var inner = body.DescendantNodes().OfType<VariableDeclaratorSyntax>().Last();
        Assert.Equal(inner.Identifier.Span, duplicate.Location.SourceSpan);
    }

    [Fact]
    public void CancelledUseBlockRestoresNamesFunctionsAndResources()
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("use item = Open()"), "item")).Local;
        var statement = Parse("""
            use item = Open() in {
                func Nested() {}
                Cancel()
            }
            """).DescendantNodes().OfType<UseDeclarationStatementSyntax>().Single();
        scope.CancelOnExpression = true;
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(statement));
        Assert.Same(outer, scope.Current);
        Assert.Same(outer, Assert.Single(scope.Disposals));
        Assert.Equal(0, scope.VisibleFunctions);
        Assert.Equal(0, scope.Depth);
        scope.CancelOnExpression = false;
        var retry = Assert.IsType<BoundBlockStatement>(scope.BindStatement(statement));
        Assert.Single(retry.LocalsToDispose);
        Assert.Same(outer, scope.Current);
        Assert.Same(outer, Assert.Single(scope.Disposals));
    }

    [Fact]
    public void UseBlockPredeclaresLocalTypesAndRestoresShadowedTypes()
    {
        var scope = new Scope();
        var outer = scope.AddOuterType("Local");
        var statement = Parse("""
            use resource = Open() in {
                Read()
                class Local {}
                class Local {}
            }
            """).DescendantNodes().OfType<UseDeclarationStatementSyntax>().Single();
        scope.BindStatement(statement);
        var duplicate = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAV0600", duplicate.Id);
        var types = statement.DescendantNodes().OfType<TypeDeclarationStatementSyntax>().ToArray();
        Assert.Equal(types[1].Declaration.Identifier.Span, duplicate.Location.SourceSpan);
        var visible = Assert.IsType<SourceNamedTypeSymbol>(scope.TypeAtExpression);
        Assert.Equal(types[0].Declaration.Span, Assert.Single(visible.DeclaringSyntaxReferences).Span);
        Assert.Same(outer, scope.CurrentType);
    }

    [Fact]
    public void BlockFunctionsAreVisibleBeforeTheirDeclarationAndOverloadsAreRestored()
    {
        var scope = new Scope();
        scope.AddOuterFunction("Read");
        var body = Parse("""
            func Run() {
                Read()
                func Read() {}
                func Read() {}
                func Other() {}
            }
            """).DescendantNodes().OfType<FunctionStatementSyntax>().First().Body!;
        scope.BindBlockStatement(body);
        Assert.Equal(3, scope.FunctionsAtExpression);
        Assert.Equal(1, scope.VisibleFunctions);
        Assert.Equal("RAV0112", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExpressionBlockPreservesOnlyItsFinalValueWhenRequested(bool expressionContext)
    {
        var scope = new Scope();
        var block = Parse("let result = { First()\n Last() }").DescendantNodes().OfType<BlockSyntax>().Single();
        var bound = scope.BindBlock(block, isExpressionContext: expressionContext);
        Assert.Equal(2, bound.Statements.Count());
        Assert.Equal(expressionContext ? 1 : 0, scope.PreservedValues);
        Assert.Equal(0, scope.ExpressionDepth);
        Assert.Equal(0, scope.Depth);
        Assert.Equal(1, scope.ReachabilityChecks);
    }

    [Fact]
    public void DisallowedReturnReportsOneDiagnosticAndSkipsReachability()
    {
        var scope = new Scope();
        var block = Parse("let result = func() { return }").DescendantNodes().OfType<BlockSyntax>().Single();
        var bound = scope.BindBlock(block, allowReturn: false);
        Assert.Equal("RAV1900", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        Assert.IsType<BoundUnitExpression>(Assert.IsType<BoundExpressionStatement>(Assert.Single(bound.Statements)).Expression);
        Assert.Equal(0, scope.ReachabilityChecks);
        Assert.Equal(0, scope.ExpressionDepth);
    }

    [Fact]
    public void ForwardAndBackwardJumpsShareTheDeclaredLabel()
    {
        var root = Parse("""
            func Read() {
                goto @loop
                @loop: Work()
                goto @loop
            }
            """);
        var scope = new Scope();
        var jumps = root.DescendantNodes().OfType<GotoStatementSyntax>().ToArray();
        var forward = Assert.IsType<BoundGotoStatement>(scope.BindStatement(jumps[0]));
        var labeled = Assert.IsType<BoundLabeledStatement>(scope.BindStatement(root.DescendantNodes().OfType<LabeledStatementSyntax>().Single()));
        var backward = Assert.IsType<BoundGotoStatement>(scope.BindStatement(jumps[1]));
        Assert.False(forward.IsBackward);
        Assert.True(backward.IsBackward);
        Assert.Equal("loop", labeled.Label.Name);
        Assert.Same(labeled.Label, forward.Target);
        Assert.Same(labeled.Label, backward.Target);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData("func Inner() { hidden: Work() }")]
    [InlineData("let inner = func() { hidden: Work() }")]
    public void NestedBodyLabelsAreInvisibleToOuterJumps(string nested)
    {
        var root = Parse("func Read() { goto hidden\n" + nested + "\n}");
        var scope = new Scope();
        scope.BindStatement(root.DescendantNodes().OfType<GotoStatementSyntax>().Single());
        Assert.Equal("RAV2501", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData("if true { use item = Open() in { goto done } }\ndone: Work()", false, "RAV2503")]
    [InlineData("if true { use item = Open() in { Work() }\ngoto done }\ndone: Work()", false, null)]
    [InlineData("if true { start: use item = Open()\ngoto done }\ndone: Work()", false, "RAV2503")]
    [InlineData("goto done\nuse item = Open() in { done: Work() }", true, "RAVT007")]
    [InlineData("goto done\nuse item = Open()\ndone: Work()", true, "RAVT007")]
    [InlineData("use item = Open() in { goto done }\ndone: Work()", true, null)]
    public void JumpChecksUseTheActiveResourceLifetime(string body, bool exceptionFree, string? expected)
    {
        var root = Parse("func Read() { " + body + "\n}");
        var scope = new Scope();
        if (exceptionFree)
            scope.ConfigureCleanup(asyncOwner: false, retained: false);
        scope.BindStatement(root.DescendantNodes().OfType<GotoStatementSyntax>().Single());
        if (expected is null)
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        else
            Assert.Equal(expected, Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void ChainedLoopLabelsResolveOnlyInsideTheLoop()
    {
        var root = Parse("""
            func Read() {
                outer: inner: loop {
                    break outer
                    continue inner
                }
                break inner
            }
            """);
        var scope = new Scope();
        var breaks = root.DescendantNodes().OfType<BreakStatementSyntax>().ToArray();
        var next = root.DescendantNodes().OfType<ContinueStatementSyntax>().Single();
        Assert.Equal("outer", Assert.IsType<BoundBreakStatement>(scope.BindStatement(breaks[0])).TargetLabel?.Name);
        Assert.Equal("inner", Assert.IsType<BoundContinueStatement>(scope.BindStatement(next)).TargetLabel?.Name);
        Assert.Null(Assert.IsType<BoundBreakStatement>(scope.BindStatement(breaks[1])).TargetLabel);
        Assert.Equal("RAV2606", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void LoopDepthRestoresEvenWhenBindingIsCancelled()
    {
        var scope = new Scope { CancelOnExpression = true };
        var root = Parse("func Read() { Work()\nbreak\ncontinue\n}");
        Assert.Throws<OperationCanceledException>(() => scope.Loop(root.DescendantNodes().OfType<ExpressionStatementSyntax>().Single()));
        var stop = root.DescendantNodes().OfType<BreakStatementSyntax>().Single();
        var next = root.DescendantNodes().OfType<ContinueStatementSyntax>().Single();
        scope.Loop(stop);
        scope.Loop(next);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
        scope.BindStatement(stop);
        scope.BindStatement(next);
        var diagnostics = scope.Diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).ToArray();
        Assert.Equal(["RAV2600", "RAV2601"], diagnostics.Select(d => d.Id));
        Assert.Equal(stop.BreakKeyword.Span, diagnostics[0].Location.SourceSpan);
        Assert.Equal(next.ContinueKeyword.Span, diagnostics[1].Location.SourceSpan);
    }

    [Fact]
    public void AbruptExpressionsUseTheContextualType()
    {
        var scope = new Scope();
        var root = Parse("""
            func Read() {
                let x = match flag {
                    true => break
                    _ => continue
                }
            }
            """);
        var stop = root.DescendantNodes().OfType<BreakExpressionSyntax>().Single();
        var next = root.DescendantNodes().OfType<ContinueExpressionSyntax>().Single();
        Assert.Same(scope.Item, scope.Stop(stop).Type);
        Assert.Same(scope.Item, scope.Next(next).Type);
        var diagnostics = scope.Diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).ToArray();
        Assert.Equal(["RAV2600", "RAV2601"], diagnostics.Select(d => d.Id));
        Assert.Equal(stop.BreakKeyword.Span, diagnostics[0].Location.SourceSpan);
        Assert.Equal(next.ContinueKeyword.Span, diagnostics[1].Location.SourceSpan);
    }

    [Theory]
    [InlineData("if let item: int = input { Work() } else { Other() }", false)]
    [InlineData("while let item: int = input { Work() }", true)]
    public void HeaderBindingsRestoreShadowedLocalsBeforeElseAndAfterLoop(string text, bool loop)
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.Condition = new BoundTypeExpression(scope.Item);
        var statement = Parse("func Read() { " + text + " }").DescendantNodes()
            .OfType<FunctionStatementSyntax>().Single().Body!.Statements[0];
        var bound = scope.BindStatement(statement);
        Assert.Equal(0, scope.SubjectDepth);
        var condition = loop ? Assert.IsType<BoundWhileStatement>(bound).Condition : Assert.IsType<BoundIfStatement>(bound).Condition;
        var pattern = Assert.IsType<BoundDeclarationPattern>(Assert.IsType<BoundIsPatternExpression>(condition).Pattern);
        var capture = Assert.IsType<BoundSingleVariableDesignator>(pattern.Designator).Local;
        Assert.Equal("RAV0168", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        Assert.NotSame(outer, capture);
        Assert.Same(capture, scope.BranchLocals[0]);
        if (!loop)
            Assert.Same(outer, scope.BranchLocals[1]);
        Assert.Same(outer, scope.Current);
        Assert.Equal(0, scope.Depth);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
    }

    [Theory]
    [InlineData("if", true)]
    [InlineData("if", false)]
    [InlineData("while", true)]
    [InlineData("while", false)]
    public void CancelledPatternsRestoreLookupAndBindingMode(string keyword, bool duringPattern)
    {
        var scope = new Scope { CancelPattern = duringPattern, CancelOnExpression = !duringPattern };
        scope.Condition = new BoundTypeExpression(scope.Item);
        var statement = Parse("func Read() { " + keyword + " let item: int = input { Work() } }")
            .DescendantNodes().OfType<FunctionStatementSyntax>().Single().Body!.Statements[0];
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(statement));
        Assert.Equal(0, scope.Depth);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
        scope.CancelOnExpression = scope.CancelPattern = false;
        scope.BindStatement(statement);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData("loop { break }")]
    [InlineData("while flag { continue }")]
    [InlineData("while let item: int = input { break }")]
    public void LoopBodiesAllowUnlabeledTransfers(string text)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        var statement = Parse("func Read() { " + text + " }").DescendantNodes()
            .OfType<FunctionStatementSyntax>().Single().Body!.Statements[0];
        scope.BindStatement(statement);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
        Assert.Equal(0, scope.VisibleLocals);
    }

    [Theory]
    [InlineData("", false)]
    [InlineData("After()", true)]
    public void OnlyTrailingBranchesSupplyImplicitReturnValues(string after, bool warns)
    {
        var scope = new Scope();
        Set(scope.Item, "get_SpecialType", SpecialType.System_Int32);
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Parse("func Read() -> int { if flag { First() } else { Second() }\n" + after + "\n}")
            .DescendantNodes().OfType<IfStatementSyntax>().Single();
        scope.BindStatement(syntax);
        if (warns)
            Assert.Equal("RAV2108", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        else
            Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void FinallyOnlyDoesNotResolveExceptionOrFilterTypes()
    {
        var scope = new Scope();
        var syntax = Parse("try { } finally { Cleanup() }").DescendantNodes().OfType<TryStatementSyntax>().Single();
        var statement = Assert.IsType<BoundTryStatement>(scope.BindStatement(syntax));
        Assert.Empty(statement.CatchClauses);
        Assert.NotNull(statement.FinallyBlock);
        Assert.Empty(scope.SpecialTypes);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void CatchLocalIsVisibleInFilterAndHandlerOnly()
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.Condition = new BoundTypeExpression(scope.Item);
        scope.SpecialTypes.Clear();
        var syntax = Parse("""
            try { }
            catch (Exception item) when enabled { Handle() }
            catch { Other() }
            finally { Cleanup() }
            """).DescendantNodes().OfType<TryStatementSyntax>().Single();
        var result = Assert.IsType<BoundTryStatement>(scope.BindStatement(syntax));
        Assert.Equal(2, result.CatchClauses.Length);
        var first = result.CatchClauses[0];
        Assert.NotNull(first.Local);
        Assert.Same(first.Local, scope.FilterLocal);
        Assert.Same(scope.Condition, first.Guard);
        Assert.Equal(1, scope.BooleanChecks);
        Assert.Same(first.Local, scope.BranchLocals[0]);
        Assert.Same(outer, scope.BranchLocals[1]);
        Assert.Same(outer, scope.BranchLocals[2]);
        Assert.Same(outer, scope.Current);
        Assert.Equal([SpecialType.System_Exception, SpecialType.System_Boolean], scope.SpecialTypes);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CatchScopeRestoresAfterCancellation(bool filter)
    {
        var scope = new Scope { CancelFilter = filter, CancelOnExpression = !filter };
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Parse("try { } catch (Exception item) when enabled { Work() }")
            .DescendantNodes().OfType<TryStatementSyntax>().Single();
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(syntax));
        Assert.Equal(0, scope.Depth);
        Assert.Equal(0, scope.VisibleLocals);
        scope.CancelFilter = scope.CancelOnExpression = false;
        scope.BindStatement(syntax);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData("try { } catch { throw }", true)]
    [InlineData("try { } catch { try { throw } finally { } }", true)]
    [InlineData("try { } catch { try { } finally { throw } }", false)]
    [InlineData("try { } catch { func Inner() { throw } }", false)]
    [InlineData("throw", false)]
    public void RethrowRequiresAnActiveHandler(string source, bool allowed)
    {
        var scope = new Scope();
        var syntax = Parse(source).DescendantNodes().OfType<ThrowStatementSyntax>().Single();
        Assert.Null(Assert.IsType<BoundThrowStatement>(scope.BindStatement(syntax)).Expression);
        if (allowed)
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        else
            Assert.Equal("RAV1029", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void ThrowStatementAndExpressionConvertTheirOperandsOnce()
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        var statement = Parse("throw failure").DescendantNodes().OfType<ThrowStatementSyntax>().Single();
        var expression = Parse("let x = value ?? throw failure").DescendantNodes().OfType<ThrowExpressionSyntax>().Single();
        Assert.Same(scope.Condition, Assert.IsType<BoundThrowStatement>(scope.BindStatement(statement)).Expression);
        var abrupt = Assert.IsType<BoundThrowExpression>(scope.ThrowValue(expression));
        Assert.Same(scope.Condition, abrupt.Expression);
        Assert.Same(scope.Item, abrupt.Type);
        Assert.Equal(2, scope.ThrowConversions);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LockRequiresAvailableRuntimeMethods(bool available)
    {
        var scope = new Scope { LockAvailable = available };
        Set(scope.Item, "get_IsReferenceType", true);
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Parse("lock gate { Work() }").DescendantNodes().OfType<LockStatementSyntax>().Single();
        var bound = Assert.IsType<BoundLockStatement>(scope.BindStatement(syntax));
        Assert.Same(scope.Condition, bound.Expression);
        Assert.IsType<BoundBlockStatement>(bound.Body);
        if (available)
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        else
            Assert.Equal("RAVT008", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReturnPayloadUsesContainingTypeAndConvertsOnce(bool expression)
    {
        var scope = new Scope();
        scope.Condition = new BoundTypeExpression(scope.Item);
        if (expression)
        {
            var syntax = Parse("func Read() { let x = value ?? return other }")
                .DescendantNodes().OfType<ReturnExpressionSyntax>().Single();
            var bound = Assert.IsType<BoundReturnExpression>(scope.ReturnValue(syntax));
            Assert.Same(scope.Item, bound.Type);
            Assert.Same(scope.Condition, bound.Expression);
        }
        else
        {
            var syntax = Parse("func Read() { return other }").DescendantNodes().OfType<ReturnStatementSyntax>().Single();
            var bound = Assert.IsType<BoundReturnStatement>(scope.BindStatement(syntax));
            Assert.Same(scope.Condition, bound.Expression);
            Assert.Equal(syntax.Expression!.Span, bound.ExpressionSyntax!.Span);
        }
        Assert.Same(scope.Item, scope.ReturnContext);
        Assert.Equal(1, scope.Assignments);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BareReturnsWithoutYieldUseUnitConversion(bool expression)
    {
        var scope = new Scope();
        if (expression)
        {
            var syntax = Parse("func Read() { let x = value ?? return\n}")
                .DescendantNodes().OfType<ReturnExpressionSyntax>().Single();
            Assert.Null(Assert.IsType<BoundReturnExpression>(scope.ReturnValue(syntax)).Expression);
        }
        else
        {
            var syntax = Parse("func Read() { return }").DescendantNodes().OfType<ReturnStatementSyntax>().Single();
            Assert.Null(Assert.IsType<BoundReturnStatement>(scope.BindStatement(syntax)).Expression);
        }
        Assert.Equal([SpecialType.System_Unit], scope.SpecialTypes);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void IteratorReturnBindsPayloadWithoutReturnContextAndRejectsIt()
    {
        var scope = new Scope();
        Set(scope.ContainingSymbol, "get_IsIterator", true);
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Parse("func Read() { return other }").DescendantNodes().OfType<ReturnStatementSyntax>().Single();
        var bound = Assert.IsType<BoundReturnStatement>(scope.BindStatement(syntax));
        Assert.Same(scope.Condition, bound.Expression);
        Assert.Null(scope.ReturnContext);
        Assert.Equal(0, scope.Assignments);
        Assert.Equal("RAV2711", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void AsyncReturnTargetsTheTaskPayload()
    {
        var scope = new Scope();
        var task = Named("Core", "Task");
        Set(task, "get_IsNullable", false);
        Set(task, "get_SpecialType", SpecialType.System_Threading_Tasks_Task_T);
        Set(task, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(scope.Item));
        Set(scope.ContainingSymbol, "get_IsAsync", true);
        Set(scope.ContainingSymbol, "get_ReturnType", task);
        scope.Condition = new BoundTypeExpression(scope.Item);
        var syntax = Parse("func Read() { return other }").DescendantNodes().OfType<ReturnStatementSyntax>().Single();
        scope.BindStatement(syntax);
        Assert.Same(scope.Item, scope.ReturnContext);
        Assert.Equal(1, scope.Assignments);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(false, RefKind.None, "RAV1909")]
    [InlineData(true, RefKind.None, "RAV1910")]
    [InlineData(true, RefKind.Ref, null)]
    public void ByRefReturnChecksOriginalStorageThroughConversions(bool parameter, RefKind kind, string? error)
    {
        var scope = new Scope();
        var target = new RefTypeSymbol(scope.Item);
        Set(scope.ContainingSymbol, "get_ReturnType", target);
        var symbol = parameter ? (Symbol)Make<ParameterSymbol>(SymbolKind.Parameter, "source") : Make<LocalSymbol>(SymbolKind.Local, "source");
        Set(symbol, "get_Type", scope.Item);
        Set(symbol, "get_RefKind", kind);
        BoundExpression storage = parameter ? new BoundParameterAccess((ParameterSymbol)symbol) : new BoundLocalAccess((LocalSymbol)symbol);
        var value = new BoundConversionExpression(new BoundAddressOfExpression(storage), target, default);
        var result = scope.CheckStorage(value, Parse("return source"));
        if (error is null)
        {
            Assert.Same(value, result);
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        }
        else
        {
            Assert.IsType<BoundErrorExpression>(result);
            Assert.Equal(error, Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void YieldTargetsDirectValuesButNeverTheDelegatedCollection(bool expression, bool delegated)
    {
        var scope = new Scope();
        scope.ConfigureIterator(false);
        var operand = delegated ? "from source" : "source";
        var text = expression ? $"let done = (yield {operand})" : $"yield {operand}";
        var root = Parse("func Read() { " + text + " }");
        if (expression)
        {
            var bound = scope.YieldValue(root.DescendantNodes().OfType<YieldExpressionSyntax>().Single());
            Assert.Same(scope.Item, bound.ElementType);
            Assert.Equal(IteratorMethodKind.Enumerable, bound.IteratorKind);
            Assert.Equal(delegated, bound.Iteration is not null);
            Assert.Same(scope.Condition, bound.Expression);
            Assert.Equal([SpecialType.System_Unit], scope.SpecialTypes);
        }
        else
        {
            var bound = Assert.IsType<BoundYieldStatement>(scope.BindStatement(root.DescendantNodes().OfType<YieldStatementSyntax>().Single()));
            Assert.Same(scope.Item, bound.ElementType);
            Assert.Equal(IteratorMethodKind.Enumerable, bound.IteratorKind);
            Assert.Equal(delegated, bound.Iteration is not null);
            Assert.Same(scope.Condition, bound.Expression);
        }
        Assert.Equal(delegated ? 0 : 1, scope.Assignments);
        Assert.Equal(delegated ? 0 : 1, scope.YieldContexts);
        Assert.Equal(delegated ? 1 : 0, scope.SyncIterations);
        Assert.Equal(0, scope.AsyncProbes);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AsyncDelegationPrefersAsyncAndFallsBackToSync(bool hasAsync)
    {
        var scope = new Scope { AsyncAvailable = hasAsync };
        scope.ConfigureIterator(true);
        var syntax = Parse("func Read() { yield from source }").DescendantNodes().OfType<YieldStatementSyntax>().Single();
        var bound = Assert.IsType<BoundYieldStatement>(scope.BindStatement(syntax));
        Assert.Equal(IteratorMethodKind.AsyncEnumerable, bound.IteratorKind);
        Assert.Equal(hasAsync ? ForIterationKind.Async : ForIterationKind.NonGeneric, bound.Iteration!.Kind);
        Assert.Equal(1, scope.AsyncProbes);
        Assert.Equal(hasAsync ? 0 : 1, scope.SyncIterations);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void OnlyTheFunctionTailReceivesTheReturnType()
    {
        var scope = new Scope();
        var body = Parse("func Read() -> int { First()\n Last() }").DescendantNodes().OfType<BlockStatementSyntax>().Single();
        foreach (var statement in body.Statements)
            Assert.IsType<BoundExpressionStatement>(scope.BindStatement(statement));
        Assert.Collection(scope.StatementTargets, Assert.Null, target => Assert.Same(scope.Item, target));
    }

    [Fact]
    public void ParenthesesDoNotTurnATypeIntoAStatementValue()
    {
        var scope = new Scope();
        scope.Value = new BoundParenthesizedExpression(new BoundTypeExpression(scope.Item));
        var syntax = Parse("func Read() { (Item) }").DescendantNodes().OfType<ExpressionStatementSyntax>().Single();
        var statement = Assert.IsType<BoundExpressionStatement>(scope.BindStatement(syntax));
        Assert.IsType<BoundErrorExpression>(statement.Expression);
        Assert.Equal(CompilerDiagnostics.TypeUsedAsValue.Id, Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData("if true", false)]
    [InlineData("if let item: int = input", true)]
    public void DiscardedConditionalKeepsBothBranchesAsStatements(string header, bool pattern)
    {
        var scope = new Scope();
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.ConfigureDiscard();
        var block = Parse("let result = { " + header + " { First() } else { Last() } }").DescendantNodes().OfType<BlockSyntax>().First();
        var bound = scope.BindBlock(block, isExpressionContext: false);
        var conditional = Assert.IsType<BoundIfStatement>(Assert.Single(bound.Statements));
        Assert.IsType<BoundBlockStatement>(conditional.ThenNode);
        Assert.IsType<BoundBlockStatement>(conditional.ElseNode);
        Assert.Equal(2, scope.BranchLocals.Count);
        if (pattern)
            Assert.NotSame(outer, scope.BranchLocals[0]);
        else
            Assert.Same(outer, scope.BranchLocals[0]);
        Assert.Same(outer, scope.BranchLocals[1]);
        Assert.Same(outer, scope.Current);
        Assert.Equal(0, scope.Depth);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DiscardedPatternRestoresLookupOnCancellation(bool duringPattern)
    {
        var scope = new Scope { CancelPattern = duringPattern, CancelOnExpression = !duringPattern };
        scope.ConfigureDiscard();
        var syntax = Parse("let result = if let item: int = input { Work() } else { Other() }")
            .DescendantNodes().OfType<IfPatternExpressionSyntax>().Single();
        Assert.Throws<OperationCanceledException>(() => scope.Discard(syntax));
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Equal(0, scope.Depth);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
    }

    [Fact]
    public void DiscardingAnAbruptOperandPreservesTheExit()
    {
        var scope = new Scope();
        var syntax = Parse("let value = Read()").DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        scope.Condition = new BoundReturnExpression(null, scope.Item);
        Assert.Same(scope.Condition, scope.Discard(syntax));
        Assert.Empty(scope.SpecialTypes);
    }

    [Theory]
    [InlineData("Observe()\n return 0", false, false)]
    [InlineData("Observe()", false, true)]
    [InlineData("Observe()", true, false)]
    public void GuardedDeclarationPublishesCapturesOnlyAfterFailureBranch(string failure, bool unreachable, bool fallsThrough)
    {
        var scope = new Scope { UnreachableEnd = unreachable };
        var outer = scope.BindLocal(Variable(Parse("let item = Read()"), "item")).Local;
        scope.ConfigureDiscard();
        var syntax = GuardedDeclaration(failure);
        var bound = Assert.IsType<BoundIfStatement>(scope.BindStatement(syntax));
        var test = Assert.IsType<BoundIsPatternExpression>(bound.Condition);
        var pattern = Assert.IsType<BoundDeclarationPattern>(test.Pattern);
        var capture = Assert.IsType<BoundSingleVariableDesignator>(pattern.Designator).Local;
        Assert.Same(outer, Assert.Single(scope.BranchLocals));
        Assert.NotSame(outer, capture);
        Assert.Same(capture, scope.Current);
        Assert.Equal(failure.Contains("return") ? 0 : 1, scope.FlowChecks);
        var diagnostics = scope.Diagnostics.AsEnumerable().Where(d => d.Id == "RAV1616");
        if (fallsThrough)
            Assert.Equal(syntax.ElseClause!.Span, Assert.Single(diagnostics).Location.SourceSpan);
        else
            Assert.Empty(diagnostics);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CancelledGuardedDeclarationNeverPublishesCaptures(bool duringPattern)
    {
        var scope = new Scope { CancelPattern = duringPattern, CancelOnExpression = !duringPattern };
        scope.ConfigureDiscard();
        var syntax = GuardedDeclaration("Observe()\n return 0");
        Assert.Throws<OperationCanceledException>(() => scope.BindStatement(syntax));
        Assert.Equal(0, scope.Depth);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
        scope.CancelPattern = scope.CancelOnExpression = false;
        scope.BindStatement(syntax);
        Assert.Null(Assert.Single(scope.BranchLocals));
        Assert.Equal(1, scope.VisibleLocals);
    }

    private static PatternDeclarationAssignmentStatementSyntax GuardedDeclaration(string failure)
        => Parse("func Read() -> int { let item: int = input else { " + failure + " } }")
            .DescendantNodes().OfType<PatternDeclarationAssignmentStatementSyntax>().Single();

    [Fact]
    public void GuardedDeclarationReportsAnInlineBindingConflictOnce()
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        var syntax = Parse("func Read() -> int { let [let item] = input else { return 0 } }")
            .DescendantNodes().OfType<PatternDeclarationAssignmentStatementSyntax>().Single();
        scope.BindStatement(syntax);
        var conflict = Assert.Single(scope.Diagnostics.AsEnumerable().Where(d => d.Id == "RAV1613"));
        Assert.Equal("let", syntax.SyntaxTree!.GetText().ToString(conflict.Location.SourceSpan));
    }

    [Fact]
    public void UnguardedPatternPassesBindingKeywordAndOperandToAssignment()
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        var syntax = Parse("let (x, y) = pair").DescendantNodes().OfType<PatternDeclarationAssignmentStatementSyntax>().Single();
        var statement = Assert.IsType<BoundExpressionStatement>(scope.BindStatement(syntax));
        Assert.Same(scope.Condition, statement.Expression);
        Assert.Equal(SyntaxKind.LetKeyword, scope.AssignmentKeyword);
        Assert.Equal(0, scope.FlowChecks);
    }

    [Theory]
    [InlineData("for in items", false)]
    [InlineData("for _ in items", false)]
    [InlineData("for item in items", true)]
    [InlineData("for let item in items", true)]
    public void ForLoopBindsCollectionOutsideTheIterationScope(string header, bool named)
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        var loop = new Scope();
        loop.ConfigureDiscard();
        var bound = scope.For(header, loop);
        Assert.Same(scope.Condition, bound.Collection);
        Assert.Equal(1, scope.SyncIterations);
        Assert.Equal(0, loop.SyncIterations);
        Assert.Equal(0, scope.VisibleLocals);
        Assert.Equal(named ? 1 : 0, loop.VisibleLocals);
        Assert.Same(bound.Local, Assert.Single(loop.BranchLocals));
        if (named)
        {
            Assert.Same(scope.Item, bound.Local!.Type);
            Assert.False(bound.Local.IsMutable);
        }
        else
            Assert.Null(bound.Local);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
        Assert.Empty(loop.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void ForPatternStorageIsImplicitAndOnlyCapturesEnterLookup()
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        var bound = scope.For("for let (item, _) in items", scope);
        Assert.True(bound.Local!.IsImplicitlyDeclared);
        Assert.NotSame(bound.Local, scope.Current);
        Assert.Same(scope.Current, Assert.Single(scope.BranchLocals));
        Assert.Equal(1, scope.VisibleLocals);
        Assert.Equal(SyntaxKind.None, scope.PatternKeyword);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData("for item in 1..5 by 2", (int)ForIterationKind.Range, null)]
    [InlineData("for item in items by 2", (int)ForIterationKind.NonGeneric, "RAV2605")]
    [InlineData("await for item in items", (int)ForIterationKind.Async, "RAV2700")]
    [InlineData("for var item in items", (int)ForIterationKind.NonGeneric, "RAV0343")]
    public void ForLoopSelectsIterationAndReportsInvalidModifiers(string header, int kind, string? diagnostic)
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        Set(scope.Item, "get_SpecialType", SpecialType.System_Int32);
        var bound = scope.For(header, scope);
        Assert.Equal((ForIterationKind)kind, bound.Iteration.Kind);
        Assert.Equal(kind == (int)ForIterationKind.Range ? 0 : 1, scope.CollectionBinds);
        if (diagnostic is null)
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        else
            Assert.Equal(diagnostic, Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData(SpecialType.System_Byte, typeof(byte))]
    [InlineData(SpecialType.System_SByte, typeof(sbyte))]
    [InlineData(SpecialType.System_Int16, typeof(short))]
    [InlineData(SpecialType.System_UInt16, typeof(ushort))]
    [InlineData(SpecialType.System_Int32, typeof(int))]
    [InlineData(SpecialType.System_UInt32, typeof(uint))]
    [InlineData(SpecialType.System_Int64, typeof(long))]
    [InlineData(SpecialType.System_UInt64, typeof(ulong))]
    [InlineData(SpecialType.System_Char, typeof(char))]
    [InlineData(SpecialType.System_Single, typeof(float))]
    [InlineData(SpecialType.System_Double, typeof(double))]
    [InlineData(SpecialType.System_Decimal, typeof(decimal))]
    public void OmittedRangeStartAndStepUseElementType(SpecialType kind, Type runtimeType)
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        Set(scope.Item, "get_SpecialType", kind);
        var bound = scope.For("for item in ..limit", scope);
        Assert.Equal(ForIterationKind.Range, bound.Iteration.Kind);
        Assert.True(bound.Iteration.RangeUpperExclusive);
        var start = Assert.IsType<BoundLiteralExpression>(bound.Iteration.RangeStart);
        var step = Assert.IsType<BoundLiteralExpression>(bound.Iteration.RangeStep);
        Assert.IsType(runtimeType, start.Value);
        Assert.IsType(runtimeType, step.Value);
        Assert.Equal(0, Convert.ToInt32(start.Value));
        Assert.Equal(1, Convert.ToInt32(step.Value));
        Assert.Equal(1, scope.IndexLookups);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData("(0)", true)]
    [InlineData("(1)", false)]
    public void RangeStepUsesConstantEvaluation(string step, bool invalid)
    {
        var scope = new Scope();
        scope.ConfigureDiscard();
        Set(scope.Item, "get_SpecialType", SpecialType.System_Int32);
        var bound = scope.For("for item in 1..=limit by " + step, scope);
        Assert.Equal(1, scope.Evaluations);
        if (invalid)
        {
            Assert.IsType<BoundErrorExpression>(bound.Collection);
            Assert.Equal("RAV2604", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        }
        else
        {
            Assert.Equal(ForIterationKind.Range, bound.Iteration.Kind);
            Assert.False(bound.Iteration.RangeUpperExclusive);
            Assert.Empty(scope.Diagnostics.AsEnumerable());
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void EnumeratorPreservesTypedCurrentWhenAdvanceIsInherited(bool asynchronous, bool inherited)
    {
        var scope = new Scope();
        var boolean = CompleteType();
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var boxed = CompleteType();
        Set(boxed, "get_SpecialType", SpecialType.System_Object);
        var advance = CursorMethod(asynchronous ? "MoveNextAsync" : "MoveNext", asynchronous ? Awaitable(boolean) : boolean);
        var getter = CursorMethod("get_Current", scope.Item);
        var fallback = CursorProperty("Current", CursorMethod("get_Current", boxed));
        var dispose = CursorMethod("DisposeAsync", Awaitable(boxed));
        var cursor = CompleteType();
        var contract = CompleteType();
        Members(cursor, fallback, CursorProperty("Current", getter));
        if (inherited)
            Members(contract, advance, fallback, dispose);
        else
            Members(cursor, fallback, CursorProperty("Current", getter), advance, dispose);
        Set(cursor, "get_AllInterfaces", inherited ? ImmutableArray.Create(contract) : ImmutableArray<NamedTypeSymbol>.Empty);
        var actual = scope.ResolveCursor(cursor, asynchronous);
        Assert.Same(advance, actual.Advance);
        Assert.Same(getter, actual.Current);
        Assert.Same(asynchronous ? dispose : null, actual.Dispose);
    }

    [Theory]
    [InlineData("property")]
    [InlineData("getter")]
    [InlineData("advance")]
    [InlineData("generic")]
    [InlineData("static")]
    public void EnumeratorRejectsUncallableMembers(string reason)
    {
        var scope = new Scope();
        var boolean = CompleteType();
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var cursor = CompleteType();
        var advance = CursorMethod("MoveNext", boolean);
        var getter = CursorMethod("get_Current", scope.Item);
        var property = CursorProperty("Current", getter);
        switch (reason)
        {
            case "property": Set(property, "get_DeclaredAccessibility", Accessibility.Private); break;
            case "getter": Set(getter, "get_DeclaredAccessibility", Accessibility.Private); break;
            case "advance": Set(advance, "get_DeclaredAccessibility", Accessibility.Private); break;
            case "generic": Set(advance, "get_IsGenericMethod", true); break;
            case "static": Set(getter, "get_IsStatic", true); break;
        }
        Members(cursor, property, advance);
        Set(cursor, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var actual = scope.ResolveCursor(cursor, false);
        Assert.Null(actual.Advance);
        Assert.Null(actual.Current);
        Assert.Null(actual.Dispose);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    [InlineData(null)]
    public void AsyncEnumeratorBindsDefaultsOnlyForSelectedFactory(bool? optionalFirst)
    {
        var scope = new Scope();
        var cursor = FactoryCursor(scope.Item, true);
        var source = CompleteType();
        var exact = CursorMethod("GetAsyncEnumerator", cursor);
        var optional = CursorMethod("GetAsyncEnumerator", cursor);
        var required = CursorMethod("GetAsyncEnumerator", cursor);
        var start = Make<ParameterSymbol>(SymbolKind.Parameter, "start");
        Set(start, "get_Type", scope.Item);
        Set(start, "get_IsOptional", true);
        Set(start, "get_HasExplicitDefaultValue", true);
        Set(start, "get_ExplicitDefaultValue", 41);
        var token = Make<ParameterSymbol>(SymbolKind.Parameter, "token");
        Set(token, "get_Type", scope.Item);
        Set(token, "get_IsOptional", true);
        Set(token, "get_HasExplicitDefaultValue", false);
        var other = Make<ParameterSymbol>(SymbolKind.Parameter, "other");
        Set(other, "get_IsOptional", false);
        Set(required, "get_Parameters", ImmutableArray.Create(other));
        Set(optional, "get_Parameters", ImmutableArray.Create(start, token));
        Members(source, optionalFirst switch
        {
            true => [required, optional, exact],
            false => [required, exact, optional],
            null => [required, optional]
        });

        var iteration = Assert.IsType<ForIterationInfo>(scope.FindFactory(source, true));
        Assert.Same(scope.Item, iteration.ElementType);
        if (optionalFirst.HasValue)
        {
            Assert.Same(exact, iteration.GetEnumeratorMethod);
            Assert.True(iteration.FactoryArguments.IsDefaultOrEmpty);
            Assert.Equal(0, scope.DefaultsBound);
        }
        else
        {
            Assert.Same(optional, iteration.GetEnumeratorMethod);
            Assert.Collection(iteration.FactoryArguments,
                value => Assert.Equal(41, Assert.IsType<BoundLiteralExpression>(value).Value),
                value => Assert.Same(scope.Item, Assert.IsType<BoundDefaultValueExpression>(value).Type));
            Assert.Equal(1, scope.DefaultsBound);
        }
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void ConstrainedEnumeratorPrefersInstanceThenExtensionThenInterface(bool instance, bool extension)
    {
        var scope = new Scope();
        var cursor = FactoryCursor(scope.Item, false);
        var source = CompleteType();
        var own = CursorMethod("GetEnumerator", cursor);
        Members(source, instance ? [own] : []);
        var contract = CompleteType();
        Set(contract, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
        Set(contract, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(scope.Item));
        var inherited = CursorMethod("GetEnumerator", cursor);
        Members(contract, inherited);
        Set(source, "get_AllInterfaces", ImmutableArray.Create(contract));
        var candidate = CursorMethod("GetEnumerator", cursor);
        Set(candidate, "get_IsStatic", true);
        Set(candidate, "get_IsExtensionMethod", true);
        Set(candidate, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "receiver")));
        if (extension)
            scope.ExtensionFactory = candidate;
        var parameter = Parameter("T", 0);
        Set(parameter, "get_ConstraintTypes", ImmutableArray.Create<TypeSymbol>(parameter, source));

        var iteration = Assert.IsType<ForIterationInfo>(scope.FindFactory(parameter, false));
        Assert.Same(instance ? own : extension ? candidate : inherited, iteration.GetEnumeratorMethod);
        Assert.Same(scope.Item, iteration.ElementType);
        Assert.Same(instance || extension ? null : contract, iteration.EnumerableInterface);
        Assert.Equal(instance ? 0 : 1, scope.ExtensionLookups);
    }

    private static NamedTypeSymbol FactoryCursor(TypeSymbol item, bool asynchronous)
    {
        var cursor = CompleteType();
        var boolean = CompleteType();
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(cursor, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Members(cursor, CursorProperty("Current", CursorMethod("get_Current", item)),
            CursorMethod(asynchronous ? "MoveNextAsync" : "MoveNext", asynchronous ? Awaitable(boolean) : boolean));
        return cursor;
    }

    [Theory]
    [InlineData(false, null)]
    [InlineData(true, null)]
    [InlineData(false, "missing-element")]
    [InlineData(false, "ambiguous-source")]
    [InlineData(false, "ambiguous-acquisition")]
    [InlineData(true, "ambiguous-advance")]
    [InlineData(false, "hidden-property")]
    [InlineData(true, "missing-disposal")]
    [InlineData(true, "duplicate-path")]
    [InlineData(true, "wrong-assembly")]
    public void ConfiguredIterationRequiresUniqueAccessibleMembers(bool asynchronous, string? scenario)
    {
        var scope = new Scope();
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Library");
        var source = IterationDefinition("Sequence", assembly);
        var iterator = IterationDefinition("Cursor", assembly);
        var cursor = CompleteType();
        Set(source, "get_TypeArguments", scenario == "missing-element"
            ? ImmutableArray<TypeSymbol>.Empty : ImmutableArray.Create<TypeSymbol>(scope.Item));
        Set(source, "get_AllInterfaces", scenario == "ambiguous-source"
            ? ImmutableArray.Create(source) : ImmutableArray<NamedTypeSymbol>.Empty);
        Set(iterator, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(scope.Item, Assert.Single(Assert.IsType<TypeSymbol[]>(args![0])));
            return cursor;
        }));
        var acquire = CursorMethod("Open", cursor);
        Members(source, scenario == "ambiguous-acquisition" ? [acquire, CursorMethod("Open", cursor)] : [acquire]);
        var boolean = CompleteType();
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var advance = CursorMethod("Next", asynchronous ? Awaitable(boolean) : boolean);
        var getter = CursorMethod("get_Item", scope.Item);
        var property = CursorProperty("Item", getter);
        Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        if (scenario == "hidden-property")
            Set(property, "get_DeclaredAccessibility", Accessibility.Private);
        var unit = CompleteType();
        Set(unit, "get_SpecialType", SpecialType.System_Unit);
        var dispose = CursorMethod("Close", Awaitable(unit));
        var cleanup = CompleteType();
        Members(cleanup, scenario == "missing-disposal" ? [] : [dispose]);
        Set(cursor, "get_AllInterfaces", ImmutableArray.Create(cleanup));
        Members(cursor, scenario switch
        {
            "ambiguous-advance" => [advance, CursorMethod("Next", advance.ReturnType), property],
            "duplicate-path" => [advance, property, dispose],
            _ => [advance, property]
        });

        var contract = new RuntimeIterationContract(scenario == "wrong-assembly" ? "Other" : "Library",
            "Sequence", "Cursor", "Open", "Next", "Item",
            Async: new("AsyncSequence", "AsyncCursor", "Open", "Next", "Item", "Close"));
        var result = scope.SelectedIteration(source, iterator, contract, asynchronous);
        if (scenario is not (null or "duplicate-path"))
        {
            var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
            Assert.Equal("RAVT001", diagnostic.Id);
            var arguments = diagnostic.GetMessageArgs();
            Assert.Equal(asynchronous ? "AsyncSequence" : "Sequence", arguments[0]);
            Assert.NotEmpty(Assert.IsType<string>(arguments[1]));
            Assert.Same(scope.Error, result.ElementType);
            return;
        }
        Assert.Empty(scope.Diagnostics.AsEnumerable());
        Assert.Same(scope.Item, result.ElementType);
        Assert.Same(acquire, result.GetEnumeratorMethod);
        Assert.Same(advance, asynchronous ? result.MoveNextAsyncMethod : result.MoveNextMethod);
        Assert.Same(getter, result.CurrentGetter);
        Assert.Same(asynchronous ? dispose : null, result.DisposeAsyncMethod);
    }

    [Fact]
    public void SynchronousBuiltinsPrecedeConfiguredIterationAndErrorsDoNotCascade()
    {
        var scope = new Scope();
        var contract = new RuntimeIterationContract("Missing", "Sequence", "Cursor", Async: new("AsyncSequence", "AsyncCursor"));
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "items", TypeKind.Array);
        Set(array, "get_ElementType", scope.Item);
        var end = new BoundIndexExpression(new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 3, scope.Item),
            false, scope.Item);
        var range = new BoundRangeExpression(null, end, scope.Item);
        Assert.Equal(ForIterationKind.Array, scope.Dispatch(new BoundTypeExpression(array), contract, false).Kind);
        Assert.Equal(ForIterationKind.Range, scope.Dispatch(range, contract, false).Kind);
        Assert.Same(scope.Error, scope.Dispatch(new BoundErrorExpression(scope.Error), contract, true).ElementType);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SynchronousContractLeavesAsyncPatternAvailable(bool asynchronous)
    {
        var scope = new Scope();
        var source = CompleteType();
        var method = CursorMethod(asynchronous ? "GetAsyncEnumerator" : "GetEnumerator", FactoryCursor(scope.Item, asynchronous));
        Members(source, method);
        var contract = asynchronous ? new RuntimeIterationContract("Library", "Sequence", "Cursor") : null;
        var result = scope.Dispatch(new BoundTypeExpression(source), contract, asynchronous);
        Assert.Same(method, result.GetEnumeratorMethod);
        Assert.Same(scope.Item, result.ElementType);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void AsyncDelegationProbeDoesNotReportOrFallBackToDotNetWhenConfigured()
    {
        var scope = new Scope();
        var source = CompleteType();
        var factory = CursorMethod("GetAsyncEnumerator", FactoryCursor(scope.Item, true));
        Members(source, factory);
        var contract = new RuntimeIterationContract("Library", "Sequence", "Cursor", Async: new("AsyncSequence", "AsyncCursor"));
        Assert.Null(scope.Probe(source, contract));
        Assert.Empty(scope.Diagnostics.AsEnumerable());
        Assert.Same(scope.Error, scope.Dispatch(new BoundTypeExpression(source), contract, true).ElementType);
        Assert.Equal("RAVT001", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
        Assert.Same(factory, scope.Probe(source, null)?.GetEnumeratorMethod);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingCollectionTypeReportsSelectedProtocol(bool asynchronous)
    {
        var scope = new Scope();
        var contract = new RuntimeIterationContract("Library", "Sequence", "Cursor", Async: new("AsyncSequence", "AsyncCursor"));
        var expression = new BoundNamespaceExpression(Make<NamespaceSymbol>(SymbolKind.Namespace, "Library"));
        Assert.Same(scope.Error, scope.Dispatch(expression, contract, asynchronous).ElementType);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAVT001", diagnostic.Id);
        Assert.Equal(new object?[] { asynchronous ? "AsyncSequence" : "Sequence", "missing collection type" }, diagnostic.GetMessageArgs());
    }

    private static NamedTypeSymbol IterationDefinition(string name, AssemblySymbol assembly)
    {
        var definition = Named(assembly.Name, name);
        Set(definition, "get_TypeKind", TypeKind.Interface);
        Set(definition, "get_Arity", 1);
        Set(definition, "get_ContainingAssembly", assembly);
        Set(definition, "get_DeclaredAccessibility", Accessibility.Public);
        return definition;
    }

    private static MethodSymbol CursorMethod(string name, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        return method;
    }

    private static PropertySymbol CursorProperty(string name, MethodSymbol getter)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        Set(property, "get_DeclaredAccessibility", Accessibility.Public);
        Set(property, "get_IsStatic", false);
        Set(property, "get_GetMethod", getter);
        Set(property, "get_Type", getter.ReturnType);
        return property;
    }

    private static void Members(NamedTypeSymbol type, params Symbol[] members)
        => Set(type, "GetMembers", (Func<object?[]?, object?>)(args =>
            members.Where(member => member.Name == (string)args![0]!).ToImmutableArray()));

    private static NamedTypeSymbol Awaitable(TypeSymbol result)
    {
        var boolean = CompleteType();
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var awaiter = CompleteType();
        Members(awaiter, CursorProperty("IsCompleted", CursorMethod("get_IsCompleted", boolean)), CursorMethod("GetResult", result));
        var input = CompleteType();
        Members(input, CursorMethod("GetAwaiter", awaiter));
        return input;
    }

    private static CompilationUnitSyntax Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot();
    }

    private static VariableDeclaratorSyntax Variable(SyntaxNode root, string name)
        => root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(node => node.Identifier.ValueText == name);

    private sealed class CachedScope(Model model) : Scope
    {
        public override Model SemanticModel => model;
    }

    private class Scope : DeclarationBinder
    {
        public Scope() : base(Make<MethodSymbol>(SymbolKind.Method, "Read"), null)
        {
            Set(ContainingSymbol, "get_IsExtensionMethod", false);
            Set(ContainingSymbol, "get_IsAsync", false);
            Set(ContainingSymbol, "get_ReturnType", Item);
            Set(ContainingSymbol, "get_IsIterator", false);
            Set(Item, "get_IsNullable", false);
            Set(AsyncReturns, "get_RuntimeIterationContract", null);
            Set(AsyncReturns, "get_ErrorTypeSymbol", Error);
            Set(DisposalServices, "get_DisposalContract", null);
            Set(DisposalServices, "GetSpecialType", Error);
            Set(DisposalServices, "GetDisposalType", (Func<object?[]?, object?>)(args =>
            {
                DisposalLookups++;
                if ((string?)args![0] != "System.IDisposable")
                    return null;
                Set(Item, "get_TypeKind", TypeKind.Interface);
                Set(Item, "get_DeclaredAccessibility", Accessibility.Public);
                var dispose = Make<MethodSymbol>(SymbolKind.Method, "Dispose");
                Set(dispose, "get_IsStatic", false);
                Set(dispose, "get_IsGenericMethod", false);
                Set(dispose, "get_DeclaredAccessibility", Accessibility.Public);
                Set(dispose, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
                Set(dispose, "get_ReturnType", MakeUnit());
                Set(Item, "GetMembers", ImmutableArray.Create<Symbol>(dispose));
                return Item;
            }));
            BindingRuntime = Make<ScopeRuntime>(SymbolKind.Assembly, "Compilation");
            Set(BindingRuntime, "IsAccessible", (Func<object?[]?, object?>)(args =>
                ((Symbol)args![0]!).DeclaredAccessibility == Accessibility.Public));
            Set(BindingRuntime, "get_ErrorTypeSymbol", Error);
            Set(BindingRuntime, "get_AllowNullableValueTypes", true);
            Set(BindingRuntime, "GetSpecialType", (Func<object?[]?, object?>)(args =>
            {
                SpecialTypes.Add((SpecialType)args![0]!);
                return Item;
            }));
            Set(BindingRuntime, "ClassifyConversion", new Conversion(isImplicit: true, isIdentity: true));
            Set(BindingRuntime, "NormalizeResolvedTypeForTarget", (Func<object?[]?, object?>)(args =>
                ((TypeSymbol)args![0]!, (NamedTypeSymbol?)args[1])));
        }

        protected override ScopeRuntime BindingRuntime { get; }
        public NamedTypeSymbol Item { get; } = CompleteType();
        public ErrorTypeSymbol Error { get; } = Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public TypeInfo? Available { get; set; }
        public LocalSymbol? Active { get; set; }
        public MethodSymbol? Method { get; init; }
        public LocalSymbol Current => _locals["item"].Item1;
        private LocalSymbol? CurrentOrNull => _locals.TryGetValue("item", out var entry) ? entry.Item1 : null;
        public int Version => _declarationState.Version;

        protected override IEnumerable<Symbol> LookupLocalDeclarationSymbols(string name, bool includeTypeFields)
            => Active is null ? [] : [Active];

        public override IEnumerable<Symbol> LookupSymbols(string name)
        {
            Events.Add("lookup " + name);
            return Method is null ? [] : [Method];
        }

        protected override TypeInfo? GetAvailableInitializerInfo(ExpressionSyntax initializer)
        {
            Events.Add("available");
            return Available;
        }

        protected override IDisposable EnterInitializerQuery() => Diagnostics.CreateNonReportingScope();

        public BoundExpression? Condition { get; set; }
        public int? SubjectDepth { get; private set; }
        public List<LocalSymbol?> BranchLocals { get; } = [];
        public bool CancelPattern { get; set; }
        public SyntaxKind PatternKeyword => _ambientPatternDeclarationBindingKeyword;
        protected override bool EnableIsNotNullNarrowing => true;
        protected override bool HasBranchErrors(BoundExpression expression) => expression is BoundErrorExpression;
        public int YieldContexts { get; private set; }
        public void Mismatch(TypeSymbol source, TypeSymbol target, bool assignment)
        {
            Set(BindingRuntime, "ClassifyConversion", new Conversion(isNumeric: true));
            if (assignment)
                ReportCannotAssignFromTypeToType(source, target, Location.None);
            else
                ReportCannotConvertFromTypeToType(source, target, Location.None);
        }

        public void ExpressionMismatch(BoundExpression expression, bool assignment)
        {
            if (assignment)
                ReportCannotAssignExpressionToType(expression, Item, Location.None);
            else
                ReportCannotConvertExpressionToType(expression, Item, Location.None);
        }

        public int SyncIterations { get; private set; }
        public int AsyncProbes { get; private set; }
        public bool AsyncAvailable { get; init; }
        protected override AttributeValidationServices AttributeServices { get; } = Make<AttributeValidationServices>(SymbolKind.Assembly, "Attributes");

        public void ConfigureIterator(bool asyncOwner)
        {
            var sequence = Named("Core", asyncOwner ? "IAsyncEnumerable`1" : "IEnumerable`1");
            if (asyncOwner)
            {
                var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
                Set(ns, "get_IsGlobalNamespace", true);
                foreach (var name in new[] { "System", "Collections", "Generic" })
                {
                    var child = Make<NamespaceSymbol>(SymbolKind.Namespace, name);
                    Set(child, "get_ContainingNamespace", ns);
                    ns = child;
                }
                Set(sequence, "get_ContainingNamespace", ns);
            }
            else
                Set(sequence, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);

            Set(sequence, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Item));
            Set(ContainingSymbol, "get_IsIterator", true);
            Set(ContainingSymbol, "get_IsAsync", asyncOwner);
            Set(ContainingSymbol, "get_ReturnType", sequence);
            Set(ContainingSymbol, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Condition = new BoundTypeExpression(Item);
        }

        public BoundYieldExpression YieldValue(YieldExpressionSyntax syntax)
            => Assert.IsType<BoundYieldExpression>(BindYieldExpression(syntax));

        public (MethodSymbol? Advance, MethodSymbol? Current, MethodSymbol? Dispose) ResolveCursor(TypeSymbol cursor, bool asynchronous)
        {
            return ResolveEnumeratorMembers(cursor, asynchronous);
        }

        public ForIterationInfo SelectedIteration(NamedTypeSymbol source,
            NamedTypeSymbol iterator, RuntimeIterationContract contract, bool asynchronous)
        {
            Set(AsyncReturns, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
            {
                var name = (string)args![0]!;
                if (name == (asynchronous ? "AsyncSequence" : "Sequence"))
                    return source;
                Assert.Equal(asynchronous ? "AsyncCursor" : "Cursor", name);
                return iterator;
            }));
            return Dispatch(new BoundTypeExpression(source), contract, asynchronous);
        }

        public ForIterationInfo Dispatch(BoundExpression expression, RuntimeIterationContract? contract, bool asynchronous)
        {
            Set(AsyncReturns, "get_RuntimeIterationContract", contract);
            var syntax = Variable(Parse("let item = source"), "item").Initializer!.Value;
            return base.ClassifyIteration(expression, syntax, asynchronous);
        }

        public ForIterationInfo? Probe(TypeSymbol source, RuntimeIterationContract? contract)
        {
            Set(AsyncReturns, "get_RuntimeIterationContract", contract);
            Set(AsyncReturns, "GetTypeByMetadataName", null);
            return base.FindAsyncIteration(source);
        }

        public ForIterationInfo? FindFactory(TypeSymbol type, bool asynchronous) => FindDotNetEnumerator(type, asynchronous);

        public int DefaultsBound { get; private set; }

        protected override BoundExpression CreateOptionalArgument(ParameterSymbol parameter)
        {
            DefaultsBound++;
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, parameter.ExplicitDefaultValue, parameter.Type);
        }

        public MethodSymbol? ExtensionFactory { get; set; }

        public int ExtensionLookups { get; private set; }

        public override IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        {
            Assert.Equal("GetEnumerator", name);
            ExtensionLookups++;
            return ExtensionFactory is { } factory ? [factory] : [];
        }

        public int CollectionBinds { get; private set; }

        public BoundForStatement For(string header, Scope loop)
        {
            var syntax = Parse(header + " { Observe() }").DescendantNodes().OfType<ForStatementSyntax>().Single();
            return BindForLoop(syntax, loop);
        }

        protected override bool IsAwaitExpressionAllowed() => false;

        public int IndexLookups { get; private set; }

        protected override TypeSymbol GetIndexType()
        {
            IndexLookups++;
            return Item;
        }

        protected override TypeSymbol GetRangeType() => Item;

        protected override bool TryInferBestCommonType(TypeSymbol left, TypeSymbol right, out TypeSymbol bestCommonType)
        {
            bestCommonType = Item;
            return true;
        }

        protected override ForIterationInfo ClassifyIteration(BoundExpression collection, ExpressionSyntax syntax, bool asynchronous)
        {
            if (asynchronous)
                return new ForIterationInfo(ForIterationKind.Async, Item);
            SyncIterations++;
            return ForIterationInfo.ForNonGeneric(Item);
        }

        protected override ForIterationInfo? FindAsyncIteration(TypeSymbol source)
        {
            AsyncProbes++;
            return AsyncAvailable ? new ForIterationInfo(ForIterationKind.Async, Item) : null;
        }

        public TypeSymbol? ReturnContext { get; private set; }
        public BoundExpression ReturnValue(ReturnExpressionSyntax syntax) => BindReturnExpression(syntax);
        public BoundExpression CheckStorage(BoundExpression expression, SyntaxNode syntax)
            => ValidateByRefReturnExpression((MethodSymbol)ContainingSymbol, expression, syntax);
        protected override void ReportInvalidConversion(BoundExpression expression, TypeSymbol type, Location location)
            => Events.Add("invalid return");
        protected override bool ReportStructUnionReturnMayBeDefault(TypeSymbol returnType, BoundExpression expression, SyntaxNode? syntaxNode)
            => false;
        public List<SpecialType> SpecialTypes { get; } = [];
        public int BooleanChecks { get; private set; }
        public bool LockAvailable { get; init; }
        public bool CancelFilter { get; set; }
        public LocalSymbol? FilterLocal { get; private set; }
        public int ThrowConversions { get; private set; }
        public BoundExpression ThrowValue(ThrowExpressionSyntax syntax) => BindThrowExpression(syntax);
        protected override bool HasLockMethods => LockAvailable;
        protected override TypeSymbol GetTargetType(SyntaxNode node) => Item;

        protected override BoundExpression BindBooleanCondition(BoundExpression condition, SyntaxNode syntax)
        {
            BooleanChecks++;
            return condition;
        }

        protected override BoundExpression BindExpressionWithTargetType(ExpressionSyntax syntax, TypeSymbol? targetType,
            bool allowReturn = true, bool allowReturnInBlockExpressionsOnly = false)
        {
            if (syntax.Parent is MatchArmSyntax)
            {
                MatchTarget = targetType;
                ValueLocal = CurrentOrNull;
                if (CancelMatch == "value")
                    throw new OperationCanceledException();
                return Value ?? Literal();
            }
            if (syntax.Parent is ExpressionStatementSyntax)
                return BindStatementOperand(targetType);
            if (targetType is null && allowReturn)
                return BindExpression(syntax);
            if (!allowReturn)
            {
                ReturnContext = targetType;
                return BindExpression(syntax);
            }
            Assert.Same(Item, targetType);
            if (syntax.Parent is YieldStatementSyntax or YieldExpressionSyntax)
            {
                YieldContexts++;
                return BindExpression(syntax);
            }
            FilterLocal = Current;
            if (CancelFilter)
                throw new OperationCanceledException();
            return BindExpression(syntax);
        }

        protected override BoundExpression ApplyConversion(BoundExpression expression, TypeSymbol targetType,
            Conversion conversion, SyntaxNode? syntax = null)
        {
            Assert.True(conversion.IsIdentity);
            Assert.Same(Item, targetType);
            ThrowConversions++;
            return expression;
        }

        public override BoundPattern BindPattern(PatternSyntax syntax, TypeSymbol? inputType = null)
        {
            Assert.Equal(syntax.Parent switch
            {
                CatchClauseSyntax => SyntaxKind.None,
                MatchArmSyntax arm => arm.BindingKeyword.Kind,
                _ => SyntaxKind.LetKeyword
            }, PatternKeyword);
            if (MatchPatterns.TryDequeue(out var pattern))
            {
                Assert.Same(Condition!.Type, inputType);
                return pattern;
            }
            Assert.Same(Item, inputType);
            var capture = GetOrCreatePatternLocal(syntax, "item", false, Item);
            if (CancelPattern)
                throw new OperationCanceledException();
            return new BoundDeclarationPattern(Item, new BoundSingleVariableDesignator(capture));
        }

        public override BoundExpression BindExpression(ExpressionSyntax expression)
        {
            if (expression.Parent is IfPatternStatementSyntax or WhilePatternStatementSyntax)
                SubjectDepth = Depth;
            if (expression.Parent is WhenClauseSyntax)
            {
                GuardLocal = CurrentOrNull;
                if (MatchGuard is not null)
                    return MatchGuard;
                if (CancelMatch == "guard")
                    throw new OperationCanceledException();
            }
            if (expression.Parent is ForStatementSyntax statement)
            {
                if (expression == statement.Expression)
                    CollectionBinds++;
                else if (expression is ParenthesizedExpressionSyntax grouped &&
                    ConstantValueEvaluator.TryEvaluate(grouped.Expression, out var value))
                    return new BoundParenthesizedExpression(new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, Item));
            }
            if (Condition is not null)
                return Condition;
            Assert.True(Diagnostics.IsReportingDisabled);
            Events.Add("bind");
            return new BoundTypeExpression(Item);
        }

        protected override TypeSymbol ValidateLocalType(TypeSymbol type, Location location)
        {
            Events.Add("validate");
            return type;
        }


        public List<string> Events { get; } = [];
        public int TrackedParents => _statementDeclarationProgress.Count;
        public void Seed(SyntaxNode node) => EnsurePrecedingStatementDeclarations(node);
        public static bool CanUpgrade(TypeSymbol current, TypeSymbol replacement)
            => ShouldUpgradeLocalDeclarationType(current, replacement);

        public void Record(VariableDeclaratorSyntax syntax, TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, syntax.Identifier.ValueText);
            Set(local, "get_Type", type);
            Set(local, "get_DeclaringSyntaxReferences", ImmutableArray.Create(new SyntaxReference(syntax.SyntaxTree!, syntax.Identifier.Span)));
            _declarationState.AddDeclaredLocal(local, syntax);
        }

        public BoundStatement BindGroup(SyntaxNode root)
        {
            var declaration = root.DescendantNodes().OfType<VariableDeclarationSyntax>().Single();
            return declaration.Parent is UseDeclarationStatementSyntax
                ? BindUseDeclarationCore(declaration)
                : BindLocalDeclarationStatement((LocalDeclarationStatementSyntax)declaration.Parent!);
        }

        public void SeedVariable(VariableDeclaratorSyntax node) => base.DeclareVariable(node, precedingReady: true);

        public IEnumerable<LocalSymbol> Disposals => _localsToDispose.Select(entry => entry.Item1);

        public BoundVariableDeclarator BindLocal(VariableDeclaratorSyntax node, bool declarationOnly = false)
            => BindLocalDeclaration(node, declarationOnly);

        public BoundExpression? Value { get; set; }
        public bool Assignable { get; init; } = true;
        public int DisposalLookups { get; private set; }

        protected override UseDisposalServices DisposalServices { get; } = Make<UseDisposalServices>(SymbolKind.Assembly, "Disposal");
        protected override AsyncReturnTypeServices AsyncReturns { get; } = Make<AsyncReturnTypeServices>(SymbolKind.Assembly, "Async");

        private static TypeSymbol MakeUnit()
        {
            var unit = CompleteType();
            Set(unit, "get_SpecialType", SpecialType.System_Unit);
            return unit;
        }

        public void ConfigureCleanup(bool asyncOwner, bool retained)
        {
            Set(ContainingSymbol, "get_IsAsync", asyncOwner);
            Set(DisposalServices, "get_DisposalContract", new RuntimeDisposalContract("Core", "System.IDisposable", false, retained));
        }

        public void Restore(BoundStatement statement, int depth = 0)
        {
            _locals.Clear();
            _scopeDepth = depth;
            RegisterCachedLocals(statement);
        }

        public int Evaluations { get; private set; }
        public int Assignments { get; private set; }
        public TypeSymbol? LastTarget { get; private set; }

        protected override TypeSymbol BindLocalAnnotation(TypeSyntax syntax, Location location)
        {
            Set(Item, "get_SpecialType", SpecialType.System_Int32);
            return Item;
        }

        protected override BoundExpression BindLocalValue(ExpressionSyntax syntax, TypeSymbol? target)
        {
            LastTarget = target;
            Events.Add("value");
            if (Method is { } method && syntax is FunctionExpressionSyntax)
                return new BoundFunctionExpression([], Item, new BoundTypeExpression(Item), method, Item, [], []);
            return Value ?? new BoundTypeExpression(Item);
        }

        protected override BoundExpression BindLocalMethodGroup(BoundMethodGroupExpression group, NamedTypeSymbol? target, ExpressionSyntax syntax)
            => target is null ? new BoundErrorExpression(Error) : new BoundTypeExpression(target);

        protected override bool TryConvertValue(BoundExpression value, TypeSymbol type, ExpressionSyntax syntax, out BoundExpression result)
        {
            Assignments++;
            result = value;
            return Assignable;
        }

        protected override void ReportInvalidInitializer(BoundExpression value, TypeSymbol type, Location location)
            => Events.Add("invalid");

        protected override bool TryEvaluateInitializer(BoundExpression value, ExpressionSyntax syntax, out object? constant)
        {
            Evaluations++;
            return ConstantValueEvaluator.TryEvaluate(syntax, out constant);
        }

        public int Depth => _scopeDepth;
        public int ExpressionDepth => _expressionContextDepth;
        public int VisibleLocals => _locals.Count;
        public int VisibleFunctions => _functions.Values.Sum(group => group.Count);
        public int FunctionsAtExpression { get; private set; }
        public bool CancelOnExpression { get; set; }
        public int PreservedValues { get; private set; }
        public int ReachabilityChecks { get; private set; }

        public void AddOuterFunction(string name) => AddFunctionToScope(NewMethod(name));

        private static MethodSymbol NewMethod(string name)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            return method;
        }

        protected override MethodSymbol ResolveLocalFunction(FunctionStatementSyntax function)
            => NewMethod(function.Identifier.ValueText);

        public SourceNamedTypeSymbol? CurrentType => _localTypes.TryGetValue("Local", out var entry) ? entry.Item1 : null;
        public SourceNamedTypeSymbol? TypeAtExpression { get; private set; }

        public SourceNamedTypeSymbol AddOuterType(string name)
        {
            var symbol = new SourceNamedTypeSymbol(name, null, TypeKind.Class, ContainingSymbol, null, null, [], []);
            _localTypes.Add(name, (symbol, _scopeDepth));
            return symbol;
        }

        protected override SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement)
            => new(statement.Declaration.Identifier.ValueText, null, TypeKind.Class, ContainingSymbol, null, null, [],
                [statement.Declaration.GetReference()]);

        protected override TypeSymbol GetAbruptExpressionType(ExpressionSyntax expression) => Item;
        protected override void ReportUnreachableStatements(SyntaxNode block) => ReachabilityChecks++;
        protected override TypeSymbol GetScopedTargetType(SyntaxNode node) => Item;

        protected override BoundStatement BindMacroStatement(FreestandingMacroExpressionSyntax syntax)
            => throw new InvalidOperationException();

        public bool UnreachableEnd { get; init; }
        public int FlowChecks { get; private set; }
        public SyntaxKind AssignmentKeyword { get; private set; }

        protected override bool HasUnreachableEndPoint(BlockStatementSyntax block)
        {
            FlowChecks++;
            return UnreachableEnd;
        }

        protected override BoundExpression BindPatternAssignment(PatternSyntax patternSyntax, BoundExpression right,
            SyntaxNode node, SyntaxKind declarationBindingKeywordKind = SyntaxKind.None)
        {
            AssignmentKeyword = declarationBindingKeywordKind;
            return right;
        }

        protected override DeclarationBinder GetBranchBinder(SyntaxNode syntax) => this;

        public BoundExpression Discard(ExpressionSyntax syntax) => BindDiscardedBranchExpression(syntax);

        public void ConfigureDiscard()
        {
            Condition = Literal();
            var unit = MakeUnit();
            Set(BindingRuntime, "GetSpecialType", (Func<object?[]?, object?>)(args =>
                (SpecialType)args![0]! == SpecialType.System_Unit ? unit : Item));
        }

        private BoundExpression Literal() => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, Item);

        public List<TypeSymbol?> StatementTargets { get; } = [];

        private BoundExpression BindStatementOperand(TypeSymbol? target)
        {
            SawUnsafeOperand = IsInUnsafeContext;
            StatementTargets.Add(target);
            if (CancelOnExpression)
                throw new OperationCanceledException();
            if (Condition is not null)
                BranchLocals.Add(CurrentOrNull);
            FunctionsAtExpression = VisibleFunctions;
            TypeAtExpression = CurrentType;
            if (target is not null && ExpressionDepth > 0)
            {
                Assert.Same(Item, target);
                Assert.Equal(1, ExpressionDepth);
                PreservedValues++;
            }
            return Value ?? Literal();
        }

        public BoundStatement Loop(StatementSyntax syntax) => BindLoopBody(syntax);
        public BoundExpression Stop(BreakExpressionSyntax syntax) => BindBreakExpression(syntax);
        public BoundExpression Next(ContinueExpressionSyntax syntax) => BindContinueExpression(syntax);

        public bool InUnsafeContext => IsInUnsafeContext;
        public bool SawUnsafeOperand { get; private set; }
        public bool ExecutionGateHeld => Monitor.IsEntered(_executionGate);

        protected override BoundStatement BindForStatement(ForStatementSyntax statement) => BindForLoop(statement, this);

        public string? CancelMatch { get; init; }
        public LocalSymbol? GuardLocal { get; private set; }
        public LocalSymbol? ValueLocal { get; private set; }
        public TypeSymbol? MatchTarget { get; private set; }
        public int MatchValidations { get; private set; }

        public BoundExpression MatchValue(ExpressionSyntax syntax) => syntax switch
        {
            MatchExpressionSyntax prefix => BindMatchExpression(prefix, prefix.Expression, prefix.Arms, false),
            PostfixMatchExpressionSyntax postfix => BindMatchExpression(postfix, postfix.Expression, postfix.Arms, false),
            _ => throw new InvalidOperationException()
        };

        protected override BoundExpression BindLambdaToDelegateIfNeeded(BoundExpression expression, TypeSymbol targetType) => expression;

        public void ConfigurePatternConversion(Conversion conversion) => Set(BindingRuntime, "ClassifyConversion", conversion);

        public Queue<BoundPattern> MatchPatterns { get; set; } = new();
        public BoundExpression? MatchGuard { get; set; }
        public int? CatchAllIndex { get; private set; }

        protected override TypeSymbol? GetSequenceInputElementType(TypeSymbol input) => Item;

        protected override TypeSymbol GetSequencePatternElementType(TypeSymbol valueType, TypeSymbol elementType,
            ImmutableArray<int> elementWidths, ImmutableArray<BoundPositionalPattern.SequenceElementKind> elementKinds,
            int restIndex, int elementIndex) => elementType;

        protected override void EnsureMatchExhaustive(SyntaxNode syntax, SyntaxList<MatchArmSyntax> armSyntaxes,
            BoundExpression scrutinee, ImmutableArray<BoundMatchArm> arms, TypeSymbol scrutineeType, int catchAllIndex)
        {
            CatchAllIndex = catchAllIndex;
            Assert.Equal(0, Depth);
            Assert.Equal(armSyntaxes.Count, arms.Length);
            Assert.Same(Condition, scrutinee);
            MatchValidations++;
        }

        protected override BoundExpression BindAssignment(ExpressionSyntax leftSyntax, ExpressionSyntax rightSyntax,
            SyntaxNode node, SyntaxKind operatorTokenKind, BoundExpression? boundRight = null)
        {
            Assert.True(ExecutionGateHeld);
            Assert.Equal(SyntaxKind.EqualsToken, operatorTokenKind);
            Assert.Null(boundRight);
            return Value ?? Literal();
        }

        protected override void DeclareVariable(VariableDeclaratorSyntax declarator, bool precedingReady)
        {
            Assert.True(Monitor.IsEntered(_executionGate));
            Events.Add((precedingReady ? "seed " : "standalone ") + declarator.Identifier.ValueText);
        }

        protected override void BindInferredLocals(LocalDeclarationStatementSyntax statement)
            => Events.Add("infer " + statement.Declaration.Declarators[0].Identifier.ValueText);

        protected override void DeclarePattern(PatternDeclarationAssignmentStatementSyntax statement) => Events.Add("pattern");
        protected override void DeclareLocalType(TypeDeclarationStatementSyntax statement) => Events.Add("type");

        public override BoundFunctionStatement BindFunction(FunctionStatementSyntax function)
        {
            var name = function.Identifier.ValueText;
            Events.Add("function " + name);
            return new BoundFunctionStatement(Make<MethodSymbol>(SymbolKind.Method, name));
        }
    }
}
