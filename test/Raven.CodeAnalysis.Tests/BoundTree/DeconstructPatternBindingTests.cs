using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class DeconstructPatternBindingTests
{
    [Fact]
    public void IsExpressionCachesNestedPatternsOnceInEvaluationOrder()
    {
        var services = new DispatchServices();
        Set(services.Input, "get_SpecialType", SpecialType.System_Int32);
        var syntax = SyntaxTree.ParseText("let result = value is > 1 and < 5").GetRoot()
            .DescendantNodes().OfType<IsPatternExpressionSyntax>().Single();
        var result = PatternBinding.BindIs(services, services.Diagnostics, syntax);
        Assert.True(services.Diagnostics.IsEmpty);
        Assert.Same(services.BooleanType, result.Type);
        Assert.Same(services.Input, result.Expression.Type);
        var both = Assert.IsType<BoundAndPattern>(result.Pattern);
        var binary = Assert.IsType<BinaryPatternSyntax>(syntax.Pattern);
        Assert.Collection(services.Patterns,
            entry => Assert.Equal((binary.Left, both.Left), entry),
            entry => Assert.Equal((binary.Right, both.Right), entry),
            entry => Assert.Equal((syntax.Pattern, result.Pattern), entry));
        Assert.Equal(["value", "1", "5"], services.Operands.Select(node => node.ToString().Trim()));
    }

    [Theory]
    [InlineData("[let item]", false)]
    [InlineData("[1: let item]", true)]
    public void CollectionDispatchBindsCapturesWithElementType(string source, bool dictionary)
    {
        var services = new DispatchServices();
        var syntax = SyntaxFactory.ParsePattern(source);
        var result = PatternBinding.Bind(services, services.Diagnostics, syntax, null);
        Assert.True(services.Diagnostics.IsEmpty);
        var child = dictionary
            ? Assert.Single(Assert.IsType<BoundDictionaryPattern>(result).Entries).Pattern
            : Assert.Single(Assert.IsType<BoundPositionalPattern>(result).Elements);
        Assert.Same(services.Narrowed, Assert.IsType<BoundDeclarationPattern>(child).DeclaredType);
        Assert.Equal(("item", false, (TypeSymbol)services.Narrowed), Assert.Single(services.Captures));
        Assert.Equal(2, services.Patterns.Count);
        Assert.Same(child, services.Patterns[0].Pattern);
        Assert.Equal((syntax, result), services.Patterns[1]);
        Assert.Same(services.ObjectType, services.Whole);
    }

    [Theory]
    [InlineData("let item", typeof(BoundDeclarationPattern))]
    [InlineData("Narrowed item", typeof(BoundDeclarationPattern))]
    [InlineData("Narrowed", typeof(BoundDeclarationPattern))]
    [InlineData("{ }", typeof(BoundPropertyPattern))]
    [InlineData("_", typeof(BoundDiscardPattern))]
    public void DispatchCachesTheReturnedPattern(string source, Type expected)
    {
        var services = new DispatchServices();
        var syntax = SyntaxFactory.ParsePattern(source);
        var result = PatternBinding.Bind(services, services.Diagnostics, syntax, services.Input);
        Assert.True(services.Diagnostics.IsEmpty);
        Assert.IsType(expected, result);
        Assert.Equal((syntax, result), Assert.Single(services.Patterns));
    }

    [Fact]
    public void MatchCompatibilityChecksTheReverseConversionOnlyWhenNecessary()
    {
        var services = new DispatchServices();
        Assert.True(PatternBinding.CanMatch(services, services.Input, services.Narrowed));
        Assert.Single(services.Conversions);
        services.Compatible = false;
        services.Conversions.Clear();
        Assert.False(PatternBinding.CanMatch(services, services.Input, services.Narrowed));
        Assert.Equal([(services.Input, (TypeSymbol)services.Narrowed), (services.Narrowed, services.Input)], services.Conversions);
    }

    [Theory]
    [InlineData("item", SyntaxKind.None, false, false)]
    [InlineData("item", SyntaxKind.ValKeyword, true, false)]
    [InlineData("let item", SyntaxKind.VarKeyword, true, false)]
    [InlineData("var item", SyntaxKind.LetKeyword, true, true)]
    public void AssignmentDistinguishesCapturesFromWrites(string source, SyntaxKind keyword, bool declaring, bool mutable)
    {
        var services = new DispatchServices();
        var syntax = SyntaxFactory.ParsePattern(source);
        var bound = PatternAssignmentBinding.Bind(services, services.Diagnostics, syntax, services.Input, syntax, keyword);
        Assert.True(services.Diagnostics.IsEmpty);
        Assert.Equal((syntax, bound), Assert.Single(services.Patterns));
        if (declaring)
        {
            Assert.Equal(("item", mutable, services.Input), Assert.Single(services.Captures));
            Assert.Empty(services.LocalLookups);
        }
        else
        {
            Assert.Empty(services.Captures);
            Assert.Equal("item", Assert.Single(services.LocalLookups));
            Assert.IsType<BoundDeclarationPattern>(bound);
        }
    }

    [Theory]
    [InlineData(SyntaxKind.None)]
    [InlineData(SyntaxKind.VarKeyword)]
    public void TypedAssignmentMismatchRecoversOnlyDeclaredNames(SyntaxKind keyword)
    {
        var services = new DispatchServices { Compatible = false };
        var syntax = Typed(Single("item"));
        var result = PatternAssignmentBinding.BindDesignation(services, services.Diagnostics, syntax, services.Input, keyword);
        Assert.Equal((services.Input, (TypeSymbol)services.Narrowed), Assert.Single(services.Mismatches));
        Assert.Empty(services.LocalLookups);
        if (keyword == SyntaxKind.None)
        {
            Assert.Empty(services.Captures);
            Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundDiscardPattern>(result).Reason);
            Assert.False(services.Diagnostics.IsEmpty);
        }
        else
        {
            Assert.True(services.Diagnostics.IsEmpty);
            Assert.Equal(("item", true, services.ErrorType), Assert.Single(services.Captures));
            Assert.Same(services.ErrorType, Assert.IsType<BoundDeclarationPattern>(result).DeclaredType);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyIrrefutableNominalDeclarationsRegisterLocals(bool refutable)
    {
        var services = new DispatchServices { Refutable = refutable };
        var syntax = ParseNominal();
        var result = PatternAssignmentBinding.Bind(services, services.Diagnostics, syntax, services.Input, syntax, SyntaxKind.LetKeyword);
        Assert.Equal(!refutable, services.Diagnostics.IsEmpty);
        if (refutable)
        {
            Assert.Null(services.Registered);
            Assert.Equal(BoundExpressionReason.UnsupportedOperation, result.Reason);
        }
        else
        {
            Assert.Same(result, services.Registered);
        }
    }

    [Theory]
    [InlineData(true, true, true, "None")]
    [InlineData(false, true, true, "NotFound")]
    [InlineData(true, false, false, "UnsupportedOperation")]
    [InlineData(true, true, false, "TypeMismatch")]
    public void ExistingDesignationCachesOnlySuccessfulWrites(bool found, bool mutable, bool compatible, string reason)
    {
        var services = new DispatchServices { Found = found, Mutable = mutable, Compatible = compatible };
        var syntax = Single("item");
        var bound = PatternAssignmentBinding.BindDesignation(services, services.Diagnostics, syntax, services.Input, SyntaxKind.None);
        Assert.Equal(Enum.Parse<BoundExpressionReason>(reason), bound.Reason);
        Assert.Equal("item", Assert.Single(services.LocalLookups));
        Assert.Empty(services.Captures);
        Assert.Equal(found && mutable, services.Diagnostics.IsEmpty);
        Assert.Equal(found && mutable && !compatible ? 1 : 0, services.Mismatches.Count);
        if (bound.Reason == BoundExpressionReason.None)
            Assert.Same(Assert.IsType<BoundDeclarationPattern>(bound).Designator, services.Cached[syntax]);
        else
            Assert.Empty(services.Cached);
    }

    [Theory]
    [InlineData(SyntaxKind.None)]
    [InlineData(SyntaxKind.LetKeyword)]
    public void AssignmentScopesStoresAndRestoresOuterContext(SyntaxKind keyword)
    {
        var services = new DispatchServices();
        var outer = services.CurrentAssignment = new DeconstructionAssignmentContext(services);
        var syntax = SyntaxFactory.ParsePattern("   item");
        var right = new BoundTypeExpression(services.Input);
        var result = PatternAssignmentBinding.BindAssignment(services, services.Diagnostics, syntax, right, syntax, keyword);
        Assert.Same(outer, services.CurrentAssignment);
        Assert.True(services.Diagnostics.IsEmpty);
        Assert.Same(services.UnitTypeSymbol, result.Type);
        Assert.Empty(services.LocalLookups);
        if (keyword == SyntaxKind.None)
        {
            Assert.NotNull(services.StoreContext);
            Assert.NotSame(outer, services.StoreContext);
            Assert.Equal(syntax.Span, Assert.Single(services.Targets).Span);
            Assert.Empty(services.Captures);
        }
        else
        {
            Assert.Empty(services.Targets);
            Assert.Null(services.ContextAtCache);
            Assert.Single(services.Captures);
            Assert.Same(right, Assert.IsType<BoundPatternAssignmentExpression>(result).Right);
        }
    }

    [Fact]
    public void FailedStoreRestoresOuterContextDuringUnwind()
    {
        var services = new DispatchServices { CancelStore = true };
        var outer = services.CurrentAssignment = new DeconstructionAssignmentContext(services);
        var syntax = SyntaxFactory.ParsePattern("item");
        Assert.Throws<OperationCanceledException>(() => PatternAssignmentBinding.BindAssignment(
            services, services.Diagnostics, syntax, new BoundTypeExpression(services.Input), syntax, SyntaxKind.None));
        Assert.Same(outer, services.CurrentAssignment);
        Assert.Empty(services.Patterns);
    }

    [Theory]
    [InlineData(2, false, true)]
    [InlineData(3, false, false)]
    [InlineData(null, false, false)]
    [InlineData(3, true, true)]
    [InlineData(2, true, true)]
    [InlineData(1, true, false)]
    [InlineData(null, true, false)]
    public void SequenceCoverageUsesGuaranteedLengthAndRemainingSlice(int? length, bool rest, bool covered)
    {
        var services = new DispatchServices();
        var input = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        Set(input, "get_FixedLength", length);
        var item = new BoundDiscardPattern(services.Narrowed);
        var pattern = new BoundPositionalPattern(input, rest ? [item, item] : [item],
            restIndex: rest ? 1 : -1, elementWidths: rest ? [2, -1] : [2],
            elementKinds: rest ? [BoundPositionalPattern.SequenceElementKind.FixedSegment, BoundPositionalPattern.SequenceElementKind.RestSegment]
                : [BoundPositionalPattern.SequenceElementKind.FixedSegment], isSequence: true);
        var failure = ParameterPatternCoverage.FindFailure(services, input, pattern);
        Assert.Equal(covered, failure is null);
        if (!covered)
        {
            Assert.Same(pattern, failure!.Value.Pattern);
            Assert.Empty(services.SliceLengths);
        }
        else
        {
            Assert.Equal<int?>(rest ? [2, length - 2] : [2], services.SliceLengths);
        }
    }

    [Fact]
    public void RestOnlyParameterAcceptsEveryArrayLength()
    {
        var services = new DispatchServices();
        var input = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        Set(input, "get_FixedLength", null);
        var pattern = new BoundPositionalPattern(input, [new BoundDiscardPattern(input)],
            restIndex: 0, elementWidths: [-1], elementKinds: [BoundPositionalPattern.SequenceElementKind.RestSegment],
            isSequence: true);
        var syntax = SyntaxFactory.ParsePattern("[..items]");
        ParameterPatternCoverage.Validate(services, services.Diagnostics, syntax, input, pattern);
        Assert.True(services.Diagnostics.IsEmpty);
        Assert.Null(Assert.Single(services.SliceLengths));
    }

    [Fact]
    public void IncompleteDeconstructSignatureFailsBeforeIndexingOutputs()
    {
        var services = new DispatchServices();
        var pattern = new BoundDeconstructPattern(services.Input, services.Input, null, services.Method(true, 0),
            [new BoundDiscardPattern(services.Input)]);
        var failure = ParameterPatternCoverage.FindFailure(services, services.Input, pattern);
        Assert.NotNull(failure);
        Assert.Same(pattern, failure.Value.Pattern);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NominalCoverageReportsTheFirstFailingOutputAndSkipsTheReceiver(bool extension)
    {
        var services = new DispatchServices();
        var method = services.Method(extension, 3);
        var firstFailure = new BoundConstantPattern(new BoundTypeExpression(services.Input));
        var pattern = new BoundDeconstructPattern(services.Input, services.Input, null, method,
            [new BoundDiscardPattern(services.Input), firstFailure, new BoundConstantPattern(new BoundTypeExpression(services.Input))]);
        var failure = ParameterPatternCoverage.FindFailure(services, services.Input, pattern);
        Assert.NotNull(failure);
        Assert.Same(firstFailure, failure.Value.Pattern);
        Assert.Equal("B", failure.Value.InputType.Name);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ParameterCoverageLocatesNestedFailureUnlessBindingAlreadyFailed(bool existingError)
    {
        var services = new DispatchServices();
        services.Types = [services.Input, services.Narrowed];
        Set(services.Narrowed, "get_SpecialType", SpecialType.System_Int32);
        var syntax = Parse("_, 1");
        var child = syntax.Elements[1].Pattern;
        var constant = new BoundConstantPattern(new BoundTypeExpression(services.Narrowed));
        var pattern = new BoundPositionalPattern(services.Input, [new BoundDiscardPattern(services.Input), constant]);
        services.CachePattern(child, constant);
        if (existingError)
            services.Diagnostics.ReportThisValueIsNotMutable(child.GetLocation());
        ParameterPatternCoverage.Validate(services, services.Diagnostics, syntax, services.Input, pattern);
        var diagnostic = Assert.Single(services.Diagnostics.AsEnumerable());
        Assert.Equal(!existingError, diagnostic.Id == "RAV1618");
        Assert.Equal(child.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyNonNullableInputsGuaranteeAnEmptyDictionaryPattern(bool nullable)
    {
        var services = new DispatchServices { NullableInput = nullable };
        var pattern = new BoundDictionaryPattern(services.Input, services.Input, services.Input, services.Narrowed, null, []);
        Assert.Equal(nullable, ParameterPatternCoverage.FindFailure(services, services.Input, pattern) is not null);
    }

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, false, true)]
    [InlineData(false, true, false)]
    [InlineData(false, false, true)]
    public void LogicalCoverageReportsTheWholePattern(bool either, bool constant, bool covered)
    {
        var services = new DispatchServices { Compatible = false };
        var capture = new BoundDeclarationPattern(services.Input, new BoundDiscardDesignator(services.Input));
        BoundPattern other = constant ? new BoundConstantPattern(new BoundTypeExpression(services.Input)) : new BoundDiscardPattern(services.Input);
        BoundPattern pattern = either ? new BoundOrPattern(other, capture) : new BoundAndPattern(other, capture);
        var failure = ParameterPatternCoverage.FindFailure(services, services.Input, pattern);
        Assert.Equal(covered, failure is null);
        if (!covered)
            Assert.Same(pattern, failure!.Value.Pattern);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LogicalOperandChecksNestedTupleAndExtensionOutputs(bool compatible)
    {
        var services = new DispatchServices { Compatible = compatible };
        services.Types = [services.Input];
        var capture = new BoundDeclarationPattern(services.Narrowed, new BoundDiscardDesignator(services.Narrowed));
        var nominal = new BoundDeconstructPattern(services.Input, services.Input, null, services.Method(true, 1), [capture]);
        var tuple = new BoundPositionalPattern(services.Input, [nominal]);
        var pattern = new BoundOrPattern(tuple, new BoundConstantPattern(new BoundTypeExpression(services.Input)));
        Assert.Equal(compatible, ParameterPatternCoverage.FindFailure(services, services.Input, pattern) is null);
    }

    [Fact]
    public void UnitConstantOnlyCoversUnit()
    {
        var services = new DispatchServices();
        Set(services.UnitTypeSymbol, "get_SpecialType", SpecialType.System_Unit);
        var pattern = new BoundConstantPattern(new BoundUnitExpression(services.UnitTypeSymbol));
        Assert.Null(ParameterPatternCoverage.FindFailure(services, services.UnitTypeSymbol, pattern));
        Assert.NotNull(ParameterPatternCoverage.FindFailure(services, services.Input, pattern));
    }

    [Theory]
    [InlineData("Row(let x), Row(let y), x: int", true)]
    [InlineData("Row(let x), Row(let x), z: int", true)]
    [InlineData("Row(let x), Row(let y), z: int", false)]
    [InlineData("Row(_), Row(_), z: int", false)]
    public void NamedPatternsCheckLaterNamesAndBindInParameterOrder(string source, bool duplicate)
    {
        var services = new DispatchServices();
        var syntax = SyntaxTree.ParseText($"func read({source}) {{ }}").GetRoot().DescendantNodes().OfType<ParameterSyntax>().ToArray();
        Assert.Equal(3, syntax.Length);
        var parameters = syntax.Select((node, index) =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, index == 2 ? node.Identifier.ValueText : "x");
            Set(parameter, "get_Type", services.Input);
            Set(parameter, "get_HasImplicitName", index != 2);
            Set(parameter, "get_RefKind", RefKind.None);
            Set(parameter, "get_DeclaringSyntaxReferences", ImmutableArray.Create(node.GetReference()));
            return parameter;
        }).ToImmutableArray();
        var method = Make<MethodSymbol>(SymbolKind.Method, "read");
        Set(method, "get_Parameters", parameters);
        var statements = NamedParameterBinding.Bind(services, services.Diagnostics, method);
        Assert.Equal(2, statements.Length);
        for (var i = 0; i < statements.Length; i++)
        {
            var statement = Assert.IsType<BoundExpressionStatement>(statements[i]);
            var assignment = Assert.IsType<BoundPatternAssignmentExpression>(statement.Expression);
            Assert.Same(parameters[i], Assert.IsType<BoundParameterAccess>(assignment.Right).Parameter);
        }
        if (duplicate)
            Assert.Equal("RAV0167", Assert.Single(services.Diagnostics.AsEnumerable()).Id);
        else
            Assert.True(services.Diagnostics.IsEmpty);
    }

    [Fact]
    public void NoBindablePatternSkipsParameterNameLookup()
    {
        var services = new DispatchServices();
        var byRef = Make<ParameterSymbol>(SymbolKind.Parameter, "first");
        Set(byRef, "get_RefKind", RefKind.Ref);
        var imported = Make<ParameterSymbol>(SymbolKind.Parameter, "second");
        Set(imported, "get_RefKind", RefKind.None);
        Set(imported, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var method = Make<MethodSymbol>(SymbolKind.Method, "read");
        Set(method, "get_Parameters", ImmutableArray.Create(byRef, imported));
        var statements = NamedParameterBinding.Bind(services, services.Diagnostics, method);
        Assert.True(statements.IsEmpty);
        Assert.True(services.Diagnostics.IsEmpty);
    }

    private sealed class DispatchServices : Services, PatternAssignmentServices, DeconstructionAssignmentServices, BoundNodeTypeProvider, ParameterPatternServices
    {
        public List<string> LocalLookups { get; } = [];
        public List<ExpressionSyntax> Targets { get; } = [];
        public bool Found { get; init; } = true;
        public bool Mutable { get; init; } = true;
        public bool CancelStore { get; init; }
        public NamedTypeSymbol UnitTypeSymbol { get; } = Named("A", "Example.Unit");
        public TypeSymbol NullTypeSymbol => NullType;
        public TypeSymbol ErrorTypeSymbol => ErrorType;
        public BoundNodeFactory Factory => new(this);
        public DeconstructionAssignmentServices Stores => this;
        public DeconstructionAssignmentContext? CurrentAssignment { get; set; }
        public DeconstructionAssignmentContext? StoreContext { get; private set; }
        public DeconstructionAssignmentContext? ContextAtCache { get; private set; }
        public bool Refutable { get; init; }
        public BoundPattern? Registered { get; private set; }

        public BoundPattern BindStructural(PatternSyntax syntax, TypeSymbol input, SyntaxKind keyword) => new BoundDiscardPattern(input);
        public bool IsRefutable(TypeSymbol input, BoundPattern pattern) => Refutable;
        public void Register(BoundPattern pattern) => Registered = pattern;

        public LocalSymbol? LookupLocal(string name)
        {
            LocalLookups.Add(name);
            return Found ? Local(name, Narrowed, Mutable) : null;
        }

        private static LocalSymbol Local(string name, TypeSymbol type, bool mutable)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Set(local, "get_IsMutable", mutable);
            return local;
        }

        public LocalSymbol CreateTemporary(string name, TypeSymbol type, ExpressionSyntax syntax) => Local(name, type, true);
        public LocalSymbol CreateLocation(TypeSymbol type, SyntaxNode syntax) => throw new InvalidOperationException();

        public BoundExpression BindStore(ExpressionSyntax syntax, BoundExpression value)
        {
            if (CancelStore)
                throw new OperationCanceledException();
            StoreContext = CurrentAssignment;
            Targets.Add(syntax);
            var local = Local("item", Input, true);
            return new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, UnitTypeSymbol);
        }

        public TypeSymbol ResolveStorage(TypeSyntax syntax, Location location) => Narrowed;
        public bool CanAssign(TypeSymbol target, TypeSymbol source) => Compatible;
        public void ReportAssignmentMismatch(TypeSymbol source, TypeSymbol target, Location location) => Mismatches.Add((source, target));

        public DiagnosticBag Diagnostics { get; } = new();
        public TypeSymbol BooleanType { get; } = Named("A", "System.Boolean");
        public List<(PatternSyntax Syntax, BoundPattern Pattern)> Patterns { get; } = [];
        public List<(TypeSymbol Source, TypeSymbol Target)> Conversions { get; } = [];

        public void CachePattern(PatternSyntax syntax, BoundPattern pattern)
        {
            ContextAtCache = CurrentAssignment;
            Patterns.Add((syntax, pattern));
        }

        public override BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected)
            => PatternBinding.Bind(this, Diagnostics, syntax, expected);

        public override bool HasConversion(TypeSymbol source, TypeSymbol target)
        {
            Conversions.Add((source, target));
            return Compatible;
        }

        public TypeSymbol GetElementType(TypeSymbol input) => Narrowed;
        public List<int?> SliceLengths { get; } = [];
        public bool NullableInput { get; init; }
        public SequencePatternServices Sequence => this;
        public TypeSymbol Unwrap(TypeSymbol input) => input;
        public bool CanBeNull(TypeSymbol input) => NullableInput;
        public bool Equivalent(TypeSymbol left, TypeSymbol right) => ReferenceEquals(left, right);
        public ImmutableArray<TypeSymbol> TupleElements(TypeSymbol input) => Types;
        public PatternAssignmentServices Assignments => this;
        public BoundPattern? CachedPattern(PatternSyntax syntax) => Patterns.FirstOrDefault(entry => entry.Syntax == syntax).Pattern;

        public TypeSymbol GetSliceType(TypeSymbol input, TypeSymbol element, int? length)
        {
            SliceLengths.Add(length);
            return input;
        }

        public BoundPattern BindElement(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword) => BindArgument(syntax, type);
        public void ReportInvalidDeconstruction(TypeSymbol type, Location location) => throw new InvalidOperationException();

        public NamedTypeSymbol ResolveReceiver(TypeSymbol type, bool matching)
        {
            var receiver = Named("A", "Example.Dictionary");
            Set(receiver, "get_TypeArguments", ImmutableArray.Create(Input, Narrowed));
            return receiver;
        }

        public BoundExpression BindKey(ExpressionSyntax syntax, TypeSymbol keyType) => new BoundTypeExpression(keyType);
        public bool IsChecked(BoundExpression expression) => false;
        public BoundPattern BindValue(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword) => BindArgument(syntax, type);
    }

    [Fact]
    public void BarePatternNameInfersFromTheUnderlyingGenericType()
    {
        var services = new Services();
        Set(services.Narrowed, "get_Arity", 1);
        var input = Named("A", "Example.Narrowed");
        Set(input, "get_OriginalDefinition", services.Narrowed);
        Set(input, "get_TypeArguments", ImmutableArray.Create(services.Input));
        Set(input, "get_IsNullable", false);
        Set(input, "get_IsUnion", false);
        Set(input, "get_IsUnionCase", false);
        var nullable = Make<TypeSymbol>(SymbolKind.Type, "Maybe", TypeKind.Nullable);
        Set(nullable, "get_IsNullable", true);
        Set(nullable, "get_UnderlyingSymbol", input);
        var syntax = SyntaxFactory.ConstantPattern(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Narrowed")));
        var diagnostics = new DiagnosticBag();
        var result = PatternNameBinding.BindConstant(services, diagnostics, syntax, nullable);
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(input, Assert.IsType<BoundDeclarationPattern>(result).DeclaredType);
        Assert.Equal(0, services.TypeBindings);
    }

    [Theory]
    [InlineData("Case<int>", 1, true)]
    [InlineData("Choice.Case<int>", 1, true)]
    [InlineData("Case<int>", 2, true)]
    [InlineData("Case<int>", 1, false)]
    public void PatternNameValidatesCaseArityAndConstraintsBeforeConstruction(string name, int arity, bool valid)
    {
        var services = new Services { ConstraintsSatisfied = valid };
        Set(services.Narrowed, "get_Arity", arity);
        services.Value = new BoundUnionCaseExpression((NamedTypeSymbol)services.Input, services.Narrowed, null, []);
        var syntax = SyntaxTree.ParseText($"let result = value is {name} item")
            .GetRoot().DescendantNodes().OfType<DeclarationPatternSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var result = PatternNameBinding.BindConstant(services, diagnostics, SyntaxFactory.ConstantPattern(syntax.Type), services.Input);
        if (arity != 1)
        {
            Assert.Equal("RAV0305", Assert.Single(diagnostics.AsEnumerable()).Id);
            Assert.Equal(0, services.Validations);
        }
        else
        {
            Assert.True(diagnostics.IsEmpty);
            Assert.Equal(1, services.Validations);
        }

        if (arity == 1 && valid)
        {
            Assert.Equal(1, services.Constructions);
            Assert.Same(services.Input, Assert.IsType<BoundDeclarationPattern>(result).DeclaredType);
        }
        else
        {
            Assert.Equal(0, services.Constructions);
            Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundDiscardPattern>(result).Reason);
        }
    }

    [Fact]
    public void PatternNamePrefersAValueOverAnEquallyNamedType()
    {
        var services = new Services();
        var field = Field("Narrowed", services.Input);
        Set(field, "get_IsConst", true);
        services.Value = new BoundFieldAccess(field);
        var identifier = SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Narrowed"));
        var missing = SyntaxFactory.Token(SyntaxKind.None);
        var syntax = SyntaxFactory.DeclarationPattern(identifier, SyntaxFactory.SingleVariableDesignation(missing, missing));
        var diagnostics = new DiagnosticBag();
        var result = PatternNameBinding.BindDeclaration(services, diagnostics, syntax, services.Input);
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Value, Assert.IsType<BoundConstantPattern>(result).Expression);
        Assert.Equal(0, services.TypeBindings);
    }

    [Fact]
    public void PatternNameMissingIdentifierReportsHintAtTheOriginalName()
    {
        var services = new Services();
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        services.Value = new BoundErrorExpression(error);
        var syntax = SyntaxTree.ParseText("let result = value is Missing").GetRoot().DescendantNodes()
            .OfType<ConstantPatternSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var result = PatternNameBinding.BindConstant(services, diagnostics, syntax, services.Input);
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Reason);
        var hint = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAV1608", hint.Id);
        Assert.Equal(syntax.Expression.Span, hint.Location.SourceSpan);
    }

    [Theory]
    [InlineData(true, true, false)]
    [InlineData(false, true, false)]
    [InlineData(true, false, false)]
    [InlineData(false, false, false)]
    [InlineData(true, true, true)]
    public void TargetTypedValuePatternsDistinguishConstantsAndReadonlyMembers(bool field, bool readOnly, bool constant)
    {
        var services = new Services { OmitDesignation = true };
        Symbol member;
        if (field)
        {
            member = Field("Empty", services.Input);
            Set(member, "get_IsReadOnly", readOnly);
            Set(member, "get_IsConst", constant);
        }
        else
        {
            member = Make<PropertySymbol>(SymbolKind.Property, "Empty");
            Set(member, "get_Type", services.Input);
            Set(member, "get_SetMethod", readOnly ? null : Make<MethodSymbol>(SymbolKind.Method, "set_Empty"));
        }
        Set(member, "get_IsStatic", true);
        services.Value = new BoundMemberAccessExpression(new BoundTypeExpression(services.Input), member);
        var syntax = Assert.IsType<MemberPatternSyntax>(SyntaxFactory.ParsePattern(".Empty"));
        var diagnostics = new DiagnosticBag();
        var result = ConstantPatternBinding.BindMember(services, diagnostics, syntax, services.Input);
        Assert.Same(services.Input, services.ValueTarget);
        if (!readOnly)
            Assert.Equal("RAV1617", Assert.Single(diagnostics.AsEnumerable()).Id);
        else
            Assert.True(diagnostics.IsEmpty);
        if (readOnly && !constant)
        {
            var comparison = Assert.IsType<BoundComparisonPattern>(result);
            Assert.Equal(BoundComparisonPatternOperator.Equals, comparison.Operator);
            Assert.Same(services.Value, comparison.Value);
        }
        else
            Assert.Same(services.Value, Assert.IsType<BoundConstantPattern>(result).Expression);
    }

    [Fact]
    public void BareReadonlyFieldRequiresAnExplicitComparison()
    {
        var services = new Services();
        var field = Field("Empty", services.Input);
        Set(field, "get_IsStatic", true);
        Set(field, "get_IsReadOnly", true);
        Set(field, "get_IsConst", false);
        var diagnostics = new DiagnosticBag();
        ConstantPatternBinding.BindValue(services, diagnostics, new BoundFieldAccess(field),
            SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Empty")), services.Input);
        Assert.Equal("RAV1617", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData(".Missing", "RAV2010")]
    [InlineData(".Missing(1)", "RAV2104")]
    public void MemberPatternWithoutReceiverReportsTheRequiredContext(string source, string id)
    {
        var services = new Services();
        var syntax = Assert.IsType<MemberPatternSyntax>(SyntaxFactory.ParsePattern(source));
        var diagnostics = new DiagnosticBag();
        var result = ConstantPatternBinding.BindMember(services, diagnostics, syntax, null);
        Assert.IsType<BoundDiscardPattern>(result);
        Assert.Equal(id, Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Null(services.ValueTarget);
    }

    [Fact]
    public void ConstantConversionFailureReportsInvalidMatchArm()
    {
        var services = new Services { Compatible = false };
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, services.Narrowed);
        var diagnostics = new DiagnosticBag();
        var result = ConstantPatternBinding.BindValue(services, diagnostics, literal, SyntaxFactory.ParsePattern("1"), services.Input);
        Assert.Equal("RAV2102", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundDiscardPattern>(result).Reason);
    }

    [Fact]
    public void NullConstantPreservesCaptureWithoutOrdinaryConversion()
    {
        var services = new Services { Compatible = false };
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, services.NullType);
        var diagnostics = new DiagnosticBag();
        var capture = new BoundDiscardDesignator(services.Input);
        var result = Assert.IsType<BoundConstantPattern>(ConstantPatternBinding.BindValue(
            services, diagnostics, literal, SyntaxFactory.ParsePattern("null"), services.Input, capture));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(capture, result.Designator);
        Assert.Same(services.NullType, result.Type);
    }

    [Theory]
    [InlineData("== 1", "Equals")]
    [InlineData("!= 1", "NotEquals")]
    [InlineData("< 1", "LessThan")]
    [InlineData("<= 1", "LessThanOrEqual")]
    [InlineData("> 1", "GreaterThan")]
    [InlineData(">= 1", "GreaterThanOrEqual")]
    public void ComparisonOperatorsUseNonNullableTypes(string source, string operation)
    {
        var services = new Services();
        Set(services.Input, "get_SpecialType", SpecialType.System_Int32);
        var nullable = Make<TypeSymbol>(SymbolKind.Type, "Maybe", TypeKind.Nullable);
        Set(nullable, "get_IsNullable", true);
        Set(nullable, "get_UnderlyingSymbol", services.Input);
        services.OperandType = nullable;
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundComparisonPattern>(PatternOperatorBinding.Bind(
            services, diagnostics, SyntaxFactory.ParsePattern(source), nullable));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Input, result.InputType);
        Assert.Equal(operation, result.Operator.ToString());
        Assert.Equal(BoundExpressionReason.None, result.Reason);
        Assert.Single(services.Operands);
    }

    [Theory]
    [InlineData("== 1", false)]
    [InlineData("!= 1", false)]
    [InlineData("> 1", true)]
    [InlineData("1..=2", true)]
    public void NonOrderableTypesOnlyAllowEqualityComparisons(string source, bool invalid)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var result = PatternOperatorBinding.Bind(services, diagnostics, SyntaxFactory.ParsePattern(source), null);
        if (invalid)
        {
            Assert.Equal("RAV1605", Assert.Single(diagnostics.AsEnumerable()).Id);
            Assert.Equal(BoundExpressionReason.TypeMismatch, result.Reason);
        }
        else
            Assert.True(diagnostics.IsEmpty);
        if (result is BoundRangePattern range)
        {
            Assert.False(range.IsUpperExclusive);
            Assert.Empty(services.Operands);
        }
    }

    [Theory]
    [InlineData("1..", true, false, true)]
    [InlineData("..2", false, true, true)]
    [InlineData("..=2", false, true, false)]
    [InlineData("1..=2", true, true, false)]
    public void RangeBindsPresentEndpointsOnceInSourceOrder(string source, bool lower, bool upper, bool exclusive)
    {
        var services = new Services();
        Set(services.Input, "get_SpecialType", SpecialType.System_Int32);
        var diagnostics = new DiagnosticBag();
        var syntax = Assert.IsType<RangePatternSyntax>(SyntaxFactory.ParsePattern(source));
        var result = Assert.IsType<BoundRangePattern>(PatternOperatorBinding.Bind(services, diagnostics, syntax, services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(exclusive, result.IsUpperExclusive);
        Assert.Equal(lower, result.LowerBound is not null);
        Assert.Equal(upper, result.UpperBound is not null);
        Assert.Equal(new[] { syntax.LowerBound, syntax.UpperBound }.OfType<ExpressionSyntax>(), services.Operands);
    }

    [Fact]
    public void InvalidInclusiveRangeKeepsBothEndpointsAndTheirDiagnostics()
    {
        var services = new Services();
        Set(services.Input, "get_SpecialType", SpecialType.System_Int32);
        services.OperandType = services.Narrowed;
        var syntax = SyntaxTree.ParseText("let result = value is 1..=2").GetRoot().DescendantNodes().OfType<RangePatternSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundRangePattern>(PatternOperatorBinding.Bind(services, diagnostics, syntax, services.Input));
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Reason);
        Assert.False(result.IsUpperExclusive);
        Assert.NotNull(result.LowerBound);
        Assert.NotNull(result.UpperBound);
        var errors = diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).ToArray();
        Assert.All(errors, d => Assert.Equal("RAV1606", d.Id));
        Assert.Equal([syntax.LowerBound!.Span, syntax.UpperBound!.Span], errors.Select(d => d.Location.SourceSpan));
    }

    [Theory]
    [InlineData("let x when == 1", true)]
    [InlineData("let x when x > 1", false)]
    public void GuardBindsOnlyTheSelectedForm(string source, bool pattern)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundGuardedPattern>(PatternOperatorBinding.Bind(
            services, diagnostics, SyntaxFactory.ParsePattern(source), services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(pattern, result.GuardPattern is not null);
        Assert.Equal(!pattern, result.GuardExpression is not null);
        Assert.Equal(pattern ? 2 : 1, services.Arguments.Count);
    }

    [Theory]
    [InlineData("not > 1", typeof(BoundNotPattern), 1)]
    [InlineData("< 1 or > 5", typeof(BoundOrPattern), 2)]
    [InlineData("> 1 and < 5", typeof(BoundAndPattern), 2)]
    public void LogicalPatternsPassInputToEachOperand(string source, Type expected, int count)
    {
        var services = new Services();
        var result = PatternOperatorBinding.Bind(services, new DiagnosticBag(), SyntaxFactory.ParsePattern(source), services.Input);
        Assert.IsType(expected, result);
        Assert.Equal(count, services.Arguments.Count);
        Assert.All(services.Arguments, input => Assert.Same(services.Input, input));
    }

    private static SingleVariableDesignationSyntax Single(string name, SyntaxKind keyword = SyntaxKind.None)
        => SyntaxFactory.SingleVariableDesignation(SyntaxFactory.Token(keyword), SyntaxFactory.Identifier(name));

    private static TypedVariableDesignationSyntax Typed(VariableDesignationSyntax designation, string type = "Narrowed")
        => SyntaxFactory.TypedVariableDesignation(designation,
            SyntaxFactory.TypeAnnotationClause(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier(type))));

    [Theory]
    [InlineData(SyntaxKind.VarKeyword, SyntaxKind.None, SyntaxKind.None, true)]
    [InlineData(SyntaxKind.VarKeyword, SyntaxKind.LetKeyword, SyntaxKind.None, false)]
    [InlineData(SyntaxKind.LetKeyword, SyntaxKind.VarKeyword, SyntaxKind.ValKeyword, false)]
    [InlineData(SyntaxKind.None, SyntaxKind.LetKeyword, SyntaxKind.VarKeyword, true)]
    public void ClosestVariableKeywordControlsMutability(SyntaxKind ambient, SyntaxKind outer, SyntaxKind inner, bool writable)
    {
        var services = new Services { AmbientKeyword = ambient };
        var syntax = SyntaxFactory.VariablePattern(SyntaxFactory.Token(outer), Typed(Single("item", inner)));
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeclarationPattern>(VariablePatternBinding.Bind(services, diagnostics, syntax, null));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Narrowed, result.DeclaredType);
        Assert.Equal(("item", writable, (TypeSymbol)services.Narrowed), Assert.Single(services.Captures));
    }

    [Fact]
    public void IncompatibleTypedBindingReportsMismatchButRetainsDeclaredType()
    {
        var services = new Services { Compatible = false };
        var diagnostics = new DiagnosticBag();
        var syntax = Typed(Single("item", SyntaxKind.LetKeyword));
        var result = Assert.IsType<BoundDeclarationPattern>(VariablePatternBinding.BindVariable(
            services, diagnostics, syntax, true, services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Narrowed, result.DeclaredType);
        Assert.Equal((services.Input, (TypeSymbol)services.Narrowed), Assert.Single(services.Mismatches));
    }

    [Theory]
    [InlineData(true, SyntaxKind.None, true)]
    [InlineData(true, SyntaxKind.LetKeyword, false)]
    [InlineData(false, SyntaxKind.None, false)]
    public void NamedElementsRequireTheirOwnBindingKeyword(bool named, SyntaxKind keyword, bool missing)
    {
        var label = SyntaxFactory.NameColon(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Name")));
        var pattern = SyntaxFactory.VariablePattern(SyntaxFactory.Token(keyword), Typed(Single("item")));
        var element = SyntaxFactory.PositionalPatternElement(named ? label : null, pattern);
        var typed = element.DescendantNodes().OfType<TypedVariableDesignationSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        VariablePatternBinding.CheckKeywords(diagnostics, typed, true);
        if (missing)
            Assert.Equal("RAV1607", Assert.Single(diagnostics.AsEnumerable()).Id);
        else
            Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void NamedElementRecoveryPreservesTheDeclaredTypeAndReason()
    {
        var services = new Services();
        var label = SyntaxFactory.NameColon(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("item")));
        var syntax = SyntaxFactory.PositionalPatternElement(label,
            SyntaxFactory.DeclarationPattern(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Input"))));
        var declaration = new BoundDeclarationPattern(services.Input, new BoundDiscardDesignator(services.Input),
            BoundExpressionReason.TypeMismatch);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeclarationPattern>(
            VariablePatternBinding.BindNamedElement(services, diagnostics, syntax, declaration));
        Assert.Equal("RAV1607", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Equal(("item", false, services.Input), Assert.Single(services.Captures));
        Assert.Same(services.Input, result.DeclaredType);
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Reason);
    }

    [Fact]
    public void NestedKeywordDiagnosticsUseNearestAnnotationAndIgnoreDiscards()
    {
        var tuple = SyntaxFactory.ParenthesizedVariableDesignation(SyntaxFactory.SeparatedList<VariableDesignationSyntax>(
            Single("first"), SyntaxFactory.Token(SyntaxKind.CommaToken),
            Typed(Single("second"), "Inner"), SyntaxFactory.Token(SyntaxKind.CommaToken),
            Single("_"), SyntaxFactory.Token(SyntaxKind.CommaToken), Single("last", SyntaxKind.LetKeyword)));
        var diagnostics = new DiagnosticBag();
        var root = SyntaxTree.ParseText("let result = value is _").GetRoot();
        var original = root.DescendantNodes().OfType<IsPatternExpressionSyntax>().Single().Pattern;
        var replacement = SyntaxFactory.VariablePattern(SyntaxFactory.Token(SyntaxKind.None), Typed(tuple, "Outer"));
        var tree = SyntaxTree.Create((CompilationUnitSyntax)root.ReplaceNode(original, replacement));
        var typed = tree.GetRoot().DescendantNodes().OfType<TypedVariableDesignationSyntax>().First();
        VariablePatternBinding.CheckKeywords(diagnostics, typed, false);
        var errors = diagnostics.AsEnumerable().ToArray();
        Assert.Equal(2, errors.Length);
        Assert.All(errors, error => Assert.Equal("RAV1607", error.Id));
        var names = typed.DescendantNodes().OfType<SingleVariableDesignationSyntax>().ToArray();
        Assert.Contains(errors, error => error.Location.SourceSpan == names[0].Identifier.Span &&
            error.GetMessage().Contains("first: Outer", StringComparison.Ordinal));
        Assert.Contains(errors, error => error.Location.SourceSpan == names[1].Identifier.Span &&
            error.GetMessage().Contains("second: Inner", StringComparison.Ordinal));
    }

    [Theory]
    [InlineData("item")]
    [InlineData("_")]
    public void WholeCaptureCachesTypedDesignationAndHonorsAmbientVar(string name)
    {
        var services = new Services { AmbientKeyword = SyntaxKind.VarKeyword };
        var syntax = Typed(Single(name));
        var result = VariablePatternBinding.BindWhole(services, syntax, services.Input);
        Assert.NotNull(result);
        Assert.Same(result, services.Cached[syntax]);
        if (name == "_")
        {
            Assert.Same(result, services.Cached[syntax.Designation]);
            Assert.Empty(services.Captures);
        }
        else
            Assert.Equal((name, true, (TypeSymbol)services.Narrowed), Assert.Single(services.Captures));
        Assert.Null(VariablePatternBinding.BindWhole(services, null, services.Input));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StandaloneLookupUsesTheAnnotatedTypeAndChecksEnclosingKeyword(bool hasKeyword)
    {
        var services = new Services();
        var pattern = SyntaxFactory.VariablePattern(SyntaxFactory.Token(hasKeyword ? SyntaxKind.LetKeyword : SyntaxKind.None),
            Typed(Single("item")));
        var single = pattern.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        Assert.NotNull(VariablePatternBinding.BindStandalone(services, diagnostics, single));
        Assert.Same(services.Narrowed, Assert.Single(services.Captures).Type);
        if (hasKeyword)
            Assert.True(diagnostics.IsEmpty);
        else
            Assert.Equal("RAV1607", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Null(VariablePatternBinding.BindStandalone(services, diagnostics, Single("_")));
    }

    [Theory]
    [InlineData("Narrowed", true)]
    [InlineData("Narrowed<T>", false)]
    [InlineData("Library.Narrowed<T>", false)]
    public void DeclarationInferenceOnlySuppliesOmittedArguments(string pattern, bool infer)
    {
        var services = new Services();
        Set(services.Narrowed, "get_Arity", 1);
        Set(services.Narrowed, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Parameter("T", 0)));
        var input = Named("A", "Example.Narrowed");
        Set(input, "get_OriginalDefinition", services.Narrowed);
        Set(input, "get_TypeArguments", ImmutableArray.Create(services.Input));
        Set(input, "get_IsNullable", false);
        var syntax = SyntaxTree.ParseText($"let result = value is {pattern} capture")
            .GetRoot().DescendantNodes().OfType<DeclarationPatternSyntax>().Single();
        var result = Assert.IsType<BoundDeclarationPattern>(DeclarationPatternBinding.Bind(services, syntax, input, SyntaxKind.None));
        Assert.Same(infer ? input : services.Narrowed, result.DeclaredType);
        Assert.Equal(infer ? 0 : 1, services.TypeBindings);
        var capture = Assert.Single(services.Captures);
        Assert.Equal("capture", capture.Name);
        Assert.False(capture.Mutable);
        Assert.Same(result.DeclaredType, capture.Type);
    }

    [Theory]
    [InlineData(SyntaxKind.LetKeyword, false)]
    [InlineData(SyntaxKind.ValKeyword, false)]
    [InlineData(SyntaxKind.VarKeyword, true)]
    public void AmbientBindingCapturesTheNonNullInputWithoutTypeLookup(SyntaxKind keyword, bool mutable)
    {
        var services = new Services();
        var nullable = Make<TypeSymbol>(SymbolKind.Type, "Maybe", TypeKind.Nullable);
        Set(nullable, "get_IsNullable", true);
        Set(nullable, "get_UnderlyingSymbol", services.Input);
        var syntax = SyntaxFactory.DeclarationPattern(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("item")));
        var result = Assert.IsType<BoundDeclarationPattern>(DeclarationPatternBinding.Bind(services, syntax, nullable, keyword));
        Assert.Same(services.Input, result.DeclaredType);
        Assert.Equal(0, services.TypeBindings);
        Assert.Equal(("item", mutable, services.Input), Assert.Single(services.Captures));
    }

    [Theory]
    [InlineData("_", false)]
    [InlineData("item", true)]
    public void ExplicitVarDesignationCapturesOnlyNamedLocals(string name, bool captures)
    {
        var services = new Services();
        var syntax = SyntaxFactory.DeclarationPattern(SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("Narrowed")),
            SyntaxFactory.SingleVariableDesignation(SyntaxFactory.Token(SyntaxKind.VarKeyword), SyntaxFactory.Identifier(name)));
        var result = Assert.IsType<BoundDeclarationPattern>(DeclarationPatternBinding.Bind(services, syntax, null, SyntaxKind.None));
        Assert.Same(services.Narrowed, result.DeclaredType);
        if (captures)
            Assert.Equal((name, true, (TypeSymbol)services.Narrowed), Assert.Single(services.Captures));
        else
            Assert.Empty(services.Captures);
    }

    private static PropertyPatternSyntax ParseProperty(string source)
        => SyntaxTree.ParseText($"let result = value is {source}").GetRoot().DescendantNodes().OfType<PropertyPatternSyntax>().Single();

    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_IsStatic", false);
        Set(field, "get_Type", type);
        return field;
    }

    [Theory]
    [InlineData("Name", null)]
    [InlineData("Size", "RAV1609")]
    [InlineData("Missing", "RAV1602")]
    public void DottedPathsNarrowNullableReceiversAndCompareCompleteNames(string second, string? error)
    {
        var services = new Services();
        var nullable = Make<TypeSymbol>(SymbolKind.Type, "Maybe", TypeKind.Nullable);
        Set(nullable, "get_IsNullable", true);
        Set(nullable, "get_UnderlyingSymbol", services.Narrowed);
        var item = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(item, "get_IsStatic", false);
        Set(item, "get_GetMethod", Make<MethodSymbol>(SymbolKind.Method, "get_Item"));
        Set(item, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(item, "get_Type", nullable);
        services.Available["Item"] = [Field("Item", services.Input), item];
        services.Available["Size"] = [Field("Size", services.Input)];
        services.Available["Name"] = [Field("Name", services.Input)];
        var diagnostics = new DiagnosticBag();
        var syntax = ParseProperty($"{{ Item.Size: _, Item.{second}: _ }}");
        var result = Assert.IsType<BoundPropertyPattern>(PropertyPatternBinding.Bind(services, diagnostics, syntax, services.Input));
        Assert.Same(item, result.Properties[0].Member);
        var nested = Assert.IsType<BoundPropertyPattern>(result.Properties[0].Pattern);
        Assert.Same(nullable, nested.InputType);
        Assert.Same(services.Narrowed, nested.ReceiverType);
        Assert.Same(services.Narrowed, services.Lookups[3].Receiver);
        Assert.Same(services.Input, services.Arguments[0]);
        if (error is null)
            Assert.True(diagnostics.IsEmpty);
        else
            Assert.Equal(error, Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void InaccessiblePathStopsBeforeChildLookup()
    {
        var services = new Services();
        services.Inaccessible = Field("Hidden", services.Narrowed);
        services.Available["Hidden"] = [services.Inaccessible];
        var result = Assert.IsType<BoundPropertyPattern>(PropertyPatternBinding.Bind(services,
            new DiagnosticBag(), ParseProperty("{ Hidden.Size: _ }"), services.Input));
        Assert.Single(services.Lookups);
        Assert.Empty(services.Arguments);
        Assert.Same(services.ErrorSymbol, Assert.Single(result.Properties).Member);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EmptyTypedPropertyPatternBindsDesignationToExplicitType(bool compatible)
    {
        var services = new Services { Compatible = compatible };
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropertyPattern>(PropertyPatternBinding.Bind(services,
            diagnostics, ParseProperty("Narrowed { } let whole"), services.Input));
        Assert.Empty(result.Properties);
        Assert.Same(services.Narrowed, services.Whole);
        Assert.Same(services.Narrowed, result.NarrowedType);
        if (compatible)
            Assert.True(diagnostics.IsEmpty);
        else
            Assert.Equal("RAV1603", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void ObjectWithoutTypeFilterRecoversEachMember()
    {
        var services = new Services();
        Set(services.Input, "get_SpecialType", SpecialType.System_Object);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropertyPattern>(PropertyPatternBinding.Bind(services,
            diagnostics, ParseProperty("{ Size: _, Name: _ }"), null));
        Assert.Equal("RAV1604", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Equal(2, result.Properties.Length);
        Assert.Empty(services.Lookups);
        Assert.Same(services.ErrorType, result.ReceiverType);
    }

    [Theory]
    [InlineData("Narrowed", null)]
    [InlineData("Narrowed<int>", 1)]
    public void NominalHeadChecksCaseScopeBeforeOrdinaryBinding(string head, int? arity)
    {
        var services = new Services();
        services.Instances = [services.Method(false, 2)];
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeconstructPattern>(NominalPatternDispatch.Bind(
            services, diagnostics, ParseNominal(head), services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Equal(("Narrowed", arity), Assert.Single(services.CaseLookups));
        Assert.Equal(1, services.TypeBindings);
    }

    [Theory]
    [InlineData("Library.Narrowed")]
    [InlineData("Library.Narrowed<int>")]
    public void NamespaceQualifierIsOnlyBoundOnceAndDoesNotSelectASealedCase(string head)
    {
        var services = SealedServices();
        services.Instances = [services.Method(false, 2)];
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeconstructPattern>(NominalPatternDispatch.Bind(
            services, diagnostics, ParseNominal(head), services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Empty(services.CaseLookups);
        Assert.Equal(1, services.QualifierBindings);
        Assert.Equal(1, services.TypeBindings);
    }

    [Fact]
    public void NamespaceQualifierIsNotReboundWhenProbingDeclaredUnionCases()
    {
        var services = new Services();
        services.Instances = [services.Method(false, 2)];
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
        Set(union, "get_IsNullable", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Narrowed")));
        Set(union, "get_MemberTypes", ImmutableArray<TypeSymbol>.Empty);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeconstructPattern>(NominalPatternDispatch.Bind(
            services, diagnostics, ParseNominal("Library.Narrowed"), union));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Equal(1, services.QualifierBindings);
        Assert.Equal(1, services.TypeBindings);
    }

    [Fact]
    public void QualifiedSealedCaseSkipsOrdinaryTypeBinding()
    {
        var services = SealedServices();
        services.Qualifier = services.Input;
        services.Selected = services.Method(false, 2);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeconstructPattern>(NominalPatternDispatch.Bind(
            services, diagnostics, ParseNominal("Library.Narrowed"), services.Input));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Selected, result.DeconstructMethod);
        Assert.Empty(services.CaseLookups);
        Assert.Equal(1, services.QualifierBindings);
        Assert.Equal(0, services.TypeBindings);
    }

    [Fact]
    public void UnimportedDeclaredCaseCannotFallThroughToNominalBinding()
    {
        var services = new Services();
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
        Set(union, "get_IsNullable", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Narrowed")));
        var diagnostics = new DiagnosticBag();
        var syntax = ParseNominal();
        var result = Assert.IsType<BoundDiscardPattern>(NominalPatternDispatch.Bind(services, diagnostics, syntax, union));
        Assert.Equal(BoundExpressionReason.NotFound, result.Reason);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAV0103", diagnostic.Id);
        Assert.Equal(syntax.Type.Span, diagnostic.Location.SourceSpan);
        Assert.Equal(0, services.TypeBindings);
    }

    [Theory]
    [InlineData(".Narrowed", false)]
    [InlineData(".Narrowed(_, _)", true)]
    public void LeadingDotUsesUniqueMemberWithoutTypeImport(string source, bool deconstruct)
    {
        var services = new Services();
        services.Selected = services.Method(false, 2);
        var member = services.Narrowed;
        Set(member, "get_IsNullable", false);
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
        Set(union, "get_IsNullable", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray<UnionCaseTypeSymbol>.Empty);
        Set(union, "get_MemberTypes", ImmutableArray.Create<TypeSymbol>(member));
        var accessor = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        var output = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(output, "get_Type", member);
        Set(output, "get_RefKind", RefKind.Out);
        var boolean = Named("A", "System.Boolean");
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(accessor, "get_IsStatic", false);
        Set(accessor, "get_ReturnType", boolean);
        Set(accessor, "get_Parameters", ImmutableArray.Create(output));
        Set(union, "GetMembers", ImmutableArray.Create<Symbol>(accessor));

        var syntax = SyntaxTree.ParseText($"let result = value is {source}").GetRoot().DescendantNodes()
            .OfType<MemberPatternSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var arguments = syntax.ArgumentList?.Arguments.ToImmutableArray() ?? [];
        var result = Assert.IsType<BoundUnionMemberPattern>(
            UnionMemberPatternBinding.TryBindMember(services, diagnostics, syntax, union, arguments));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(member, result.MemberType);
        Assert.Same(accessor, result.TryGetMethod);
        Assert.Same(member, services.Whole);
        if (deconstruct)
            Assert.Equal(2, Assert.IsType<BoundDeconstructPattern>(result.Pattern).Arguments.Length);
        else
            Assert.IsType<BoundDeclarationPattern>(result.Pattern);

        Set(union, "get_MemberTypes", ImmutableArray.Create<TypeSymbol>(member, Named("B", "Other.Narrowed")));
        Assert.Null(UnionMemberPatternBinding.TryBindMember(services, diagnostics, syntax, union, arguments));
        Assert.Equal(1, services.Designations);
    }

    [Theory]
    [InlineData("_, _, _", false, null, "ABC")]
    [InlineData("C: _, A: _, _", true, null, "CAB")]
    [InlineData("_, C: _, _", false, SyntaxKind.LetKeyword, "ACB")]
    [InlineData("B: _, _, _", true, SyntaxKind.None, "BAC")]
    public void BindsInSourceOrderAndReturnsParameterOrder(string source, bool extension, SyntaxKind? keyword, string order)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var result = DeconstructPatternBinding.Bind(services, diagnostics, Parse(source).Elements,
            services.Method(extension), services.Input, services.Narrowed, null, keyword);
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(order, string.Concat(services.Elements.Select(e => e.Type!.Name)));
        Assert.All(services.Elements, e => Assert.True(e.Designation));
        Assert.Equal("ABC", string.Concat(result.Arguments.Select(a => a.Type!.Name)));
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Narrowed, result.ReceiverType);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Equal(keyword is null, result.Designator is not null);
        Assert.Same(keyword is null ? services.Narrowed : null, services.Whole);
    }

    [Theory]
    [InlineData("_, A: _, C: _", "RAV1609", "A")]
    [InlineData("A: _, A: _, C: _", "RAV1609", "A")]
    [InlineData("A: _, receiver: _, C: _", "RAV1602", "Error")]
    [InlineData("A: _, b: _, C: _", "RAV1602", "Error")]
    public void InvalidNameBindsForRecoveryWithoutOverwritingSlots(string source, string id, string recoveryType)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var syntax = Parse(source);
        var result = DeconstructPatternBinding.Bind(services, diagnostics, syntax.Elements,
            services.Method(true), services.Input, null, null, SyntaxKind.None);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(syntax.Elements[1].NameColon!.Name.Span, diagnostic.Location.SourceSpan);
        Assert.False(services.Elements[1].Designation);
        Assert.Equal(recoveryType, services.Elements[1].Type!.Name);
        Assert.Same(services.Elements[0].Pattern, result.Arguments[0]);
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Arguments[1].Reason);
        Assert.Equal("B", result.Arguments[1].Type!.Name);
        Assert.Same(services.Elements[2].Pattern, result.Arguments[2]);
    }

    [Theory]
    [InlineData(null)]
    [InlineData(SyntaxKind.None)]
    public void ExcessUnnamedElementStillBindsForRecovery(SyntaxKind? keyword)
    {
        var services = new Services();
        var result = DeconstructPatternBinding.Bind(services, new DiagnosticBag(), Parse("B: _, _, _, _").Elements,
            services.Method(false), services.Input, services.Narrowed, null, keyword);
        Assert.Equal(3, result.Arguments.Length);
        Assert.Equal(4, services.Elements.Count);
        Assert.False(services.Elements[3].Designation);
        Assert.Same(keyword is null ? null : services.ErrorType, services.Elements[3].Type);
    }

    [Fact]
    public void MissingUnnamedElementUsesAccessibleParameterType()
    {
        var services = new Services();
        var result = DeconstructPatternBinding.Bind(services, new DiagnosticBag(), Parse("_, _").Elements,
            services.Method(true), services.Input, null, null, SyntaxKind.LetKeyword);
        Assert.Equal(2, services.Elements.Count);
        Assert.Equal(3, result.Arguments.Length);
        var missing = Assert.IsType<BoundDiscardPattern>(result.Arguments[2]);
        Assert.Equal("C", missing.Type!.Name);
        Assert.Equal(BoundExpressionReason.TypeMismatch, missing.Reason);
    }

    [Theory]
    [InlineData(null, 1, null)]
    [InlineData(SyntaxKind.None, 0, "RAV0132")]
    [InlineData(SyntaxKind.LetKeyword, 1, "RAV0133")]
    [InlineData(SyntaxKind.None, 3, "RAV0133")]
    [InlineData(SyntaxKind.VarKeyword, 2, null)]
    public void TupleFallbackPreservesLabelsOnlyForMatches(SyntaxKind? keyword, int available, string? error)
    {
        var services = new Services();
        services.Types = Enumerable.Repeat<TypeSymbol>(services.Narrowed, available).ToImmutableArray();
        var diagnostics = new DiagnosticBag();
        var syntax = Parse("A: _, _");
        var result = PositionalPatternBinding.Bind(services, diagnostics, syntax, services.Input, keyword);
        Assert.IsType<BoundPositionalPattern>(result);
        Assert.Equal(2, services.Fields.Length);
        Assert.Equal(keyword is null ? "A" : null, services.Fields[0].name);
        Assert.Null(services.Fields[1].name);
        Assert.Same(keyword is null ? services.Input : null, services.Whole);
        for (var i = 0; i < 2; i++)
            Assert.Same(i < available ? services.Narrowed : services.ErrorType, services.Fields[i].type);
        if (error is null)
            Assert.True(diagnostics.IsEmpty);
        else
        {
            var diagnostic = Assert.Single(diagnostics.AsEnumerable());
            Assert.Equal(error, diagnostic.Id);
            Assert.Equal(syntax.Span, diagnostic.Location.SourceSpan);
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void VariablesPreserveMutabilityAndMethodOutputs(bool method, bool assignment)
    {
        var services = new Services();
        services.Types = [services.Input, services.Narrowed];
        if (method)
            services.Selected = services.Method(true);
        var syntax = SyntaxFactory.ParenthesizedVariableDesignation(SyntaxFactory.SeparatedList<VariableDesignationSyntax>(
            SyntaxFactory.SingleVariableDesignation(SyntaxFactory.Token(SyntaxKind.LetKeyword), SyntaxFactory.Identifier("a")),
            SyntaxFactory.Token(SyntaxKind.CommaToken),
            SyntaxFactory.SingleVariableDesignation(SyntaxFactory.Token(SyntaxKind.LetKeyword), SyntaxFactory.Identifier("b"))));
        var diagnostics = new DiagnosticBag();
        var result = PositionalPatternBinding.BindVariables(services, diagnostics, syntax, services.Input, assignment, assignment);
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(2, services.Variables.Count);
        Assert.All(services.Variables, v => Assert.Equal((assignment, method || assignment), v));
        if (method)
        {
            var deconstruct = Assert.IsType<BoundDeconstructPattern>(result);
            Assert.Same(services.Narrowed, deconstruct.ReceiverType);
            Assert.Equal("ABC", string.Concat(deconstruct.Arguments.Select(a => a.Type!.Name)));
            Assert.Equal(BoundExpressionReason.TypeMismatch, deconstruct.Arguments[2].Reason);
        }
        else
        {
            Assert.IsType<BoundPositionalPattern>(result);
            Assert.Same(services.Input, services.Fields[0].type);
            Assert.Same(services.Narrowed, services.Fields[1].type);
        }
    }

    [Theory]
    [InlineData("_, _", true)]
    [InlineData("_, _, _, _", false)]
    public void OrderedArgumentsRecoverMissingAndExcessPatterns(string source, bool extension)
    {
        var services = new Services();
        var arguments = Parse(source).Elements.Select(e => e.Pattern).ToImmutableArray();
        var result = PositionalPatternBinding.BindArguments(services, arguments, services.Method(extension),
            services.Input, services.Narrowed, null);
        Assert.Same(services.Narrowed, services.Whole);
        Assert.Same(services.Narrowed, result.ReceiverType);
        Assert.Equal("ABC", string.Concat(result.Arguments.Select(a => a.Type!.Name)));
        Assert.Equal(arguments.Length, services.Arguments.Count);
        if (arguments.Length > 3)
            Assert.Null(services.Arguments[3]);
        else
            Assert.Equal(BoundExpressionReason.TypeMismatch, result.Arguments[2].Reason);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LookupPrefersMatchingInstanceAndSkipsExtensionSearch(bool overloadFirst)
    {
        var services = new Services();
        var match = services.Method(false);
        var other = services.Method(false, 1);
        services.Instances = overloadFirst ? [other, match] : [match, other];
        var result = DeconstructLookup.Find(services, services.Input, 3);
        Assert.Same(match, result.Method);
        Assert.Equal(3, result.Arity);
        Assert.Equal(0, services.ExtensionSearches);
    }

    [Theory]
    [InlineData(true, 3)]
    [InlineData(false, 1)]
    public void LookupChecksExtensionReceiverAfterWrongInstanceArity(bool compatible, int arity)
    {
        var services = new Services { Compatible = compatible };
        var extension = services.Method(true);
        services.Instances = [services.Method(false, 1)];
        services.Extensions = [extension];
        var result = DeconstructLookup.Find(services, services.Input, 3);
        Assert.Same(compatible ? extension : null, result.Method);
        Assert.Equal(arity, result.Arity);
        Assert.Equal(1, services.ExtensionSearches);
    }

    [Fact]
    public void LookupRejectsMalformedCandidatesForBothSelectionAndDiagnostics()
    {
        var services = new Services();
        var byRef = services.Method(true);
        Set(byRef.Parameters[0], "get_RefKind", RefKind.Ref);
        var missingReceiver = services.Method(true);
        Set(missingReceiver, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var invalidOutput = services.Method(false);
        Set(invalidOutput.Parameters[1], "get_RefKind", RefKind.None);
        var notUnit = services.Method(false);
        Set(notUnit, "get_ReturnType", services.Input);
        services.Instances = [invalidOutput, notUnit];
        services.Extensions = [byRef, missingReceiver];
        var result = DeconstructLookup.Find(services, services.Input, 3);
        Assert.Null(result.Method);
        Assert.Null(result.Arity);
    }

    [Fact]
    public void LookupRetainsZeroOutputArityWhenNoMatchExists()
    {
        var services = new Services();
        services.Extensions = [services.Method(true, 0), services.Method(true, 1)];
        var result = DeconstructLookup.Find(services, services.Input, 2);
        Assert.Null(result.Method);
        Assert.Equal(0, result.Arity);
    }

    [Theory]
    [InlineData("class Item(val A: int, unused: bool, private var hidden: byte, var B: string)", "int,string")]
    [InlineData("class Item(unused: int, private var hidden: string)", "")]
    [InlineData("record class Item(A: int, B: string)", "int,string")]
    [InlineData("record struct Item(A: int, B: string)", "int,string")]
    [InlineData("record class Item(ref A: int, B: string)", "string")]
    [InlineData("class Item { }", "")]
    [InlineData("partial class Item { }\npartial class Item(val A: int)", "int")]
    public void PrimaryConstructorFallbackResolvesOnlyDeconstructableParameters(string source, string names)
    {
        var tree = SyntaxTree.ParseText(source);
        var declarations = tree.GetRoot().DescendantNodes().OfType<TypeDeclarationSyntax>()
            .Select(d => d.GetReference()).ToImmutableArray();
        Assert.NotEmpty(declarations);
        var input = Named("A", "Example.Item");
        Set(input, "get_IsNullable", false);
        Set(input, "get_DeclaringSyntaxReferences", declarations);
        var resolver = new ParameterResolver();
        var types = PrimaryConstructorDeconstruction.GetElementTypes(resolver, input);
        Assert.Equal(names, string.Join(",", types.Select(t => t.Name)));
        Assert.Equal(types.Length, resolver.Calls);
    }

    private sealed class ParameterResolver : PrimaryConstructorTypeResolver
    {
        public int Calls { get; private set; }

        public TypeSymbol ResolveParameterType(TypeSyntax? syntax)
        {
            Calls++;
            return Named("A", "Example." + syntax!.ToString().Trim());
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NominalBindingPreservesNarrowingAndBindsAfterInputMismatch(bool compatible)
    {
        var services = new Services { Compatible = compatible };
        var method = services.Method(false, 2);
        services.Instances = [method];
        var syntax = ParseNominal();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundDeconstructPattern>(
            NominalPatternBinding.Bind(services, diagnostics, syntax, services.Input, services.Narrowed));
        Assert.Same(method, result.DeconstructMethod);
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Same(services.Narrowed, services.Whole);
        Assert.Equal("BA", string.Concat(services.Elements.Select(e => e.Type!.Name)));
        Assert.Equal("AB", string.Concat(result.Arguments.Select(a => a.Type!.Name)));
        if (compatible)
            Assert.True(diagnostics.IsEmpty);
        else
        {
            var diagnostic = Assert.Single(diagnostics.AsEnumerable());
            Assert.Equal("RAV1611", diagnostic.Id);
            Assert.Equal(syntax.Type.Span, diagnostic.Location.SourceSpan);
        }
    }

    [Theory]
    [InlineData(-1, "RAV1610")]
    [InlineData(0, "RAV1612")]
    [InlineData(3, "RAV1612")]
    public void NominalRecoveryPreservesArityAndDiagnosticLocation(int outputs, string id)
    {
        var services = new Services();
        if (outputs >= 0)
            services.Instances = [services.Method(false, outputs)];
        var syntax = ParseNominal();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropertyPattern>(
            NominalPatternBinding.Bind(services, diagnostics, syntax, services.Input, services.Narrowed));
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(outputs < 0 ? syntax.Type.Span : syntax.ArgumentList.Span, diagnostic.Location.SourceSpan);
        Assert.Same(services.Narrowed, services.Whole);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Same(outputs < 0 ? services.ErrorType : services.Narrowed, result.ReceiverType);
        Assert.Equal(outputs < 0 ? BoundExpressionReason.TypeMismatch : BoundExpressionReason.NotFound, result.Reason);
        Assert.Equal(2, result.Properties.Length);
        Assert.All(result.Properties, p =>
        {
            Assert.Same(services.ErrorSymbol, p.Member);
            Assert.Same(services.ErrorType, p.Type);
            Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundDiscardPattern>(p.Pattern).Reason);
        });
    }

    [Fact]
    public void UnresolvedNominalTypeRetainsInputWithoutCascadingDiagnostics()
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        var result = Assert.IsType<BoundPropertyPattern>(
            NominalPatternBinding.Bind(services, diagnostics, ParseNominal(), services.Input, error));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Input, services.Whole);
        Assert.Same(error, result.NarrowedType);
        Assert.Equal(0, services.ExtensionSearches);
    }

    [Theory]
    [InlineData(true, "BA")]
    [InlineData(false, "AB")]
    public void SealedCasePreservesArgumentSyntaxAndBindsDesignationOnce(bool nominal, string order)
    {
        var services = SealedServices();
        services.Selected = services.Method(false, 2);
        var syntax = ParseNominal();
        var diagnostics = new DiagnosticBag();
        var arguments = nominal ? ImmutableArray<PatternSyntax>.Empty
            : syntax.ArgumentList.Arguments.Select(a => a.Pattern).ToImmutableArray();
        var result = Assert.IsType<BoundDeconstructPattern>(SealedCasePatternBinding.TryBind(services, diagnostics,
            "Narrowed", null, services.Input, syntax.Type.GetLocation(), syntax.ArgumentList.GetLocation(),
            null, arguments, nominal ? syntax : null));
        Assert.True(diagnostics.IsEmpty);
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Narrowed, result.NarrowedType);
        Assert.Same(services.Narrowed, services.Whole);
        Assert.Equal(1, services.Designations);
        Assert.Equal(order, nominal ? string.Concat(services.Elements.Select(e => e.Type!.Name))
            : string.Concat(services.Arguments.Select(t => t!.Name)));
        Assert.Equal("AB", string.Concat(result.Arguments.Select(a => a.Type!.Name)));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingSealedCaseAllowsOnlyNominalFallback(bool nominal)
    {
        var services = SealedServices();
        var syntax = ParseNominal();
        var diagnostics = new DiagnosticBag();
        var result = SealedCasePatternBinding.TryBind(services, diagnostics, "Missing", null, services.Input,
            syntax.Type.GetLocation(), syntax.ArgumentList.GetLocation(), null, [], nominal ? syntax : null);
        Assert.Equal(0, services.Designations);
        if (nominal)
        {
            Assert.Null(result);
            Assert.True(diagnostics.IsEmpty);
        }
        else
        {
            Assert.Equal(BoundExpressionReason.NotFound, Assert.IsType<BoundDiscardPattern>(result).Reason);
            var diagnostic = Assert.Single(diagnostics.AsEnumerable());
            Assert.Equal("RAV2105", diagnostic.Id);
            Assert.Equal(syntax.Type.Span, diagnostic.Location.SourceSpan);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SealedCaseNeedsDeconstructOnlyForNonemptyArguments(bool hasArguments)
    {
        var services = SealedServices();
        var syntax = ParseNominal();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundPropertyPattern>(SealedCasePatternBinding.TryBind(services, diagnostics,
            "Narrowed", services.Input, null, syntax.Type.GetLocation(), syntax.ArgumentList.GetLocation(),
            null, [], hasArguments ? syntax : null));
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Narrowed, result.ReceiverType);
        Assert.Equal(1, services.Designations);
        Assert.Equal(hasArguments ? BoundExpressionReason.NotFound : BoundExpressionReason.None, result.Reason);
        if (hasArguments)
            Assert.Equal("RAV1610", Assert.Single(diagnostics.AsEnumerable()).Id);
        else
            Assert.True(diagnostics.IsEmpty);
    }

    private static Services SealedServices()
    {
        var services = new Services();
        Set(services.Input, "get_IsNullable", false);
        Set(services.Input, "get_IsSealedHierarchy", true);
        Set(services.Input, "get_PermittedDirectSubtypes", ImmutableArray.Create(services.Narrowed));
        return services;
    }

    private static NominalDeconstructionPatternSyntax ParseNominal(string head = "Narrowed")
        => SyntaxTree.ParseText($"let result = input is {head}(B: _, A: _)").GetRoot().DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>().Single();

    private static PositionalPatternSyntax Parse(string elements)
        => SyntaxTree.ParseText($"let ({elements}) = input").GetRoot().DescendantNodes()
            .OfType<PositionalPatternSyntax>().Single();

    private class Services : PatternNameServices, UnionCasePatternServices, PropertyPatternServices, VariablePatternServices, PatternOperatorServices
    {
        public Services()
        {
            foreach (var type in new[] { Input, Narrowed })
            {
                Set(type, "get_IsNullable", false);
                Set(type, "get_IsSealedHierarchy", false);
                Set(type, "get_PermittedDirectSubtypes", ImmutableArray<NamedTypeSymbol>.Empty);
                Set(type, "get_Arity", 0);
                Set(type, "get_IsUnion", false);
                Set(type, "get_IsUnionCase", false);
                Set(type, "get_IsTupleType", false);
                Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            }
        }

        public DeclarationPatternServices Declarations => this;
        public bool ConstraintsSatisfied { get; set; }
        public int Validations { get; private set; }
        public int Constructions { get; private set; }

        public BoundExpression BindName(ExpressionSyntax syntax, TypeSymbol input) => Value ?? new BoundTypeExpression(Narrowed);
        public BoundExpression? TryBindMember(TypeSyntax syntax) => null;
        public PatternTypeArguments? BindArguments(GenericNameSyntax syntax) => new PatternTypeArguments([Input], 1);

        public bool ValidateArguments(NamedTypeSymbol definition, GenericNameSyntax syntax, ImmutableArray<TypeSymbol> arguments)
        {
            Validations++;
            return ConstraintsSatisfied;
        }

        public TypeSymbol? Construct(NamedTypeSymbol definition, ImmutableArray<TypeSymbol> arguments, int arity)
        {
            Constructions++;
            return arguments[0];
        }

        public TypeSymbol NullType => Narrowed;
        public bool OmitDesignation { get; set; }
        public BoundExpression? Value { get; set; }
        public TypeSymbol? ValueTarget { get; private set; }
        public virtual bool HasConversion(TypeSymbol source, TypeSymbol target) => Compatible;
        public TypeSymbol ResolveQualifier(TypeSyntax syntax) => Narrowed;

        public BoundExpression ResolveValue(MemberPatternPathSyntax path, TypeSymbol target)
        {
            ValueTarget = target;
            return Value ?? throw new InvalidOperationException();
        }

        public TypeSymbol? OperandType { get; set; }
        public List<ExpressionSyntax> Operands { get; } = [];

        public BoundExpression BindCondition(ExpressionSyntax syntax) => new BoundTypeExpression(Input);

        public BoundExpression BindOperand(ExpressionSyntax syntax)
        {
            Operands.Add(syntax);
            return new BoundTypeExpression(OperandType ?? Input);
        }

        public SyntaxKind AmbientKeyword { get; set; }
        public PositionalPatternServices Positional => this;
        public List<(TypeSymbol Input, TypeSymbol Declared)> Mismatches { get; } = [];
        public Dictionary<VariableDesignationSyntax, BoundDesignator> Cached { get; } = [];
        public TypeSymbol ResolveAnnotation(TypeSyntax syntax) => Narrowed;
        public bool PatternMatches(TypeSymbol input, TypeSymbol declared) => Compatible;
        public void ReportMismatch(TypeSymbol input, TypeSymbol declared, Location location) => Mismatches.Add((input, declared));
        public void CacheDesignation(VariableDesignationSyntax syntax, BoundDesignator designator) => Cached[syntax] = designator;

        public List<(string Name, bool Mutable, TypeSymbol Type)> Captures { get; } = [];

        public BoundDesignator Capture(SyntaxNode syntax, string name, bool mutable, TypeSymbol type)
        {
            Captures.Add((name, mutable, type));
            return new BoundDiscardDesignator(type);
        }

        public Dictionary<string, Symbol[]> Available { get; } = [];
        public List<(TypeSymbol Receiver, string Name)> Lookups { get; } = [];
        public Symbol? Inaccessible { get; set; }

        public IEnumerable<Symbol> Members(TypeSymbol receiver, string name)
        {
            Lookups.Add((receiver, name));
            return Available.TryGetValue(name, out var members) ? members : [];
        }

        public bool CanRead(Symbol member, Location location) => !ReferenceEquals(member, Inaccessible);

        public UnionCasePatternServices UnionCases => this;
        public Symbol? ContainingSymbol => null;
        public TypeSymbol ObjectType => Input;
        public TypeSymbol UnitType => throw new InvalidOperationException();
        public TypeSymbol? Qualifier { get; set; }
        public int QualifierBindings { get; private set; }
        public int TypeBindings { get; private set; }
        public List<(string, int?)> CaseLookups { get; } = [];

        public bool HasCase(string name, int? arity)
        {
            CaseLookups.Add((name, arity));
            return false;
        }

        public BoundExpression BindType(TypeSyntax syntax)
        {
            if (syntax is IdentifierNameSyntax { Identifier.ValueText: "Library" })
            {
                QualifierBindings++;
                return Qualifier is null
                    ? new BoundNamespaceExpression(Make<NamespaceSymbol>(SymbolKind.Namespace, "Library"))
                    : new BoundTypeExpression(Qualifier);
            }

            TypeBindings++;
            return new BoundTypeExpression(Narrowed);
        }

        public IEnumerable<NamedTypeSymbol> Candidates(string name) => [Narrowed];
        public TypeSymbol ResolveMemberType(TypeSyntax syntax) => Narrowed;

        public Symbol ErrorSymbol => ErrorType;
        public bool CanMatch(TypeSymbol input, TypeSymbol target) => Compatible;
        public TypeSymbol ErrorType { get; } = Named("A", "Example.Error");
        public TypeSymbol Input { get; } = Named("A", "Example.Input");
        public NamedTypeSymbol Narrowed { get; } = Named("A", "Example.Narrowed");
        public List<(TypeSymbol? Type, bool Designation, BoundPattern Pattern)> Elements { get; } = [];

        public int Designations { get; private set; }
        public TypeSymbol? Whole { get; private set; }
        public MethodSymbol? Selected { get; set; }
        public ImmutableArray<TypeSymbol> Types { get; set; }
        public (string? name, TypeSymbol type)[] Fields { get; private set; } = [];
        public List<TypeSymbol?> Arguments { get; } = [];
        public List<(bool Mutable, bool Assignment)> Variables { get; } = [];

        public MethodSymbol? FindMethod(TypeSymbol input, int count) => Selected;
        public ImmutableArray<TypeSymbol> GetElementTypes(TypeSymbol input) => Types;
        public string DisplayType(TypeSymbol input) => input.Name;

        public TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements)
        {
            Fields = elements;
            return Narrowed;
        }

        public virtual BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        {
            Arguments.Add(expected);
            return new BoundDiscardPattern(expected ?? ErrorType);
        }

        public BoundPattern BindVariable(VariableDesignationSyntax syntax, TypeSymbol? expected, bool isMutable, bool assignment)
        {
            Variables.Add((isMutable, assignment));
            return new BoundDiscardPattern(expected ?? ErrorType);
        }

        public MethodSymbol[] Instances { get; set; } = [];
        public MethodSymbol[] Extensions { get; set; } = [];
        public bool Compatible { get; set; } = true;
        public int ExtensionSearches { get; private set; }

        public IEnumerable<MethodSymbol> InstanceCandidates(TypeSymbol input) => Instances;

        public IEnumerable<MethodSymbol> ExtensionCandidates(TypeSymbol input)
        {
            ExtensionSearches++;
            return Extensions;
        }

        public bool AcceptsReceiver(TypeSymbol receiver, TypeSymbol input)
        {
            Assert.Same(Narrowed, receiver);
            Assert.Same(Input, input);
            return Compatible;
        }

        public MethodSymbol Method(bool extension, int count = 3)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
            var unit = Named("A", "Example.Unit");
            Set(unit, "get_SpecialType", SpecialType.System_Unit);
            Set(method, "get_ReturnType", unit);
            Set(method, "get_MethodKind", MethodKind.Ordinary);
            Set(method, "get_IsStatic", extension);
            Set(method, "get_IsExtensionMethod", extension);
            Set(method, "get_ContainingType", extension ? Input : Narrowed);
            var parameters = ImmutableArray.CreateBuilder<ParameterSymbol>();
            if (extension)
                parameters.Add(Parameter("receiver", Narrowed));
            foreach (var name in new[] { "A", "B", "C" }.Take(count))
                parameters.Add(Parameter(name, Named("A", "Example." + name)));
            Set(method, "get_Parameters", parameters.ToImmutable());
            return method;
        }

        private static ParameterSymbol Parameter(string name, TypeSymbol type)
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
            Set(parameter, "get_Type", type);
            Set(parameter, "get_RefKind", name == "receiver" ? RefKind.None : RefKind.Out);
            return parameter;
        }

        public TypeSymbol AccessibleType(TypeSymbol type, Location location) => type;

        public BoundPattern BindElement(PositionalPatternElementSyntax element, TypeSymbol? type,
            SyntaxKind? keyword, bool bindDesignation)
        {
            var pattern = new BoundDiscardPattern(type ?? ErrorType);
            Elements.Add((type, bindDesignation, pattern));
            return pattern;
        }

        public BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        {
            Designations++;
            Whole = type;
            return OmitDesignation ? null : new BoundDiscardDesignator(type);
        }
    }
}
