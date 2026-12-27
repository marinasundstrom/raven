using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ConditionalChainBindingTests
{
    [Theory]
    [InlineData("x?.Read()[0].Name", "guard Read call,invoke,index,member Name")]
    [InlineData("x?[0].Read()", "guard index,member Read call,invoke")]
    [InlineData("x?(1).Name", "invoke,member Name")]
    [InlineData("x?.Child.Read()", "guard Child,member Read call,invoke")]
    public void GuardAndMethodPreferenceApplyOnlyToTheirOwnLink(string expression, string expected)
    {
        var host = new Services();
        var syntax = Parse(expression);
        var input = new BoundTypeExpression(host.Type);
        var result = ConditionalChainBinding.Bind(host, host.Diagnostics, syntax.WhenNotNull, input, host.Type);

        Assert.True(host.Diagnostics.IsEmpty);
        Assert.Equal(expected, string.Join(",", host.Calls));
        Assert.Same(input, host.FirstReceiver);
        Assert.Same(result, host.Cached[syntax.WhenNotNull]);
        Assert.Equal(host.Calls.Count + (expression.StartsWith("x?(") ? 1 : 0), host.Cached.Count);
    }

    [Theory]
    [InlineData("x?.Count()", "RAV1955")]
    [InlineData("x?[1]()", "RAV0030")]
    public void InvalidInvocationReportsOnceAndCachesError(string expression, string expected)
    {
        var host = new Services { Callable = false };
        var syntax = Parse(expression);
        var result = ConditionalChainBinding.Bind(host, host.Diagnostics, syntax.WhenNotNull,
            new BoundTypeExpression(host.Type), host.Type);

        Assert.IsType<BoundErrorExpression>(result);
        Assert.Same(result, host.Cached[syntax.WhenNotNull]);
        Assert.Equal(expected, Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.DoesNotContain("invoke", host.Calls);
    }

    [Fact]
    public void TargetWithoutValueTypeReportsMemberDiagnostic()
    {
        var host = new Services
        {
            MemberResult = new BoundNamespaceExpression(Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested"))
        };
        var syntax = Parse("x?.Nested()");
        var result = ConditionalChainBinding.Bind(host, host.Diagnostics, syntax.WhenNotNull,
            new BoundTypeExpression(host.Type), host.Type);

        Assert.IsType<BoundErrorExpression>(result);
        Assert.Equal("RAV1955", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.DoesNotContain("invoke", host.Calls);
    }

    [Theory]
    [InlineData(SyntaxKind.EqualsToken)]
    [InlineData(SyntaxKind.PlusEqualsToken)]
    public void GuardAndAssignmentShareTheCapturedReceiver(SyntaxKind op)
    {
        var host = new Services();
        var syntax = Parse("x?.Value");
        var receiver = new BoundTypeExpression(host.Type);
        var result = ConditionalChainBinding.Assign(host, host.Diagnostics, syntax, receiver, syntax.Expression, syntax, op);

        Assert.True(host.Diagnostics.IsEmpty);
        Assert.Same(host.FirstReceiver, host.Guarded);
        Assert.IsType<BoundLocalAccess>(host.Guarded);
        Assert.Equal(op, host.Operator);
        Assert.Same(host.UnitType, result.Type);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NullableAssignmentRejectsValueCopiesAndNarrowsReferenceReceiver(bool valueType)
    {
        var host = new Services();
        Set(host.Type, "get_IsValueType", valueType);
        Set(host.Type, "get_IsReferenceType", !valueType);
        Set(host.Type, "get_BaseType", null);
        var syntax = Parse("x?.Value");
        var receiver = new BoundTypeExpression(host.Type.GetNullableType());
        var result = ConditionalChainBinding.Assign(host, host.Diagnostics, syntax, receiver, syntax.Expression,
            syntax, SyntaxKind.EqualsToken);

        if (valueType)
        {
            Assert.IsType<BoundErrorExpression>(result);
            Assert.Equal("RAV0131", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
            Assert.Empty(host.Calls);
            Assert.Null(host.Operator);
            return;
        }

        Assert.True(host.Diagnostics.IsEmpty);
        var narrowed = Assert.IsType<BoundConversionExpression>(host.FirstReceiver);
        Assert.Same(host.Type, narrowed.Type);
        Assert.Same(host.Guarded, narrowed.Expression);
        Assert.True(narrowed.Conversion.IsLifted);
        Assert.True(narrowed.Conversion.IsReference);
    }

    [Fact]
    public void FailedTargetSkipsAssignmentAndGuard()
    {
        var host = new Services();
        host.MemberResult = new BoundErrorExpression(host.ErrorType);
        var syntax = Parse("x?.Missing");
        var result = ConditionalChainBinding.Assign(host, host.Diagnostics, syntax, new BoundTypeExpression(host.Type),
            syntax.Expression, syntax, SyntaxKind.EqualsToken);
        Assert.IsType<BoundErrorExpression>(result);
        Assert.Null(host.Guarded);
        Assert.Null(host.Operator);
        Assert.Same(result, host.Cached[syntax.WhenNotNull]);
    }

    private static ConditionalAccessExpressionSyntax Parse(string expression) =>
        SyntaxTree.ParseText("let y = " + expression).GetRoot().DescendantNodes().OfType<ConditionalAccessExpressionSyntax>().Single();

    private sealed class Services : ConditionalChainServices
    {
        public Services()
        {
            Set(Type, "get_IsNullable", false);
            Set(Delegate, "get_IsNullable", false);
        }

        public NamedTypeSymbol Type { get; } = Named("A", "Input");
        private TypeSymbol Delegate { get; } = Make<TypeSymbol>(SymbolKind.Type, "Action", TypeKind.Delegate);
        public DiagnosticBag Diagnostics { get; } = new();
        public Dictionary<ExpressionSyntax, BoundExpression> Cached { get; } = new();
        public List<string> Calls { get; } = [];
        public BoundExpression? FirstReceiver { get; private set; }
        public BoundExpression? Guarded { get; private set; }
        public SyntaxKind? Operator { get; private set; }
        public bool Callable { get; init; } = true;
        public BoundExpression? MemberResult { get; set; }
        public TypeSymbol ErrorType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public TypeSymbol UnitType { get; } = Named("A", "Unit");
        public NamedTypeSymbol? CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right) => null;
        public NamedTypeSymbol? EnclosingCarrier => throw new InvalidOperationException();
        public PropagationInfo? Resolve(NamedTypeSymbol carrier) => null;
        public Conversion Classify(TypeSymbol source, TypeSymbol target) => throw new InvalidOperationException();
        public BoundExpression UnwrapFailure() => throw new InvalidOperationException();
        public BoundExpression EventReceiver(EventSymbol symbol, BoundMemberAccessExpression access, ExpressionSyntax syntax)
            => throw new InvalidOperationException();

        public LocalSymbol Temp(string name, TypeSymbol type, SyntaxNode syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        public BoundExpression BindContinuation(ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup)
            => ConditionalChainBinding.Bind(this, Diagnostics, syntax, receiver, lookup);

        public BoundExpression Member(BoundExpression receiver, SimpleNameSyntax name, bool preferMethods, bool conditional, TypeSymbol? lookup)
        {
            FirstReceiver ??= receiver;
            Assert.Same(conditional ? Type : null, lookup);
            Calls.Add((conditional ? "guard " : "member ") + name.Identifier.ValueText + (preferMethods ? " call" : ""));
            return MemberResult ?? new BoundTypeExpression(Callable && preferMethods ? Delegate : Type);
        }

        public BoundExpression Pointer(BoundExpression receiver, MemberAccessExpressionSyntax member, bool preferMethods)
            => throw new InvalidOperationException();

        public BoundExpression Element(BoundExpression receiver, BracketedArgumentListSyntax arguments, ExpressionSyntax syntax, bool conditional)
        {
            FirstReceiver ??= receiver;
            Calls.Add(conditional ? "guard index" : "index");
            return new BoundTypeExpression(Type);
        }

        public BoundExpression Invoke(BoundExpression target, InvocationExpressionSyntax syntax)
        {
            FirstReceiver ??= target;
            Calls.Add("invoke");
            return new BoundTypeExpression(Type);
        }

        public void Cache(ExpressionSyntax syntax, BoundExpression result) => Cached.Add(syntax, result);

        public BoundExpression HasValue(BoundExpression receiver)
        {
            Guarded = receiver;
            return new BoundTypeExpression(Type);
        }

        public BoundExpression Assign(BoundExpression target, ExpressionSyntax right, SyntaxNode node,
            ConditionalAccessExpressionSyntax left, SyntaxKind op)
        {
            Assert.Same(Cached[left.WhenNotNull], target);
            Operator = op;
            return new BoundTypeExpression(Type);
        }
    }
}
