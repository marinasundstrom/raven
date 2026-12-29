using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class MutationBindingTests
{
    private readonly Services _services = new();
    private readonly SyntaxNode _syntax = SyntaxFactory.IdentifierName("value");

    [Fact]
    public void DeconstructionPreservesSelfAsTheFieldReceiver()
    {
        var type = Named("A", "Example.Container");
        Set(type, "get_IsReferenceType", true);
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_Type", type);
        var receiver = new BoundSelfExpression(type);
        var assignment = new BoundFieldAssignmentExpression(receiver, field, Literal(type), type);
        var captures = new List<BoundStatement>();

        var store = MutationBinding.CaptureAssignment(_services, assignment, _syntax, captures);

        Assert.Same(receiver, Assert.IsType<BoundFieldAssignmentExpression>(store).Receiver);
        Assert.Empty(captures);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ArrayLocationCapturesReceiverBeforeDistinctIndices(bool coalescing)
    {
        var receiverType = Named("A", "Example.Array");
        var indexType = Named("A", "Example.Index");
        var receiver = Literal(receiverType);
        var access = new BoundArrayAccessExpression(receiver, [Literal(indexType), Literal(indexType)], indexType);
        var assignment = new BoundArrayAssignmentExpression(access, Literal(indexType), indexType);
        var result = coalescing
            ? MutationBinding.GuardNullCoalescingAssignment(_services, assignment, _syntax)
            : MutationBinding.Stabilize(_services, assignment, access, _syntax);

        Assert.Same(assignment.Type, result.Type);
        Assert.Equal<TypeSymbol>([receiverType, indexType, indexType], _services.Captures);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FieldCapturesReferenceReceiverButPreservesValueStorage(bool reference)
    {
        var type = Named("A", "Example.Container");
        Set(type, "get_IsReferenceType", reference);
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_Type", type);
        var receiver = Literal(type);
        var assignment = new BoundFieldAssignmentExpression(receiver, field, Literal(type), type);
        var result = MutationBinding.GuardNullCoalescingAssignment(_services, assignment, _syntax);

        Assert.Same(assignment.Type, result.Type);
        Assert.Equal(reference ? 1 : 0, _services.Captures.Count);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndexerReusesExistingCaptures(bool captured)
    {
        var type = Named("A", "Example.Container");
        Set(type, "get_IsReferenceType", true);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(property, "get_Type", type);
        var receiver = Literal(type);
        var index = Literal(type);
        var access = new BoundIndexerAccessExpression(receiver, [index], property,
            captured ? [new BoundExpressionStatement(Literal(type))] : []);
        var assignment = new BoundIndexerAssignmentExpression(access, Literal(type), type);
        var result = MutationBinding.GuardNullCoalescingAssignment(_services, assignment, _syntax);

        Assert.Same(type, result.Type);
        Assert.Equal(captured ? 0 : 2, _services.Captures.Count);
    }

    [Fact]
    public void ReplacingConvertedValuePreservesTheLocalAndOriginalAssignment()
    {
        var type = Named("A", "Example.Value");
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", type);
        var original = Literal(type);
        var replacement = Literal(type);
        var assignment = new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), original, type);
        var stable = MutationBinding.Stabilize(_services, assignment, assignment.Left, _syntax);
        Assert.Same(assignment, stable);
        Assert.Empty(_services.Captures);

        var store = Assert.IsType<BoundLocalAssignmentExpression>(MutationBinding.ReplaceValue(assignment, replacement));
        Assert.Same(local, store.Local);
        Assert.Same(replacement, store.Right);
        Assert.Same(original, assignment.Right);
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    public void ConditionalRefAssignmentNeedsNoTemporary(RefKind kind)
    {
        var type = Named("A", "Example.Value");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        var assignment = new BoundByRefAssignmentExpression(new BoundParameterAccess(parameter), type, Literal(type), type);
        var block = new BoundBlockExpression([new BoundExpressionStatement(assignment)], type);
        var result = MutationBinding.GuardNullCoalescingAssignment(_services, block, _syntax);
        Assert.Same(type, result.Type);
        Assert.Empty(_services.Captures);
    }

    [Theory]
    [InlineData("field")]
    [InlineData("property")]
    [InlineData("array")]
    public void ExistingTargetBindsSourceValueAndCapturesDestinationOnce(string kind)
    {
        var type = Named("A", "Example.Container");
        Set(type, "get_IsReferenceType", true);
        var source = Named("A", "Example.Source");
        var destination = Named("A", "Example.Destination");
        var syntax = SyntaxFactory.IdentifierName("target");
        var receiver = Literal(type);
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_Type", destination);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_Type", destination);
        var context = new DeconstructionAssignmentContext(_services);
        _services.Store = (target, value) =>
        {
            Assert.Same(syntax, target);
            Assert.Same(source, value.Type);
            var converted = Literal(destination);
            return kind switch
            {
                "field" => new BoundFieldAssignmentExpression(receiver, field, converted, type),
                "property" => new BoundPropertyAssignmentExpression(receiver, property, receiver, converted, type),
                _ => new BoundArrayAssignmentExpression(new BoundArrayAccessExpression(receiver, [Literal(type)], destination), converted, type)
            };
        };

        var pattern = Assert.IsType<BoundDeclarationPattern>(context.BindTarget(syntax, source));
        var designator = Assert.IsType<BoundSingleVariableDesignator>(pattern.Designator);
        Assert.Same(source, designator.Local.Type);
        Assert.Equal<TypeSymbol>([source, destination], _services.Temporaries);
        Assert.Equal(kind == "array" ? 2 : 1, _services.Captures.Count);
        var assignment = new BoundPatternAssignmentExpression(source, pattern, Literal(source), type);
        Assert.Same(type, context.Complete(assignment).Type);
    }

    [Fact]
    public void FailedTargetProducesNoConversionOrWrite()
    {
        var context = new DeconstructionAssignmentContext(_services);
        var type = Named("A", "Example.Value");
        _services.Store = (_, _) => new BoundErrorExpression(_services.ErrorType);
        var pattern = Assert.IsType<BoundDiscardPattern>(context.BindTarget(SyntaxFactory.IdentifierName("invalid"), type));
        Assert.Equal(BoundExpressionReason.UnsupportedOperation, pattern.Reason);
        Assert.Same(_services.ErrorType, pattern.Type);
        Assert.Same(type, Assert.Single(_services.Temporaries));
        Assert.Empty(_services.Captures);
        var assignment = new BoundPatternAssignmentExpression(type, pattern, Literal(type), type);
        Assert.Same(assignment, context.Complete(assignment));
    }

    private static BoundLiteralExpression Literal(TypeSymbol type)
        => new(BoundLiteralExpressionKind.NumericLiteral, 1, type);

    private sealed class Services : DeconstructionAssignmentServices
    {
        public TypeSymbol ErrorType { get; } = Named("A", "Example.Error");
        public List<TypeSymbol> Temporaries { get; } = [];
        public Func<ExpressionSyntax, BoundExpression, BoundExpression> Store { get; set; }
            = (_, _) => throw new InvalidOperationException("Unexpected store");

        public BoundExpression BindStore(ExpressionSyntax syntax, BoundExpression value) => Store(syntax, value);

        public LocalSymbol CreateTemporary(string name, TypeSymbol type, ExpressionSyntax syntax)
        {
            Temporaries.Add(type);
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        public TypeSymbol NullType { get; } = Named("A", "Example.Null");
        public TypeSymbol BooleanType { get; } = Named("A", "Example.Boolean");
        public List<TypeSymbol> Captures { get; } = [];

        public LocalSymbol CreateLocation(TypeSymbol type, SyntaxNode syntax)
        {
            Captures.Add(type);
            var local = Make<LocalSymbol>(SymbolKind.Local, $"location{Captures.Count}");
            Set(local, "get_Type", type);
            return local;
        }
    }
}
