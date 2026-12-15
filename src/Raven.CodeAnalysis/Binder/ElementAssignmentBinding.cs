using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ElementAssignmentServices : ElementAccessServices, ImplicitIndexServices
{
    BoundNodeFactory Factory { get; }
    TypeSymbol ErrorType { get; }
    BoundExpression? InstanceAssignment(BoundArrayAccessExpression access, ExpressionSyntax right,
        ElementAccessExpressionSyntax syntax, SyntaxKind op);
    BoundExpression Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary);
    BoundExpression Value(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax);
    BoundIndexerAccessExpression Access(BoundExpression receiver, IndexerResolution resolution,
        PropertySymbol indexer, SyntaxNode syntax);
}

internal static class ElementAssignmentBinding
{
    internal static BoundExpression Bind(ElementAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression receiver, ElementAccessExpressionSyntax syntax, ExpressionSyntax right, SyntaxNode node,
        SyntaxKind op, SyntaxKind binary, BoundExpression? supplied)
    {
        var arguments = syntax.ArgumentList.Arguments;
        var (values, error) = ElementAccessBinding.Arguments(host, receiver, arguments);
        if (error is not null)
            return error;
        if (receiver.Type is not { } type)
            return Invalid(host, diagnostics, node);
        var compound = binary != SyntaxKind.None;
        if (type is ArrayTypeSymbol array)
        {
            if (ElementAccessBinding.Validate(diagnostics, array, values, syntax, write: true) is { } invalid)
                return invalid;
            var access = new BoundArrayAccessExpression(receiver, values, array.ElementType);
            if (compound && host.InstanceAssignment(access, right, syntax, op) is { } result)
                return result;
            return ArrayStore(host, access, right, binary, supplied);
        }

        var resolution = ImplicitIndexBinding.Resolve(host, type, values, arguments, true, compound);
        if (resolution.Indexer is null && !resolution.Ambiguous && !compound)
            resolution = ImplicitIndexBinding.Resolve(host, type, values, arguments, false, false);
        if (resolution.Ambiguous)
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);
        if (resolution.Indexer is not { } indexer)
            return Invalid(host, diagnostics, node);
        var target = host.Access(receiver, resolution, indexer, syntax);
        return IndexerStore(host, diagnostics, target, right, node, binary, supplied);
    }

    private static BoundErrorExpression Invalid(ElementAssignmentServices host, DiagnosticBag diagnostics, SyntaxNode node)
    {
        diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.NotFound);
    }

    internal static BoundExpression ArrayStore(ElementAssignmentServices host, BoundArrayAccessExpression access,
        ExpressionSyntax syntax, SyntaxKind binary, BoundExpression? supplied)
    {
        var type = access.ElementType;
        var right = supplied ?? host.Right(syntax, type, binary);
        if (right is BoundErrorExpression)
            return right;
        var value = host.Value(access, right, type, binary, syntax);
        return value is BoundErrorExpression ? value : host.Factory.CreateArrayAssignmentExpression(access, value);
    }

    internal static BoundExpression IndexerStore(ElementAssignmentServices host, DiagnosticBag diagnostics,
        BoundIndexerAccessExpression access, ExpressionSyntax syntax, SyntaxNode node, SyntaxKind binary, BoundExpression? supplied)
    {
        var property = access.Indexer;
        if (ElementAccessBinding.ByRefElement(property) is { } type)
        {
            if (ElementAccessBinding.IsReadOnlyReference(property))
                return Invalid(host, diagnostics, node);
            var operand = supplied ?? host.Right(syntax, type, binary);
            return operand is BoundErrorExpression ? operand : ReferenceStore(host, access, type, operand, binary, syntax);
        }
        if (!IndexerCandidateLookup.Writable(host, property))
            return Invalid(host, diagnostics, node);
        var right = supplied ?? host.Right(syntax, property.Type, binary);
        if (right is BoundErrorExpression)
            return right;
        if (binary != SyntaxKind.None && property.IsExtensionProperty && !access.Captures.Any())
            return ExtensionStore(host, access, right, binary, syntax);
        var value = host.Value(access, right, property.Type, binary, syntax);
        return value is BoundErrorExpression ? value : host.Factory.CreateIndexerAssignmentExpression(access, value);
    }

    private static BoundExpression ReferenceStore(ElementAssignmentServices host, BoundIndexerAccessExpression access,
        TypeSymbol type, BoundExpression right, SyntaxKind binary, ExpressionSyntax syntax)
    {
        if (binary == SyntaxKind.None)
        {
            var converted = host.Value(access, right, type, binary, syntax);
            return converted is BoundErrorExpression ? converted : host.Factory.CreateByRefAssignmentExpression(access, type, converted);
        }
        // Capture the returned reference itself. Repeating the getter can select different storage.
        var local = host.IndexTemp(access.Indexer.Type, syntax);
        var reference = new BoundLocalAccess(local);
        var value = host.Value(new BoundDereferenceExpression(reference, type), right, type, binary, syntax);
        if (value is BoundErrorExpression)
            return value;
        var store = host.Factory.CreateByRefAssignmentExpression(reference, type, value);
        var statements = ImmutableArray.Create<BoundStatement>(
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, access)]), new BoundExpressionStatement(store));
        return new BoundBlockExpression(statements, store.UnitType);
    }

    private static BoundExpression ExtensionStore(ElementAssignmentServices host, BoundIndexerAccessExpression access,
        BoundExpression right, SyntaxKind binary, ExpressionSyntax syntax)
    {
        var statements = new List<BoundStatement>();
        var receiver = Capture(host, statements, access.Receiver, syntax);
        var arguments = new List<BoundExpression>();
        foreach (var argument in access.Arguments)
            arguments.Add(Capture(host, statements, argument, syntax));
        var target = new BoundIndexerAccessExpression(receiver, arguments, access.Indexer);
        var value = host.Value(target, right, access.Indexer.Type, binary, syntax);
        if (value is BoundErrorExpression)
            return value;
        var store = host.Factory.CreateIndexerAssignmentExpression(target, value);
        statements.Add(new BoundExpressionStatement(store));
        return new BoundBlockExpression(statements, store.UnitType);
    }

    private static BoundLocalAccess Capture(ElementAssignmentServices host, List<BoundStatement> statements,
        BoundExpression value, ExpressionSyntax syntax)
    {
        var local = host.IndexTemp(value.Type ?? host.ErrorType, syntax);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        return new BoundLocalAccess(local);
    }
}
