using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface ElementAccessServices
{
    TypeSymbol ObjectType { get; }
    BoundExpression BindIndex(ExpressionSyntax syntax);
    BoundIndexerAccessExpression? ReadIndexer(BoundExpression receiver, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node);
    TypeSymbol RangeType { get; }
    BoundExpression ConvertRange(BoundExpression range, TypeSymbol type, ExpressionSyntax syntax);
    MethodSymbol? ArraySlice(ArrayTypeSymbol array, TypeSymbol rangeType);
    RuntimeRangeSliceMembers? RuntimeSlice(TypeSymbol receiver, TypeSymbol range);
    LocalSymbol SliceTemp(TypeSymbol type, SyntaxNode syntax);
}

internal static class ElementAccessBinding
{
    internal static (BoundExpression[] Values, BoundErrorExpression? Error) Arguments(ElementAccessServices services,
        BoundExpression receiver, SeparatedSyntaxList<ArgumentSyntax> arguments)
    {
        var count = arguments.Count;
        var values = new BoundExpression[count];
        var error = receiver as BoundErrorExpression;
        // Bind all indices for diagnostics, retaining the first error in source order.
        for (var i = 0; i < count; i++)
        {
            var value = services.BindIndex(arguments[i].Expression);
            values[i] = value;
            error ??= value as BoundErrorExpression;
        }
        return (values, error);
    }

    internal static BoundExpression Read(ElementAccessServices services, DiagnosticBag diagnostics,
        BoundExpression receiver, BracketedArgumentListSyntax list, SyntaxNode syntax)
    {
        var arguments = list.Arguments;
        var (values, error) = Arguments(services, receiver, arguments);
        if (error is not null)
            return error;

        if (receiver.Type is not { } type)
        {
            diagnostics.ReportInvalidInvocation(syntax.GetLocation());
            return new BoundErrorExpression(services.ObjectType, null, BoundExpressionReason.NotFound);
        }

        if (type is ArrayTypeSymbol array)
        {
            if (values.Length == 1 && IndexMetadataName(values[0].Type) == "System.Range")
            {
                var rangeSyntax = arguments[0].Expression;
                if (array.Rank != 1)
                    return Invalid(diagnostics, array, rangeSyntax);
                var expected = services.RangeType;
                var range = services.ConvertRange(values[0], expected, rangeSyntax);
                if (range is BoundErrorExpression)
                    return range;
                var slice = services.ArraySlice(array, expected);
                return slice is null ? Invalid(diagnostics, array, rangeSyntax)
                    : new BoundInvocationExpression(slice, [receiver, range]);
            }
            if (Validate(diagnostics, array, values, syntax, write: false) is { } invalid)
                return invalid;
            return new BoundArrayAccessExpression(receiver, values, array.ElementType);
        }

        if (values.Length == 1 && values[0].Type is { } rangeType && IndexMetadataName(rangeType) == "System.Range")
        {
            var members = services.RuntimeSlice(type, rangeType);
            if (members is not null)
                return Slice(services, receiver, type, values[0], rangeType, syntax, members);
            if (type.SpecialType == SpecialType.System_String)
                return Invalid(diagnostics, type, syntax);
        }

        var access = services.ReadIndexer(receiver, values, arguments, syntax);
        if (access is null)
            return new BoundErrorExpression(type, null, BoundExpressionReason.NotFound);
        return ByRefElement(access.Indexer) is { } element ? new BoundDereferenceExpression(access, element) : access;
    }

    internal static BoundErrorExpression? Validate(DiagnosticBag diagnostics, ArrayTypeSymbol array,
        BoundExpression[] values, SyntaxNode syntax, bool write)
    {
        var rank = array.Rank;
        if (rank != values.Length)
            return Invalid(diagnostics, array, syntax);

        // A single range read has already been dispatched to the target's slice implementation.
        if (rank == 1 && !write)
            return null;
        foreach (var value in values)
        {
            var metadataName = IndexMetadataName(value.Type);
            if (metadataName == "System.Range")
            {
                if (!write)
                    return Invalid(diagnostics, array, syntax);
                diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(syntax.GetLocation());
                return new BoundErrorExpression(array, null, BoundExpressionReason.NotFound);
            }
            if (rank != 1 && (value is BoundIndexExpression || metadataName == "System.Index"))
                return Invalid(diagnostics, array, syntax);
        }
        return null;
    }

    private static string? IndexMetadataName(TypeSymbol? type)
        => (type as NamedTypeSymbol)?.ToFullyQualifiedMetadataName();

    private static BoundErrorExpression Invalid(DiagnosticBag diagnostics, TypeSymbol type, SyntaxNode syntax)
    {
        diagnostics.ReportCannotApplyIndexingWithToAnExpressionOfType(
            type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return new BoundErrorExpression(type, null, BoundExpressionReason.NotFound);
    }

    internal static TypeSymbol? ByRefElement(PropertySymbol indexer)
    {
        var type = indexer.Type;
        if ((type is NullableTypeSymbol nullable ? nullable.UnderlyingType : type) is not RefTypeSymbol reference)
            return null;
        var result = indexer.GetMethod?.ReturnType;
        if (result is NullableTypeSymbol wrapper)
            result = wrapper.UnderlyingType;
        return result is RefTypeSymbol returned ? returned.ElementType : result ?? reference.ElementType;
    }

    // Method.IsReadOnly describes the receiver, not the returned reference.
    internal static bool IsReadOnlyReference(PropertySymbol indexer)
    {
        if (indexer.GetMethod is { } getter)
            foreach (var attribute in getter.GetReturnTypeAttributes())
                if (attribute.AttributeClass?.ToFullyQualifiedMetadataName() == "System.Runtime.CompilerServices.IsReadOnlyAttribute")
                    return true;
        return false;
    }

    private static BoundExpression Slice(ElementAccessServices services, BoundExpression receiver, TypeSymbol type,
        BoundExpression range, TypeSymbol rangeType, SyntaxNode syntax, RuntimeRangeSliceMembers members)
    {
        var address = type.IsValueType;
        var input = new BoundLocalAccess(services.SliceTemp(type, syntax));
        var bounds = new BoundLocalAccess(services.SliceTemp(rangeType, syntax));
        var length = new BoundInvocationExpression(members.GetLength, [], input, requiresReceiverAddress: address);
        var compute = new BoundInvocationExpression(members.GetOffsetAndLength, [length], bounds);
        var offsets = new BoundLocalAccess(services.SliceTemp(compute.Type ?? members.GetOffsetAndLength.ReturnType, syntax));
        var result = new BoundInvocationExpression(members.Slice,
            [new BoundFieldAccess(offsets, members.Offset), new BoundFieldAccess(offsets, members.Length)], input,
            requiresReceiverAddress: address);
        var statements = ImmutableArray.Create<BoundStatement>(Declare(input, receiver), Declare(bounds, range),
            Declare(offsets, compute), new BoundExpressionStatement(result));
        return new BoundBlockExpression(statements, result.Type ?? members.Slice.ReturnType);
    }

    private static BoundLocalDeclarationStatement Declare(BoundLocalAccess access, BoundExpression value)
        => new([new BoundVariableDeclarator(access.Local, value)]);
}
