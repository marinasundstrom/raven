using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ElementAccessServices, IndexerOverloadServices
{
    private BoundExpression BindElementAccessExpression(ElementAccessExpressionSyntax syntax)
    {
        var receiver = BindExpression(syntax.Expression);
        return BindElementAccessExpression(receiver, syntax.ArgumentList, syntax, suppressNullWarning: false);
    }

    private BoundExpression BindElementAccessExpression(
        BoundExpression receiver,
        BracketedArgumentListSyntax argumentList,
        SyntaxNode syntax,
        bool suppressNullWarning)
    {
        if (!suppressNullWarning)
            ReportNullableValueMemberAccess(receiver, syntax);

        return ElementAccessBinding.Read(this, _diagnostics, receiver, argumentList, syntax);
    }

    TypeSymbol ElementAccessServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    BoundExpression ElementAccessServices.BindIndex(ExpressionSyntax syntax) => BindExpression(syntax);

    BoundExpression ElementAccessServices.ReadIndexer(BoundExpression receiver, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node) =>
        IndexerAccessBinding.Read(this, receiver, arguments, syntax, node);

    TypeSymbol ElementAccessServices.RangeType => GetRangeType();

    BoundExpression ElementAccessServices.ConvertRange(BoundExpression range, TypeSymbol type, ExpressionSyntax syntax)
        => ConvertRangeOperand(range, type, syntax);

    MethodSymbol? ElementAccessServices.ArraySlice(ArrayTypeSymbol array, TypeSymbol rangeType)
        => Compilation.ResolveArraySliceMethod(array, rangeType);

    Targets.RuntimeRangeSliceMembers? ElementAccessServices.RuntimeSlice(TypeSymbol receiver, TypeSymbol range)
        => receiver.SpecialType == SpecialType.System_String
            ? Compilation.ResolveStringSliceMembers(range)
            : Compilation.ResolveSpanSliceMembers(receiver, range);

    LocalSymbol ElementAccessServices.SliceTemp(TypeSymbol type, SyntaxNode syntax) => CreateTempLocal("slice", type, syntax);

    BoundExpression IndexerAccessServices.ConvertReceiver(BoundExpression receiver, TypeSymbol type, SyntaxNode syntax) =>
        ApplyConversion(receiver, type, Compilation.ClassifyConversion(receiver.Type!, type), syntax);

    List<PropertySymbol> IndexerOverloadServices.InstanceCandidates(TypeSymbol type, bool setter, bool getter) =>
        IndexerCandidateLookup.Instance(this, type, setter, getter);

    void IndexerOverloadServices.AppendExtensions(List<PropertySymbol> candidates, TypeSymbol type, bool setter, bool getter)
    {
        foreach (var property in LookupExtensionProperties("Item", type))
        {
            if (IndexerCandidateLookup.Extension(this, property, setter, getter))
                candidates.Add(property);
        }
    }

    bool IndexerOverloadServices.AcceptsArray(TypeSymbol type, BoundExpression argument) =>
        argument.Type is { } source && IsAssignable(type, source, out _);

    BoundExpression? IndexerOverloadServices.ConvertArgument(BoundExpression argument, TypeSymbol type,
        ExpressionSyntax syntax, bool expanded, out bool identity)
    {
        identity = true;
        if (!expanded && (type.TypeKind == TypeKind.Error || !ShouldAttemptConversion(argument)))
            return argument;
        var bound = BindLambdaToDelegateIfNeeded(argument, type);
        if (bound.Type is not { } source || !IsAssignable(type, source, out var conversion))
            return null;
        identity = conversion.IsIdentity;
        return ApplyConversion(bound, type, conversion, syntax);
    }

    void IndexerOverloadServices.Ambiguous(PropertySymbol first, PropertySymbol second, bool setter,
        SeparatedSyntaxList<ArgumentSyntax> syntax) =>
        IndexerAccessBinding.Ambiguous(_diagnostics, first, second, setter, syntax);
}
