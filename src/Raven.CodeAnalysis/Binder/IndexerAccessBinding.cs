using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IndexerAccessServices : ImplicitIndexServices
{
    Compilation Compilation { get; }
    DiagnosticBag Diagnostics { get; }
    BoundExpression ConvertReceiver(BoundExpression receiver, TypeSymbol type, SyntaxNode syntax);
}

internal static class IndexerAccessBinding
{
    internal static BoundExpression Read(IndexerAccessServices host, BoundExpression receiver, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node)
    {
        var type = receiver.Type!;
        var resolution = ImplicitIndexBinding.Resolve(host, type, arguments, syntax, setter: false, getter: false);
        if (resolution.Indexer is { } indexer)
            return Access(host, receiver, resolution, indexer, node);
        if (resolution.Ambiguous)
            return new BoundErrorExpression(host.Compilation.ErrorTypeSymbol, null, BoundExpressionReason.Ambiguous);

        ReportFailure(host.Diagnostics, type, arguments, resolution.Rejected, node.GetLocation());
        return new BoundErrorExpression(type, null, BoundExpressionReason.NotFound);
    }

    internal static BoundIndexerAccessExpression Access(IndexerAccessServices host, BoundExpression receiver,
        IndexerResolution resolution, PropertySymbol indexer, SyntaxNode syntax)
    {
        var originalType = receiver.Type!;
        if (indexer.IsExtensionProperty)
        {
            var accessor = (indexer.GetMethod ?? indexer.SetMethod)!;
            receiver = host.ConvertReceiver(receiver, accessor.Parameters[0].Type, syntax);
        }
        return ImplicitIndexBinding.Access(host, receiver, originalType, resolution, indexer, syntax);
    }

    internal static void Ambiguous(DiagnosticBag diagnostics, PropertySymbol first, PropertySymbol second, bool setter,
        SeparatedSyntaxList<ArgumentSyntax> syntax)
    {
        diagnostics.ReportCallIsAmbiguous(Describe(first, setter), Describe(second, setter),
            syntax.Count > 0 ? syntax[0].GetLocation() : Location.None);
    }

    private static string Describe(PropertySymbol property, bool setter)
    {
        var accessor = setter ? property.SetMethod ?? property.GetMethod : property.GetMethod;
        var owner = accessor?.ContainingType ?? property.ContainingType;
        var parameters = string.Join(", ", property.Parameters.Select(static p => Display(p.Type)));
        return owner is null ? $"self[{parameters}]" : $"{Display(owner)}.self[{parameters}]";
    }

    private static void ReportFailure(DiagnosticBag diagnostics, TypeSymbol receiver, BoundExpression[] arguments,
        IReadOnlyList<PropertySymbol>? candidates, Location location)
    {
        if (candidates is null || candidates.Count == 0)
        {
            diagnostics.ReportCannotApplyIndexingWithToAnExpressionOfType(Display(receiver), location);
            return;
        }

        var supplied = arguments.Length == 0 ? "no arguments" :
            string.Join(", ", arguments.Select(static argument => argument.Type is { } type ? Display(type) : "unknown"));
        var available = string.Join("; ", candidates.Select(Parameters).Distinct(StringComparer.Ordinal));
        diagnostics.ReportNoMatchingIndexer(Display(receiver), supplied, available, location);
    }

    private static string Parameters(PropertySymbol indexer)
    {
        var parameters = indexer.Parameters;
        if (parameters.Length == 0)
            return "none";
        if (parameters.Length == 1)
            return $"'{Display(parameters[0].Type)}'";
        return "(" + string.Join(", ", parameters.Select(static p => $"'{Display(p.Type)}'")) + ")";
    }

    private static string Display(TypeSymbol type) =>
        type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
