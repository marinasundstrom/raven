using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ArgumentDiagnostics
{
    internal static void ReportSuppressed(DiagnosticBag diagnostics, BoundArgument[] arguments)
    {
        foreach (var argument in arguments)
        {
            if (argument.Expression is BoundFunctionExpression { Unbound: { } unbound })
                unbound.ReportSuppressedDiagnostics(diagnostics);
        }
    }

    internal static bool HasErrors(DiagnosticBag diagnostics, BoundArgument[] bound, SeparatedSyntaxList<ArgumentSyntax> arguments)
    {
        foreach (var argument in bound)
        {
            if (HasExpressionErrors(argument.Expression))
                return true;
        }

        if (arguments.Count == 0 || diagnostics.IsEmpty)
            return false;

        // Snapshot the bag once. Offsets are meaningful only within the same syntax tree.
        var tree = arguments[0].SyntaxTree;
        foreach (var diagnostic in diagnostics.AsEnumerable())
        {
            if (diagnostic.Severity != DiagnosticSeverity.Error ||
                diagnostic.Location?.SourceTree is not { } source || !ReferenceEquals(source, tree))
                continue;

            var span = diagnostic.Location.SourceSpan;
            for (var i = 0; i < arguments.Count; i++)
            {
                if (arguments[i].Expression is { } expression && span.IntersectsWith(expression.Span))
                    return true;
            }
        }

        return false;
    }

    internal static bool HasExpressionErrors(BoundExpression expression) => expression switch
    {
        BoundAddressOfExpression { IsTypeInferredOutArgument: true } => false,
        BoundErrorExpression => true,
        BoundFunctionExpression function => HasBodyErrors(function.Body),
        _ => expression.Type?.ContainsErrorType() == true
    };

    private static bool HasBodyErrors(BoundExpression body)
    {
        var finder = new ErrorFinder();
        finder.VisitExpression(body);
        return finder.Found;
    }

    private sealed class ErrorFinder : BoundTreeWalker
    {
        internal bool Found { get; private set; }

        public override void VisitExpression(BoundExpression node)
        {
            if (Found || node is null)
                return;

            if (node is BoundErrorExpression)
            {
                Found = true;
                return;
            }

            base.VisitExpression(node);
        }
    }
}
