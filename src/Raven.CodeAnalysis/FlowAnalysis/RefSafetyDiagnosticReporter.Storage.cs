using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static partial class RefSafetyDiagnosticReporter
{
    private enum StorageKind
    {
        Capture,
        Await,
        Iterator
    }

    public static void ReportCaptures(ImmutableArray<Symbol> capturedVariables, Location fallbackLocation, DiagnosticBag diagnostics)
    {
        foreach (var captured in capturedVariables)
            ReportStorage(captured, StorageKind.Capture, fallbackLocation, diagnostics);
    }

    public static void ReportLocalsAcrossAwait(BoundNode body, DiagnosticBag diagnostics)
    {
        AwaitCaptureWalker.Analyze(body, out var captures);
        foreach (var local in captures)
            ReportStorage(local, StorageKind.Await, Location.None, diagnostics);
    }

    public static void ReportParametersAcrossAwait(Symbol symbol, DiagnosticBag diagnostics)
    {
        if (symbol is not MethodSymbol method)
            return;

        foreach (var parameter in method.Parameters)
            ReportStorage(parameter, StorageKind.Await, Location.None, diagnostics);
    }

    public static void ReportIteratorStorage(BoundNode body, MethodSymbol method, DiagnosticBag diagnostics)
    {
        foreach (var local in RefLikeIteratorLocalCollector.Collect(body))
            ReportStorage(local, StorageKind.Iterator, Location.None, diagnostics);

        foreach (var parameter in method.Parameters)
            ReportStorage(parameter, StorageKind.Iterator, Location.None, diagnostics);
    }

    private static void ReportStorage(Symbol symbol, StorageKind kind, Location fallbackLocation, DiagnosticBag diagnostics)
    {
        var scopedKind = symbol switch
        {
            LocalSymbol local => local.ScopedKind,
            ParameterSymbol parameter => parameter.ScopedKind,
            _ => ScopedKind.None
        };
        if (scopedKind != ScopedKind.None)
        {
            var location = symbol.Locations.FirstOrDefault() ?? fallbackLocation;
            if (kind == StorageKind.Capture)
                diagnostics.ReportScopedVariableCannotBeCaptured(symbol.Name, location);
            else
                diagnostics.ReportScopedVariableCannotCrossSuspension(symbol.Name, location);
            return;
        }

        if (symbol.UnwrapType() is not { } type || !SemanticFacts.MayBeRefLike(type))
            return;

        var display = type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var source = symbol.Locations.FirstOrDefault() ?? fallbackLocation;
        switch (kind)
        {
            case StorageKind.Capture:
                diagnostics.ReportRefLikeVariableCannotBeCaptured(symbol.Name, display, source);
                break;
            case StorageKind.Await:
                diagnostics.ReportRefLikeVariableCannotCrossAwait(symbol.Name, display, source);
                break;
            case StorageKind.Iterator:
                diagnostics.ReportRefLikeVariableCannotBeStoredInIterator(symbol.Name, display, source);
                break;
        }
    }

    private sealed class RefLikeIteratorLocalCollector : BoundTreeWalker
    {
        private readonly HashSet<LocalSymbol> _locals = new(SymbolEqualityComparer.Default);

        internal static HashSet<LocalSymbol> Collect(BoundNode body)
        {
            var collector = new RefLikeIteratorLocalCollector();
            collector.Visit(body);
            return collector._locals;
        }

        public override void VisitVariableDeclarator(BoundVariableDeclarator node)
        {
            _locals.Add(node.Local);
            base.VisitVariableDeclarator(node);
        }

        public override void VisitForStatement(BoundForStatement node)
        {
            if (node.Local is not null)
                _locals.Add(node.Local);

            base.VisitForStatement(node);
        }

        public override void VisitFunctionExpression(BoundFunctionExpression node)
        {
        }

        public override void VisitFunctionStatement(BoundFunctionStatement node)
        {
        }
    }
}
