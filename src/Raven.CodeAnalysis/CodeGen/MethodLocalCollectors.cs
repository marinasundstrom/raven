using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class LocalCollector : BoundTreeWalker
{
    // Equal locals must have the same ordinal name. Avoid hashing the entire
    // containing method and type graph on every read, but still distinguish shadows.
    private sealed class LocalComparer : IEqualityComparer<LocalSymbol>
    {
        public static readonly LocalComparer Instance = new();

        public bool Equals(LocalSymbol? x, LocalSymbol? y) => SymbolEqualityComparer.Default.Equals(x, y);

        public int GetHashCode(LocalSymbol local) => local.Name.GetHashCode();
    }

    // Preserve first-use order and upgrade an existing entry when its pinned declaration is visited.
    public OrderedDictionary<LocalSymbol, bool> Locals { get; } = new(LocalComparer.Instance);

    public override void VisitLocalAccess(BoundLocalAccess node)
    {
        Locals.TryAdd(node.Local, false);
    }

    public override void VisitVariableDeclarator(BoundVariableDeclarator node)
    {
        Locals.TryAdd(node.Local, false);
        if (node.FixedPinnedLocal is { } pinned)
            Locals[pinned] = true;

        base.VisitVariableDeclarator(node);
    }

    public override void VisitAssignmentStatement(BoundAssignmentStatement node)
    {
        if (node.Expression is BoundPatternAssignmentExpression { Pattern: { } pattern })
            AddPatternDesignatorLocals(pattern);

        base.VisitAssignmentStatement(node);
    }

    public override void VisitExpressionStatement(BoundExpressionStatement node)
    {
        if (node.Expression is BoundPatternAssignmentExpression { Pattern: { } pattern })
            AddPatternDesignatorLocals(pattern);

        base.VisitExpressionStatement(node);
    }

    public override void VisitIfStatement(BoundIfStatement node)
    {
        if (node.Condition is BoundIsPatternExpression { Pattern: { } pattern })
            AddPatternDesignatorLocals(pattern);

        base.VisitIfStatement(node);
    }

    public override void VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
    {
        if (node.Condition is BoundIsPatternExpression { Pattern: { } pattern })
            AddPatternDesignatorLocals(pattern);

        base.VisitConditionalGotoStatement(node);
    }

    private void AddPatternDesignatorLocals(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundNotPattern negated:
                AddPatternDesignatorLocals(negated.Pattern);
                return;
            case BoundBinaryPattern binary:
                AddPatternDesignatorLocals(binary.Left);
                AddPatternDesignatorLocals(binary.Right);
                return;
        }

        foreach (var designator in pattern.GetDesignators())
        {
            if (designator is BoundSingleVariableDesignator single)
                Locals.TryAdd(single.Local, false);
        }
    }
}

internal sealed class HoistedLocalsCollector(MethodSymbol containingMethod) : BoundTreeWalker
{
    public HashSet<Symbol> CapturedSymbols { get; } = new(SymbolEqualityComparer.Default);
    public List<LambdaSymbol> LambdaSymbols { get; } = new();
    public List<SourceMethodSymbol> LocalFunctionSymbols { get; } = new();

    public override void VisitFunctionExpression(BoundFunctionExpression node)
    {
        if (node.Symbol is LambdaSymbol lambda)
            LambdaSymbols.Add(lambda);

        foreach (var captured in node.CapturedVariables)
        {
            if (ShouldHoistCapture(captured) && !IsDeclaredInsideLambda(captured, node))
                CapturedSymbols.Add(captured);
        }

        // Nested lambdas can share locals belonging to the enclosing method.
        base.VisitFunctionExpression(node);
    }

    public override void VisitFunctionStatement(BoundFunctionStatement node)
    {
        // Local functions report their own captures. Do not descend into their bodies.
        if (node.Method is not SourceMethodSymbol source)
            return;

        LocalFunctionSymbols.Add(source);
        foreach (var captured in source.CapturedVariables)
        {
            if (ShouldHoistCapture(captured))
                CapturedSymbols.Add(captured);
        }
    }

    private bool ShouldHoistCapture(Symbol? captured) => captured switch
    {
        // Snapshot compiler temporaries separately for each comprehension iteration.
        null or LocalSymbol { IsImplicitlyDeclared: true } => false,
        TypeSymbol type => SymbolEqualityComparer.Default.Equals(type, containingMethod.ContainingType),
        _ => SymbolEqualityComparer.Default.Equals(captured.ContainingSymbol, containingMethod)
    };

    private static bool IsDeclaredInsideLambda(Symbol captured, BoundFunctionExpression lambda)
    {
        var declarations = captured.DeclaringSyntaxReferences;
        foreach (var parameter in lambda.Parameters)
        {
            if (SymbolEqualityComparer.Default.Equals(captured, parameter))
                return true;

            if (declarations.IsDefaultOrEmpty)
                continue;

            var parameterDeclarations = parameter.DeclaringSyntaxReferences;
            foreach (var declaration in declarations)
            {
                foreach (var other in parameterDeclarations)
                {
                    if (declaration.SyntaxTree == other.SyntaxTree && declaration.Span == other.Span)
                        return true;
                }
            }
        }

        if (declarations.IsDefaultOrEmpty || lambda.Symbol is not { } symbol)
            return false;

        var lambdaDeclarations = symbol.DeclaringSyntaxReferences;
        foreach (var declaration in declarations)
        {
            foreach (var other in lambdaDeclarations)
            {
                if (declaration.SyntaxTree == other.SyntaxTree && other.Span.Contains(declaration.Span))
                    return true;
            }
        }

        return false;
    }
}
