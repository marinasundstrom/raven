using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class LambdaBodyBinding
{
    internal static BoundExpression BindInitial(LambdaBodyServices host, DiagnosticBag diagnostics,
        FunctionExpressionBinder binder, SourceLambdaSymbol symbol, ImmutableArray<ParameterSyntax> inputs,
        ExpressionSyntax syntax, TypeSymbol? target, bool inferIterator, out TypeSymbol? iteratorReturn, out bool hasYield)
    {
        var prologue = Declare(binder, symbol.Parameters, inputs);
        if (symbol.IsAsync && target is not null)
            target = AsyncReturnTypeUtilities.ExtractAsyncResultType(host.Returns, target) ?? target;

        BoundExpression body;
        if (target is not null)
        {
            using var scope = binder.PushTargetType(target, syntax);
            body = binder.BindExpression(syntax, allowReturn: true);
        }
        else
        {
            body = binder.BindExpression(syntax, allowReturn: true);
        }

        body = Retarget(host, body, target);
        foreach (var diagnostic in binder.Diagnostics.AsEnumerable())
            diagnostics.Report(diagnostic);

        inferIterator = inferIterator && !symbol.IsIterator;
        iteratorReturn = inferIterator ? IteratorAnalysis.InferLambdaReturnType(host.Returns, body, symbol.IsAsync) : null;
        if (iteratorReturn is not null)
        {
            symbol.SetReturnType(iteratorReturn);
            body = Retarget(host, binder.BindExpression(syntax, allowReturn: true), target);
        }

        // Only the final body belongs after the parameter assignments.
        body = Complete(host, prologue, body);
        hasYield = (!inferIterator || iteratorReturn is not null) && IteratorAnalysis.ContainsYield(body);
        return body;
    }

    internal static BoundExpression? ConvertResult(LambdaBodyServices host, BoundExpression body, TypeSymbol source,
        TypeSymbol target, ExpressionSyntax syntax, TypeSymbol unit)
    {
        // A value returned to an action still has to be evaluated once for its effects.
        if (IsCompletion(target, unit) && !IsCompletion(source, unit))
            return new BoundBlockExpression(
                [new BoundExpressionStatement(body), new BoundExpressionStatement(new BoundUnitExpression(unit))], unit);

        return host.ConvertValue(body, source, target, syntax);
    }

    private static bool IsCompletion(TypeSymbol type, TypeSymbol unit) =>
        type.SpecialType == SpecialType.System_Void || SymbolEqualityComparer.Default.Equals(type, unit);

    internal static BoundExpression BindReplay(LambdaBodyServices host, FunctionExpressionBinder binder,
        SourceLambdaSymbol symbol, ImmutableArray<ParameterSyntax> inputs, ExpressionSyntax syntax)
    {
        var prologue = Declare(binder, symbol.Parameters, inputs);
        var body = binder.BindExpression(syntax, allowReturn: true);
        return Complete(host, prologue, Retarget(host, body, symbol.ReturnType));
    }

    private static List<BoundStatement>? Declare(FunctionExpressionBinder binder, ImmutableArray<ParameterSymbol> parameters,
        ImmutableArray<ParameterSyntax> inputs)
    {
        foreach (var parameter in parameters)
            binder.DeclareParameter(parameter);

        List<BoundStatement>? prologue = null;
        for (var i = 0; i < inputs.Length; i++)
        {
            var input = inputs[i];
            if (input.Pattern is not { } pattern)
                continue;
            var keyword = input.BindingKeyword.Kind switch
            {
                SyntaxKind.VarKeyword => SyntaxKind.VarKeyword,
                SyntaxKind.LetKeyword => SyntaxKind.LetKeyword,
                _ => SyntaxKind.ValKeyword
            };
            var parameter = parameters[i];
            var assignment = PatternAssignmentBinding.BindAssignment(binder, binder.Diagnostics, pattern,
                new BoundParameterAccess(parameter), pattern, keyword);
            if (assignment is BoundPatternAssignmentExpression bound)
                ParameterPatternCoverage.Validate(binder, binder.Diagnostics, pattern, parameter.Type, bound.Pattern);
            prologue ??= [];
            prologue.Add(new BoundExpressionStatement(assignment));
        }
        return prologue;
    }

    private static BoundExpression Retarget(LambdaBodyServices host, BoundExpression body, TypeSymbol? target)
    {
        if (body is not BoundUnionCaseExpression value || target is null ||
            host.UnwrapTarget(target) is not NamedTypeSymbol union ||
            !SymbolEqualityComparer.Default.Equals(value.UnionType.OriginalDefinition, union.OriginalDefinition) ||
            SymbolEqualityComparer.Default.Equals(value.UnionType, union))
            return body;

        return new BoundUnionCaseExpression(union, value.CaseType, value.CaseConstructor, value.Arguments);
    }

    private static BoundExpression Complete(LambdaBodyServices host, List<BoundStatement>? prologue, BoundExpression body)
    {
        if (prologue is null)
            return body;
        prologue.Add(new BoundExpressionStatement(body));
        return new BoundBlockExpression(prologue, host.Returns.GetSpecialType(SpecialType.System_Unit));
    }

    internal static SourceLambdaSymbol CreateSymbol(LambdaBodyServices host, FunctionExpressionSyntax syntax,
        Location location, TypeSymbol result, bool isAsync)
    {
        var owner = host.Owner;
        return new SourceLambdaSymbol([], result, owner, owner as NamedTypeSymbol ?? owner.ContainingType as NamedTypeSymbol,
            owner.ContainingNamespace, [location], host.References(syntax), isAsync: isAsync);
    }

    internal static ImmutableArray<NamedTypeSymbol> IncludeTarget(ImmutableArray<NamedTypeSymbol> candidates, NamedTypeSymbol target)
    {
        if (candidates.IsDefaultOrEmpty)
            return [target];
        return candidates.Contains(target, SymbolEqualityComparer.Default) ? candidates : candidates.Add(target);
    }

    internal static ImmutableArray<Symbol> Captures(FunctionExpressionBinder binder, BoundExpression body,
        SourceLambdaSymbol symbol, Location location, DiagnosticBag diagnostics)
    {
        var captures = binder.AnalyzeCapturedVariables(body);
        foreach (var nested in FunctionExpressionSelfCaptureCollector.Collect(body, symbol))
        {
            // A nested closure may capture a parameter or local owned by this function.
            if (nested is LocalSymbol or ParameterSymbol && binder.IsDeclaredInLambda(nested))
                continue;
            captures.Add(nested);
        }
        var result = captures.ToImmutableArray();
        RefSafetyDiagnosticReporter.ReportCaptures(result, location, diagnostics);
        symbol.SetCapturedVariables(result);
        symbol.SetClosureFrameType(result.IsEmpty ? null : ClosureFrameSymbolFactory.Create(symbol));
        return result;
    }
}
