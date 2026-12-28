using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InitialLambdaServices : LambdaBodyServices, LambdaCandidateServices
{
    FunctionExpressionServices Conversions { get; }
    AttributeValidationServices Attributes { get; }
    ImmutableArray<NamedTypeSymbol> Candidates(FunctionExpressionSyntax syntax);
    bool HasBodyErrors(BoundExpression body);
    TypeSymbol NaturalDelegate(SourceLambdaSymbol symbol);
    void Cache(FunctionExpressionSyntax syntax, BoundFunctionExpression result);
    void Forget(SyntaxNode syntax);
}

internal static class InitialLambdaBinding
{
    internal static BoundFunctionExpression Bind(InitialLambdaServices host, FunctionExpressionSyntax syntax, TypeSymbol? context)
    {
        var inputs = BoundUnboundFunctionExpression.GetParameterSyntaxes(syntax);
        var (asyncToken, staticToken) = syntax switch
        {
            SimpleFunctionExpressionSyntax simple => (simple.AsyncKeyword, simple.StaticKeyword),
            ParenthesizedFunctionExpressionSyntax group => (group.AsyncKeyword, group.StaticKeyword)
        };
        var isAsync = asyncToken.Kind == SyntaxKind.AsyncKeyword && !asyncToken.IsMissing;
        var isStatic = staticToken.Kind == SyntaxKind.StaticKeyword && !staticToken.IsMissing;
        var diagnostics = host.Diagnostics;
        var returns = host.Returns;
        var location = syntax.GetLocation();
        var target = Target(host, syntax, inputs, context, out var candidates);
        var signature = target?.GetDelegateInvokeMethod();
        var symbol = LambdaBodyBinding.CreateSymbol(host, syntax, location, signature?.ReturnType ?? returns.ErrorTypeSymbol, isAsync);
        var binder = new FunctionExpressionBinder(symbol, host.Parent, syntax);
        var suppressed = LambdaParameterBinding.Bind(host, diagnostics, binder, symbol, syntax, inputs, signature, candidates);
        var annotation = LambdaBodyReplay.ReturnAnnotation(syntax);
        var hint = LambdaReturnInference.Prepare(returns, diagnostics, binder, symbol, annotation, signature?.ReturnType,
            candidates, out var declared, out var invalid);
        var expression = LambdaBodyReplay.BodyExpression(syntax);
        var bodySyntax = LambdaBinding.BodySyntax(syntax);
        var body = LambdaBodyBinding.BindInitial(host, diagnostics, binder, symbol, inputs, expression, hint,
            annotation is null, out var iteratorReturn, out var yields);
        var result = LambdaReturnInference.Select(returns, host.Conversions, symbol, body, declared, iteratorReturn, yields,
            target, candidates, out var selected, out var inferred);

        if (!invalid && !symbol.IsIterator && inferred is { TypeKind: not TypeKind.Error })
        {
            var expected = isAsync && !yields ? AsyncReturnTypeUtilities.ExtractAsyncResultType(returns, result) ?? result : result;
            if (expected is not TypeParameterSymbol && expected.TypeKind != TypeKind.Error)
            {
                if (LambdaBodyBinding.ConvertResult(host, body, inferred, expected, expression, returns.GetSpecialType(SpecialType.System_Unit)) is { } converted)
                    body = converted;
                else
                    Mismatch(diagnostics, inferred, expected, ResultLocation(expression, bodySyntax));
            }
        }

        binder.CacheLambdaBodyBinders(bodySyntax);
        var captures = LambdaBodyBinding.Captures(binder, body, symbol, location, diagnostics);
        if (symbol.IsIterator)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(body, symbol, diagnostics);
        RefSafetyDiagnosticReporter.Report(body, bodySyntax.GetLocation(),
            expressionResultEscapes: result.SpecialType != SpecialType.System_Unit, diagnostics);
        if (isStatic)
            foreach (var captured in captures)
                diagnostics.ReportStaticFunctionExpressionCannotCapture(captured.Name, captured.Locations.FirstOrDefault() ?? location);

        symbol.SetReturnType(result);
        var parameters = symbol.Parameters;
        var invoke = selected?.GetDelegateInvokeMethod();
        var callable = selected is not null && invoke is not null &&
            (invalid || SymbolEqualityComparer.Default.Equals(result, invoke.ReturnType)) &&
            LambdaParameterBinding.Matches(parameters, invoke.Parameters) ? selected : host.NaturalDelegate(symbol);
        if (target is not null && invoke is not null && invoke.Parameters.Length != parameters.Length && !host.HasBodyErrors(body))
            Mismatch(diagnostics, callable, target, location);
        symbol.SetDelegateType(callable);
        if (isAsync)
            CheckAsync(host.Attributes, diagnostics, symbol, body, bodySyntax, asyncToken);

        var bound = new BoundFunctionExpression(parameters, result, body, symbol, callable, captures, candidates);
        bound.AttachUnbound(new BoundUnboundFunctionExpression(symbol, syntax, inputs, candidates, suppressed));

        // Overload replay must not reuse provisional bindings from another candidate.
        if (syntax.Parent is ArgumentSyntax && candidates.Length > 1)
            ClearBody(host, bodySyntax);
        else
            host.Cache(syntax, bound);
        return bound;
    }

    internal static void ClearBody(InitialLambdaServices host, SyntaxNode body)
    {
        host.Forget(body);
        foreach (var child in body.DescendantNodes())
            host.Forget(child);
    }

    private static NamedTypeSymbol? Target(InitialLambdaServices host, FunctionExpressionSyntax syntax,
        ImmutableArray<ParameterSyntax> inputs, TypeSymbol? context, out ImmutableArray<NamedTypeSymbol> candidates)
    {
        if (context is NullableTypeSymbol nullable)
            context = nullable.UnderlyingType;
        if (context is NamedTypeSymbol named)
            context = host.NominalTarget(named) ?? named;

        // A minimal API may accept both RequestDelegate and Delegate. Respect an
        // explicitly typed handler instead of forcing its parameter to HttpContext.
        if (context is NamedTypeSymbol { TypeKind: TypeKind.Delegate, Name: "RequestDelegate" } request &&
            request.ContainingNamespace?.ToDisplayString() == "Microsoft.AspNetCore.Http" &&
            inputs.Any(static input => input.TypeAnnotation?.Type is not null))
            context = null;

        candidates = context is NamedTypeSymbol type && OverloadSpecificity.IsSystemDelegateLike(type)
            ? [] : host.Candidates(syntax);
        var target = Delegate(context);
        if (target is null && syntax.Parent is EqualsValueClauseSyntax
            { Parent: VariableDeclaratorSyntax { TypeAnnotation.Type: { } annotation } })
            target = Delegate(host.Resolve(annotation));
        if (target is not null)
            candidates = LambdaBodyBinding.IncludeTarget(candidates, target);
        return target;
    }

    private static NamedTypeSymbol? Delegate(TypeSymbol? type)
    {
        if (type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } direct)
            return direct;
        return type is not null && ExpressionTreeTypes.TryGetDelegateType(type, out var inner) ? inner : null;
    }

    private static void Mismatch(DiagnosticBag diagnostics, TypeSymbol source, TypeSymbol target, Location location) =>
        diagnostics.ReportCannotConvertFromTypeToType(source.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), location);

    private static Location ResultLocation(ExpressionSyntax expression, SyntaxNode fallback)
    {
        if (expression is not BlockSyntax block)
            return expression.GetLocation();
        return block.Statements.LastOrDefault() switch
        {
            ReturnStatementSyntax { Expression: { } value } => value.GetLocation(),
            ExpressionStatementSyntax statement => statement.Expression.GetLocation(),
            _ => fallback.GetLocation()
        };
    }

    private static void CheckAsync(AttributeValidationServices attributes, DiagnosticBag diagnostics,
        SourceLambdaSymbol symbol, BoundExpression body, SyntaxNode syntax, SyntaxToken token)
    {
        var awaits = AsyncLowerer.ContainsAwait(body) || Compilation.ContainsAwaitExpressionOutsideNestedFunctions(syntax);
        symbol.SetContainsAwait(awaits);
        if (awaits)
        {
            RefSafetyDiagnosticReporter.ReportLocalsAcrossAwait(body, diagnostics);
            RefSafetyDiagnosticReporter.ReportParametersAcrossAwait(symbol, diagnostics);
        }
        else if (!symbol.IsIterator)
            diagnostics.ReportAsyncLacksAwait("lambda expression", token.GetLocation());
        AsyncIteratorCancellationUtilities.ReportDiagnostics(attributes, symbol, symbol.IteratorKind, diagnostics);
    }
}
