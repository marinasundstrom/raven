using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LambdaBodyServices
{
    Symbol Owner { get; }
    AsyncReturnTypeServices Returns { get; }
    SyntaxReference[] References(SyntaxNode syntax);
    TypeSymbol Resolve(TypeSyntax syntax, RefKind kind);
    BoundExpression BindScoped(SourceLambdaSymbol symbol, BoundUnboundFunctionExpression unbound,
        ExpressionSyntax body, out FunctionExpressionBinder binder);
    BoundExpression? ConvertResult(BoundExpression body, TypeSymbol source, TypeSymbol target, ExpressionSyntax syntax);
    ImmutableArray<Symbol> Captures(FunctionExpressionBinder binder, BoundExpression body, SourceLambdaSymbol symbol, Location location);
    void Publish(FunctionExpressionSyntax syntax, BoundFunctionExpression result);
}

internal static class LambdaBodyReplay
{
    internal static BoundFunctionExpression? Bind(LambdaBodyServices host, BoundUnboundFunctionExpression unbound, NamedTypeSymbol target)
    {
        if (target.GetDelegateInvokeMethod() is not { } invoke)
            return null;
        var parameters = invoke.Parameters;
        var inputs = unbound.ParameterSyntaxes;
        if (parameters.Length != inputs.Length)
            return null;

        var syntax = unbound.Syntax;
        var owner = host.Owner;
        var location = syntax.GetLocation();
        var isAsync = unbound.LambdaSymbol.IsAsync;
        var resultType = invoke.ReturnType;
        var symbol = new SourceLambdaSymbol([], resultType, owner, owner as NamedTypeSymbol ?? owner.ContainingType as NamedTypeSymbol,
            owner.ContainingNamespace, [location], host.References(syntax), isAsync: isAsync);
        var symbols = ImmutableArray.CreateBuilder<ParameterSymbol>(inputs.Length);
        var optional = false;
        for (var i = 0; i < inputs.Length; i++)
        {
            // Preserve defaults from initial binding. A rejected candidate must not diagnose them.
            var original = i < unbound.Parameters.Length ? unbound.Parameters[i] : null;
            var hasDefault = original?.HasExplicitDefaultValue == true;
            if (optional && !hasDefault)
                return null;
            optional = hasDefault;

            var input = inputs[i];
            var parameter = parameters[i];
            var kind = parameter.RefKind;
            var type = parameter.Type;
            if (input.TypeAnnotation?.Type is { } annotation)
            {
                if (annotation is ByRefTypeSyntax && ByRefKind(input) != kind)
                    return null;
                var declared = host.Resolve(annotation, kind);
                if (!Matches(declared, type))
                    return null;
                type = declared;
            }

            symbols.Add(new SourceParameterSymbol(ParameterName(input, i), type, symbol, symbol.ContainingType,
                symbol.ContainingNamespace, [ParameterLocation(input)], host.References(input), kind,
                hasDefault, hasDefault ? original?.ExplicitDefaultValue : null,
                isMutable: kind is RefKind.Ref or RefKind.Out, scopedKind: ParameterSyntaxUtilities.GetScopedKind(input)));
        }
        symbol.SetParameters(symbols.MoveToImmutable());

        var bodySyntax = BodyExpression(syntax);
        var body = host.BindScoped(symbol, unbound, bodySyntax, out var binder);
        if (ReturnAnnotation(syntax) is { } annotationType && !Matches(host.Resolve(annotationType, RefKind.None), resultType))
            return null;

        var returns = host.Returns;
        var collected = isAsync ? ReturnTypeCollector.InferAsync(returns, body) : ReturnTypeCollector.Infer(body);
        var yields = IteratorAnalysis.ContainsYield(body);
        if (yields && !symbol.IsIterator)
            return null;

        var unit = returns.GetSpecialType(SpecialType.System_Unit);
        var inferred = body.Type;
        if (inferred is null || SymbolEqualityComparer.Default.Equals(inferred, unit))
            inferred = collected;
        if (inferred is { TypeKind: not TypeKind.Error })
            inferred = TypeSymbolNormalization.NormalizeForInference(inferred);

        var expected = resultType;
        if (isAsync && !yields)
        {
            if (resultType.TypeKind == TypeKind.Error || ContainsTypeParameter(resultType))
            {
                var inferredAsync = collected ?? AsyncReturnTypeUtilities.InferAsyncReturnType(returns, inferred ?? resultType);
                if (inferredAsync.TypeKind != TypeKind.Error)
                    resultType = inferredAsync;
            }
            expected = AsyncReturnTypeUtilities.ExtractAsyncResultType(returns, resultType) ?? resultType;
            if (inferred is not null)
                inferred = AsyncReturnTypeUtilities.ExtractAsyncResultType(returns, inferred) ?? inferred;
        }

        if (!symbol.IsIterator && inferred is { TypeKind: not TypeKind.Error } &&
            expected.TypeKind != TypeKind.Error && expected is not TypeParameterSymbol)
        {
            if (host.ConvertResult(body, inferred, expected, bodySyntax) is not { } converted)
                return null;
            body = converted;
        }

        binder.CacheLambdaBodyBinders(bodySyntax);
        var captures = host.Captures(binder, body, symbol, location);
        symbol.SetCapturedVariables(captures);
        symbol.SetClosureFrameType(captures.IsEmpty ? null : ClosureFrameSymbolFactory.Create(symbol));
        symbol.SetReturnType(resultType);
        symbol.SetDelegateType(target);

        var candidates = unbound.CandidateDelegates;
        if (candidates.IsDefaultOrEmpty)
            candidates = [target];
        else if (!candidates.Contains(target, SymbolEqualityComparer.Default))
            candidates = candidates.Add(target);

        var result = new BoundFunctionExpression(symbol.Parameters, resultType, body, symbol, target, captures, candidates);
        result.AttachUnbound(unbound);
        host.Publish(syntax, result);
        return result;
    }

    private static bool Matches(TypeSymbol declared, TypeSymbol target) =>
        declared.TypeKind == TypeKind.Error || target.TypeKind == TypeKind.Error ||
        SymbolEqualityComparer.Default.Equals(declared, target);

    internal static RefKind ByRefKind(ParameterSyntax input) => input.RefKindKeyword.Kind switch
    {
        SyntaxKind.OutKeyword => RefKind.Out,
        SyntaxKind.InKeyword => RefKind.In,
        _ => RefKind.Ref
    };

    internal static string ParameterName(ParameterSyntax input, int index)
    {
        var name = input.Identifier.ValueText;
        return string.IsNullOrEmpty(name) ? $"__destructuredArg{index}" : name;
    }

    internal static Location ParameterLocation(ParameterSyntax input) =>
        input.Pattern?.GetLocation() ?? input.Identifier.GetLocation();

    internal static ExpressionSyntax BodyExpression(FunctionExpressionSyntax syntax) =>
        syntax.Body ?? syntax.ExpressionBody?.Expression
            ?? throw new InvalidOperationException("Function expression is missing both block and expression bodies.");

    internal static TypeSyntax? ReturnAnnotation(FunctionExpressionSyntax syntax) => syntax switch
    {
        SimpleFunctionExpressionSyntax simple => simple.ReturnType?.Type,
        ParenthesizedFunctionExpressionSyntax group => group.ReturnType?.Type,
        _ => null
    };

    internal static bool ContainsTypeParameter(TypeSymbol type) => type switch
    {
        TypeParameterSymbol => true,
        NamedTypeSymbol named when !named.TypeArguments.IsDefaultOrEmpty => named.TypeArguments.Any(ContainsTypeParameter),
        ArrayTypeSymbol array => ContainsTypeParameter(array.ElementType),
        RefTypeSymbol reference => ContainsTypeParameter(reference.ElementType),
        NullableTypeSymbol nullable => ContainsTypeParameter(nullable.UnderlyingType),
        TupleTypeSymbol tuple => tuple.TupleElements.Any(e => ContainsTypeParameter(e.Type)),
        _ => false
    };
}
