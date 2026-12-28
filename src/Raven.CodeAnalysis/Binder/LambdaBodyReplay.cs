using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LambdaBodyServices
{
    Symbol Owner { get; }
    AsyncReturnTypeServices Returns { get; }
    SyntaxReference[] References(SyntaxNode syntax);
    TypeSymbol Resolve(TypeSyntax syntax);
    Binder Parent { get; }
    TypeSymbol UnwrapTarget(TypeSymbol target);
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
            var explicitKind = ParameterSyntaxUtilities.GetRefKind(input);
            if (explicitKind != RefKind.None && explicitKind != kind)
                return null;
            if (input.TypeAnnotation?.Type is { } annotation)
            {
                var declared = host.Resolve(annotation is ByRefTypeSyntax byRef ? byRef.ElementType : annotation);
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
        var binder = new FunctionExpressionBinder(symbol, host.Parent, syntax);
        var body = LambdaBodyBinding.BindReplay(host, binder, symbol, inputs, bodySyntax);
        if (ReturnAnnotation(syntax) is { } annotationType && !Matches(host.Resolve(annotationType), resultType))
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

    // During initial binding an enclosing type parameter already supplies context.
    // Replay has no lexical scope and must treat every type parameter as open.
    internal static bool ContainsTypeParameter(TypeSymbol type, FunctionExpressionBinder? scope = null)
    {
        switch (type)
        {
            case TypeParameterSymbol parameter:
                return scope is null || !SymbolEqualityComparer.Default.Equals(scope.LookupType(parameter.Name), parameter);
            case NamedTypeSymbol named when !named.TypeArguments.IsDefaultOrEmpty:
                foreach (var argument in named.TypeArguments)
                    if (ContainsTypeParameter(argument, scope))
                        return true;
                break;
            case ArrayTypeSymbol array:
                return ContainsTypeParameter(array.ElementType, scope);
            case RefTypeSymbol reference:
                return ContainsTypeParameter(reference.ElementType, scope);
            case NullableTypeSymbol nullable:
                return ContainsTypeParameter(nullable.UnderlyingType, scope);
            case TupleTypeSymbol tuple:
                foreach (var element in tuple.TupleElements)
                    if (ContainsTypeParameter(element.Type, scope))
                        return true;
                break;
        }
        return false;
    }
}
