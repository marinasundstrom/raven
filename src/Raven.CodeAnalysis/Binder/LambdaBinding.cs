using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LambdaBindingServices
{
    FunctionExpressionServices Functions { get; }
    LambdaReplayInstrumentation Counters { get; }
    bool HasErrors(BoundFunctionExpression lambda);
    bool HasBinding(SyntaxNode syntax);
    BoundFunctionExpression? BindBody(BoundUnboundFunctionExpression unbound, NamedTypeSymbol type);
}

internal sealed class LambdaBinding(LambdaBindingServices host)
{
    private readonly Dictionary<ReplayKey, BoundFunctionExpression> _cache = new();

    internal bool Accepts(ParameterSymbol parameter, BoundFunctionExpression lambda)
    {
        if (Unwrap(parameter.Type) is not NamedTypeSymbol type)
            return false;
        if (Replay(lambda, type) is not null)
            return true;

        // Keep a candidate of matching arity when body errors would otherwise
        // cause a second, misleading overload diagnostic.
        return host.HasErrors(lambda) && type.GetDelegateInvokeMethod() is { } invoke &&
            invoke.Parameters.Length == lambda.Parameters.Count();
    }

    private static TypeSymbol Unwrap(TypeSymbol type) =>
        type is NullableTypeSymbol nullable ? nullable.UnderlyingType : type;

    internal BoundExpression Bind(BoundExpression expression, TypeSymbol target)
    {
        var lambda = expression switch
        {
            BoundFunctionExpression direct => direct,
            BoundConversionExpression { Expression: BoundFunctionExpression inner, IsExplicit: false } => inner,
            _ => null
        };
        if (lambda is null)
            return expression;

        var type = Unwrap(target);
        if (ExpressionTreeTypes.TryGetDelegateType(type, out var signature))
        {
            var bound = Replay(lambda, signature);
            if (bound is null)
            {
                // Replay already checked compatibility for a fully bound lambda.
                if (lambda.Unbound is null || !lambda.IsCompatibleWithDelegate(signature, host.Functions))
                    return expression;
                bound = lambda;
            }

            if (bound.Symbol is SourceLambdaSymbol source)
                source.MarkExpressionTreeLambda();
            return new BoundConversionExpression(bound, type, new Conversion(isImplicit: true, isReference: true));
        }

        return type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } directType
            ? Replay(lambda, directType) ?? expression
            : expression;
    }

    internal BoundFunctionExpression? Replay(BoundFunctionExpression lambda, NamedTypeSymbol target)
    {
        var counters = host.Counters;
        counters.RecordReplayAttempt();
        var type = target;
        if (type.TypeKind != TypeKind.Delegate)
        {
            if (!ExpressionTreeTypes.TryGetDelegateType(type, out var signature))
            {
                counters.RecordReplayFailure();
                return null;
            }
            type = signature;
        }

        var syntax = GetSyntax(lambda);
        var key = new ReplayKey(syntax, type);
        if (syntax is not null)
        {
            if (_cache.TryGetValue(key, out var cached))
            {
                if (HasBodyBindings(syntax))
                {
                    counters.RecordCacheHit();
                    counters.RecordReplaySuccess();
                    return cached;
                }
                _cache.Remove(key);
            }
            counters.RecordCacheMiss();
        }

        BoundFunctionExpression? rebound;
        if (lambda.Unbound is { } unbound)
        {
            counters.RecordBindingInvocation();
            rebound = host.BindBody(unbound, type);
            if (rebound is null)
                counters.RecordBindingFailure();
            else
                counters.RecordBindingSuccess();
        }
        else
        {
            rebound = lambda.IsCompatibleWithDelegate(type, host.Functions) ? lambda : null;
        }

        if (rebound is null)
        {
            counters.RecordReplayFailure();
            return null;
        }

        counters.RecordReplaySuccess();
        if (syntax is not null)
            _cache[key] = rebound;
        return rebound;
    }

    private static FunctionExpressionSyntax? GetSyntax(BoundFunctionExpression lambda)
    {
        if (lambda.Unbound is { } unbound)
            return unbound.Syntax;
        if (lambda.Symbol is LambdaSymbol symbol)
        {
            foreach (var reference in symbol.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() is FunctionExpressionSyntax syntax)
                    return syntax;
            }
        }
        return null;
    }

    internal static SyntaxNode BodySyntax(FunctionExpressionSyntax syntax) =>
        (SyntaxNode?)syntax.Body ?? (SyntaxNode?)syntax.ExpressionBody ?? syntax;

    private bool HasBodyBindings(FunctionExpressionSyntax syntax)
    {
        var body = BodySyntax(syntax);
        if (!host.HasBinding(body))
            return false;

        // Semantic queries on leaves must still work after a replay cache hit.
        foreach (var child in body.DescendantNodes())
        {
            if (child is IdentifierNameSyntax or MemberAccessExpressionSyntax && !host.HasBinding(child))
                return false;
        }
        return true;
    }

    private readonly struct ReplayKey(FunctionExpressionSyntax? syntax, NamedTypeSymbol type) : IEquatable<ReplayKey>
    {
        private FunctionExpressionSyntax? Syntax { get; } = syntax;
        private NamedTypeSymbol Type { get; } = type;

        public bool Equals(ReplayKey other) =>
            ReferenceEquals(Syntax, other.Syntax) && SymbolEqualityComparer.Default.Equals(Type, other.Type);

        public override bool Equals(object? obj) => obj is ReplayKey other && Equals(other);

        public override int GetHashCode() =>
            HashCode.Combine(RuntimeHelpers.GetHashCode(Syntax), SymbolEqualityComparer.Default.GetHashCode(Type));

        public static bool operator ==(ReplayKey left, ReplayKey right) => left.Equals(right);
        public static bool operator !=(ReplayKey left, ReplayKey right) => !left.Equals(right);
    }
}
