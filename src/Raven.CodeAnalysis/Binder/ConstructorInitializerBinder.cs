using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class ConstructorInitializerBinder(SourceMethodSymbol constructor, Binder parent)
    : MethodBodyBinder(constructor, parent)
{
    private readonly NamedTypeSymbol? _containingType = constructor.ContainingType;

    public BoundObjectCreationExpression? Bind(ConstructorInitializerSyntax initializerSyntax)
    {
        return initializerSyntax switch
        {
            BaseConstructorInitializerSyntax baseInitializer => BindBaseInitializer(baseInitializer.ArgumentList),
            SelfConstructorInitializerSyntax selfInitializer => BindInitializer(selfInitializer.ArgumentList, _containingType),
        };
    }

    /// <summary>
    /// Binds the base constructor call expressed as a <see cref="PrimaryConstructorBaseTypeSyntax"/>
    /// argument list (e.g. <c>record Add(Expr Left, Expr Right) : BinaryExpr(Left, Right)</c>).
    /// </summary>
    public BoundObjectCreationExpression? BindFromPrimaryConstructorBase(ArgumentListSyntax argumentList)
        => BindBaseInitializer(argumentList);

    private BoundObjectCreationExpression? BindBaseInitializer(ArgumentListSyntax argumentList)
        => BindInitializer(argumentList, _containingType?.BaseType);

    private BoundObjectCreationExpression? BindInitializer(ArgumentListSyntax argumentList, NamedTypeSymbol? targetType)
    {
        if (targetType is null || _containingType is null)
            return null;

        var constructors = targetType.InstanceConstructors;
        var candidates = ConstructorCandidateLookup.ForBinding(this, constructors);
        var arguments = argumentList.Arguments;
        var bound = BindInvocationArgumentsWithCandidateTargetTypes(candidates, arguments, out var hasErrors);

        if (bound.Length > 0)
        {
            var walker = new InstanceUseWalker();
            for (var i = 0; i < bound.Length; i++)
            {
                if (!walker.ReadsInstance(bound[i].Expression))
                    continue;

                _diagnostics.ReportConstructorInitializerCannotAccessInstance(arguments[i].GetLocation());
                hasErrors = true;
            }
        }

        if (hasErrors)
            return null;

        var resolution = OverloadResolver.ResolveOverload(candidates, bound, Compilation, binder: this, callSyntax: argumentList);
        if (resolution.IsAmbiguous)
        {
            _diagnostics.ReportCallIsAmbiguous(targetType.Name, resolution.AmbiguousCandidates, argumentList.GetLocation());
            return null;
        }

        if (resolution.Method is not { } selected)
        {
            // Recover a hidden match for its accessibility diagnostic only.
            if (candidates.Length != constructors.Length)
            {
                var fallback = OverloadResolver.ResolveOverload(constructors, bound, Compilation, binder: this, callSyntax: argumentList);
                if (!fallback.IsAmbiguous && fallback.Method is { } hidden &&
                    !EnsureMemberAccessible(hidden, argumentList.GetLocation(), "constructor"))
                    return null;
            }

            if (UniqueArityMatch(candidates, bound.Length) is { } candidate &&
                HasError(ConvertArguments(candidate.Parameters, bound, argumentList)))
                return null;

            _diagnostics.ReportNoOverloadForMethod("constructor for type", targetType.Name, bound.Length, argumentList.GetLocation());
            return null;
        }

        if (!EnsureMemberAccessible(selected, argumentList.GetLocation(), "constructor"))
            return null;

        var target = EnsureConstructedConstructor(selected, targetType);
        var converted = ConvertArguments(target.Parameters, bound, argumentList);
        if (HasError(converted))
            return null;

        return new BoundObjectCreationExpression(target, converted, new BoundSelfExpression(_containingType));
    }

    private static MethodSymbol? UniqueArityMatch(ImmutableArray<MethodSymbol> candidates, int count)
    {
        MethodSymbol? match = null;
        foreach (var candidate in candidates)
        {
            if (!SupportsArgumentCount(candidate.Parameters, count))
                continue;
            if (match is not null)
                return null;
            match = candidate;
        }
        return match;
    }

    private static bool HasError(BoundExpression[] arguments)
    {
        foreach (var argument in arguments)
        {
            if (argument is BoundErrorExpression)
                return true;
        }
        return false;
    }

    private sealed class InstanceUseWalker : BoundTreeWalker
    {
        private bool _found;

        internal bool ReadsInstance(BoundExpression expression)
        {
            _found = false;
            VisitExpression(expression);
            return _found;
        }

        public override void VisitSelfExpression(BoundSelfExpression node) => _found = true;

        public override void VisitBaseExpression(BoundBaseExpression node) => _found = true;

        public override void VisitPropertyAccess(BoundPropertyAccess node)
        {
            if (!node.Property.IsStatic)
                _found = true;
        }

        public override void VisitFieldAccess(BoundFieldAccess node)
        {
            if (!node.Field.IsStatic && node.Receiver is null)
                _found = true;
            base.VisitFieldAccess(node);
        }

        public override void VisitInvocationExpression(BoundInvocationExpression node)
        {
            if (!node.Method.IsStatic && node.Receiver is null)
                _found = true;
            base.VisitInvocationExpression(node);
        }
    }
}
