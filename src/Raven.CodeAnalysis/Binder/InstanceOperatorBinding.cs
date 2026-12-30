using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class InstanceOperatorBinding
{
    internal static BoundExpression? Bind(IncrementServices host, Binder scope, DiagnosticBag diagnostics,
        BoundExpression left, ExpressionSyntax? rightSyntax, SyntaxNode syntax, SyntaxKind token, bool returnInvocation)
    {
        // Accessor operations retain the ordinary operator and setter path.
        if (left is not (BoundLocalAccess or BoundParameterAccess or BoundArrayAccessExpression or BoundFieldAccess) &&
            left is not BoundMemberAccessExpression { Member: FieldSymbol })
            return null;
        var name = rightSyntax is null ? OperatorFacts.GetInstanceIncrementMetadataName(token)
            : OperatorFacts.GetCompoundAssignmentMetadataName(token);
        if (name is null || left.Type is null)
            return null;
        var type = IncrementBinding.TargetType(left.Type);
        var count = rightSyntax is null ? 0 : 1;
        var candidates = Candidates(scope, type, name, count);
        if (candidates.IsEmpty)
            return null;

        var right = rightSyntax is null ? null : scope.BindExpression(rightSyntax);
        if (right is BoundErrorExpression)
            return right;
        BoundArgument[] arguments = right is null ? [] : [new BoundArgument(right, RefKind.None, null, rightSyntax)];
        var call = rightSyntax ?? syntax;
        var checkedCandidates = host.Checked(syntax) && OperatorFacts.GetCheckedMetadataName(name) is { } checkedName
            ? Candidates(scope, type, checkedName, count) : ImmutableArray<MethodSymbol>.Empty;
        var resolution = OverloadResolver.ResolveOverload(checkedCandidates.IsEmpty ? candidates : checkedCandidates,
            arguments, scope.Compilation, binder: scope, receiver: left, canBindLambda: host.Compatible, callSyntax: call);
        if (!checkedCandidates.IsEmpty && !resolution.Success && !resolution.IsAmbiguous)
            resolution = OverloadResolver.ResolveOverload(candidates, arguments, scope.Compilation,
                binder: scope, receiver: left, canBindLambda: host.Compatible, callSyntax: call);
        if (resolution.IsAmbiguous)
        {
            diagnostics.ReportCallIsAmbiguous($"operator {OperatorFacts.GetDisplayText(token)}",
                resolution.AmbiguousCandidates, syntax.GetLocation());
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.Ambiguous,
                candidates: ImmutableArray<Symbol>.CastUp(resolution.AmbiguousCandidates));
        }
        if (!resolution.Success)
            return null;

        if (left is BoundLocalAccess { Local.IsMutable: false } or BoundParameterAccess { Parameter.IsMutable: false })
        {
            diagnostics.ReportThisValueIsNotMutable(syntax.GetLocation());
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
        }
        if (left.Symbol is FieldSymbol field && !host.CanWrite(field, MemberAssignmentBinding.Receiver(left), syntax))
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);

        var invocation = host.Invoke(resolution.Method!, arguments, left, syntax, call);
        if (invocation is null)
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.Inaccessible);
        if (returnInvocation)
            return invocation;
        // Assignments yield unit even when the imported operator returns CLI void.
        return new BoundBlockExpression([new BoundExpressionStatement(invocation)],
            scope.Compilation.GetSpecialType(SpecialType.System_Unit));
    }

    private static ImmutableArray<MethodSymbol> Candidates(Binder scope, TypeSymbol type, string name, int count)
    {
        ImmutableArray<MethodSymbol>.Builder? matches = null;
        foreach (var method in new SymbolQuery(name, type, IsStatic: false).LookupMethods(scope))
        {
            if (method.MethodKind != MethodKind.UserDefinedOperator || method.Parameters.Length != count ||
                (count == 1 && method.Parameters[0].RefKind != RefKind.None) ||
                method.ReturnType.SpecialType is not (SpecialType.System_Unit or SpecialType.System_Void))
                continue;
            (matches ??= ImmutableArray.CreateBuilder<MethodSymbol>(1)).Add(method);
        }
        return matches?.DrainToImmutable() ?? [];
    }
}
