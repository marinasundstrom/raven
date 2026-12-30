using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class AwaitExpressionBinding
{
    internal static bool Allowed(Binder scope) => EnclosingMethod(scope)?.IsAsync == true;

    internal static MethodSymbol? EnclosingMethod(Binder scope)
    {
        // Lambdas and local functions own their async context, even inside an async method.
        for (Binder? current = scope; current is not null; current = current.ParentBinder)
        {
            if (current.ContainingSymbol is MethodSymbol method)
                return method;
        }

        return null;
    }

    internal static BoundExpression Bind(Binder scope, DiagnosticBag diagnostics, PrefixOperatorExpressionSyntax syntax)
    {
        var compilation = scope.Compilation;
        if (!Allowed(scope))
        {
            diagnostics.ReportAwaitExpressionRequiresAsyncContext(syntax.OperatorToken.GetLocation());
            return Invalid(compilation);
        }

        var operand = scope.BindExpression(syntax.Expression);

        if (operand is BoundErrorExpression)
            return operand;

        var operandType = operand.Type;

        if (operandType is null || operandType.TypeKind == TypeKind.Error)
            return Invalid(compilation);

        if (!AwaitablePattern.TryFind(operandType, scope.IsSymbolAccessible, out var awaitable, out var failure, out var awaiterType))
        {
            var location = syntax.Expression.GetLocation();
            var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
            switch (failure)
            {
                case AwaitablePatternFailure.IsCompletedMissing:
                    diagnostics.ReportAwaiterMissingIsCompleted(
                        (awaiterType ?? operandType).ToDisplayStringKeywordAware(format),
                        location);
                    break;
                case AwaitablePatternFailure.GetResultMissing:
                    diagnostics.ReportAwaiterMissingGetResult(
                        (awaiterType ?? operandType).ToDisplayStringKeywordAware(format),
                        location);
                    break;
                default:
                    diagnostics.ReportExpressionIsNotAwaitable(
                        operandType.ToDisplayStringKeywordAware(format),
                        location);
                    break;
            }

            return Invalid(compilation);
        }

        if (compilation.Options.PropagateAsyncCancellation)
        {
            var cancellation = AsyncCancellationProtocol.FindIsCancelled(awaitable.AwaiterType);
            if (cancellation?.GetMethod is not { } getter || !scope.IsSymbolAccessible(getter))
            {
                diagnostics.ReportMemberDoesNotContainDefinition(
                    awaitable.AwaiterType.Name, "public bool IsCancelled { get; } (async cancellation protocol)",
                    syntax.Expression.GetLocation());
                return Invalid(compilation);
            }

            var builder = compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T);
            if (AsyncCancellationProtocol.FindSetCancelled(builder) is null)
            {
                diagnostics.ReportMemberDoesNotContainDefinition(
                    builder.Name, "public void SetCancelled() (async cancellation protocol)",
                    syntax.Expression.GetLocation());
                return Invalid(compilation);
            }
        }

        var resultType = awaitable.GetResultMethod.ReturnType;
        if (resultType.SpecialType == SpecialType.System_Void)
            resultType = compilation.GetSpecialType(SpecialType.System_Unit);

        return new BoundAwaitExpression(
            operand,
            resultType,
            awaitable.AwaiterType,
            awaitable.GetAwaiterMethod,
            awaitable.GetResultMethod,
            awaitable.IsCompletedProperty);
    }

    private static BoundErrorExpression Invalid(Compilation compilation) =>
        compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
}
