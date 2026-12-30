using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal static class TypeParameterConstruction
{
    private static readonly DiagnosticDescriptor s_unsupported = DiagnosticDescriptor.Create(
        "RAVT009", "Unsupported type parameter construction", "", "",
        "The target runtime cannot construct type parameter '{0}'.", "compiler", DiagnosticSeverity.Error, true);

    private static readonly DiagnosticDescriptor s_initializer = DiagnosticDescriptor.Create(
        "RAVT010", "Unsupported type parameter initializer", "", "",
        "Object initializers on type parameter construction are not supported.", "compiler", DiagnosticSeverity.Error, true);

    internal static BoundExpression Bind(Binder scope, TypeParameterSymbol parameter, InvocationExpressionSyntax syntax)
    {
        var count = syntax.ArgumentList.Arguments.Count;
        if (count != 0 || !SemanticFacts.SatisfiesConstructorConstraint(parameter))
            scope.Diagnostics.ReportNoOverloadForMethod("constructor for type parameter", parameter.Name, count, syntax.GetLocation());
        else if (syntax.Initializer is { } initializer)
            scope.Diagnostics.Report(Diagnostic.Create(s_initializer, initializer.GetLocation()));
        else if (TypeParameterActivation.Resolve(scope.Compilation, parameter) is { } factory)
            return new BoundInvocationExpression(factory, []);
        else
            scope.Diagnostics.Report(Diagnostic.Create(s_unsupported, syntax.GetLocation(), parameter.Name));

        return new BoundErrorExpression(parameter, null, BoundExpressionReason.OverloadResolutionFailed);
    }
}
