using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class TryExpressionBinding
{
    private readonly record struct Shape(TypeSymbol Result, TypeSymbol Exception, MethodSymbol Success, MethodSymbol Failure);

    internal static BoundExpression Bind(Binder scope, TryExpressionSyntax syntax)
    {
        var compilation = scope.Compilation;
        if (syntax.Expression is TryExpressionSyntax nested)
        {
            scope.Diagnostics.ReportTryExpressionCannotBeNested(nested.TryKeyword.GetLocation());
            return compilation.BoundNodeFactory.ErrorExpression();
        }

        var operand = scope.BindExpression(syntax.Expression);
        if (Resolve(compilation, operand.Type ?? compilation.ErrorTypeSymbol) is not { } shape)
        {
            scope.Diagnostics.ReportTryExpressionRequiresResult(syntax.TryKeyword.GetLocation());
            return compilation.BoundNodeFactory.ErrorExpression();
        }

        return new BoundTryExpression(operand, shape.Exception, shape.Result, shape.Success, shape.Failure);
    }

    internal static TypeSymbol? ResultType(Compilation compilation, TypeSymbol operand) =>
        Resolve(compilation, operand)?.Result;

    private static Shape? Resolve(Compilation compilation, TypeSymbol operand)
    {
        if (compilation.GetTypeByMetadataName("System.Exception") is not { TypeKind: not TypeKind.Error } exception ||
            compilation.GetTypeByMetadataName("System.Result`2") is not { } definition)
            return null;

        var result = definition.Construct(operand, exception);
        if (result.TryGetUnion() is not { } union ||
            Constructor(ResultFacts.FindFailureCase(union)) is not { } failure)
            return null;

        foreach (var variant in union.DeclaredCaseTypes)
        {
            if (variant.Name == ResultFacts.OkCaseName && Constructor(variant) is { } success)
                return new Shape(result, exception, success, failure);
        }

        return null;
    }

    private static MethodSymbol? Constructor(UnionCaseTypeSymbol? variant)
    {
        if (variant is null || variant.ConstructorParameters.Length != 1)
            return null;

        foreach (var constructor in variant.Constructors)
        {
            if (!constructor.IsStatic && constructor.Parameters.Length == 1)
                return constructor;
        }

        return null;
    }
}
