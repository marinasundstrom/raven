using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface FunctionReturnServices
{
    BoundStatement AsStatement(BoundExpression expression);
    bool CanConvert(BoundExpression expression);
    BoundExpression ConvertTask(MethodSymbol method, BoundExpression expression, ExpressionSyntax syntax);
    BoundExpression ConvertValue(TypeSymbol target, BoundExpression expression, ExpressionSyntax syntax);
    BoundExpression ValidateReturn(MethodSymbol method, TypeSymbol target, BoundExpression expression, ExpressionSyntax syntax);
}

internal static class FunctionBodyBinding
{
    internal static BoundFunctionStatement Bind(BlockBinder scope, FunctionStatementSyntax function)
    {
        var model = scope.RequiredSemanticModel;
        if (model.GetBinder(function, scope) is not FunctionBinder binder)
            throw new InvalidOperationException("Expected FunctionBinder");

        var method = binder.GetMethodSymbol();
        var parent = binder.GetMethodBodyBinder();
        BoundBlockStatement? body = null;
        if (function.Body is { } block)
        {
            var blockBinder = (BlockBinder)model.GetBinder(block, parent);
            body = blockBinder.BindBlockStatement(block);
        }
        else if (function.ExpressionBody is { } clause)
        {
            var expressionBinder = (BlockBinder)model.GetBinder(clause, parent);
            body = BindExpressionBody(expressionBinder, method, clause.Expression);
            if (method is SourceMethodSymbol { IsAsync: true } asyncMethod)
                AsyncDiagnosticUtilities.AnalyzeBody(scope.Compilation, scope.Diagnostics, clause, asyncMethod, body);

            model.CacheBoundNode(clause, body, scope);
        }

        if (method is SourceMethodSymbol source && body is not null)
            AnalyzeCaptures(source, body, function.GetLocation(), scope.Diagnostics);

        return new BoundFunctionStatement(method);
    }

    private static BoundBlockStatement BindExpressionBody(BlockBinder binder, MethodSymbol method, ExpressionSyntax syntax)
    {
        var prologue = binder.BindNamedParameterPatterns(method);
        var expression = binder.BindExpression(syntax, allowReturn: true);
        var compilation = binder.Compilation;
        if (method is SourceMethodSymbol { RequiresAsyncReturnTypeInference: true, AsyncReturnTypeInferenceComplete: false } source)
        {
            source.SetReturnType(AsyncReturnTypeUtilities.InferAsyncReturnType(compilation, expression.Type));
            source.CompleteAsyncReturnTypeInference();
        }

        var declared = method.ReturnType;
        FunctionReturnServices services = binder;
        var statement = SymbolEqualityComparer.Default.Equals(declared, compilation.GetSpecialType(SpecialType.System_Unit)) ||
            declared.SpecialType == SpecialType.System_Void
            ? services.AsStatement(expression)
            : new BoundReturnStatement(ReturnValue(services, compilation, method, declared, expression, syntax));

        return new BoundBlockStatement(prologue.Add(statement));
    }

    private static BoundExpression ReturnValue(FunctionReturnServices services, Compilation compilation,
        MethodSymbol method, TypeSymbol declared, BoundExpression value, ExpressionSyntax syntax)
    {
        var target = method.IsAsync ? AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, declared) ?? declared : declared;
        var defer = method is SourceMethodSymbol { HasAsyncReturnTypeError: true } or
            SourceMethodSymbol { ShouldDeferAsyncReturnDiagnostics: true };
        if (!defer && value.Type is not null && services.CanConvert(value) && declared.TypeKind != TypeKind.Error)
        {
            value = method.IsAsync && AsyncReturnTypeUtilities.IsNonGenericTaskLike(declared)
                ? services.ConvertTask(method, value, syntax)
                : services.ConvertValue(target, value, syntax);
        }

        return services.ValidateReturn(method, target, value, syntax);
    }

    private static void AnalyzeCaptures(SourceMethodSymbol method, BoundBlockStatement body, Location location, DiagnosticBag diagnostics)
    {
        if (method.IsIterator)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(body, method, diagnostics);

        RefSafetyDiagnosticReporter.Report(body, location,
            expressionResultEscapes: method.ReturnType.SpecialType != SpecialType.System_Unit, diagnostics);

        LocalFunctionCaptureAnalysis.Update(method, body);
        var captures = method.CapturedVariables;
        RefSafetyDiagnosticReporter.ReportCaptures(captures, location, diagnostics);
        if (!captures.IsEmpty && method.ClosureFrameType is null)
            method.SetClosureFrameType(ClosureFrameSymbolFactory.Create(method));
    }
}
