using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class FunctionBodyEmission
{
    internal static BoundBlockStatement? GetBlock(MethodSymbol method, SemanticModel model, SyntaxNode syntax,
        out ExpressionSyntax? fallback)
    {
        fallback = null;
        SyntaxNode? body = syntax switch
        {
            MethodDeclarationSyntax m => m.Body,
            OperatorDeclarationSyntax op => op.Body,
            ConversionOperatorDeclarationSyntax conversion => conversion.Body,
            FunctionStatementSyntax function => function.Body,
            BaseConstructorDeclarationSyntax constructor => constructor.Body,
            ParameterlessConstructorDeclarationSyntax initializer => initializer.Body,
            InitializerBlockDeclarationSyntax initializer => initializer.Body,
            FinallyDeclarationSyntax finalizer => finalizer.Body,
            AccessorDeclarationSyntax accessor => accessor.Body,
            _ => null
        };
        if (body is not null)
            return model.GetBoundNode(body, BoundTreeView.Lowered) as BoundBlockStatement;

        var arrow = syntax switch
        {
            MethodDeclarationSyntax m => m.ExpressionBody,
            OperatorDeclarationSyntax op => op.ExpressionBody,
            ConversionOperatorDeclarationSyntax conversion => conversion.ExpressionBody,
            FunctionStatementSyntax function => function.ExpressionBody,
            BaseConstructorDeclarationSyntax constructor => constructor.ExpressionBody,
            ParameterlessConstructorDeclarationSyntax initializer => initializer.ExpressionBody,
            AccessorDeclarationSyntax accessor => accessor.ExpressionBody,
            PropertyDeclarationSyntax property => property.ExpressionBody,
            IndexerDeclarationSyntax indexer => indexer.ExpressionBody,
            _ => null
        };
        if (arrow is null)
            return null;

        // Constructor initializers and their final return are emitted by the caller.
        if (syntax is not (BaseConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax) &&
            LowerArrow(method, model, arrow) is { } block)
            return block;

        fallback = arrow.Expression;
        return null;
    }

    private static BoundBlockStatement? LowerArrow(MethodSymbol method, SemanticModel model, ArrowExpressionClauseSyntax arrow)
    {
        var original = method is SourceMethodSymbol { IsAsync: true } &&
            arrow.Parent is MethodDeclarationSyntax declaration &&
            !declaration.ParameterList.Parameters.Any(static parameter => parameter.Pattern is not null) &&
            model.GetBoundNode(arrow.Expression, BoundTreeView.Original) is BoundExpression expression
                ? new BoundBlockStatement([new BoundReturnStatement(expression)])
                : model.GetBoundNode(arrow, BoundTreeView.Original) as BoundBlockStatement;
        if (original is null)
            return null;

        if (method is SourceMethodSymbol source && AsyncLowerer.ShouldRewrite(source, original))
            return AsyncLowerer.Rewrite(source, original);

        var lowered = Lowerer.LowerBlock(method, original);
        model.RegisterLoweredSyntaxMappings(lowered, arrow.Expression);
        return lowered;
    }

    internal static void EmitExpression(MethodBodyGenerator host, BoundExpression expression, bool includeReturn = true)
    {
        var returnType = host.GetEffectiveReturnTypeForEmission();
        var il = host.ILGenerator;
        if (returnType is null || returnType.SpecialType == SpecialType.System_Void)
        {
            new StatementGenerator(host.RootGenerator, new BoundExpressionStatement(expression)).Emit();
        }
        else
        {
            new ExpressionGenerator(host.RootGenerator, expression).Emit();
            if (returnType.SpecialType == SpecialType.System_Unit && !host.RequiresUnitReturnValue)
                il.Emit(OpCodes.Pop);
            else if (expression.Type is { } type)
            {
                if (type.IsValueType && returnType.SpecialType == SpecialType.System_Object)
                    il.Emit(OpCodes.Box, host.ResolveClrType(type));
                else if (ValueConversionEmission.RequiresNullableProjectionConversion(type, returnType))
                {
                    var conversion = host.Compilation.ClassifyConversion(type, returnType);
                    if (conversion.Exists)
                        host.RootGenerator.EmitConversion(type, returnType, conversion);
                }
            }
        }

        if (includeReturn)
            il.Emit(OpCodes.Ret);
    }

    internal static void EmitLambda(MethodBodyGenerator host, BoundFunctionExpression lambda, BoundBlockStatement? rewrittenBody)
    {
        try
        {
            if (host.LambdaClosure is { } closure)
                InitializeCapturedParameters(host, closure);

            host.EmitLoweredBody(rewrittenBody ?? CreateLambdaBody(lambda));
        }
        finally
        {
            host.LambdaClosure = null;
        }
    }

    private static BoundBlockStatement CreateLambdaBody(BoundFunctionExpression lambda)
    {
        if (lambda.Body is BoundBlockExpression block)
            return new BoundBlockStatement(block.Statements, block.LocalsToDispose);

        BoundStatement statement = lambda.ReturnType.SpecialType == SpecialType.System_Unit
            ? new BoundExpressionStatement(lambda.Body)
            : new BoundReturnStatement(lambda.Body);
        return new BoundBlockStatement([statement]);
    }

    private static void InitializeCapturedParameters(MethodBodyGenerator host, TypeGenerator.LambdaClosure closure)
    {
        var il = host.ILGenerator;
        foreach (var parameter in host.MethodSymbol.Parameters)
        {
            if (!closure.TryGetField(parameter, out var storage))
                continue;

            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldarg, host.GetParameterPosition(parameter));
            il.Emit(OpCodes.Stfld, storage);
        }
    }

    internal static void DefineLocalFunction(MethodBodyGenerator host, SemanticModel model, FunctionStatementSyntax declaration)
    {
        var generator = host.MethodGenerator;
        var owner = generator.TypeGenerator;
        if (model.GetDeclaredSymbol(declaration) is not MethodSymbol method || owner.HasMethodGenerator(method))
            return;

        var local = new MethodGenerator(owner, method, generator.ILBuilderFactory);
        var source = method as SourceMethodSymbol ?? method.UnderlyingSymbol as SourceMethodSymbol;
        if (source is not null && !source.IsImplicitlyDeclared && !host.Compilation.IsEntryPointCandidate(source))
        {
            var captures = source.CapturedVariables;
            if (captures.IsDefaultOrEmpty)
                captures = model.GetCapturedVariables(declaration);
            if (!captures.IsDefaultOrEmpty)
                local.SetLambdaClosure(owner.EnsureMethodClosure(source, captures));
        }

        owner.Add(method, local);
        local.DefineMethodBuilder();
    }
}
