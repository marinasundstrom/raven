using System;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodBodyEmission
{
    internal static void Emit(MethodBodyGenerator host, Scope scope)
    {
        var method = host.MethodSymbol;
        switch (method)
        {
            case SynthesizedMainMethodSymbol { AsyncImplementation: { } implementation }:
                EntryPointEmission.Emit(host, implementation);
                return;
            case SynthesizedEntryPointBridgeMethodSymbol bridge:
                EntryPointEmission.Emit(host, bridge.AsyncImplementation);
                return;
        }

        switch (method.ContainingType)
        {
            case SynthesizedAsyncStateMachineTypeSymbol machine:
                StateMachineEmission.EmitAsync(host, machine);
                return;
            case SynthesizedIteratorTypeSymbol iterator:
                StateMachineEmission.EmitIterator(host, iterator);
                return;
        }

        if (host.Compilation.TryGetSynthesizedMethodBody(method, BoundTreeView.Lowered, out var synthesized))
        {
            if (method.MethodKind == MethodKind.Constructor)
                ConstructorEmission.EmitSynthesizedPrelude(host);

            host.EmitLoweredBody(synthesized);
            return;
        }

        if (method.DeclaringSyntaxReferences.FirstOrDefault() is not { } reference)
        {
            host.ILGenerator.Emit(OpCodes.Ret);
            return;
        }

        var syntax = reference.GetSyntax();
        var model = host.Compilation.GetSemanticModel(syntax.SyntaxTree!);
        var body = FunctionBodyEmission.GetBlock(method, model, syntax, out var arrow);
        var expression = arrow is null ? null : model.GetBoundNode(arrow, BoundTreeView.Lowered) as BoundExpression;
        host.EmitMethodEntrySequencePointOnce();

        // Declaring locals can publish self into a shared closure. Initialize the
        // receiver first so field stores and the base call use the actual argument.
        if (syntax is BaseConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax or InitializerBlockDeclarationSyntax)
            ConstructorEmission.EmitInitializers(host);

        if (body is not null)
            MethodLocalEmission.Declare(host, scope, body);

        switch (syntax)
        {
            case CompilationUnitSyntax root:
                TopLevelEmission.Emit(host, scope, model, root);
                return;
            case FunctionStatementSyntax or MethodDeclarationSyntax or PropertyDeclarationSyntax or IndexerDeclarationSyntax
                or OperatorDeclarationSyntax or ConversionOperatorDeclarationSyntax or AccessorDeclarationSyntax or FinallyDeclarationSyntax:
                if (body is not null)
                {
                    host.EmitMethodBlock(body);
                    return;
                }
                if (expression is not null && arrow is not null)
                {
                    EmitArrow(host, syntax, arrow, expression);
                    return;
                }
                if (syntax is AccessorDeclarationSyntax)
                {
                    EventAccessorEmission.EmitOrReturn(host);
                    return;
                }
                break;
            case BaseConstructorDeclarationSyntax:
                if (method is not SourceMethodSymbol { DelegatesToSameTypeConstructor: true } delegating ||
                    delegating.ConstructorInitializer?.Constructor.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol)
                    ConstructorEmission.EmitDeclaredBlocks(host, model, syntax);

                if (body is not null)
                    host.EmitMethodBlock(body, includeImplicitReturn: false);
                else if (expression is not null && arrow is not null)
                {
                    EmitArrow(host, syntax, arrow, expression);
                    return;
                }
                break;
            case ParameterlessConstructorDeclarationSyntax or InitializerBlockDeclarationSyntax:
                ConstructorEmission.EmitDeclaredBlocks(host, model, syntax);
                break;
            case EventDeclarationSyntax:
                EventAccessorEmission.EmitOrReturn(host);
                return;
            case ClassDeclarationSyntax or RecordDeclarationSyntax or StructDeclarationSyntax:
                ConstructorEmission.EmitInitializers(host);
                ConstructorEmission.EmitDeclaredBlocks(host, model, syntax);
                break;
            case DelegateDeclarationSyntax:
                break;
            default:
                throw new InvalidOperationException($"Unsupported syntax node in MethodBodyGenerator: {syntax.GetType().Name}");
        }

        host.ILGenerator.Emit(OpCodes.Ret);
    }

    private static void EmitArrow(MethodBodyGenerator host, SyntaxNode declaration, ExpressionSyntax arrow, BoundExpression expression)
    {
        host.EmitSequencePoint(arrow);
        if (declaration is AccessorDeclarationSyntax && host.MethodSymbol.MethodKind != MethodKind.PropertyGet)
        {
            BoundStatement statement = expression is BoundAssignmentExpression assignment
                ? new BoundAssignmentStatement(assignment)
                : new BoundExpressionStatement(expression);
            new StatementGenerator(host.RootGenerator, statement).Emit();
        }
        else
        {
            FunctionBodyEmission.EmitExpression(host, expression, includeReturn: false);
        }

        host.ILGenerator.Emit(OpCodes.Ret);
    }
}
