using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodBlockEmission
{
    private static readonly ConstructorInfo MissingReturnConstructor =
        typeof(InvalidOperationException).GetConstructor([typeof(string)])
            ?? throw new MissingMethodException(typeof(InvalidOperationException).FullName, ".ctor");

    internal static void Emit(MethodBodyGenerator host, Scope parent, BoundBlockStatement block,
        bool methodBody, bool includeImplicitReturn)
    {
        var scope = new Scope(parent, block.LocalsToDispose);
        var explicitScope = !methodBody && block.IntroduceILScope;
        if (explicitScope)
            host.ILGenerator.BeginScope();

        try
        {
            EmitStatements(host, scope, block, methodBody && includeImplicitReturn);
        }
        finally
        {
            if (explicitScope)
                host.ILGenerator.EndScope();
        }
    }

    private static void EmitStatements(MethodBodyGenerator host, Scope scope, BoundBlockStatement block, bool finishMethod)
    {
        // Lowering can introduce new locals. Register forward labels before choosing branch or leave.
        MethodLocalEmission.Declare(host, scope, block);
        var statements = block.Statements as IReadOnlyList<BoundStatement> ?? block.Statements.ToArray();
        for (var i = 0; i < statements.Count; i++)
        {
            if (statements[i] is BoundLabeledStatement labeled)
                host.RegisterLabelScope(labeled.Label, scope);
        }

        var returnType = finishMethod ? host.GetEffectiveReturnTypeForEmission() : null;
        for (var i = 0; i < statements.Count; i++)
        {
            var statement = statements[i];
            if (returnType is not null && i == statements.Count - 1 && statement is BoundExpressionStatement &&
                ImplicitReturnRewriter.IsImplicitReturnCandidate(returnType,
                    host.Compilation.GetSpecialType(SpecialType.System_Unit), block, out var candidate))
            {
                new StatementGenerator(scope, new BoundReturnStatement(candidate.Expression)).Emit();
                return;
            }

            new StatementGenerator(scope, statement).Emit();
        }

        DisposalEmission.EmitLocals(scope, block.LocalsToDispose);
        var il = host.ILGenerator;
        if (host.ReturnLabel is { } exit)
        {
            il.MarkLabel(exit);
            if (finishMethod)
            {
                if (host.ReturnValueLocal is { } local)
                    il.Emit(OpCodes.Ldloc, local);
                il.Emit(OpCodes.Ret);
                return;
            }
        }

        if (!finishMethod || (statements.Count > 0 && Terminates(statements[^1])))
            return;

        if (returnType is null or { SpecialType: SpecialType.System_Void or SpecialType.System_Unit })
        {
            EmitImplicitReturn(host);
            return;
        }

        // Keep IL verifiable when a non-void member can fall through.
        il.Emit(OpCodes.Ldstr, "Control reached end of non-void member without returning a value.");
        il.Emit(OpCodes.Newobj, MissingReturnConstructor);
        il.Emit(OpCodes.Throw);
    }

    internal static bool Terminates(BoundStatement statement) => statement switch
    {
        BoundReturnStatement or BoundThrowStatement => true,
        BoundExpressionStatement { Expression: BoundInvocationExpression call } => BoundNodeFacts.IsTerminalRuntimeFault(call.Method),
        BoundExpressionStatement { Expression: BoundReturnExpression or BoundThrowExpression } => true,
        BoundBlockStatement block => block.Statements.LastOrDefault() is { } last && Terminates(last),
        BoundIfStatement { ElseNode: { } alternative } branch => Terminates(branch.ThenNode) && Terminates(alternative),
        _ => false
    };

    internal static void EmitTopLevel(MethodBodyGenerator host, Scope parent, SemanticModel model,
        IEnumerable<StatementSyntax> statements, ImmutableArray<LocalSymbol> locals)
    {
        var scope = locals.IsDefaultOrEmpty ? parent : new Scope(parent, locals);
        var empty = true;
        foreach (var syntax in statements)
        {
            empty = false;
            if (model.GetBoundNode(syntax, BoundTreeView.Lowered) is BoundStatement statement)
                new StatementGenerator(scope, statement).Emit();
        }

        if (!empty)
            DisposalEmission.EmitLocals(scope, locals);

        if (empty || host.GetEffectiveReturnTypeForEmission() is null or { SpecialType: SpecialType.System_Void or SpecialType.System_Unit })
            EmitImplicitReturn(host);
    }

    private static void EmitImplicitReturn(MethodBodyGenerator host)
    {
        host.EmitDebugNop();
        if (host.RequiresUnitReturnValue)
        {
            var unit = new BoundUnitExpression(host.Compilation.GetSpecialType(SpecialType.System_Unit));
            new ExpressionGenerator(host.RootGenerator, unit).Emit();
        }
        host.ILGenerator.Emit(OpCodes.Ret);
    }
}
