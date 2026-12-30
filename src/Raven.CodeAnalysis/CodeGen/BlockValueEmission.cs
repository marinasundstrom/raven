using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class BlockValueEmission
{
    internal static void Emit(ExpressionGenerator host, BoundBlockExpression block, bool preserveResult)
    {
        var scope = new Scope(host, block.LocalsToDispose);
        var il = host.ILGenerator;
        var explicitScope = block.IntroduceILScope && !host.IsInsideExceptionHandler;
        if (explicitScope)
            il.BeginScope();
        try
        {
            // BoundBlockExpression already materializes its statements as an immutable array.
            var statements = block.Statements.ToImmutableArray();
            var count = statements.Length;
            if (count > 0)
                host.MethodBodyGenerator.DeclareLocals(scope, block.Statements);

            BoundExpression? result = null;
            if (count > 0 && statements[^1] is BoundExpressionStatement trailing &&
                trailing.Expression.Type?.SpecialType is not SpecialType.System_Void)
            {
                result = trailing.Expression;
                count--;
            }

            // Forward branches need their destination scope before any statement runs.
            for (var i = 0; i < count; i++)
                if (statements[i] is BoundLabeledStatement labeled)
                    host.MethodBodyGenerator.RegisterLabelScope(labeled.Label, scope);

            for (var i = 0; i < count; i++)
                new StatementGenerator(scope, statements[i]).Emit();

            IILocal? slot = null;
            var reloadNull = false;
            if (result is not null)
            {
                slot = ReusableLocal(scope, block, result);
                if (slot is null)
                {
                    new ExpressionGenerator(scope, result).Emit();
                    if (BoundNodeFacts.IsAbruptExpression(result))
                        return;

                    if (result.Type is { TypeKind: TypeKind.Null })
                    {
                        // Keep the verifier's null type across cleanup.
                        il.Emit(OpCodes.Pop);
                        reloadNull = true;
                    }
                    else if (result.Type is { } type)
                    {
                        slot = il.DeclareLocal(host.ResolveClrType(type));
                        il.Emit(OpCodes.Stloc, slot);
                    }
                }
            }

            DisposalEmission.EmitLocals(scope, block.LocalsToDispose);
            if (!preserveResult)
                return;

            if (slot is not null)
                il.Emit(OpCodes.Ldloc, slot);
            else if (reloadNull)
                il.Emit(OpCodes.Ldnull);
            else if (block.Type.SpecialType == SpecialType.System_Unit)
                host.EmitUnitValue();
        }
        finally
        {
            if (explicitScope)
                il.EndScope();
        }
    }

    private static IILocal? ReusableLocal(Scope scope, BoundBlockExpression block, BoundExpression result)
    {
        // Captures live in closure fields. A disposed local must be read before cleanup.
        if (result is not BoundLocalAccess access || result.Type?.TypeKind == TypeKind.Null ||
            scope.MethodBodyGenerator.GetCapturedField(access.Local) is not null)
            return null;

        foreach (var disposed in block.LocalsToDispose)
            if (SymbolEqualityComparer.Default.Equals(disposed, access.Local))
                return null;

        return scope.GetLocal(access.Local);
    }
}
