using System;
using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class StatementGenerator(Generator parent, BoundStatement statement,
    ImmutableArray<LabelSymbol> activeLoopLabels = default) : Generator(parent)
{
    private readonly ImmutableArray<LabelSymbol> _activeLoopLabels =
        activeLoopLabels.IsDefault ? ImmutableArray<LabelSymbol>.Empty : activeLoopLabels;

    public override void Emit()
    {
        if (CodeGenFlags.PrintDebug && CodeGenFlags.PrintEmittedBoundNodes)
            PrintDebug($"Emitting bound statement: {statement}");

        MethodBodyGenerator.EmitSequencePoint(statement);

        switch (statement)
        {
            case BoundReturnStatement returnStatement:
                StatementValueEmission.EmitReturn(this, returnStatement.Expression);
                break;

            case BoundThrowStatement throwStatement:
                StatementValueEmission.EmitThrow(this, throwStatement.Expression);
                break;

            case BoundExpressionStatement expressionStatement:
                StatementValueEmission.EmitExpression(this, expressionStatement.Expression);
                break;

            case BoundAssignmentStatement assignmentStatement:
                StatementValueEmission.EmitAssignment(this, assignmentStatement.Expression);
                break;

            case BoundLocalDeclarationStatement localDeclarationStatement:
                foreach (var declarator in localDeclarationStatement.Declarators)
                    EmitDeclarator(declarator);
                break;

            case BoundIfStatement ifStatement:
                StatementBranchEmission.EmitIf(this, ifStatement);
                break;

            case BoundForStatement forStatement:
                ForLoopEmission.Emit(this, forStatement, _activeLoopLabels);
                break;

            case BoundBreakStatement breakStatement:
                StatementBranchEmission.EmitLoopBranch(this, breakStatement.TargetLabel, isContinue: false);
                break;

            case BoundContinueStatement continueStatement:
                StatementBranchEmission.EmitLoopBranch(this, continueStatement.TargetLabel, isContinue: true);
                break;

            case BoundTryStatement tryStatement:
                EmitTryStatement(tryStatement);
                break;

            case BoundBlockStatement blockStatement:
                StatementBranchEmission.EmitBlock(this, blockStatement);
                break;

            case BoundLabeledStatement labeledStatement:
                StatementBranchEmission.EmitLabeled(this, labeledStatement, _activeLoopLabels);
                break;

            case BoundGotoStatement gotoStatement:
                StatementBranchEmission.EmitGoto(this, gotoStatement);
                break;

            case BoundConditionalGotoStatement conditionalGotoStatement:
                StatementBranchEmission.EmitConditionalGoto(this, conditionalGotoStatement);
                break;

            case BoundMatchStatement:
                throw new InvalidOperationException("BoundMatchStatement should be lowered before code generation.");
        }
    }

    private void EmitTryStatement(BoundTryStatement node)
    {
        var il = ILGenerator;
        il.BeginExceptionBlock();
        var exit = MethodBodyGenerator.GetOrCreateReturnLabel();
        new StatementGenerator(CreateRegion(exit), node.TryBlock).Emit();

        if (!node.CatchClauses.IsEmpty)
        {
            var exception = Compilation.GetSpecialType(SpecialType.System_Exception);
            foreach (var clause in node.CatchClauses)
                EmitCatch(clause, exception, exit);
        }

        if (node.FinallyBlock is { } finallyBlock)
        {
            il.BeginFinallyBlock();
            new StatementGenerator(CreateRegion(exit), finallyBlock).Emit();
        }
        il.EndExceptionBlock();
    }

    private Scope CreateRegion(ILLabel exit)
    {
        var scope = new Scope(this);
        scope.EnterExceptionRegion(exit);
        return scope;
    }

    private static bool IsExceptionLike(TypeSymbol type, TypeSymbol exception)
    {
        for (var current = type; current is not null; current = current.BaseType)
        {
            if (SymbolEqualityComparer.Default.Equals(current, exception))
                return true;
        }
        return false;
    }

    private void EmitCatch(BoundCatchClause clause, TypeSymbol exception, ILLabel exit)
    {
        var il = ILGenerator;
        var requested = clause.ExceptionType.TypeKind == TypeKind.Error ? exception : clause.ExceptionType;
        var valid = IsExceptionLike(requested, exception);
        var scope = CreateRegion(exit);
        var localType = clause.Local?.Type is { TypeKind: not TypeKind.Error } type ? type : exception;
        IILocal? storage = null;
        if (clause.Local is { } local)
        {
            storage = il.DeclareLocal(ResolveClrType(localType));
            scope.AddLocal(local, storage);
        }

        if (clause.Guard is { } guard)
        {
            EmitCatchFilter(clause, guard, storage, exception, exit);
            il.BeginCatchBlock(null);
        }
        else
        {
            il.BeginCatchBlock(ResolveClrType(valid ? requested : exception));
        }

        if (!valid)
        {
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Rethrow);
            return;
        }

        if (clause.Guard is null && storage is not null)
        {
            if (!SymbolEqualityComparer.Default.Equals(localType, requested))
            {
                var conversion = Compilation.ClassifyConversion(requested, localType);
                if (!conversion.Exists)
                {
                    il.Emit(OpCodes.Pop);
                    il.Emit(OpCodes.Rethrow);
                    return;
                }
                if (!conversion.IsIdentity)
                    EmitConversion(requested, localType, conversion);
            }
            il.Emit(OpCodes.Stloc, storage);
        }
        else
        {
            il.Emit(OpCodes.Pop);
        }

        new StatementGenerator(scope, clause.Block).Emit();
    }

    private void EmitCatchFilter(BoundCatchClause clause, BoundExpression guard, IILocal? storage,
        TypeSymbol exception, ILLabel exit)
    {
        var il = ILGenerator;
        il.BeginExceptFilterBlock();
        var reject = il.DefineLabel();
        var scope = CreateRegion(exit);
        if (clause.Local is { } local && storage is not null)
            scope.AddLocal(local, storage);

        // A CLI filter receives an object. Only a pattern needs to reload the exception.
        var clr = ResolveClrType(exception);
        il.Emit(OpCodes.Isinst, clr);
        if (clause.Pattern is { } pattern)
        {
            var raw = il.DeclareLocal(clr);
            il.Emit(OpCodes.Stloc, raw);
            il.Emit(OpCodes.Ldloc, raw);
            il.Emit(OpCodes.Brfalse, reject);
            var method = MethodSymbol;
            var symbol = new SourceLocalSymbol("<>filterEx", exception, true, method,
                method.ContainingType, method.ContainingNamespace, [], [], isImplicitlyDeclared: true);
            scope.AddLocal(symbol, raw);
            var test = new BoundIsPatternExpression(new BoundLocalAccess(symbol), pattern,
                Compilation.GetSpecialType(SpecialType.System_Boolean));
            new ExpressionGenerator(scope, test).EmitBranchOpForCondition(test, reject);
        }
        else
        {
            il.Emit(OpCodes.Brfalse, reject);
        }

        new ExpressionGenerator(scope, guard).Emit();
        var end = il.DefineLabel();
        il.Emit(OpCodes.Br, end);
        il.MarkLabel(reject);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(end);
    }

    private void EmitDeclarator(BoundVariableDeclarator declarator)
    {
        var local = declarator.Local;
        var storage = GetLocal(local);
        var il = ILGenerator;
        if (declarator.FixedPinnedLocal is { } pinned && declarator.FixedAddressInitializer is { } address)
        {
            if (storage is not null && GetLocal(pinned) is { } pointer)
            {
                new ExpressionGenerator(this, address).Emit();
                il.Emit(OpCodes.Stloc, pointer);
                il.Emit(OpCodes.Ldloc, pointer);
                il.Emit(OpCodes.Conv_U);
                il.Emit(OpCodes.Stloc, storage);
            }
            return;
        }

        var target = local.Type;
        if (declarator.Initializer is not { } initializer)
        {
            if (storage is null || !target.IsValueType)
                return;
            // Addressed value locals must be initialized on every path.
            il.Emit(OpCodes.Ldloca, storage);
            il.Emit(OpCodes.Initobj, ResolveClrType(target));
        }
        else
        {
            var source = initializer.Type;
            if (storage is null)
            {
                EmitUnstoredInitializer(local, initializer, source);
                return;
            }

            new ExpressionGenerator(this, initializer).Emit();
            if (target is NullableTypeSymbol nullable &&
                nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
            {
                EmitNullableStore(storage, nullable, source);
            }
            else
            {
                var result = EmitInitializerConversion(source, target);
                if (result?.IsValueType == true && target.SpecialType == SpecialType.System_Object)
                    il.Emit(OpCodes.Box, ResolveClrType(result));
                il.Emit(OpCodes.Stloc, storage);
            }
        }

        SubmissionCodeGenerator.TryEmitCurrentVariableStore(this, local, storage);
    }

    private void EmitUnstoredInitializer(LocalSymbol local, BoundExpression initializer, TypeSymbol? source)
    {
        var noValue = source?.SpecialType is SpecialType.System_Void or SpecialType.System_Unit;
        if (MethodBodyGenerator.GetCapturedField(local) is { } capture && !noValue)
        {
            // Load the owner first so the initializer can be stored directly in the closure.
            MethodBodyGenerator.EmitLoadCaptureOwner(capture);
            new ExpressionGenerator(this, initializer).Emit();
            EmitInitializerConversion(source, local.Type);
            ILGenerator.Emit(OpCodes.Stfld, capture.Field);
            return;
        }

        var alias = local is SourceFunctionValueSymbol && initializer is BoundFunctionExpression;
        new ExpressionGenerator(this, initializer, preserveResult: !noValue && !alias).Emit();
        if (source is not null && !noValue)
            ILGenerator.Emit(OpCodes.Pop);
    }

    private TypeSymbol? EmitInitializerConversion(TypeSymbol? source, TypeSymbol target)
    {
        if (source is null || SymbolEqualityComparer.Default.Equals(source, target))
            return source;

        var conversion = Compilation.ClassifyConversion(source, target);
        if (!conversion.Exists || conversion.IsIdentity)
            return source;

        EmitConversion(source, target, conversion);
        return target;
    }

    private void EmitNullableStore(IILocal storage, NullableTypeSymbol target, TypeSymbol? source)
    {
        var il = ILGenerator;
        if (source?.TypeKind == TypeKind.Null)
        {
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldloca, storage);
            il.Emit(OpCodes.Initobj, ResolveClrType(target));
            return;
        }

        if (source is not NullableTypeSymbol)
        {
            var ctor = ValueConversionEmission.GetNullableConstructor(
                ResolveClrType(target), ResolveClrType(target.UnderlyingType));
            il.Emit(OpCodes.Newobj, ctor);
        }
        il.Emit(OpCodes.Stloc, storage);
    }
}
