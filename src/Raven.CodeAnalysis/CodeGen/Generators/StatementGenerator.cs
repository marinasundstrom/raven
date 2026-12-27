using System;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal class StatementGenerator : Generator
{
    private readonly BoundStatement _statement;
    private readonly ImmutableArray<LabelSymbol> _activeLoopLabels;

    public StatementGenerator(Generator parent, BoundStatement statement, ImmutableArray<LabelSymbol> activeLoopLabels = default) : base(parent)
    {
        _statement = statement;
        _activeLoopLabels = activeLoopLabels.IsDefault ? ImmutableArray<LabelSymbol>.Empty : activeLoopLabels;
    }

    public override void Emit()
    {
        if (CodeGenFlags.PrintDebug && CodeGenFlags.PrintEmittedBoundNodes)
            PrintDebug($"Emitting bound statement: {_statement}");

        MethodBodyGenerator.EmitSequencePoint(_statement);

        switch (_statement)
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
                EmitDeclarationStatement(localDeclarationStatement);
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

    private void EmitTryStatement(BoundTryStatement tryStatement)
    {
        ILGenerator.BeginExceptionBlock();

        var exitLabel = MethodBodyGenerator.GetOrCreateReturnLabel();
        var exceptionBaseType = Compilation.GetSpecialType(SpecialType.System_Exception);

        static bool IsExceptionLike(TypeSymbol type, TypeSymbol exceptionBaseType)
        {
            for (var current = type; current is not null; current = current.BaseType)
            {
                if (SymbolEqualityComparer.Default.Equals(current, exceptionBaseType))
                    return true;
            }

            return false;
        }

        var tryScope = new Scope(this);
        tryScope.EnterExceptionRegion(exitLabel);
        new StatementGenerator(tryScope, tryStatement.TryBlock).Emit();

        foreach (var catchClause in tryStatement.CatchClauses)
        {
            var requestedCatchType = catchClause.ExceptionType;
            if (requestedCatchType.TypeKind == TypeKind.Error)
                requestedCatchType = exceptionBaseType;

            var emittedCatchType = IsExceptionLike(requestedCatchType, exceptionBaseType)
                ? requestedCatchType
                : exceptionBaseType;

            var catchScope = new Scope(this);
            catchScope.EnterExceptionRegion(exitLabel);
            IILocal? catchLocalBuilder = null;

            if (catchClause.Local is { } localSymbol)
            {
                var localType = localSymbol.Type;
                if (localType.TypeKind == TypeKind.Error)
                    localType = exceptionBaseType;

                catchLocalBuilder = ILGenerator.DeclareLocal(ResolveClrType(localType));
                catchScope.AddLocal(localSymbol, catchLocalBuilder);
            }

            if (catchClause.Guard is not null)
            {
                EmitCatchFilter(catchClause, catchScope, exceptionBaseType);
                ILGenerator.BeginCatchBlock(null);
            }
            else
            {
                ILGenerator.BeginCatchBlock(ResolveClrType(emittedCatchType));
            }

            if (!IsExceptionLike(requestedCatchType, exceptionBaseType))
            {
                ILGenerator.Emit(OpCodes.Pop);
                ILGenerator.Emit(OpCodes.Rethrow);
                continue;
            }

            if (catchClause.Guard is not null)
            {
                ILGenerator.Emit(OpCodes.Pop);
            }
            else if (catchClause.Local is { } catchLocalSymbol)
            {
                var localType = catchLocalSymbol.Type;
                if (localType.TypeKind == TypeKind.Error)
                    localType = exceptionBaseType;

                if (!SymbolEqualityComparer.Default.Equals(localType, emittedCatchType))
                {
                    var conversion = Compilation.ClassifyConversion(emittedCatchType, localType);
                    if (!conversion.Exists)
                    {
                        ILGenerator.Emit(OpCodes.Pop);
                        ILGenerator.Emit(OpCodes.Rethrow);
                        continue;
                    }

                    if (!conversion.IsIdentity)
                        EmitConversion(emittedCatchType, localType, conversion);
                }

                Debug.Assert(catchLocalBuilder is not null);
                ILGenerator.Emit(OpCodes.Stloc, catchLocalBuilder!);
            }
            else
            {
                ILGenerator.Emit(OpCodes.Pop);
            }

            new StatementGenerator(catchScope, catchClause.Block).Emit();
        }

        if (tryStatement.FinallyBlock is { } finallyBlock)
        {
            ILGenerator.BeginFinallyBlock();
            var finallyScope = new Scope(this);
            finallyScope.EnterExceptionRegion(exitLabel);
            new StatementGenerator(finallyScope, finallyBlock).Emit();
        }

        ILGenerator.EndExceptionBlock();
    }

    private void EmitCatchFilter(
        BoundCatchClause catchClause,
        Scope catchScope,
        TypeSymbol exceptionBaseType)
    {
        ILGenerator.BeginExceptFilterBlock();

        // A CLI filter receives an object. Reject non-exceptions before evaluating the guard.
        var exceptionType = ResolveClrType(exceptionBaseType);
        var rawExceptionLocal = ILGenerator.DeclareLocal(exceptionType);
        var guardFalseLabel = ILGenerator.DefineLabel();
        ILGenerator.Emit(OpCodes.Isinst, exceptionType);
        ILGenerator.Emit(OpCodes.Stloc, rawExceptionLocal);
        ILGenerator.Emit(OpCodes.Ldloc, rawExceptionLocal);
        ILGenerator.Emit(OpCodes.Brfalse, guardFalseLabel);

        var filterScope = new Scope(this);
        filterScope.EnterExceptionRegion(MethodBodyGenerator.GetOrCreateReturnLabel());

        var rawExceptionSymbol = CreateSynthesizedFilterLocal("<>filterEx", exceptionBaseType);
        filterScope.AddLocal(rawExceptionSymbol, rawExceptionLocal);

        if (catchClause.Local is { } localSymbol && catchScope.GetLocal(localSymbol) is { } catchLocalBuilder)
            filterScope.AddLocal(localSymbol, catchLocalBuilder);

        if (catchClause.Pattern is { } pattern)
        {
            var boolType = Compilation.GetSpecialType(SpecialType.System_Boolean);
            var patternTest = new BoundIsPatternExpression(new BoundLocalAccess(rawExceptionSymbol), pattern, boolType);
            new ExpressionGenerator(filterScope, patternTest).EmitBranchOpForCondition(patternTest, guardFalseLabel);
        }

        Debug.Assert(catchClause.Guard is not null);
        new ExpressionGenerator(filterScope, catchClause.Guard, preserveResult: true).Emit2();
        var filterEndLabel = ILGenerator.DefineLabel();
        ILGenerator.Emit(OpCodes.Br, filterEndLabel);
        ILGenerator.MarkLabel(guardFalseLabel);
        ILGenerator.Emit(OpCodes.Ldc_I4_0);
        ILGenerator.MarkLabel(filterEndLabel);
    }

    private SourceLocalSymbol CreateSynthesizedFilterLocal(string name, TypeSymbol type)
    {
        return new SourceLocalSymbol(
            name,
            type,
            isMutable: true,
            MethodSymbol,
            MethodSymbol.ContainingType,
            MethodSymbol.ContainingNamespace,
            Array.Empty<Location>(),
            Array.Empty<SyntaxReference>());
    }

    private void EmitDeclarationStatement(BoundLocalDeclarationStatement localDeclarationStatement)
    {
        foreach (var declarator in localDeclarationStatement.Declarators)
        {
            EmitDeclarator(localDeclarationStatement, declarator);
        }
    }

    private void EmitDeclarator(BoundLocalDeclarationStatement localDeclarationStatement, BoundVariableDeclarator declarator)
    {
        var localSymbol = declarator.Local;
        var localBuilder = GetLocal(localSymbol);

        if (declarator.FixedPinnedLocal is not null && declarator.FixedAddressInitializer is not null)
        {
            EmitFixedDeclarator(localSymbol, localBuilder, declarator);
            return;
        }

        if (declarator.Initializer is not null)
        {
            // If the local is hoisted into the shared outer-method closure (reference-based capture),
            // store the initializer value directly into the closure field instead of a stack slot.
            // We load the closure *before* emitting the initializer so the IL stack is:
            //   [closure_ref] [value] → stfld  (no temp needed).
            if (localBuilder is null &&
                MethodBodyGenerator.GetCapturedField(localSymbol) is { } capture)
            {
                var initType = declarator.Initializer.Type;
                if (initType?.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
                {
                    MethodBodyGenerator.EmitLoadCaptureOwner(capture);

                    new ExpressionGenerator(this, declarator.Initializer, preserveResult: true).Emit2();

                    var exprType = declarator.Initializer.Type;

                    // Apply implicit conversion if the expression and local types differ.
                    if (exprType is not null && localSymbol.Type is not null &&
                        !SymbolEqualityComparer.Default.Equals(exprType, localSymbol.Type))
                    {
                        var conv = Compilation.ClassifyConversion(exprType, localSymbol.Type);
                        if (conv.Exists && !conv.IsIdentity)
                            EmitConversion(exprType, localSymbol.Type, conv);
                    }

                    ILGenerator.Emit(OpCodes.Stfld, capture.Field);
                }
                return;
            }

            var initType2 = declarator.Initializer.Type;
            var discardValue = localBuilder is null && initType2?.SpecialType is (SpecialType.System_Void or SpecialType.System_Unit);
            var preserveResult = !discardValue;
            if (localBuilder is null &&
                localSymbol is SourceFunctionValueSymbol &&
                declarator.Initializer is BoundFunctionExpression)
            {
                // Function-value aliases keep method semantics and avoid delegate materialization.
                preserveResult = false;
            }

            new ExpressionGenerator(this, declarator.Initializer, preserveResult).Emit2();

            var expressionType = declarator.Initializer.Type;

            // If the local wasn't declared (e.g., the initializer returns early or is a discard),
            // there's nothing to store.
            if (localBuilder is null)
            {
                if (expressionType is null ||
                    expressionType.SpecialType is SpecialType.System_Void or SpecialType.System_Unit)
                {
                    return;
                }

                ILGenerator.Emit(OpCodes.Pop);
                return;
            }

            if (localSymbol.Type is NullableTypeSymbol nullableLocal &&
                nullableLocal.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
            {
                var localClr = ResolveClrType(localSymbol.Type);
                if (expressionType?.TypeKind == TypeKind.Null)
                {
                    ILGenerator.Emit(OpCodes.Pop);
                    ILGenerator.Emit(OpCodes.Ldloca, localBuilder);
                    ILGenerator.Emit(OpCodes.Initobj, localClr);
                    EmitSubmissionVariableStore(localSymbol, localBuilder);
                    return;
                }

                if (expressionType is NullableTypeSymbol)
                {
                    ILGenerator.Emit(OpCodes.Stloc, localBuilder);
                    EmitSubmissionVariableStore(localSymbol, localBuilder);
                    return;
                }

                var underlyingClr = ResolveClrType(nullableLocal.UnderlyingType);
                var temp = ILGenerator.DeclareLocal(underlyingClr);
                ILGenerator.Emit(OpCodes.Stloc, temp);
                ILGenerator.Emit(OpCodes.Ldloca, localBuilder);
                ILGenerator.Emit(OpCodes.Ldloc, temp);

                var ctor = ValueConversionEmission.GetNullableConstructor(localClr, underlyingClr);
                ILGenerator.Emit(OpCodes.Call, ctor);
                EmitSubmissionVariableStore(localSymbol, localBuilder);
                return;
            }

            var finalType = expressionType;

            if (expressionType is not null &&
                localSymbol.Type is not null &&
                !SymbolEqualityComparer.Default.Equals(expressionType, localSymbol.Type))
            {
                var conversion = Compilation.ClassifyConversion(expressionType, localSymbol.Type);
                if (conversion.Exists && !conversion.IsIdentity)
                {
                    EmitConversion(expressionType, localSymbol.Type, conversion);
                    finalType = localSymbol.Type;
                }
            }

            if (finalType is not null &&
                localSymbol.Type is not null &&
                finalType.IsValueType &&
                localSymbol.Type.SpecialType is SpecialType.System_Object)
            {
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(finalType));
            }

            ILGenerator.Emit(OpCodes.Stloc, localBuilder);
            EmitSubmissionVariableStore(localSymbol, localBuilder);
            return;
        }

        if (localBuilder is null || localSymbol.Type is null || !localSymbol.Type.IsValueType)
            return;

        // Value-type locals that are later addressed (ldloca) must be explicitly initialized
        // to satisfy IL verification in all control-flow shapes.
        ILGenerator.Emit(OpCodes.Ldloca, localBuilder);
        ILGenerator.Emit(OpCodes.Initobj, ResolveClrType(localSymbol.Type));
        EmitSubmissionVariableStore(localSymbol, localBuilder);
    }

    private void EmitSubmissionVariableStore(LocalSymbol localSymbol, IILocal localBuilder)
    {
        _ = SubmissionCodeGenerator.TryEmitCurrentVariableStore(this, localSymbol, localBuilder);
    }

    private void EmitFixedDeclarator(LocalSymbol localSymbol, IILocal? localBuilder, BoundVariableDeclarator declarator)
    {
        if (localBuilder is null || declarator.FixedPinnedLocal is null || declarator.FixedAddressInitializer is null)
            return;

        var pinnedLocalBuilder = GetLocal(declarator.FixedPinnedLocal);
        if (pinnedLocalBuilder is null)
            return;

        new ExpressionGenerator(this, declarator.FixedAddressInitializer, preserveResult: true).Emit2();
        ILGenerator.Emit(OpCodes.Stloc, pinnedLocalBuilder);
        ILGenerator.Emit(OpCodes.Ldloc, pinnedLocalBuilder);
        ILGenerator.Emit(OpCodes.Conv_U);
        ILGenerator.Emit(OpCodes.Stloc, localBuilder);
    }

}
