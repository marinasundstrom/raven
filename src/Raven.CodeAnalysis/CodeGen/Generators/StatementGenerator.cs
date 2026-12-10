using System;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Reflection;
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
                EmitReturnStatement(returnStatement);
                break;

            case BoundThrowStatement throwStatement:
                EmitThrowStatement(throwStatement);
                break;

            case BoundExpressionStatement expressionStatement:
                EmitExpressionStatement(expressionStatement);
                break;

            case BoundAssignmentStatement assignmentStatement:
                EmitAssignmentStatement(assignmentStatement);
                break;

            case BoundLocalDeclarationStatement localDeclarationStatement:
                EmitDeclarationStatement(localDeclarationStatement);
                break;

            case BoundIfStatement ifStatement:
                EmitIfStatement(ifStatement);
                break;

            case BoundForStatement forStatement:
                EmitForStatement(forStatement);
                break;

            case BoundBreakStatement breakStatement:
                EmitBreakStatement(breakStatement);
                break;

            case BoundContinueStatement continueStatement:
                EmitContinueStatement(continueStatement);
                break;

            case BoundTryStatement tryStatement:
                EmitTryStatement(tryStatement);
                break;

            case BoundBlockStatement blockStatement:
                EmitBlockStatement(blockStatement);
                break;

            case BoundLabeledStatement labeledStatement:
                EmitLabeledStatement(labeledStatement);
                break;

            case BoundGotoStatement gotoStatement:
                EmitGotoStatement(gotoStatement);
                break;

            case BoundConditionalGotoStatement conditionalGotoStatement:
                EmitConditionalGotoStatement(conditionalGotoStatement);
                break;

            case BoundMatchStatement:
                throw new InvalidOperationException("BoundMatchStatement should be lowered before code generation.");
        }
    }

    private void EmitIfStatement(BoundIfStatement ifStatement)
    {
        var scope = new Scope(this);
        var hasElse = ifStatement.ElseNode is not null;
        var thenTerminates = IsTerminatingStatement(ifStatement.ThenNode);
        var elseTerminates = hasElse && IsTerminatingStatement(ifStatement.ElseNode!);
        var bothBranchesTerminate = hasElse && thenTerminates && elseTerminates;
        var endLabel = ILGenerator.DefineLabel();
        var elseLabel = hasElse
            ? ILGenerator.DefineLabel()
            : endLabel;

        new ExpressionGenerator(scope, ifStatement.Condition)
            .EmitBranchOpForCondition(ifStatement.Condition, elseLabel);

        new StatementGenerator(scope, ifStatement.ThenNode).Emit();

        if (hasElse)
        {
            if (!IsTerminatingStatement(ifStatement.ThenNode))
                ILGenerator.Emit(OpCodes.Br, endLabel);

            ILGenerator.MarkLabel(elseLabel);
            new StatementGenerator(new Scope(this), ifStatement.ElseNode!).Emit();

            if (bothBranchesTerminate)
                return;
        }

        ILGenerator.MarkLabel(endLabel);
        MethodBodyGenerator.EmitDebugNop();
    }

    private void EmitBreakStatement(BoundBreakStatement breakStatement)
    {
        EmitLoopBranch(breakStatement.TargetLabel, isContinue: false);
    }

    private void EmitContinueStatement(BoundContinueStatement continueStatement)
    {
        EmitLoopBranch(continueStatement.TargetLabel, isContinue: true);
    }

    private void EmitLoopBranch(LabelSymbol? targetLabel, bool isContinue)
    {
        Scope? sourceScope = null;
        for (Generator? current = this; current is not null; current = current.Parent)
        {
            if (current is not Scope scope)
                continue;

            sourceScope ??= scope;
            ILLabel label;
            var found = isContinue
                ? targetLabel is null ? scope.TryGetContinueLabel(out label) : scope.TryGetContinueLabel(targetLabel, out label)
                : targetLabel is null ? scope.TryGetBreakLabel(out label) : scope.TryGetBreakLabel(targetLabel, out label);
            if (!found)
                continue;

            EmitScopeDisposals(sourceScope, scope);
            ILGenerator.Emit(ReferenceEquals(sourceScope.ExceptionRegion, scope.ExceptionRegion)
                ? OpCodes.Br : OpCodes.Leave, label);
            return;
        }
    }

    private static bool IsTerminatingStatement(BoundStatement statement)
    {
        return statement switch
        {
            BoundReturnStatement => true,
            BoundThrowStatement => true,
            BoundExpressionStatement { Expression: BoundInvocationExpression invocation }
                when BoundNodeFacts.IsTerminalRuntimeFault(invocation.Method) => true,
            BoundExpressionStatement { Expression: BoundReturnExpression or BoundThrowExpression } => true,
            BoundBlockStatement block when block.Statements.Any() => IsTerminatingStatement(block.Statements.Last()),
            BoundIfStatement { ElseNode: not null } nestedIf =>
                IsTerminatingStatement(nestedIf.ThenNode) &&
                IsTerminatingStatement(nestedIf.ElseNode!),
            _ => false,
        };
    }

    private IILocal SpillValueToLocalIfNeeded(Type clrType, EmitInfo info)
    {
        // If the expression already came directly from an existing local (and we didn't spill),
        // reuse that local instead of introducing an intermediate temp.
        if (info.Local is not null && !info.WasCaptured && !info.WasSpilledToLocal)
        {
            // Clear the emitted value from the stack; we will reload from the local as needed.
            ILGenerator.Emit(OpCodes.Pop);
            return info.Local;
        }

        var tmp = ILGenerator.DeclareLocal(clrType);
        ILGenerator.Emit(OpCodes.Stloc, tmp);
        return tmp;
    }

    private void EmitReturnStatement(BoundReturnStatement returnStatement)
    {
        if (TryGetAsyncMoveNextMembers(out var asyncMembers) && returnStatement.Expression is not null)
        {
            EmitAsyncMoveNextReturn(returnStatement, asyncMembers);
            return;
        }

        var localsToDispose = EnumerateLocalsToDispose().ToImmutableArray();
        var returnType = GetEffectiveReturnTypeForEmission();
        var expression = returnStatement.Expression;
        TypeSymbol? expressionType = expression?.Type;
        var expressionEmitInfo = EmitInfo.None;
        IILocal? resultTemp = null;

        var isVoidLikeReturn = returnType.SpecialType == SpecialType.System_Void ||
            (returnType.SpecialType == SpecialType.System_Unit && !MethodBodyGenerator.RequiresUnitReturnValue);
        var hasExceptionExit = TryGetExceptionExitLabel(out _);
        var forceDiscriminatedUnionReturnConversion = false;
        TypeSymbol? forcedConversionSourceType = null;

        if (expression is not null)
        {
            if (expression is BoundConversionExpression { Conversion.IsUnion: true } duConversion &&
                !isVoidLikeReturn)
            {
                expression = duConversion.Expression;
                expressionType = expression.Type;
                forceDiscriminatedUnionReturnConversion = true;
                forcedConversionSourceType = expressionType;
            }

            var preserveResult = !isVoidLikeReturn;
            expressionEmitInfo = new ExpressionGenerator(this, expression, preserveResult).Emit2();

            if (preserveResult && localsToDispose.Length > 0 && expressionType is not null)
            {
                var clrType = ResolveClrType(expressionType);
                resultTemp = SpillValueToLocalIfNeeded(clrType, expressionEmitInfo);
            }
        }

        EmitDispose(localsToDispose);

        if (expression is not null && !isVoidLikeReturn)
        {
            if (resultTemp is not null)
                ILGenerator.Emit(OpCodes.Ldloc, resultTemp);

            if (forceDiscriminatedUnionReturnConversion &&
                forcedConversionSourceType is not null)
            {
                var conversion = Compilation.ClassifyConversion(forcedConversionSourceType, returnType);
                if (conversion.Exists && !conversion.IsIdentity)
                {
                    EmitConversion(forcedConversionSourceType, returnType, conversion);
                    expressionType = returnType;
                }
            }
            else if (expressionType is not null &&
                     RequiresNullableProjectionConversion(expressionType, returnType))
            {
                var conversion = Compilation.ClassifyConversion(expressionType, returnType);
                if (conversion.Exists)
                {
                    EmitConversion(expressionType, returnType, conversion);
                    expressionType = returnType;
                }
            }

            if (expressionType?.IsValueType == true &&
                returnType.SpecialType is SpecialType.System_Object)
            {
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(expressionType));
            }

            if (hasExceptionExit)
            {
                var returnValueLocal = MethodBodyGenerator.EnsureReturnValueLocal();
                ILGenerator.Emit(OpCodes.Stloc, returnValueLocal);
            }
        }
        else if (expression is not null && isVoidLikeReturn)
        {
            // Defensive: void-like returns should not carry a value on the stack.
            // Some expressions emitted with preserveResult=false already leave no value.
            if (expressionEmitInfo.HasValueOnStack)
                ILGenerator.Emit(OpCodes.Pop);
            expressionType = null;
        }

        if (hasExceptionExit)
        {
            ILGenerator.Emit(OpCodes.Leave, MethodBodyGenerator.GetOrCreateReturnLabel());
        }
        else
        {
            ILGenerator.Emit(OpCodes.Ret);
        }
    }

    private TypeSymbol GetEffectiveReturnTypeForEmission()
    {
        if (!Compilation.IsRuntimeAsyncEnabled || !MethodSymbol.IsAsync)
            return MethodSymbol.ReturnType;

        return AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, MethodSymbol.ReturnType)
            ?? MethodSymbol.ReturnType;
    }

    private void EmitAsyncMoveNextReturn(BoundReturnStatement returnStatement, SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers members)
    {
        var localsToDispose = EnumerateLocalsToDispose().ToImmutableArray();
        var expression = returnStatement.Expression!;
        var expressionType = expression.Type;
        IILocal? resultTemp = null;
        var info = new ExpressionGenerator(this, expression, preserveResult: true).Emit2();

        if (expressionType is not null)
        {
            var clrType = ResolveClrType(expressionType);
            resultTemp = SpillValueToLocalIfNeeded(clrType, info);
        }

        EmitDispose(localsToDispose);

        ILGenerator.Emit(OpCodes.Ldarg_0);
        ILGenerator.Emit(OpCodes.Ldc_I4, -2);
        var stateFieldInfo = (FieldInfo)MethodGenerator.TypeGenerator.CodeGen.GetMemberBuilder((SourceFieldSymbol)members.StateField);
        ILGenerator.Emit(OpCodes.Stfld, stateFieldInfo);

        var setResultMethod = members.StateMachineBuilderMembers.SetResult;
        if (setResultMethod is not null && resultTemp is not null)
        {
            ILGenerator.Emit(OpCodes.Ldarg_0);
            var builderFieldInfo = (FieldInfo)MethodGenerator.TypeGenerator.CodeGen.GetMemberBuilder((SourceFieldSymbol)members.BuilderField);
            ILGenerator.Emit(OpCodes.Ldflda, builderFieldInfo);
            ILGenerator.Emit(OpCodes.Ldloc, resultTemp);

            if (expressionType is not null &&
                !SymbolEqualityComparer.Default.Equals(expressionType, MethodSymbol.ReturnType))
            {
                var conversion = Compilation.ClassifyConversion(expressionType, MethodSymbol.ReturnType);
                if (conversion.Exists && !conversion.IsIdentity)
                {
                    EmitConversion(expressionType, MethodSymbol.ReturnType, conversion);
                }
            }

            ILGenerator.Emit(OpCodes.Call, GetMethodInfo(setResultMethod));
        }

        if (TryGetExceptionExitLabel(out _))
            ILGenerator.Emit(OpCodes.Leave, MethodBodyGenerator.GetOrCreateReturnLabel());
        else
            ILGenerator.Emit(OpCodes.Ret);
    }

    private bool TryGetAsyncMoveNextMembers(out SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers members)
    {
        members = default;

        if (MethodSymbol is not MethodSymbol method)
            return false;

        if (method.ContainingType is SynthesizedAsyncStateMachineTypeSymbol stateMachine)
        {
            if (!SymbolEqualityComparer.Default.Equals(method, stateMachine.MoveNextMethod))
                return false;

            members = stateMachine.GetConstructedMembers(stateMachine.AsyncMethod);
            return true;
        }

        if (method.ContainingType is ConstructedNamedTypeSymbol constructed
            && constructed.ConstructedFrom is SynthesizedAsyncStateMachineTypeSymbol constructedStateMachine)
        {
            members = constructedStateMachine.GetConstructedMembers(constructedStateMachine.AsyncMethod);
            return SymbolEqualityComparer.Default.Equals(method.OriginalDefinition, members.MoveNext.OriginalDefinition);
        }

        return false;
    }

    private void EmitThrowStatement(BoundThrowStatement throwStatement)
    {
        var localsToDispose = EnumerateLocalsToDispose().ToImmutableArray();
        var expression = throwStatement.Expression;
        if (expression is null)
        {
            EmitDispose(localsToDispose);
            ILGenerator.Emit(OpCodes.Rethrow);
            return;
        }
        var expressionType = expression.Type;

        IILocal? resultTemp = null;
        var hasValueOnStack = true;

        var info = new ExpressionGenerator(this, expression).Emit2();

        if (localsToDispose.Length > 0 && expressionType is { TypeKind: not TypeKind.Error })
        {
            var clrType = ResolveClrType(expressionType);
            resultTemp = SpillValueToLocalIfNeeded(clrType, info);
            hasValueOnStack = false;
        }
        else if (localsToDispose.Length > 0)
        {
            ILGenerator.Emit(OpCodes.Pop);
            hasValueOnStack = false;
        }

        EmitDispose(localsToDispose);

        if (resultTemp is not null)
        {
            ILGenerator.Emit(OpCodes.Ldloc, resultTemp);
            hasValueOnStack = true;
        }
        else if (!hasValueOnStack)
        {
            ILGenerator.Emit(OpCodes.Ldnull);
            hasValueOnStack = true;
        }

        if (expressionType is { TypeKind: not TypeKind.Error })
        {
            if (expressionType.IsValueType)
            {
                var valueClrType = ResolveClrType(expressionType);
                ILGenerator.Emit(OpCodes.Box, valueClrType);
            }

            var exceptionType = Compilation.GetTypeByMetadataName("System.Exception");
            if (exceptionType is { TypeKind: not TypeKind.Error })
            {
                var exceptionClrType = ResolveClrType(exceptionType);
                ILGenerator.Emit(OpCodes.Castclass, exceptionClrType);
            }
        }
        else if (hasValueOnStack)
        {
            ILGenerator.Emit(OpCodes.Pop);
            ILGenerator.Emit(OpCodes.Ldnull);
        }

        ILGenerator.Emit(OpCodes.Throw);
    }

    private void EmitExpressionStatement(BoundExpressionStatement expressionStatement)
    {
        var expression = expressionStatement.Expression;

        // In statement position, `return <expr>` / `throw <expr>` can be represented
        // as expression forms. Emit them as real statements so we do not attempt to
        // pop a non-existent value from the stack after control-flow exits.
        if (expression is BoundReturnExpression returnExpression)
        {
            EmitReturnStatement(new BoundReturnStatement(returnExpression.Expression));
            return;
        }

        if (expression is BoundThrowExpression throwExpression)
        {
            EmitThrowStatement(new BoundThrowStatement(throwExpression.Expression));
            return;
        }

        if (BoundNodeFacts.IsAbruptExpression(expression))
        {
            new ExpressionGenerator(this, expression, EmitContext.None).Emit2();
            return;
        }

        // We are discarding the value of the expression. Never materialize Unit.Value in this case.
        // (ExpressionGenerator will still emit side-effects.)
        if (expression.Type.SpecialType is SpecialType.System_Void or SpecialType.System_Unit)
        {
            new ExpressionGenerator(this, expression, EmitContext.None).Emit2();
            return;
        }

        var expressionType = expression.Type?.UnwrapLiteralType() ?? expression.Type;

        if (expressionType is NullableTypeSymbol nullable &&
            nullable.UnderlyingType.SpecialType == SpecialType.System_Unit)
        {
            new ExpressionGenerator(this, expression, EmitContext.None).Emit2();
            return;
        }

        new ExpressionGenerator(this, expression, EmitContext.Value).Emit2();

        // Pop the result
        ILGenerator.Emit(OpCodes.Pop);
    }

    private void EmitAssignmentStatement(BoundAssignmentStatement assignmentStatement)
    {
        new ExpressionGenerator(this, assignmentStatement.Expression, preserveResult: false).Emit();
    }

    private void EmitStoreForIterationVariable(LocalSymbol local, IILocal storage)
    {
        ILGenerator.Emit(OpCodes.Stloc, storage);
        if (!MethodBodyGenerator.TryGetCapturedField(local, out var field, out var fromStateMachine))
            return;

        // Body reads and callbacks use the capture field. Enumeration must
        // initialize that same storage before the first read in each iteration.
        if (fromStateMachine)
            ILGenerator.Emit(OpCodes.Ldarg_0);
        else
            MethodBodyGenerator.EmitLoadCaptureOwner(local);
        ILGenerator.Emit(OpCodes.Ldloc, storage);
        ILGenerator.Emit(OpCodes.Stfld, field);
    }

    private void EmitForStatement(BoundForStatement forStatement)
    {
        var beginLabel = ILGenerator.DefineLabel();
        var continueLabel = ILGenerator.DefineLabel();
        var endLabel = ILGenerator.DefineLabel();

        var scope = new Scope(this);
        scope.SetLoopTargets(endLabel, continueLabel);
        foreach (var label in _activeLoopLabels)
            scope.SetLoopTargets(label, endLabel, continueLabel);

        var iteration = forStatement.Iteration;

        if (iteration.Kind == ForIterationKind.Range)
        {
            var start = iteration.RangeStart
                ?? iteration.Range?.Left?.Value
                ?? throw new InvalidOperationException("Range iteration requires a start value.");
            var end = iteration.RangeEnd
                ?? iteration.Range?.Right?.Value
                ?? throw new InvalidOperationException("Range iteration requires an end value.");
            var step = iteration.RangeStep
                ?? throw new InvalidOperationException("Range iteration requires a step value.");
            var upperExclusive = iteration.RangeUpperExclusive;

            EmitRangeForLoop(forStatement, scope, beginLabel, continueLabel, endLabel, start, end, step, upperExclusive);
            return;
        }

        if (TryGetSpanElementType(forStatement.Collection.Type, out var spanElementType))
        {
            new ExpressionGenerator(scope, forStatement.Collection).Emit();
            EmitSpanForLoop(
                forStatement,
                scope,
                beginLabel,
                continueLabel,
                endLabel,
                spanElementType);
            return;
        }

        switch (iteration.Kind)
        {
            case ForIterationKind.Array:
                Debug.Assert(iteration.ArrayType is not null, "Missing array type for array iteration.");
                new ExpressionGenerator(scope, forStatement.Collection).Emit();
                EmitArrayForLoop(forStatement, scope, beginLabel, continueLabel, endLabel, iteration.ArrayType!);
                break;

            case ForIterationKind.Generic:
            case ForIterationKind.NonGeneric:
                Debug.Assert(iteration.GetEnumeratorMethod is not null, "Missing GetEnumerator method for enumerator iteration.");
                Debug.Assert(iteration.MoveNextMethod is not null, "Missing MoveNext method for enumerator iteration.");
                Debug.Assert(iteration.CurrentGetter is not null, "Missing Current getter for enumerator iteration.");
                EmitEnumeratorForLoop(
                    forStatement,
                    scope,
                    beginLabel,
                    continueLabel,
                    endLabel,
                    iteration.GetEnumeratorMethod!,
                    iteration.MoveNextMethod!,
                    iteration.CurrentGetter!);
                break;
        }
    }

    private void EmitSpanForLoop(
        BoundForStatement forStatement,
        Scope scope,
        ILLabel beginLabel,
        ILLabel continueLabel,
        ILLabel endLabel,
        TypeSymbol sourceElementType)
    {
        var spanType = forStatement.Collection.Type!;
        var spanClrType = ResolveClrType(spanType);
        var sourceElementClrType = ResolveClrType(sourceElementType);
        var spanLocal = ILGenerator.DeclareLocal(spanClrType);
        ILGenerator.Emit(OpCodes.Stloc, spanLocal);

        var indexLocal = ILGenerator.DeclareLocal(typeof(int));
        ILGenerator.Emit(OpCodes.Ldc_I4_0);
        ILGenerator.Emit(OpCodes.Stloc, indexLocal);

        var loopLocal = forStatement.Local;
        var targetElementType = loopLocal?.Type ?? sourceElementType;
        IILocal? elementLocal = null;
        if (loopLocal is not null)
        {
            elementLocal = ILGenerator.DeclareLocal(ResolveClrType(targetElementType));
            scope.AddLocal(loopLocal, elementLocal);
        }

        ILGenerator.MarkLabel(beginLabel);
        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        ILGenerator.Emit(OpCodes.Ldloca, spanLocal);
        var lengthGetter = spanClrType.GetProperty("Length")?.GetMethod
            ?? throw new InvalidOperationException($"Missing Length getter on '{spanClrType}'.");
        ILGenerator.Emit(OpCodes.Call, lengthGetter);
        ILGenerator.Emit(OpCodes.Bge, endLabel);

        ILGenerator.Emit(OpCodes.Ldloc, spanLocal);
        var spanDefinition = spanClrType.GetGenericTypeDefinition();
        var getReference = typeof(System.Runtime.InteropServices.MemoryMarshal)
            .GetMethods(BindingFlags.Public | BindingFlags.Static)
            .Single(method =>
                method.Name == "GetReference" &&
                method.IsGenericMethodDefinition &&
                method.GetParameters() is [{ ParameterType: { IsGenericType: true } parameterType }] &&
                parameterType.GetGenericTypeDefinition() == spanDefinition)
            .MakeGenericMethod(sourceElementClrType);
        ILGenerator.Emit(OpCodes.Call, getReference);
        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        ILGenerator.Emit(OpCodes.Conv_I);
        ILGenerator.Emit(OpCodes.Sizeof, sourceElementClrType);
        ILGenerator.Emit(OpCodes.Mul);
        ILGenerator.Emit(OpCodes.Add);
        ILGenerator.Emit(OpCodes.Ldobj, sourceElementClrType);

        if (!SymbolEqualityComparer.Default.Equals(sourceElementType, targetElementType))
        {
            var conversion = Compilation.ClassifyConversion(sourceElementType, targetElementType);
            if (conversion.Exists)
                EmitConversion(sourceElementType, targetElementType, conversion);
        }

        if (elementLocal is not null)
            EmitStoreForIterationVariable(loopLocal!, elementLocal);
        else
            ILGenerator.Emit(OpCodes.Pop);

        new StatementGenerator(scope, forStatement.Body).Emit();

        ILGenerator.MarkLabel(continueLabel);
        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        ILGenerator.Emit(OpCodes.Ldc_I4_1);
        ILGenerator.Emit(OpCodes.Add);
        ILGenerator.Emit(OpCodes.Stloc, indexLocal);
        ILGenerator.Emit(OpCodes.Br, beginLabel);
        ILGenerator.MarkLabel(endLabel);
    }

    private static bool TryGetSpanElementType(
        TypeSymbol? type,
        out TypeSymbol elementType)
    {
        elementType = null!;

        if (type is not NamedTypeSymbol named ||
            named.TypeArguments.Length != 1 ||
            named.ContainingNamespace?.ToDisplayString() != "System" ||
            named.Name is not ("Span" or "ReadOnlySpan"))
        {
            return false;
        }

        elementType = named.TypeArguments[0];
        return true;
    }

    private void EmitRangeForLoop(
        BoundForStatement forStatement,
        Scope scope,
        ILLabel beginLabel,
        ILLabel continueLabel,
        ILLabel endLabel,
        BoundExpression rangeStart,
        BoundExpression rangeEnd,
        BoundExpression rangeStep,
        bool upperExclusive)
    {
        var elementType = forStatement.Iteration.ElementType.UnwrapLiteralType() ?? forStatement.Iteration.ElementType;
        var elementClrType = ResolveClrType(elementType);

        var startLocal = ILGenerator.DeclareLocal(elementClrType);
        new ExpressionGenerator(scope, rangeStart).Emit();
        ILGenerator.Emit(OpCodes.Stloc, startLocal);

        var endLocal = ILGenerator.DeclareLocal(elementClrType);
        new ExpressionGenerator(scope, rangeEnd).Emit();
        ILGenerator.Emit(OpCodes.Stloc, endLocal);

        var stepLocal = ILGenerator.DeclareLocal(elementClrType);
        new ExpressionGenerator(scope, rangeStep).Emit();
        ILGenerator.Emit(OpCodes.Stloc, stepLocal);

        var loopLocal = forStatement.Local;
        IILocal? elementLocal = null;
        TypeSymbol? targetElementType = null;
        if (loopLocal is not null)
        {
            targetElementType = loopLocal.Type;
            elementLocal = ILGenerator.DeclareLocal(ResolveClrType(targetElementType));
            scope.AddLocal(loopLocal, elementLocal);
        }

        // Runtime guard for dynamic steps.
        ILGenerator.Emit(OpCodes.Ldloc, stepLocal);
        EmitNumericZero(elementType);
        ILGenerator.Emit(OpCodes.Ceq);
        ILGenerator.Emit(OpCodes.Brtrue, endLabel);

        var positiveStepLabel = ILGenerator.DefineLabel();
        var negativeStepLabel = ILGenerator.DefineLabel();
        var bodyLabel = ILGenerator.DefineLabel();

        ILGenerator.MarkLabel(beginLabel);

        EmitBranchIfGreaterThanZero(elementType, stepLocal, positiveStepLabel);
        EmitBranchIfLessThanZero(elementType, stepLocal, negativeStepLabel);
        ILGenerator.Emit(OpCodes.Br, endLabel);

        ILGenerator.MarkLabel(positiveStepLabel);
        EmitRangeLoopBreakCondition(elementType, startLocal, endLocal, endLabel, positiveStep: true, upperExclusive);
        ILGenerator.Emit(OpCodes.Br, bodyLabel);

        ILGenerator.MarkLabel(negativeStepLabel);
        EmitRangeLoopBreakCondition(elementType, startLocal, endLocal, endLabel, positiveStep: false, upperExclusive);

        ILGenerator.MarkLabel(bodyLabel);
        ILGenerator.Emit(OpCodes.Ldloc, startLocal);
        if (elementLocal is not null)
        {
            if (targetElementType is not null && !SymbolEqualityComparer.Default.Equals(elementType, targetElementType))
            {
                var conversion = Compilation.ClassifyConversion(elementType, targetElementType);
                if (conversion.Exists)
                    EmitConversion(elementType, targetElementType, conversion);
            }

            EmitStoreForIterationVariable(loopLocal!, elementLocal);
        }
        else
        {
            ILGenerator.Emit(OpCodes.Pop);
        }

        new StatementGenerator(scope, forStatement.Body).Emit();

        ILGenerator.MarkLabel(continueLabel);
        EmitRangeLoopIncrement(elementType, startLocal, stepLocal, endLabel);
        ILGenerator.Emit(OpCodes.Br, beginLabel);
        ILGenerator.MarkLabel(endLabel);
    }

    private void EmitRangeLoopBreakCondition(
        TypeSymbol elementType,
        IILocal currentLocal,
        IILocal endLocal,
        ILLabel endLabel,
        bool positiveStep,
        bool upperExclusive)
    {
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;

        if (specialType == SpecialType.System_Decimal)
        {
            ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
            ILGenerator.Emit(OpCodes.Ldloc, endLocal);

            var compareMethod = typeof(decimal).GetMethod(
                nameof(decimal.Compare),
                BindingFlags.Public | BindingFlags.Static,
                binder: null,
                [typeof(decimal), typeof(decimal)],
                modifiers: null)
                ?? throw new InvalidOperationException("Failed to resolve decimal.Compare(decimal, decimal).");

            ILGenerator.Emit(OpCodes.Call, compareMethod);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            if (positiveStep)
                ILGenerator.Emit(upperExclusive ? OpCodes.Bge : OpCodes.Bgt, endLabel);
            else
                ILGenerator.Emit(upperExclusive ? OpCodes.Ble : OpCodes.Blt, endLabel);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
        ILGenerator.Emit(OpCodes.Ldloc, endLocal);
        if (positiveStep)
        {
            ILGenerator.Emit(
                IsUnsignedIntegralType(specialType)
                    ? (upperExclusive ? OpCodes.Bge_Un : OpCodes.Bgt_Un)
                    : (upperExclusive ? OpCodes.Bge : OpCodes.Bgt),
                endLabel);
        }
        else
        {
            ILGenerator.Emit(
                IsUnsignedIntegralType(specialType)
                    ? (upperExclusive ? OpCodes.Ble_Un : OpCodes.Blt_Un)
                    : (upperExclusive ? OpCodes.Ble : OpCodes.Blt),
                endLabel);
        }
    }

    private void EmitBranchIfGreaterThanZero(TypeSymbol elementType, IILocal valueLocal, ILLabel target)
    {
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;

        if (specialType == SpecialType.System_Decimal)
        {
            EmitDecimalCompareWithZero(valueLocal);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Bgt, target);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloc, valueLocal);
        EmitNumericZero(elementType);
        ILGenerator.Emit(IsUnsignedIntegralType(specialType) ? OpCodes.Bgt_Un : OpCodes.Bgt, target);
    }

    private void EmitBranchIfLessThanZero(TypeSymbol elementType, IILocal valueLocal, ILLabel target)
    {
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;

        if (specialType == SpecialType.System_Decimal)
        {
            EmitDecimalCompareWithZero(valueLocal);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Blt, target);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloc, valueLocal);
        EmitNumericZero(elementType);
        ILGenerator.Emit(IsUnsignedIntegralType(specialType) ? OpCodes.Blt_Un : OpCodes.Blt, target);
    }

    private void EmitDecimalCompareWithZero(IILocal valueLocal)
    {
        ILGenerator.Emit(OpCodes.Ldloc, valueLocal);

        var zeroField = typeof(decimal).GetField(nameof(decimal.Zero), BindingFlags.Public | BindingFlags.Static)
            ?? throw new InvalidOperationException("Failed to resolve decimal.Zero.");
        ILGenerator.Emit(OpCodes.Ldsfld, zeroField);

        var compareMethod = typeof(decimal).GetMethod(
            nameof(decimal.Compare),
            BindingFlags.Public | BindingFlags.Static,
            binder: null,
            [typeof(decimal), typeof(decimal)],
            modifiers: null)
            ?? throw new InvalidOperationException("Failed to resolve decimal.Compare(decimal, decimal).");

        ILGenerator.Emit(OpCodes.Call, compareMethod);
    }

    private void EmitNumericZero(TypeSymbol elementType)
    {
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;
        switch (specialType)
        {
            case SpecialType.System_Int64:
            case SpecialType.System_UInt64:
                ILGenerator.Emit(OpCodes.Ldc_I8, 0L);
                break;
            case SpecialType.System_Single:
                ILGenerator.Emit(OpCodes.Ldc_R4, 0f);
                break;
            case SpecialType.System_Double:
                ILGenerator.Emit(OpCodes.Ldc_R8, 0d);
                break;
            default:
                ILGenerator.Emit(OpCodes.Ldc_I4_0);
                break;
        }
    }

    private static bool IsUnsignedIntegralType(SpecialType specialType)
    {
        return specialType is
            SpecialType.System_Byte or
            SpecialType.System_UInt16 or
            SpecialType.System_Char or
            SpecialType.System_UInt32 or
            SpecialType.System_UInt64;
    }

    private void EmitArrayForLoop(
        BoundForStatement forStatement,
        Scope scope,
        ILLabel beginLabel,
        ILLabel continueLabel,
        ILLabel endLabel,
        ArrayTypeSymbol arrayType)
    {
        var collectionLocal = ILGenerator.DeclareLocal(ResolveClrType(arrayType));
        ILGenerator.Emit(OpCodes.Stloc, collectionLocal);

        var indexLocal = ILGenerator.DeclareLocal(ResolveClrType(Compilation.GetSpecialType(SpecialType.System_Int32)));
        ILGenerator.Emit(OpCodes.Ldc_I4_0);
        ILGenerator.Emit(OpCodes.Stloc, indexLocal);

        var loopLocal = forStatement.Local;
        var sourceElementType = arrayType.ElementType;
        var targetElementType = loopLocal?.Type ?? sourceElementType;

        IILocal? elementLocal = null;
        if (loopLocal is not null)
        {
            elementLocal = ILGenerator.DeclareLocal(ResolveClrType(targetElementType));
            scope.AddLocal(loopLocal, elementLocal);
        }

        ILGenerator.MarkLabel(beginLabel);

        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        ILGenerator.Emit(OpCodes.Ldloc, collectionLocal);
        ILGenerator.Emit(OpCodes.Ldlen);
        ILGenerator.Emit(OpCodes.Conv_I4);
        ILGenerator.Emit(OpCodes.Bge, endLabel);

        ILGenerator.Emit(OpCodes.Ldloc, collectionLocal);
        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        EmitLoadElement(sourceElementType);
        if (!SymbolEqualityComparer.Default.Equals(sourceElementType, targetElementType))
        {
            var conversion = Compilation.ClassifyConversion(sourceElementType, targetElementType);
            if (conversion.Exists)
                EmitConversion(sourceElementType, targetElementType, conversion);
        }

        if (elementLocal is not null)
            EmitStoreForIterationVariable(loopLocal!, elementLocal);
        else
            ILGenerator.Emit(OpCodes.Pop);

        new StatementGenerator(scope, forStatement.Body).Emit();

        ILGenerator.MarkLabel(continueLabel);
        ILGenerator.Emit(OpCodes.Ldloc, indexLocal);
        ILGenerator.Emit(OpCodes.Ldc_I4_1);
        ILGenerator.Emit(OpCodes.Add);
        ILGenerator.Emit(OpCodes.Stloc, indexLocal);

        ILGenerator.Emit(OpCodes.Br, beginLabel);
        ILGenerator.MarkLabel(endLabel);
    }

    private void EmitEnumeratorForLoop(
        BoundForStatement forStatement,
        Scope scope,
        ILLabel beginLabel,
        ILLabel continueLabel,
        ILLabel endLabel,
        MethodSymbol getEnumeratorMethod,
        MethodSymbol moveNextMethod,
        MethodSymbol currentGetter)
    {
        EmitGetEnumeratorInvocation(scope, forStatement.Collection, getEnumeratorMethod);

        var enumeratorType = getEnumeratorMethod.ReturnType;
        var enumeratorClrType = ResolveClrType(enumeratorType);
        var enumeratorLocal = ILGenerator.DeclareLocal(enumeratorClrType);
        ILGenerator.Emit(OpCodes.Stloc, enumeratorLocal);

        var loopLocal = forStatement.Local;
        var elementType = loopLocal?.Type ?? forStatement.Iteration.ElementType;
        IILocal? elementLocal = null;
        if (loopLocal is not null)
        {
            elementLocal = ILGenerator.DeclareLocal(ResolveClrType(elementType));
            scope.AddLocal(loopLocal, elementLocal);
        }

        // Acquisition is outside the protected region: a failed acquisition
        // must not attempt to dispose an uninitialized enumerator.
        MethodSymbol? disposeMethod = null;
        var runtimeDisposalCheck = false;
        if (Compilation.Options.RuntimeDisposalContract is not { UseExceptionHandling: false })
        {
            UseDisposalUtilities.TryResolveUseDisposeMethod(Compilation, enumeratorType,
                preferAsync: false, out disposeMethod, out _);
            if (disposeMethod is null && Compilation.Options.RuntimeDisposalContract is null &&
                !enumeratorType.IsValueType && enumeratorType is not NamedTypeSymbol { IsClosed: true } &&
                Compilation.GetTypeByMetadataName("System.IDisposable") is { } disposableType)
            {
                runtimeDisposalCheck = UseDisposalUtilities.TryResolveUseDisposeMethod(Compilation,
                    disposableType, preferAsync: false, out disposeMethod, out _);
            }
        }

        var loopScope = scope;
        var exhaustedLabel = endLabel;
        if (disposeMethod is not null)
        {
            ILGenerator.BeginExceptionBlock();
            loopScope = new Scope(scope);
            loopScope.SetExceptionExitLabel(MethodBodyGenerator.GetOrCreateReturnLabel());
            loopScope.MarkAsInsideExceptionHandler();
            exhaustedLabel = ILGenerator.DefineLabel();
            loopScope.SetLoopTargets(exhaustedLabel, continueLabel);
            foreach (var label in _activeLoopLabels)
                loopScope.SetLoopTargets(label, exhaustedLabel, continueLabel);
        }

        ILGenerator.MarkLabel(beginLabel);

        EmitEnumeratorCall(enumeratorLocal, enumeratorType, moveNextMethod);
        ILGenerator.Emit(OpCodes.Brfalse, exhaustedLabel);

        EmitEnumeratorCall(enumeratorLocal, enumeratorType, currentGetter);

        var sourceElementType = currentGetter.ReturnType;
        if (!SymbolEqualityComparer.Default.Equals(sourceElementType, elementType))
        {
            var conversion = Compilation.ClassifyConversion(sourceElementType, elementType);
            if (conversion.Exists)
                EmitConversion(sourceElementType, elementType, conversion);
        }

        if (elementLocal is not null)
            EmitStoreForIterationVariable(loopLocal!, elementLocal);
        else
            ILGenerator.Emit(OpCodes.Pop);

        new StatementGenerator(loopScope, forStatement.Body).Emit();

        ILGenerator.MarkLabel(continueLabel);
        ILGenerator.Emit(OpCodes.Br, beginLabel);
        if (disposeMethod is not null)
        {
            ILGenerator.MarkLabel(exhaustedLabel);
            ILGenerator.BeginFinallyBlock();
            var method = GetMethodInfo(disposeMethod);
            if (enumeratorType.IsValueType)
            {
                ILGenerator.Emit(OpCodes.Ldloca, enumeratorLocal);
                ILGenerator.Emit(OpCodes.Constrained, enumeratorClrType);
                ILGenerator.Emit(OpCodes.Callvirt, method);
            }
            else
            {
                var disposableLocal = enumeratorLocal;
                if (runtimeDisposalCheck)
                {
                    var disposableClrType = ResolveClrType(disposeMethod.ContainingType!);
                    disposableLocal = ILGenerator.DeclareLocal(disposableClrType);
                    ILGenerator.Emit(OpCodes.Ldloc, enumeratorLocal);
                    ILGenerator.Emit(OpCodes.Isinst, disposableClrType);
                    ILGenerator.Emit(OpCodes.Stloc, disposableLocal);
                }
                var skipDispose = ILGenerator.DefineLabel();
                ILGenerator.Emit(OpCodes.Ldloc, disposableLocal);
                ILGenerator.Emit(OpCodes.Brfalse, skipDispose);
                ILGenerator.Emit(OpCodes.Ldloc, disposableLocal);
                ILGenerator.Emit(OpCodes.Callvirt, method);
                ILGenerator.MarkLabel(skipDispose);
            }
            ILGenerator.EndExceptionBlock();
        }
        ILGenerator.MarkLabel(endLabel);
    }

    private void EmitGetEnumeratorInvocation(
        Scope scope,
        BoundExpression collection,
        MethodSymbol getEnumeratorMethod)
    {
        BoundInvocationExpression invocation;
        if (getEnumeratorMethod.IsExtensionMethod)
        {
            invocation = new BoundInvocationExpression(getEnumeratorMethod, [collection], receiver: null, extensionReceiver: null);
        }
        else
        {
            invocation = new BoundInvocationExpression(getEnumeratorMethod, [], collection);
        }

        new ExpressionGenerator(scope, collection).EmitInvocationExpressionBase(invocation);
    }

    private void EmitEnumeratorCall(IILocal enumeratorLocal, TypeSymbol enumeratorType, MethodSymbol method)
    {
        if (enumeratorType.IsValueType)
        {
            ILGenerator.Emit(OpCodes.Ldloca, enumeratorLocal);
            ILGenerator.Emit(OpCodes.Call, GetMethodInfo(method));
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloc, enumeratorLocal);
        var callOpCode = method.IsVirtual || method.ContainingType?.TypeKind == TypeKind.Interface
            ? OpCodes.Callvirt
            : OpCodes.Call;
        ILGenerator.Emit(callOpCode, GetMethodInfo(method));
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
        tryScope.SetExceptionExitLabel(exitLabel);
        tryScope.MarkAsInsideExceptionHandler();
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
            catchScope.SetExceptionExitLabel(exitLabel);
            catchScope.MarkAsInsideExceptionHandler();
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
            finallyScope.SetExceptionExitLabel(exitLabel);
            finallyScope.MarkAsInsideExceptionHandler();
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

        var rawExceptionLocal = ILGenerator.DeclareLocal(ResolveClrType(exceptionBaseType));
        ILGenerator.Emit(OpCodes.Stloc, rawExceptionLocal);

        var filterScope = new Scope(this);
        filterScope.SetExceptionExitLabel(MethodBodyGenerator.GetOrCreateReturnLabel());
        filterScope.MarkAsInsideExceptionHandler();

        var rawExceptionSymbol = CreateSynthesizedFilterLocal("<>filterEx", exceptionBaseType);
        filterScope.AddLocal(rawExceptionSymbol, rawExceptionLocal);

        if (catchClause.Local is { } localSymbol && catchScope.GetLocal(localSymbol) is { } catchLocalBuilder)
            filterScope.AddLocal(localSymbol, catchLocalBuilder);

        var boolType = Compilation.GetSpecialType(SpecialType.System_Boolean);

        if (catchClause.Pattern is { } pattern)
        {
            var patternTest = new BoundIsPatternExpression(new BoundLocalAccess(rawExceptionSymbol), pattern, boolType);

            if (catchClause.Guard is null)
            {
                new ExpressionGenerator(filterScope, patternTest, preserveResult: true).Emit2();
                return;
            }

            var guardFalseLabel = ILGenerator.DefineLabel();
            new ExpressionGenerator(filterScope, patternTest).EmitBranchOpForCondition(patternTest, guardFalseLabel);
            new ExpressionGenerator(filterScope, catchClause.Guard, preserveResult: true).Emit2();
            var filterEndLabel = ILGenerator.DefineLabel();
            ILGenerator.Emit(OpCodes.Br, filterEndLabel);
            ILGenerator.MarkLabel(guardFalseLabel);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.MarkLabel(filterEndLabel);
            return;
        }

        Debug.Assert(catchClause.Guard is not null);
        new ExpressionGenerator(filterScope, catchClause.Guard, preserveResult: true).Emit2();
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

    private void EmitBlockStatement(BoundBlockStatement blockStatement)
    {
        var scope = new Scope(this, blockStatement.LocalsToDispose);
        var emitILScope = blockStatement.IntroduceILScope && !IsInsideExceptionHandler;

        if (emitILScope)
            ILGenerator.BeginScope();
        try
        {
            // Forward branches need the destination's protected region as well as
            // its lexical disposal scope before their IL opcode is selected.
            foreach (var statement in blockStatement.Statements)
            {
                if (statement is BoundLabeledStatement labeled)
                    MethodBodyGenerator.RegisterLabelScope(labeled.Label, scope);
            }

            foreach (var s in blockStatement.Statements)
                new StatementGenerator(scope, s).Emit();

            EmitDispose(blockStatement.LocalsToDispose);
        }
        finally
        {
            if (emitILScope)
                ILGenerator.EndScope();
        }
    }

    private void EmitLabeledStatement(BoundLabeledStatement labeledStatement)
    {
        if (Parent is not Scope scope)
            throw new InvalidOperationException("Labeled statements require an enclosing scope.");

        MethodBodyGenerator.RegisterLabelScope(labeledStatement.Label, scope);

        var ilLabel = MethodBodyGenerator.GetOrCreateLabel(labeledStatement.Label);
        ILGenerator.MarkLabel(ilLabel);
        MethodBodyGenerator.EmitDebugNop();

        var activeLoopLabels = IsLabeledLoopStatement(labeledStatement.Statement)
            ? _activeLoopLabels.Add(labeledStatement.Label)
            : _activeLoopLabels;

        new StatementGenerator(scope, labeledStatement.Statement, activeLoopLabels).Emit();
    }

    private static bool IsLabeledLoopStatement(BoundStatement statement)
    {
        while (statement is BoundLabeledStatement labeled)
            statement = labeled.Statement;

        return statement is BoundForStatement or BoundWhileStatement or BoundLoopStatement;
    }

    private void EmitGotoStatement(BoundGotoStatement gotoStatement)
    {
        if (Parent is not Scope scope)
            throw new InvalidOperationException("Goto statements require an enclosing scope.");

        var targetScope = MethodBodyGenerator.GetLabelScope(gotoStatement.Target);
        EmitScopeDisposals(scope, targetScope);

        var ilLabel = MethodBodyGenerator.GetOrCreateLabel(gotoStatement.Target);
        ILGenerator.Emit(
            gotoStatement.Target is AsyncProtectedRegionExitLabelSymbol ||
                (targetScope is not null && !ReferenceEquals(scope.ExceptionRegion, targetScope.ExceptionRegion))
                    ? OpCodes.Leave : OpCodes.Br,
            ilLabel);
    }

    private void EmitConditionalGotoStatement(BoundConditionalGotoStatement conditionalGotoStatement)
    {
        if (Parent is not Scope scope)
            throw new InvalidOperationException("Conditional goto statements require an enclosing scope.");

        var skipLabel = ILGenerator.DefineLabel();
        new ExpressionGenerator(scope, conditionalGotoStatement.Condition).Emit();

        if (conditionalGotoStatement.JumpIfTrue)
            ILGenerator.Emit(OpCodes.Brfalse, skipLabel);
        else
            ILGenerator.Emit(OpCodes.Brtrue, skipLabel);

        var targetScope = MethodBodyGenerator.GetLabelScope(conditionalGotoStatement.Target);
        EmitScopeDisposals(scope, targetScope);

        var targetLabel = MethodBodyGenerator.GetOrCreateLabel(conditionalGotoStatement.Target);
        ILGenerator.Emit(
            conditionalGotoStatement.Target is AsyncProtectedRegionExitLabelSymbol ||
                (targetScope is not null && !ReferenceEquals(scope.ExceptionRegion, targetScope.ExceptionRegion))
                    ? OpCodes.Leave : OpCodes.Br,
            targetLabel);

        ILGenerator.MarkLabel(skipLabel);
    }

    private void EmitScopeDisposals(Scope startScope, Scope? targetScope)
    {
        var current = startScope;

        while (current is not null && !ReferenceEquals(current, targetScope))
        {
            EmitDispose(current.LocalsToDispose);
            current = current.Parent as Scope;
        }
    }

    private void EmitLoadElement(TypeSymbol elementType)
    {
        var clrType = ResolveClrType(elementType);

        if (clrType.IsValueType || clrType.IsGenericParameter)
            ILGenerator.Emit(OpCodes.Ldelem, clrType);
        else
            ILGenerator.Emit(OpCodes.Ldelem_Ref);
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
                MethodBodyGenerator.TryGetCapturedField(localSymbol, out var hoistedField, out var fromSm))
            {
                var initType = declarator.Initializer.Type;
                if (initType?.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
                {
                    if (!fromSm)
                        MethodBodyGenerator.EmitLoadCaptureOwner(localSymbol);
                    else
                        ILGenerator.Emit(OpCodes.Ldarg_0);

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

                    ILGenerator.Emit(OpCodes.Stfld, hoistedField);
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

                var ctor = GetNullableConstructor(localClr, underlyingClr);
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
