using System;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;
using System.Text;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;
using static Raven.CodeAnalysis.CodeGen.ValueConversionEmission;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class ExpressionGenerator : Generator
{
    private readonly BoundExpression _expression;
    private bool _preserveResult;
    private readonly EmitContext _rootContext;

    private static readonly MethodInfo ConsoleWriteLineString = typeof(Console)
        .GetMethod(nameof(Console.WriteLine), BindingFlags.Public | BindingFlags.Static, new[] { typeof(string) })
        ?? throw new InvalidOperationException("Failed to resolve Console.WriteLine(string).");

    private static readonly MethodInfo ConsoleWriteLineStringObject = typeof(Console)
        .GetMethod(nameof(Console.WriteLine), BindingFlags.Public | BindingFlags.Static, new[] { typeof(string), typeof(object) })
        ?? throw new InvalidOperationException("Failed to resolve Console.WriteLine(string, object).");

    private static readonly MethodInfo StringFormatStringObject = typeof(string)
        .GetMethod(nameof(string.Format), BindingFlags.Public | BindingFlags.Static, new[] { typeof(string), typeof(object) })
        ?? throw new InvalidOperationException("Failed to resolve string.Format(string, object).");

    public ExpressionGenerator(Generator parent, BoundExpression expression, bool preserveResult = true)
        : this(parent, expression, preserveResult ? EmitContext.Value : EmitContext.None)
    {
    }

    public ExpressionGenerator(Generator parent, BoundExpression expression, EmitContext context) : base(parent)
    {
        _expression = expression;
        _rootContext = context;
        _preserveResult = context.ResultKind == EmitResultKind.Value;
    }

    public override void Emit()
    {
        Emit2();
    }

    public EmitInfo Emit2()
    {
        if (_expression is BoundParenthesizedExpression parenthesized)
            return new ExpressionGenerator(this, parenthesized.Expression, _rootContext).Emit2();

        if (!_preserveResult && _expression is BoundAssignmentExpression assignmentExpression)
        {
            AssignmentEmission.Emit(this, assignmentExpression, preserveResult: false);
            return EmitInfo.None;
        }

        return EmitExpression(_expression);
    }

    private void EmitNullableValueExpression(BoundNullableValueExpression expr)
    {
        // For Nullable<T> instance methods it's best to call on the address to avoid
        // unnecessary copies and to work correctly for open generic Nullable<T>.
        var nullableType = expr.Operand.Type;
        var receiverClrType = ResolveClrType(nullableType);

        // Load an address for the operand (or spill once if it isn't directly addressable).
        EmitExpression(expr.Operand, emitAddress: true);
        ILGenerator.Emit(OpCodes.Call, GetNullableValueGetter(receiverClrType));
    }

    internal EmitInfo EmitExpression(BoundExpression expression, bool emitAddress = false)
    {
        return EmitExpression(expression, emitAddress ? EmitContext.Address : EmitContext.Value);
    }

    private EmitInfo EmitExpression(BoundExpression expression, EmitContext context)
    {
        if (CodeGenFlags.PrintDebug && CodeGenFlags.PrintEmittedBoundNodes)
            PrintDebug($"Emitting bound expression: {expression}");

        if (context.ResultKind == EmitResultKind.Address)
        {
            var addressInfo = StorageAddressEmission.TryEmit(this, expression);
            if (addressInfo.Kind != EmitValueKind.None)
                return addressInfo;

            if (expression is BoundTypeExpression)
            {
                throw new InvalidOperationException(
                    $"Cannot take the address of type expression '{expression.Type?.ToDisplayString() ?? "<type>"}'.");
            }

            // Fallback: evaluate the value once, spill to a temp, then load its managed address.
            var tmpType = ResolveClrType(expression.Type);
            var tmp = ILGenerator.DeclareLocal(tmpType);
            EmitExpression(expression, emitAddress: false);
            ILGenerator.Emit(OpCodes.Stloc, tmp);
            ILGenerator.Emit(OpCodes.Ldloca_S, tmp);
            return EmitInfo.ForAddress(local: tmp, wasSpilledToLocal: true);
        }

        var info = EmitInfo.ForValue();

        switch (expression)
        {
            case BoundPropagateExpression propagateExpression:
                PropagationEmission.Emit(this, propagateExpression, _preserveResult);
                if (!_preserveResult)
                    info = EmitInfo.None;
                break;

            case BoundBinaryExpression binaryExpression:
                BinaryExpressionEmission.Emit(this, binaryExpression);
                break;

            case BoundUnaryExpression unaryExpression:
                UnaryExpressionEmission.Emit(this, unaryExpression);
                break;

            case BoundIndexExpression indexExpression:
                MethodGenerator.TypeGenerator.CodeGen.Ranges.EmitIndex(this, indexExpression);
                break;

            case BoundRangeExpression rangeExpression:
                MethodGenerator.TypeGenerator.CodeGen.Ranges.EmitRange(this, rangeExpression);
                break;

            case BoundAddressOfExpression addressOfExpression:
                StorageAddressEmission.Emit(this, addressOfExpression);
                break;

            case BoundStackAllocExpression stackAllocExpression:
                StackAllocationEmission.Emit(this, stackAllocExpression);
                break;

            case BoundDereferenceExpression dereferenceExpression:
                StorageAddressEmission.Load(this, dereferenceExpression);
                break;

            case BoundParameterAccess parameterAccess:
                info = VariableAccessEmission.EmitParameter(this, parameterAccess.Parameter);
                break;

            case BoundLocalAccess localAccess:
                info = VariableAccessEmission.EmitLocal(this, localAccess.Local);
                break;

            case BoundPropertyAccess propertyAccess:
                PropertyAccessEmission.Read(this, propertyAccess.Property, null, receiverAlreadyLoaded: false, discard: false);
                break;

            case BoundFieldAccess fieldAccess:
                info = FieldAccessEmission.Read(this, fieldAccess.Receiver, fieldAccess.Field);
                break;

            case BoundMemberAccessExpression memberAccessExpression:
                var discard = !_preserveResult && ReferenceEquals(expression, _expression);
                MemberAccessEmission.Read(this, memberAccessExpression.Receiver, memberAccessExpression.Member, discard);
                if (discard)
                    info = EmitInfo.None;
                break;

            case BoundPointerMemberAccessExpression pointerMemberAccess:
                info = MemberAccessEmission.ReadPointer(this, pointerMemberAccess);
                break;

            case BoundConditionalAccessExpression conditionalAccess:
                ConditionalAccessEmission.EmitAccess(this, conditionalAccess, _preserveResult);
                if (!_preserveResult)
                    info = EmitInfo.None;
                break;

            case BoundConditionalReceiverExpression:
                ConditionalAccessEmission.ReadReceiver(this);
                break;

            case BoundCarrierConditionalAccessExpression carrier:
                EmitCarrierConditionalAccessExpression(carrier, context);
                break;

            case BoundInvocationExpression invocationExpression:
                InvocationEmission.Emit(this, invocationExpression, receiverAlreadyLoaded: false, _preserveResult);
                if (invocationExpression.Type.SpecialType == SpecialType.System_Void ||
                    !_preserveResult && invocationExpression.Type.SpecialType == SpecialType.System_Unit)
                    info = EmitInfo.None;
                break;

            case BoundLiteralExpression literalExpression:
                LiteralEmission.Expression(this, literalExpression);
                break;

            case BoundDefaultValueExpression defaultValueExpression:
                EmitDefaultValue(defaultValueExpression.Type);
                break;

            case BoundParenthesizedExpression parenthesized:
                info = EmitExpression(parenthesized.Expression);
                break;

            case BoundConversionExpression conversionExpression:
                ConversionExpressionEmission.Emit(this, conversionExpression);
                break;

            case BoundAsExpression asExpression:
                ConversionExpressionEmission.EmitAs(this, asExpression);
                break;

            case BoundIfExpression ifStatement:
                ConditionalValueEmission.Choose(this, ifStatement);
                break;

            case BoundBlockExpression block:
                BlockValueEmission.Emit(this, block, _preserveResult);
                break;

            case BoundTupleExpression tupleExpression:
                TupleValueEmission.Emit(this, tupleExpression);
                break;

            case BoundAssignmentExpression assignmentExpression:
                AssignmentEmission.Emit(this, assignmentExpression, preserveResult: true);
                break;

            case BoundObjectCreationExpression objectCreationExpression:
                ObjectCreationEmission.Emit(this, objectCreationExpression);
                break;
            case BoundMatchExpression matchExpression:
                EmitMatchExpression(matchExpression, context);
                break;

            case BoundArrayCreationExpression arrayCreation:
                EmitExpression(arrayCreation.Length);
                ILGenerator.Emit(OpCodes.Newarr, ResolveClrType(arrayCreation.ArrayType.ElementType));
                break;

            case BoundCollectionExpression collectionExpression:
                CollectionLiteralEmission.Emit(this, collectionExpression);
                break;

            case BoundDictionaryExpression dictionaryExpression:
                DictionaryLiteralEmission.Emit(this, dictionaryExpression);
                break;

            case BoundEmptyCollectionExpression emptyCollectionExpression:
                CollectionLiteralEmission.Empty(this, emptyCollectionExpression);
                break;

            case BoundCollectionComprehensionExpression comprehensionExpression:
                ComprehensionEmission.Emit(this, comprehensionExpression);
                break;

            case BoundTryExpression tryExpression:
                TryExpressionEmission.Emit(this, tryExpression);
                break;

            case BoundArrayAccessExpression boundArrayAccessExpression:
                ArrayAccessEmission.Read(this, boundArrayAccessExpression);
                break;

            case BoundIndexerAccessExpression boundIndexerAccessExpression:
                PropertyAccessEmission.EmitIndexer(this, boundIndexerAccessExpression, null, receiverAlreadyLoaded: false);
                break;

            case BoundIsPatternExpression isPatternExpression:
                EmitIsPatternExpression(isPatternExpression, context);
                break;

            case BoundSelfExpression selfExpression:
                VariableAccessEmission.EmitSelf(this, selfExpression);
                break;

            case BoundBaseExpression baseExpression:
                EmitBaseExpression(baseExpression);
                break;

            case BoundTypeOfExpression typeOfExpression:
                TypeQueryEmission.EmitType(this, typeOfExpression);
                break;

            case BoundNameOfExpression nameOfExpression:
                TypeQueryEmission.EmitName(ILGenerator, nameOfExpression);
                break;

            case BoundTypeExpression typeExpression:
                ConversionExpressionEmission.TryEmitEmptyCase(this, typeExpression.Type);
                break;

            case BoundUnionCaseExpression unionCaseExpression:
                ConversionExpressionEmission.EmitCase(this, unionCaseExpression);
                break;

            case BoundUnitExpression unitExpression:
                EmitUnitExpression(unitExpression);
                if (!_preserveResult)
                    info = EmitInfo.None;
                break;

            case BoundFunctionExpression lambdaExpression:
                LambdaEmission.Emit(this, lambdaExpression, _preserveResult);
                break;

            case BoundDelegateCreationExpression delegateCreation:
                MethodGroupEmission.EmitCreation(this, delegateCreation);
                break;

            case BoundMethodGroupExpression methodGroupExpression:
                MethodGroupEmission.EmitGroup(this, methodGroupExpression);
                break;

            case BoundNullCoalesceExpression nullCoalesceExpression:
                ConditionalValueEmission.Coalesce(this, nullCoalesceExpression);
                break;

            case BoundNullableValueExpression nullableValueExpression:
                EmitNullableValueExpression(nullableValueExpression);
                break;

            case BoundRequiredResultExpression requiredResultExpression:
                EmitRequiredResultExpression(requiredResultExpression);
                break;

            case BoundThrowExpression throwExpression:
                EmitThrowExpression(throwExpression);
                break;

            case BoundAwaitExpression awaitExpression:
                AwaitEmission.Emit(this, awaitExpression, _preserveResult);
                break;

            case BoundReturnExpression returnExpression:
                EmitReturnExpression(returnExpression);
                break;

            case BoundErrorExpression errorExpression:
                EmitErrorExpression(errorExpression);
                break;

            default:
                throw new NotSupportedException($"Unsupported expression type: {expression.GetType()}");
        }

        return info;
    }

    private void EmitRequiredResultExpression(BoundRequiredResultExpression e)
    {
        // RequiredResult means: this expression must materialize a value,
        // regardless of the surrounding discard context.
        var saved = _preserveResult;
        _preserveResult = true;
        try
        {
            EmitExpression(e.Operand);
        }
        finally
        {
            _preserveResult = saved;
        }
    }

    private void EmitBaseExpression(BoundBaseExpression baseExpression)
    {
        if (baseExpression.Receiver is { } receiver)
        {
            EmitExpression(receiver);
            return;
        }

        if (VariableAccessEmission.TryLoadCapture(this, baseExpression.Symbol ?? baseExpression.Type))
            return;

        ILGenerator.Emit(OpCodes.Ldarg_0);
    }

    private void EmitErrorExpression(BoundErrorExpression errorExpression)
    {
        if (!_preserveResult)
            return;

        if (errorExpression.Type.SpecialType == SpecialType.System_Void)
            return;

        EmitDefaultValue(errorExpression.Type);
    }

    private void EmitThrowExpression(BoundThrowExpression throwExpression)
    {
        var expression = throwExpression.Expression;
        var info = EmitExpression(expression);
        StatementValueEmission.EmitThrownValue(this, expression.Type, info);
    }

    private void EmitReturnExpression(BoundReturnExpression returnExpression)
    {
        var returnStatement = new BoundReturnStatement(returnExpression.Expression);
        new StatementGenerator(this, returnStatement).Emit();
    }

    private void EmitUnitExpression(BoundUnitExpression unitExpression)
    {
        if (_preserveResult)
            EmitUnitValue();
    }

    internal void EmitPatternAssignment(BoundPattern? pattern, IILocal valueLocal, TypeSymbol valueType)
        => PatternAssignmentEmission.Assign(this, pattern, valueLocal, valueType);

    internal bool TryEmitDirectPatternStoreFromStack(BoundPattern pattern, TypeSymbol sourceType)
        => PatternAssignmentEmission.TryStore(this, pattern, sourceType);

    internal FieldInfo GetField(FieldSymbol fieldSymbol)
    {
        return MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver.GetFieldInfo(fieldSymbol);
    }

    internal MethodInfo ResolveBaseCall(MethodSymbol method, MethodInfo target)
    {
        if (!method.IsVirtual && !method.IsOverride && !method.IsAbstract)
            return target;

        var generator = MethodGenerator.TypeGenerator;
        var owner = generator.TypeSymbol switch
        {
            SynthesizedIteratorTypeSymbol iterator => iterator.IteratorMethod.ContainingType,
            SynthesizedAsyncStateMachineTypeSymbol machine => machine.AsyncMethod.ContainingType,
            _ => null
        };
        if (owner is null)
            return target;

        var generic = target.IsGenericMethod && !target.IsGenericMethodDefinition;
        MethodInfo bridge = generator.CodeGen.GetOrCreateTypeGenerator(owner).GetOrCreateBaseCallBridge(
            generic ? method.ConstructedFrom ?? method : method,
            generic ? target.GetGenericMethodDefinition() : target);
        var receiverType = InstantiateType(ResolveClrType(owner));
        if (receiverType.IsConstructedGenericType)
            bridge = TypeBuilder.GetMethod(receiverType, bridge);
        return generic ? bridge.MakeGenericMethod(target.GetGenericArguments()) : bridge;
    }

    internal void EmitPreservedValue(BoundExpression expression)
    {
        var saved = _preserveResult;
        _preserveResult = true;
        try
        {
            EmitExpression(expression);
        }
        finally
        {
            _preserveResult = saved;
        }
    }

    /// <summary>
    /// Emit a value required for call: always preserve result (for receivers and normal arguments).
    /// </summary>
    internal void EmitRequiredValue(BoundExpression expr)
    {
        // Receivers and value arguments are required to be present on the stack to perform calls.
        // They must be emitted regardless of this generator's _preserveResult.
        new ExpressionGenerator(this, expr, preserveResult: true).Emit2();
    }

    internal void EmitUnitValue()
    {
        var unitType = MethodGenerator.TypeGenerator.CodeGen.UnitType
            ?? throw new InvalidOperationException("Unit type was not emitted.");
        var valueField = unitType.GetField("Value")
            ?? throw new InvalidOperationException("Unit.Value field missing.");
        ILGenerator.Emit(OpCodes.Ldsfld, valueField);
    }

    public void EmitInvocationExpressionBase(BoundInvocationExpression invocationExpression, bool receiverAlreadyLoaded = false)
        => InvocationEmission.EmitCall(this, invocationExpression, receiverAlreadyLoaded);

    internal bool TryGetAsyncInvestigationFieldLabel(FieldSymbol fieldSymbol, out string fieldLabel)
    {
        var options = Compilation.Options.AsyncInvestigation;
        if (!options.IsEnabled)
        {
            fieldLabel = string.Empty;
            return false;
        }

        if (fieldSymbol is not SourceFieldSymbol sourceField)
        {
            fieldLabel = string.Empty;
            return false;
        }

        if (sourceField.ContainingType is not SynthesizedAsyncStateMachineTypeSymbol)
        {
            fieldLabel = string.Empty;
            return false;
        }

        var name = sourceField.Name;
        if (name == "_state" || name == "_builder" || name.StartsWith("<>awaiter", StringComparison.Ordinal))
        {
            fieldLabel = name;
            return true;
        }

        fieldLabel = string.Empty;
        return false;
    }

    private IILocal EnsureAsyncInvestigationPointerLocal()
    {
        return _asyncInvestigationPointerLocal ??= ILGenerator.DeclareLocal(typeof(UIntPtr));
    }

    private void EmitAsyncInvestigationLog(string fieldLabel, AsyncInvestigationOperation operation)
    {
        var options = Compilation.Options.AsyncInvestigation;
        if (!options.IsEnabled)
            return;

        var pointerLocal = EnsureAsyncInvestigationPointerLocal();
        ILGenerator.Emit(OpCodes.Conv_U);
        ILGenerator.Emit(OpCodes.Stloc, pointerLocal);

        var stepLabel = GetAsyncInvestigationStepLabel(options);
        var format = $"{stepLabel}:{fieldLabel}:{GetAsyncInvestigationOperationName(operation)} -> 0x{{0:x}}";
        ILGenerator.Emit(OpCodes.Ldstr, format);
        ILGenerator.Emit(OpCodes.Ldloc, pointerLocal);
        ILGenerator.Emit(OpCodes.Conv_U8);
        ILGenerator.Emit(OpCodes.Box, typeof(ulong));
        ILGenerator.Emit(OpCodes.Call, StringFormatStringObject);
        ILGenerator.Emit(OpCodes.Call, ConsoleWriteLineString);
    }

    internal void EmitAsyncInvestigationAddressLogPreservingPointer(string fieldLabel)
    {
        if (!Compilation.Options.AsyncInvestigation.IsEnabled)
            return;

        ILGenerator.Emit(OpCodes.Dup);
        EmitAsyncInvestigationLog(fieldLabel, AsyncInvestigationOperation.Address);
    }

    private string GetAsyncInvestigationStepLabel(AsyncInvestigationOptions options)
    {
        if (options.PointerLabelScope == AsyncInvestigationPointerLabelScope.IncludeAsyncMethodName &&
            MethodSymbol.ContainingType is SourceNamedTypeSymbol { } containingType &&
            containingType is SynthesizedAsyncStateMachineTypeSymbol stateMachine &&
            stateMachine.AsyncMethod is MethodSymbol asyncMethod)
        {
            var qualifier = SanitizeAsyncInvestigationQualifier(asyncMethod.Name);
            if (!string.IsNullOrEmpty(qualifier))
                return $"{options.StepLabel}/{qualifier}";
        }

        return options.StepLabel;
    }

    private static string SanitizeAsyncInvestigationQualifier(string name)
    {
        if (string.IsNullOrEmpty(name))
            return string.Empty;

        var builder = new StringBuilder(name.Length);
        foreach (var ch in name)
        {
            if (char.IsLetterOrDigit(ch) || ch == '_' || ch == '.')
            {
                builder.Append(ch);
            }
            else
            {
                builder.Append('_');
            }
        }

        return builder.ToString().Trim('_');
    }

    internal void EmitAsyncInvestigationStore(FieldSymbol fieldSymbol, FieldInfo? info = null)
    {
        if (!TryGetAsyncInvestigationFieldLabel(fieldSymbol, out var label))
            return;

        if (fieldSymbol.IsStatic)
        {
            ILGenerator.Emit(OpCodes.Ldsflda, info ?? GetField(fieldSymbol));
        }
        else
        {
            ILGenerator.Emit(OpCodes.Ldarg_0);
            ILGenerator.Emit(OpCodes.Ldflda, info ?? GetField(fieldSymbol));
        }

        EmitAsyncInvestigationLog(label, AsyncInvestigationOperation.Store);
    }

    private static string GetAsyncInvestigationOperationName(AsyncInvestigationOperation operation)
        => operation switch
        {
            AsyncInvestigationOperation.Load => "load",
            AsyncInvestigationOperation.Store => "store",
            AsyncInvestigationOperation.Address => "addr",
            _ => operation.ToString().ToLowerInvariant()
        };

    private enum AsyncInvestigationOperation
    {
        Load,
        Store,
        Address
    }

    private IILocal? _asyncInvestigationPointerLocal;

    internal void EmitAsyncInvestigationLoad(string fieldLabel)
        => EmitAsyncInvestigationLog(fieldLabel, AsyncInvestigationOperation.Load);

    internal void EmitDecimalConstant(decimal value) => LiteralEmission.EmitDecimal(ILGenerator, value);
}
