using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class InvocationArgumentEmission
{
    internal static void EmitExtension(ExpressionGenerator host, BoundInvocationExpression invocation,
        MethodSymbol target, ImmutableArray<ParameterSymbol> parameters, bool receiverAlreadyLoaded)
    {
        var arguments = InvocationFacts.Arguments(invocation);
        var receiver = invocation.Receiver;
        var extension = invocation.ExtensionReceiver;
        var qualified = extension is null && receiver is BoundTypeExpression;
        var receiverInArguments = extension is null && receiver is null && arguments.Count == parameters.Length;
        var qualifierInArguments = extension is null && (receiver is null || qualified) &&
            arguments.Count == parameters.Length + 1;
        var staticCall = qualified && arguments.Count == parameters.Length;

        // A lowered type qualifier has no runtime value. A lowered receiver
        // supplies parameter zero unless conditional access already loaded it.
        var argumentStart = qualifierInArguments || receiverInArguments ? 1 : 0;
        var parameterStart = qualifierInArguments || staticCall ? 0 : 1;
        if (parameterStart == 1 && !receiverAlreadyLoaded)
        {
            var value = receiverInArguments ? arguments[0] : extension ?? receiver;
            if (value is null)
                throw new InvalidOperationException($"Extension invocation '{target}' did not provide a receiver during emission.");

            Emit(host, value, parameters[0]);
        }

        if (arguments.Count - argumentStart != parameters.Length - parameterStart)
        {
            var shapes = string.Join(", ", arguments.Select(static argument => $"{argument.GetType().Name}:{argument.Type}"));
            throw new InvalidOperationException(
                $"Extension invocation '{target}' argument count mismatch during emission. " +
                $"Arguments={arguments.Count}, Parameters={parameters.Length}, " +
                $"HasExplicitStaticQualifier={qualified}, StaticQualifiedExtensionCall={staticCall}, " +
                $"LoweredReceiverInArguments={receiverInArguments}, LoweredStaticQualifierInArguments={qualifierInArguments}, ReceiverAlreadyLoaded={receiverAlreadyLoaded}, " +
                $"ReceiverShape={receiver?.GetType().Name}:{receiver?.Type}, " +
                $"ExtensionReceiverShape={extension?.GetType().Name}:{extension?.Type}, " +
                $"ArgumentShapes=[{shapes}].");
        }

        for (var i = argumentStart; i < arguments.Count; i++)
            Emit(host, arguments[i], parameters[i - argumentStart + parameterStart]);

        host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(target));
    }

    internal static void EmitOrdinary(ExpressionGenerator host, BoundInvocationExpression invocation, MethodSymbol target,
        ImmutableArray<ParameterSymbol> parameters, BoundExpression? receiver)
    {
        var arguments = InvocationFacts.Arguments(invocation);
        if (arguments.Count == 0 && parameters.Length == 1 && parameters[0].RefKind == RefKind.None &&
            parameters[0].Type.SpecialType == SpecialType.System_Unit)
        {
            host.EmitUnitValue();
            return;
        }

        var expanded = arguments.Count > parameters.Length && parameters.Length > 0 && parameters[^1].IsVarParams;
        if (!expanded && arguments.Count != parameters.Length)
        {
            var shapes = string.Join(", ", arguments.Select(static argument => $"{argument.GetType().Name}:{argument.Type}"));
            throw new InvalidOperationException(
                $"Invocation '{target}' argument count mismatch during emission. " +
                $"Arguments={arguments.Count}, Parameters={parameters.Length}, " +
                $"Receiver={receiver}, ExtensionReceiver={invocation.ExtensionReceiver}, " +
                $"ArgumentShapes=[{shapes}].");
        }

        var count = expanded ? parameters.Length - 1 : arguments.Count;
        for (var i = 0; i < count; i++)
        {
            var parameter = parameters[i];
            var argument = arguments[i] ?? throw new InvalidOperationException(
                $"Invocation '{target}' has a missing bound argument at index {i} during emission.");

            if (parameter.IsVarParams && argument is BoundCollectionExpression collection &&
                TryEmitSpread(host, collection, parameter.Type))
                continue;

            Emit(host, argument, parameter);
        }

        if (expanded)
            EmitExpanded(host, arguments, count, parameters[^1].Type);
    }

    private static void EmitExpanded(ExpressionGenerator host, IReadOnlyList<BoundExpression> arguments, int start, TypeSymbol destination)
    {
        var element = InvocationFacts.ParamsElement(destination)
            ?? throw new NotSupportedException("Expanded varargs emission requires a collection-typed params parameter.");
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldc_I4, arguments.Count - start);
        il.Emit(OpCodes.Newarr, host.ResolveClrType(element));

        for (var i = start; i < arguments.Count; i++)
        {
            var argument = arguments[i];
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Ldc_I4, i - start);
            host.EmitRequiredValue(argument);
            ConvertIfNeeded(host, argument.Type, element);
            ArrayAccessEmission.Store(host, element);
        }

        ConvertIfNeeded(host, host.Compilation.CreateArrayTypeSymbol(element), destination);
    }

    private static void ConvertIfNeeded(ExpressionGenerator host, TypeSymbol? source, TypeSymbol destination)
    {
        if (source is null || SymbolEqualityComparer.Default.Equals(source, destination))
            return;

        var conversion = host.Compilation.ClassifyConversion(source, destination);
        if (conversion.Exists && !conversion.IsIdentity)
            host.EmitConversion(source, destination, conversion);
    }

    private static bool TryEmitSpread(ExpressionGenerator host, BoundCollectionExpression collection, TypeSymbol parameterType)
    {
        var elements = collection.Elements as IReadOnlyList<BoundExpression> ?? collection.Elements.ToArray();
        if (elements.Count != 1 || elements[0] is not BoundSpreadElement spread ||
            spread.Expression.Type is not { } type)
            return false;

        var conversion = host.Compilation.ClassifyConversion(type, parameterType);
        if (!conversion.Exists || !conversion.IsImplicit)
            return false;

        host.EmitRequiredValue(spread.Expression);
        if (!conversion.IsIdentity)
            host.EmitConversion(type, parameterType, conversion);

        return true;
    }

    internal static void Emit(ExpressionGenerator host, BoundExpression argument, ParameterSymbol parameter)
    {
        if (parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In)
        {
            EmitAddress(host, argument);
            return;
        }

        var source = argument.Type;
        var destination = parameter.Type;
        if (source?.TypeKind == TypeKind.Null && destination is NullableTypeSymbol nullable &&
            nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            host.EmitDefaultValue(destination);
            return;
        }

        host.EmitRequiredValue(argument);
        if (source is null || SymbolEqualityComparer.Default.Equals(source, destination))
            return;

        var conversion = host.Compilation.ClassifyConversion(source, destination);
        if (conversion.Exists && !conversion.IsIdentity)
            host.EmitConversion(source, destination, conversion);
        else if (PatternTypeFacts.RequiresValueTypeHandling(source) && !PatternTypeFacts.RequiresValueTypeHandling(destination))
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(source));
    }

    private static void EmitAddress(ExpressionGenerator host, BoundExpression argument)
    {
        switch (argument)
        {
            case BoundAddressOfExpression address:
                StorageAddressEmission.Emit(host, address);
                break;
            case BoundLocalAccess local:
                VariableAccessEmission.EmitLocal(host, local.Local, address: local.Type is not AddressTypeSymbol);
                break;
            case BoundParameterAccess parameter:
                VariableAccessEmission.EmitParameterAddress(host, parameter.Parameter);
                break;
            case BoundBlockExpression block when host.Compilation.IsInterpolationHandler(block.Type):
                EmitHandlerAddress(host, block);
                break;
            default:
                throw new NotSupportedException($"Unsupported ref/out argument: {argument.GetType().Name}");
        }
    }

    private static void EmitHandlerAddress(ExpressionGenerator host, BoundBlockExpression handler)
    {
        var il = host.ILGenerator;
        var type = handler.Type ?? throw new InvalidOperationException("Missing interpolation handler type.");
        var temporary = il.DeclareLocal(host.ResolveClrType(type));
        host.EmitRequiredValue(handler);
        il.Emit(OpCodes.Stloc, temporary);
        il.Emit(OpCodes.Ldloca, temporary);
    }
}
