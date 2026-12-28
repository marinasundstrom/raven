using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AssignmentEmission
{
    internal static IILocal Save(ExpressionGenerator host, Type type)
    {
        var local = host.ILGenerator.DeclareLocal(type);
        host.ILGenerator.Emit(OpCodes.Stloc, local);
        return local;
    }

    internal static void Emit(ExpressionGenerator host, BoundAssignmentExpression node, bool preserveResult)
    {
        var result = preserveResult && node.Type is { SpecialType: not (SpecialType.System_Unit or SpecialType.System_Void) };
        switch (node)
        {
            case { Left: BoundPointerMemberAccessExpression { Member: FieldSymbol field } pointer }:
                host.EmitExpression(pointer, emitAddress: true);
                StoreIndirect(host, field.Type, node.Right, result);
                break;
            case BoundLocalAssignmentExpression local:
                StoreLocal(host, local.Local, local.Right, result);
                break;
            case BoundParameterAssignmentExpression parameter:
                EmitValue(host, parameter.Right, parameter.Parameter.Type);
                if (result)
                    host.ILGenerator.Emit(OpCodes.Dup);
                host.ILGenerator.Emit(OpCodes.Starg, (short)VariableAccessEmission.ArgumentIndex(host, parameter.Parameter));
                break;
            case BoundByRefAssignmentExpression indirect:
                host.EmitExpression(indirect.Reference, emitAddress: indirect.Reference is BoundParameterAccess);
                StoreIndirect(host, indirect.ElementType, indirect.Right, result);
                break;
            case BoundFieldAssignmentExpression member:
                FieldAccessEmission.Write(host, member, preserveResult);
                break;
            case BoundPropertyAssignmentExpression property:
                PropertyAccessEmission.Write(host, property);
                break;
            case BoundArrayAssignmentExpression array:
                ArrayAccessEmission.Assign(host, array.Left, array.Right);
                break;
            case BoundIndexerAssignmentExpression indexer:
                PropertyAccessEmission.EmitIndexer(host, indexer.Left, indexer.Right, receiverAlreadyLoaded: false);
                break;
            case BoundPatternAssignmentExpression pattern:
                PatternAssignmentEmission.Emit(host, pattern);
                break;
            default:
                throw new NotSupportedException($"Unknown assignment: {node.GetType().Name}");
        }

        if (preserveResult && node.Type?.SpecialType == SpecialType.System_Unit)
            host.EmitUnitValue();
    }

    private static void StoreLocal(ExpressionGenerator host, LocalSymbol local, BoundExpression value, bool result)
    {
        switch (local)
        {
            case SubmissionResultSymbol submission:
                host.EmitRequiredValue(value);
                SubmissionCodeGenerator.TryEmitResultStore(host, submission, submission.Type);
                return;
            case SubmissionVariableSymbol variable:
                StoreSubmission(host, variable, value, result);
                return;
        }

        if (VariableAccessEmission.TryLoadCapture(host, local, address: true))
        {
            StoreIndirect(host, local.Type, value, result);
            return;
        }

        var slot = host.GetLocal(local) ?? throw new InvalidOperationException($"Missing local builder for '{local.Name}'");
        EmitValue(host, value, local.Type);
        if (result)
            host.ILGenerator.Emit(OpCodes.Dup);
        host.ILGenerator.Emit(OpCodes.Stloc, slot);
        SubmissionCodeGenerator.TryEmitCurrentVariableStore(host, local, slot);
    }

    private static void EmitValue(ExpressionGenerator host, BoundExpression value, TypeSymbol destination)
    {
        host.EmitRequiredValue(value);
        if (value.Type is { } source && ValueConversionEmission.ShouldBoxForReferenceTarget(source, destination))
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(source));
    }

    private static void StoreIndirect(ExpressionGenerator host, TypeSymbol element, BoundExpression value, bool result)
    {
        var il = host.ILGenerator;
        IILocal? address = null;
        // Evaluate the destination once, but enter a branching RHS with an empty stack.
        if (BoundNodeFacts.ContainsControlTransfer(value) || CollectionEvaluation.MayEnumerate(value))
        {
            address = il.DeclareLocal(host.ResolveClrType(element).MakeByRefType());
            il.Emit(OpCodes.Stloc, address);
        }

        EmitValue(host, value, element);
        IILocal? stored = null;
        if (address is not null || result)
        {
            stored = il.DeclareLocal(host.ResolveClrType(element));
            il.Emit(OpCodes.Stloc, stored);
            if (address is not null)
                il.Emit(OpCodes.Ldloc, address);
            il.Emit(OpCodes.Ldloc, stored);
        }

        IndirectAccessEmission.Store(host, element);
        if (result && stored is not null)
            il.Emit(OpCodes.Ldloc, stored);
    }

    private static void StoreSubmission(ExpressionGenerator host, SubmissionVariableSymbol variable, BoundExpression value, bool result)
    {
        host.EmitRequiredValue(value);
        if (value.Type is { } source && !SymbolEqualityComparer.Default.Equals(source, variable.Type))
        {
            var conversion = host.Compilation.ClassifyConversion(source, variable.Type);
            if (conversion.Exists && !conversion.IsIdentity)
                host.EmitConversion(source, variable.Type, conversion);
        }

        var temporary = host.ILGenerator.DeclareLocal(host.ResolveClrType(variable.Type));
        host.ILGenerator.Emit(OpCodes.Stloc, temporary);
        SubmissionCodeGenerator.EmitVariableStore(host, variable, temporary);
        if (result)
            host.ILGenerator.Emit(OpCodes.Ldloc, temporary);
    }
}
