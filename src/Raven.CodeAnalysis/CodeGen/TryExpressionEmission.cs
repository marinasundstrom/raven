using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TryExpressionEmission
{
    internal static void Emit(ExpressionGenerator host, BoundTryExpression node)
    {
        var il = host.ILGenerator;
        var resultType = node.Type ?? host.Compilation.ErrorTypeSymbol;
        var result = il.DeclareLocal(host.ResolveClrType(resultType));
        var exception = host.Compilation.GetSpecialType(SpecialType.System_Exception);
        var catchType = CatchType(node.ExceptionType, exception);
        var scope = new Scope(host);
        scope.EnterExceptionRegion(host.MethodBodyGenerator.GetOrCreateReturnLabel());

        il.BeginExceptionBlock();
        new ExpressionGenerator(scope, node.Expression).Emit();
        StoreCase(host, node.OkConstructor, node.Expression.Type ?? host.Compilation.ErrorTypeSymbol, resultType, result, failure: false);

        il.BeginCatchBlock(host.ResolveClrType(catchType));
        StoreCase(host, node.ErrorConstructor, catchType, resultType, result, failure: true);
        il.EndExceptionBlock();
        il.Emit(OpCodes.Ldloc, result);
    }

    private static TypeSymbol CatchType(TypeSymbol requested, TypeSymbol exception)
    {
        if (requested.TypeKind == TypeKind.Error)
            return exception;

        for (var current = requested; current is not null; current = current.BaseType)
            if (SymbolEqualityComparer.Default.Equals(current, exception))
                return requested;

        return exception;
    }

    private static void StoreCase(ExpressionGenerator host, MethodSymbol constructor, TypeSymbol payload,
        TypeSymbol resultType, IILocal result, bool failure)
    {
        var il = host.ILGenerator;
        if (constructor.Parameters.Length == 0)
        {
            if (payload.SpecialType != SpecialType.System_Void)
                il.Emit(OpCodes.Pop);
        }
        else if (!TryConvert(host, payload, constructor.Parameters[0].Type) && failure)
        {
            // A failure case that cannot carry this exception must not swallow it.
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Rethrow);
            return;
        }

        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
        TryConvert(host, constructor.ContainingType ?? host.Compilation.ErrorTypeSymbol, resultType);
        il.Emit(OpCodes.Stloc, result);
    }

    private static bool TryConvert(ExpressionGenerator host, TypeSymbol source, TypeSymbol target)
    {
        if (SymbolEqualityComparer.Default.Equals(source, target))
            return true;

        var conversion = host.Compilation.ClassifyConversion(source, target);
        if (conversion.Exists && !conversion.IsIdentity)
            host.EmitConversion(source, target, conversion);

        return conversion.Exists;
    }
}
