using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MethodGroupCompatibility
{
    internal static bool IsCompatible(BoundMethodGroupExpression methodGroup, NamedTypeSymbol delegateType,
        MethodGroupCompatibilityServices services)
    {
        if (delegateType.TypeKind != TypeKind.Delegate || delegateType.GetDelegateInvokeMethod() is not { } invoke)
            return false;

        foreach (var candidate in methodGroup.Methods)
        {
            services.ThrowIfCancellationRequested();
            if (candidate is null)
                continue;

            var constructed = services.ConstructCandidate(candidate, invoke);
            if (constructed is not null && HasCompatibleSignature(constructed, invoke, services))
                return true;
        }

        return false;
    }

    internal static bool HasCompatibleSignature(MethodSymbol method, MethodSymbol invoke, MethodGroupCompatibilityServices services)
    {
        // Delegate invocation does not expand optional or params parameters.
        if (method.Parameters.Length != invoke.Parameters.Length)
            return false;

        for (var i = 0; i < invoke.Parameters.Length; i++)
        {
            services.ThrowIfCancellationRequested();
            var invokeParameter = invoke.Parameters[i];
            var methodParameter = method.Parameters[i];
            if (invokeParameter.RefKind != methodParameter.RefKind)
                return false;

            if (invokeParameter.RefKind != RefKind.None)
            {
                // Storage is invariant even when value conversion would be valid.
                var source = OverloadInferenceTypes.GetByRefInferenceElementType(invokeParameter.Type);
                var destination = OverloadInferenceTypes.GetByRefInferenceElementType(methodParameter.Type);
                if (!SymbolEqualityComparer.IgnoringNullability.Equals(source, destination))
                    return false;
                continue;
            }

            var conversion = services.ClassifyConversion(invokeParameter.Type, methodParameter.Type, includeUserDefined: true);
            if (!conversion.Exists || !conversion.IsImplicit)
                return false;
        }

        var delegateReturn = invoke.ReturnType;
        var methodReturn = method.ReturnType;
        if (delegateReturn.SpecialType == SpecialType.System_Void)
            return methodReturn.SpecialType is SpecialType.System_Void or SpecialType.System_Unit;

        var returnConversion = services.ClassifyConversion(methodReturn, delegateReturn, includeUserDefined: true);
        return returnConversion.Exists && returnConversion.IsImplicit;
    }
}
