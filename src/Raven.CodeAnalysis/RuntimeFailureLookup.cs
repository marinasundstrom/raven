using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class RuntimeFailureLookup
{
    internal static MethodSymbol? Resolve(RuntimeFailureContract contract, NamespaceSymbol root)
    {
        var current = root;
        foreach (var part in contract.NamespaceName.Split('.'))
        {
            NamespaceSymbol? next = null;
            foreach (var member in current.GetMembers(part))
            {
                if (member is not NamespaceSymbol child) continue;
                if (next is not null) return null;
                next = child;
            }
            if (next is null) return null;
            current = next;
        }

        // A namespace function can also appear through its synthesized container.
        MethodSymbol? result = null;
        foreach (var member in current.GetMembers())
        {
            if (member is MethodSymbol method && !Consider(contract, method, ref result))
                return null;
            if (member is not SynthesizedNamespaceMembersClassSymbol container) continue;
            foreach (var candidate in container.GetMembers(contract.FunctionName))
                if (candidate is MethodSymbol function && !Consider(contract, function, ref result))
                    return null;
        }
        return result;
    }

    private static bool Consider(RuntimeFailureContract contract, MethodSymbol method, ref MethodSymbol? result)
    {
        if (method.Name != contract.FunctionName || !contract.Matches(method)) return true;
        if (result is not null) return SymbolEqualityComparer.Default.Equals(result, method);
        result = method;
        return true;
    }
}
