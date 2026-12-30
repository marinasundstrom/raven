using System;
using System.Reflection;

namespace Raven.CodeAnalysis.Symbols;

internal static class PEOverloadPriority
{
    public static bool TryRead(MethodBase methodBase, out int priority)
    {
        priority = 0;

        try
        {
            var definition = methodBase;

            // MetadataLoadContext cannot resolve GetBaseDefinition. Nonvirtual
            // and new-slot methods already declare their own base definition.
            if (definition is System.Reflection.MethodInfo { IsVirtual: true } methodInfo &&
                (methodInfo.Attributes & System.Reflection.MethodAttributes.NewSlot) == 0)
            {
                definition = methodInfo.GetBaseDefinition();
            }

            foreach (var attribute in definition.GetCustomAttributesData())
            {
                if (!string.Equals(attribute.AttributeType.FullName,
                        "System.Runtime.CompilerServices.OverloadResolutionPriorityAttribute",
                        StringComparison.Ordinal))
                {
                    continue;
                }

                if (attribute.ConstructorArguments.Count == 1 &&
                    attribute.ConstructorArguments[0].Value is int constructorPriority)
                {
                    priority = constructorPriority;
                    return true;
                }
            }
        }
        catch
        {
        }

        return false;
    }
}
