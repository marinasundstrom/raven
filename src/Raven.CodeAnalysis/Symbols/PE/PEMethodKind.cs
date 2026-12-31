using System;
using System.Linq;
using System.Reflection;

namespace Raven.CodeAnalysis.Symbols;

internal static class PEMethodKind
{
    // Accessors are loaded with their property or event. Ordinary methods may share their names.
    internal static bool ImportAsMethod(MethodInfo method) =>
        !method.IsSpecialName || method.Name == "<Extension>$" || method.Name.StartsWith("op_", StringComparison.Ordinal);

    internal static MethodKind Classify(MethodBase method)
    {
        if (!method.IsSpecialName)
            return method.Name.Contains('.') ? MethodKind.ExplicitInterfaceImplementation : MethodKind.Ordinary;

        return method.Name switch
        {
            "op_Implicit" or "op_Explicit" or "op_CheckedExplicit" => MethodKind.Conversion,
            var name when name.StartsWith("op_", StringComparison.Ordinal) => MethodKind.UserDefinedOperator,
            var name when name.StartsWith(".ctor", StringComparison.Ordinal) => MethodKind.Constructor,
            var name when name.StartsWith(".cctor", StringComparison.Ordinal) => MethodKind.StaticConstructor,
            var name when name.StartsWith("get_", StringComparison.Ordinal) => MethodKind.PropertyGet,
            var name when name.StartsWith("set_", StringComparison.Ordinal) => IsInitOnly(method) ? MethodKind.InitOnly : MethodKind.PropertySet,
            var name when name.StartsWith("add_", StringComparison.Ordinal) => MethodKind.EventAdd,
            var name when name.StartsWith("remove_", StringComparison.Ordinal) => MethodKind.EventRemove,
            var name when name.Contains('.') => MethodKind.ExplicitInterfaceImplementation,
            _ => MethodKind.Ordinary
        };
    }

    internal static bool IsOverride(MethodBase member)
    {
        if (member is not MethodInfo method || !method.IsVirtual)
            return false;

        // Covariant overrides use a new slot with an explicit base mapping.
        if ((method.Attributes & MethodAttributes.NewSlot) == 0 ||
            method.CustomAttributes.Any(attribute => attribute.AttributeType.FullName == "System.Runtime.CompilerServices.PreserveBaseOverridesAttribute"))
            return true;

        try
        {
            return method.GetBaseDefinition().DeclaringType != method.DeclaringType;
        }
        catch (NotSupportedException)
        {
            // Metadata-only reflection does not support GetBaseDefinition.
            return false;
        }
    }

    private static bool IsInitOnly(MethodBase method)
        => method is MethodInfo info && info.ReturnParameter.GetRequiredCustomModifiers()
            .Any(modifier => modifier.FullName == "System.Runtime.CompilerServices.IsExternalInit");
}
