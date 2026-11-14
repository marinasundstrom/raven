using System;
using System.Linq;
using System.Reflection;

namespace Raven.CodeAnalysis.Symbols;

internal static class PEMethodKind
{
    internal static MethodKind Classify(MethodBase method) => method.Name switch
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

    private static bool IsInitOnly(MethodBase method)
        => method is MethodInfo info && info.ReturnParameter.GetRequiredCustomModifiers()
            .Any(modifier => modifier.FullName == "System.Runtime.CompilerServices.IsExternalInit");
}
