using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class FieldSymbolCodeGenResolver
{
    internal static FieldInfo GetClrFieldInfo(FieldSymbol fieldSymbol, CodeGenerator codeGen)
    {
        ArgumentNullException.ThrowIfNull(fieldSymbol);
        ArgumentNullException.ThrowIfNull(codeGen);

        if (codeGen.TryGetMetadataFieldProxy(fieldSymbol, out var proxy))
            return proxy;

        return fieldSymbol switch
        {
            TupleFieldSymbol tupleFieldSymbol => GetClrFieldInfo(tupleFieldSymbol.UnderlyingField, codeGen),
            SourceFieldSymbol sourceField => (FieldInfo)codeGen.GetMemberBuilder(sourceField),
            PEFieldSymbol peField => ResolveRuntimeFieldInfo(peField, codeGen),
            SubstitutedFieldSymbol substituted => SubstitutedMemberCodeGenResolver.GetFieldInfo(substituted, codeGen),
            _ => throw new NotSupportedException($"Unsupported field type: {fieldSymbol.GetType().Name}")
        };
    }

    private static FieldInfo ResolveRuntimeFieldInfo(PEFieldSymbol fieldSymbol, CodeGenerator codeGen)
    {
        var owner = fieldSymbol.ContainingType ??
            throw new InvalidOperationException($"Field symbol '{fieldSymbol}' is missing a containing type.");
        var runtimeType = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(owner, codeGen);
        var name = fieldSymbol.MetadataName;
        var isStatic = fieldSymbol.IsStatic;
        var bindingFlags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly |
                           (isStatic ? BindingFlags.Static : BindingFlags.Instance);
        var expectedFieldType = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(fieldSymbol.Type, codeGen);

        foreach (var candidate in runtimeType.GetFields(bindingFlags))
        {
            if (candidate.IsStatic == isStatic && string.Equals(candidate.Name, name, StringComparison.Ordinal) &&
                RuntimeFieldTypeMatches(candidate.FieldType, expectedFieldType))
                return candidate;
        }

        throw new MissingFieldException(runtimeType.FullName, $"{name} : {expectedFieldType.FullName}");
    }

    internal static bool RuntimeFieldTypeMatches(Type runtimeType, Type expectedType)
    {
        if (runtimeType == expectedType)
            return true;

        if (runtimeType.IsGenericTypeDefinition && expectedType.IsGenericType)
            return runtimeType == expectedType.GetGenericTypeDefinition();

        if (runtimeType.IsGenericType && expectedType.IsGenericTypeDefinition)
            return runtimeType.GetGenericTypeDefinition() == expectedType;

        return false;
    }
}
