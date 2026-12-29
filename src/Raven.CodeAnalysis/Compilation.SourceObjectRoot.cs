using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private SourceNamedTypeSymbol? _sourceObjectRoot;
    private Dictionary<string, SpecialType>? _sourceCoreSpecialTypes;

    internal SpecialType GetSourceCoreSpecialType(CliRuntimeContract runtime, NamedTypeSymbol type)
    {
        if (!MetadataTypePolicy.UsesSourceCore(Options) ||
            type.ContainingType is not null || type.ContainingAssembly?.Name != AssemblyName)
            return SpecialType.None;

        var index = Volatile.Read(ref _sourceCoreSpecialTypes) ?? CreateSourceCoreIndex(runtime);
        return index.TryGetValue(type.ToFullyQualifiedMetadataName(), out var special) ? special : SpecialType.None;
    }

    private Dictionary<string, SpecialType> CreateSourceCoreIndex(CliRuntimeContract runtime)
    {
        var index = new Dictionary<string, SpecialType>(StringComparer.Ordinal);
        foreach (var special in Enum.GetValues<SpecialType>())
        {
            if (special is not (SpecialType.None or SpecialType.System_Unit))
                index.TryAdd(runtime.GetSpecialTypeMetadataName(special), special);
        }

        return Interlocked.CompareExchange(ref _sourceCoreSpecialTypes, index, null) ?? index;
    }

    internal bool IsSelectedObjectRoot(NamedTypeSymbol type) => ReferenceEquals(type, _sourceObjectRoot);

    private bool _sourceObjectRootHasBase;

    internal void SetDeclaredBaseType(SourceNamedTypeSymbol type, NamedTypeSymbol baseType)
    {
        // Imported classes already derive from the selected root. Keep the invalid
        // declaration for validation without publishing a cyclic base chain.
        if (IsSelectedObjectRoot(type))
        {
            _sourceObjectRootHasBase = true;
            return;
        }

        type.SetBaseType(baseType);
    }

    internal string? ValidateSourceObjectRoot()
        => !_sourceObjectRootHasBase && _sourceObjectRoot is
        {
            DeclaredAccessibility: Accessibility.Public, IsAbstract: true,
            IsStatic: false, BaseType: null
        } root && !root.GetMembers().OfType<FieldSymbol>().Any(static field => !field.IsStatic)
            ? null : "source Object ownership requires a public abstract fieldless nongeneric System.Object class without a base";

    // Declaration shells are complete, but no member signatures have been bound.
    internal void BindSourceObjectRoot(AssemblySymbol assembly)
    {
        if (assembly.GetTypeByMetadataName("System.Object") is not SourceNamedTypeSymbol
            { TypeKind: TypeKind.Class, Arity: 0, ContainingType: null } root)
        {
            _sourceObjectRoot = null;
            return;
        }

        _sourceObjectRoot = root;
        root.SetBaseType(null);
        var declarations = _declaredTypeSymbols.Values;
        foreach (var type in declarations)
        {
            if (!ReferenceEquals(type, root) && type.BaseType?.SpecialType == SpecialType.System_Object)
                type.SetBaseType(root);
        }

        if (Options.MetadataImportOptions?.UseSourceCore != true)
            return;

        NamedTypeSymbol? valueType = null;
        NamedTypeSymbol? enumType = null;
        foreach (var type in declarations)
        {
            if (ReferenceEquals(type, root) || type.BaseType is { TypeKind: not TypeKind.Error })
                continue;

            switch (type.TypeKind)
            {
                case TypeKind.Struct:
                    valueType ??= assembly.GetTypeByMetadataName("System.ValueType");
                    type.SetBaseType(valueType);
                    break;
                case TypeKind.Enum:
                    enumType ??= assembly.GetTypeByMetadataName("System.Enum");
                    type.SetBaseType(enumType);
                    break;
                case TypeKind.Class:
                    type.SetBaseType(root);
                    break;
            }
        }
    }
}
