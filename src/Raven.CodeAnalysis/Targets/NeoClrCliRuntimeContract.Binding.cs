using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Targets;

internal sealed partial class NeoClrCliRuntimeContract
{
    internal override INamedTypeSymbol? InterpolationWriter(Compilation compilation)
    {
        var type = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.InterpolationWriter");
        return type is not null && type.ContainingAssembly.Name == Options.MetadataImportOptions?.ObjectAssemblyName
            ? type : null;
    }

    internal override bool IsInterpolationCapture(ITypeSymbol? target) =>
        target is INamedTypeSymbol { Name: "InterpolatedText" or "TaggedTemplate" } type &&
        type.ContainingAssembly?.Name == Options.MetadataImportOptions?.ObjectAssemblyName &&
        type.ToFullyQualifiedMetadataName() is "System.Text.InterpolatedText" or "System.Text.TaggedTemplate";

    internal override bool SupportsFunctionTypeMethods => true;
    internal override bool SupportsFunctionReturnTypeProjection => true;
    internal override bool SupportsIntersectionTypes => true;
    internal override INamedTypeSymbol? PatternCollection(INamedTypeSymbol input, bool keyed)
    {
        var name = keyed ? "System.Collections.Map`2" : "System.Collections.Sequence`1";
        return input.AllInterfaces.Prepend(input).FirstOrDefault(candidate =>
            candidate.ContainingAssembly?.Name == Options.RuntimeIterationContract?.AssemblyName &&
            candidate.OriginalDefinition is INamedTypeSymbol definition && definition.ToFullyQualifiedMetadataName() == name);
    }

    internal override MapLiteralBinding? ResolveMapLiteral(INamedTypeSymbol target)
    {
        if (target.ContainingAssembly is not { } owner || owner.Name != Options.RuntimeIterationContract?.AssemblyName ||
            target.TypeArguments.Length != 2 || target.TypeArguments[0].SpecialType != SpecialType.System_String ||
            target.OriginalDefinition is not INamedTypeSymbol definition ||
            definition.ToFullyQualifiedMetadataName() is not ("System.Collections.Map`2" or "System.Collections.MutableMap`2"))
            return null;

        var key = target.TypeArguments[0];
        var value = target.TypeArguments[1];
        var pair = owner.GetTypeByMetadataName("System.Collections.KeyValuePair`2")?.Construct(key, value) as INamedTypeSymbol;
        var list = pair is null ? null : owner.GetTypeByMetadataName("System.Collections.ArrayList`1")?.Construct(pair) as INamedTypeSymbol;
        var map = owner.GetTypeByMetadataName("System.Collections.HashMap`2")?.Construct(key, value) as INamedTypeSymbol;
        var ordinal = owner.GetTypeByMetadataName("System.StringComparer")?.GetMembers("Ordinal").OfType<IPropertySymbol>()
            .FirstOrDefault(p => p.IsStatic);
        var pairCtor = pair?.InstanceConstructors.FirstOrDefault(c => c.Parameters.Length == 2);
        var listCtor = list?.InstanceConstructors.FirstOrDefault(c => c.Parameters.Length == 0);
        var add = list?.GetMembers("Add").OfType<IMethodSymbol>().FirstOrDefault(m => !m.IsStatic && m.Parameters.Length == 1);
        var mapCtor = map?.InstanceConstructors.FirstOrDefault(c => c.Parameters.Length == 2 &&
            c.Parameters[0].Type.OriginalDefinition is INamedTypeSymbol source && source.ToFullyQualifiedMetadataName() == "System.Collections.Iterable`1" &&
            c.Parameters[1].Type.OriginalDefinition is INamedTypeSymbol comparer && comparer.ToFullyQualifiedMetadataName() == "System.Collections.EqualityComparer`1");
        return pairCtor is null || listCtor is null || add is null || mapCtor is null || ordinal is null
            ? null : new MapLiteralBinding(pairCtor, listCtor, add, mapCtor, ordinal);
    }
    internal override bool SupportsCharKeyword => false;
    protected override string CharacterMetadataName => "System.Character";

    internal override (ITypeSymbol Type, INamedTypeSymbol? Definition) NormalizeResolvedType(
        Compilation compilation, ITypeSymbol type, INamedTypeSymbol? definition)
    {
        // Namespace spelling must select the explicitly owned Object, even when
        // namespace lookup encounters the bootstrap declaration first.
        if (Options.MetadataImportOptions is { ObjectAssemblyName: not null } rootImports &&
            type is INamedTypeSymbol { Arity: 0, ContainingType: null } objectType &&
            objectType.ContainingAssembly?.Name == rootImports.CoreAssemblyName &&
            objectType.ToFullyQualifiedMetadataName() == "System.Object")
        {
            type = definition = compilation.GetSpecialType(SpecialType.System_Object);
            if (type.TypeKind == TypeKind.Error)
                return (type, definition);
        }

        // Source handles implement runtime intrinsics while their signatures
        // retain the canonical bootstrap identity.
        if (Options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(SpecialType.System_RuntimeTypeHandle) == true &&
            type is INamedTypeSymbol { Arity: 0, ContainingType: null } sourceHandle &&
            SymbolEqualityComparer.Default.Equals(sourceHandle.ContainingAssembly, compilation.Assembly) &&
            sourceHandle.ToFullyQualifiedMetadataName() == "System.RuntimeTypeHandle")
        {
            type = definition = compilation.GetSpecialType(SpecialType.System_RuntimeTypeHandle);
            if (type.TypeKind == TypeKind.Error)
                return (type, definition);
        }

        // A source Character provider uses canonical grapheme storage in signatures,
        // just as scalar providers use their bootstrap primitive identities.
        if (Options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(SpecialType.System_Char) == true &&
            type is INamedTypeSymbol { Arity: 0, ContainingType: null } sourceCharacter &&
            SymbolEqualityComparer.Default.Equals(sourceCharacter.ContainingAssembly, compilation.Assembly) &&
            sourceCharacter.ToFullyQualifiedMetadataName() == "System.Character")
        {
            type = definition = compilation.GetSpecialType(SpecialType.System_Char);
            if (type.TypeKind == TypeKind.Error)
                return (type, definition);
        }

        // Keep the nominal definition while projecting the selected unit's value
        // type, including bootstrap declarations found through merged namespaces.
        if (Options.RuntimeUnitContract is { } unitContract &&
            unitContract.AssemblyName != Options.TargetCoreAssemblyName &&
            compilation.ResolveRuntimeUnitType() is { } selectedUnit &&
            (SymbolEqualityComparer.Default.Equals(type, selectedUnit) ||
             unitContract.TypeName == "System.Void" &&
             type is INamedTypeSymbol { Arity: 0, ContainingType: null, IsValueType: true } bootstrapUnit &&
             bootstrapUnit.ToFullyQualifiedMetadataName() == unitContract.TypeName &&
             bootstrapUnit.ContainingAssembly?.Name == Options.MetadataImportOptions?.CoreAssemblyName))
            type = compilation.GetSpecialType(SpecialType.System_Unit);

        return base.NormalizeResolvedType(compilation, type, definition);
    }

    internal override ITypeSymbol GetPointerElementType(Compilation compilation, ITypeSymbol type)
    {
        // Existing CLI bridge rule: a pointer to the selected Void unit is PTR
        // VOID, not a pointer to its nominal storage carrier.
        if (Options.RuntimeUnitContract is { TypeName: "System.Void", MapClrVoidToUnit: false } &&
            (type.SpecialType == SpecialType.System_Unit ||
             SymbolEqualityComparer.Default.Equals(type, compilation.ResolveRuntimeUnitType())))
            return compilation.GetSpecialType(SpecialType.System_Void);
        return type;
    }

    internal override INamedTypeSymbol? GetSourceMemberLookupType(Compilation compilation, INamedTypeSymbol type)
    {
        if (Options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(type.SpecialType) != true)
            return type;

        // Member lookup follows the selected source implementation; signature and
        // expression storage keep the bootstrap's canonical primitive identity.
        return compilation.Assembly.GetTypeByMetadataName(type.ToFullyQualifiedMetadataName());
    }
}
