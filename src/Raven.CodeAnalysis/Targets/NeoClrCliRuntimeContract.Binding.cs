using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Targets;

internal sealed partial class NeoClrCliRuntimeContract
{
    internal override NamedTypeSymbol? CommonResultError(RuntimeContractServices compilation, NamedTypeSymbol carrier,
        TypeSymbol left, TypeSymbol right) =>
        Options.MetadataImportOptions?.UseNativeMetadata == true
            ? NeoClrResultErrors.Find(compilation, carrier, left, right)
            : null;

    internal override (string Exposed, string Implementation) DefaultItemCollectionTypes
        => ("System.Collections.List`1", "System.Collections.ArrayList`1");

    internal override (string Exposed, string Implementation) DefaultKeyedCollectionTypes
        => ("System.Collections.Map`2", "System.Collections.HashMap`2");

    internal override bool IsInterpolationCapture(TypeSymbol? target) =>
        target is NamedTypeSymbol { Name: "FormattableText" or "TaggedTemplate" } type &&
        Options.MetadataImportOptions?.ObjectAssemblyName is { } provider &&
        type.ContainingAssembly?.Name == provider &&
        type.ToFullyQualifiedMetadataName() is "System.Text.FormattableText" or "System.Text.TaggedTemplate";

    internal override NamedTypeSymbol? InterpolationWriter(RuntimeContractServices compilation)
    {
        if (Options.MetadataImportOptions?.ObjectAssemblyName is not { } provider)
            return null;

        var writer = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.InterpolationWriter");
        return writer?.ContainingAssembly?.Name == provider ? writer : null;
    }

    internal override bool SupportsFunctionTypeMethods => true;
    internal override string? ErasedValueCarrierMetadataName => "System.Runtime.Value";

    internal override bool SupportsFunctionReturnTypeProjection => true;
    internal override bool SupportsIntersectionTypes => true;
    internal override NamedTypeSymbol? PatternCollection(NamedTypeSymbol input, bool keyed)
    {
        var name = keyed ? "System.Collections.Map`2" : "System.Collections.Sequence`1";
        return input.AllInterfaces.Prepend(input).FirstOrDefault(candidate =>
            candidate.ContainingAssembly?.Name == Options.RuntimeIterationContract?.AssemblyName &&
            candidate.OriginalDefinition is NamedTypeSymbol definition && definition.ToFullyQualifiedMetadataName() == name);
    }

    internal override MapLiteralBinding? ResolveMapLiteral(NamedTypeSymbol target) =>
        MapLiteralBinding.ResolveNeoClr(target, Options.RuntimeIterationContract?.AssemblyName);

    internal override bool SupportsCharKeyword => false;
    protected override string CharacterMetadataName => "System.Character";

    internal override (TypeSymbol Type, NamedTypeSymbol? Definition) NormalizeResolvedType(
        RuntimeContractServices compilation, TypeSymbol type, NamedTypeSymbol? definition)
    {
        // Namespace spelling must select the explicitly owned Object, even when
        // namespace lookup encounters the bootstrap declaration first.
        if (Options.MetadataImportOptions is { ObjectAssemblyName: not null } rootImports &&
            type is NamedTypeSymbol { Arity: 0, ContainingType: null } objectType &&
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
            type is NamedTypeSymbol { Arity: 0, ContainingType: null } sourceHandle &&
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
            type is NamedTypeSymbol { Arity: 0, ContainingType: null } sourceCharacter &&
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
             type is NamedTypeSymbol { Arity: 0, ContainingType: null, IsValueType: true } bootstrapUnit &&
             bootstrapUnit.ToFullyQualifiedMetadataName() == unitContract.TypeName &&
             bootstrapUnit.ContainingAssembly?.Name == Options.MetadataImportOptions?.CoreAssemblyName))
            type = compilation.GetSpecialType(SpecialType.System_Unit);

        return base.NormalizeResolvedType(compilation, type, definition);
    }

    internal override TypeSymbol GetPointerElementType(RuntimeContractServices compilation, TypeSymbol type)
    {
        // Existing CLI bridge rule: a pointer to the selected Void unit is PTR
        // VOID, not a pointer to its nominal storage carrier.
        if (Options.RuntimeUnitContract is { TypeName: "System.Void", MapClrVoidToUnit: false } &&
            (type.SpecialType == SpecialType.System_Unit ||
             SymbolEqualityComparer.Default.Equals(type, compilation.ResolveRuntimeUnitType())))
            return compilation.GetSpecialType(SpecialType.System_Void);
        return type;
    }

    internal override NamedTypeSymbol? GetSourceMemberLookupType(RuntimeContractServices compilation, NamedTypeSymbol type)
    {
        if (Options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(type.SpecialType) != true)
            return type;

        // Member lookup follows the selected source implementation; signature and
        // expression storage keep the bootstrap's canonical primitive identity.
        return compilation.Assembly.GetTypeByMetadataName(type.ToFullyQualifiedMetadataName());
    }
}
