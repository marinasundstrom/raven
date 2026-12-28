using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed partial class RuntimeAttributeEmission
{
    internal Type? NullableAttributeType => _nullable?.RuntimeType;
    internal Type? NullableContextAttributeType { get; private set; }
    internal Type? TupleElementNamesAttributeType { get; private set; }
    internal Type? DiscriminatedUnionAttributeType { get; private set; }
    internal Type? RavenUnionCaseAttributeType { get; private set; }
    internal Type? RavenUnionCompanionAttributeType { get; private set; }
    internal Type? RavenOptionNoneDefaultValueAttributeType { get; private set; }
    internal Type? ClosedHierarchyAttributeType { get; private set; }

    private EmbeddedAttribute? _nullable;
    private ConstructorInfo? _nullableContextCtor;
    private ConstructorInfo? _tupleElementNamesCtor;
    private ConstructorInfo? _discriminatedUnionCtor;
    private ConstructorInfo? _ravenUnionCaseCtor;
    private ConstructorInfo? _ravenUnionCompanionCtor;
    private ConstructorInfo? _ravenOptionNoneDefaultValueCtor;
    private ConstructorInfo? _closedHierarchyCtor;
    private ConstructorInfo? _frameworkClosedCtor;
    private ConstructorInfo? _patternParameterAttributeConstructor;

    internal void BindUnionAttribute()
    {
        if (DiscriminatedUnionAttributeType is null)
        {
            DiscriminatedUnionAttributeType = ResolveReferencedRuntimeType(
                "System.Runtime.CompilerServices.UnionAttribute")
                ?? ResolveReferencedRuntimeType("System.Runtime.CompilerServices.DiscriminatedUnionAttribute");
            _discriminatedUnionCtor = DiscriminatedUnionAttributeType?.GetConstructor(Type.EmptyTypes);
        }
    }

    internal void ApplyNullableAttribute(TypeSymbol type, Action<ConstructorInfo, byte[]> apply)
    {
        var flags = SignatureMetadata.NullableFlags(type);
        if (flags is null)
            return;

        var attribute = GetNullableAttribute();
        if (flags.Count == 1)
            apply(attribute.Constructor, SignatureMetadata.SingleFlag(flags[0]));
        else
            apply(attribute.ArrayConstructor
                ?? throw new InvalidOperationException("Missing NullableAttribute(byte[]) constructor."), SignatureMetadata.FlagArray(flags));
    }

    internal void ApplyGenericParameterNullability(GenericTypeParameterBuilder builder, byte flag)
    {
        var attribute = GetNullableAttribute();
        builder.SetCustomAttribute(attribute.Constructor, SignatureMetadata.SingleFlag(flag));
    }

    internal void ApplyNullableContextAttribute(Action<ConstructorInfo, byte[]> apply)
    {
        apply(GetNullableContextConstructor(), SignatureMetadata.SingleFlag(1));
    }

    internal CustomAttributeBuilder? CreateTupleElementNamesAttribute(TypeSymbol type)
    {
        var names = SignatureMetadata.TupleNames(type);
        if (names is null)
            return null;

        return new CustomAttributeBuilder(GetTupleElementNamesConstructor(), [names]);
    }

    internal void ApplyDiscriminatedUnionAttribute(Action<ConstructorInfo, byte[]> apply)
    {
        EnsureDiscriminatedUnionAttributeType();
        apply(_discriminatedUnionCtor
            ?? throw new InvalidOperationException("Missing UnionAttribute() constructor."), AttributeBlob.Parameterless());
    }

    internal void ApplyRavenUnionCaseAttribute(
        string caseTypeMetadataName,
        string name,
        int ordinal,
        Action<ConstructorInfo, byte[]> apply)
    {
        ArgumentNullException.ThrowIfNull(caseTypeMetadataName);
        ArgumentNullException.ThrowIfNull(name);

        apply(GetRavenUnionCaseConstructor(), AttributeBlob.UnionCase(caseTypeMetadataName, name, ordinal));
    }

    internal void ApplyRavenUnionCompanionAttribute(
        string unionTypeMetadataName,
        Action<ConstructorInfo, byte[]> apply)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(unionTypeMetadataName);

        apply(GetRavenUnionCompanionConstructor(), AttributeBlob.StringArgument(unionTypeMetadataName));
    }

    internal void ApplyRavenOptionNoneDefaultValueAttribute(Action<ConstructorInfo, byte[]> apply)
    {
        apply(GetRavenOptionNoneDefaultValueConstructor(), AttributeBlob.Parameterless());
    }

    internal void ApplyClosedHierarchyAttribute(
        TypeKind typeKind,
        ImmutableArray<NamedTypeSymbol> permittedTypes,
        Action<ConstructorInfo, byte[]> apply)
    {
        if (typeKind == TypeKind.Class && GetFrameworkClosedConstructor() is { } constructor)
        {
            apply(constructor, AttributeBlob.ClosedHierarchy(permittedTypes, Compilation.AssemblyName, true));
            return;
        }

        apply(GetClosedHierarchyConstructor(), AttributeBlob.ClosedHierarchy(permittedTypes, Compilation.AssemblyName, false));
    }

    private ConstructorInfo? GetFrameworkClosedConstructor()
    {
        if (_frameworkClosedCtor is { } cached)
            return cached;

        // A compiler or analyzer reference may contain its own internal compatibility marker.
        const string name = "System.Runtime.CompilerServices.IsClosedTypeAttribute";
        if (Compilation.GetTypeByMetadataName(name) is not PENamedTypeSymbol { DeclaredAccessibility: Accessibility.Public } marker)
            return null;

        return _frameworkClosedCtor = marker.GetTypeInfo().AsType().GetConstructor(Type.EmptyTypes);
    }

    private EmbeddedAttribute GetNullableAttribute()
    {
        if (_nullable is { } cached)
            return cached;

        var embedded = EmbeddedAttributes.Nullable(generator.ModuleBuilder);
        _nullable = embedded;
        return embedded;
    }

    private ConstructorInfo GetNullableContextConstructor()
    {
        if (_nullableContextCtor is { } cached)
            return cached;

        var embedded = EmbeddedAttributes.NullableContext(generator.ModuleBuilder);
        NullableContextAttributeType = embedded.RuntimeType;
        _nullableContextCtor = embedded.Constructor;
        return embedded.Constructor;
    }

    private ConstructorInfo GetTupleElementNamesConstructor()
    {
        if (_tupleElementNamesCtor is { } cached)
            return cached;

        var type = Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.TupleElementNamesAttribute")
            ?? throw new InvalidOperationException("Type 'System.Runtime.CompilerServices.TupleElementNamesAttribute' not found in runtime assemblies.");
        var ctor = type.GetConstructor([typeof(string[])])
            ?? throw new InvalidOperationException("Missing TupleElementNamesAttribute(string[]) constructor.");
        TupleElementNamesAttributeType = type;
        _tupleElementNamesCtor = ctor;
        return ctor;
    }

    private void EnsureDiscriminatedUnionAttributeType()
    {
        if (DiscriminatedUnionAttributeType is not null)
            return;

        if (TargetRuntimeTypeExists("System.Runtime.CompilerServices.UnionAttribute") ||
            TargetRuntimeTypeExists("System.Runtime.CompilerServices.DiscriminatedUnionAttribute"))
        {
            BindUnionAttribute();
            if (DiscriminatedUnionAttributeType is not null)
                return;
        }

        if (!Compilation.Options.EmbedCoreTypes)
        {
            throw new InvalidOperationException("Type 'System.Runtime.CompilerServices.UnionAttribute' not found in runtime assemblies.");
        }

        var embedded = EmbeddedAttributes.Union(generator);
        DiscriminatedUnionAttributeType = embedded.RuntimeType;
        _discriminatedUnionCtor = embedded.Constructor;
    }

    private bool TargetRuntimeTypeExists(string metadataName)
        => Compilation.GetTypeByMetadataName(metadataName) is NamedTypeSymbol { TypeKind: not TypeKind.Error };

    private Type? ResolveTargetAttribute(string metadataName)
        => TargetRuntimeTypeExists(metadataName) ? Compilation.DotNetHostRuntime.ResolveRuntimeType(metadataName) : null;

    private ConstructorInfo GetRavenUnionCaseConstructor()
    {
        if (_ravenUnionCaseCtor is { } cached)
            return cached;

        const string metadataName = "Raven.Runtime.CompilerServices.RavenUnionCaseAttribute";
        var type = ResolveTargetAttribute(metadataName);
        if (type?.GetConstructor([typeof(string), typeof(string), typeof(int)]) is { } ctor)
        {
            RavenUnionCaseAttributeType = type;
            _ravenUnionCaseCtor = ctor;
            return ctor;
        }

        var embedded = EmbeddedAttributes.UnionCase(generator);
        RavenUnionCaseAttributeType = embedded.RuntimeType;
        _ravenUnionCaseCtor = embedded.Constructor;
        return embedded.Constructor;
    }

    private ConstructorInfo GetRavenUnionCompanionConstructor()
    {
        if (_ravenUnionCompanionCtor is { } cached)
            return cached;

        const string metadataName = "Raven.Runtime.CompilerServices.RavenUnionCompanionAttribute";
        var type = ResolveTargetAttribute(metadataName);
        if (type?.GetConstructor([typeof(string)]) is { } ctor)
        {
            RavenUnionCompanionAttributeType = type;
            _ravenUnionCompanionCtor = ctor;
            return ctor;
        }

        var embedded = EmbeddedAttributes.UnionCompanion(generator);
        RavenUnionCompanionAttributeType = embedded.RuntimeType;
        _ravenUnionCompanionCtor = embedded.Constructor;
        return embedded.Constructor;
    }

    private ConstructorInfo GetRavenOptionNoneDefaultValueConstructor()
    {
        if (_ravenOptionNoneDefaultValueCtor is { } cached)
            return cached;

        const string metadataName = "Raven.Runtime.CompilerServices.RavenOptionNoneDefaultValueAttribute";
        var type = ResolveTargetAttribute(metadataName);
        if (type?.GetConstructor(Type.EmptyTypes) is { } ctor)
        {
            RavenOptionNoneDefaultValueAttributeType = type;
            _ravenOptionNoneDefaultValueCtor = ctor;
            return ctor;
        }

        var embedded = EmbeddedAttributes.OptionNone(generator, metadataName);
        RavenOptionNoneDefaultValueAttributeType = embedded.RuntimeType;
        _ravenOptionNoneDefaultValueCtor = embedded.Constructor;
        return embedded.Constructor;
    }

    internal CustomAttributeBuilder? CreatePatternParameterAttribute(ParameterSymbol parameter)
    {
        if (parameter.BindingPattern is not { } pattern)
            return null;

        var ctor = _patternParameterAttributeConstructor;
        if (ctor is null)
        {
            var existingType = ResolveTargetAttribute(ParameterPatternFacts.AttributeMetadataName);
            ctor = existingType?.GetConstructor([typeof(int), typeof(string)]) ?? EmbeddedAttributes.Pattern(generator).Constructor;
            _patternParameterAttributeConstructor = ctor;
        }

        return new CustomAttributeBuilder(ctor,
            [ParameterPatternFacts.MetadataVersion, ParameterPatternFacts.GetDisplayText(pattern)]);
    }

    private ConstructorInfo GetClosedHierarchyConstructor()
    {
        if (_closedHierarchyCtor is { } cached)
            return cached;

        var embedded = EmbeddedAttributes.ClosedHierarchy(generator);
        ClosedHierarchyAttributeType = embedded.RuntimeType;
        _closedHierarchyCtor = embedded.Constructor;
        return embedded.Constructor;
    }
}
