using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

// Runtime constructors and parameterless marker builders belong to one emission.
internal sealed partial class RuntimeAttributeEmission(CodeGenerator generator)
{
    private Compilation Compilation => generator.Compilation;

    internal Type? ExtensionMarkerNameAttributeType { get; private set; }
    internal Type? FixedLengthArrayAttributeType { get; private set; }
    internal Type? ExtensionAttributeType { get; private set; }
    internal Type? TopLevelAttributeType { get; private set; }

    private ConstructorInfo? _extensionMarkerNameCtor;
    private ConstructorInfo? _fixedLengthArrayCtor;
    private CustomAttributeBuilder? _extension;
    private CustomAttributeBuilder? _compilerGenerated;
    private CustomAttributeBuilder? _isByRefLike;
    private CustomAttributeBuilder? _isReadOnly;
    private CustomAttributeBuilder? _scopedRef;
    private CustomAttributeBuilder? _topLevel;
    private CustomAttributeBuilder? _paramArray;
    private CustomAttributeBuilder? _paramCollection;

    internal Type? ResolveReferencedRuntimeType(string metadataName)
        => Compilation.GetTypeByMetadataName(metadataName) is PENamedTypeSymbol metadataType
            ? metadataType.GetTypeInfo().AsType()
            : Compilation.DotNetHostRuntime.ResolveRuntimeType(metadataName);

    internal void BindRuntimeTypes()
    {
        var runtime = Compilation.DotNetHostRuntime;
        ExtensionMarkerNameAttributeType ??= runtime.ResolveRuntimeType("System.Runtime.CompilerServices.ExtensionMarkerNameAttribute");
        _extensionMarkerNameCtor ??= ExtensionMarkerNameAttributeType?.GetConstructor([typeof(string)]);
        FixedLengthArrayAttributeType ??= runtime.ResolveRuntimeType("System.Runtime.CompilerServices.FixedLengthArrayAttribute")
            ?? runtime.ResolveRuntimeType("System.Runtime.CompilerServices.FixedSizeArrayAttribute");
        _fixedLengthArrayCtor ??= FixedLengthArrayAttributeType?.GetConstructor([typeof(int)]);
        ExtensionAttributeType ??= runtime.ResolveRuntimeType("System.Runtime.CompilerServices.ExtensionAttribute");
        TopLevelAttributeType ??= ResolveReferencedRuntimeType("System.Runtime.CompilerServices.TopLevelAttribute");
    }

    internal void PrepareExtensionMarker()
    {
        // Only scan syntax when the runtime lacks the marker. Recursive type graphs
        // cannot safely be walked while the core types are still being defined.
        if (ExtensionMarkerNameAttributeType is not null)
            return;

        foreach (var tree in Compilation.SyntaxTrees)
        {
            foreach (var node in tree.GetRoot().DescendantNodes())
            {
                if (node is not ExtensionDeclarationSyntax)
                    continue;

                var embedded = EmbeddedAttributes.ExtensionMarker(generator.ModuleBuilder);
                ExtensionMarkerNameAttributeType = embedded.RuntimeType;
                _extensionMarkerNameCtor = embedded.Constructor;
                return;
            }
        }
    }

    internal CustomAttributeBuilder? ExtensionMarker(string markerName)
        => string.IsNullOrWhiteSpace(markerName) || _extensionMarkerNameCtor is null
            ? null
            : new CustomAttributeBuilder(_extensionMarkerNameCtor, [markerName]);

    internal CustomAttributeBuilder? FixedLength(TypeSymbol type)
    {
        if (type is not ArrayTypeSymbol { FixedLength: int length, Rank: 1 })
            return null;

        if (FixedLengthArrayAttributeType is null)
        {
            var embedded = EmbeddedAttributes.FixedLength(generator.ModuleBuilder);
            FixedLengthArrayAttributeType = embedded.RuntimeType;
            _fixedLengthArrayCtor = embedded.Constructor;
        }

        return _fixedLengthArrayCtor is { } ctor ? new CustomAttributeBuilder(ctor, [length]) : null;
    }

    private static CustomAttributeBuilder? Marker(Type? type)
        => type?.GetConstructor(Type.EmptyTypes) is { } ctor ? new CustomAttributeBuilder(ctor, []) : null;

    internal CustomAttributeBuilder? Extension()
    {
        ExtensionAttributeType ??= Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.ExtensionAttribute");
        return _extension ??= Marker(ExtensionAttributeType);
    }

    internal CustomAttributeBuilder? TopLevel()
    {
        TopLevelAttributeType ??= ResolveReferencedRuntimeType("System.Runtime.CompilerServices.TopLevelAttribute");
        return _topLevel ??= Marker(TopLevelAttributeType);
    }

    internal CustomAttributeBuilder? CompilerGenerated()
        => _compilerGenerated ??= Marker(Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.CompilerGeneratedAttribute"));

    internal CustomAttributeBuilder? IsByRefLike()
        => _isByRefLike ??= Marker(Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.IsByRefLikeAttribute"));

    internal CustomAttributeBuilder? IsReadOnly()
        => _isReadOnly ??= Marker(Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.IsReadOnlyAttribute"));

    internal CustomAttributeBuilder? ScopedRef()
        => _scopedRef ??= Marker(Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.ScopedRefAttribute"));

    internal void ApplyParams(ParameterSymbol parameter, Action<CustomAttributeBuilder> apply)
    {
        if (!parameter.IsVarParams)
            return;

        var array = parameter.Type.GetNonNullableType() is ArrayTypeSymbol;
        var name = array ? "System.ParamArrayAttribute" : "System.Runtime.CompilerServices.ParamCollectionAttribute";
        foreach (var attribute in parameter.GetAttributes())
        {
            if (attribute.AttributeClass?.ToFullyQualifiedMetadataName() == name)
                return;
        }

        var marker = array ? _paramArray ??= ParamsMarker(name) : _paramCollection ??= ParamsMarker(name);
        if (marker is not null)
            apply(marker);
    }

    private CustomAttributeBuilder? ParamsMarker(string name)
    {
        if (Compilation.GetTypeByMetadataName(name) is not { } type)
            return null;

        foreach (var method in type.Constructors)
        {
            if (!method.IsStatic && method.DeclaredAccessibility == Accessibility.Public && method.Parameters.IsEmpty)
                return new CustomAttributeBuilder(generator.RuntimeSymbolResolver.GetConstructorInfo(method), []);
        }

        return null;
    }
}
