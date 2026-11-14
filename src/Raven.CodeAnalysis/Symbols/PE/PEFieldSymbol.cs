using System.Reflection;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEFieldSymbol : PESymbol, FieldSymbol
{
    internal override string DocumentationMemberId => DocumentationCommentIdBuilder.GetFieldMemberId(GetFieldInfo());

    private readonly ReflectionTypeLoader _reflectionTypeLoader;
    private readonly FieldInfo _fieldInfo;
    private TypeSymbol? _type;
    private Accessibility? _accessibility;
    private FieldInfo? _runtimeFieldInfo;

    public PEFieldSymbol(ReflectionTypeLoader reflectionTypeLoader, FieldInfo fieldInfo, NamedTypeSymbol containingType, Location[] locations)
        : base(containingType, containingType, containingType.ContainingNamespace, locations)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _fieldInfo = fieldInfo;
    }

    public override SymbolKind Kind => SymbolKind.Field;
    public override string Name => _fieldInfo.Name;
    public override string MetadataName => _fieldInfo.Name;

    public virtual TypeSymbol Type
    {
        get
        {
            return _type ??= _reflectionTypeLoader.ResolveType(_fieldInfo)
                ?? _reflectionTypeLoader.Compilation.ErrorTypeSymbol;
        }
    }
    public RefKind RefKind => _fieldInfo.FieldType.IsByRef ? RefKind.Ref : RefKind.None;

    bool? _isRequired = null;

    public bool IsRequired
    {
        get
        {
            return _isRequired ??= _fieldInfo.GetCustomAttributesData().Any(attribute => attribute.AttributeType.FullName == "System.Runtime.CompilerServices.RequiredMemberAttribute");
        }
    }

    public override Accessibility DeclaredAccessibility => _accessibility ??= MapAccessibility(_fieldInfo);

    public override bool IsStatic => _fieldInfo.IsStatic;
    public virtual bool IsConst => _fieldInfo.IsLiteral;

    public virtual bool IsReadOnly => _fieldInfo is null || _fieldInfo.IsInitOnly || _fieldInfo.IsLiteral;

    public object? GetConstantValue() => IsConst ? _fieldInfo.GetRawConstantValue() : null;

    public virtual FieldInfo GetFieldInfo()
    {
        if (_runtimeFieldInfo is not null)
            return _runtimeFieldInfo;

        var runtimeField = _reflectionTypeLoader.ResolveRuntimeField(_fieldInfo);
        if (runtimeField is not null)
        {
            _runtimeFieldInfo = runtimeField;
            return runtimeField;
        }

        return _fieldInfo;
    }
}
