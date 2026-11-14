using System.Reflection;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEFieldSymbol : PESymbol, FieldSymbol
{
    internal override string DocumentationMemberId => DocumentationCommentIdBuilder.GetFieldMemberId(GetFieldInfo());

    private readonly ReflectionFieldTypeProvider _reflectionTypeLoader;
    private readonly FieldInfo _fieldInfo;
    private TypeSymbol? _type;
    private Accessibility? _accessibility;
    private FieldInfo? _runtimeFieldInfo;

    public PEFieldSymbol(ReflectionFieldTypeProvider reflectionTypeLoader, FieldInfo fieldInfo, NamedTypeSymbol containingType, Location[] locations)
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
            _type ??= _reflectionTypeLoader.ResolveType(_fieldInfo)
                ?? _reflectionTypeLoader.ErrorTypeSymbol;
            return _type;
        }
    }
    public RefKind RefKind => _fieldInfo.FieldType.IsByRef ? RefKind.Ref : RefKind.None;

    private bool? _isRequired = null;

    public bool IsRequired
    {
        get
        {
            _isRequired ??= _fieldInfo.GetCustomAttributesData().Any(attribute => attribute.AttributeType.FullName == "System.Runtime.CompilerServices.RequiredMemberAttribute");
            return _isRequired.Value;
        }
    }

    public override Accessibility DeclaredAccessibility
    {
        get
        {
            _accessibility ??= MapAccessibility(_fieldInfo);
            return _accessibility.Value;
        }
    }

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
