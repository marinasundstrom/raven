using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis;

namespace Raven.CodeAnalysis.Symbols;

internal partial class SourceFieldSymbol : SourceSymbol, FieldSymbol
{
    private object? _constantValue;
    private readonly bool _isMutable;
    private readonly bool _isStatic;
    private bool _isRequired;
    private SourcePropertySymbol? _associatedProperty;
    private SourceEventSymbol? _associatedEvent;
    private ImmutableArray<AttributeData> _lazyAttributesWithSynthesized;

    public SourceFieldSymbol(string name, TypeSymbol fieldType, bool isStatic, bool isMutable, bool isConst, object? constantValue, Symbol containingSymbol, NamedTypeSymbol? containingType, NamespaceSymbol? containingNamespace, Location[] locations, SyntaxReference[] declaringSyntaxReferences, BoundExpression? initializer = null, Accessibility declaredAccessibility = Accessibility.NotApplicable)
        : base(SymbolKind.Field, name, containingSymbol, containingType, containingNamespace, locations, declaringSyntaxReferences, declaredAccessibility)
    {
        Type = fieldType;
        _isMutable = isMutable;
        _isStatic = isStatic;
        IsConst = isConst;
        _constantValue = constantValue;
        Initializer = isConst && constantValue is decimal ? ConstantInitializer(fieldType, constantValue) : initializer;
    }

    public TypeSymbol Type { get; private set; }

    public override string MetadataName => Name;

    public RefKind RefKind => Type is RefTypeSymbol ? RefKind.Ref : RefKind.None;

    public bool IsConst { get; private set; }

    public bool IsReadOnly => !_isMutable;

    public bool IsRequired => _isRequired;

    public BoundExpression? Initializer { get; private set; }

    internal void SetInitializer(BoundExpression? initializer) => Initializer = initializer;

    internal void CompleteConstant(TypeSymbol type, object? value)
    {
        Type = type;
        _constantValue = value;
        IsConst = true;
        Initializer = ConstantInitializer(type, value);
    }

    // Decimal constants also need storage for runtime field reads.
    private static BoundExpression? ConstantInitializer(TypeSymbol type, object? value) =>
        value is decimal ? new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type) : null;


    internal bool IsAutoPropertyBackingField => _associatedProperty is not null || _associatedEvent is not null;

    public object? GetConstantValue()
    {
        return _constantValue;
    }

    public override bool IsStatic => _isStatic;

    protected override void InvalidateAttributeCaches()
    {
        base.InvalidateAttributeCaches();
        _lazyAttributesWithSynthesized = default;
    }

    public override ImmutableArray<AttributeData> GetAttributes()
    {
        var attributes = base.GetAttributes();
        if (AreAttributesDeferred)
            return attributes;

        if (_lazyAttributesWithSynthesized.IsDefault)
        {
            var builder = ImmutableArray.CreateBuilder<AttributeData>();

            if (IsAutoPropertyBackingField)
            {
                var compilerGenerated = CreateCompilerGeneratedAttribute();
                if (compilerGenerated is not null)
                    builder.Add(compilerGenerated);

                var debuggerBrowsable = CreateDebuggerBrowsableAttribute();
                if (debuggerBrowsable is not null)
                    builder.Add(debuggerBrowsable);
            }

            if (IsRequired)
            {
                var requiredMember = CreateRequiredMemberAttribute();
                if (requiredMember is not null)
                    builder.Add(requiredMember);
            }

            _lazyAttributesWithSynthesized = builder.Count == 0
                ? attributes
                : attributes.AddRange(builder.ToImmutable());
        }

        return _lazyAttributesWithSynthesized;
    }

    public Symbol? AssociatedSymbol => (Symbol?)_associatedProperty ?? _associatedEvent;

    internal void SetAssociatedProperty(SourcePropertySymbol property)
    {
        _associatedProperty = property;
        InvalidateAttributeCaches();
    }

    internal void SetAssociatedEvent(SourceEventSymbol @event)
    {
        _associatedEvent = @event;
        InvalidateAttributeCaches();
    }

    private AttributeData? CreateDebuggerBrowsableAttribute()
    {
        var compilation = GetDeclaringServices();
        if (compilation is null)
            return null;

        var syntaxReference = DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference is null)
            return null;

        var attributeType = compilation.GetTypeByMetadataName("System.Diagnostics.DebuggerBrowsableAttribute");
        var stateType = compilation.GetTypeByMetadataName("System.Diagnostics.DebuggerBrowsableState");

        if (attributeType is not NamedTypeSymbol namedAttributeType || stateType is null)
            return null;

        var constructor = namedAttributeType.Constructors.FirstOrDefault(c => !c.IsStatic && c.Parameters.Length == 1);
        if (constructor is null)
            return null;

        var stateNever = TypedConstant.CreateEnum(stateType, 0);

        return new AttributeData(
            namedAttributeType,
            constructor,
            ImmutableArray.Create(stateNever),
            ImmutableArray<KeyValuePair<string, TypedConstant>>.Empty,
            syntaxReference);
    }

    public void MarkAsRequired()
    {
        if (_isRequired) return;
        _isRequired = true;
        InvalidateAttributeCaches();
    }
}
