using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;
namespace Raven.CodeAnalysis.Symbols;

internal sealed class NativeSelfPropertySymbol : PropertySymbol
{
    private readonly PropertySymbol _original;
    private readonly RuntimeSelfTypeServices _services;
    private readonly TypeSymbol _implementingType;
    private TypeSymbol? _type = null;
    private MethodSymbol? _getMethod = null;
    private MethodSymbol? _setMethod = null;

    public NativeSelfPropertySymbol(RuntimeSelfTypeServices services, TypeSymbol implementingType, PropertySymbol original)
    {
        _original = original;
        _services = services;
        _implementingType = implementingType;
    }

    public string Name => _original.Name;
    public TypeSymbol Type
    {
        get
        {
            var type = _type ?? RuntimeSelfTypes.Substitute(_services, _original.Type, _implementingType);
            _type = type;
            return type;
        }
    }
    public Symbol? ContainingSymbol => _original.ContainingType;
    public PropertySymbol? OriginalDefinition => _original.OriginalDefinition ?? _original;
    public MethodSymbol? GetMethod => _original.GetMethod is { } accessor
        ? _getMethod ??= new NativeSelfMethodSymbol(_services, _implementingType, accessor)
        : null;
    public MethodSymbol? SetMethod => _original.SetMethod is { } accessor
        ? _setMethod ??= new NativeSelfMethodSymbol(_services, _implementingType, accessor)
        : null;
    public bool IsIndexer => _original.IsIndexer;
    public bool IsRequired => _original.IsRequired;
    public SymbolKind Kind => _original.Kind;
    public string MetadataName => _original.MetadataName;
    public AssemblySymbol? ContainingAssembly => _original.ContainingAssembly;
    public ModuleSymbol? ContainingModule => _original.ContainingModule;
    public NamedTypeSymbol? ContainingType => _original.ContainingType;
    public NamespaceSymbol? ContainingNamespace => _original.ContainingNamespace;
    public ImmutableArray<Location> Locations => _original.Locations;
    public Accessibility DeclaredAccessibility => _original.DeclaredAccessibility;
    public ImmutableArray<SyntaxReference> DeclaringSyntaxReferences => _original.DeclaringSyntaxReferences;
    public bool IsImplicitlyDeclared => _original.IsImplicitlyDeclared;
    public bool IsStatic => _original.IsStatic;
    public Symbol UnderlyingSymbol => this;
    public bool IsAlias => false;
    public ImmutableArray<AttributeData> GetAttributes() => _original.GetAttributes();
    public DocumentationComment? GetDocumentationComment() => _original.GetDocumentationComment();

    public ImmutableArray<PropertySymbol> ExplicitInterfaceImplementations => _original.ExplicitInterfaceImplementations;
    public void Accept(SymbolVisitor visitor) => visitor.VisitProperty(this);
    public TResult Accept<TResult>(SymbolVisitor<TResult> visitor) => visitor.VisitProperty(this);
    public bool Equals(Symbol? other, SymbolEqualityComparer comparer) => comparer.Equals(this, other);
    public bool Equals(Symbol? other) => SymbolEqualityComparer.Default.Equals(this, other);
}
