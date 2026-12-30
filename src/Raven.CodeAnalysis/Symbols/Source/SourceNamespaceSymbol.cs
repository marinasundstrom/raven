using System.Collections.Immutable;
using System.Reflection;

namespace Raven.CodeAnalysis.Symbols;

internal sealed partial class SourceNamespaceSymbol : SourceSymbol, NamespaceSymbol, SymbolMemberContainer
{
    private readonly List<Symbol> _members = new();
    private readonly object _membersGate = new();
    private readonly SourceModuleSymbol? _containingModule;
    private string? _metadataName;

    public SourceNamespaceSymbol(SourceModuleSymbol containingModule, string name, Symbol containingSymbol,
        NamedTypeSymbol? containingType, NamespaceSymbol? containingNamespace,
        Location[] locations, SyntaxReference[] declaringSyntaxReferences)
        : base(SymbolKind.Namespace, name, containingSymbol, containingType, containingNamespace, locations, declaringSyntaxReferences)
    {
        _containingModule = containingModule;
    }

    public SourceNamespaceSymbol(string name, Symbol containingSymbol,
        NamespaceSymbol? containingNamespace,
        Location[] locations, SyntaxReference[] declaringSyntaxReferences)
    : base(SymbolKind.Namespace, name, containingSymbol, null, containingNamespace, locations, declaringSyntaxReferences)
    {
    }

    public override AssemblySymbol ContainingAssembly => ContainingModule!.ContainingAssembly!;

    public override ModuleSymbol ContainingModule => _containingModule ?? ContainingSymbol!.ContainingModule!;

    public bool IsModule => ContainingAssembly is SourceAssemblySymbol { Services.NamespacesRepresentModules: true } || DeclaringSyntaxReferences.Any(reference => reference.GetSyntax() switch
    {
        Syntax.NamespaceDeclarationSyntax declaration => declaration.NamespaceKeyword.Kind == Syntax.SyntaxKind.ModuleKeyword,
        Syntax.FileScopedNamespaceDeclarationSyntax declaration => declaration.NamespaceKeyword.Kind == Syntax.SyntaxKind.ModuleKeyword,
        _ => false
    });
    public bool IsNamespace => true;
    public bool IsType => false;
    public bool IsGlobalNamespace => ContainingNamespace is null;

    public override string MetadataName => IsGlobalNamespace ? "" : ToMetadataName();

    private void EnsureSourceDeclarationsDeclared()
    {
        if (ContainingAssembly is not SourceAssemblySymbol sourceAssembly)
            return;

        sourceAssembly.Services.EnsureSourceDeclarations(respectNamespaceLookupSuppression: true);
    }

    void SymbolMemberContainer.AddMember(Symbol member) => AddMember(member);

    internal void AddMember(Symbol member)
    {
        lock (_membersGate)
            _members.Add(member);
    }

    public ImmutableArray<Symbol> GetMembers()
    {
        lock (_membersGate)
            return _members.ToImmutableArray();
    }

    public ImmutableArray<Symbol> GetMembers(string name)
    {
        lock (_membersGate)
        {
            Symbol? first = null;
            ImmutableArray<Symbol>.Builder? multiple = null;
            foreach (var member in _members)
            {
                if (member.Name != name)
                    continue;

                if (first is null)
                    first = member;
                else
                {
                    if (multiple is null)
                    {
                        multiple = ImmutableArray.CreateBuilder<Symbol>(2);
                        multiple.Add(first);
                    }
                    multiple.Add(member);
                }
            }

            if (multiple is not null)
                return multiple.DrainToImmutable();

            return first is null ? [] : [first];
        }
    }

    public NamespaceSymbol? LookupNamespace(string name)
    {
        lock (_membersGate)
            return _members.OfType<NamespaceSymbol>().FirstOrDefault(ns => ns.Name == name);
    }

    public TypeSymbol? LookupType(string name)
    {
        EnsureSourceDeclarationsDeclared();
        return LookupTypeDeclared(name);
    }

    internal TypeSymbol? LookupTypeDeclared(string name)
    {
        NamedTypeSymbol? first = null;
        List<TypeSymbol>? multiple = null;
        lock (_membersGate)
        {
            foreach (var member in _members)
            {
                if (member is not NamedTypeSymbol candidate || candidate.Name != name)
                    continue;

                if (first is { } previous)
                {
                    var candidates = multiple ??= [previous];
                    candidates.Add(candidate);
                }
                else
                {
                    first = candidate;
                }
            }
        }

        return multiple is null ? first : TypeLookupUtilities.SelectBestTypeByName(multiple);
    }

    public override string ToString() => IsGlobalNamespace ? "<global>" : ToMetadataName();

    // The base constructor registers this symbol with its parent. Keep identity
    // available during registration as well as after construction.
    public string ToMetadataName() => _metadataName ??= ComputeMetadataName();

    private string ComputeMetadataName()
    {
        var parts = new Stack<string>();
        NamespaceSymbol current = this;

        while (!current.IsGlobalNamespace)
        {
            parts.Push(current.Name);
            current = current.ContainingNamespace!;
        }

        return string.Join(".", parts);
    }

    public bool IsMemberDefined(string name, out Symbol? symbol)
    {
        lock (_membersGate)
            symbol = _members.FirstOrDefault(m => m.Name == name);
        return symbol is not null;
    }
}
