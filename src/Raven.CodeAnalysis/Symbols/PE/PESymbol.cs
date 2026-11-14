using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal abstract class PESymbol : SymbolBase
{
    private DocumentationComment? _lazyDocumentationComment;
    private bool _documentationInitialized;

    protected PESymbol(Symbol? containingSymbol,
        NamedTypeSymbol? containingType, NamespaceSymbol? containingNamespace,
        Location[] locations, bool addAsMember = true) : base(containingSymbol, containingType, containingNamespace, locations, [], addAsMember: addAsMember)
    {

    }

    public override AssemblySymbol? ContainingAssembly => ContainingNamespace?.ContainingAssembly;

    public override ModuleSymbol? ContainingModule => ContainingNamespace?.ContainingModule;

    protected PEAssemblySymbol PEContainingAssembly => ContainingAssembly as PEAssemblySymbol
        ?? throw new InvalidOperationException($"Symbol '{MetadataName}' is not contained in a PE assembly.");

    protected PEModuleSymbol PEContainingModule => ContainingModule as PEModuleSymbol
        ?? throw new InvalidOperationException($"Symbol '{MetadataName}' is not contained in a PE module.");

    protected Accessibility MapAccessibility(MemberInfo memberInfo)
        => PEAccessibility.Map(memberInfo);

    public virtual void Complete()
    {
    }

    public bool IsCompleted { get; set; }

    public override DocumentationComment? GetDocumentationComment()
    {
        if (_documentationInitialized)
            return _lazyDocumentationComment;

        _lazyDocumentationComment = ExternalDocumentationProvider.GetDocumentationComment(this);
        _documentationInitialized = true;
        return _lazyDocumentationComment;
    }
}
