using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class SynthesizedMacroSymbol(
    string name,
    string canonicalName,
    ImmutableArray<string> aliases,
    MacroDefinitionDescriptor descriptor,
    NamespaceSymbol containingNamespace,
    NamedTypeSymbol? implementationType,
    TypeSymbol? expressionResultType)
    : SymbolBase(SymbolKind.Macro, name, containingNamespace, containingType: null,
        containingNamespace, [], [], Accessibility.Public), MacroSymbol
{
    public override string MetadataName => Name;

    public override bool IsStatic => true;

    public override bool CanBeReferencedByName => true;

    public MacroApplicationKind ApplicationKind => Descriptor.ApplicationKind;

    public MacroInvocationTargets InvocationTargets => Descriptor.InvocationTargets;

    public TypeSymbol? ExpressionResultType { get; } = expressionResultType;

    public MacroKind MacroKind => MacroFacts.GetKind(Descriptor.Definition);

    public MacroTarget Targets => Descriptor.AttachmentTargets;

    public string CanonicalName { get; } = canonicalName;

    public ImmutableArray<string> Aliases { get; } = aliases;

    internal MacroDefinitionDescriptor Descriptor { get; } = descriptor;

    internal NamedTypeSymbol? ImplementationType { get; } = implementationType;

    public override DocumentationComment? GetDocumentationComment()
    {
        if (Descriptor.Definition.Documentation is string documentation && !string.IsNullOrWhiteSpace(documentation))
        {
            return DocumentationComment.Create(
                Descriptor.Definition.DocumentationFormat,
                documentation);
        }

        return ImplementationType?.GetDocumentationComment();
    }

    public override void Accept(SymbolVisitor visitor) => visitor.DefaultVisit(this);

    public override TResult Accept<TResult>(SymbolVisitor<TResult> visitor) => visitor.DefaultVisit(this);
}
