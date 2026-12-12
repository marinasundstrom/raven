using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation : SourceDeclarationServices, SourceDeclarationLookup<SemanticModel>
{
    System.Collections.Immutable.ImmutableArray<Symbol> SourceDeclarationServices.GetFunctionContractMembers(TypeSymbol owner)
        => GetFunctionContractMembers(owner);

    bool SourceDeclarationServices.UsesDeferredSourceAttributes
        => UsesDeferredSourceAttributes;

    bool SourceDeclarationServices.SourceDeclarationsComplete => SourceDeclarationsComplete;

    SourceAttributeDeclarationContext SourceDeclarationServices.GetAttributeDeclarationContext(Symbol owner)
        => GetSourceAttributeContext(owner);

    bool SourceDeclarationServices.TryGetCurrentDeclaringSyntax(SyntaxReference reference, [NotNullWhen(true)] out SyntaxNode? syntax)
        => TryGetCurrentSourceDeclaration(reference, out syntax, out _);

    SourceAttributeBinding? SourceDeclarationServices.BindAttribute(Symbol owner, AttributeSyntax syntax)
    {
        var model = GetSemanticModel(syntax.SyntaxTree!);
        var binder = model.GetBinder((SyntaxNode?)syntax.Parent ?? syntax);
        var attributeBinder = binder as AttributeBinder ?? new AttributeBinder(owner, binder);
        var data = AttributeDataFactory.Create(attributeBinder.BindAttribute(syntax), syntax);
        return data is null ? null : new SourceAttributeBinding(data, syntax, attributeBinder.Diagnostics);
    }

    void SourceDeclarationServices.PublishAttributeDiagnostics(SourceAttributeBinding attribute)
        => GetSemanticModel(attribute.Syntax.SyntaxTree!).AddDeclarationDiagnostics(attribute.Diagnostics.AsEnumerable());

    SemanticModel? SourceDeclarationLookup<SemanticModel>.GetDeclarationModel(SyntaxTree tree)
        => TryGetSemanticModel(tree, out var model) ? model : null;

    internal bool TryGetCurrentSourceDeclaration(
        SyntaxReference syntaxReference,
        [NotNullWhen(true)] out SyntaxNode? syntax,
        [NotNullWhen(true)] out SemanticModel? semanticModel)
        => TryResolveSourceDeclaration(this, syntaxReference, out syntax, out semanticModel);
}
