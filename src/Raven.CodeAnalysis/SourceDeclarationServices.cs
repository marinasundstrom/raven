using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface SourceDeclarationServices : AttributeValidationServices
{
    ImmutableArray<Symbol> GetFunctionContractMembers(TypeSymbol owner);
    SyntaxTree[] SyntaxTrees { get; }
    bool UsesDeferredSourceAttributes { get; }
    bool SourceDeclarationsComplete { get; }
    SourceAttributeDeclarationContext GetAttributeDeclarationContext(Symbol owner);
    bool TryGetCurrentDeclaringSyntax(SyntaxReference reference, [NotNullWhen(true)] out SyntaxNode? syntax);
    SourceAttributeBinding? BindAttribute(Symbol owner, AttributeSyntax syntax);
    void PublishAttributeDiagnostics(SourceAttributeBinding attribute);
}

internal interface SourceDeclarationServiceProvider
{
    SourceDeclarationServices DeclarationServices { get; }
}

internal readonly record struct SourceAttributeBinding(
    AttributeData Data,
    AttributeSyntax Syntax,
    DiagnosticBag Diagnostics);
