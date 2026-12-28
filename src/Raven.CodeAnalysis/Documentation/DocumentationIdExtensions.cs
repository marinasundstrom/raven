namespace Raven.CodeAnalysis.Documentation;

/// <summary>Looks up documentation identities shared by source and imported symbols.</summary>
public static class DocumentationIdExtensions
{
    /// <summary>Gets the XML documentation ID of a documentable declaration, including its overload signature.</summary>
    public static bool TryGetDocumentationId(this ISymbol symbol, out string id)
        => DocumentationCommentIdBuilder.TryGetMemberId(symbol, out id);
}
