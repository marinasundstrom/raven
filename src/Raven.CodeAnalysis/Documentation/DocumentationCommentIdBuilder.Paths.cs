using System.Text;

namespace Raven.CodeAnalysis.Documentation;

internal static partial class DocumentationCommentIdBuilder
{
    internal static string GetMarkdownPathHash(string memberId)
        => Convert.ToHexString(System.Security.Cryptography.SHA256.HashData(Encoding.UTF8.GetBytes(memberId[2..]))).ToLowerInvariant();
}
