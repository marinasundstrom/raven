using System.Security.Cryptography;
using System.Text;
using System.Text.Json;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Documentation;

/// <summary>Compiler-recorded declaration locations for a particular assembly image.</summary>
public sealed class DocumentationDeclarationMap
{
    private const string FileName = "declarations.json";

    /// <summary>A one-based source line and the identity of its document.</summary>
    public sealed record SourceLine(string FileName, string ContentHash, int Line);

    private sealed record FileModel(int Version, string? AssemblyHash, Dictionary<string, SourceLine[]>? Symbols);

    private sealed record OutputModel(int Version, string AssemblyHash, SortedDictionary<string, HashSet<SourceLine>> Symbols);

    private readonly Dictionary<string, SourceLine[]> _symbols;

    private DocumentationDeclarationMap(Dictionary<string, SourceLine[]> symbols) => _symbols = symbols;

    /// <summary>Looks up the declaration of a symbol from the matched assembly.</summary>
    public IReadOnlyList<SourceLine> GetLocations(Symbol symbol) =>
        DocumentationCommentIdBuilder.TryGetMemberId(symbol, out var id) && _symbols.TryGetValue(id, out var lines) ? lines : [];

    /// <summary>Computes the document hash over its decoded text encoded as UTF-8.</summary>
    public static string HashText(string text) => Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(text)));

    /// <summary>Reads the adjacent declaration map if its version and assembly image match.</summary>
    public static DocumentationDeclarationMap? Read(string assemblyPath)
    {
        var path = Path.Combine(Path.ChangeExtension(assemblyPath, ".docs"), FileName);
        if (!File.Exists(path))
            return null;

        try
        {
            var model = JsonSerializer.Deserialize<FileModel>(File.ReadAllText(path));
            if (model is not { Version: 1, Symbols: { } symbols, AssemblyHash: { } hash })
                return null;

            // JSON can contain nulls even for non-nullable collection elements.
            foreach (var lines in symbols.Values)
            {
                if (lines is null)
                    return null;
                foreach (var line in lines)
                    if (line is null || string.IsNullOrEmpty(line.FileName) || string.IsNullOrEmpty(line.ContentHash) || line.Line <= 0)
                        return null;
            }

            using var image = File.OpenRead(assemblyPath);
            return Convert.ToHexString(SHA256.HashData(image)) == hash ? new(symbols) : null;
        }
        catch (JsonException)
        {
            return null;
        }
        catch (IOException)
        {
            return null;
        }
    }

    internal static void Write(Compilation compilation, string directory, ReadOnlySpan<byte> image)
    {
        var entries = new SortedDictionary<string, HashSet<SourceLine>>(StringComparer.Ordinal);
        foreach (var tree in compilation.SyntaxTrees)
        {
            if (string.IsNullOrEmpty(tree.FilePath))
                continue;
            var fileName = Path.GetFileName(tree.FilePath);
            var model = compilation.GetSemanticModel(tree);
            string? hash = null;
            foreach (var node in tree.GetRoot().DescendantNodes())
            {
                var token = node switch
                {
                    EnumDeclarationSyntax e => e.Identifier,
                    UnionDeclarationSyntax u => u.Identifier,
                    DelegateDeclarationSyntax d => d.Identifier,
                    MethodDeclarationSyntax m => m.Identifier,
                    FunctionStatementSyntax { Parent: GlobalStatementSyntax global } f
                        when Compilation.IsTopLevelFunctionMember(global) && !compilation.IsFileScopeLocalFunction(global) => f.Identifier,
                    ConstructorDeclarationSyntax c => c.InitKeyword,
                    ParameterlessConstructorDeclarationSyntax c => c.InitKeyword,
                    PropertyDeclarationSyntax p => p.Identifier,
                    IndexerDeclarationSyntax i => i.Identifier,
                    EventDeclarationSyntax e => e.Identifier,
                    VariableDeclaratorSyntax v when v.Parent?.Parent is FieldDeclarationSyntax => v.Identifier,
                    BaseTypeDeclarationSyntax type => type.Identifier,
                    _ => default
                };
                if (token.IsMissing || model.GetDeclaredSymbol(node) is not { IsImplicitlyDeclared: false } symbol ||
                    !DocumentationCommentIdBuilder.TryGetMemberId(symbol, out var id))
                    continue;
                hash ??= HashText(tree.GetText().ToString());
                var line = tree.GetLocation(token.Span).GetLineSpan().StartLinePosition.Line + 1;
                if (!entries.TryGetValue(id, out var locations))
                    entries.Add(id, locations = []);
                locations.Add(new(fileName, hash, line));
            }
        }
        var output = new OutputModel(1, Convert.ToHexString(SHA256.HashData(image)), entries);
        File.WriteAllText(Path.Combine(directory, FileName), JsonSerializer.Serialize(output));
    }
}
