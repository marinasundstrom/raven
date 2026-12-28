using System.Buffers.Binary;
using System.IO.Compression;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;
using System.Reflection.PortableExecutable;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using CSAnalysis = Microsoft.CodeAnalysis;
using Raven.CodeAnalysis;

internal static class PortableDeclarationLinks
{
    private static readonly Guid SourceLink = new("cc110556-a091-4d38-9fec-25ab9a351a6a");
    private static readonly Guid EmbeddedSource = new("0e8a571b-6926-466e-b4ad-8ab04611f5fe");
    private static readonly Guid CompilationOptions = new("b5feec05-8cd0-4a83-96da-466284bb4bd8");
    private static readonly Guid Sha256 = new("8829d00f-11b8-4213-878b-770e8597ac16");
    private static readonly Guid Sha1 = new("ff1816ec-aa5e-4d10-87f7-6f4963833460");
    private const int MaxDocumentBytes = 16 * 1024 * 1024;

    private static readonly HttpClient Client = new(new HttpClientHandler { AllowAutoRedirect = false, UseCookies = false })
    {
        Timeout = TimeSpan.FromSeconds(10),
        MaxResponseContentBufferSize = MaxDocumentBytes
    };

    internal static Dictionary<string, List<(string File, string? Url)>>? Read(
        Compilation compilation, string name, string path, Dictionary<string, HashSet<string>> localFiles, DocumentationSourceRepository? repository)
    {
        try
        {
            using var image = File.OpenRead(path);
            using var pe = new PEReader(image);
            if (!pe.TryOpenAssociatedPortablePdb(path, File.OpenRead, out var provider, out _)) return null;
            using (provider)
                return Index(compilation, name, path, provider!.GetMetadataReader(), localFiles, repository);
        }
        catch (Exception ex) when (ex is IOException or BadImageFormatException or JsonException or InvalidDataException)
        {
            // Optional documentation input. The existing declaration-file fallback still applies.
            return null;
        }
    }

    private static byte[]? Data(MetadataReader pdb, EntityHandle owner, Guid kind)
    {
        foreach (var handle in pdb.GetCustomDebugInformation(owner))
        {
            var record = pdb.GetCustomDebugInformation(handle);
            if (pdb.GetGuid(record.Kind) == kind) return pdb.GetBlobBytes(record.Value);
        }
        return null;
    }

    private static Dictionary<string, List<(string File, string? Url)>>? Index(
        Compilation compilation, string name, string assemblyPath, MetadataReader pdb, Dictionary<string, HashSet<string>> localFiles, DocumentationSourceRepository? repository)
    {
        var module = MetadataTokens.EntityHandle(TableIndex.Module, 1);
        if (Data(pdb, module, SourceLink) is not { } json) return null;
        using var mappings = JsonDocument.Parse(json);
        if (mappings.RootElement.ValueKind != JsonValueKind.Object ||
            !mappings.RootElement.TryGetProperty("documents", out var documents) || documents.ValueKind != JsonValueKind.Object) return null;
        var options = Encoding.UTF8.GetString(Data(pdb, module, CompilationOptions) ?? []).Split('\0');
        var defines = Enumerable.Range(0, options.Length / 2).Where(i => options[2 * i] == "define")
            .SelectMany(i => options[2 * i + 1].Split(',', StringSplitOptions.RemoveEmptyEntries));
        var parse = CSharpParseOptions.Default.WithPreprocessorSymbols(defines);
        var trees = new Dictionary<CSAnalysis.SyntaxTree, (string File, string? Url)>();
        foreach (var handle in pdb.Documents)
        {
            var document = pdb.GetDocument(handle);
            var original = pdb.GetString(document.Name);
            var file = original.Replace('\\', '/').Split('/')[^1];
            if (!file.EndsWith(".cs", StringComparison.OrdinalIgnoreCase) || document.Hash.IsNil) continue;
            var url = BrowserUrl(documents, original);
            var bytes = ReadSource(pdb, handle, document, localFiles.GetValueOrDefault(file), url, repository);
            if (bytes is null) continue;
            using var input = new MemoryStream(bytes);
            var text = CSAnalysis.Text.SourceText.From(input);
            trees[CSharpSyntaxTree.ParseText(text, parse, original)] = (file, url);
        }
        if (trees.Count == 0) return null;
        var references = compilation.References.OfType<Raven.CodeAnalysis.PortableExecutableReference>()
            .Select(r => r.FilePath).Where(p => p is not null && p != assemblyPath && File.Exists(p))
            .Distinct().Select(p => CSAnalysis.MetadataReference.CreateFromFile(p!));
        var source = CSharpCompilation.Create(name, trees.Keys, references,
            new CSharpCompilationOptions(CSAnalysis.OutputKind.DynamicallyLinkedLibrary));
        var links = new Dictionary<string, List<(string, string?)>>(StringComparer.Ordinal);
        foreach (var (tree, origin) in trees)
        {
            if (origin.Url is null) continue;
            var model = source.GetSemanticModel(tree);
            foreach (var node in tree.GetRoot().DescendantNodes(n => n is not BlockSyntax and not ArrowExpressionClauseSyntax))
            {
                if (node is not MemberDeclarationSyntax && node is not VariableDeclaratorSyntax { Parent.Parent: BaseFieldDeclarationSyntax }) continue;
                if (CSAnalysis.ModelExtensions.GetDeclaredSymbol(model, node) is not { } symbol ||
                    symbol.GetDocumentationCommentId() is not { } id) continue;
                foreach (var location in symbol.Locations.Where(l => l.SourceTree == tree && node.Span.Contains(l.SourceSpan)))
                {
                    var line = location.GetLineSpan().StartLinePosition.Line + 1;
                    if (!links.TryGetValue(id, out var entries)) links[id] = entries = [];
                    var entry = (origin.File, origin.Url + "#L" + line);
                    if (!entries.Contains(entry)) entries.Add(entry);
                }
            }
        }
        return links;
    }

    private static byte[]? ReadSource(MetadataReader pdb, DocumentHandle handle, System.Reflection.Metadata.Document document,
        HashSet<string>? files, string? url, DocumentationSourceRepository? repository)
    {
        var algorithm = pdb.GetGuid(document.HashAlgorithm);
        if (algorithm != Sha1 && algorithm != Sha256) return null;
        var expected = pdb.GetBlobBytes(document.Hash);
        bool Matches(byte[] bytes) => expected.AsSpan().SequenceEqual(algorithm == Sha256 ? SHA256.HashData(bytes) : SHA1.HashData(bytes));
        if (files is not null)
        {
            foreach (var file in files)
            {
                if (new FileInfo(file).Length > MaxDocumentBytes) continue;
                var bytes = File.ReadAllBytes(file);
                if (Matches(bytes)) return bytes;
            }
        }
        if (Data(pdb, handle, EmbeddedSource) is { Length: >= 4 } blob)
        {
            var embedded = Unpack(blob);
            if (embedded is not null && Matches(embedded)) return embedded;
        }
        if (repository?.DownloadSourceLinkDocuments != true || url is null) return null;
        var prefix = repository.Url.TrimEnd('/') + "/blob/";
        if (!url.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) return null;
        var raw = "https://raw.githubusercontent.com/" + new Uri(repository.Url).AbsolutePath.Trim('/') + "/" + url[prefix.Length..];
        try
        {
            var bytes = Client.GetByteArrayAsync(raw).GetAwaiter().GetResult();
            return Matches(bytes) ? bytes : null;
        }
        catch (Exception ex) when (ex is HttpRequestException or OperationCanceledException)
        {
            return null;
        }
    }

    private static byte[]? Unpack(byte[] blob)
    {
        var size = BinaryPrimitives.ReadInt32LittleEndian(blob);
        if (size < 0 || size > MaxDocumentBytes || blob.Length - 4 > MaxDocumentBytes) return null;
        byte[] content;
        if (size == 0) content = blob[4..];
        else
        {
            content = new byte[size];
            using var stream = new DeflateStream(new MemoryStream(blob, 4, blob.Length - 4), CompressionMode.Decompress);
            stream.ReadExactly(content);
            if (stream.ReadByte() != -1) return null;
        }
        return content;
    }

    private static string? BrowserUrl(JsonElement mappings, string document)
    {
        var path = document.Replace('\\', '/');
        foreach (var rule in mappings.EnumerateObject().OrderByDescending(r => r.Name.TrimEnd('*').Length))
        {
            if (rule.Value.ValueKind != JsonValueKind.String) continue;
            var key = rule.Name.Replace('\\', '/');
            var url = rule.Value.GetString()!;
            if (key.EndsWith('*') && key.IndexOf('*') == key.Length - 1 && path.StartsWith(key[..^1], StringComparison.Ordinal))
            {
                if (url.Count(c => c == '*') != 1) continue;
                url = url.Replace("*", string.Join("/", path[(key.Length - 1)..].Split('/').Select(Uri.EscapeDataString)));
            }
            else if (key != path || url.Contains('*')) continue;
            if (!Uri.TryCreate(url, UriKind.Absolute, out var uri) || uri.Scheme != "https" ||
                uri.Host != "raw.githubusercontent.com" || !uri.IsDefaultPort || uri.UserInfo.Length != 0 ||
                uri.Query.Length != 0 || uri.Fragment.Length != 0) return null;
            var parts = uri.AbsolutePath.TrimStart('/').Split('/', 4);
            if (parts.Length != 4 || parts[2].Length != 40 || !parts[2].All(Uri.IsHexDigit)) return null;
            return $"https://github.com/{parts[0]}/{parts[1]}/blob/{parts[2]}/{parts[3]}";
        }
        return null;
    }
}
