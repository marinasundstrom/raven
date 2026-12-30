using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class SourceDeclarationIndex
{
    private readonly Dictionary<string, ImmutableArray<BaseNamespaceDeclarationSyntax>> _namespaceDeclarations;
    private readonly HashSet<string> _namespaces = new(StringComparer.Ordinal);
    private readonly Dictionary<LookupKey, ImmutableArray<FunctionStatementSyntax>> _namespaceFunctions;
    private readonly Dictionary<LookupKey, ImmutableArray<SyntaxNode>> _namespaceTypes;
    private readonly Dictionary<string, ImmutableArray<SyntaxTree>> _namespaceExtensionDeclarationTrees;

    public SourceDeclarationIndex(
        IEnumerable<SyntaxTree> syntaxTrees,
        Func<SyntaxNode, IEnumerable<SyntaxNode>> getEffectiveMembers,
        Func<GlobalStatementSyntax, bool> isFileScopeLocalFunction)
    {
        var declarations = new Dictionary<string, ImmutableArray<BaseNamespaceDeclarationSyntax>.Builder>(StringComparer.Ordinal);
        var functions = new Dictionary<LookupKey, ImmutableArray<FunctionStatementSyntax>.Builder>();
        var types = new Dictionary<LookupKey, ImmutableArray<SyntaxNode>.Builder>();
        var extensions = new Dictionary<string, ImmutableArray<SyntaxTree>.Builder>(StringComparer.Ordinal);
        var seen = new HashSet<(string, SyntaxTree)>();

        foreach (var tree in syntaxTrees)
        {
            var root = tree.GetRoot();
            IndexContainer(root, GetCompilationUnitNamespace(root));
        }

        _namespaceDeclarations = Freeze(declarations);
        _namespaceFunctions = Freeze(functions);
        _namespaceTypes = Freeze(types);
        _namespaceExtensionDeclarationTrees = Freeze(extensions);

        void IndexContainer(SyntaxNode container, string ns)
        {
            if (container is BaseNamespaceDeclarationSyntax declaration)
                Add(declarations, ns, declaration);

            var name = ns;
            while (name.Length > 0 && _namespaces.Add(name))
            {
                var separator = name.LastIndexOf('.');
                if (separator < 0)
                    break;
                name = name[..separator];
            }

            foreach (var member in getEffectiveMembers(container))
            {
                switch (member)
                {
                    case BaseNamespaceDeclarationSyntax nested:
                        IndexContainer(nested, GetNamespaceDeclarationMetadataName(ns, nested));
                        break;
                    case BaseTypeDeclarationSyntax type:
                        AddType(ns, type.Identifier.ValueText, type);
                        break;
                    case DelegateDeclarationSyntax callback:
                        AddType(ns, callback.Identifier.ValueText, callback);
                        break;
                    case ExtensionDeclarationSyntax extension:
                        AddType(ns, extension.Identifier.ValueText, extension);
                        break;
                    case GlobalStatementSyntax global when Compilation.IsTopLevelFunctionMember(global)
                        && !isFileScopeLocalFunction(global) && global.Statement is FunctionStatementSyntax function:
                        var identifier = function.Identifier.ValueText;
                        if (!string.IsNullOrEmpty(identifier))
                            Add(functions, new LookupKey(ns, identifier), function);
                        break;
                }
            }
        }

        void AddType(string ns, string name, SyntaxNode declaration)
        {
            // Anonymous extensions still contribute candidates for member lookup.
            if (MayDeclareExtensionMembers(declaration) && declaration.SyntaxTree is { } tree && seen.Add((ns, tree)))
                Add(extensions, ns, tree);

            if (!string.IsNullOrEmpty(name))
                Add(types, new LookupKey(ns, name), declaration);
        }
    }

    private static void Add<TKey, T>(Dictionary<TKey, ImmutableArray<T>.Builder> map, TKey key, T value) where TKey : notnull
    {
        if (!map.TryGetValue(key, out var builder))
        {
            builder = ImmutableArray.CreateBuilder<T>(1);
            map.Add(key, builder);
        }

        builder.Add(value);
    }

    private static Dictionary<TKey, ImmutableArray<T>> Freeze<TKey, T>(
        Dictionary<TKey, ImmutableArray<T>.Builder> map) where TKey : notnull
        => map.ToDictionary(static pair => pair.Key, static pair => pair.Value.DrainToImmutable(), map.Comparer);

    public ImmutableArray<BaseNamespaceDeclarationSyntax> GetNamespaceDeclarations(string metadataName)
        => _namespaceDeclarations.TryGetValue(metadataName, out var declarations) ? declarations : [];

    public bool ContainsNamespace(string metadataName) => _namespaces.Contains(metadataName);

    public ImmutableArray<FunctionStatementSyntax> GetNamespaceFunctions(string? namespaceMetadataName, string? name)
    {
        if (string.IsNullOrEmpty(name))
            return ImmutableArray<FunctionStatementSyntax>.Empty;

        var key = new LookupKey(namespaceMetadataName ?? string.Empty, name);
        return _namespaceFunctions.TryGetValue(key, out var functions)
            ? functions
            : ImmutableArray<FunctionStatementSyntax>.Empty;
    }

    public ImmutableArray<SyntaxNode> GetNamespaceTypes(string? namespaceMetadataName, string? name)
    {
        if (string.IsNullOrEmpty(name))
            return ImmutableArray<SyntaxNode>.Empty;

        var key = new LookupKey(namespaceMetadataName ?? string.Empty, name);
        return _namespaceTypes.TryGetValue(key, out var types)
            ? types
            : ImmutableArray<SyntaxNode>.Empty;
    }

    public ImmutableArray<SyntaxTree> GetNamespaceExtensionDeclarationTrees(string namespaceMetadataName)
        => _namespaceExtensionDeclarationTrees.TryGetValue(namespaceMetadataName, out var trees) ? trees : [];

    private static bool MayDeclareExtensionMembers(SyntaxNode declaration) => declaration switch
    {
        ExtensionDeclarationSyntax => true,
        TypeDeclarationSyntax type => type.AttributeLists.Count > 0 || type.Members.Any(MayDeclareExtensionMembers),
        MethodDeclarationSyntax method => method.AttributeLists.Count > 0,
        _ => false,
    };

    private static string GetCompilationUnitNamespace(CompilationUnitSyntax compilationUnit)
        => compilationUnit.Members.OfType<FileScopedNamespaceDeclarationSyntax>().FirstOrDefault()?.Name.ToValueString()
           ?? string.Empty;

    internal static string GetNamespaceDeclarationMetadataName(
        string parentNamespaceMetadataName,
        BaseNamespaceDeclarationSyntax namespaceDeclaration)
    {
        var declaredName = namespaceDeclaration.Name.ToValueString();
        if (namespaceDeclaration is FileScopedNamespaceDeclarationSyntax ||
            string.IsNullOrWhiteSpace(parentNamespaceMetadataName))
        {
            return declaredName;
        }

        return parentNamespaceMetadataName + "." + declaredName;
    }

    private readonly record struct LookupKey(string NamespaceMetadataName, string Name);
}
