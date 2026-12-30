using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private GlobalImportScope? _globalImportScope;

    internal ImmutableArray<ImportDirectiveSyntax> GlobalImportDirectives => GetGlobalImportScope().Directives;

    internal ImmutableHashSet<string> GlobalImportKeys => GetGlobalImportScope().Keys;

    private GlobalImportScope GetGlobalImportScope()
    {
        if (Volatile.Read(ref _globalImportScope) is { } existing)
            return existing;

        // Syntax-only facts belong to this immutable compilation snapshot. Do not
        // use the declaration index here: building it can itself require binders.
        ImmutableArray<ImportDirectiveSyntax>.Builder? directives = null;
        ImmutableHashSet<string>.Builder? keys = null;
        foreach (var tree in _syntaxTrees)
        {
            foreach (var member in tree.GetRoot().Members)
            {
                if (member is not GlobalImportBlockSyntax block)
                    continue;

                directives ??= ImmutableArray.CreateBuilder<ImportDirectiveSyntax>();
                keys ??= ImmutableHashSet.CreateBuilder<string>(StringComparer.Ordinal);
                foreach (var import in block.Imports)
                {
                    directives.Add(import);
                    keys.Add(import.Name.ToValueString());
                }
            }
        }

        var scope = directives is null || keys is null
            ? GlobalImportScope.Empty
            : new GlobalImportScope(directives.ToImmutable(), keys.ToImmutable());
        return Interlocked.CompareExchange(ref _globalImportScope, scope, null) ?? scope;
    }

    private sealed class GlobalImportScope(
        ImmutableArray<ImportDirectiveSyntax> directives, ImmutableHashSet<string> keys)
    {
        public static readonly GlobalImportScope Empty = new([], ImmutableHashSet<string>.Empty.WithComparer(StringComparer.Ordinal));

        public ImmutableArray<ImportDirectiveSyntax> Directives { get; } = directives;

        public ImmutableHashSet<string> Keys { get; } = keys;
    }
}
