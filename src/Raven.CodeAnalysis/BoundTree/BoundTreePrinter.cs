using System;
using System.Collections;
using System.Collections.Generic;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public static class BoundTreePrinter
{
    public static bool Colorize { get; set; } = true;

    public static void PrintBoundTree(
        this SemanticModel model,
        bool includeChildPropertyNames = false,
        bool groupChildCollections = false,
        bool displayCollectionIndices = false,
        bool onlyBlockRoots = true,
        bool includeErrorNodes = false,
        bool includeBinderInfo = true,
        bool includeBinderChainOnRoots = true,
        bool showBinderOnlyOnChange = true,
        bool colorize = true,
        BoundTreeView view = BoundTreeView.Original)
    {
        ArgumentNullException.ThrowIfNull(model);
        Colorize = colorize;

        void Print(BoundTreeView selected, string? heading)
        {
            var renderer = new BoundTreeRenderer(includeChildPropertyNames, groupChildCollections,
                displayCollectionIndices, includeBinderInfo, showBinderOnlyOnChange, colorize);
            renderer.Print(model, selected, heading, onlyBlockRoots, includeErrorNodes, includeBinderChainOnRoots);
        }

        if (view == BoundTreeView.Both)
        {
            Print(BoundTreeView.Original, "=== Original Bound Tree ===");
            Console.WriteLine();
            Print(BoundTreeView.Lowered, "=== Lowered Bound Tree ===");
        }
        else
            Print(view, null);
    }
}

internal sealed class BoundTreeRenderer(bool names, bool groups, bool indices, bool binders, bool changesOnly, bool colorize)
{
    private static readonly SymbolDisplayFormat BoundTreeDisplayFormat = SymbolDisplayFormat.MinimallyQualifiedFormat
        .WithGenericsOptions(SymbolDisplayGenericsOptions.IncludeTypeParameters)
        .WithLocalOptions(SymbolDisplayLocalOptions.IncludeBinding | SymbolDisplayLocalOptions.IncludeType | SymbolDisplayLocalOptions.IncludeConstantValue)
        .WithParameterOptions(SymbolDisplayParameterOptions.IncludeType | SymbolDisplayParameterOptions.IncludeModifiers | SymbolDisplayParameterOptions.IncludeName)
        .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameAndContainingTypes)
        .WithMemberOptions(SymbolDisplayMemberOptions.IncludeContainingType | SymbolDisplayMemberOptions.IncludeType | SymbolDisplayMemberOptions.IncludeParameters | SymbolDisplayMemberOptions.IncludeModifiers);

    private readonly HashSet<BoundNode> _visited = new(ReferenceEqualityComparer.Instance);
    private readonly HashSet<SyntaxNode> _printed = new(ReferenceEqualityComparer.Instance);
    private readonly Dictionary<Binder, int> _ids = new(ReferenceEqualityComparer.Instance);

    private string Color(string text, AnsiColor color)
        => colorize ? $"\u001b[{(int)color}m{text}\u001b[{(int)AnsiColor.Reset}m" : text;

    private int GetBinderId(Binder binder)
    {
        if (_ids.TryGetValue(binder, out var existing))
            return existing;

        // Number parents first so IDs increase down the chain.
        if (binder.ParentBinder is { } parent)
            GetBinderId(parent);
        var id = _ids.Count;
        _ids.Add(binder, id);
        return id;
    }

    internal void Print(SemanticModel model, BoundTreeView view, string? heading, bool onlyBlocks, bool errors, bool chains)
    {
        if (heading is not null)
            Console.WriteLine(Color(heading, AnsiColor.BrightCyan));

        var cache = model.CollectBoundTreeNodes(view);
        var map = BoundTreeProjection.BuildNodeToSyntaxMap(cache);
        var roots = BoundTreeProjection.GetSyntacticRootNodes(cache);
        if (roots.Count > 0)
            BoundTreeRoots.PopulateMissingSyntaxMappings(model, roots, map);

        var printedAny = false;
        foreach (var root in roots)
        {
            if ((!errors && BoundTreeRoots.IsErrorRoot(root)) || (onlyBlocks && !BoundTreeRoots.IsBlockRoot(root)))
                continue;

            map.TryGetValue(root, out var info);
            if (info.Syntax is not null && _printed.Contains(info.Syntax))
                continue;

            if (printedAny)
                Console.WriteLine();
            printedAny = true;
            var first = _visited.Add(root);
            var description = Describe(root, info.Syntax, binders ? info.Binder : null);
            Console.WriteLine(first ? description : description + " [cycle]");
            if (binders && chains && info.Binder is { } binder)
                Console.WriteLine($"  {Color("BinderChain", AnsiColor.BrightGreen)}: {Color(FormatBinderChain(binder), AnsiColor.BrightBlack)}");
            if (first && info.Syntax is not null)
                _printed.Add(info.Syntax);
            PrintChildren(Children(root), map, "", null);
        }

        var synthesized = BoundTreeRoots.GetSynthesizedMethodRoots(model, view);
        if (synthesized.Count == 0)
        {
            if (!printedAny)
                Console.WriteLine("<no bound nodes>");
            return;
        }

        if (printedAny)
            Console.WriteLine();
        Console.WriteLine(Color("=== Synthesized Method Bodies ===", AnsiColor.BrightCyan));
        for (var i = 0; i < synthesized.Count; i++)
        {
            if (i > 0)
                Console.WriteLine();

            var (method, body) = synthesized[i];
            var detail = Detail("SynthesizedMethod", method.ToDisplayString(BoundTreeDisplayFormat), AnsiColor.Cyan);
            Console.WriteLine($"{NodeName(body)} [{detail}]");
            PrintChildren(Children(body), null, "", null);
        }
    }

    private List<BoundTreeChild> Children(BoundNode node)
        => BoundTreeChildren.GetChildren(node, names, groups, indices);

    private void PrintChildren(IReadOnlyList<BoundTreeChild> children,
        Dictionary<BoundNode, (SyntaxNode Syntax, Binder Binder)>? map, string indent, int? parentId)
    {
        for (var i = 0; i < children.Count; i++)
        {
            var child = children[i];
            var last = i == children.Count - 1;
            var marker = Color(last ? "└── " : "├── ", AnsiColor.BrightBlack);
            var nextId = parentId;
            IReadOnlyList<BoundTreeChild>? nested;
            if (child.Node is { } node)
            {
                var first = _visited.Add(node);
                SyntaxNode? syntax = null;
                Binder? binder = null;
                if (map is not null && map.TryGetValue(node, out var info))
                {
                    syntax = info.Syntax;
                    if (binders)
                        binder = info.Binder;
                }

                nextId = binder is null ? null : GetBinderId(binder);
                var description = Describe(node, syntax, changesOnly && parentId == nextId ? null : binder);
                if (child.Name is { Length: > 0 } name && (names || (indices && name.StartsWith("[", StringComparison.Ordinal))))
                    description = Color(name, names ? AnsiColor.BrightGreen : AnsiColor.BrightBlack) + ": " + description;
                if (!first)
                    description += " [cycle]";
                Console.WriteLine(indent + marker + description);
                if (!first)
                    continue;
                if (syntax is not null)
                    _printed.Add(syntax);
                nested = Children(node);
            }
            else
            {
                var group = child.Name ?? "<group>";
                Console.WriteLine(indent + marker + (names ? Color(group, AnsiColor.BrightBlue) : group));
                nested = child.Children;
            }

            if (nested is { Count: > 0 })
                PrintChildren(nested, map, indent + (last ? "    " : "│   "), nextId);
        }
    }

    private string NodeName(BoundNode node)
    {
        var name = node.GetType().Name;
        return Color(name.StartsWith("Bound", StringComparison.Ordinal) ? name[5..] : name, AnsiColor.Yellow);
    }

    private string Detail(string name, string text, AnsiColor color)
        => Color(name, AnsiColor.BrightGreen) + "=" + Color(text, color);

    private string Describe(BoundNode node, SyntaxNode? syntax, Binder? binder)
    {
        var details = new List<string>();
        if (syntax is not null)
            details.Add(Detail("Syntax", $"{syntax.Kind} [{RenderSourceSpan(syntax)}]", AnsiColor.BrightBlue));
        if (binder is not null)
            details.Add(Detail("Binder", $"#{GetBinderId(binder)} {FormatBinder(binder)}", AnsiColor.BrightBlack));

        switch (node)
        {
            case BoundExpression expression:
                if (expression.Type is { } type)
                    details.Add(Detail("Type", type.ToDisplayString(BoundTreeDisplayFormat), AnsiColor.Magenta));
                if (expression.Symbol is { } symbol)
                    details.Add(Detail("Symbol", symbol.ToDisplayString(BoundTreeDisplayFormat), AnsiColor.Cyan));
                if (expression.Reason != BoundExpressionReason.None)
                    details.Add(Detail("Reason", expression.Reason.ToString(), AnsiColor.BrightBlue));
                break;
            case BoundStatement { Symbol: { } statementSymbol }:
                details.Add(Detail("Symbol", statementSymbol.ToDisplayString(BoundTreeDisplayFormat), AnsiColor.Cyan));
                break;
        }

        foreach (var property in node.GetType().GetProperties(BindingFlags.Public | BindingFlags.Instance))
        {
            if (property.GetIndexParameters().Length != 0 || BoundTreeChildren.ShouldSkipProperty(property.Name))
                continue;
            var declared = property.PropertyType;
            if (typeof(BoundNode).IsAssignableFrom(declared) || property.GetValue(node) is not { } value)
                continue;

            var text = declared != typeof(string) && typeof(IEnumerable).IsAssignableFrom(declared)
                ? FormatCollection((IEnumerable)value)
                : FormatValue(value, declared);
            if (text is not null)
                details.Add(Color(property.Name, AnsiColor.BrightGreen) + "=" + text);
        }

        var name = NodeName(node);
        return details.Count > 0 ? $"{name} [{string.Join(", ", details)}]" : name;
    }

    private string? FormatCollection(IEnumerable values)
    {
        if (BoundTreeChildren.IsDefaultImmutableArray(values))
            return null;

        var items = new List<string>();
        foreach (var item in values)
        {
            if (item is null)
                continue;
            if (item is BoundNode || FormatValue(item, null) is not { } text)
                return null;
            items.Add(text);
        }
        return items.Count == 0 ? null : "[" + string.Join(", ", items) + "]";
    }

    private string? FormatValue(object value, Type? declared) => value switch
    {
        Symbol symbol => Color(symbol.ToDisplayString(BoundTreeDisplayFormat), AnsiColor.Cyan),
        string text => Color("\"" + text + "\"", AnsiColor.BrightRed),
        bool flag => Color(flag ? "true" : "false", AnsiColor.BrightBlue),
        Enum member => Color(member.ToString(), AnsiColor.BrightBlue),
        _ when (declared ?? value.GetType()).IsPrimitive => Color(value.ToString()!, AnsiColor.Red),
        _ when declared == typeof(object) => Color(value.ToString()!, AnsiColor.Black),
        _ => null
    };

    private static string RenderSourceSpan(SyntaxNode syntax)
    {
        var location = syntax.GetLocation();
        if (location is null || (!location.IsInSource && !location.IsInMetadata))
            return "(<Detached node>)";

        var span = location.GetLineSpan();
        var start = span.StartLinePosition;
        var end = span.EndLinePosition;
        return $"({start.Line + 1}, {start.Character + 1}) - ({end.Line + 1}, {end.Character + 1})";
    }

    private static string FormatBinder(Binder binder)
    {
        // Mirror BinderTreePrinter formatting, but don't apply ANSI here.
        // The caller already applies coloring to the whole value.

        var kind = binder switch
        {
            GlobalBinder => "GlobalBinder",
            NamespaceBinder => "NamespaceBinder",
            ImportBinder => "ImportBinder",
            TopLevelBinder => "TopLevelBinder",
            TypeDeclarationBinder => "TypeDeclarationBinder",
            MethodBinder => "MethodBinder",
            TypeMemberBinder => "TypeMemberBinder",
            MethodBodyBinder => "MethodBodyBinder",
            BlockBinder => "BlockBinder",
            LocalScopeBinder => "LocalScopeBinder",
            FunctionBinder => "FunctionBinder",
            _ => binder.GetType().Name
        };

        return binder switch
        {
            GlobalBinder => kind,

            NamespaceBinder ns =>
                kind + " (" + (ns.NamespaceSymbol.IsGlobalNamespace
                    ? "<global>"
                    : ns.NamespaceSymbol?.ToDisplayString() ?? "?") + ")",

            ImportBinder => kind,

            TopLevelBinder => kind + " (synthesized Main)",

            TypeDeclarationBinder td =>
                kind + " (" + (td.ContainingSymbol?.Name ?? "?") + ")",

            MethodBinder m =>
                kind + " (" + (m.GetMethodSymbol()?.Name ?? "?") + ")",

            // For binders where we don't have easy symbol/context access here,
            // fall back to ToString() when it provides extra information.
            _ => FormatBinderFallback(kind, binder)
        };
    }

    private static string FormatBinderFallback(string kind, Binder binder)
    {
        var text = binder.ToString();

        if (string.IsNullOrWhiteSpace(text))
            return kind;

        if (string.Equals(text, binder.GetType().Name, StringComparison.Ordinal) ||
            string.Equals(text, binder.GetType().FullName, StringComparison.Ordinal) ||
            string.Equals(text, kind, StringComparison.Ordinal))
            return kind;

        return kind + " (" + text + ")";
    }

    private string FormatBinderChain(Binder binder)
    {
        var parts = new List<string>();
        for (var current = binder; current is not null; current = current.ParentBinder)
        {
            var id = GetBinderId(current);
            parts.Add($"#{id} {FormatBinder(current)}");
        }

        // We collected leaf->root; reverse to show root->leaf.
        parts.Reverse();
        return string.Join(" → ", parts);
    }
}
