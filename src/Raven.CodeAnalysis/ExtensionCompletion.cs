using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ExtensionCompletion
{
    internal static ExtensionMemberLookupResult Lookup(SemanticModel model, SyntaxNode? context,
        TypeSymbol receiver, string prefix, ExtensionMemberKinds kinds)
    {
        try
        {
            model.Compilation.EnsureSetup();
            var partialName = !string.IsNullOrEmpty(prefix);
            return model.LookupApplicableExtensionMembers(receiver, context,
                partialName ? prefix : null, partialName, kinds);
        }
        catch
        {
            // Preserve ordinary members when the project snapshot is incomplete.
            return ExtensionMemberLookupResult.Empty;
        }
    }

    internal static void AddItems(ExtensionMemberLookupResult members, Binder binder, ValueCompletion site,
        HashSet<string> seen, List<CompletionItem> items)
    {
        foreach (var method in members.InstanceMethods)
        {
            if (CompletionMembers.ShouldIncludeExtensionMethod(method, site.Prefix))
                AddMember(method, binder, site, seen, items);
        }

        foreach (var property in members.InstanceProperties)
            AddMember(property, binder, site, seen, items);

        foreach (var method in members.StaticMethods)
            AddMember(method, binder, site, seen, items);

        foreach (var property in members.StaticProperties)
            AddMember(property, binder, site, seen, items);
    }

    private static void AddMember(Symbol symbol, Binder binder, ValueCompletion site,
        HashSet<string> seen, List<CompletionItem> items)
    {
        if (!CompletionText.NameMatchesPrefix(symbol.Name, site.Prefix) ||
            (symbol.DeclaredAccessibility != Accessibility.NotApplicable && !binder.IsSymbolAccessible(symbol)))
            return;

        // A public extension member can belong to a file-local container.
        if (symbol.ContainingType is SymbolBase { IsFileScoped: true } container &&
            !binder.IsSymbolAccessible(container))
            return;

        if (symbol is MethodSymbol method && CompletionMembers.IsSuppressedCompletionMethod(method))
            return;

        site.AddMatchedSymbol(symbol, seen, items);
    }
}
