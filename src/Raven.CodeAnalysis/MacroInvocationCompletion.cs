using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class MacroInvocationCompletion
{
    // Macro names own the completion list. Parameter names augment ordinary symbols.
    internal static bool AddCompletions(Compilation compilation, SyntaxTree tree, SyntaxToken token,
        int position, List<CompletionItem> items)
    {
        var initialCount = items.Count;
        for (var node = token.Parent; node is not null; node = node.Parent)
        {
            if (node is AttributeListSyntax list && list.Attributes.Count > 0 &&
                list.Attributes[0] is { } attribute && attribute.IsMacroAttribute() &&
                position >= list.HashToken.Span.End &&
                position <= (attribute.ArgumentList?.Span.Start ?? int.MaxValue))
            {
                AddNames(compilation, tree, token, position, MacroKind.AttachedDeclaration, attribute.Name.Span, items);
                break;
            }

            if (FreestandingMacroInvocation.TryCreate(node, out var invocation) &&
                position >= invocation.Name.Span.Start && position <= invocation.ExclamationToken.SpanStart)
            {
                var targets = node switch
                {
                    FreestandingMacroMemberDeclarationSyntax => MacroInvocationTargets.TypeMember,
                    FreestandingMacroDeclarationSyntax => MacroInvocationTargets.NamespaceMember,
                    _ => MacroInvocationTargets.None
                };
                AddNames(compilation, tree, token, position, MacroKind.Freestanding, invocation.Name.Span, items, targets);
                break;
            }
        }

        if (items.Count == initialCount && token.Parent is IncompleteMemberDeclarationSyntax incomplete && HasSkippedHash(incomplete))
            AddNames(compilation, tree, token, position, MacroKind.AttachedDeclaration, new TextSpan(position, 0), items, wrap: true);

        if (items.Count > initialCount)
            return true;

        AddParameters(compilation, token, position, items);
        return false;
    }

    private static bool HasSkippedHash(IncompleteMemberDeclarationSyntax incomplete)
    {
        foreach (var trivia in incomplete.SkippedTokens.LeadingTrivia)
        {
            if (trivia.Kind != SyntaxKind.SkippedTokensTrivia || trivia.GetStructure() is not SkippedTokensTrivia skipped)
                continue;
            foreach (var token in skipped.Tokens)
                if (token.Kind == SyntaxKind.HashToken)
                    return true;
        }

        return false;
    }

    private static MacroDefinitionDescriptor? ResolveDescriptor(Compilation compilation, ArgumentListSyntax list)
    {
        if (list.Parent is AttributeSyntax attribute && attribute.TryGetMacroName(out var name) &&
            compilation.GetMacroRegistry().TryResolveAttachedMacro(compilation, attribute, name, out var attached, out _))
            return attached.Descriptor;

        if (list.Parent is ParenthesizedMacroCarrierSyntax { Parent: { } carrier } &&
            FreestandingMacroInvocation.TryCreate(carrier, out var invocation) &&
            invocation.TryGetMacroName(out var macroName) &&
            compilation.GetMacroRegistry().TryResolveFreestandingMacro(compilation, carrier, macroName, out var macro, out _))
            return macro.Descriptor;

        return null;
    }

    private static void AddParameters(Compilation compilation, SyntaxToken token, int position, List<CompletionItem> items)
    {
        var list = token.GetAncestor<ArgumentListSyntax>();
        if (list is null || position < list.OpenParenToken.Span.End || position > list.CloseParenToken.SpanStart)
            return;

        var span = new TextSpan(position, 0);
        var prefix = string.Empty;
        var hasColon = false;
        if (token.Kind is not (SyntaxKind.OpenParenToken or SyntaxKind.CommaToken))
        {
            var argument = token.GetAncestor<ArgumentSyntax>();
            if (argument is null || argument.Parent != list ||
                (argument.NameColon is null && argument.Expression is not IdentifierNameSyntax))
                return;

            var identifier = argument.NameColon?.Name.Identifier ?? token;
            span = identifier.Span;
            if (identifier.Kind != SyntaxKind.IdentifierToken || position < span.Start || position > span.End)
                return;

            prefix = CompletionText.GetPrefix(identifier, position);
            hasColon = argument.NameColon is { ColonToken.IsMissing: false };
        }

        if (ResolveDescriptor(compilation, list) is not { } descriptor)
            return;

        HashSet<string>? used = null;
        foreach (var argument in list.Arguments)
        {
            if (argument.NameColon is { } named && named.Name.Identifier.Span != span)
                (used ??= new(StringComparer.Ordinal)).Add(named.Name.Identifier.ValueText);
        }

        foreach (var parameter in descriptor.Parameters)
        {
            if (used?.Contains(parameter.Name) == true || !parameter.Name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
                continue;

            items.Add(new CompletionItem(parameter.Name, hasColon ? parameter.Name : parameter.Name + ": ", span,
                Description: $"macro argument: {parameter.TypeDisplayName}"));
        }
    }

    private static void AddNames(Compilation compilation, SyntaxTree tree, SyntaxToken token, int position,
        MacroKind kind, TextSpan nameSpan, List<CompletionItem> items,
        MacroInvocationTargets required = MacroInvocationTargets.None, bool wrap = false)
    {
        var span = nameSpan.Length == 0 ? new TextSpan(position, 0) : nameSpan;
        var length = Math.Clamp(position - span.Start, 0, span.Length);
        var prefix = length == 0 ? string.Empty : tree.GetText().ToString(new TextSpan(span.Start, length));
        var context = token.Parent ?? tree.GetRoot();
        var registry = compilation.GetMacroRegistry();
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var (name, descriptor) in registry.GetVisibleMacros(compilation, context, kind))
        {
            if ((required != MacroInvocationTargets.None && !descriptor.InvocationTargets.HasFlag(required)) ||
                !name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase) || !seen.Add(name) ||
                !registry.TryResolveMacroSymbol(compilation, context, name, out var symbol, out _))
                continue;

            var insertion = wrap ? (descriptor.AcceptsArguments ? $"[{name}()]" : $"[{name}]") : name;
            int? offset = wrap && descriptor.AcceptsArguments ? name.Length + 2 : null;
            items.Add(new CompletionItem(name, insertion, span, offset, Describe(descriptor), symbol));
        }
    }

    private static string Describe(MacroDefinitionDescriptor descriptor)
    {
        var kind = descriptor.ApplicationKind switch
        {
            MacroApplicationKind.Attached => "attached declaration macro",
            MacroApplicationKind.Freestanding => "freestanding procedural macro",
            _ => "macro"
        };
        var arguments = descriptor switch
        {
            { HasTokenBody: true, AcceptsArguments: true } => "accepts arguments and a token-tree body",
            { HasTokenBody: true } => "accepts a token-tree body",
            { AcceptsArguments: true } => "accepts arguments",
            _ => "no arguments"
        };
        var targets = descriptor.AttachmentTargets;
        if (targets == MacroTarget.None)
            return $"{kind} • {arguments}";

        var names = Enum.GetValues<MacroTarget>()
            .Where(target => target != MacroTarget.None && targets.HasFlag(target))
            .Select(static target => target.ToString());
        return $"{kind} • targets: {string.Join(", ", names)} • {arguments}";
    }
}
