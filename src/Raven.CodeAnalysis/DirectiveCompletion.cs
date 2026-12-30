using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct DirectiveCompletion(CompletionNameLookup Names, bool HasArgumentList)
{
    private ValueCompletion Site(string prefix, TextSpan span)
        => new(prefix, span, Names.Context.Model.SyntaxTree.Options.EnableCharKeyword, HasArgumentList);

    internal bool TryAdd(SyntaxToken token, int position, string prefix, TextSpan span,
        HashSet<string> seen, List<CompletionItem> items)
    {
        var isImport = token.GetAncestor<ImportDirectiveSyntax>() is not null;
        if (!isImport && token.GetAncestor<AliasDirectiveSyntax>() is null)
            return false;

        if (token.GetAncestor<QualifiedNameSyntax>() is { } qualified)
        {
            SyntaxToken? target = qualified.Right switch
            {
                SimpleNameSyntax simple => simple.Identifier,
                WildcardNameSyntax wildcard when isImport => wildcard.StartToken,
                _ => null
            };
            if (target is { } name && ImportCompletion.IsAtImportCompletionName(qualified, name, position))
            {
                if (Names.Resolve(qualified.Left, isImport: true) is { } owner)
                {
                    var qualifiedSite = Site(CompletionText.GetPrefix(name, position), ImportCompletion.GetImportCompletionReplacementSpan(name, position));
                    AddMembers(owner, Names.Context.Scope, Names.Context.Model.Compilation, qualifiedSite, isImport, seen, items);
                }
                return true;
            }
        }

        var afterEquals = !isImport && token.Kind == SyntaxKind.EqualsToken;
        if (!afterEquals && token.Parent is not IdentifierNameSyntax { Parent: ImportDirectiveSyntax or AliasDirectiveSyntax })
            return false;

        var site = afterEquals ? Site(string.Empty, new TextSpan(position, 0)) : Site(prefix, span);
        foreach (var symbol in Names.Context.Scope.LookupAvailableSymbols())
        {
            if (isImport)
            {
                if (symbol is NamespaceOrTypeSymbol)
                    AddItem(symbol, site, true, seen, items);
            }
            else
            {
                site.AddSymbol(symbol, seen, items);
            }
        }

        return true;
    }

    internal bool IsImportLine(SyntaxNode node)
        => ImportCompletion.IsImportLineCompletionContext(Names.Context.Model.SyntaxTree.GetText().ToString(), node.Span.Start);

    internal void AddRecoveredImport(MemberAccessCompletion access, HashSet<string> seen, List<CompletionItem> items)
    {
        if (access.Receiver is NameSyntax name && Names.Resolve(name, isImport: true) is { } owner)
        {
            AddMembers(owner, Names.Context.Scope, Names.Context.Model.Compilation,
                Site(access.Prefix, access.ReplacementSpan), true, seen, items);
        }
    }

    internal void AddQualified(QualifiedNameSyntax qualified, SyntaxToken name, int position,
        HashSet<string> seen, List<CompletionItem> items)
    {
        var isImport = IsImportLine(qualified);
        var span = isImport ? ImportCompletion.GetImportCompletionReplacementSpan(name, position) : name.Span;
        var site = Site(CompletionText.GetPrefix(name, position), span);
        var binder = Names.Context.Scope;
        var model = Names.Context.Model;
        if (Names.Resolve(qualified.Left, isImport) is { } owner)
        {
            AddMembers(owner, binder, model.Compilation, site, isImport, seen, items);
            return;
        }

        if (isImport || model.GetTypeInfo(qualified.Left).Type is not { } receiver)
            return;

        foreach (var member in CompletionMembers.GetInstanceMembersIncludingBase(receiver))
        {
            if (!MemberAccessCompletion.IsAccessible(binder, member) ||
                (member is MethodSymbol method && CompletionMembers.IsSuppressedCompletionMethod(method)))
                continue;

            site.AddSymbol(member, seen, items);
        }

        if (receiver.TypeKind != TypeKind.Error)
        {
            var extensions = ExtensionMemberLookup.Lookup(binder, receiver, kinds: ExtensionMemberKinds.InstanceMethods);
            ExtensionCompletion.AddItems(extensions, binder, site, seen, items);
        }
    }

    internal static void AddMembers(NamespaceOrTypeSymbol owner, Binder? binder, Compilation compilation,
        ValueCompletion site, bool isImport, HashSet<string> seen, ICollection<CompletionItem> items)
    {
        if (isImport && CompletionText.NameMatchesPrefix("*", site.Prefix))
            items.Add(new CompletionItem("*", "*", site.ReplacementSpan, Description: "Import all accessible members"));

        if (owner is NamespaceSymbol scope)
        {
            var members = binder is not null
                ? MemberAccessCompletion.NamespaceMembers(compilation, binder, scope)
                : ImportCompletion.GetNamespaceCompletionMembers(compilation, scope);
            foreach (var member in members)
                AddItem(member, site, isImport, seen, items);
            return;
        }

        foreach (var member in owner.GetMembers())
        {
            if (isImport && !CompletionMembers.IsImportDirectiveTypeMemberCompletion(member))
                continue;

            var accessible = binder is not null
                ? MemberAccessCompletion.IsAccessible(binder, member)
                : ImportCompletion.IsAccessibleForImportCompletion(member);
            if (accessible)
                AddItem(member, site, isImport, seen, items);
        }
    }

    private static void AddItem(Symbol symbol, ValueCompletion site, bool isImport,
        HashSet<string> seen, ICollection<CompletionItem> items)
    {
        if (!CompletionText.NameMatchesPrefix(symbol.Name, site.Prefix))
            return;

        var (display, insertion, key) = CompletionText.CreateParts(symbol, site.EnableCharKeyword, site.HasArgumentList);
        if (!seen.Add(key))
            return;

        int? offset = symbol is TypeSymbol ? insertion.Length
            : isImport ? null : CompletionMembers.GetDefaultCursorOffset(symbol, insertion);
        items.Add(new CompletionItem(display, insertion, site.ReplacementSpan, offset, CompletionText.SafeToDisplayString(symbol), symbol));
    }
}
