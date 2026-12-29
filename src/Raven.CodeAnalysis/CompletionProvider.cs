using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CompletionMembers;
using static Raven.CodeAnalysis.CompletionText;

namespace Raven.CodeAnalysis;

public static class CompletionProvider
{
    public static IEnumerable<CompletionItem> GetCompletions(
        SyntaxToken token,
        SemanticModel model,
        int position,
        bool forceInsertionAtCaret = false)
    {
        if (position > 0 && CompletionSite.IsNonCodePosition(model.SyntaxTree.GetRoot().FindToken(position - 1), position))
            return [];
        return GetCompletionsCore(token, model, position, forceInsertionAtCaret, semanticContext: null);
    }

    internal static IEnumerable<CompletionItem> GetCompletions(CompletionSite site, SemanticModel model)
        => GetCompletionsCore(site.Token, model, site.Position, site.ForceInsertionAtCaret, semanticContext: null);

    internal static IEnumerable<CompletionItem> GetCompletionsForMacroFragment(
        SyntaxToken token,
        SemanticModel model,
        SyntaxNode invocation,
        ImmutableArray<MacroFragmentLocal> fragmentLocals,
        int position,
        bool forceInsertionAtCaret = false)
        => GetCompletionsCore(token, model, position, forceInsertionAtCaret, invocation, fragmentLocals);

    private static ImmutableArray<Symbol> FragmentSymbols(SemanticModel model, Binder binder, ImmutableArray<MacroFragmentLocal> locals)
    {
        if (locals.IsDefaultOrEmpty)
            return ImmutableArray<Symbol>.Empty;

        var owner = binder.ContainingSymbol ?? model.Compilation.GlobalNamespace;
        var scope = owner as NamespaceSymbol ?? owner.ContainingNamespace;
        var builder = ImmutableArray.CreateBuilder<Symbol>(locals.Length);
        foreach (var local in locals)
        {
            builder.Add(local.IsParameter
                ? new SourceParameterSymbol(local.Name, local.Type, owner, owner.ContainingType, scope, [], [])
                : new SourceLocalSymbol(local.Name, local.Type, false, owner, owner.ContainingType, scope, [], []));
        }
        return builder.MoveToImmutable();
    }

    private static bool HasArguments(SyntaxToken token)
    {
        if (token.Parent is not { } parent)
            return false;
        foreach (var node in parent.AncestorsAndSelf())
        {
            if (node is InvocationExpressionSyntax invocation && invocation.Expression.Span.End == token.Span.End &&
                !invocation.ArgumentList.OpenParenToken.IsMissing)
                return true;
        }
        return false;
    }

    private static void AddLabels(GotoStatementSyntax statement, int position, bool enableChar,
        HashSet<string> seen, List<CompletionItem> items)
    {
        var identifier = statement.Identifier;
        var prefix = identifier.IsMissing ? string.Empty : GetPrefix(identifier, position);
        var span = identifier.IsMissing ? new TextSpan(position, 0) : identifier.Span;
        var stack = new Stack<SyntaxNode>();
        stack.Push(BlockDeclarationBinder.GetLabelBody(statement));
        while (BlockDeclarationBinder.NextLabel(stack) is { } label)
        {
            var name = label.Identifier.ValueText;
            if (!string.IsNullOrWhiteSpace(name) && NameMatchesPrefix(name, prefix) && seen.Add(name))
            {
                var insertion = EscapeIdentifierForInsertion(name, enableChar);
                items.Add(new CompletionItem(insertion, insertion, span, insertion.Length, name));
            }
        }
    }

    private static IEnumerable<CompletionItem> GetCompletionsCore(
        SyntaxToken token,
        SemanticModel model,
        int position,
        bool forceInsertionAtCaret,
        SyntaxNode? semanticContext,
        ImmutableArray<MacroFragmentLocal> fragmentLocals = default)
    {
        var completions = new List<CompletionItem>();
        if (MacroInvocationCompletion.AddCompletions(model.Compilation, model.SyntaxTree, token, position, completions))
            return completions;

        var semanticContextNode = semanticContext ?? token.Parent ?? model.SyntaxTree.GetRoot();
        var binder = model.GetBinder(semanticContextNode);
        model.EnsurePrecedingGlobalStatementsBoundForSemanticQuery(semanticContextNode);
        var fragmentLocalSymbols = FragmentSymbols(model, binder, fragmentLocals);

        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var completion in completions)
            seen.Add(completion.DisplayText);

        bool IsAccessible(Symbol symbol) => MemberAccessCompletion.IsAccessible(binder, symbol);

        var receivers = new CompletionReceiver(model, binder, semanticContextNode, fragmentLocalSymbols, semanticContext is not null);

        TypeSymbol? GetSelfType()
        {
            static TypeSymbol? GetMethodSelfType(MethodSymbol method)
            {
                if (method.IsExtensionMethod)
                {
                    var parameters = method.Parameters;
                    if (!parameters.IsDefaultOrEmpty)
                        return parameters[0].Type;
                }

                if (!method.IsStatic)
                    return method.ContainingType;

                return null;
            }

            for (Binder? current = binder; current is not null; current = current.ParentBinder)
            {
                if (current.ContainingSymbol is MethodSymbol method)
                {
                    if (GetMethodSelfType(method) is { } methodSelfType)
                        return methodSelfType;

                    if (method is not LambdaSymbol)
                        return null;
                }
            }

            var containingMethodSyntax = (SyntaxNode?)token.GetAncestor<BaseMethodDeclarationSyntax>()
                ?? token.GetAncestor<ConstructorDeclarationSyntax>();
            if (containingMethodSyntax is not null && ReferenceEquals(containingMethodSyntax.SyntaxTree, model.SyntaxTree) &&
                model.GetDeclaredSymbol(containingMethodSyntax) is MethodSymbol declaredMethod &&
                GetMethodSelfType(declaredMethod) is { } declaredMethodSelfType)
            {
                return declaredMethodSelfType;
            }

            return null;
        }

        var names = new CompletionNameLookup(receivers);
        var tokenValueText = forceInsertionAtCaret ? string.Empty : GetPrefix(token, position);
        var hasExistingArgumentList = HasArguments(token);
        var replacementSpan = forceInsertionAtCaret
            ? new TextSpan(position, 0)
            : token.Span;

        (string displayText, string insertionText, string dedupKey) CreateCompletionParts(Symbol symbol)
            => CompletionText.CreateParts(symbol, model.SyntaxTree.Options.EnableCharKeyword, hasExistingArgumentList);

        IEnumerable<Symbol> GetNamespaceCompletionMembers(NamespaceSymbol scope)
            => MemberAccessCompletion.NamespaceMembers(model.Compilation, binder, scope);

        void AddExtensionMemberCompletions(
            TypeSymbol receiverType,
            string prefix,
            TextSpan replacementSpan,
            ExtensionMemberKinds kinds)
        {
            var members = ExtensionCompletion.Lookup(model, token.Parent, receiverType, prefix, kinds);
            var site = new ValueCompletion(prefix, replacementSpan,
                model.SyntaxTree.Options.EnableCharKeyword, hasExistingArgumentList);
            ExtensionCompletion.AddItems(members, binder, site, seen, completions);
        }

        void AddPipeTargetCompletions(TypeSymbol receiverType, PipeCompletion site)
        {
            receiverType = receiverType.UnwrapLiteralType() ?? receiverType;
            model.Compilation.EnsureSetup();
            var values = new ValueCompletion(site.Prefix, site.ReplacementSpan,
                model.SyntaxTree.Options.EnableCharKeyword, hasExistingArgumentList);

            void AddPipeTargetIfApplicable(Symbol symbol)
            {
                if (symbol is MethodSymbol or PropertySymbol &&
                    NameMatchesPrefix(symbol.Name, site.Prefix) && IsAccessible(symbol) &&
                    site.Accepts(model.Compilation, receiverType, symbol))
                    values.AddMatchedSymbol(symbol, seen, completions);
            }

            NamespaceSymbol GetCurrentNamespace()
            {
                if (token.GetAncestor<NamespaceDeclarationSyntax>() is { } namespaceDeclaration &&
                    ReferenceEquals(namespaceDeclaration.SyntaxTree, model.SyntaxTree) &&
                    model.GetDeclaredSymbol(namespaceDeclaration) is NamespaceSymbol namespaceSymbol)
                {
                    return namespaceSymbol;
                }

                return model.Compilation.GlobalNamespace;
            }

            foreach (var symbol in model.GetVisibleValueSymbols(semanticContextNode))
                AddPipeTargetIfApplicable(symbol);

            foreach (var symbol in binder.LookupAvailableSymbols())
                AddPipeTargetIfApplicable(symbol);

            foreach (var symbol in GetNamespaceCompletionMembers(GetCurrentNamespace()))
                AddPipeTargetIfApplicable(symbol);

            AddExtensionMemberCompletions(
                receiverType,
                site.Prefix,
                site.ReplacementSpan,
                ExtensionMemberKinds.InstanceMethods);
        }

        var targets = new TargetCompletion(names, position, hasExistingArgumentList);
        if (targets.TryAdd(token, forceInsertionAtCaret, seen, completions))
            return completions;

        if (PipeCompletion.Create(token, position) is { } pipeSite)
        {
            if (receivers.ExpressionType(pipeSite.Pipe.Left) is { TypeKind: not TypeKind.Error } pipeReceiverType)
                AddPipeTargetCompletions(pipeReceiverType, pipeSite);

            return completions;
        }

        var directives = new DirectiveCompletion(names, hasExistingArgumentList);
        if (directives.TryAdd(token, position, tokenValueText, replacementSpan, seen, completions))
            return completions;

        if (token.IsKind(SyntaxKind.NewKeyword))
        {
            foreach (var symbol in binder.LookupAvailableSymbols())
            {
                if (symbol is NamedTypeSymbol type &&
                    !type.IsAbstract &&
                    IsAccessible(type) &&
                    type.Constructors.Any(IsAccessible))
                {
                    var (displayText, insertText, dedupKey) = CreateCompletionParts(type);
                    if (seen.Add(dedupKey))
                    {
                        var cursorOffset = insertText.Length;

                        completions.Add(new CompletionItem(
                            DisplayText: displayText,
                            InsertionText: insertText,
                            ReplacementSpan: replacementSpan,
                            CursorOffset: cursorOffset,
                            Description: SafeToDisplayString(type),
                            Symbol: type
                        ));
                    }
                }
            }
        }

        if (token.Parent is GotoStatementSyntax gotoStatement)
        {
            AddLabels(gotoStatement, position, model.SyntaxTree.Options.EnableCharKeyword, seen, completions);
            return completions;
        }

        if (token.GetAncestor<AttributeSyntax>() is { } attribute &&
            AttributeCompletion.Create(attribute, position, tokenValueText, replacementSpan) is { } site)
        {
            IEnumerable<Symbol> candidates = site.Receiver is null
                ? binder.LookupAvailableSymbols().OfType<NamedTypeSymbol>().Where(IsAccessible)
                : names.AttributeReceiver(site.Receiver) switch
                {
                    NamespaceSymbol ns => GetNamespaceCompletionMembers(ns),
                    { } receiver => receiver.GetMembers().Where(IsAccessible),
                    null => []
                };

            site.AddItems(candidates, model.SyntaxTree.Options.EnableCharKeyword, seen, completions);
            return completions;
        }

        if (MemberAccessCompletion.Create(token, position, forceInsertionAtCaret) is { } access)
        {
            if (access.OrdinaryAccess is { } ordinary && directives.IsImportLine(ordinary))
            {
                directives.AddRecoveredImport(access, seen, completions);
                return completions;
            }

            Symbol? symbol;
            TypeSymbol? type;
            if (access.OrdinaryAccess is not null && access.Receiver is NameSyntax name &&
                names.Resolve(name) is { } namespaceOrType)
            {
                symbol = namespaceOrType;
                type = namespaceOrType as TypeSymbol;
            }
            else
            {
                (symbol, type) = receivers.Resolve(access.Receiver);
            }

            access.AddItems(model, binder, token, symbol, type,
                access.Receiver is SelfExpressionSyntax ? GetSelfType() : null, hasExistingArgumentList, seen, completions);
            // Unresolved receivers must not fall through to global suggestions.
            return completions;
        }

        var qualifiedName = token.GetAncestor<QualifiedNameSyntax>();
        if (qualifiedName is not null && qualifiedName.Right is SimpleNameSyntax simple &&
            (!forceInsertionAtCaret || simple.Identifier.IsMissing))
        {
            directives.AddQualified(qualifiedName, simple.Identifier, position, seen, completions);
            return completions;
        }

        SyntaxToken? selfIdentifier = token.Parent switch
        {
            IdentifierNameSyntax { Identifier.IsMissing: false } name => name.Identifier,
            _ => token.Kind == SyntaxKind.IdentifierToken ? token : null
        };
        var offerSelf = selfIdentifier is not null || (semanticContext is not null && token.Kind == SyntaxKind.None) ||
            token.GetAncestor<BaseMethodDeclarationSyntax>() is not null || token.GetAncestor<ConstructorDeclarationSyntax>() is not null ||
            token.GetAncestor<BlockStatementSyntax>() is not null || token.GetAncestor<BlockSyntax>() is not null;
        if (offerSelf)
        {
            var editing = !forceInsertionAtCaret && selfIdentifier.HasValue;
            var identifier = selfIdentifier.GetValueOrDefault();
            if ((!editing || "self".StartsWith(GetPrefix(identifier, position), StringComparison.OrdinalIgnoreCase)) &&
                GetSelfType() is { } selfType && seen.Add("self"))
            {
                completions.Add(new CompletionItem("self", "self", editing ? identifier.Span : new TextSpan(position, 0),
                    Description: $"Current instance of {SafeToDisplayString(selfType)}", Symbol: selfType));
            }
        }

        // Visible symbols (locals, globals, etc.)
        var isValueStart = ValueCompletion.IsValueStart(token);
        var values = new ValueCompletion(isValueStart ? string.Empty : tokenValueText,
            isValueStart ? new TextSpan(position, 0) : replacementSpan,
            model.SyntaxTree.Options.EnableCharKeyword, hasExistingArgumentList);
        var offerValueCompletions = forceInsertionAtCaret
            || token.Parent is IdentifierNameSyntax { Parent: BlockStatementSyntax or ExpressionStatementSyntax }
            || token.IsKind(SyntaxKind.IdentifierToken)
            || token.IsKind(SyntaxKind.EndOfFileToken)
            || (semanticContext is not null && token.Kind == SyntaxKind.None)
            || isValueStart;

        if (offerValueCompletions)
        {
            foreach (var symbol in fragmentLocalSymbols)
                values.AddSymbol(symbol, seen, completions);

            foreach (var symbol in model.GetVisibleValueSymbols(semanticContextNode, allowBindingFallback: semanticContext is not null))
            {
                if (IsAccessible(symbol) && ValueCompletion.IsValueSymbol(symbol, allowTypes: false))
                    values.AddSymbol(symbol, seen, completions);
            }

            var allowTypes = values.AllowsTypes;
            foreach (var symbol in binder.LookupAvailableSymbols())
            {
                if (!IsAccessible(symbol) || !ValueCompletion.IsValueSymbol(symbol, allowTypes))
                    continue;

                if (symbol is MethodSymbol method && IsSuppressedCompletionMethod(method))
                    continue;

                values.AddSymbol(symbol, seen, completions);
            }
        }

        // Add keywords last so escaped identifiers win on duplicates.
        var shouldOfferKeywords = forceInsertionAtCaret ||
            token.GetAncestor<MemberAccessExpressionSyntax>() is null &&
            token.GetAncestor<QualifiedNameSyntax>() is null &&
            !token.IsKind(SyntaxKind.DotToken);

        if (shouldOfferKeywords)
            values.AddKeywords(seen, completions);

        return completions;
    }
}
