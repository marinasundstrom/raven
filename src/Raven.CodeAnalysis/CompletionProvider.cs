using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CompletionMembers;
using static Raven.CodeAnalysis.CompletionText;
using static Raven.CodeAnalysis.SymbolTypeFacts;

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

    private static IEnumerable<CompletionItem> GetCompletionsCore(
        SyntaxToken token,
        SemanticModel model,
        int position,
        bool forceInsertionAtCaret,
        SyntaxNode? semanticContext,
        ImmutableArray<MacroFragmentLocal> fragmentLocals = default)
    {
        var sourceText = model.SyntaxTree.GetText();

        var completions = new List<CompletionItem>();
        if (MacroInvocationCompletion.AddCompletions(model.Compilation, model.SyntaxTree, token, position, completions))
            return completions;

        var semanticContextNode = semanticContext ?? token.Parent;
        var binder = model.GetBinder(semanticContextNode);
        model.EnsurePrecedingGlobalStatementsBoundForSemanticQuery(semanticContextNode);
        var fragmentLocalSymbols = fragmentLocals.IsDefaultOrEmpty
            ? ImmutableArray<Symbol>.Empty
            : fragmentLocals.Select(local => local.IsParameter
                ? (Symbol)new SourceParameterSymbol(
                    local.Name,
                    local.Type,
                    binder.ContainingSymbol ?? model.Compilation.GlobalNamespace,
                    binder.ContainingSymbol?.ContainingType,
                    binder.ContainingSymbol as NamespaceSymbol ?? binder.ContainingSymbol?.ContainingNamespace,
                    locations: [],
                    declaringSyntaxReferences: [])
                : new SourceLocalSymbol(
                    local.Name,
                    local.Type,
                    isMutable: false,
                    binder.ContainingSymbol ?? model.Compilation.GlobalNamespace,
                    binder.ContainingSymbol?.ContainingType,
                    binder.ContainingSymbol as NamespaceSymbol ?? binder.ContainingSymbol?.ContainingNamespace,
                    locations: [],
                    declaringSyntaxReferences: [])).ToImmutableArray();

        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var completion in completions)
            seen.Add(completion.DisplayText);

        bool IsAccessible(Symbol symbol)
        {
            if (symbol is null)
                return false;

            if (symbol.DeclaredAccessibility == Accessibility.NotApplicable)
                return true;

            return binder.IsSymbolAccessible(symbol);
        }

        bool IsInSemanticModel(SyntaxNode node)
            => ReferenceEquals(node.SyntaxTree, model.SyntaxTree);

        Binder GetContextualBinder(SyntaxNode node)
            => IsInSemanticModel(node) ? model.GetBinder(node) : binder;

        TypeSymbol? GetContextualType(ExpressionSyntax node)
            => IsInSemanticModel(node) ? model.GetTypeInfo(node).Type : null;

        bool CanAccessPrivateSelfMembers()
        {
            for (Binder? current = binder; current is not null; current = current.ParentBinder)
            {
                if (current.ContainingSymbol is MethodSymbol method)
                {
                    if (method.IsExtensionMethod)
                        return false;

                    if (!method.IsStatic)
                        return true;

                    if (method is not LambdaSymbol)
                        return false;
                }
            }

            return token.GetAncestor<BaseMethodDeclarationSyntax>() is not null ||
                token.GetAncestor<ConstructorDeclarationSyntax>() is not null;
        }

        bool IsAccessibleOnSelf(Symbol symbol, TypeSymbol selfType)
        {
            if (IsAccessible(symbol))
                return true;

            if (!CanAccessPrivateSelfMembers())
                return false;

            return symbol.DeclaredAccessibility == Accessibility.Private &&
                symbol.ContainingType is { } containingType &&
                SymbolEqualityComparer.Default.Equals(containingType, selfType);
        }

        TypeSymbol? GetSelfType()
        {
            static TypeSymbol? GetMethodSelfType(MethodSymbol method)
            {
                if (method.IsExtensionMethod && !method.Parameters.IsDefaultOrEmpty)
                    return method.Parameters[0].Type;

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
            if (containingMethodSyntax is not null &&
                model.GetDeclaredSymbol(containingMethodSyntax) is MethodSymbol declaredMethod &&
                GetMethodSelfType(declaredMethod) is { } declaredMethodSelfType)
            {
                return declaredMethodSelfType;
            }

            return null;
        }

        Symbol? TryLookupValueSymbolByName(string name)
        {
            if (string.IsNullOrWhiteSpace(name))
                return null;

            var fragmentLocal = fragmentLocalSymbols.FirstOrDefault(local =>
                string.Equals(local.Name, name, StringComparison.Ordinal));
            if (fragmentLocal is not null)
                return fragmentLocal;

            if (model.TryLookupVisibleValueSymbol(
                    semanticContextNode,
                    name,
                    allowBindingFallback: semanticContext is not null) is { } visibleSymbol)
            {
                return visibleSymbol;
            }

            var candidates = binder.LookupAvailableSymbols()
                .Where(symbol => string.Equals(symbol.Name, name, StringComparison.Ordinal))
                .ToArray();

            return candidates.FirstOrDefault(static symbol =>
                       symbol is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol or EventSymbol)
                   ?? candidates.FirstOrDefault();
        }

        bool TryGetPreferredSymbolInfo(SyntaxNode node, out SymbolInfo symbolInfo)
        {
            if (!IsInSemanticModel(node))
            {
                symbolInfo = default;
                return false;
            }

            if (model.TryGetNodeInterestSymbolInfo(node, out symbolInfo) &&
                HasSymbolInfo(symbolInfo))
            {
                return true;
            }

            if (model.TryGetCachedSymbolInfo(node, out symbolInfo) &&
                HasSymbolInfo(symbolInfo))
            {
                return true;
            }

            try
            {
                symbolInfo = model.GetSymbolInfo(node);
                return true;
            }
            catch
            {
                symbolInfo = default;
                return false;
            }
        }

        static bool HasSymbolInfo(SymbolInfo symbolInfo)
            => symbolInfo.Symbol is not null || !symbolInfo.CandidateSymbols.IsDefaultOrEmpty;

        static bool IsUsableNamespaceOrTypeSymbol(NamespaceOrTypeSymbol symbol)
            => symbol is not ErrorTypeSymbol and not TypeSymbol { TypeKind: TypeKind.Error };

        static NamespaceOrTypeSymbol? AsUsableNamespaceOrTypeSymbol(Symbol? symbol)
        {
            var namespaceOrType = symbol?.UnderlyingSymbol as NamespaceOrTypeSymbol;
            return namespaceOrType is not null && IsUsableNamespaceOrTypeSymbol(namespaceOrType)
                ? namespaceOrType
                : null;
        }

        NamespaceOrTypeSymbol? TryResolveNamespaceOrType(NameSyntax name)
        {
            NamespaceOrTypeSymbol? resolved = null;
            if (TryGetPreferredSymbolInfo(name, out var symbolInfo))
                resolved = AsUsableNamespaceOrTypeSymbol(symbolInfo.Symbol);

            if (resolved is not null)
                return resolved;

            return name switch
            {
                IdentifierNameSyntax identifier => TryResolveIdentifierNamespaceOrType(identifier),
                QualifiedNameSyntax qualified => TryResolveQualifiedNamespaceOrType(qualified),
                GenericNameSyntax generic => TryResolveGenericNamespaceOrType(generic),
                _ => null
            };
        }

        NamespaceOrTypeSymbol? TryResolveImportNamespaceOrType(NameSyntax name)
        {
            return name switch
            {
                IdentifierNameSyntax identifier => TryResolveIdentifierNamespaceOrType(identifier),
                QualifiedNameSyntax qualified => TryResolveImportQualifiedNamespaceOrType(qualified),
                GenericNameSyntax generic => TryResolveGenericNamespaceOrType(generic),
                _ => null
            };
        }

        NamespaceOrTypeSymbol? TryResolveImportQualifiedNamespaceOrType(QualifiedNameSyntax qualified)
        {
            var left = TryResolveImportNamespaceOrType(qualified.Left);
            if (left is null)
                return null;

            return qualified.Right switch
            {
                IdentifierNameSyntax identifier => LookupQualifiedMember(left, identifier.Identifier.ValueText, arity: 0),
                GenericNameSyntax generic => LookupQualifiedMember(left, generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
                _ => null
            };
        }

        NamespaceOrTypeSymbol? TryResolveIdentifierNamespaceOrType(IdentifierNameSyntax identifier)
        {
            var name = identifier.Identifier.ValueText;
            if (string.IsNullOrWhiteSpace(name))
                return null;

            if (TryResolveEnclosingTypeParameter(identifier, name) is { } typeParameter)
                return typeParameter;

            return AsUsableNamespaceOrTypeSymbol(binder.LookupType(name))
                ?? binder.LookupNamespace(name)
                ?? AsUsableNamespaceOrTypeSymbol(binder.LookupSymbol(name))
                ?? LookupRootMember(name, arity: 0);
        }

        TypeParameterSymbol? TryResolveEnclosingTypeParameter(SyntaxNode node, string name)
        {
            foreach (var ancestor in node.Ancestors())
            {
                switch (ancestor)
                {
                    case MethodDeclarationSyntax methodDeclaration
                        when model.GetDeclaredSymbol(methodDeclaration) is MethodSymbol method:
                        return method.TypeParameters.FirstOrDefault(typeParameter => typeParameter.Name == name);

                    case FunctionStatementSyntax functionStatement
                        when model.GetDeclaredSymbol(functionStatement) is MethodSymbol function:
                        return function.TypeParameters.FirstOrDefault(typeParameter => typeParameter.Name == name);

                    case TypeDeclarationSyntax typeDeclaration
                        when model.GetDeclaredSymbol(typeDeclaration) is NamedTypeSymbol type:
                        return type.TypeParameters.FirstOrDefault(typeParameter => typeParameter.Name == name);

                    case InterfaceDeclarationSyntax interfaceDeclaration
                        when model.GetDeclaredSymbol(interfaceDeclaration) is NamedTypeSymbol @interface:
                        return @interface.TypeParameters.FirstOrDefault(typeParameter => typeParameter.Name == name);
                }
            }

            return null;
        }

        NamespaceOrTypeSymbol? TryResolveQualifiedNamespaceOrType(QualifiedNameSyntax qualified)
        {
            var left = TryResolveNamespaceOrType(qualified.Left);
            if (left is null)
                return TryResolveRootNamespaceOrType(qualified);

            var member = qualified.Right switch
            {
                IdentifierNameSyntax identifier => LookupQualifiedMember(left, identifier.Identifier.ValueText, arity: 0),
                GenericNameSyntax generic => LookupQualifiedMember(left, generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
                _ => null
            };

            return member ?? TryResolveRootNamespaceOrType(qualified);
        }

        NamespaceOrTypeSymbol? TryResolveGenericNamespaceOrType(GenericNameSyntax generic)
        {
            var arity = generic.TypeArgumentList.Arguments.Count;
            var name = generic.Identifier.ValueText;

            var namedType = binder.LookupSymbols(name)
                .OfType<NamedTypeSymbol>()
                .FirstOrDefault(candidate => candidate.Arity == arity && IsUsableNamespaceOrTypeSymbol(candidate));

            return namedType
                ?? AsUsableNamespaceOrTypeSymbol(binder.LookupSymbol(name))
                ?? LookupRootMember(name, arity);
        }

        NamespaceOrTypeSymbol? TryResolveRootNamespaceOrType(NameSyntax name)
        {
            return name switch
            {
                IdentifierNameSyntax identifier => LookupRootMember(identifier.Identifier.ValueText, arity: 0),
                GenericNameSyntax generic => LookupRootMember(generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
                QualifiedNameSyntax qualified => TryResolveRootQualifiedNamespaceOrType(qualified),
                _ => null
            };
        }

        NamespaceOrTypeSymbol? TryResolveRootQualifiedNamespaceOrType(QualifiedNameSyntax qualified)
        {
            var left = TryResolveRootNamespaceOrType(qualified.Left);
            if (left is null)
                return null;

            return qualified.Right switch
            {
                IdentifierNameSyntax identifier => LookupQualifiedMember(left, identifier.Identifier.ValueText, arity: 0),
                GenericNameSyntax generic => LookupQualifiedMember(left, generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
                _ => null
            };
        }

        NamespaceOrTypeSymbol? LookupRootMember(string name, int arity)
        {
            if (string.IsNullOrWhiteSpace(name))
                return null;

            model.Compilation.EnsureSetup();

            return LookupQualifiedMember(model.Compilation.GlobalNamespace, name, arity);
        }

        NamespaceOrTypeSymbol? LookupQualifiedMember(NamespaceOrTypeSymbol? container, string name, int arity)
        {
            if (container is null || string.IsNullOrWhiteSpace(name))
                return null;

            if (container is NamespaceSymbol namespaceSymbol)
            {
                var directMember = (NamespaceOrTypeSymbol?)namespaceSymbol.LookupNamespace(name)
                    ?? SelectTypeMember(namespaceSymbol.GetMembers(name).OfType<NamedTypeSymbol>(), arity)
                    ?? (NamespaceOrTypeSymbol?)namespaceSymbol.LookupType(name);
                if (directMember is not null)
                    return directMember;

                foreach (var member in GetNamespaceCompletionMembers(namespaceSymbol).OfType<NamespaceOrTypeSymbol>())
                {
                    if (!string.Equals(member.Name, name, StringComparison.Ordinal))
                        continue;

                    if (member is NamedTypeSymbol namedType && namedType.Arity != arity)
                        continue;

                    return member;
                }

                return null;
            }

            if (container is TypeSymbol typeSymbol)
            {
                return SelectTypeMember(typeSymbol.GetMembers(name).OfType<NamedTypeSymbol>(), arity);
            }

            return null;
        }

        static NamedTypeSymbol? SelectTypeMember(IEnumerable<NamedTypeSymbol> candidates, int arity)
        {
            foreach (var candidate in candidates)
            {
                if (candidate.Arity == arity)
                    return candidate;
            }

            return null;
        }

        Symbol? TryResolveReceiverSymbol(ExpressionSyntax receiverExpression)
        {
            if (TryGetPreferredSymbolInfo(receiverExpression, out var preferredSymbolInfo) &&
                preferredSymbolInfo.Symbol is { } preferredSymbol)
            {
                return preferredSymbol.UnderlyingSymbol;
            }

            string? receiverName = null;
            if (receiverExpression is IdentifierNameSyntax receiverIdentifier)
            {
                receiverName = receiverIdentifier.Identifier.ValueText;
                if (string.IsNullOrWhiteSpace(receiverName))
                    return null;

                var symbol = TryLookupValueSymbolByName(receiverName);
                if (symbol is not null)
                    return symbol;
            }

            var receiverBinder = GetContextualBinder(receiverExpression);
            var binderResolvedSymbol = receiverName is not null
                ? receiverBinder.LookupSymbol(receiverName) ?? receiverBinder.LookupSymbols(receiverName).FirstOrDefault()
                : null;
            if (binderResolvedSymbol is not null)
                return binderResolvedSymbol;

            if (receiverExpression is IdentifierNameSyntax receiverIdentifier2 &&
                TryResolveEnclosingPatternOrLoopLocalSymbol(receiverExpression, receiverIdentifier2.Identifier.ValueText) is { } enclosingSymbol)
                return enclosingSymbol;

            var containingBlock = receiverExpression.GetAncestor<BlockStatementSyntax>();
            if (containingBlock is null)
                return null;

            if (receiverExpression is not IdentifierNameSyntax receiverIdentifier3)
                return null;

            receiverName = receiverIdentifier3.Identifier.ValueText;

            var localDeclarator = containingBlock
                .DescendantNodes()
                .OfType<VariableDeclaratorSyntax>()
                .Where(declarator =>
                    declarator.Identifier.ValueText == receiverName &&
                    declarator.Span.Start <= receiverExpression.Span.Start)
                .OrderByDescending(static declarator => declarator.Span.Start)
                .FirstOrDefault();

            return localDeclarator is not null
                ? model.GetDeclaredSymbol(localDeclarator)
                : null;
        }

        Symbol? TryResolveEnclosingPatternOrLoopLocalSymbol(
            ExpressionSyntax receiverExpression,
            string name)
        {
            foreach (var ancestor in receiverExpression.Ancestors())
            {
                switch (ancestor)
                {
                    case ForStatementSyntax forStatement
                        when forStatement.Body.Span.Contains(receiverExpression.Span):
                        {
                            if (TryResolveForTargetSymbol(forStatement, receiverExpression, name) is { } forSymbol)
                                return forSymbol;

                            break;
                        }

                    case IfStatementSyntax ifStatement
                        when ifStatement.ThenStatement.Span.Contains(receiverExpression.Span):
                        {
                            if (TryResolvePatternDesignationSymbol(ifStatement.Condition, receiverExpression, name) is { } ifPatternSymbol)
                                return ifPatternSymbol;

                            break;
                        }

                    case IfPatternStatementSyntax ifPatternStatement
                        when ifPatternStatement.ThenStatement.Span.Contains(receiverExpression.Span):
                        {
                            if (TryResolvePatternDesignationSymbol(ifPatternStatement.Pattern, receiverExpression, name) is { } ifPatternSymbol)
                                return ifPatternSymbol;

                            break;
                        }

                    case IfPatternExpressionSyntax ifPatternExpression
                        when ifPatternExpression.Expression.Span.Contains(receiverExpression.Span):
                        {
                            if (TryResolvePatternDesignationSymbol(ifPatternExpression.Pattern, receiverExpression, name) is { } ifPatternSymbol)
                                return ifPatternSymbol;

                            break;
                        }

                    case WhilePatternStatementSyntax whilePatternStatement
                        when whilePatternStatement.Statement.Span.Contains(receiverExpression.Span):
                        {
                            if (TryResolvePatternDesignationSymbol(whilePatternStatement.Pattern, receiverExpression, name) is { } whilePatternSymbol)
                                return whilePatternSymbol;

                            break;
                        }

                    case MatchArmSyntax matchArm:
                        {
                            if (TryResolvePatternDesignationSymbol(matchArm.Pattern, receiverExpression, name) is { } armPatternSymbol)
                                return armPatternSymbol;

                            break;
                        }
                }
            }

            return null;
        }

        Symbol? TryResolveForTargetSymbol(
            ForStatementSyntax forStatement,
            ExpressionSyntax receiverExpression,
            string name)
        {
            var iterationType = TryGetForIterationElementType(forStatement.Expression);

            if (forStatement.Target is IdentifierNameSyntax target &&
                target.Identifier.ValueText == name)
            {
                return iterationType is not null
                    ? CreateSyntheticReceiverLocalSymbol(name, iterationType, receiverExpression)
                    : null;
            }

            if (forStatement.Target is PatternSyntax pattern)
            {
                if (TryResolvePatternDesignationSymbol(pattern, receiverExpression, name) is { } symbol)
                    return symbol;
            }

            return null;
        }

        Symbol? TryResolvePatternDesignationSymbol(
            SyntaxNode patternRoot,
            ExpressionSyntax receiverExpression,
            string name)
        {
            var designation = patternRoot
                .DescendantNodesAndSelf()
                .OfType<SingleVariableDesignationSyntax>()
                .Where(single =>
                    single.Identifier.ValueText == name &&
                    single.Span.Start <= receiverExpression.Span.Start)
                .OrderByDescending(static single => single.Span.Start)
                .FirstOrDefault();

            return designation is not null
                ? model.GetDeclaredSymbol(designation)
                : null;
        }

        LocalSymbol CreateSyntheticReceiverLocalSymbol(string name, TypeSymbol type, ExpressionSyntax receiverExpression)
        {
            var containingSymbol = GetContextualBinder(receiverExpression).ContainingSymbol ?? model.Compilation.GlobalNamespace;
            return new SourceLocalSymbol(
                name,
                type,
                isMutable: false,
                containingSymbol,
                containingSymbol.ContainingType,
                containingSymbol as NamespaceSymbol ?? containingSymbol.ContainingNamespace,
                locations: [],
                declaringSyntaxReferences: []);
        }

        TypeSymbol? TryGetForIterationElementType(ExpressionSyntax expression)
        {
            var collectionType = TryGetExpressionType(expression);
            if (collectionType is null || collectionType.TypeKind == TypeKind.Error)
                return null;

            return SequenceTypeUtilities.TryGetElementType(model.Compilation, collectionType);
        }

        TypeSymbol? TryGetExpressionType(ExpressionSyntax expression)
        {
            if (TryGetPreferredSymbolInfo(expression, out var symbolInfo) &&
                GetTypeFromSymbol(symbolInfo.Symbol?.UnderlyingSymbol) is { } symbolType)
            {
                return symbolType;
            }

            return GetContextualType(expression);
        }

        var tokenValueText = forceInsertionAtCaret ? string.Empty : GetCompletionPrefix(token);
        var hasExistingArgumentList = token.Parent?.AncestorsAndSelf()
            .OfType<InvocationExpressionSyntax>()
            .Any(invocation => invocation.Expression.Span.End == token.Span.End &&
                !invocation.ArgumentList.OpenParenToken.IsMissing) == true;
        var replacementSpan = forceInsertionAtCaret
            ? new TextSpan(position, 0)
            : token.Span;
        bool ShouldOfferSelfCompletion()
        {
            if (semanticContext is not null && token.Kind == SyntaxKind.None)
                return true;

            if (token.IsKind(SyntaxKind.IdentifierToken))
                return true;

            if (token.Parent is IdentifierNameSyntax { Identifier.IsMissing: false })
                return true;

            if (token.GetAncestor<BaseMethodDeclarationSyntax>() is not null ||
                token.GetAncestor<ConstructorDeclarationSyntax>() is not null)
            {
                return true;
            }

            return token.GetAncestor<BlockStatementSyntax>() is not null
                || token.GetAncestor<BlockSyntax>() is not null;
        }

        string GetSelfCompletionPrefix()
        {
            if (forceInsertionAtCaret)
                return string.Empty;

            if (token.IsKind(SyntaxKind.IdentifierToken))
                return token.ValueText;

            if (token.Parent is IdentifierNameSyntax { Identifier: { IsMissing: false } identifier })
                return identifier.ValueText;

            return string.Empty;
        }

        TextSpan GetSelfReplacementSpan()
        {
            if (token.IsKind(SyntaxKind.IdentifierToken))
                return replacementSpan;

            if (token.Parent is IdentifierNameSyntax { Identifier: { IsMissing: false } identifier })
                return identifier.Span;

            return new TextSpan(position, 0);
        }

        string GetCompletionPrefix(SyntaxToken identifier) => GetPrefix(identifier, position);

        (string displayText, string insertionText, string dedupKey) CreateCompletionParts(Symbol symbol)
            => CompletionText.CreateParts(symbol, model.SyntaxTree.Options.EnableCharKeyword, hasExistingArgumentList);

        static SyntaxToken? GetImportCompletionNameToken(NameSyntax name)
            => name switch
            {
                SimpleNameSyntax simpleName => simpleName.Identifier,
                WildcardNameSyntax wildcardName => wildcardName.StartToken,
                _ => null
            };

        static TextSpan GetImportCompletionReplacementSpan(SyntaxToken token, int position)
            => token.IsMissing
                ? new TextSpan(position, 0)
                : token.Span;

        static bool IsAtImportCompletionName(QualifiedNameSyntax qualified, SyntaxToken token, int position)
            => position >= token.Position ||
               (token.IsMissing && position >= qualified.DotToken.Span.End);

        bool IsImportLineCompletionContext(SyntaxNode node)
        {
            var text = sourceText.ToString();
            var start = Math.Clamp(node.Span.Start, 0, text.Length);
            var lineStart = start;

            while (lineStart > 0)
            {
                var ch = text[lineStart - 1];
                if (ch is '\r' or '\n')
                    break;

                lineStart--;
            }

            var prefix = text.Substring(lineStart, start - lineStart).TrimStart();
            return prefix.StartsWith("import ", StringComparison.Ordinal) ||
                   string.Equals(prefix, "import", StringComparison.Ordinal);
        }

        (Symbol? Symbol, TypeSymbol? Type) ResolveReceiver(ExpressionSyntax expression)
        {
            var symbol = TryGetPreferredSymbolInfo(expression, out var symbolInfo)
                ? symbolInfo.Symbol?.UnderlyingSymbol
                : null;

            if (expression is InvocationExpressionSyntax &&
                symbol is MethodSymbol invokedMethod)
            {
                return (symbol, invokedMethod.ReturnType);
            }

            if (symbol is null &&
                expression is IdentifierNameSyntax receiverIdentifier &&
                TryLookupValueSymbolByName(receiverIdentifier.Identifier.ValueText) is { } visibleSymbol)
            {
                symbol = visibleSymbol;
            }

            var type = expression is NameOfExpressionSyntax
                ? GetContextualType(expression)
                : null;
            if (type is not null && type.TypeKind != TypeKind.Error)
                return (symbol, type);

            type = GetTypeFromSymbol(symbol);
            if (type is not null && type.TypeKind != TypeKind.Error)
                return (symbol, type);

            if (TryGetNullableSuppressionReceiverType(expression, out var suppressedReceiverType))
                return (symbol, suppressedReceiverType);

            var binderSymbol = GetContextualBinder(expression).BindSymbol(expression).Symbol?.UnderlyingSymbol;
            if (binderSymbol is not null)
            {
                symbol = binderSymbol;
                type = GetTypeFromSymbol(symbol);
                if (type is not null && type.TypeKind != TypeKind.Error)
                    return (symbol, type);
            }

            type = GetContextualType(expression);
            if ((type is null || type.TypeKind == TypeKind.Error) &&
                TryGetNullableSuppressionReceiverType(expression, out suppressedReceiverType))
            {
                type = suppressedReceiverType;
            }

            return (symbol, type);
        }

        bool TryGetNullableSuppressionReceiverType(
            ExpressionSyntax expression,
            [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? receiverType)
        {
            receiverType = null;
            if (expression is not PostfixOperatorExpressionSyntax
                {
                    Kind: SyntaxKind.SuppressNullableWarningExpression
                } suppression)
            {
                return false;
            }

            // The semantic result also covers carrier unwrap, whose payload can
            // have entirely different members from the carrier itself.
            if (IsInSemanticModel(suppression))
            {
                var unwrapped = model.GetTypeInfo(suppression).Type;
                if (unwrapped is { TypeKind: not TypeKind.Error })
                {
                    receiverType = unwrapped;
                    return true;
                }
            }

            TypeSymbol? operandType = null;
            if (suppression.Expression is DefaultExpressionSyntax &&
                TryGetTargetTypedDefaultSuppressionReceiverType(suppression, out var defaultTargetType))
            {
                operandType = defaultTargetType.GetDefaultValueType();
            }
            else
            {
                var operandInfo = IsInSemanticModel(suppression.Expression)
                    ? model.GetTypeInfo(suppression.Expression)
                    : default;
                operandType = operandInfo.Type ?? operandInfo.ConvertedType;
            }

            if (operandType is null || operandType.TypeKind == TypeKind.Error)
                return false;

            receiverType = operandType.GetNonNullableType();
            return receiverType.TypeKind != TypeKind.Error;
        }

        bool TryGetTargetTypedDefaultSuppressionReceiverType(
            PostfixOperatorExpressionSyntax suppression,
            [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? targetType)
        {
            targetType = null;
            if (suppression.Parent is not MemberAccessExpressionSyntax memberAccess ||
                !IsSameSyntaxNode(memberAccess.Expression, suppression))
            {
                return false;
            }

            var context = memberAccess.Parent;
            if (context is ReturnStatementSyntax returnStatement &&
                returnStatement.Expression is { } returnExpression &&
                IsSameSyntaxNode(returnExpression, memberAccess))
            {
                targetType = TryGetContainingReturnType(returnStatement);
                return targetType is not null && targetType.TypeKind != TypeKind.Error;
            }

            if (context is ReturnExpressionSyntax returnExpressionSyntax &&
                IsSameSyntaxNode(returnExpressionSyntax.Expression, memberAccess))
            {
                targetType = TryGetContainingReturnType(returnExpressionSyntax);
                return targetType is not null && targetType.TypeKind != TypeKind.Error;
            }

            return false;
        }

        TypeSymbol? TryGetContainingReturnType(SyntaxNode node)
        {
            foreach (var ancestor in node.Ancestors())
            {
                switch (ancestor)
                {
                    case BaseMethodDeclarationSyntax methodDeclaration
                        when model.GetDeclaredSymbol(methodDeclaration) is MethodSymbol method:
                        return method.ReturnType;

                    case FunctionStatementSyntax functionStatement
                        when model.GetDeclaredSymbol(functionStatement) is MethodSymbol function:
                        return function.ReturnType;

                    case AccessorDeclarationSyntax accessor
                        when model.GetDeclaredSymbol(accessor) is MethodSymbol accessorMethod:
                        return accessorMethod.ReturnType;
                }
            }

            return null;
        }

        static bool IsSameSyntaxNode(SyntaxNode left, SyntaxNode right)
            => left.Kind == right.Kind &&
               left.Span == right.Span &&
               ReferenceEquals(left.SyntaxTree, right.SyntaxTree);

        static bool NeedsReceiverFallback(Symbol? symbol, TypeSymbol? type)
        {
            if (symbol is null)
                return true;

            if (symbol.Kind is SymbolKind.Error or SymbolKind.ErrorType)
                return true;

            if (type is null)
                return true;

            return type.TypeKind == TypeKind.Error;
        }

        IEnumerable<Symbol> GetTypeAccessMembers(TypeSymbol typeAccessSymbol)
        {
            if (typeAccessSymbol is NamedTypeSymbol namedType)
            {
                var staticMembers = namedType.GetMembers().Where(m =>
                    IsTypeCompletionMember(m) &&
                    IsAccessible(m) &&
                    !(model.Compilation.Options.FrameworkProjectionMode == FrameworkProjectionMode.Standard &&
                      FrameworkProjectionCatalog.TryGetStandard(namedType, m.Name, out var descriptor) &&
                      model.Compilation.GetTypeByMetadataName(descriptor.ProjectedContainer) is { } projectedContainer &&
                      projectedContainer.GetMembers(m.Name).OfType<MethodSymbol>().Any()));
                if (model.Compilation.Options.FrameworkProjectionMode == FrameworkProjectionMode.Standard)
                    staticMembers = staticMembers.Concat(FrameworkProjectionCatalog.GetStandardMethods(model.Compilation, namedType));
                return namedType is UnionSymbol union
                    ? staticMembers.Concat(union.Variants.Where(IsAccessible))
                    : staticMembers;
            }

            if (typeAccessSymbol is not TypeParameterSymbol typeParameter)
                return Array.Empty<Symbol>();

            binder.EnsureTypeParameterConstraintTypesResolved(ImmutableArray.Create(typeParameter));

            var members = new List<Symbol>();
            var seen = new HashSet<Symbol>(SymbolEqualityComparer.Default);
            var visitedTypeParameters = new HashSet<TypeParameterSymbol>(SymbolEqualityComparer.Default);

            void AddConstraintMembers(TypeSymbol constraintType)
            {
                if (constraintType is NamedTypeSymbol namedConstraint)
                {
                    foreach (var member in namedConstraint.GetMembers())
                    {
                        if (!member.IsStatic || !IsAccessible(member) || !seen.Add(member))
                            continue;

                        members.Add(member);
                    }

                    return;
                }

                if (constraintType is TypeParameterSymbol nestedTypeParameter &&
                    visitedTypeParameters.Add(nestedTypeParameter))
                {
                    foreach (var nestedConstraint in nestedTypeParameter.ConstraintTypes)
                        AddConstraintMembers(nestedConstraint);
                }
            }

            visitedTypeParameters.Add(typeParameter);
            foreach (var constraintType in typeParameter.ConstraintTypes)
                AddConstraintMembers(constraintType);

            return members;
        }

        IEnumerable<Symbol> GetNamespaceCompletionMembers(NamespaceSymbol namespaceSymbol)
        {
            var includeNamespaceMembers = model.Compilation.Options.AllowNamespaceMembers &&
                                          model.Compilation.Options.AllowNamespaceMemberImports;

            return namespaceSymbol.GetMembers()
                .Concat(model.Compilation.GetNamespaceMembers(namespaceSymbol, includeNamespaceMembers))
                .Where(IsAccessible);
        }

        void AddCompletionItem(Symbol symbol, TextSpan replacementSpan)
        {
            if (symbol is MethodSymbol method && IsSuppressedCompletionMethod(method))
                return;

            var (displayText, insertText, dedupKey) = CreateCompletionParts(symbol);
            var cursorOffset = GetDefaultCursorOffset(symbol, insertText);

            if (!seen.Add(dedupKey))
                return;

            completions.Add(new CompletionItem(
                DisplayText: displayText,
                InsertionText: insertText,
                ReplacementSpan: replacementSpan,
                CursorOffset: cursorOffset,
                Description: SafeToDisplayString(symbol),
                Symbol: symbol
            ));
        }

        NamespaceOrTypeSymbol? TryResolveAttributeCompletionReceiver(NameSyntax name)
        {
            var metadataName = name.ToString();
            if (model.Compilation.SymbolLookup.GetNamespace(metadataName) is { } namespaceSymbol)
                return namespaceSymbol;

            if (TryResolveNamespaceOrType(name) is { } resolved)
                return resolved;

            return model.Compilation.SymbolLookup.GetTypeByMetadataNameSourceFirst(metadataName);
        }

        void AddWildcardImportCompletion(string prefix, TextSpan replacementSpan)
        {
            if (!NameMatchesPrefix("*", prefix))
                return;

            completions.Add(new CompletionItem(
                DisplayText: "*",
                InsertionText: "*",
                ReplacementSpan: replacementSpan,
                Description: "Import all accessible members"));
        }

        void AddImportDirectiveMemberCompletions(NamespaceOrTypeSymbol nsOrType, string prefix, TextSpan replacementSpan)
        {
            AddWildcardImportCompletion(prefix, replacementSpan);

            var members = nsOrType is NamespaceSymbol importNamespace
                ? GetNamespaceCompletionMembers(importNamespace)
                : nsOrType.GetMembers()
                    .Where(IsAccessible)
                    .Where(IsImportDirectiveTypeMemberCompletion);

            foreach (var member in members
                .Where(m => NameMatchesPrefix(m.Name, prefix)))
            {
                var (displayText, insertText, dedupKey) = CreateCompletionParts(member);
                var cursorOffset = member is TypeSymbol ? insertText.Length : (int?)null;

                if (seen.Add(dedupKey))
                {
                    completions.Add(new CompletionItem(
                        DisplayText: displayText,
                        InsertionText: insertText,
                        ReplacementSpan: replacementSpan,
                        CursorOffset: cursorOffset,
                        Description: SafeToDisplayString(member),
                        Symbol: member
                    ));
                }
            }
        }

        void AddExtensionMemberCompletions(
            TypeSymbol receiverType,
            string prefix,
            TextSpan replacementSpan,
            ExtensionMemberKinds kinds)
        {
            ExtensionMemberLookupResult extensionMembers;
            try
            {
                model.Compilation.EnsureSetup();
                extensionMembers = model.LookupApplicableExtensionMembers(
                    receiverType,
                    token.Parent,
                    string.IsNullOrEmpty(prefix) ? null : prefix,
                    includePartialMatches: !string.IsNullOrEmpty(prefix),
                    kinds: kinds);
            }
            catch
            {
                // Extension members are an enrichment over ordinary member access
                // completions. Metadata lookup or an incomplete project snapshot
                // must not collapse the whole member list into keyword fallback.
                return;
            }

            if (kinds.HasFlag(ExtensionMemberKinds.InstanceMethods))
            {
                foreach (var method in extensionMembers.InstanceMethods)
                {
                    if (!IsAccessible(method) ||
                        !ShouldIncludeExtensionMethod(method, prefix) ||
                        !NameMatchesPrefix(method.Name, prefix))
                    {
                        continue;
                    }

                    AddCompletionItem(method, replacementSpan);
                }
            }

            if (kinds.HasFlag(ExtensionMemberKinds.InstanceProperties))
            {
                foreach (var property in extensionMembers.InstanceProperties)
                {
                    if (!IsAccessible(property) || !NameMatchesPrefix(property.Name, prefix))
                        continue;

                    AddCompletionItem(property, replacementSpan);
                }
            }

            if (kinds.HasFlag(ExtensionMemberKinds.StaticMethods))
            {
                foreach (var method in extensionMembers.StaticMethods)
                {
                    if (!IsAccessible(method) || !NameMatchesPrefix(method.Name, prefix))
                        continue;

                    AddCompletionItem(method, replacementSpan);
                }
            }

            if (kinds.HasFlag(ExtensionMemberKinds.StaticProperties))
            {
                foreach (var property in extensionMembers.StaticProperties)
                {
                    if (!IsAccessible(property) || !NameMatchesPrefix(property.Name, prefix))
                        continue;

                    AddCompletionItem(property, replacementSpan);
                }
            }
        }

        static bool ContainsTypeParameter(TypeSymbol type)
        {
            type = type.UnwrapLiteralType() ?? type;

            return type switch
            {
                TypeParameterSymbol => true,
                NamedTypeSymbol named => named.TypeArguments.Any(ContainsTypeParameter),
                ArrayTypeSymbol array => ContainsTypeParameter(array.ElementType),
                PointerTypeSymbol pointer => ContainsTypeParameter(pointer.PointedAtType),
                AddressTypeSymbol address => ContainsTypeParameter(address.ReferencedType),
                _ => false
            };
        }

        bool CanPipeReceiverConvertTo(TypeSymbol receiverType, TypeSymbol targetType)
        {
            receiverType = receiverType.UnwrapLiteralType() ?? receiverType;
            targetType = targetType.UnwrapLiteralType() ?? targetType;

            if (receiverType.TypeKind == TypeKind.Error || targetType.TypeKind == TypeKind.Error)
                return false;

            var conversion = model.Compilation.ClassifyConversion(receiverType, targetType);
            if (conversion.Exists && conversion.IsImplicit)
                return true;

            // Generic pipe targets often use a type parameter in the first
            // parameter position; full method inference happens during binding.
            return ContainsTypeParameter(targetType);
        }

        bool IsPipeCompatibleFunctionTarget(MethodSymbol method, TypeSymbol receiverType)
        {
            if (IsSuppressedCompletionMethod(method) ||
                method.IsExtensionMethod ||
                method.Parameters.IsDefaultOrEmpty ||
                method.Parameters[0].RefKind is RefKind.Out or RefKind.Ref)
            {
                return false;
            }

            return CanPipeReceiverConvertTo(receiverType, method.Parameters[0].Type);
        }

        bool IsPipeCompatiblePropertyTarget(PropertySymbol property, TypeSymbol receiverType)
            => property is { IsMutable: true, IsIndexer: false } &&
               CanPipeReceiverConvertTo(receiverType, property.Type);

        bool TryGetPipeTargetCompletionContext(
            SyntaxToken currentToken,
            out InfixOperatorExpressionSyntax pipeExpression,
            out string prefix,
            out TextSpan targetSpan)
        {
            pipeExpression = null!;
            prefix = string.Empty;
            targetSpan = default;

            if (currentToken.IsKind(SyntaxKind.PipeToken) &&
                currentToken.Parent is InfixOperatorExpressionSyntax pipeFromOperator &&
                pipeFromOperator.OperatorToken == currentToken &&
                position >= currentToken.Span.End)
            {
                pipeExpression = pipeFromOperator;
                targetSpan = new TextSpan(position, 0);
                return true;
            }

            if (currentToken.Parent is not IdentifierNameSyntax identifier)
                return false;

            var candidate = identifier
                .Ancestors()
                .OfType<InfixOperatorExpressionSyntax>()
                .FirstOrDefault(pipe =>
                    pipe.OperatorToken.Kind == SyntaxKind.PipeToken &&
                    position >= pipe.OperatorToken.Span.End &&
                    pipe.Right.Span.Start <= identifier.Span.Start &&
                    identifier.Span.End <= Math.Max(pipe.Right.Span.End, identifier.Span.End));

            if (candidate is null)
                return false;

            var isPipeTargetName =
                candidate.Right is IdentifierNameSyntax rightIdentifier &&
                rightIdentifier.Identifier.Span == identifier.Identifier.Span;

            if (!isPipeTargetName &&
                candidate.Right is InvocationExpressionSyntax { Expression: IdentifierNameSyntax invocationIdentifier } &&
                invocationIdentifier.Identifier.Span == identifier.Identifier.Span)
            {
                isPipeTargetName = true;
            }

            if (!isPipeTargetName)
                return false;

            pipeExpression = candidate;
            prefix = identifier.Identifier.ValueText;
            targetSpan = identifier.Identifier.Span;
            return true;
        }

        void AddPipeTargetCompletions(TypeSymbol receiverType, string prefix, TextSpan targetSpan)
        {
            receiverType = receiverType.UnwrapLiteralType() ?? receiverType;
            model.Compilation.EnsureSetup();

            void AddPipeTargetIfApplicable(Symbol symbol)
            {
                if (!IsAccessible(symbol) || !NameMatchesPrefix(symbol.Name, prefix))
                    return;

                switch (symbol)
                {
                    case MethodSymbol method when IsPipeCompatibleFunctionTarget(method, receiverType):
                        AddCompletionItem(method, targetSpan);
                        break;

                    case PropertySymbol property when IsPipeCompatiblePropertyTarget(property, receiverType):
                        AddCompletionItem(property, targetSpan);
                        break;
                }
            }

            NamespaceSymbol GetCurrentNamespace()
            {
                if (token.GetAncestor<NamespaceDeclarationSyntax>() is { } namespaceDeclaration &&
                    model.GetDeclaredSymbol(namespaceDeclaration) is NamespaceSymbol namespaceSymbol)
                {
                    return namespaceSymbol;
                }

                return model.Compilation.GlobalNamespace;
            }

            var contextNode = semanticContext ?? token.Parent ?? model.SyntaxTree.GetRoot();
            foreach (var symbol in model.GetVisibleValueSymbols(contextNode))
                AddPipeTargetIfApplicable(symbol);

            foreach (var symbol in binder.LookupAvailableSymbols())
                AddPipeTargetIfApplicable(symbol);

            foreach (var symbol in GetNamespaceCompletionMembers(GetCurrentNamespace()))
                AddPipeTargetIfApplicable(symbol);

            AddExtensionMemberCompletions(
                receiverType,
                prefix,
                targetSpan,
                ExtensionMemberKinds.InstanceMethods);
        }

        TypeSymbol? GetAnnotatedTarget(TypeSyntax annotation)
        {
            if (ValueCompletion.HasNullAlternative(annotation))
                return model.Compilation.NullTypeSymbol;

            return model.GetTypeInfo(annotation).Type ?? (TryGetPreferredSymbolInfo(annotation, out var symbolInfo)
                ? symbolInfo.Symbol?.UnderlyingSymbol as TypeSymbol
                : null);
        }

        TypeSymbol? TryGetValueTargetType(SyntaxToken currentToken)
        {
            if (currentToken.GetAncestor<EqualsValueClauseSyntax>() is { } clause)
            {
                if (position < clause.EqualsToken.Span.End || clause.Parent is not { } declaration)
                    return null;

                if (ValueCompletion.GetAnnotation(declaration) is { } annotation)
                    return GetAnnotatedTarget(annotation);

                return declaration is VariableDeclaratorSyntax or PropertyDeclarationSyntax or EventDeclarationSyntax
                    or IndexerDeclarationSyntax or ParameterSyntax or EnumMemberDeclarationSyntax
                    ? GetTypeFromSymbol(model.GetDeclaredSymbol(declaration))
                    : null;
            }

            if (ValueCompletion.GetAssignmentLeft(currentToken, position) is not { } left)
                return null;

            var symbol = TryGetPreferredSymbolInfo(left, out var info)
                ? info.Symbol?.UnderlyingSymbol
                : TryResolveReceiverSymbol(left);
            if (symbol is not null)
            {
                foreach (var reference in symbol.DeclaringSyntaxReferences)
                {
                    if (ValueCompletion.GetAnnotation(reference.GetSyntax()) is { } typeSyntax &&
                        GetAnnotatedTarget(typeSyntax) is { } target)
                        return target;
                }
            }

            return GetTypeFromSymbol(symbol) ?? GetContextualType(left);
        }

        TypeSymbol? TryGetAttributeArgumentTargetType(MemberBindingExpressionSyntax memberBinding)
        {
            var argument = memberBinding.GetAncestor<ArgumentSyntax>();
            var attribute = argument?.GetAncestor<AttributeSyntax>();
            if (argument is null || attribute is null)
                return null;

            var position = AttributeArgumentTargets.GetPosition(attribute, argument);
            if (position < 0 || TryResolveAttributeType(attribute) is not { } attributeType)
                return null;

            var targets = AttributeArgumentTargets.Resolve(attributeType, position);
            return targets.Target ?? targets.EnumTarget;
        }

        NamedTypeSymbol? TryResolveAttributeType(AttributeSyntax attribute)
        {
            if (attribute.Name is NameSyntax name &&
                TryResolveNamespaceOrType(name) is NamedTypeSymbol namedType &&
                AttributeCompletion.IsAttributeType(namedType))
            {
                return namedType;
            }

            var attributeName = attribute.Name.ToString();
            if (!attributeName.EndsWith("Attribute", StringComparison.Ordinal))
                attributeName += "Attribute";

            return binder.LookupType(attributeName) as NamedTypeSymbol
                ?? model.Compilation.GetTypeByMetadataName(attributeName) as NamedTypeSymbol;
        }

        bool TryAddPropertyPatternMemberCompletions()
        {
            var propertyPattern = token.GetAncestor<PropertyPatternSyntax>();
            if (propertyPattern is null ||
                position < propertyPattern.PropertyPatternClause.OpenBraceToken.Span.End ||
                position > propertyPattern.PropertyPatternClause.CloseBraceToken.Span.Start)
            {
                return false;
            }

            TypeSymbol? receiverType = propertyPattern.Type is not null
                ? model.GetTypeInfo(propertyPattern.Type).Type
                : TryGetPropertyPatternInputType(propertyPattern);
            if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
                return false;

            var activeSubpattern = propertyPattern.PropertyPatternClause.Properties
                .FirstOrDefault(property =>
                    position >= property.Span.Start &&
                    position <= Math.Max(property.Pattern.Span.Start, property.NameColon.ColonToken.Span.End));

            var prefix = string.Empty;
            var targetSpan = new TextSpan(position, 0);

            if (activeSubpattern is not null)
            {
                var segments = activeSubpattern.MemberPath
                    .Concat([activeSubpattern.NameColon.Name])
                    .ToImmutableArray();
                var activeSegmentIndex = segments.Length - 1;

                for (var i = 0; i < segments.Length; i++)
                {
                    var identifier = segments[i].Identifier;
                    if (identifier.IsMissing || position <= identifier.Span.End)
                    {
                        activeSegmentIndex = i;
                        break;
                    }
                }

                for (var i = 0; i < activeSegmentIndex; i++)
                {
                    var segmentName = segments[i].Identifier.ValueText;
                    var member = GetReadablePropertyPatternMembers(receiverType)
                        .FirstOrDefault(candidate => string.Equals(candidate.Name, segmentName, StringComparison.Ordinal));
                    receiverType = member switch
                    {
                        PropertySymbol property => property.Type,
                        FieldSymbol field => field.Type,
                        _ => null
                    };

                    if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
                        return true;
                }

                var activeIdentifier = segments[activeSegmentIndex].Identifier;
                if (!activeIdentifier.IsMissing)
                {
                    prefix = activeIdentifier.ValueText;
                    targetSpan = activeIdentifier.Span;
                }
            }

            foreach (var member in GetReadablePropertyPatternMembers(receiverType))
            {
                if (!NameMatchesPrefix(member.Name, prefix))
                    continue;

                AddCompletionItem(member, targetSpan);
            }

            return true;
        }

        TypeSymbol? TryGetPropertyPatternInputType(PropertyPatternSyntax propertyPattern)
        {
            ExpressionSyntax? expression = propertyPattern.GetAncestor<IsPatternExpressionSyntax>()?.Expression
                ?? propertyPattern.GetAncestor<IfPatternStatementSyntax>()?.Expression
                ?? propertyPattern.GetAncestor<IfPatternExpressionSyntax>()?.Value
                ?? propertyPattern.GetAncestor<WhilePatternStatementSyntax>()?.Expression
                ?? propertyPattern.GetAncestor<MatchExpressionSyntax>()?.Expression
                ?? propertyPattern.GetAncestor<PostfixMatchExpressionSyntax>()?.Expression
                ?? propertyPattern.GetAncestor<MatchStatementSyntax>()?.Expression;

            return expression is null ? null : model.GetTypeInfo(expression).Type;
        }

        IEnumerable<Symbol> GetReadablePropertyPatternMembers(TypeSymbol type)
            => GetInstanceMembersIncludingBase(UnwrapAliases(type).GetNonNullableType(), forPattern: true)
                .Where(IsAccessible);

        if (TryAddPropertyPatternMemberCompletions())
            return completions;

        var tokenTarget = TryGetValueTargetType(token);
        var valueTarget = tokenTarget;
        if (valueTarget is null && token.SyntaxTree is { } valueTree && token.Span.Start > 0)
        {
            var previousToken = valueTree.GetRoot().FindToken(token.Span.Start - 1);
            if (previousToken != token)
                valueTarget = TryGetValueTargetType(previousToken);
        }

        if (ValueCompletion.GetLiteralItem(valueTarget, position) is { } literalItem && seen.Add(literalItem.DisplayText))
        {
            completions.Add(literalItem);
            return completions;
        }

        TypeSymbol? TryGetTargetTypedMemberCompletionType(MemberBindingExpressionSyntax memberBinding)
        {
            var identifier = memberBinding.Name.Identifier;
            var target = identifier == token ? tokenTarget : TryGetValueTargetType(identifier);
            return target ?? TryGetAttributeArgumentTargetType(memberBinding);
        }

        var targetTypedMemberBinding = token.GetAncestor<MemberBindingExpressionSyntax>();
        if (targetTypedMemberBinding is not null &&
            (!forceInsertionAtCaret || targetTypedMemberBinding.Name.Identifier.IsMissing) &&
            targetTypedMemberBinding.Parent is not ConditionalAccessExpressionSyntax &&
            position >= targetTypedMemberBinding.OperatorToken.Span.End &&
            TryGetTargetTypedMemberCompletionType(targetTypedMemberBinding) is NamedTypeSymbol { TypeKind: TypeKind.Enum } targetEnum)
        {
            var hasNameAtCaret = !targetTypedMemberBinding.Name.Identifier.IsMissing &&
                position > targetTypedMemberBinding.Name.Identifier.Span.Start;
            var prefix = hasNameAtCaret
                ? GetCompletionPrefix(targetTypedMemberBinding.Name.Identifier)
                : string.Empty;
            var nameSpan = hasNameAtCaret
                ? targetTypedMemberBinding.Name.Identifier.Span
                : new TextSpan(position, 0);

            foreach (var field in targetEnum.GetMembers()
                .OfType<FieldSymbol>()
                .Where(field => field.IsConst && NameMatchesPrefix(field.Name, prefix)))
            {
                AddCompletionItem(field, nameSpan);
            }

            return completions;
        }

        if (TryGetPipeTargetCompletionContext(token, out var pipeExpression, out var pipePrefix, out var pipeTargetSpan))
        {
            if (TryGetExpressionType(pipeExpression.Left) is { TypeKind: not TypeKind.Error } pipeReceiverType)
                AddPipeTargetCompletions(pipeReceiverType, pipePrefix, pipeTargetSpan);

            return completions;
        }

        var importDirective = token.GetAncestor<ImportDirectiveSyntax>();
        if (importDirective is not null)
        {
            var qualified = token.GetAncestor<QualifiedNameSyntax>();
            if (qualified is not null && GetImportCompletionNameToken(qualified.Right) is { } importNameToken)
            {
                if (IsAtImportCompletionName(qualified, importNameToken, position))
                {
                    var symbol = TryResolveImportNamespaceOrType(qualified.Left);
                    if (symbol is NamespaceOrTypeSymbol nsOrType)
                    {
                        var prefix = GetCompletionPrefix(importNameToken);
                        var nameSpan = GetImportCompletionReplacementSpan(importNameToken, position);
                        AddImportDirectiveMemberCompletions(nsOrType, prefix, nameSpan);
                    }
                    return completions;
                }
            }

            if (token.Parent is IdentifierNameSyntax { Parent: ImportDirectiveSyntax })
            {
                foreach (var symbol in binder.LookupAvailableSymbols())
                {
                    if (symbol is NamespaceOrTypeSymbol nsOrType &&
                        NameMatchesPrefix(nsOrType.Name, tokenValueText))
                    {
                        var (displayText, insertText, dedupKey) = CreateCompletionParts(nsOrType);
                        var cursorOffset = nsOrType is TypeSymbol ? insertText.Length : (int?)null;

                        if (seen.Add(dedupKey))
                        {
                            completions.Add(new CompletionItem(
                                DisplayText: displayText,
                                InsertionText: insertText,
                                ReplacementSpan: replacementSpan,
                                CursorOffset: cursorOffset,
                                Description: SafeToDisplayString(nsOrType),
                                Symbol: nsOrType
                            ));
                        }
                    }
                }
                return completions;
            }
        }

        var aliasDirective = token.GetAncestor<AliasDirectiveSyntax>();
        if (aliasDirective is not null)
        {
            var qualified = token.GetAncestor<QualifiedNameSyntax>();
            if (qualified is not null && qualified.Right is SimpleNameSyntax aliasSimple)
            {
                var nameToken = aliasSimple.Identifier;
                if (position >= nameToken.Position)
                {
                    var symbol = TryResolveImportNamespaceOrType(qualified.Left);
                    if (symbol is NamespaceOrTypeSymbol nsOrType)
                    {
                        var prefix = nameToken.ValueText;
                        var nameSpan = nameToken.Span;
                        var aliasMembers = nsOrType is NamespaceSymbol aliasNamespace
                            ? GetNamespaceCompletionMembers(aliasNamespace)
                            : nsOrType.GetMembers().Where(IsAccessible);
                        foreach (var member in aliasMembers
                            .Where(m => NameMatchesPrefix(m.Name, prefix)))
                        {
                            var (displayText, insertText, dedupKey) = CreateCompletionParts(member);
                            var cursorOffset = member is TypeSymbol ? insertText.Length : GetDefaultCursorOffset(member, insertText);

                            if (seen.Add(dedupKey))
                            {
                                completions.Add(new CompletionItem(
                                    DisplayText: displayText,
                                    InsertionText: insertText,
                                    ReplacementSpan: nameSpan,
                                    CursorOffset: cursorOffset,
                                    Description: SafeToDisplayString(member),
                                    Symbol: member
                                ));
                            }
                        }
                    }
                    return completions;
                }
            }

            if (token.Parent is IdentifierNameSyntax { Parent: AliasDirectiveSyntax })
            {
                foreach (var symbol in binder.LookupAvailableSymbols())
                {
                    if (!NameMatchesPrefix(symbol.Name, tokenValueText))
                        continue;

                    var (displayText, insertText, dedupKey) = CreateCompletionParts(symbol);
                    var cursorOffset = GetDefaultCursorOffset(symbol, insertText);

                    if (seen.Add(dedupKey))
                    {
                        completions.Add(new CompletionItem(
                            DisplayText: displayText,
                            InsertionText: insertText,
                            ReplacementSpan: replacementSpan,
                            CursorOffset: cursorOffset,
                            Description: SafeToDisplayString(symbol),
                            Symbol: symbol
                        ));
                    }
                }
                return completions;
            }

            if (token.IsKind(SyntaxKind.EqualsToken))
            {
                var span = new TextSpan(position, 0);
                foreach (var symbol in binder.LookupAvailableSymbols())
                {
                    var (displayText, insertText, dedupKey) = CreateCompletionParts(symbol);
                    var cursorOffset = GetDefaultCursorOffset(symbol, insertText);

                    if (seen.Add(dedupKey))
                    {
                        completions.Add(new CompletionItem(
                            DisplayText: displayText,
                            InsertionText: insertText,
                            ReplacementSpan: span,
                            CursorOffset: cursorOffset,
                            Description: SafeToDisplayString(symbol),
                            Symbol: symbol
                        ));
                    }
                }
                return completions;
            }
        }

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
            var identifier = gotoStatement.Identifier;
            var prefix = identifier.IsMissing ? string.Empty : identifier.ValueText;
            var replacement = identifier.IsMissing
                ? new TextSpan(position, 0)
                : identifier.Span;

            foreach (var label in EnumerateVisibleLabelNames(gotoStatement))
            {
                if (string.IsNullOrEmpty(label))
                    continue;

                if (!string.IsNullOrEmpty(prefix) &&
                    !NameMatchesPrefix(label, prefix))
                {
                    continue;
                }

                if (seen.Add(label))
                {
                    completions.Add(new CompletionItem(
                        DisplayText: label,
                        InsertionText: label,
                        ReplacementSpan: replacement,
                        CursorOffset: label.Length,
                        Description: label));
                }
            }

            foreach (var symbol in binder.LookupAvailableSymbols())
            {
                if (symbol is not LabelSymbol label)
                    continue;

                if (string.IsNullOrEmpty(label.Name))
                    continue;

                if (!string.IsNullOrEmpty(prefix) &&
                    !NameMatchesPrefix(label.Name, prefix))
                {
                    continue;
                }

                var (displayText, insertText, dedupKey) = CreateCompletionParts(label);
                if (seen.Add(dedupKey))
                {

                    completions.Add(new CompletionItem(
                        DisplayText: displayText,
                        InsertionText: insertText,
                        ReplacementSpan: replacement,
                        CursorOffset: insertText.Length,
                        Description: SafeToDisplayString(label),
                        Symbol: label));
                }
            }

            return completions;
        }

        static IEnumerable<string> EnumerateVisibleLabelNames(GotoStatementSyntax gotoStatement)
        {
            var scope = gotoStatement.Ancestors()
                .FirstOrDefault(static ancestor => ancestor is BlockStatementSyntax or CompilationUnitSyntax);
            if (scope is null)
                yield break;

            foreach (var label in scope.DescendantNodes()
                         .OfType<LabeledStatementSyntax>())
            {
                var name = label.Identifier.ValueText;
                if (!string.IsNullOrWhiteSpace(name))
                    yield return name;
            }
        }

        if (token.GetAncestor<AttributeSyntax>() is { } attribute &&
            AttributeCompletion.Create(attribute, position, tokenValueText, replacementSpan) is { } site)
        {
            IEnumerable<Symbol> candidates = site.Receiver is null
                ? binder.LookupAvailableSymbols().OfType<NamedTypeSymbol>().Where(IsAccessible)
                : TryResolveAttributeCompletionReceiver(site.Receiver) switch
                {
                    NamespaceSymbol ns => GetNamespaceCompletionMembers(ns),
                    { } receiver => receiver.GetMembers().Where(IsAccessible),
                    null => []
                };

            site.AddItems(candidates, model.SyntaxTree.Options.EnableCharKeyword, seen, completions);
            return completions;
        }

        // Conditional member access: value?.Member
        var memberBinding = token.GetAncestor<MemberBindingExpressionSyntax>();
        if (memberBinding is not null &&
            (!forceInsertionAtCaret || memberBinding.Name.Identifier.IsMissing) &&
            memberBinding.Parent is ConditionalAccessExpressionSyntax conditionalAccess)
        {
            var operatorToken = memberBinding.OperatorToken;

            if (position >= operatorToken.Span.End)
            {
                var (symbol, type) = ResolveReceiver(conditionalAccess.Expression);
                IEnumerable<Symbol>? members = null;
                TypeSymbol? instanceTypeForExtensions = null;

                if (NeedsReceiverFallback(symbol, type) && conditionalAccess.Expression is IdentifierNameSyntax receiverIdentifier)
                {
                    symbol = TryResolveReceiverSymbol(receiverIdentifier);
                    type = GetTypeFromSymbol(symbol) ?? type;
                }

                // For invocation expressions, prefer the invoked method return type.
                // This avoids leaking argument/literal types into completion and
                // correctly suppresses member access on unit/void returns.
                if (conditionalAccess.Expression is InvocationExpressionSyntax &&
                    symbol is MethodSymbol invokedMethod)
                {
                    type = invokedMethod.ReturnType;
                    if (type.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
                        return completions;
                }

                if (symbol is NamespaceSymbol ns)
                {
                    members = GetNamespaceCompletionMembers(ns);
                }
                else if (conditionalAccess.Expression is SelfExpressionSyntax && GetSelfType() is { } currentSelfType)
                {
                    var completionType = ConditionalAccessBinding.LookupType(currentSelfType) ?? currentSelfType.GetNonNullableType();
                    members = GetInstanceMembersIncludingBase(completionType)
                        .Where(member => IsAccessibleOnSelf(member, completionType));
                    instanceTypeForExtensions = completionType switch
                    {
                        NamedTypeSymbol named => named,
                        ArrayTypeSymbol array => array,
                        LiteralTypeSymbol literal => literal.UnderlyingType as TypeSymbol,
                        _ => null
                    };
                }
                else if (TryGetTypeAccessSymbol(symbol, type) is { } typeAccessSymbol)
                {
                    members = GetTypeAccessMembers(typeAccessSymbol);
                }
                else if (type is TypeSymbol instanceType)
                {
                    var completionType = ConditionalAccessBinding.LookupType(instanceType) ?? instanceType.GetNonNullableType();
                    members = GetInstanceMembersIncludingBase(completionType).Where(IsAccessible);
                    instanceTypeForExtensions = completionType switch
                    {
                        NamedTypeSymbol named => named,
                        ArrayTypeSymbol array => array,
                        LiteralTypeSymbol literal => literal.UnderlyingType as TypeSymbol,
                        _ => null
                    };
                }
                if (members is not null)
                {
                    var hasNameAtCaret = !memberBinding.Name.Identifier.IsMissing &&
                        position > memberBinding.Name.Identifier.Span.Start;
                    var prefix = hasNameAtCaret
                        ? GetCompletionPrefix(memberBinding.Name.Identifier)
                        : string.Empty;
                    var nameSpan = hasNameAtCaret
                        ? memberBinding.Name.Identifier.Span
                        : new TextSpan(position, 0);

                    foreach (var member in members.Where(m => NameMatchesPrefix(m.Name, prefix)))
                        AddCompletionItem(member, nameSpan);

                    if (TryGetTypeAccessSymbol(symbol, type) is { } staticExtensionReceiver)
                        AddExtensionMemberCompletions(staticExtensionReceiver, prefix, nameSpan, ExtensionMemberKinds.StaticMethods | ExtensionMemberKinds.StaticProperties);

                    if (instanceTypeForExtensions is not null)
                        AddExtensionMemberCompletions(instanceTypeForExtensions, prefix, nameSpan, ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.InstanceProperties);

                    return completions;
                }

                // In conditional member-access context, avoid broad/global
                // completions when the receiver cannot be resolved.
                return completions;
            }
        }

        // Member access: Console.Wri
        var memberAccess = token.GetAncestor<MemberAccessExpressionSyntax>();
        if (memberAccess is not null && (!forceInsertionAtCaret || memberAccess.Name.Identifier.IsMissing))
        {
            var dotToken = memberAccess.OperatorToken;

            if (position >= dotToken.Span.End)
            {
                Symbol? symbol = null;
                TypeSymbol? type = null;
                IEnumerable<Symbol>? members = null;
                TypeSymbol? instanceTypeForExtensions = null;

                var isRecoveredImportCompletion = IsImportLineCompletionContext(memberAccess);
                if (isRecoveredImportCompletion)
                {
                    if (memberAccess.Expression is NameSyntax importReceiver &&
                        TryResolveImportNamespaceOrType(importReceiver) is { } importReceiverSymbol)
                    {
                        var hasNameAtCaret = !memberAccess.Name.Identifier.IsMissing &&
                            position > memberAccess.Name.Identifier.Span.Start;
                        var prefix = hasNameAtCaret
                            ? GetCompletionPrefix(memberAccess.Name.Identifier)
                            : string.Empty;
                        var nameSpan = hasNameAtCaret
                            ? memberAccess.Name.Identifier.Span
                            : new TextSpan(position, 0);

                        AddImportDirectiveMemberCompletions(importReceiverSymbol, prefix, nameSpan);
                    }

                    return completions;
                }

                if (memberAccess.Expression is NameSyntax nameReceiver &&
                    TryResolveNamespaceOrType(nameReceiver) is { } namespaceOrTypeReceiver)
                {
                    symbol = namespaceOrTypeReceiver;
                    type = namespaceOrTypeReceiver as TypeSymbol;
                }
                else
                {
                    (symbol, type) = ResolveReceiver(memberAccess.Expression);
                }

                if (NeedsReceiverFallback(symbol, type) && memberAccess.Expression is IdentifierNameSyntax receiverIdentifier)
                {
                    symbol = TryResolveReceiverSymbol(receiverIdentifier);
                    type = GetTypeFromSymbol(symbol) ?? type;
                }

                // For invocation expressions, prefer the invoked method return type.
                // This avoids leaking argument/literal types into completion and
                // correctly suppresses member access on unit/void returns.
                if (memberAccess.Expression is InvocationExpressionSyntax &&
                    symbol is MethodSymbol invokedMethod)
                {
                    type = invokedMethod.ReturnType;
                    if (type.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
                        return completions;
                }
                else if (memberAccess.Expression is InvocationExpressionSyntax &&
                    type?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
                {
                    return completions;
                }

                if (symbol is NamespaceSymbol ns)
                {
                    // Namespace or namespace alias: list its public members
                    members = GetNamespaceCompletionMembers(ns);
                }
                else if (memberAccess.Expression is SelfExpressionSyntax && GetSelfType() is { } currentSelfType)
                {
                    var completionType = currentSelfType.GetNonNullableType();
                    members = GetInstanceMembersIncludingBase(completionType)
                        .Where(member => IsAccessibleOnSelf(member, completionType));
                    instanceTypeForExtensions = completionType switch
                    {
                        NamedTypeSymbol named => named,
                        ArrayTypeSymbol array => array,
                        LiteralTypeSymbol literal => literal.UnderlyingType as TypeSymbol,
                        _ => null
                    };
                }
                else if (TryGetTypeAccessSymbol(symbol, type) is { } typeAccessSymbol)
                {
                    // Accessing a type-like receiver (named type or constrained type parameter):
                    // show static members.
                    members = GetTypeAccessMembers(typeAccessSymbol);
                }
                else if (type is TypeSymbol instanceType)
                {
                    var completionType = instanceType.GetNonNullableType();
                    // Accessing an instance: show instance members
                    members = GetInstanceMembersIncludingBase(completionType).Where(IsAccessible);
                    instanceTypeForExtensions = completionType switch
                    {
                        NamedTypeSymbol named => named,
                        ArrayTypeSymbol array => array,
                        LiteralTypeSymbol literal => literal.UnderlyingType as TypeSymbol,
                        _ => null
                    };
                }
                if (members is not null)
                {
                    var hasNameAtCaret = !memberAccess.Name.Identifier.IsMissing &&
                        position > memberAccess.Name.Identifier.Span.Start;
                    var prefix = hasNameAtCaret
                        ? GetCompletionPrefix(memberAccess.Name.Identifier)
                        : string.Empty;
                    var nameSpan = hasNameAtCaret
                        ? memberAccess.Name.Identifier.Span
                        : new TextSpan(position, 0);

                    foreach (var member in members.Where(m => NameMatchesPrefix(m.Name, prefix)))
                        AddCompletionItem(member, nameSpan);

                    if (TryGetTypeAccessSymbol(symbol, type) is { } staticExtensionReceiver)
                        AddExtensionMemberCompletions(staticExtensionReceiver, prefix, nameSpan, ExtensionMemberKinds.StaticMethods | ExtensionMemberKinds.StaticProperties);

                    if (instanceTypeForExtensions is not null)
                        AddExtensionMemberCompletions(instanceTypeForExtensions, prefix, nameSpan, ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.InstanceProperties);

                    return completions;
                }

                // In member-access context, avoid falling back to broad/global
                // completions when the receiver cannot be resolved.
                return completions;
            }
        }

        var qualifiedName = token.GetAncestor<QualifiedNameSyntax>();
        if (qualifiedName is not null && qualifiedName.Right is SimpleNameSyntax simple &&
            (!forceInsertionAtCaret || simple.Identifier.IsMissing))
        {
            var isImportLineCompletion = IsImportLineCompletionContext(qualifiedName);
            var symbol = (Symbol?)(isImportLineCompletion
                ? TryResolveImportNamespaceOrType(qualifiedName.Left)
                : TryResolveNamespaceOrType(qualifiedName.Left));
            var prefix = GetCompletionPrefix(simple.Identifier);
            var nameSpan = isImportLineCompletion
                ? GetImportCompletionReplacementSpan(simple.Identifier, position)
                : simple.Identifier.Span;

            if (symbol is NamespaceOrTypeSymbol nsOrType)
            {
                if (isImportLineCompletion)
                {
                    AddImportDirectiveMemberCompletions(nsOrType, prefix, nameSpan);
                    return completions;
                }

                var qualifiedMembers = nsOrType is NamespaceSymbol qualifiedNamespace
                    ? GetNamespaceCompletionMembers(qualifiedNamespace)
                    : nsOrType.GetMembers().Where(IsAccessible);
                foreach (var member in qualifiedMembers
                    .Where(m => string.IsNullOrEmpty(prefix)
                    || NameMatchesPrefix(m.Name, prefix)))
                {
                    var (displayText, insertText, dedupKey) = CreateCompletionParts(member);
                    var cursorOffset = member is TypeSymbol ? insertText.Length : GetDefaultCursorOffset(member, insertText);

                    if (seen.Add(dedupKey))
                    {
                        completions.Add(new CompletionItem(
                            DisplayText: displayText,
                            InsertionText: insertText,
                            ReplacementSpan: nameSpan,
                            CursorOffset: cursorOffset,
                            Description: SafeToDisplayString(member),
                            Symbol: member
                        ));
                    }
                }

                return completions;
            }

            if (isImportLineCompletion)
                return completions;

            var receiverType = GetTypeFromSymbol(symbol)
                ?? model.GetTypeInfo(qualifiedName.Left).Type;
            if (receiverType is TypeSymbol typeSymbolForQualified)
            {
                var members = GetInstanceMembersIncludingBase(typeSymbolForQualified)
                    .Where(IsAccessible);

                foreach (var member in members.Where(m => NameMatchesPrefix(m.Name, prefix)))
                {
                    if (member is MethodSymbol method &&
                        IsSuppressedCompletionMethod(method))
                    {
                        continue;
                    }

                    var (displayText, insertText, dedupKey) = CreateCompletionParts(member);
                    var cursorOffset = GetDefaultCursorOffset(member, insertText);

                    if (seen.Add(dedupKey))
                    {
                        completions.Add(new CompletionItem(
                            DisplayText: displayText,
                            InsertionText: insertText,
                            ReplacementSpan: nameSpan,
                            CursorOffset: cursorOffset,
                            Description: SafeToDisplayString(member),
                            Symbol: member
                        ));
                    }
                }

                if (receiverType is TypeSymbol { TypeKind: not TypeKind.Error } typedReceiver)
                {
                    var extensionMembers = ExtensionMemberLookup.Lookup(
                        binder,
                        typedReceiver,
                        includePartialMatches: false,
                        kinds: ExtensionMemberKinds.InstanceMethods);

                    foreach (var method in extensionMembers.InstanceMethods)
                    {
                        if (!IsAccessible(method) ||
                            IsSuppressedCompletionMethod(method) ||
                            !ShouldIncludeExtensionMethod(method, prefix) ||
                            !NameMatchesPrefix(method.Name, prefix))
                            continue;

                        var (displayText, insertText, dedupKey) = CreateCompletionParts(method);
                        var cursorOffset = GetDefaultCursorOffset(method, insertText);
                        if (seen.Add(dedupKey))
                        {
                            completions.Add(new CompletionItem(
                                DisplayText: displayText,
                                InsertionText: insertText,
                                ReplacementSpan: nameSpan,
                                CursorOffset: cursorOffset,
                                Description: SafeToDisplayString(method),
                                Symbol: method
                            ));
                        }
                    }

                }

                if (completions.Count > 0)
                    return completions;
            }

            // In qualified/member-name context, avoid broad fallback suggestions.
            return completions;
        }

        var selfType = GetSelfType();
        if (selfType is not null && ShouldOfferSelfCompletion())
        {
            var prefix = GetSelfCompletionPrefix();
            if (string.IsNullOrEmpty(prefix) || "self".StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
            {
                if (seen.Add("self"))
                {
                    completions.Add(new CompletionItem(
                        DisplayText: "self",
                        InsertionText: "self",
                        ReplacementSpan: GetSelfReplacementSpan(),
                        Description: $"Current instance of {SafeToDisplayString(selfType)}",
                        Symbol: selfType
                    ));
                }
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
            var contextNode = semanticContext ?? token.Parent ?? model.SyntaxTree.GetRoot();
            foreach (var symbol in fragmentLocalSymbols)
                values.AddSymbol(symbol, seen, completions);

            foreach (var symbol in model.GetVisibleValueSymbols(contextNode, allowBindingFallback: semanticContext is not null))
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
