using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct MemberAccessCompletion(ExpressionSyntax Receiver,
    MemberAccessExpressionSyntax? OrdinaryAccess, string Prefix, TextSpan ReplacementSpan)
{
    internal static MemberAccessCompletion? Create(SyntaxToken token, int position, bool forceInsertion)
    {
        if (token.GetAncestor<MemberBindingExpressionSyntax>() is { } binding &&
            (!forceInsertion || binding.Name.Identifier.IsMissing) &&
            binding.Parent is ConditionalAccessExpressionSyntax conditional &&
            position >= binding.OperatorToken.Span.End)
        {
            return At(conditional.Expression, null, binding.Name.Identifier, position);
        }

        if (token.GetAncestor<MemberAccessExpressionSyntax>() is not { } access ||
            (forceInsertion && !access.Name.Identifier.IsMissing) || position < access.OperatorToken.Span.End)
            return null;

        return At(access.Expression, access, access.Name.Identifier, position);
    }

    private static MemberAccessCompletion At(ExpressionSyntax receiver, MemberAccessExpressionSyntax? access,
        SyntaxToken name, int position)
        => !name.IsMissing && position > name.Span.Start
            ? new(receiver, access, CompletionText.GetPrefix(name, position), name.Span)
            : new(receiver, access, string.Empty, new TextSpan(position, 0));

    internal static bool NeedsReceiverFallback(Symbol? symbol, TypeSymbol? type)
        => symbol is null or { Kind: SymbolKind.Error or SymbolKind.ErrorType } ||
            type is null or { TypeKind: TypeKind.Error };

    internal static bool IsAccessible(Binder binder, Symbol? symbol)
        => symbol is not null &&
            (symbol.DeclaredAccessibility == Accessibility.NotApplicable || binder.IsSymbolAccessible(symbol));

    private static bool CanAccessPrivateSelfMembers(Binder binder, SyntaxToken token)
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

    internal static IEnumerable<Symbol> NamespaceMembers(Compilation compilation, Binder binder, NamespaceSymbol scope)
    {
        var options = compilation.Options;
        var include = options.AllowNamespaceMembers && options.AllowNamespaceMemberImports;
        foreach (var member in scope.GetMembers().Concat(compilation.GetNamespaceMembers(scope, include)))
        {
            if (IsAccessible(binder, member))
                yield return member;
        }
    }

    private static void AddConstraints(TypeParameterSymbol parameter, Binder binder,
        HashSet<Symbol> seen, HashSet<TypeParameterSymbol> visited, List<Symbol> members)
    {
        if (!visited.Add(parameter))
            return;

        foreach (var constraint in parameter.ConstraintTypes)
        {
            switch (constraint)
            {
                case NamedTypeSymbol named:
                    foreach (var member in named.GetMembers())
                    {
                        if (member.IsStatic && IsAccessible(binder, member) && seen.Add(member))
                            members.Add(member);
                    }
                    break;
                case TypeParameterSymbol nested:
                    AddConstraints(nested, binder, seen, visited, members);
                    break;
            }
        }
    }

    internal static IEnumerable<Symbol> TypeMembers(Compilation compilation, Binder binder, TypeSymbol type)
    {
        if (type is NamedTypeSymbol named)
        {
            var standard = compilation.Options.FrameworkProjectionMode == FrameworkProjectionMode.Standard;
            foreach (var member in named.GetMembers())
            {
                if (!CompletionMembers.IsTypeCompletionMember(member) || !IsAccessible(binder, member))
                    continue;

                if (standard && FrameworkProjectionCatalog.TryGetStandard(named, member.Name, out var descriptor) &&
                    compilation.GetTypeByMetadataName(descriptor.ProjectedContainer) is { } container &&
                    container.GetMembers(member.Name).OfType<MethodSymbol>().Any())
                    continue;

                yield return member;
            }

            if (standard)
            {
                foreach (var method in FrameworkProjectionCatalog.GetStandardMethods(compilation, named))
                    yield return method;
            }

            if (named is UnionSymbol unionType)
            {
                foreach (var variant in unionType.Variants)
                {
                    if (IsAccessible(binder, variant))
                        yield return variant;
                }
            }
        }
        else if (type is TypeParameterSymbol parameter)
        {
            binder.EnsureTypeParameterConstraintTypesResolved(ImmutableArray.Create(parameter));
            var members = new List<Symbol>();
            AddConstraints(parameter, binder, new(SymbolEqualityComparer.Default),
                new(SymbolEqualityComparer.Default), members);
            foreach (var member in members)
                yield return member;
        }
    }

    internal void AddItems(SemanticModel model, Binder binder, SyntaxToken token, Symbol? symbol,
        TypeSymbol? type, TypeSymbol? selfType, bool hasArgumentList,
        HashSet<string> seen, List<CompletionItem> items)
    {
        var target = type;
        if (Receiver is InvocationExpressionSyntax)
        {
            if (symbol is MethodSymbol method)
                target = method.ReturnType;
            if (target?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
                return;
        }

        var site = new ValueCompletion(Prefix, ReplacementSpan, model.SyntaxTree.Options.EnableCharKeyword, hasArgumentList);
        TypeSymbol? extensionType = null;
        var kinds = ExtensionMemberKinds.None;
        IEnumerable<Symbol> members;
        TypeSymbol? instance = null;
        if (symbol is NamespaceSymbol scope)
        {
            members = NamespaceMembers(model.Compilation, binder, scope);
        }
        else if (selfType is null && CompletionMembers.TryGetTypeAccessSymbol(symbol, target) is { } owner)
        {
            members = TypeMembers(model.Compilation, binder, owner);
            extensionType = owner;
            kinds = ExtensionMemberKinds.StaticMethods | ExtensionMemberKinds.StaticProperties;
        }
        else
        {
            if ((selfType ?? target) is not { } receiverType)
                return;
            var lookup = OrdinaryAccess is null
                ? ConditionalAccessBinding.LookupType(receiverType) ?? receiverType.GetNonNullableType()
                : receiverType.GetNonNullableType();
            instance = lookup;
            members = CompletionMembers.GetInstanceMembersIncludingBase(lookup);
            extensionType = lookup switch
            {
                NamedTypeSymbol named => named,
                ArrayTypeSymbol array => array,
                LiteralTypeSymbol literal => literal.UnderlyingType as TypeSymbol,
                _ => null
            };
            kinds = ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.InstanceProperties;
        }

        var allowPrivate = selfType is not null && CanAccessPrivateSelfMembers(binder, token);
        foreach (var member in members)
        {
            if (!CompletionText.NameMatchesPrefix(member.Name, Prefix))
                continue;
            if (instance is not null && !IsAccessible(binder, member) &&
                !(allowPrivate && member.DeclaredAccessibility == Accessibility.Private &&
                  member.ContainingType is { } containing &&
                  SymbolEqualityComparer.Default.Equals(containing, instance)))
                continue;
            if (member is MethodSymbol method && CompletionMembers.IsSuppressedCompletionMethod(method))
                continue;

            site.AddMatchedSymbol(member, seen, items);
        }

        if (extensionType is { } receiver)
        {
            var extensions = ExtensionCompletion.Lookup(model, token.Parent, receiver, Prefix, kinds);
            ExtensionCompletion.AddItems(extensions, binder, site, seen, items);
        }
    }
}
