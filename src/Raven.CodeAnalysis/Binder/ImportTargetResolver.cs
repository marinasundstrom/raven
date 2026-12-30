using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal enum ImportLookupScope
{
    Namespace,
    CompilationUnit,
    IncrementalCompilationUnit
}

internal sealed class ImportTargetResolver(
    Compilation compilation,
    ImportBinder provisional,
    Dictionary<string, IReadOnlyList<AliasSymbol>> aliases,
    ImportLookupScope lookupScope)
{
    private bool SuppressCompletion => lookupScope switch
    {
        ImportLookupScope.Namespace => compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed,
        ImportLookupScope.IncrementalCompilationUnit => true,
        _ => false
    };

    public bool TryBindAlias(NamespaceSymbol current, AliasDirectiveSyntax directive)
    {
        Symbol[] symbols;
        if (directive.Target is NameSyntax name)
            symbols = ResolveAlias(current, name);
        else if (TryResolveTypeSyntaxSilently(directive.Target) is { } type)
            symbols = [type];
        else
            return false;

        if (symbols.Length == 0)
            return false;

        var aliasName = directive.Identifier.ValueText;
        var entries = new AliasSymbol[symbols.Length];
        for (var i = 0; i < symbols.Length; i++)
            entries[i] = AliasSymbolFactory.Create(aliasName, symbols[i]);

        aliases[aliasName] = entries;
        return true;
    }

    public NamespaceSymbol? ResolveNamespace(NamespaceSymbol current, string name)
    {
        var full = Combine(current, name);
        return compilation.GetNamespaceSymbol(full) ?? (full == name ? null : compilation.GetNamespaceSymbol(name));
    }

    public TypeSymbol? ResolveType(NamespaceSymbol current, string name)
    {
        if (lookupScope == ImportLookupScope.Namespace)
        {
            // Indexed source declarations take precedence over provisional metadata.
            if (ResolveIndexedSourceType(name) is { } source)
                return source;

            var full = Combine(current, name);
            if (full != name && ResolveIndexedSourceType(full) is { } scoped)
                return scoped;
        }

        var resolved = ResolveMetadataTypeByName(name)
            ?? ResolveScopedMetadataType(current, name)
            ?? ResolveTypeFromContainingNamespace(current, name);
        if (resolved is not null || name.Length == 0)
            return resolved;

        // Split once, even when lookup visits every referenced assembly.
        var parts = name.Split('.');
        return ResolveTypeFromNamespace(current, parts) ?? ResolveTypeFromGlobalRoots(parts);
    }

    private NamedTypeSymbol? ResolveIndexedSourceType(string name)
    {
        var separator = name.LastIndexOf('.');
        var namespaceName = separator < 0 ? string.Empty : name[..separator];
        var typeName = name[(separator + 1)..];
        var scope = string.IsNullOrEmpty(namespaceName)
            ? compilation.SourceGlobalNamespace
            : compilation.GetNamespaceSymbol(namespaceName);
        if (scope is null)
            return null;

        return compilation.TryDeclareIndexedSourceType(scope, typeName, out var sourceType) && sourceType.Arity == 0
            ? sourceType
            : null;
    }

    private TypeSymbol? ResolveTypeFromGlobalRoots(string[] parts)
    {
        var sourceType = ResolveTypeFromNamespace(compilation.SourceGlobalNamespace, parts);
        if (sourceType is not null)
            return sourceType;

        foreach (var assembly in compilation.ReferencedAssemblySymbols)
        {
            var metadataType = ResolveTypeFromNamespace(assembly.GlobalNamespace, parts);
            if (metadataType is not null)
                return metadataType;
        }

        return null;
    }

    private NamedTypeSymbol? ResolveMetadataTypeByName(string name)
        => SuppressCompletion
            ? compilation.TryGetMetadataReferenceTypeByMetadataName(name)
            : compilation.GetTypeByMetadataName(name);

    private NamedTypeSymbol? ResolveScopedMetadataType(NamespaceSymbol current, string name)
        => SuppressCompletion
            ? compilation.TryGetMetadataReferenceTypeByMetadataName(current, name)
            : compilation.GetTypeByMetadataName(current, name);

    private TypeSymbol? ResolveTypeFromContainingNamespace(NamespaceSymbol current, string name)
    {
        var lastDot = name.LastIndexOf('.');
        if (lastDot <= 0 || lastDot == name.Length - 1)
            return null;

        var namespaceName = name[..lastDot];
        var typeName = name[(lastDot + 1)..];
        var ns = ResolveNamespace(current, namespaceName);
        return ns is null ? null : LookupTypeInNamespace(ns, typeName);
    }

    private TypeSymbol? LookupTypeInNamespace(NamespaceSymbol scope, string name)
    {
        if (lookupScope != ImportLookupScope.Namespace)
            return scope.GetMembers(name).OfType<TypeSymbol>().FirstOrDefault()
                ?? (SuppressCompletion ? null : scope.LookupType(name));

        return (SuppressCompletion ? null : scope.LookupType(name))
            ?? scope.GetTypeMembers(name, arity: 0).FirstOrDefault();
    }

    private TypeSymbol? ResolveTypeFromNamespace(NamespaceSymbol scope, string[] parts)
    {
        NamespaceOrTypeSymbol current = scope;

        for (var i = 0; i < parts.Length; i++)
        {
            var part = parts[i];
            if (current is NamespaceSymbol ns)
            {
                // In compilation units a namespace wins for intermediate segments.
                if (lookupScope != ImportLookupScope.Namespace && i < parts.Length - 1)
                {
                    var nested = ns.LookupNamespace(part) ?? ns.GetMembers(part).OfType<NamespaceSymbol>().FirstOrDefault();
                    if (nested is not null)
                    {
                        current = nested;
                        continue;
                    }
                }

                var typeMember = LookupTypeInNamespace(ns, part);
                if (typeMember is not null)
                {
                    current = typeMember;
                    continue;
                }

                var namespaceMember = ns.LookupNamespace(part)
                    ?? ns.GetMembers(part).OfType<NamespaceSymbol>().FirstOrDefault();
                if (namespaceMember is null)
                    return null;

                current = namespaceMember;
                continue;
            }

            if (current is NamedTypeSymbol type)
            {
                var nestedType = lookupScope == ImportLookupScope.Namespace
                    ? type.GetTypeMembers(part, arity: 0).FirstOrDefault()
                    : type.GetMembers().OfType<TypeSymbol>().FirstOrDefault(member => member.Name == part);
                if (nestedType is null)
                    return null;

                current = nestedType;
                continue;
            }

            return null;
        }

        return current as TypeSymbol;
    }

    private Symbol[] ResolveAlias(NamespaceSymbol current, NameSyntax name)
    {
        var text = name.ToValueString();
        var nsSymbol = ResolveNamespace(current, text);
        if (nsSymbol != null)
            return [nsSymbol];

        TypeSymbol? typeSymbol = TypeNameSyntaxFacts.Terminal(name) is GenericNameSyntax
            ? ResolveGenericType(current, name)
            : ResolveType(current, text);
        if (typeSymbol != null)
            return [typeSymbol];

        if (name is QualifiedNameSyntax qn)
        {
            var memberName = GetRightmostIdentifier(name);
            var left = qn.Left;
            var leftHasTypeArguments = TypeNameSyntaxFacts.Terminal(left) is GenericNameSyntax;

            TypeSymbol? containingType = leftHasTypeArguments
                ? ResolveGenericType(current, left) ?? TryResolveTypeSyntaxSilently(left)
                : ResolveType(current, left.ToValueString());

            if (containingType != null)
            {
                if (!leftHasTypeArguments &&
                    containingType is UnionSymbol unionSymbol)
                {
                    var variants = unionSymbol.Variants
                        .Where(type => string.Equals(type.Name, memberName, StringComparison.Ordinal))
                        .Cast<Symbol>()
                        .ToArray();

                    if (variants.Length > 0)
                        return variants;
                }

                var members = containingType.GetMembers(memberName)
                    .Where(m => m.IsStatic)
                    .ToArray();

                if (qn.Right is GenericNameSyntax genericRight &&
                    TryResolveTypeArgumentsSilently(genericRight.TypeArgumentList, out var memberTypeArguments))
                {
                    var closedTypeMembers = members
                        .OfType<NamedTypeSymbol>()
                        .Where(t => t.Arity == memberTypeArguments.Length)
                        .Select(t => t.Construct(memberTypeArguments))
                        .Cast<Symbol>()
                        .ToArray();

                    if (closedTypeMembers.Length > 0)
                        return closedTypeMembers;
                }

                if (lookupScope == ImportLookupScope.Namespace && qn.Right is IdentifierNameSyntax)
                {
                    members = members
                        .Where(static member => member is not NamedTypeSymbol type || type.Arity == 0)
                        .ToArray();
                }

                if (members.Length > 0)
                    return members;
            }

            if (TryResolveImportedNamespaceMember(current, name) is { } namespaceMember)
                return [namespaceMember];
        }

        return Array.Empty<Symbol>();
    }

    public TypeSymbol? ResolveGenericType(NamespaceSymbol current, NameSyntax name, bool open = false)
    {
        if (TypeNameSyntaxFacts.Terminal(name) is not GenericNameSyntax generic)
            return null;

        var metadataName = TypeNameSyntaxFacts.ImportMetadataName(name);
        var definition = name is QualifiedNameSyntax
            ? ResolveMetadataTypeByName(metadataName) ?? ResolveScopedMetadataType(current, metadataName)
            : ResolveScopedMetadataType(current, metadataName);
        if (definition is null || open)
            return definition;

        return TryResolveTypeArgumentsSilently(generic.TypeArgumentList, out var args)
            ? compilation.ConstructGenericType(definition, args)
            : null;
    }

    private TypeSymbol? TryResolveTypeSyntaxSilently(TypeSyntax syntax)
    {
        using (provisional.Diagnostics.CreateNonReportingScope())
        {
            var result = provisional.BindTypeSyntax(syntax);
            return result.Success ? result.ResolvedType : null;
        }
    }

    public NamespaceOrTypeSymbol? ResolveWildcardImportTarget(NamespaceSymbol current, NameSyntax name)
    {
        var targetName = GetRightmostIdentifier(name);
        var nameText = name.ToValueString();

        if (ResolveType(current, nameText) is { } resolvedType &&
            string.Equals(resolvedType.Name, targetName, StringComparison.Ordinal))
            return GetLogicalImportType(resolvedType);

        var resolvedNamespace = ResolveNamespace(current, nameText);
        if (resolvedNamespace is not null &&
            provisional.TryResolveTypeFromNamespaceName(resolvedNamespace, out var namespaceType))
        {
            return namespaceType;
        }

        return resolvedNamespace;
    }

    private static TypeSymbol GetLogicalImportType(TypeSymbol type)
    {
        if (type is UnionCompanionSymbol companion &&
            companion.TryGetAssociatedUnion(out var union))
        {
            return (TypeSymbol)union;
        }

        return type;
    }

    public FieldSymbol? TryResolveImportedConstant(NamespaceSymbol current, NameSyntax name)
    {
        if (name is not QualifiedNameSyntax { Left: var left, Right: IdentifierNameSyntax right })
            return null;

        var ownerType = ResolveType(current, left.ToValueString())
            ?? TryResolveTypeSyntaxSilently(left);
        if (ownerType is null)
            return null;

        return ownerType.GetMembers(right.Identifier.ValueText)
            .OfType<FieldSymbol>()
            .FirstOrDefault(IsImportableConstant);
    }

    public Symbol? TryResolveImportedNamespaceMember(NamespaceSymbol current, NameSyntax name)
    {
        if (name is not QualifiedNameSyntax { Left: var left, Right: IdentifierNameSyntax right })
            return null;

        var ns = ResolveNamespace(current, left.ToValueString());
        if (ns is null)
            return null;

        return compilation.GetNamespaceMembers(ns, right.Identifier.ValueText, compilation.Options.AllowNamespaceMemberImports)
            .FirstOrDefault(static member => member is MethodSymbol or FieldSymbol);
    }

    public void AddAliasImport(Symbol symbol)
    {
        var name = symbol.Name;
        var alias = AliasSymbolFactory.Create(name, symbol);
        if (aliases.TryGetValue(name, out var existing))
        {
            aliases[name] = existing.Append(alias).ToArray();
            return;
        }

        aliases[name] = [alias];
    }

    private bool TryResolveTypeArgumentsSilently(TypeArgumentListSyntax list, out TypeSymbol[] args)
    {
        var arguments = list.Arguments;
        args = new TypeSymbol[arguments.Count];

        for (var i = 0; i < arguments.Count; i++)
        {
            var resolved = TryResolveTypeSyntaxSilently(arguments[i].Type);
            if (resolved is null)
                return false;

            args[i] = resolved;
        }

        return true;
    }

    private static string Combine(NamespaceSymbol current, string name)
    {
        var currentName = current.ToString();
        return string.IsNullOrEmpty(currentName) ? name : currentName + "." + name;
    }

    private static string GetRightmostIdentifier(NameSyntax nameSyntax)
    {
        return nameSyntax switch
        {
            IdentifierNameSyntax id => id.Identifier.ValueText,
            QualifiedNameSyntax qn => GetRightmostIdentifier(qn.Right),
            _ => nameSyntax.ToString()
        };
    }

    private static bool IsImportableConstant(FieldSymbol field)
        => field.IsConst || field.ContainingType?.TypeKind == TypeKind.Enum;
}
