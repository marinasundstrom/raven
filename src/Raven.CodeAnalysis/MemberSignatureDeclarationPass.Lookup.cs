using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class MemberSignatureDeclarationPass
{
    private static bool TryGetQualifiedMetadataName(NameSyntax syntax, out string metadataName)
    {
        metadataName = TypeNameSyntaxFacts.ImportMetadataName(syntax);
        return metadataName.Length != 0;
    }

    private static TypeSymbol ResolveIdentifierSkeletonType(SemanticModel semanticModel, SyntaxNode contextNode,
        string name, NamedTypeSymbol? containingType, ImmutableArray<TypeParameterSymbol> methodTypeParameters,
        TypeSymbol fallbackType, int arity)
    {
        var compilation = semanticModel.Compilation;
        if (arity == 0 && FindParameter(methodTypeParameters, name) is { } methodParameter)
            return methodParameter;

        for (var current = containingType; current is not null; current = current.ContainingType)
        {
            if (arity == 0 && FindParameter(current.TypeParameters, name) is { } parameter)
                return parameter;

            if (FindMember(current, name, arity) is { } nested)
                return nested;
        }

        var scope = containingType?.ContainingNamespace;
        if (scope is not null && InNamespace(compilation, scope, name, arity) is { } local)
            return local;

        if (Imported(compilation, contextNode, name, arity) is { } imported)
            return imported;

        // A dotted declaration can lack binders for its intermediate namespaces.
        for (var parent = scope?.ContainingNamespace; parent is not null; parent = parent.ContainingNamespace)
        {
            if (InNamespace(compilation, parent, name, arity) is { } enclosing)
                return enclosing;
        }

        return InNamespace(compilation, compilation.SourceGlobalNamespace, name, arity) ?? fallbackType;
    }

    private static TypeParameterSymbol? FindParameter(ImmutableArray<TypeParameterSymbol> parameters, string name)
    {
        if (!parameters.IsDefaultOrEmpty)
        {
            foreach (var parameter in parameters)
                if (parameter.Name == name)
                    return parameter;
        }

        return null;
    }

    private static NamedTypeSymbol? FindMember(NamespaceOrTypeSymbol owner, string name, int arity)
    {
        var members = owner.GetMembers(name);
        if (members.Length == 0)
            return null;
        if (members.Length == 1)
            return members[0] is NamedTypeSymbol named && named.Arity == arity ? named : null;

        return TypeLookupUtilities.SelectBestNamedTypeByArity(members.OfType<NamedTypeSymbol>(), arity);
    }

    private static TypeSymbol? InNamespace(Compilation compilation, NamespaceSymbol scope, string name, int arity)
    {
        var declared = scope is SourceNamespaceSymbol source ? source.LookupTypeDeclared(name) : scope.LookupType(name);
        if (declared is NamedTypeSymbol named && named.Arity == arity)
            return named;

        if (declared is not null && FindMember(scope, name, arity) is { } overload)
            return overload;

        var indexed = compilation.SymbolLookup.LookupTypeSourceFirst(scope, name, includeGlobalFallback: false);
        if (indexed is NamedTypeSymbol candidate && candidate.Arity == arity)
            return candidate;

        if (arity == 0 && indexed is null)
            return null;

        var simple = NamedTypeLookup.WithArity(name, arity);
        var metadataName = scope.IsGlobalNamespace ? simple : scope.ToMetadataName() + "." + simple;
        return ResolveExactImportedSkeletonType(compilation, metadataName, arity);
    }

    internal static NamedTypeSymbol? LookupConstraintType(Compilation compilation, NameSyntax syntax,
        NamespaceSymbol? scope, int arity)
    {
        if (syntax is not IdentifierNameSyntax id)
        {
            var name = NamedTypeLookup.WithArity(TypeNameSyntaxFacts.ImportMetadataName(syntax), arity);
            return ResolveExactImportedSkeletonType(compilation, name, arity);
        }

        var simple = id.Identifier.ValueText;
        if (scope is { IsGlobalNamespace: false } && InNamespace(compilation, scope, simple, arity) is NamedTypeSymbol local)
            return local;
        return Imported(compilation, syntax, simple, arity) as NamedTypeSymbol ??
            InNamespace(compilation, compilation.SourceGlobalNamespace, simple, arity) as NamedTypeSymbol;
    }

    private static TypeSymbol? Imported(Compilation compilation, SyntaxNode context, string name, int arity)
    {
        foreach (var import in compilation.GlobalImportDirectives)
            if (FromImport(compilation, import.Name, name, arity) is { } global)
                return global;

        if (context.SyntaxTree is not { } tree)
            return null;

        foreach (var import in tree.GetRoot().Imports)
            if (FromImport(compilation, import.Name, name, arity) is { } local)
                return local;

        foreach (var declaration in context.AncestorsAndSelf().OfType<BaseNamespaceDeclarationSyntax>().Reverse())
            foreach (var import in declaration.Imports)
                if (FromImport(compilation, import.Name, name, arity) is { } scoped)
                    return scoped;

        return null;
    }

    private static TypeSymbol? FromImport(Compilation compilation, NameSyntax syntax, string name, int arity)
    {
        if (syntax is QualifiedNameSyntax { Right: WildcardNameSyntax } wildcard)
        {
            var scope = wildcard.Left.ToValueString();
            if (string.IsNullOrWhiteSpace(scope))
                return null;

            var metadataName = scope + "." + NamedTypeLookup.WithArity(name, arity);
            if (ResolveExactImportedSkeletonType(compilation, metadataName, arity) is { } exact)
                return exact;

            if (ResolveSourceNamespace(compilation, scope) is { } source &&
                InNamespace(compilation, source, name, arity) is { } declared)
                return declared;

            return ResolveExactImportedSkeletonType(compilation, scope, null) is { } owner
                ? FindMember(owner, name, arity)
                : null;
        }

        var terminal = TypeNameSyntaxFacts.Terminal(syntax);
        if (terminal?.Identifier.ValueText != name)
            return null;

        return ResolveExactImportedSkeletonType(compilation, TypeNameSyntaxFacts.ImportMetadataName(syntax), arity);
    }

    // Deferred imports can see source shells without forcing member completion.
    internal static NamedTypeSymbol? ResolveDeclaredGenericImport(Compilation compilation, NamespaceSymbol scope, NameSyntax syntax)
    {
        var name = TypeNameSyntaxFacts.ImportMetadataName(syntax);
        var assembly = compilation.Assembly;
        if (syntax is QualifiedNameSyntax && assembly.GetTypeByMetadataName(name) is { } exact)
            return exact;

        if (!scope.IsGlobalNamespace && assembly.GetTypeByMetadataName(scope.ToMetadataName() + "." + name) is { } local)
            return local;

        return syntax is QualifiedNameSyntax ? null : assembly.GetTypeByMetadataName(name);
    }

    private static NamedTypeSymbol? ResolveExactImportedSkeletonType(Compilation compilation, string metadataName, int? arity)
    {
        // A retained bootstrap assembly can contain these exact metadata names too.
        var resolved = compilation.Assembly.GetTypeByMetadataName(metadataName)
            ?? compilation.TryGetMetadataReferenceTypeByMetadataName(metadataName);
        return arity is null || resolved?.Arity == arity ? resolved : null;
    }

    private static NamespaceSymbol? ResolveSourceNamespace(Compilation compilation, string metadataName)
    {
        NamespaceSymbol current = compilation.SourceGlobalNamespace;
        foreach (var part in metadataName.Split('.'))
        {
            if (current.LookupNamespace(part) is not { } child)
                return null;
            current = child;
        }

        return current;
    }
}
