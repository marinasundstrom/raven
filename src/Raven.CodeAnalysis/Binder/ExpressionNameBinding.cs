using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ExpressionNameBinding
{
    internal static NamedTypeSymbol? NamespaceType(Compilation compilation, NamespaceSymbol owner, string name, int arity)
    {
        var exact = Exact(compilation, owner, name, arity);
        if (exact is not null || arity != 0)
            return exact;

        // An invocation can infer a unique open receiver, as in Optional.None().
        var inferred = 0;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not NamedTypeSymbol type || type.Arity <= 0)
                continue;
            if (inferred != 0 && inferred != type.Arity)
                return null;
            inferred = type.Arity;
        }
        return inferred == 0 ? null : Exact(compilation, owner, name, inferred);
    }

    private static NamedTypeSymbol? Exact(Compilation compilation, NamespaceSymbol owner, string name, int arity)
    {
        // Indexed source declarations can precede metadata visibility during reentrant binding.
        if (compilation.TryDeclareIndexedSourceType(owner, name, out var source, arity))
        {
            foreach (var reference in source.DeclaringSyntaxReferences)
                compilation.GetSemanticModel(reference.SyntaxTree).EnsureMemberSignaturesDeclared();
            return source;
        }

        var prefix = owner.ToMetadataName();
        var fullName = string.IsNullOrEmpty(prefix) ? name : prefix + "." + name;
        return compilation.GetTypeByMetadataName(arity == 0 ? fullName : fullName + "`" + arity);
    }

    internal static NamedTypeSymbol? AsType(Binder scope, MemberAccessExpressionSyntax syntax)
    {
        // Inspect the entire prefix before lookup. A call or indexer must keep its value receiver.
        var depth = 0;
        var prefix = syntax.Expression;
        var generic = syntax.Name is GenericNameSyntax;
        while (prefix is MemberAccessExpressionSyntax access)
        {
            depth++;
            generic |= access.Name is GenericNameSyntax;
            prefix = access.Expression;
        }
        if (prefix is not SimpleNameSyntax first)
            return null;

        var name = first.Identifier.ValueText;
        var arguments = (first as GenericNameSyntax)?.TypeArgumentList;
        var ns = arguments is null ? scope.LookupNamespace(name) : null;
        if (ns is not null && scope.LookupSymbol(name) is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol)
            return null;

        // A non-generic namespace path needs neither type parameters nor imports.
        generic |= arguments is not null;
        var imports = ns is null || generic ? TypeResolutionScopes.Collect(scope) : System.Array.Empty<NamespaceOrTypeSymbol>();
        var parameters = generic ? TypeParameterScope.Collect(scope.ContainingSymbol) : ImmutableDictionary<string, TypeSymbol>.Empty;
        NamedTypeSymbol? current = null;
        if (ns is null)
        {
            var lookup = NamedTypeLookup.Find(((TypeBindingHost)scope).Runtime, [name], imports, arguments?.Arguments.Count);
            if (lookup.Definition is not { } definition)
                return null;
            current = arguments is null ? definition : Construct(scope, definition, arguments, parameters, imports);
            if (current is null)
                return null;
        }

        // A.B needs no intermediate storage. Longer chains fill one exact-size array backwards.
        var middle = depth == 0 ? System.Array.Empty<SimpleNameSyntax>() : new SimpleNameSyntax[depth];
        prefix = syntax.Expression;
        var index = depth;
        while (prefix is MemberAccessExpressionSyntax parent)
        {
            middle[--index] = parent.Name;
            prefix = parent.Expression;
        }

        for (var i = 0; i <= depth; i++)
        {
            var part = i == depth ? syntax.Name : middle[i];
            name = part.Identifier.ValueText;
            arguments = (part as GenericNameSyntax)?.TypeArgumentList;
            var arity = arguments?.Arguments.Count ?? 0;
            if (current is not null)
            {
                var nested = current.GetTypeMembers(name, arity);
                if (nested.Length != 1)
                    return null;
                current = nested[0];
            }
            else if (ns is not null)
            {
                if (arguments is null && ns.LookupNamespace(name) is { } child)
                {
                    ns = child;
                    continue;
                }
                current = NamespaceType(scope.Compilation, ns, name, arity);
            }

            if (current is null)
                return null;
            if (arguments is not null)
            {
                current = Construct(scope, current, arguments, parameters, imports);
                if (current is null)
                    return null;
            }
        }
        return current?.TypeKind == TypeKind.Error ? null : current;
    }

    private static NamedTypeSymbol? Construct(Binder scope, NamedTypeSymbol definition, TypeArgumentListSyntax syntax,
        IReadOnlyDictionary<string, TypeSymbol> parameters, IReadOnlyList<NamespaceOrTypeSymbol> imports)
    {
        var result = scope.BindTypeArguments(syntax, parameters, imports, allowBinderLookup: true);
        if (result.Failure is not null)
            return null;
        var constructed = Binder.ConstructGeneric(scope.Compilation, definition, result.Arguments);
        return constructed.Success ? constructed.ResolvedType as NamedTypeSymbol : null;
    }

    internal static BoundExpression? AsExpression(Binder scope, TypeSyntax syntax)
    {
        if (syntax is not NameSyntax name)
            return null;
        var parts = TypeNameSyntaxFacts.Flatten(name);
        if (parts.Length == 0)
            return null;

        BoundExpression current;
        if (scope.LookupNamespace(parts[0]) is { } ns)
            current = new BoundNamespaceExpression(ns);
        else if (scope.LookupType(parts[0]) is { } type)
            current = new BoundTypeExpression(type);
        else
            return null;

        for (var i = 1; i < parts.Length; i++)
        {
            var part = parts[i];
            if (current is BoundNamespaceExpression owner)
            {
                if (owner.Namespace.LookupNamespace(part) is { } child)
                    current = new BoundNamespaceExpression(child);
                else if (NamespaceType(scope.Compilation, owner.Namespace, part, 0) is { } declared)
                    current = new BoundTypeExpression(declared);
                else
                    return null;
                continue;
            }
            if (current is not BoundTypeExpression receiver)
                return null;

            var nested = receiver.TypeSymbol.GetTypeMembers(part, 0);
            if (nested.Length > 1)
                return null;
            if (nested.Length == 1)
            {
                current = new BoundTypeExpression(nested[0]);
                continue;
            }

            var members = receiver.TypeSymbol.GetMembers(part);
            var methods = members.OfType<MethodSymbol>().Where(static method => method.IsStatic).ToImmutableArray();
            if (!methods.IsDefaultOrEmpty)
            {
                current = scope.BindAccessibleMethodGroup(receiver, methods, syntax.GetLocation());
                continue;
            }

            Symbol? selected = null;
            foreach (var member in members)
            {
                if (member is not (FieldSymbol or PropertySymbol or EventSymbol) || !member.IsStatic)
                    continue;
                if (selected is not null && selected.Kind != member.Kind)
                    return null;
                selected ??= member;
            }
            if (selected is null)
                return null;
            current = new BoundMemberAccessExpression(receiver, selected);
        }
        return current;
    }
}
