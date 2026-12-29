using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct CompletionNameLookup(CompletionReceiver Context)
{
    internal NamespaceOrTypeSymbol? Resolve(NameSyntax name, bool isImport = false)
    {
        if (!isImport)
        {
            var preferred = Context.PreferredSymbol(name);
            if (preferred is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol or EventSymbol)
                return null;
            if (Usable(preferred, Arity(name)) is { } resolved)
                return resolved;
        }

        var model = Context.Model;
        var binder = Context.Scope;
        switch (name)
        {
            case QualifiedNameSyntax qualified:
                {
                    var left = Resolve(qualified.Left, isImport);
                    var member = Child(model.Compilation, binder, left, qualified.Right);
                    return member is null && !isImport ? Root(model.Compilation, qualified, binder) : member;
                }
            case IdentifierNameSyntax identifier:
                {
                    var text = identifier.Identifier.ValueText;
                    if (string.IsNullOrWhiteSpace(text))
                        return null;

                    return EnclosingParameter(identifier, text) ?? Usable(binder.LookupType(text), 0)
                        ?? binder.LookupNamespace(text) ?? Usable(binder.LookupSymbol(text), 0)
                        ?? Root(model.Compilation, identifier, binder);
                }
            case GenericNameSyntax generic:
                {
                    var text = generic.Identifier.ValueText;
                    var arity = generic.TypeArgumentList.Arguments.Count;
                    return SelectType(binder.LookupSymbols(text), arity)
                        ?? Usable(binder.LookupSymbol(text), arity)
                        ?? Root(model.Compilation, generic, binder);
                }
            default:
                return null;
        }
    }

    internal NamespaceOrTypeSymbol? AttributeReceiver(NameSyntax name)
    {
        var metadataName = name.ToString();
        var lookup = Context.Model.Compilation.SymbolLookup;
        return (NamespaceOrTypeSymbol?)lookup.GetNamespace(metadataName) ?? Resolve(name)
            ?? lookup.GetTypeByMetadataNameSourceFirst(metadataName);
    }

    private TypeParameterSymbol? EnclosingParameter(IdentifierNameSyntax identifier, string name)
    {
        var model = Context.Model;
        if (!ReferenceEquals(identifier.SyntaxTree, model.SyntaxTree))
            return null;

        foreach (var ancestor in identifier.Ancestors())
        {
            if (ancestor is not (MethodDeclarationSyntax or FunctionStatementSyntax or TypeDeclarationSyntax or InterfaceDeclarationSyntax))
                continue;

            var parameters = model.GetDeclaredSymbol(ancestor) switch
            {
                MethodSymbol method => method.TypeParameters,
                NamedTypeSymbol owner => owner.TypeParameters,
                _ => []
            };

            foreach (var parameter in parameters)
            {
                if (parameter.Name == name)
                    return parameter;
            }
        }

        return null;
    }

    private static int Arity(NameSyntax name) => name switch
    {
        GenericNameSyntax generic => generic.TypeArgumentList.Arguments.Count,
        QualifiedNameSyntax qualified => Arity(qualified.Right),
        _ => 0
    };

    private static NamespaceOrTypeSymbol? Usable(Symbol? symbol, int arity)
    {
        if (symbol?.UnderlyingSymbol is not NamespaceOrTypeSymbol candidate ||
            candidate is ErrorTypeSymbol or TypeSymbol { TypeKind: TypeKind.Error })
            return null;

        if (arity > 0 && (candidate is not NamedTypeSymbol named || named.Arity != arity))
            return null;

        return candidate;
    }

    // The import fast path has no semantic model or contextual binder.
    internal static NamespaceOrTypeSymbol? Root(Compilation compilation, NameSyntax name, Binder? binder = null)
    {
        if (name is QualifiedNameSyntax qualified)
        {
            var left = Root(compilation, qualified.Left, binder);
            return Child(compilation, binder, left, qualified.Right);
        }

        compilation.EnsureSetup();
        return Child(compilation, binder, compilation.GlobalNamespace, name);
    }

    private static NamespaceOrTypeSymbol? Child(Compilation compilation, Binder? binder,
        NamespaceOrTypeSymbol? container, NameSyntax name)
    {
        if (container is null || name is not SimpleNameSyntax simple)
            return null;

        var text = simple.Identifier.ValueText;
        if (string.IsNullOrWhiteSpace(text))
            return null;

        var arity = Arity(name);
        if (container is NamespaceSymbol scope)
        {
            if (arity == 0 && scope.LookupNamespace(text) is { } child)
                return child;
            if (SelectType(scope.GetMembers(text), arity) is { } direct)
                return direct;
            if (Usable(scope.LookupType(text), arity) is { } fallback)
                return fallback;

            var members = binder is not null
                ? MemberAccessCompletion.NamespaceMembers(compilation, binder, scope)
                : ImportCompletion.GetNamespaceCompletionMembers(compilation, scope);
            foreach (var member in members)
            {
                if (member.Name == text && member is NamespaceOrTypeSymbol candidate &&
                    (candidate is NamedTypeSymbol named && named.Arity == arity ||
                        candidate is NamespaceSymbol && arity == 0))
                    return candidate;
            }
        }
        else if (container is TypeSymbol type)
        {
            return SelectType(type.GetMembers(text), arity);
        }

        return null;
    }

    private static NamedTypeSymbol? SelectType(IEnumerable<Symbol> candidates, int arity)
    {
        foreach (var candidate in candidates)
        {
            if (candidate is NamedTypeSymbol named && named.Arity == arity && named.TypeKind != TypeKind.Error)
                return named;
        }

        return null;
    }
}
