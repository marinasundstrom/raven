using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class BlockCompletion
{
    internal static IEnumerable<Symbol> Available(BlockDeclarationBinder origin)
    {
        var names = new Names();
        var topLevel = false;
        for (Binder? current = origin; current is not null; current = current.ParentBinder)
        {
            if (current is BlockBinder block)
            {
                foreach (var symbol in block.CompletionDeclarations(origin))
                    if (names.Add(symbol))
                        yield return symbol;
            }

            // Import namespaces
            if (current is ImportBinder importBinder)
            {
                foreach (var ns in importBinder.GetImportedNamespacesOrTypeScopes())
                {
                    if (ns is NamespaceSymbol namespaceSymbol)
                    {
                        foreach (var member in NamespaceScope(origin.Compilation, namespaceSymbol))
                        {
                            if (names.Add(member))
                                yield return member;
                        }
                    }
                    else
                    {
                        foreach (var member in ns.GetMembers())
                        {
                            if (!ImportBinder.IsImportableTypeScopeMember(member))
                                continue;

                            if (names.Add(member))
                                yield return member;
                        }
                    }
                }
            }

            if (current is TopLevelBinder topLevelBinder)
            {
                topLevel = true;
                foreach (var param in topLevelBinder.GetParameters())
                {
                    if (names.AddValue(param.Name))
                        yield return param;
                }
            }

            if (current is MethodBinder methodBinder)
            {
                foreach (var param in methodBinder.GetMethodSymbol().Parameters)
                {
                    if (param.Name != "_" && names.AddValue(param.Name))
                        yield return param;
                }
            }

            if (current is MacroBinder macroBinder)
            {
                var macro = macroBinder.GetMacroSymbol();
                foreach (var param in macro.Parameters)
                {
                    if (names.AddValue(param.Name))
                        yield return param;
                }

                if (macro.TargetParameter is { } targetParameter &&
                    names.AddValue(targetParameter.Name))
                {
                    yield return targetParameter;
                }
            }

            if (current is FunctionExpressionBinder lambdaBinder)
            {
                foreach (var param in lambdaBinder.GetParameters())
                {
                    if (names.AddValue(param.Name))
                        yield return param;
                }
            }

            if (current is SubmissionBinder submissionBinder)
            {
                foreach (var symbol in submissionBinder.GetSubmissionSymbols())
                {
                    if (names.AddValue(symbol.Name))
                        yield return symbol;
                }
            }

            if (current is TypeMemberBinder typeMemberBinder)
            {
                var containingType = typeMemberBinder.ContainingTypeSymbol;
                if (origin.Compilation.IsNamespaceMemberContainer(containingType) && !IncludesNamespaceMembers(origin.Compilation))
                    continue;

                if (names.Add(containingType))
                    yield return containingType;

                for (var type = containingType; type is not null; type = type.BaseType)
                {
                    foreach (var member in type.GetMembers())
                    {
                        if (names.Add(member))
                            yield return member;
                    }
                }
            }
        }

        var currentNamespace = origin.CurrentNamespace;
        if (!topLevel && currentNamespace is { IsGlobalNamespace: false })
        {
            foreach (var member in NamespaceScope(origin.Compilation, currentNamespace))
                if (names.Add(member))
                    yield return member;
        }

        // Include source and referenced global roots as a last fallback.
        var compilation = origin.Compilation;
        foreach (var member in compilation.SymbolLookup.GetGlobalMembers())
            if (names.Add(member))
                yield return member;

        if (currentNamespace is null or { IsGlobalNamespace: true })
        {
            foreach (var member in NamespaceMembers(compilation, compilation.SourceGlobalNamespace))
                if (names.Add(member))
                    yield return member;
        }
    }

    private sealed class Names
    {
        private readonly HashSet<string> _values = new();
        private readonly HashSet<(string Name, int Arity, bool Method)> _families = new();

        internal bool AddValue(string name) => _values.Add(name);

        internal bool Add(Symbol symbol) => symbol switch
        {
            NamedTypeSymbol type => !_values.Contains(type.Name) && _families.Add((type.Name, type.Arity, false)),
            MethodSymbol method => !_values.Contains(method.Name) && _families.Add((method.Name, method.Arity, true)),
            _ => AddValue(symbol.Name)
        };
    }

    private static bool IncludesNamespaceMembers(Compilation compilation)
        => compilation.Options.AllowNamespaceMembers && compilation.Options.AllowNamespaceMemberImports;

    private static IEnumerable<Symbol> NamespaceScope(Compilation compilation, NamespaceSymbol scope)
    {
        var container = compilation.GetNamespaceMembersContainer(scope);
        foreach (var member in NamespaceMembers(compilation, scope))
            yield return member;

        foreach (var member in scope.GetMembers())
            if (member is NamespaceOrTypeSymbol && (container is null || !SymbolEqualityComparer.Default.Equals(container, member)))
                yield return member;
    }

    private static IEnumerable<Symbol> NamespaceMembers(Compilation compilation, NamespaceSymbol scope)
    {
        if (IncludesNamespaceMembers(compilation))
            foreach (var member in compilation.GetNamespaceMembers(scope))
                if (IsNamespaceMember(member))
                    yield return member;
    }

    private static bool IsNamespaceMember(Symbol symbol)
    {
        // Imported members have no syntax. The namespace container marker was already checked.
        switch (symbol)
        {
            case MethodSymbol method:
                var methods = method.DeclaringSyntaxReferences;
                if (methods.IsEmpty)
                    return method.IsStatic;
                foreach (var reference in methods)
                    if (reference.GetSyntax() is FunctionStatementSyntax { Parent: GlobalStatementSyntax global } &&
                        Compilation.IsTopLevelFunctionMember(global))
                        return true;
                return false;
            case FieldSymbol { IsConst: true } field:
                var fields = field.DeclaringSyntaxReferences;
                if (fields.IsEmpty)
                    return true;
                foreach (var reference in fields)
                    if (reference.GetSyntax() is ConstDeclarationSyntax
                        { Parent: CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax or NamespaceDeclarationSyntax })
                        return true;
                return false;
            default:
                return symbol is NamespaceOrTypeSymbol;
        }
    }
}
