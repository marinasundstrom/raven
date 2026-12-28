using System;
using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal enum BlockLookupKind
{
    Local,
    LocalOrField,
    MethodGroup,
    Symbol
}

internal static class BlockCandidates
{
    internal static IEnumerable<Symbol> Named(BlockDeclarationBinder origin, string name, BlockLookupKind kind)
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);
        var declarations = kind is BlockLookupKind.Local or BlockLookupKind.LocalOrField;
        var boundary = BlockLookup.CaptureBoundary(origin, origin.ContainingSymbol);
        var pastBoundary = false;

        for (Binder? current = origin; current is not null; current = current.ParentBinder)
        {
            if (!pastBoundary && boundary is not null)
                pastBoundary = BlockLookup.LeavesBody(current, boundary, declarations);

            if (current is BlockBinder block)
            {
                if (!pastBoundary)
                {
                    if (block.LocalNamed(name) is { } local && seen.Add(local.GetLookupIdentityKey()))
                        yield return local;

                    if (!declarations)
                    {
                        if (block.LocalTypeNamed(name) is { } type && seen.Add(type.GetLookupIdentityKey()))
                            yield return type;
                        if (block.LabelNamed(origin, name) is { } label && seen.Add(label.GetLookupIdentityKey()))
                            yield return label;
                    }
                }

                // Static siblings remain callable without capturing the outer activation.
                if (!declarations && block.FunctionsNamed(name) is { } functions)
                {
                    for (var i = 0; i < functions.Count; i++)
                    {
                        var function = functions[i];
                        if ((!pastBoundary || BlockLookup.IsStaticLocal(function)) && seen.Add(function.GetLookupIdentityKey()))
                            yield return function;
                    }
                }
            }

            if (!pastBoundary)
            {
                if (current is TopLevelBinder topLevel)
                    foreach (var parameter in topLevel.GetParameters())
                        if (parameter.Name == name && seen.Add(parameter.GetLookupIdentityKey()))
                            yield return parameter;

                if (current is MethodBinder method && name != "_")
                    foreach (var parameter in method.GetMethodSymbol().Parameters)
                        if (parameter.Name == name && seen.Add(parameter.GetLookupIdentityKey()))
                            yield return parameter;

                if (current is MacroBinder macroBinder)
                {
                    var macro = macroBinder.GetMacroSymbol();
                    foreach (var parameter in macro.Parameters)
                        if (parameter.Name == name && seen.Add(parameter.GetLookupIdentityKey()))
                            yield return parameter;

                    if (macro.TargetParameter is { } target && target.Name == name && seen.Add(target.GetLookupIdentityKey()))
                        yield return target;
                }

                if (current is FunctionExpressionBinder lambda)
                {
                    foreach (var parameter in lambda.GetParameters())
                        if (parameter.Name == name && seen.Add(parameter.GetLookupIdentityKey()))
                            yield return parameter;

                    if (!declarations && lambda.LookupRecursiveFunction(name) is { } recursive)
                    {
                        if (seen.Add(recursive.GetLookupIdentityKey()))
                            yield return recursive;
                        yield break;
                    }
                }
            }

            // Restoring local declarations must not force imports or global source completion.
            if (declarations)
            {
                if (kind == BlockLookupKind.LocalOrField && current is TypeMemberBinder owner)
                    foreach (var member in TypeScopeLookup.Members(origin, owner.ContainingTypeSymbol, name, includeParent: false))
                        if (member is FieldSymbol && seen.Add(member.GetLookupIdentityKey()))
                            yield return member;
                continue;
            }

            // Previous submissions are members and survive static capture boundaries.
            if (current is SubmissionBinder submission)
                foreach (var symbol in submission.LookupSubmissionSymbols(name))
                    if (seen.Add(symbol.GetLookupIdentityKey()))
                        yield return symbol;

            if (current is TypeMemberBinder memberBinder)
            {
                var containing = memberBinder.ContainingTypeSymbol;
                if (origin.Compilation.IsNamespaceMemberContainer(containing) && !BlockLookup.IncludesNamespaceMembers(origin.Compilation))
                    continue;

                if (containing.Name == name && seen.Add(containing.GetLookupIdentityKey()))
                    yield return containing;

                // Only static members are visible on enclosing types. An inner match hides them.
                var outer = false;
                for (var type = containing; type is not null; type = type.ContainingType)
                {
                    var found = false;
                    foreach (var member in TypeScopeLookup.Members(origin, type, name, includeParent: false))
                    {
                        if ((outer && !member.IsStatic) || BlockLookup.IsLexicalFunction(origin, member))
                            continue;
                        found = true;
                        if (seen.Add(member.GetLookupIdentityKey()))
                            yield return member;
                    }
                    if (found)
                        break;
                    outer = true;
                }
            }

            if (current is ImportBinder or NamespaceBinder)
                foreach (var symbol in current.LookupSymbols(name))
                    if (!BlockLookup.IsLexicalFunction(origin, symbol) && seen.Add(symbol.GetLookupIdentityKey()))
                        yield return symbol;
        }

        if (declarations)
            yield break;

        var compilation = origin.Compilation;
        var includeMembers = BlockLookup.IncludesNamespaceMembers(compilation);
        if (origin.CurrentNamespace is { } currentNamespace)
            foreach (var member in compilation.GetNamespaceMembers(currentNamespace, name, includeMembers))
                if (!BlockLookup.IsLexicalFunction(origin, member) && seen.Add(member.GetLookupIdentityKey()))
                    yield return member;

        // Prefer lexical types over unrelated globals unless the caller already knows this is a method group.
        if (kind == BlockLookupKind.Symbol && origin.LookupType(name) is { } lexical && seen.Add(lexical.GetLookupIdentityKey()))
            yield return lexical;

        foreach (var member in compilation.SymbolLookup.GetGlobalMembersSourceFirst(name))
            if (!BlockLookup.IsLexicalFunction(origin, member) && seen.Add(member.GetLookupIdentityKey()))
                yield return member;

        foreach (var member in compilation.GetNamespaceMembers(compilation.SourceGlobalNamespace, name, includeMembers))
            if (!BlockLookup.IsLexicalFunction(origin, member) && seen.Add(member.GetLookupIdentityKey()))
                yield return member;
    }
}
