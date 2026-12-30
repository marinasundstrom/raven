using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal SyntaxTree? SyntaxTreeWithFileScopedCode;

    internal void InitializeTopLevelPrograms(
        EntryPointServices services,
        MacroRegistry registry,
        SourceNamespaceSymbol globalNamespace,
        Func<string, SourceNamespaceSymbol?> resolveNamespace)
    {
        CompilationUnitSyntax? fallback = null;
        var hasProgram = false;
        foreach (var tree in SyntaxTrees)
        {
            if (tree is null)
                continue;

            var root = tree.GetRoot();
            var scope = GetFileScopeInfo(root);
            if (scope.HasMain)
                continue;

            var globals = GetBindableGlobalStatements(scope, registry);
            if (globals.Count == 0)
            {
                if (!scope.HasNonGlobalMembers)
                    fallback ??= root;
                continue;
            }

            SyntaxTreeWithFileScopedCode ??= tree;
            var declaration = root.Members.OfType<FileScopedNamespaceDeclarationSyntax>().FirstOrDefault();
            var target = declaration is null ? globalNamespace : resolveNamespace(declaration.Name.ToValueString()) ?? globalNamespace;
            GetOrCreateTopLevelProgram(services, root, target, globals);
            hasProgram = true;
        }

        // Even a file-scoped namespace uses the global namespace for an empty program.
        if (!hasProgram && fallback is not null)
        {
            SyntaxTreeWithFileScopedCode ??= fallback.SyntaxTree;
            GetOrCreateTopLevelProgram(services, fallback, globalNamespace, Array.Empty<GlobalStatementSyntax>());
        }
    }

    internal IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(FileScopeInfo scope, MacroRegistry registry)
    {
        var globals = scope.Globals;
        if (!scope.HasMacroCandidates)
            return globals;

        for (var i = 0; i < globals.Count; i++)
        {
            if (!IsDeclarationOnlyMacroCarrier(globals[i], registry))
                continue;

            var filtered = ImmutableArray.CreateBuilder<GlobalStatementSyntax>(globals.Count - 1);
            for (var j = 0; j < i; j++)
                filtered.Add(globals[j]);

            for (var j = i + 1; j < globals.Count; j++)
            {
                if (!IsDeclarationOnlyMacroCarrier(globals[j], registry))
                    filtered.Add(globals[j]);
            }

            return filtered.DrainToImmutable();
        }

        return globals;
    }

    private bool IsDeclarationOnlyMacroCarrier(GlobalStatementSyntax global, MacroRegistry registry)
    {
        if (global.Statement is not ExpressionStatementSyntax { Expression: FreestandingMacroExpressionSyntax expression } ||
            !expression.TryGetMacroName(out var name) ||
            !registry.TryResolveFreestandingMacro(SyntaxTrees, expression, name, out var macro, out var ambiguous) ||
            ambiguous)
            return false;

        var targets = macro.Descriptor.InvocationTargets;
        return targets.HasFlag(MacroInvocationTargets.NamespaceMember) &&
            (targets & (MacroInvocationTargets.Expression | MacroInvocationTargets.Statement)) == 0;
    }
}
