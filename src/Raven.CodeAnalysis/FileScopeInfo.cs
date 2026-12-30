using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class FileScopeInfo(IReadOnlyList<GlobalStatementSyntax> globals,
    ImmutableArray<GlobalStatementSyntax> functions, bool hasMain, bool hasNonGlobalMembers, bool hasMacroCandidates)
{
    internal IReadOnlyList<GlobalStatementSyntax> Globals { get; } = globals;
    internal ImmutableArray<GlobalStatementSyntax> Functions { get; } = functions;
    internal bool HasMain { get; } = hasMain;
    internal bool HasNonGlobalMembers { get; } = hasNonGlobalMembers;
    internal bool HasMacroCandidates { get; } = hasMacroCandidates;

    internal static FileScopeInfo Collect(CompilationUnitSyntax root)
    {
        var globals = ImmutableArray.CreateBuilder<GlobalStatementSyntax>();
        ImmutableArray<GlobalStatementSyntax>.Builder? functions = null;
        var hasMain = false;
        var hasNonGlobalMembers = false;
        var hasMacroCandidates = false;

        Visit(root.Members);
        return new FileScopeInfo(globals.DrainToImmutable(), functions?.DrainToImmutable() ?? [],
            hasMain, hasNonGlobalMembers, hasMacroCandidates);

        void Visit(SyntaxList<MemberDeclarationSyntax> members)
        {
            foreach (var member in members)
            {
                switch (member)
                {
                    case GlobalStatementSyntax global when Compilation.IsBindableGlobalStatement(global):
                        globals.Add(global);
                        if (global.Statement is ExpressionStatementSyntax { Expression: FreestandingMacroExpressionSyntax })
                            hasMacroCandidates = true;
                        break;
                    case GlobalStatementSyntax global when Compilation.IsTopLevelFunctionMember(global):
                        (functions ??= ImmutableArray.CreateBuilder<GlobalStatementSyntax>()).Add(global);
                        hasNonGlobalMembers = true;
                        if (global.Statement is FunctionStatementSyntax { Identifier.ValueText: "Main" })
                            hasMain = true;
                        break;
                    case BaseNamespaceDeclarationSyntax ns:
                        if (ns is not FileScopedNamespaceDeclarationSyntax)
                            hasNonGlobalMembers = true;
                        Visit(ns.Members);
                        break;
                    default:
                        hasNonGlobalMembers = true;
                        break;
                }
            }
        }
    }
}
