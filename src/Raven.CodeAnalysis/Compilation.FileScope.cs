using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly ConcurrentDictionary<SyntaxTree, FileScopeInfo> _fileScopes = new();

    internal sealed class FileScopeInfo(IReadOnlyList<GlobalStatementSyntax> globals, bool hasMain,
        bool hasNonGlobalMembers, bool hasMacroCandidates)
    {
        internal IReadOnlyList<GlobalStatementSyntax> Globals { get; } = globals;
        internal bool HasMain { get; } = hasMain;
        internal bool HasNonGlobalMembers { get; } = hasNonGlobalMembers;
        internal bool HasMacroCandidates { get; } = hasMacroCandidates;
    }

    internal FileScopeInfo GetFileScopeInfo(CompilationUnitSyntax root)
        => root.SyntaxTree is { } tree
            ? _fileScopes.GetOrAdd(tree, static (_, unit) => CollectFileScope(unit), root)
            : CollectFileScope(root);

    internal bool HasNonGlobalMembers(CompilationUnitSyntax compilationUnit)
        => GetFileScopeInfo(compilationUnit).HasNonGlobalMembers;

    internal static bool IsBindableGlobalStatement(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax
            && globalStatement.Statement is not FunctionStatementSyntax;

    internal static bool IsTopLevelFunctionMember(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax or NamespaceDeclarationSyntax
            && globalStatement.Statement is FunctionStatementSyntax;

    private static FileScopeInfo CollectFileScope(CompilationUnitSyntax root)
    {
        var globals = ImmutableArray.CreateBuilder<GlobalStatementSyntax>();
        var hasMain = false;
        var hasNonGlobalMembers = false;
        var hasMacroCandidates = false;

        Visit(root.Members);
        return new FileScopeInfo(globals.ToImmutable(), hasMain, hasNonGlobalMembers, hasMacroCandidates);

        void Visit(SyntaxList<MemberDeclarationSyntax> members)
        {
            foreach (var member in members)
            {
                switch (member)
                {
                    case GlobalStatementSyntax global when IsBindableGlobalStatement(global):
                        globals.Add(global);
                        if (global.Statement is ExpressionStatementSyntax { Expression: FreestandingMacroExpressionSyntax })
                            hasMacroCandidates = true;
                        break;
                    case GlobalStatementSyntax global when IsTopLevelFunctionMember(global):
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

    internal static bool ContainsAwaitExpressionOutsideNestedFunctions(StatementSyntax statement)
        => ContainsAwaitExpressionOutsideNestedFunctions((SyntaxNode)statement);

    internal static bool ContainsAwaitExpressionOutsideNestedFunctions(SyntaxNode node)
        => ContainsOutsideNestedFunctions(node, BodyFeature.Await);

    internal static bool ContainsYieldOutsideNestedFunctions(SyntaxNode node)
        => ContainsOutsideNestedFunctions(node, BodyFeature.Yield);

    internal static bool ContainsNonUnitReturnOutsideNestedFunctions(StatementSyntax statement)
        => ContainsOutsideNestedFunctions(statement, BodyFeature.ValueReturn);

    private enum BodyFeature
    {
        Await,
        Yield,
        ValueReturn
    }

    private static bool ContainsOutsideNestedFunctions(SyntaxNode node, BodyFeature feature)
    {
        if (node is FunctionStatementSyntax or FunctionExpressionSyntax)
            return false;

        if (feature == BodyFeature.ValueReturn && node is ReturnStatementSyntax result)
            return result.Expression is not (null or UnitExpressionSyntax);

        if (feature == BodyFeature.Await &&
            (node.Kind == SyntaxKind.AwaitExpression || node is ForStatementSyntax { AwaitKeyword.Kind: SyntaxKind.AwaitKeyword }))
            return true;

        if (feature == BodyFeature.Yield && node is YieldStatementSyntax or YieldExpressionSyntax)
            return true;

        foreach (var child in node.ChildNodes())
        {
            if (ContainsOutsideNestedFunctions(child, feature))
                return true;
        }

        return false;
    }
}
