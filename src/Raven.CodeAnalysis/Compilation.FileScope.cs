using System.Collections.Concurrent;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly ConcurrentDictionary<SyntaxTree, FileScopeInfo> _fileScopes = new();

    internal FileScopeInfo GetFileScopeInfo(CompilationUnitSyntax root)
        => root.SyntaxTree is { } tree
            ? _fileScopes.GetOrAdd(tree, static (_, unit) => FileScopeInfo.Collect(unit), root)
            : FileScopeInfo.Collect(root);

    internal IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(CompilationUnitSyntax compilationUnit)
        => GetBindableGlobalStatements(GetFileScopeInfo(compilationUnit));

    internal IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(FileScopeInfo scope)
        => scope.HasMacroCandidates ? GetBindableGlobalStatements(scope, GetMacroRegistry()) : scope.Globals;

    // FileScopeInfo separates functions from statements before macro filtering.
    internal bool HasRunnableFileScopeCode(CompilationUnitSyntax compilationUnit)
        => GetBindableGlobalStatements(compilationUnit).Count != 0;

    internal bool IsFileScopeLocalFunction(GlobalStatementSyntax globalStatement)
        => !IsSubmission && IsInRunnableFileScope(globalStatement);

    internal bool IsInRunnableFileScope(GlobalStatementSyntax globalStatement)
    {
        // A block namespace has its own members even in a file with executable code.
        var parent = globalStatement.Parent;
        if (parent is FileScopedNamespaceDeclarationSyntax)
            parent = parent.Parent;

        return parent is CompilationUnitSyntax unit && HasRunnableFileScopeCode(unit);
    }

    internal bool HasNonGlobalMembers(CompilationUnitSyntax compilationUnit)
        => GetFileScopeInfo(compilationUnit).HasNonGlobalMembers;

    internal static bool IsBindableGlobalStatement(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax
            && globalStatement.Statement is not FunctionStatementSyntax;

    internal static bool IsTopLevelFunctionMember(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax or NamespaceDeclarationSyntax
            && globalStatement.Statement is FunctionStatementSyntax;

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
