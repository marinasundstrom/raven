using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface SubmissionDeclarationServices
{
    void EnsureBindingReady();
    void EnsureSourceDeclarationsComplete();
    void DeclareFunctions(CompilationUnitSyntax root);
    void BindProgram(CompilationUnitSyntax root);
    IReadOnlyList<GlobalStatementSyntax> GetBindableGlobals(FileScopeInfo scope);
    FileScopeInfo GetFileScope(CompilationUnitSyntax root);
    Symbol? GetDeclaredSymbol(SyntaxNode node);
}

public partial class SemanticModel
{
    internal ImmutableArray<Symbol> GetSubmissionDeclarations()
        => GetSubmissionDeclarations(new SubmissionBinding(this));

    internal ImmutableArray<Symbol> GetSubmissionDeclarations<T>(T services) where T : SubmissionDeclarationServices
    {
        if (!Compilation.IsSubmission)
            return [];

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        services.EnsureBindingReady();
        services.EnsureSourceDeclarationsComplete();
        var root = SyntaxTree.GetRoot();
        services.DeclareFunctions(root);
        services.BindProgram(root);

        var scope = services.GetFileScope(root);
        var declarations = ImmutableArray.CreateBuilder<Symbol>();
        foreach (var global in services.GetBindableGlobals(scope))
        {
            if (global.Statement is not LocalDeclarationStatementSyntax local)
                continue;

            foreach (var declarator in local.Declaration.Declarators)
                if (services.GetDeclaredSymbol(declarator) is LocalSymbol variable)
                    declarations.Add(variable);
        }

        foreach (var global in scope.Functions)
            if (services.GetDeclaredSymbol(global.Statement) is MethodSymbol method)
                declarations.Add(method);

        return declarations.DrainToImmutable();
    }

    private readonly struct SubmissionBinding(SemanticModel model) : SubmissionDeclarationServices
    {
        public void EnsureBindingReady() => model.EnsureBindingReady();
        public void EnsureSourceDeclarationsComplete() => model.Compilation.EnsureSourceDeclarationsComplete();
        public void DeclareFunctions(CompilationUnitSyntax root) => model.EnsureTopLevelFunctionDeclarations(root);
        public void BindProgram(CompilationUnitSyntax root) => model.EnsureTopLevelCompilationUnitBound(root);
        public IReadOnlyList<GlobalStatementSyntax> GetBindableGlobals(FileScopeInfo scope)
            => model.Compilation.GetBindableGlobalStatements(scope);
        public FileScopeInfo GetFileScope(CompilationUnitSyntax root) => model.Compilation.GetFileScopeInfo(root);
        public Symbol? GetDeclaredSymbol(SyntaxNode node) => model.GetDeclaredSymbol(node);
    }
}
