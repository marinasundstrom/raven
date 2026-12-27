using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    public ImmutableArray<Diagnostic> GetDiagnostics(CompilationWithAnalyzersOptions? analyzerOptions = null, CancellationToken cancellationToken = default)
    {
        var diagnostics = new List<Diagnostic>();

        cancellationToken.ThrowIfCancellationRequested();
        if (!TryEnsureSetup(out var setupDiagnostic))
            return [setupDiagnostic!];

        if (GetTargetCoreConfigurationDiagnostic() is { } targetDiagnostic)
            Add(targetDiagnostic);

        foreach (var diagnostic in CallableDeclarations.Diagnostics)
            Add(diagnostic);

        foreach (var diagnostic in _generatorDiagnostics)
            Add(diagnostic);

        foreach (var diagnostic in _macroPartitionDiagnostics)
            Add(diagnostic);

        foreach (var syntaxTree in SyntaxTrees)
        {
            cancellationToken.ThrowIfCancellationRequested();
            AddTreeDiagnostics(syntaxTree);
        }

        AddMultipleFileScopeCodeDiagnostics();

        cancellationToken.ThrowIfCancellationRequested();
        foreach (var diagnostic in GetMacroRegistry().Diagnostics)
            Add(diagnostic);

        cancellationToken.ThrowIfCancellationRequested();
        var entryPointDiagnostics = GetEntryPointDiagnostics(cancellationToken);
        foreach (var diagnostic in entryPointDiagnostics)
            Add(diagnostic);

        diagnostics.RemoveAll(ShouldSuppressAsyncLacksAwait);

        if (!IsSubmission
            && Options.OutputKind == OutputKind.ConsoleApplication
            && entryPointDiagnostics.IsDefaultOrEmpty
            && GetEntryPoint(cancellationToken) is null)
        {
            Add(Diagnostic.Create(CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint, Location.None));
        }

        if (Options.AllowUnsafe)
            Add(Diagnostic.Create(CompilerDiagnostics.UnsafeModeEnabled, Location.None));

        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        void AddTreeDiagnostics(SyntaxTree syntaxTree)
        {
            foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
            {
                cancellationToken.ThrowIfCancellationRequested();
                Add(diagnostic);
            }

            var model = GetSemanticModel(syntaxTree);
            foreach (var diagnostic in model.GetDiagnostics(cancellationToken))
            {
                cancellationToken.ThrowIfCancellationRequested();
                Add(diagnostic);
            }
        }

        void AddMultipleFileScopeCodeDiagnostics()
        {
            var executableGlobalsByTree = SyntaxTrees
                .Select(tree => tree.GetRoot(cancellationToken))
                .OfType<CompilationUnitSyntax>()
                .Select(root => GetBindableGlobalStatements(root)
                    .FirstOrDefault(static global => global.Statement is not FunctionStatementSyntax))
                .Where(static global => global is not null)
                .ToArray();

            if (executableGlobalsByTree.Length <= 1)
                return;

            foreach (var global in executableGlobalsByTree)
                Add(Diagnostic.Create(CompilerDiagnostics.FileScopedCodeMultipleFiles, global!.GetLocation()));
        }

        void Add(Diagnostic diagnostic)
        {
            var mapped = ApplyCompilationOptions(diagnostic, analyzerOptions?.ReportSuppressedDiagnostics ?? false, cancellationToken);
            if (mapped is not null)
                diagnostics.Add(mapped);
        }

        bool ShouldSuppressAsyncLacksAwait(Diagnostic diagnostic)
        {
            if (diagnostic.Id != CompilerDiagnostics.AsyncLacksAwait.Id)
                return false;

            var sourceTree = diagnostic.Location.SourceTree;
            if (sourceTree is null)
                return false;

            var root = sourceTree.GetRoot(cancellationToken);
            var node = root.FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);

            var asyncNode = node.AncestorsAndSelf()
                .FirstOrDefault(n => n is FunctionStatementSyntax or MethodDeclarationSyntax or AccessorDeclarationSyntax);

            if (asyncNode is null)
                return false;

            var model = GetSemanticModel(sourceTree);
            SyntaxNode? bodySyntax = asyncNode switch
            {
                FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody?.Expression,
                MethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody?.Expression,
                AccessorDeclarationSyntax accessor => (SyntaxNode?)accessor.Body ?? accessor.ExpressionBody?.Expression,
                _ => null,
            };

            if (bodySyntax is null)
                return false;

            if (asyncNode is AccessorDeclarationSyntax accessorDeclaration &&
                ShouldSuppressAwaitlessTaskAccessor(model, accessorDeclaration, bodySyntax))
            {
                return true;
            }

            var hasAwaitSyntax = ContainsAwaitExpressionOutsideNestedFunctions(bodySyntax);
            var hasAwaitBound = model.GetBoundNode(bodySyntax) is BoundNode bound && AsyncLowerer.ContainsAwait(bound);

            return hasAwaitSyntax || hasAwaitBound;
        }
    }

    public ImmutableArray<Diagnostic> GetDiagnostics(
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        var isConsumerTree = SyntaxTrees.Contains(syntaxTree);
        var isMacroTree = MacroSyntaxTrees.Contains(syntaxTree);
        if (!isConsumerTree && !isMacroTree)
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        var diagnostics = new List<Diagnostic>();

        cancellationToken.ThrowIfCancellationRequested();
        if (!TryEnsureSetup(out var setupDiagnostic))
            return [setupDiagnostic!];

        if (isMacroTree)
        {
            foreach (var diagnostic in _macroPartitionDiagnostics)
            {
                cancellationToken.ThrowIfCancellationRequested();
                if (BelongsToTree(diagnostic, syntaxTree))
                    Add(diagnostic);
            }

            return diagnostics
                .OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance)
                .ToImmutableArray();
        }

        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            Add(diagnostic);
        }

        var model = GetSemanticModel(syntaxTree);
        foreach (var diagnostic in model.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            Add(diagnostic);
        }

        foreach (var diagnostic in GetMacroRegistry().Diagnostics)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (BelongsToTree(diagnostic, syntaxTree))
                Add(diagnostic);
        }

        foreach (var diagnostic in GetEntryPointDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (BelongsToTree(diagnostic, syntaxTree))
                Add(diagnostic);
        }

        diagnostics.RemoveAll(ShouldSuppressAsyncLacksAwait);
        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        void Add(Diagnostic diagnostic)
        {
            var mapped = ApplyCompilationOptions(diagnostic, analyzerOptions?.ReportSuppressedDiagnostics ?? false, cancellationToken);
            if (mapped is not null)
                diagnostics.Add(mapped);
        }

        bool ShouldSuppressAsyncLacksAwait(Diagnostic diagnostic)
        {
            if (diagnostic.Id != CompilerDiagnostics.AsyncLacksAwait.Id)
                return false;

            var sourceTree = diagnostic.Location.SourceTree;
            if (sourceTree is null || !ReferenceEquals(sourceTree, syntaxTree))
                return false;

            var root = sourceTree.GetRoot(cancellationToken);
            var node = root.FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);

            var asyncNode = node.AncestorsAndSelf()
                .FirstOrDefault(n => n is FunctionStatementSyntax or MethodDeclarationSyntax or AccessorDeclarationSyntax);

            if (asyncNode is null)
                return false;

            SyntaxNode? bodySyntax = asyncNode switch
            {
                FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody?.Expression,
                MethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody?.Expression,
                AccessorDeclarationSyntax accessor => (SyntaxNode?)accessor.Body ?? accessor.ExpressionBody?.Expression,
                _ => null,
            };

            if (bodySyntax is null)
                return false;

            if (asyncNode is AccessorDeclarationSyntax accessorDeclaration &&
                ShouldSuppressAwaitlessTaskAccessor(model, accessorDeclaration, bodySyntax))
            {
                return true;
            }

            var hasAwaitSyntax = ContainsAwaitExpressionOutsideNestedFunctions(bodySyntax);
            var hasAwaitBound = model.GetBoundNode(bodySyntax) is BoundNode bound && AsyncLowerer.ContainsAwait(bound);

            return hasAwaitSyntax || hasAwaitBound;
        }

        static bool BelongsToTree(Diagnostic diagnostic, SyntaxTree syntaxTree)
        {
            if (ReferenceEquals(diagnostic.Location.SourceTree, syntaxTree))
                return true;

            var diagnosticPath = diagnostic.Location.GetLineSpan().Path;
            return !string.IsNullOrWhiteSpace(diagnosticPath) &&
                   !string.IsNullOrWhiteSpace(syntaxTree.FilePath) &&
                   string.Equals(diagnosticPath, syntaxTree.FilePath, StringComparison.OrdinalIgnoreCase);
        }

    }

    private bool ShouldSuppressAwaitlessTaskAccessor(SemanticModel model, AccessorDeclarationSyntax accessor, SyntaxNode bodySyntax)
    {
        if (model.GetDeclaredSymbol(accessor) is not IMethodSymbol method ||
            method.ReturnType is not { TypeKind: not TypeKind.Error } returnType ||
            AsyncReturnTypeUtilities.ExtractAsyncResultType(this, returnType) is not
            { SpecialType: SpecialType.System_Unit or SpecialType.System_Void })
        {
            return false;
        }

        if (model.GetBoundNode(bodySyntax) is not BoundBlockStatement block)
            return false;

        return block.Statements
            .OfType<BoundReturnStatement>()
            .Any(returnStatement =>
                returnStatement.Expression?.Type is { TypeKind: not TypeKind.Error } expressionType &&
                ClassifyConversion(expressionType, returnType, includeUserDefined: true).Exists);
    }

    internal ImmutableArray<Diagnostic> GetDocumentDiagnostics(
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        var diagnostics = new List<Diagnostic>();

        cancellationToken.ThrowIfCancellationRequested();
        if (!TryEnsureSetup(out var setupDiagnostic))
            return [setupDiagnostic!];

        var semanticTrees = GetDocumentSemanticTrees(syntaxTree);
        if (semanticTrees.IsDefaultOrEmpty)
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            Add(diagnostic);
        }

        foreach (var semanticTree in semanticTrees)
        {
            if (_macroSyntaxTrees.Contains(semanticTree))
            {
                foreach (var diagnostic in GetDiagnostics(
                             semanticTree,
                             analyzerOptions,
                             cancellationToken))
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    Add(diagnostic);
                }

                continue;
            }

            var model = GetSemanticModel(semanticTree);
            foreach (var diagnostic in model.GetDocumentDiagnostics(cancellationToken))
            {
                cancellationToken.ThrowIfCancellationRequested();
                Add(diagnostic);
            }
        }

        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        void Add(Diagnostic diagnostic)
        {
            var mapped = ApplyCompilationOptions(diagnostic, analyzerOptions?.ReportSuppressedDiagnostics ?? false, cancellationToken);
            if (mapped is not null)
                diagnostics.Add(mapped);
        }
    }

    private ImmutableArray<SyntaxTree> GetDocumentSemanticTrees(SyntaxTree authoredTree)
    {
        var trees = ImmutableArray.CreateBuilder<SyntaxTree>(2);
        if (_authoredSyntaxTrees.Contains(authoredTree) || _macroSyntaxTrees.Contains(authoredTree))
            Add(authoredTree);

        var filePath = authoredTree.FilePath;
        if (!string.IsNullOrWhiteSpace(filePath))
        {
            AddMatchingPath(_authoredSyntaxTrees);
            AddMatchingPath(_macroSyntaxTrees);
        }

        if (trees.Count == 0)
        {
            var partition = LocalMacroSyntaxClassifier.Partition(authoredTree);
            AddEquivalent(partition.ConsumerTree, _authoredSyntaxTrees);
            AddEquivalent(partition.MacroTree, _macroSyntaxTrees);
        }

        return trees.ToImmutable();

        void AddMatchingPath(IEnumerable<SyntaxTree> candidates)
        {
            foreach (var candidate in candidates)
            {
                if (string.Equals(candidate.FilePath, filePath, StringComparison.OrdinalIgnoreCase))
                    Add(candidate);
            }
        }

        void AddEquivalent(SyntaxTree? projectedTree, IEnumerable<SyntaxTree> candidates)
        {
            if (projectedTree is null)
                return;

            var projectedText = projectedTree.GetText()?.ToString();
            if (projectedText is null)
                return;

            var candidate = candidates.FirstOrDefault(tree =>
                string.Equals(tree.GetText()?.ToString(), projectedText, StringComparison.Ordinal));
            if (candidate is not null)
                Add(candidate);
        }

        void Add(SyntaxTree tree)
        {
            if (!trees.Contains(tree))
                trees.Add(tree);
        }
    }

    public ImmutableArray<Diagnostic> GetSyntaxDiagnostics(
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        if (!SyntaxTrees.Contains(syntaxTree))
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        var diagnostics = new List<Diagnostic>();

        cancellationToken.ThrowIfCancellationRequested();

        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            var mapped = ApplyCompilationOptions(diagnostic, analyzerOptions?.ReportSuppressedDiagnostics ?? false, cancellationToken);
            if (mapped is not null)
                diagnostics.Add(mapped);
        }

        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();
    }

    internal Diagnostic? ApplyCompilationOptions(
        Diagnostic diagnostic,
        bool reportSuppressedDiagnostics = false,
        CancellationToken cancellationToken = default)
    {
        if (!Options.EnableSuggestions &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.OriginalCodeKey) &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.RewrittenCodeKey))
        {
            return null;
        }

        var mappedDiagnostic = diagnostic;
        var isSuppressed = false;

        var hasConfiguredReport = TryGetReportDiagnostic(diagnostic.Descriptor.Id, out var report);

        if (!diagnostic.Descriptor.IsEnabledByDefault &&
            (!hasConfiguredReport || report == ReportDiagnostic.Default))
        {
            isSuppressed = true;
        }

        if (hasConfiguredReport)
        {
            if (report == ReportDiagnostic.Suppress)
                isSuppressed = true;

            if (!isSuppressed && report != ReportDiagnostic.Default)
            {
                var severity = report switch
                {
                    ReportDiagnostic.Error => DiagnosticSeverity.Error,
                    ReportDiagnostic.Warn => DiagnosticSeverity.Warning,
                    ReportDiagnostic.Info => DiagnosticSeverity.Info,
                    ReportDiagnostic.Hidden => DiagnosticSeverity.Hidden,
                    _ => mappedDiagnostic.Severity
                };

                if (severity != mappedDiagnostic.Severity)
                    mappedDiagnostic = mappedDiagnostic.WithSeverity(severity);
            }
        }

        if (IsSuppressedInSource(mappedDiagnostic))
            isSuppressed = true;

        if (isSuppressed)
            return reportSuppressedDiagnostics ? mappedDiagnostic.WithSuppression(true) : null;

        return mappedDiagnostic;

        bool IsSuppressedInSource(Diagnostic candidate)
        {
            var sourceTree = candidate.Location.SourceTree;
            if (sourceTree is null)
                return false;

            var suppressionMap = _sourceDiagnosticSuppressionMaps.GetOrAdd(
                sourceTree,
                static syntaxTree => SourceDiagnosticSuppressionMap.Create(syntaxTree));

            return suppressionMap.IsSuppressed(candidate);
        }

        bool TryGetReportDiagnostic(string diagnosticId, out ReportDiagnostic mappedReport)
        {
            if (Options.SpecificDiagnosticOptions.TryGetValue(diagnosticId, out mappedReport))
                return true;

            return Options.SpecificDiagnosticOptions.TryGetValue("*", out mappedReport);
        }
    }
}
