using System;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private ImmutableArray<Diagnostic> BindDiagnosticBodies(
        CompilationUnitSyntax root,
        bool requireCompleteDeclarations,
        DiagnosticBindingInstrumentation diagnosticInstrumentation,
        CancellationToken cancellationToken)
    {
        var phaseStart = Stopwatch.GetTimestamp();
        var binder = requireCompleteDeclarations
            ? GetRootBinderForCompleteDiagnostics(root)
            : GetBinderForIncrementalSemanticQuery(root);
        diagnosticInstrumentation.RecordBinderSelectionTicks(Stopwatch.GetTimestamp() - phaseStart);
        EnsureConstructorInitializersBound();

        var diagnosticsBuilder = ImmutableArray.CreateBuilder<Diagnostic>();
        if (!requireCompleteDeclarations &&
            TryCollectIncrementalDiagnostics(root, binder, diagnosticsBuilder, diagnosticInstrumentation, cancellationToken))
        {
            diagnosticInstrumentation.RecordIncrementalPass();
        }
        else
        {
            diagnosticInstrumentation.RecordFullPass();
            cancellationToken.ThrowIfCancellationRequested();
            if (!requireCompleteDeclarations)
            {
                phaseStart = Stopwatch.GetTimestamp();
                Compilation.EnsureSourceDeclarationsDeclared();
                EnsureDeclarations();
                diagnosticInstrumentation.RecordDeclarationTicks(Stopwatch.GetTimestamp() - phaseStart);
            }

            phaseStart = Stopwatch.GetTimestamp();
            ClearExecutableDiagnostics(root.Span, cancellationToken);
            diagnosticInstrumentation.RecordClearTicks(Stopwatch.GetTimestamp() - phaseStart);

            phaseStart = Stopwatch.GetTimestamp();
            if (Compilation.HasRunnableFileScopeCode(root))
            {
                EnsureTopLevelCompilationUnitBound(root, ensureSourceDeclarations: requireCompleteDeclarations, inferReturnTypeOnly: true);
            }
            TraverseDiagnosticBody(root, binder, requireCompleteDeclarations, cancellationToken);
            diagnosticInstrumentation.RecordTraverseTicks(Stopwatch.GetTimestamp() - phaseStart);

            cancellationToken.ThrowIfCancellationRequested();
            phaseStart = Stopwatch.GetTimestamp();
            DocumentationCommentValidator.Analyze(this, root, binder.Diagnostics);
            diagnosticInstrumentation.RecordDocumentationTicks(Stopwatch.GetTimestamp() - phaseStart);

            phaseStart = Stopwatch.GetTimestamp();
            var rootDiagnostics = EnumerateBinderDiagnostics(cancellationToken).ToImmutableArray();
            StoreBoundDiagnostics(root, rootDiagnostics);
            diagnosticsBuilder.AddRange(rootDiagnostics);
            diagnosticInstrumentation.RecordCollectTicks(Stopwatch.GetTimestamp() - phaseStart);
        }

        cancellationToken.ThrowIfCancellationRequested();
        phaseStart = Stopwatch.GetTimestamp();
        // Executable traversal intentionally skips signature syntax. Revalidate
        // parameter attributes on the diagnostic path, including local functions
        // and primary constructors, after their owning symbols are available.
        foreach (var parameter in root.DescendantNodes().OfType<ParameterSyntax>())
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (parameter.AttributeLists.Count == 0)
                continue;
            var parameterBinder = GetBinderForIncrementalSemanticQuery(parameter);
            BindDeclarationAttributeDiagnostics(parameter, parameterBinder, requireCompleteDeclarations, cancellationToken, diagnosticsBuilder);
        }

        AnalyzeDeclarationDiagnostics(root, diagnosticsBuilder, requireCompleteDeclarations, cancellationToken);
        diagnosticsBuilder.AddRange(_declarationDiagnostics.AsEnumerable());
        var diagnostics = diagnosticsBuilder
            .Distinct()
            .ToImmutableArray();
        diagnosticInstrumentation.RecordMaterializeTicks(Stopwatch.GetTimestamp() - phaseStart);

        return diagnostics;
    }

    private Binder GetRootBinderForCompleteDiagnostics(SyntaxNode root)
    {
        EnsureRootBinderCreated();
        return GetBinder(root);
    }

    private bool TryCollectIncrementalDiagnostics(CompilationUnitSyntax root, Binder rootBinder,
        ImmutableArray<Diagnostic>.Builder diagnostics, DiagnosticBindingInstrumentation instrumentation,
        CancellationToken cancellationToken)
    {
        if (Compilation.IsSemanticDiagnosticTransferBlocked(SyntaxTree))
            return false;

        var allOwners = DiagnosticOwners.GetOwners(root, IsRunnableFile(root));
        if (allOwners.Length == 0 || !TrySelectDiagnosticOwners(root, allOwners, cancellationToken, out var ownersToBind))
            return false;

        if (!TryAppendTransferredDiagnostics(allOwners, ownersToBind, diagnostics, cancellationToken))
        {
            if (ownersToBind.Length > 0)
                return false;

            CollectUncachedOwnerDiagnostics(root, rootBinder, allOwners, diagnostics, instrumentation, cancellationToken);
        }
        else
        {
            foreach (var owner in ownersToBind)
            {
                cancellationToken.ThrowIfCancellationRequested();
                ClearExecutableDiagnostics(owner.Span, cancellationToken);
                TraverseIncrementalOwner(root, rootBinder, owner, cancellationToken);

                var ownerDiagnostics = CollectBinderDiagnosticsForOwner(owner, cancellationToken);
                StoreBoundDiagnostics(owner, ownerDiagnostics);
                diagnostics.AddRange(ownerDiagnostics);
                StoreSemanticDiagnosticDescriptors(owner, ownerDiagnostics);
            }

            DocumentationCommentValidator.Analyze(this, root, rootBinder.Diagnostics);
        }

        // Include file-level diagnostics once, outside executable owners.
        foreach (var diagnostic in rootBinder.Diagnostics.AsEnumerable())
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (!ReferenceEquals(diagnostic.Location.SourceTree, SyntaxTree))
                continue;

            var span = diagnostic.Location.SourceSpan;
            var covered = false;
            foreach (var owner in allOwners)
            {
                if (owner.Span.IntersectsWith(span))
                {
                    covered = true;
                    break;
                }
            }

            if (!covered)
                diagnostics.Add(diagnostic);
        }

        return true;
    }

    private void TraverseIncrementalOwner(CompilationUnitSyntax root, Binder rootBinder, SyntaxNode owner,
        CancellationToken cancellationToken)
    {
        var isRoot = ReferenceEquals(owner, root);
        var binder = isRoot ? rootBinder : GetBinderForIncrementalSemanticQuery(owner);
        if (owner is GlobalStatementSyntax global)
            BindPrecedingGlobalStatementsForScope(root, global, binder, requireCompleteDeclarations: false);
        else if (isRoot && Compilation.HasRunnableFileScopeCode(root))
        {
            EnsureTopLevelCompilationUnitBound(root, ensureSourceDeclarations: false);
            BindGlobalStatementDeclarationsForScope(root, binder, requireCompleteDeclarations: false);
        }

        TraverseDiagnosticBody(owner, binder, requireCompleteDeclarations: false, cancellationToken);
    }

    private void CollectUncachedOwnerDiagnostics(CompilationUnitSyntax root, Binder rootBinder, SyntaxNode[] allOwners,
        ImmutableArray<Diagnostic>.Builder diagnostics, DiagnosticBindingInstrumentation instrumentation,
        CancellationToken cancellationToken)
    {
        var outerOwners = allOwners
            .Where(static owner => !owner.Ancestors().Any(IncrementalExecutableOwnerAnalyzer.IsExecutableOwnerNode))
            .ToArray();
        var ownersToBind = outerOwners.Where(owner => !TryGetCachedBoundDiagnostics(owner, out _)).ToArray();

        var phaseStart = Stopwatch.GetTimestamp();
        foreach (var owner in ownersToBind)
        {
            cancellationToken.ThrowIfCancellationRequested();
            ClearExecutableDiagnostics(owner.Span, cancellationToken);
        }

        instrumentation.RecordClearTicks(Stopwatch.GetTimestamp() - phaseStart);

        phaseStart = Stopwatch.GetTimestamp();
        foreach (var owner in ownersToBind)
        {
            cancellationToken.ThrowIfCancellationRequested();
            TraverseIncrementalOwner(root, rootBinder, owner, cancellationToken);
        }

        instrumentation.RecordTraverseTicks(Stopwatch.GetTimestamp() - phaseStart);

        phaseStart = Stopwatch.GetTimestamp();
        DocumentationCommentValidator.Analyze(this, root, rootBinder.Diagnostics);
        instrumentation.RecordDocumentationTicks(Stopwatch.GetTimestamp() - phaseStart);

        phaseStart = Stopwatch.GetTimestamp();
        AppendOwnerDiagnostics(outerOwners, ownersToBind, diagnostics, cancellationToken);
        instrumentation.RecordCollectTicks(Stopwatch.GetTimestamp() - phaseStart);
    }

    private void BindStatementAttributeSyntaxes(SyntaxNode statementNode, Binder parentBinder)
    {
        foreach (var attributeSyntax in statementNode.DescendantNodes().OfType<AttributeSyntax>())
        {
            if (attributeSyntax.IsMacroAttribute())
            {
                _ = GetMacroExpansion(attributeSyntax);
                continue;
            }

            var binder = GetBinder(attributeSyntax.Parent ?? statementNode, parentBinder);
            _ = GetAttributeBinder(binder).BindAttribute(attributeSyntax);
        }
    }
}
