using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LocalMacroCompilationServices
{
    ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree);
    MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree);
    EmitResult Emit(Compilation compilation, Stream image);
}

public partial class Compilation
{
    internal ImmutableArray<Diagnostic> MacroPartitionDiagnostics => _macroPartitionDiagnostics;

    private Compilation? _macroSignatureCompilation;

    internal MacroReference? InitializeLocalMacros(LocalMacroCompilationServices services)
    {
        if (_macroSyntaxTrees.Length == 0)
            return null;

        var references = EnsureMacroContractsReference(_references);
        EnsureMacroSignatureCompilation(references);
        var signatures = _macroSignatureCompilation!;
        if (!RequiresLocalMacroActivation())
        {
            _macroPartitionDiagnostics = RewriteLocalMacroDependencyCycles(
                services, services.GetDiagnostics(signatures, null));
            return null;
        }

        if (_localMacroPartitionArtifact is { } reusedArtifact)
        {
            _macroPartitionDiagnostics = reusedArtifact.GetDiagnostics(_macroSyntaxTrees);
            if (HasReusedLocalMacroPartition)
                PerformanceInstrumentation.Macros.RecordLocalPartitionReuse();
            return reusedArtifact.Reference;
        }

        var signatureDiagnostics = RewriteLocalMacroDependencyCycles(
            services, services.GetDiagnostics(signatures, null));
        var macroTreesToCompile = _macroSyntaxTrees;
        var macroImplementationCompilation = signatures;
        if (signatureDiagnostics.Any(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error))
        {
            macroTreesToCompile = LocalMacroSyntaxClassifier.RecoverValidTrees(_macroSyntaxTrees, signatureDiagnostics);
            if (macroTreesToCompile.Length == 0)
                return CompleteFailedLocalMacroPartition(signatureDiagnostics);

            macroImplementationCompilation = new Compilation(
                $"{AssemblyName}.MacroSignatures",
                macroTreesToCompile,
                [],
                references,
                _macroReferences,
                Options.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
            var remainingDiagnostics = services.GetDiagnostics(macroImplementationCompilation, null);
            if (remainingDiagnostics.Any(static diagnostic =>
                    diagnostic.Severity == DiagnosticSeverity.Error))
            {
                return CompleteFailedLocalMacroPartition(
                    signatureDiagnostics.AddRange(remainingDiagnostics), macroTreesToCompile);
            }
        }

        var loweredMacroTrees = macroTreesToCompile
            .Select(tree => MacroLowering.Lower(tree, services.GetModel(macroImplementationCompilation, tree)))
            .ToArray();
        var partition = new Compilation(
            $"{AssemblyName}.Macros",
            loweredMacroTrees,
            [],
            references,
            _macroReferences,
            Options.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));

        using var image = new MemoryStream();
        var emitResult = services.Emit(partition, image);
        _macroPartitionDiagnostics = LocalMacroDiagnostics.Combine(
            signatureDiagnostics, RewriteLocalMacroDependencyCycles(services, emitResult.Diagnostics),
            _macroSyntaxTrees, loweredMacroTrees);
        PerformanceInstrumentation.Macros.RecordLocalPartitionCompilation();

        var reference = emitResult.Success
            ? MacroReference.CreateFromImage(
                image.ToArray(),
                display: $"{AssemblyName} (local macro partition)")
            : null;
        StoreLocalMacroPartition(new LocalMacroPartitionArtifact(
            reference,
            _macroPartitionDiagnostics,
            _macroSyntaxTrees, macroTreesToCompile, loweredMacroTrees));
        return reference;
    }

    private Compilation? _methodHeaderCompilation;

    internal bool IsMethodHeaderCompilation { get; private init; }

    internal Compilation GetMethodHeaderCompilation()
        => System.Threading.LazyInitializer.EnsureInitialized(ref _methodHeaderCompilation, () =>
            new Compilation(AssemblyName, _syntaxTrees, [], _references, MacroReferences.ToArray(),
                Options, _generatorDiagnostics, ScriptCompilationInfo)
            { IsMethodHeaderCompilation = true });

    private void EnsureMacroSignatureCompilation(MetadataReference[]? references = null)
    {
        if (_macroSignatureCompilation is not null || _macroSyntaxTrees.Length == 0)
            return;

        _macroSignatureCompilation = new Compilation(
            $"{AssemblyName}.MacroSignatures",
            _macroSyntaxTrees,
            [],
            references ?? EnsureMacroContractsReference(_references),
            _macroReferences,
            Options.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
    }

    internal bool TryResolveLocalMacroDeclarationSymbol(
        SyntaxNode context,
        string macroName,
        int arity,
        [NotNullWhen(true)] out MacroDeclarationSymbol? symbol,
        out bool isAmbiguous)
    {
        EnsureSetup();

        symbol = ResolveLocalMacroDeclarationSymbol(
            BootstrapCompilationServices.Instance, context, macroName, arity, out isAmbiguous);
        return symbol is not null;
    }

    internal MacroDeclarationSymbol? ResolveLocalMacroDeclarationSymbol(
        LocalMacroCompilationServices services, SyntaxNode context, string macroName, int arity,
        out bool isAmbiguous)
    {
        isAmbiguous = false;
        MacroDeclarationSymbol? match = null;
        var qualified = MacroRegistry.IsQualifiedName(macroName);
        var normalizedName = qualified ? macroName.Replace("::", ".", StringComparison.Ordinal) : macroName;
        var attribute = context is AttributeSyntax;
        foreach (var tree in _macroSyntaxTrees)
        {
            var model = services.GetModel(this, tree);
            foreach (var node in tree.GetRoot().DescendantNodes())
            {
                if (node is not MacroDeclarationSyntax declaration ||
                    model.GetDeclaredSymbol(declaration) is not MacroDeclarationSymbol candidate ||
                    candidate.Arity != arity)
                    continue;

                var allowSuffix = attribute && candidate.ApplicationKind == MacroApplicationKind.Attached;
                if (qualified)
                {
                    if (!MacroNaming.MatchesDeclaredName(candidate.CanonicalName, normalizedName, allowSuffix))
                        continue;
                }
                else
                {
                    if (!MacroNaming.MatchesDeclaredName(candidate.Name, macroName, allowSuffix) &&
                        !string.Equals(MacroLowering.GetMacroAlias(declaration), macroName, StringComparison.Ordinal))
                        continue;

                    if (!MacroRegistry.IsNamespaceInScope(SyntaxTrees, context, MacroRegistry.GetNamespace(candidate.CanonicalName)))
                        continue;
                }

                if (match is not null)
                {
                    isAmbiguous = true;
                    return null;
                }

                match = candidate;
            }
        }

        return match;
    }

    private MacroReference? CompleteFailedLocalMacroPartition(
        ImmutableArray<Diagnostic> diagnostics, SyntaxTree[]? implementation = null)
    {
        _macroPartitionDiagnostics = diagnostics;
        StoreLocalMacroPartition(new LocalMacroPartitionArtifact(
            null, diagnostics, _macroSyntaxTrees, implementation));
        PerformanceInstrumentation.Macros.RecordLocalPartitionCompilation();
        return null;
    }

    private ImmutableArray<Diagnostic> RewriteLocalMacroDependencyCycles(
        LocalMacroCompilationServices services, ImmutableArray<Diagnostic> diagnostics)
    {
        if (_syntaxTrees.Length == 0 || diagnostics.IsDefaultOrEmpty)
            return diagnostics;

        return LocalMacroDiagnostics.RewriteDependencyCycles(_macroSyntaxTrees, diagnostics, ProbeMacroDependencies(services));
    }

    private IEnumerable<Diagnostic> ProbeMacroDependencies(LocalMacroCompilationServices services)
    {
        var probeCompilation = new Compilation(
            $"{AssemblyName}.MacroDependencyProbe",
            _macroSyntaxTrees.Concat(_syntaxTrees).ToArray(),
            [],
            EnsureMacroContractsReference(_references),
            _macroReferences,
            Options.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        foreach (var tree in _macroSyntaxTrees)
        {
            foreach (var diagnostic in services.GetDiagnostics(probeCompilation, tree))
                yield return diagnostic;
        }
    }

    private static MetadataReference[] EnsureMacroContractsReference(
        MetadataReference[] references)
    {
        var path = typeof(IMacroDefinition).Assembly.Location;
        if (string.IsNullOrWhiteSpace(path))
            return references;

        foreach (var reference in references)
        {
            if (reference is PortableExecutableReference file &&
                (string.Equals(file.FilePath, path, StringComparison.OrdinalIgnoreCase) ||
                 MacroAssemblyMetadata.IsContractsAssembly(file.FilePath)))
            {
                return references;
            }
        }

        return [.. references, MetadataReference.CreateFromFile(path)];
    }
}
