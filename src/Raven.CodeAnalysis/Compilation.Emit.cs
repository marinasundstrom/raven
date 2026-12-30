using System.Collections.Immutable;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface CompilationEmissionServices : LocalMacroCompilationServices
{
    Diagnostic? GetTargetOptionsDiagnostic(Compilation compilation);
    void EnsureSetup(Compilation compilation);
    void EnsureSourceDeclarationsComplete(Compilation compilation);
    Diagnostic? GetResolvedTargetDiagnostic(Compilation compilation);
    ICompilationEmitter GetEmitter(Compilation compilation);
}

public partial class Compilation
{
    public EmitResult Emit(Stream peStream, Stream? pdbStream = null)
        => Emit(peStream, pdbStream, diagnostics: null, emitOptions: null);

    public EmitResult Emit(Stream peStream, Stream? pdbStream, EmitOptions emitOptions)
        => Emit(peStream, pdbStream, diagnostics: null, emitOptions);

    internal EmitResult Emit(
        Stream peStream,
        Stream? pdbStream,
        ImmutableArray<Diagnostic>? diagnostics)
        => Emit(peStream, pdbStream, diagnostics, emitOptions: null);

    internal EmitResult Emit(
        Stream peStream,
        Stream? pdbStream,
        ImmutableArray<Diagnostic>? diagnostics,
        EmitOptions? emitOptions)
        => EmitWithServices(BootstrapCompilationServices.Instance, peStream, pdbStream, diagnostics, emitOptions);

    internal EmitResult EmitWithServices(CompilationEmissionServices services, Stream peStream,
        Stream? pdbStream, ImmutableArray<Diagnostic>? diagnostics, EmitOptions? emitOptions)
    {
        if (GetSetupDiagnostic(services) is { } setupDiagnostic)
        {
            var failedDiagnostics = diagnostics ?? ImmutableArray<Diagnostic>.Empty;
            if (!failedDiagnostics.Contains(setupDiagnostic))
                failedDiagnostics = failedDiagnostics.Add(setupDiagnostic);
            return new EmitResult(false, failedDiagnostics);
        }
        services.EnsureSourceDeclarationsComplete(this);

        var prepared = PrepareForEmission(services, diagnostics, out var effectiveDiagnostics);
        return prepared is null
            ? new EmitResult(false, effectiveDiagnostics)
            : prepared.EmitThroughTarget(services, peStream, pdbStream, effectiveDiagnostics, emitOptions);
    }

    internal Compilation? PrepareForEmission(LocalMacroCompilationServices services,
        ImmutableArray<Diagnostic>? diagnostics, out ImmutableArray<Diagnostic> effectiveDiagnostics)
    {
        // Workspace diagnostics can come from a separate analysis compilation.
        // Bind and validate this compilation before any backend consumes its bodies.
        var compilationDiagnostics = services.GetDiagnostics(this, null);
        effectiveDiagnostics = diagnostics is { } suppliedDiagnostics
            ? suppliedDiagnostics.Concat(compilationDiagnostics).Distinct().ToImmutableArray()
            : compilationDiagnostics;

        if (effectiveDiagnostics.Any(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error))
            return null;

        if (_macroSyntaxTrees.Length == 0 ||
            !(_syntaxTrees.Any(LocalMacroSyntaxClassifier.IsCompilerPluginTree) ||
              _macroSyntaxTrees.Any(LocalMacroSyntaxClassifier.IsCompilerPluginTree)))
            return this;

        var plugin = CreateMacroPluginCompilation(services);
        var pluginDiagnostics = services.GetDiagnostics(plugin, null);
        effectiveDiagnostics = effectiveDiagnostics.AddRange(pluginDiagnostics);
        return pluginDiagnostics.Any(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error)
            ? null
            : plugin;
    }

    private EmitResult EmitThroughTarget(
        CompilationEmissionServices services,
        Stream output,
        Stream? debugOutput,
        ImmutableArray<Diagnostic> diagnostics,
        EmitOptions? options)
    {
        // Supplied semantic diagnostics do not establish target compatibility.
        // Validate the emitting compilation's resolved contract before entering
        // any backend, including when emitting a lowered macro-plugin compilation.
        if (services.GetResolvedTargetDiagnostic(this) is { } diagnostic)
            return new EmitResult(false, diagnostics.Add(diagnostic));

        try
        {
            var result = options is { Backend: { } backend } selected
                ? backend.Emit(this, output, debugOutput, selected)
                : services.GetEmitter(this).Emit(output, debugOutput, options);
            return new EmitResult(result.Success, diagnostics.AddRange(result.Diagnostics));
        }
        catch (InvalidOperationException error) when (error.GetBaseException() is MissingSynthesizedRuntimeMemberException missing)
        {
            // The CLI code generator adds method context around body-construction errors.
            return new EmitResult(false, diagnostics.Add(missing.Diagnostic));
        }
    }

    private Compilation CreateMacroPluginCompilation(LocalMacroCompilationServices services)
    {
        var references = EnsureMacroContractsReference(_references);
        var options = Options.WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
        var signatures = _macroSignatureCompilation ?? new Compilation(
            $"{AssemblyName}.MacroSignatures", _macroSyntaxTrees, [], references, _macroReferences, options);
        var trees = new SyntaxTree[_syntaxTrees.Length + _macroSyntaxTrees.Length];
        Array.Copy(_syntaxTrees, trees, _syntaxTrees.Length);
        for (var i = 0; i < _macroSyntaxTrees.Length; i++)
        {
            var tree = _macroSyntaxTrees[i];
            trees[_syntaxTrees.Length + i] = MacroLowering.Lower(tree, services.GetModel(signatures, tree));
        }

        return new Compilation(AssemblyName, trees, [], references, _macroReferences, options);
    }
}
