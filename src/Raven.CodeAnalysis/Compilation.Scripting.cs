using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Scripting;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : SubmissionServices
{
    private SubmissionCompilationState? _submissionState;

    // The session supplies runtime identities before metadata setup reads earlier submissions.
    internal void RegisterSubmissionAssemblies(ImmutableDictionary<string, System.Reflection.Assembly> assemblies) =>
        _target.HostRuntime.RegisterSubmissionAssemblies(assemblies);

    internal SubmissionCompilationState SubmissionState
    {
        get
        {
            if (Volatile.Read(ref _submissionState) is { } current)
                return current;

            var created = new SubmissionCompilationState(this);
            return Interlocked.CompareExchange(ref _submissionState, created, null) ?? created;
        }
    }

    internal ImmutableArray<Symbol> GetPreviousSubmissionDeclarations()
        => IsSubmission ? SubmissionState.GetPreviousDeclarations() : ImmutableArray<Symbol>.Empty;

    internal bool TryGetSubmissionVariable(LocalSymbol local, [NotNullWhen(true)] out SubmissionVariableSymbol? variable)
    {
        if (!IsSubmission)
        {
            variable = null;
            return false;
        }

        return SubmissionState.TryGetVariable(local, out variable);
    }

    internal int SubmissionVariableCount
        => SubmissionState.VariableCount;

    internal bool IsPreviousSubmissionAssembly(AssemblySymbol? assembly)
    {
        return IsSubmission && SubmissionState.IsPreviousAssembly(assembly);
    }

    SubmissionCompilationState? SubmissionServices.Previous => ScriptCompilationInfo?.PreviousScriptCompilation?.SubmissionState;

    MetadataReference? SubmissionServices.PreviousReference => ScriptCompilationInfo?.PreviousScriptCompilationReference;

    AssemblySymbol? SubmissionServices.ResolveReference(MetadataReference reference) =>
        GetAssemblyOrModuleSymbol(reference) as AssemblySymbol;

    IEnumerable<Symbol> SubmissionServices.GetDeclarations()
    {
        foreach (var tree in SyntaxTrees)
            foreach (var declaration in GetSemanticModel(tree).GetSubmissionDeclarations())
                yield return declaration;
    }

    private static MetadataReference[] AddPreviousReferences(
        IEnumerable<MetadataReference> references,
        Compilation previousCompilation,
        MetadataReference? previousCompilationReference)
    {
        var builder = references.ToList();
        var previous = previousCompilation;
        var emittedReference = previousCompilationReference;

        while (previous is not null)
        {
            var referenceToAdd = emittedReference ?? previous.ToMetadataReference();
            if (!builder.Contains(referenceToAdd))
                builder.Add(referenceToAdd);

            emittedReference = previous.ScriptCompilationInfo?.PreviousScriptCompilationReference;
            previous = previous.ScriptCompilationInfo?.PreviousScriptCompilation;
        }

        return builder.ToArray();
    }
}
