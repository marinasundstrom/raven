using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Scripting;

namespace Raven.CodeAnalysis;

public partial class Compilation : SubmissionServices
{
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
