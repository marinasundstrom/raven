using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal static class MacroFragmentAnnotations
{
    internal static HashSet<TextSpan>? AddLocals(
        ImmutableArray<MacroFragmentLocal> locals,
        HashSet<TextSpan>? declarations,
        ImmutableArray<MacroFragmentInferredTypeAnnotation>.Builder annotations)
    {
        foreach (var local in locals)
        {
            if (local.IsParameter || local.DeclarationSpan is not { } span)
                continue;

            declarations ??= new HashSet<TextSpan>();
            if (declarations.Add(span))
                annotations.Add(new MacroFragmentInferredTypeAnnotation(span, local.Type));
        }

        return declarations;
    }
}
