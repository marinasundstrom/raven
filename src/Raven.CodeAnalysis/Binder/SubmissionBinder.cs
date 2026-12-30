using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

/// <summary>
/// Places declarations from earlier script submissions in scope.
/// </summary>
/// <remarks>
/// This binder is deliberately separate from <see cref="TopLevelBinder"/>. Earlier
/// submission declarations are persistent script state, not locals declared by the
/// current top-level method. Their runtime representation is supplied by submission
/// lowering rather than by the lexical local scope.
/// </remarks>
internal sealed class SubmissionBinder(Binder parent, ImmutableArray<Symbol> declarations) : Binder(parent)
{
    internal SubmissionBinder(Binder parent, Compilation compilation)
        : this(parent, compilation.GetPreviousSubmissionDeclarations()) { }

    internal IEnumerable<Symbol> LookupSubmissionSymbols(string name)
    {
        foreach (var declaration in declarations)
        {
            if (declaration.Name == name)
                yield return declaration;
        }
    }

    internal ImmutableArray<Symbol> GetSubmissionSymbols()
        => declarations;
}
